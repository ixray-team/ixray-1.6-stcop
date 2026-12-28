#include "stdafx.h"
#include "ixr.h"
#include "HdrPost.h"
#include "NriPass.h"
#include "ixr_rendertarget.h"
#include "RenderFrame.h"
#include "ShaderBindings.h"
#include "ShaderConstants.h"
#include "dxRenderDeviceRender.h"
#include "xrRender_console.h"

// NRI headers use Device as a type name.
#undef Device
#include "../../xrRHI/Nri/NriDevice.h"
#include "../../xrRHI/Nri/NriTarget.h"
#include <NRI.h>

HdrVolume::~HdrVolume()
{
	if (Storage && GRHI && GRHI->Nri)
	{
		GRHI->Nri->Retire(Storage);
	}
	if (Image)
	{
		Image->surface_set(nullptr);
	}
}

bool HdrVolume::Make(const char* Name, u32 Width, u32 Height, u32 Depth, ERHI_FORMAT Format)
{
	if (!Image)
	{
		RHITextureDesc Desc;
		Desc.Width = Width;
		Desc.Height = Height;
		Desc.Depth = Depth;
		Desc.Format = Format;
		Desc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE | ERHI_BIND_FLAG::UNORDERED_ACCESS;
		Image.create(Name);
		Image->Make(Desc, nullptr);
		Storage = Image->Resource().VolumeStorageView(0);
	}
	return Storage && Image->BoundView();
}

namespace
{
	bool MakeTarget(ref_rt& Target, const char* Name, u32 Width, u32 Height, ERHI_FORMAT Format)
	{
		if (!Target)
		{
			Target.create(Name, Width, Height, Format, 1, CRT::USE_UAV_FLAG);
		}
		return Target && Target->pSurface;
	}

	bool DispatchHdr(GfxCmdList& Cmd, ref_cs& Pass, const char* Name, std::initializer_list<NriBinding> Reads, std::initializer_list<NriBinding> Writes, u32 X, u32 Y, u32 Z = 1)
	{
		if (!Pass)
		{
			Pass = DEV->_CreateCS(Name);
		}
		return RImplementation.NriPasses.Dispatch(Cmd, Pass._get(), Reads.begin(), u32(Reads.size()), Writes.begin(), u32(Writes.size()), X, Y, Z);
	}

	void SetMeterSize(CBFree& Post, CRenderTarget& Target)
	{
		const u32 Width = DevicePtr->TargetWidth;
		const u32 Height = DevicePtr->TargetHeight;
		const u32 Columns = (Width + 7) / 8;
		const u32 Rows = (Height + 7) / 8;
		const u32 Groups = std::max(1u, (Columns * 3 / 4 - Columns / 4 + 15) / 16);
		Post.HdrSize.set(float(Width), float(Height), float(Columns), float(Rows));
		Post.HdrRender.set(float(Target.rt_Position->ViewWidth()), float(Target.rt_Position->ViewHeight()), float(Groups), 0.0f);
		Post.HdrLayers.w = 0.0f;
	}
}

bool HdrPost::Histogram(GfxCmdList& Cmd, IRHISurface* Source, const ref_rt& Depth, const ref_rt& Signal, const ref_rt& Range, const ref_rt& Previous, const ref_rt& Current, const ref_rt& Bins, ref_cs* DecodePass)
{
	const auto& Post = Cmd.Constants.Read<CBFree>();
	const u32 Columns = u32(Post.HdrSize.z);
	const u32 Rows = u32(Post.HdrSize.w);
	const u32 Groups = u32(Post.HdrRender.z);
	return DispatchHdr(Cmd, DecodePass ? *DecodePass : FieldPass, DecodePass ? "hdr_field_sdr" : "hdr_field", { { 0, Source }, { 1, Depth->pSurface } },
			{ { 0, Signal->pSurface }, { 1, Range->pSurface } }, (Columns + 7) / 8, (Rows + 7) / 8) &&
		DispatchHdr(Cmd, StatsPass, "hdr_stats", { { 0, Signal->pSurface }, { 1, Range->pSurface }, { 2, Previous->pSurface } },
			{ { 0, Current->pSurface } }, 1, 1) &&
		(!Bins || DispatchHdr(Cmd, HistogramPass, "hdr_histogram", { { 0, Signal->pSurface }, { 1, Range->pSurface }, { 2, Current->pSurface } },
			{ { 0, Bins->pSurface } }, Groups, 1));
}

bool HdrPost::Meter(GfxCmdList& Cmd, CRenderTarget& Target)
{
	GPU_EVENT(hdr_meter);
	const bool Auto = g_HdrProfile == 2;
	const u32 W = (Target.rt_Generic->dwWidth + 7) / 8;
	const u32 H = (Target.rt_Generic->dwHeight + 7) / 8;
	const auto Wide = ERHI_FORMAT::R32G32B32A32_FLOAT;
	if (!MakeTarget(Field, "$user$hdr_field", W, H, Wide) ||
		!MakeTarget(Distance, "$user$hdr_distance", W, H, ERHI_FORMAT::R32_FLOAT) ||
		!MakeTarget(Stats[0], "$user$hdr_stats0", 5, 1, Wide) ||
		!MakeTarget(Stats[1], "$user$hdr_stats1", 5, 1, Wide))
	{
		return false;
	}
	if (Auto && (!MakeTarget(Eye[0], "$user$hdr_eye0", 6, 1, Wide) ||
		!MakeTarget(Eye[1], "$user$hdr_eye1", 6, 1, Wide) ||
		!MakeTarget(Stripes, "$user$hdr_histogram", 256, (W + 31) / 32, ERHI_FORMAT::R32G32_UINT) ||
		!MakeTarget(Bias, "$user$hdr_bias", 4096, 1, ERHI_FORMAT::R32_FLOAT)))
	{
		return false;
	}

	if (Auto && !HasBias)
	{
		HasBias = DispatchHdr(Cmd, BiasPass, "hdr_bias", {}, { { 0, Bias->pSurface } }, 32, 1);
		if (!HasBias)
		{
			return false;
		}
	}

	const bool Keep = HasHistory && AutoHistory == Auto && Frame + 1 == RFrame.dwFrame && !RFrame.IsCameraCut() && SkyModel == g_SkyModel;
	const float Delta = DevicePtr->Paused() ? 0.0f : std::max(RFrame.fTimeDelta, 0.0f);
	CBFree& Post = Cmd.Constants.Write<CBFree>();
	SetMeterSize(Post, Target);
	Post.HdrWhite.set(g_HdrWhite, g_HdrPull, g_HdrMired, g_HdrTint);
	Post.HdrTime.set(Delta, Keep ? 1.0f : 0.0f, g_HdrResponse, ps_r2_autoexposure_bias);
	Post.HdrExposure.set(g_HdrGray, std::min(g_HdrMinEV, g_HdrMaxEV), std::max(g_HdrMinEV, g_HdrMaxEV), g_HdrCurve);

	const u32 Next = 1 - Index;
	// A fixed exposure only needs the smoothed range for the bilateral grid.
	const ref_rt NoBins = {};
	if (!Histogram(Cmd, Target.rt_Generic->pSurface, Target.rt_Position, Field, Distance, Stats[Index], Stats[Next], Auto ? Stripes : NoBins))
	{
		return false;
	}
	if (Auto && !DispatchHdr(Cmd, EyePass, "hdr_eye", { { 0, Stripes->pSurface }, { 1, Stats[Next]->pSurface }, { 2, Eye[Index]->pSurface }, { 3, Bias->pSurface } },
		{ { 0, Eye[Next]->pSurface } }, 1, 1))
	{
		return false;
	}
	Index = Next;
	Frame = RFrame.dwFrame;
	SkyModel = g_SkyModel;
	HasHistory = true;
	AutoHistory = Auto;
	return true;
}

#ifdef DEBUG_DRAW
HdrPost::~HdrPost()
{
	if (Ticket && GRHI && GRHI->Nri)
	{
		GRHI->Nri->ReleaseReadback(Ticket);
	}
}

void HdrPost::CaptureHistograms(GfxCmdList& Cmd, CRenderTarget& Target, bool Available, bool UseHdr)
{
	AwaitingOutput = false;
	// The ImGui callback may run on either side of the level frame or stop altogether.
	if (!ShowHistograms && !Ticket)
	{
		Ready = false;
		return;
	}
	const bool Live = ShowHistograms && !Freeze && RFrame.dwFrame - RequestedFrame <= 1 && Available;
	if (!Freeze && (!Live || Shown.View != ps_r_debug_view))
	{
		Ready = false;
		Failed = false;
	}
	if (Ticket)
	{
		if (!Live)
		{
			Pending.Frame = 0;
		}
		const void* Data = GRHI->Nri->ReadbackData(Ticket);
		if (!Data)
		{
			return;
		}
		if (Pending.Frame && Pending.View == ps_r_debug_view)
		{
			memcpy(&Capture, Data, sizeof(Capture));
			Shown = Pending;
			Ready = true;
		}
		GRHI->Nri->ReleaseReadback(Ticket);
		Ticket = 0;
	}
	if (!Live)
	{
		return;
	}

	GPU_EVENT(hdr_histograms);
	static_assert(sizeof(Plot) == 515 * 16 && sizeof(CaptureData) == (3 * 515 + 5) * 16);
	constexpr u32 Width = sizeof(CaptureData) / 16;
	const bool Auto = UseHdr && g_HdrProfile == 2;
	const u32 W = (Target.rt_Generic->dwWidth + 7) / 8;
	const u32 H = (Target.rt_Generic->dwHeight + 7) / 8;
	const auto Wide = ERHI_FORMAT::R32G32B32A32_FLOAT;
	Failed = true;
	if (!MakeTarget(DebugField, "$user$hdr_debug_field", W, H, Wide) ||
		!MakeTarget(DebugDistance, "$user$hdr_debug_distance", W, H, ERHI_FORMAT::R32_FLOAT) ||
		!MakeTarget(DebugStats[0], "$user$hdr_debug_stats0", 5, 1, Wide) ||
		!MakeTarget(DebugStats[1], "$user$hdr_debug_stats1", 5, 1, Wide) ||
		!MakeTarget(DebugStripes, "$user$hdr_debug_stripes", 256, (W + 31) / 32, ERHI_FORMAT::R32G32_UINT) ||
		!MakeTarget(DebugOutput, "$user$hdr_debug", Width, 1, Wide))
	{
		return;
	}

	const CBFree Saved = Cmd.Constants.Read<CBFree>();
	const auto& Post = Cmd.Constants.Read<CBPost>();
	auto& Params = Cmd.Constants.Write<CBFree>();
	SetMeterSize(Params, Target);
	if (!UseHdr)
	{
		Params.HdrCamera.set(0, 0, 0, 0);
	}
	if (!Auto)
	{
		Params.HdrExposure.x = g_HdrGray;
	}
	Pending = { RFrame.dwFrame, g_SkyModel, ps_r_debug_view, ps_r2_sun_lumscale, ps_r2_sun_lumscale_hemi, ps_r2_sun_lumscale_amb,
		Cmd.Constants.Read<CBFrame>().sky_diffuse_params, ForwardOcclusion(),
		Decode, Params.HdrSize, Params.HdrCamera, Params.HdrExposure, Params.HdrTime, Params.HdrWhite, Params.HdrLooks,
		Post.bloom_params, Post.scatter_params, Post.tonemap_params, Post.spp_params, Params.HdrRender, Cmd.Constants.Read<CBView>().m_invP.Row[3], {},
		g_HdrLocal, BakedTone, g_HdrFixedLocal != 0,
		std::min(u32(Probe.x * Params.HdrSize.x), u32(Params.HdrSize.x) - 1),
		std::min(u32(Probe.y * Params.HdrSize.y), u32(Params.HdrSize.y) - 1), HoveredPicture };

	// Later effects reuse the SDR target. Keep its plot and pixel now, in the same GPU snapshot as the scene.
	AwaitingOutput = CapturePlot(Cmd, Target, Target.rt_Generic->pSurface, 0) && CapturePlot(Cmd, Target, Target.rt_Back_Buffer->pSurface, 1);
	Cmd.Constants.Write<CBFree>() = Saved;
	Failed = !AwaitingOutput;
}

bool HdrPost::CapturePlot(GfxCmdList& Cmd, CRenderTarget& Target, IRHISurface* Source, u32 Stage)
{
	const bool Auto = Stage == 0 && Pending.Camera.x == 2;
	auto& Params = Cmd.Constants.Write<CBFree>();
	Params.HdrTime.y = 0;
	Params.HdrLooks.w = Pending.Camera.x == 0 ? 2.2f : Pending.Curve.Gamma;
	// The grading bake is inactive here. Lighting plots omit the sky background at all three stages.
	Params.HdrLayers.set(float(Pending.X), float(Pending.Y), float(Stage), Pending.View ? 1.0f : 0.0f);
	const u32 Current = Stage % 2;
	if (!Auto && !Histogram(Cmd, Source, Target.rt_Position, DebugField, DebugDistance, DebugStats[1 - Current], DebugStats[Current], DebugStripes,
		Stage != 0 && Pending.Decode ? &DecodeFieldPass : nullptr))
	{
		return false;
	}

	return DispatchHdr(Cmd, DebugPass, "hdr_debug",
		{ { 0, Auto ? Stripes->pSurface : DebugStripes->pSurface }, { 1, Auto ? Stats[Index]->pSurface : DebugStats[Current]->pSurface },
			{ 2, Auto ? Field->pSurface : DebugField->pSurface }, { 3, Auto ? Distance->pSurface : DebugDistance->pSurface },
			{ 4, Auto ? Eye[Index]->pSurface : DebugStats[1 - Current]->pSurface }, { 5, Auto ? Bias->pSurface : Target.rt_LUM_D->pSurface },
			{ 6, Target.rt_LUM_D->pSurface }, { 7, Source }, { 8, Target.rt_Position->pSurface } },
		{ { 0, DebugOutput->pSurface } }, 1, 1);
}

void HdrPost::CaptureOutput(GfxCmdList& Cmd, CRenderTarget& Target, IRHISurface* Output, const Fvector4& Controls)
{
	if (!AwaitingOutput)
	{
		return;
	}
	AwaitingOutput = false;
	if (Pending.Frame != RFrame.dwFrame || u32(Pending.Size.x) != DevicePtr->TargetWidth || u32(Pending.Size.y) != DevicePtr->TargetHeight)
	{
		return;
	}

	GPU_EVENT(hdr_histograms_output);
	Pending.Controls = Controls;
	const CBFree Saved = Cmd.Constants.Read<CBFree>();
	const auto DepthRow = Cmd.Constants.Read<CBView>().m_invP.Row[3];
	// UI drawing can change the projection. The histogram uses the level camera's depth conversion.
	Cmd.Constants.Write<CBView>().m_invP.Row[3] = Pending.DepthRow;
	auto& Params = Cmd.Constants.Write<CBFree>();
	Params.HdrSize = Pending.Size;
	Params.HdrRender = Pending.Render;
	Params.HdrExposure = Pending.Exposure;
	Params.HdrCamera = Pending.Camera;
	const bool Ok = CapturePlot(Cmd, Target, Output, 2);
	Cmd.Constants.Write<CBFree>() = Saved;
	Cmd.Constants.Write<CBView>().m_invP.Row[3] = DepthRow;
	if (!Ok)
	{
		Failed = true;
		return;
	}

	constexpr u32 Width = sizeof(CaptureData) / 16;
	NriDevice& Owner = *GRHI->Nri;
	const auto& Alignment = Owner.CoreApi().GetDeviceDesc(*Owner.Device).memoryAlignment;
	const auto AlignPitch = [](u32 Bytes, u32 Step) { return Step ? (Bytes + Step - 1) / Step * Step : Bytes; };
	nri::TextureDataLayoutDesc Layout = {};
	Layout.rowPitch = AlignPitch(sizeof(CaptureData), Alignment.uploadBufferTextureRow);
	Layout.slicePitch = AlignPitch(Layout.rowPitch, Alignment.uploadBufferTextureSlice);
	nri::TextureRegionDesc Region = {};
	Region.width = nri::Dim_t(Width);
	Region.height = 1;
	Region.depth = 1;
	const NriUse Use = { DebugOutput->pSurface->Owner, ENriUse::CopyFrom };
	nri::CommandBuffer* Commands = BeginNriCommands(&Use, 1);
	Ticket = Owner.ReadbackTexture(*Commands, Use.Target->Texture, Region, Layout, Layout.slicePitch);
	EndNriCommands(Commands);
	Failed = !Ticket;
}
#endif

bool HdrPost::Local(GfxCmdList& Cmd, CRenderTarget& Target)
{
	GPU_EVENT(hdr_local);
	const u32 W = Field->dwWidth;
	const u32 H = Field->dwHeight;
	const u32 GridW = (W + 7) / 8;
	const u32 GridH = (H + 7) / 8;
	if (!Grid.Make("$user$hdr_grid", GridW, GridH, 32, ERHI_FORMAT::R16G16_FLOAT) ||
		!MakeTarget(Broad[0], "$user$hdr_broad0", W, H, ERHI_FORMAT::R16_FLOAT) ||
		!MakeTarget(Broad[1], "$user$hdr_broad1", W, H, ERHI_FORMAT::R16_FLOAT))
	{
		return false;
	}

	const ref_rt& Bloom = Target.rt_Bloom_A2;
	CBFree& Post = Cmd.Constants.Write<CBFree>();
	Post.HdrGrid.set(1.0f / GridW, 1.0f / GridH, 1.0f / W, 1.0f / H);
	Post.HdrRender.w = g_Bloom ? 0.1666f * DevicePtr->Grade(1, ps_r2_bloom_amount) : 0.0f;
	const u32 X = (DevicePtr->TargetWidth + 63) / 64;
	const u32 Y = (DevicePtr->TargetHeight + 63) / 64;
	if (!DispatchHdr(Cmd, GridPass, "hdr_grid", { { 0, Target.rt_Generic->pSurface }, { 1, Stats[Index]->pSurface }, { 2, Bloom->pSurface } },
			{ { 0, nullptr, 0, Grid.Storage, nullptr, false, Grid.Image->Resource().Texture }, { 1, Broad[0]->pSurface } }, X, Y))
	{
		return false;
	}
	for (u32 Pass = 0; Pass < 4; ++Pass)
	{
		const u32 Axis = Pass % 2;
		Cmd.Constants.Write<CBFree>().HdrLocal.set(float(1 - Axis), float(Axis), 1.0f / W, 1.0f / H);
		if (!DispatchHdr(Cmd, BlurPass, "hdr_blur", { { 0, Broad[Axis]->pSurface } }, { { 0, Broad[1 - Axis]->pSurface } }, X, Y))
		{
			return false;
		}
	}
	return true;
}

namespace
{
	ref_texture ReadLook(const CInifile& Config, const char* Key, bool IsMask = false)
	{
		if (!Config.line_exist("looks", Key))
		{
			return {};
		}
		const char* Name = Config.r_string("looks", Key);
		string_path Path = {};
		if (Name && *Name && FS.exist(Path, _game_textures_, Name, ".dds"))
		{
			ref_texture Image = DEV->_CreateTexture(Name);
			Image->EnsureLoaded();
			if (nri::Texture* Loaded = Image->Resource().Texture)
			{
				const auto& Desc = GRHI->Nri->CoreApi().GetTextureDesc(*Loaded);
				const bool Valid = IsMask ? Desc.type == nri::TextureType::TEXTURE_2D && Desc.layerNum == 1 :
					Desc.type == nri::TextureType::TEXTURE_3D && Desc.width == 33 && Desc.height == 33 && Desc.depth == 33;
				if (Valid && Image->BoundView())
				{
					return Image;
				}
			}
		}
		Msg("! HDR grading: missing or invalid texture for %s", Key);
		return {};
	}

	bool ReadBands(const CInifile& Config, CBFree& Data, Fvector4 (&Bands)[36], u32 Block)
	{
		const char* Sections[] = { "linear_shadows", "linear_midtones", "linear_highlights", "log_shadows", "log_midtones", "log_highlights" };
		const char* Keys[] = { "offset", "gamma", Block ? "ev" : "gain", "saturation", "contrast", "pivot" };
		bool Used = false;
		for (u32 Band = Block * 3; Band < Block * 3 + 3; ++Band)
		{
			for (u32 K = 0; K < std::size(Keys); ++K)
			{
				const float V = K == 0 || (Block && K == 2) ? 0.0f : 1.0f;
				auto& Param = Bands[6 * Band + K];
				Param.set(V, V, V, V);
				if (K == 5)
				{
					Param.x = Block ? 0.41837731f : 0.18f;
				}
				if (Config.line_exist(Sections[Band], Keys[K]))
				{
					Param = Config.r_fvector4(Sections[Band], Keys[K]);
					Used = true;
				}
			}
		}
		const char* Key = Block ? "log_ranges" : "linear_ranges";
		auto& Range = Data.HdrRanges[Block];
		Range.set(Block ? 0.3f : 0.18f, Block ? 0.55f : 0.5f, 1.0f, 0.0f);
		if (Config.line_exist("looks", Key))
		{
			Range = Config.r_fvector4("looks", Key);
			Range.x = std::max(0.0001f, Range.x);
			Range.y = std::max(Range.x, Range.y);
			Range.z = std::max(Range.y + 0.0001f, Range.z);
		}
		return Used;
	}
}

bool HdrPost::BakeGrade(GfxCmdList& Cmd)
{
	string_path Path = {};
	if (!FS.exist(Path, _game_config_, "hdr_grading.ltx"))
	{
		return true;
	}

	GPU_EVENT(hdr_grade);
	CInifile Config(Path);
	CBFree& Data = Cmd.Constants.Write<CBFree>();
	Fvector4 Bands[36];
	const bool Linear = ReadBands(Config, Data, Bands, 0);
	const bool Log = ReadBands(Config, Data, Bands, 1);
	Procedural = ReadLook(Config, "procedural");
	Masked = ReadLook(Config, "masked");
	if (Masked)
	{
		Mask = ReadLook(Config, "mask", true);
	}
	for (u32 I = 0; I < 2; ++I)
	{
		const char* Key = I ? "mask_depth" : "depth";
		DepthRanges[I].set(-1.0f, 0.0f, 1e7f, 2e7f);
		if (Config.line_exist("looks", Key))
		{
			DepthRanges[I] = Config.r_fvector4("looks", Key);
		}
	}

	const char* Keys[] = { "look0", "look1", "look2", "look3" };
	ref_texture Images[4];
	NriBinding Reads[5];
	u32 Count = 0;
	auto& Weights = Data.HdrWeights;
	Weights.set(0, 0, 0, 0);
	if (Config.line_exist("looks", "weights"))
	{
		Weights = Config.r_fvector4("looks", "weights");
	}
	float Sum = 0.0f;
	for (u32 I = 0; I < 4; ++I)
	{
		if (Weights[I] > 0.0f)
		{
			Images[I] = ReadLook(Config, Keys[I]);
		}
		if (Images[I])
		{
			Reads[Count++] = { I, nullptr, 0, Images[I]->BoundView() };
			Sum += Weights[I];
		}
		else
		{
			Weights[I] = 0.0f;
		}
	}
	if (!Linear && !Log && !Count)
	{
		return true;
	}
	for (u32 I = 0; I < 4; ++I)
	{
		Weights[I] /= std::max(1.0f, Sum);
	}
	Data.HdrLayers.set(Linear ? 1.0f : 0.0f, Log ? 1.0f : 0.0f, std::max(0.0f, 1.0f - Sum), 0.0f);
	if (!Grade.Make("$user$hdr_grade", 33, 33, 33, ERHI_FORMAT::R16G16B16A16_FLOAT))
	{
		return false;
	}
	// A single upload at bake time keeps the six bands out of every draw's constant buffers.
	RHITextureDesc Desc(u32(std::size(Bands)), 1, ERHI_FORMAT::R32G32B32A32_FLOAT);
	Desc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE;
	RHISubResource Level = {};
	Level.Data = Bands;
	Level.RowPitch = sizeof(Bands);
	Level.DepthPitch = Level.RowPitch;
	GpuResource Parameters;
	if (!Parameters.Create(Desc, &Level, "HDR grade parameters") || !Parameters.Ready() || !Parameters.View)
	{
		return false;
	}
	Reads[Count++] = { 4, nullptr, 0, Parameters.View };
	GradePass = DEV->_CreateCS("hdr_grade");
	const NriBinding Write = { 0, nullptr, 0, Grade.Storage, nullptr, false, Grade.Image->Resource().Texture };
	HasGrade = RImplementation.NriPasses.Dispatch(Cmd, GradePass._get(), Reads, Count, &Write, 1, 9, 9, 9);
	return HasGrade;
}

bool HdrPost::Prepare(GfxCmdList& Cmd, CRenderTarget& Target)
{
	const ref_rt& Bloom = Target.rt_Bloom_A2;
	const bool Auto = g_HdrProfile == 2;
	const bool LocalEnabled = (Auto || g_HdrFixedLocal) && g_HdrLocal.Active();
	CBFree& Post = Cmd.Constants.Write<CBFree>();
	Post.HdrCamera.set(float(g_HdrProfile), g_HdrFixedEV, LocalEnabled ? 1.0f : 0.0f, Auto ? g_HdrField : 0.0f);
	Post.HdrBloom.set(1.0f / Target.rt_Generic->dwWidth, 1.0f / Target.rt_Generic->dwHeight,
		(float(Bloom->ViewWidth()) - 0.5f) / Bloom->dwWidth, (float(Bloom->ViewHeight()) - 0.5f) / Bloom->dwHeight);
	if (!HasDisplay || BakedTone != g_HdrTone)
	{
		GPU_EVENT(hdr_display);
		if (!Display.Make("$user$hdr_display", 64, 64, 64, ERHI_FORMAT::R16G16B16A16_FLOAT))
		{
			return false;
		}
		if (!DisplayPass)
		{
			DisplayPass = DEV->_CreateCS("hdr_display");
		}
		// The display and grade bakes use the same three registers at different times.
		const auto& Tone = g_HdrTone;
		Post.HdrRanges[0].set(Tone.Gamma, Tone.Surround, Tone.Black, Tone.White);
		Post.HdrRanges[1].set(Tone.Glow, Tone.Red, Tone.Gamut, Tone.Luma);
		Post.HdrWeights.set(Tone.RenderSaturation, Tone.OutputSaturation, Tone.Mid, Tone.HighSlope);
		const NriBinding Write = { 0, nullptr, 0, Display.Storage, nullptr, false, Display.Image->Resource().Texture };
		HasDisplay = RImplementation.NriPasses.Dispatch(Cmd, DisplayPass._get(), nullptr, 0, &Write, 1, 16, 16, 16);
		if (HasDisplay)
		{
			BakedTone = Tone;
		}
	}
	if (!HasDisplay || (!Auto && !LocalEnabled))
	{
		Reset();
		return HasDisplay;
	}
	if (Auto && !GradeReady)
	{
		GradeReady = BakeGrade(Cmd);
	}
	return (!Auto || GradeReady) && Meter(Cmd, Target) && (!LocalEnabled || Local(Cmd, Target));
}

void HdrPost::Bind(GfxCmdList& Cmd)
{
	const bool Auto = g_HdrProfile == 2;
	CBFree& Post = Cmd.Constants.Write<CBFree>();
	const bool LocalEnabled = Post.HdrCamera.z > 0.0f;
	Post.HdrLocal.set(g_HdrLocal.Shadows, g_HdrLocal.Highlights, g_HdrLocal.Detail, g_HdrLocal.Blend);
	Post.HdrLooks.set(Procedural ? 1.0f : 0.0f, HasGrade ? 1.0f : 0.0f, Masked && Mask ? 1.0f : 0.0f, 0.0f);
	Post.HdrDepth[0] = DepthRanges[0];
	Post.HdrDepth[1] = DepthRanges[1];

	// The scene uses some of the same slots for arrays and structured buffers.
	const auto Set = [&Cmd](u32 Slot, CTexture* Texture)
	{
		if (Texture)
		{
			Cmd.SetTexture(ERHI_SHADER_TYPE::PS, Slot, Texture);
		}
		else
		{
			Cmd.SetResource(ERHI_SHADER_TYPE::PS, Slot);
		}
	};
	Set(ShaderBindings::Texture("s_hdr_display"), Display.Image._get());
	Set(ShaderBindings::Texture("s_hdr_eye"), Auto ? Eye[Index]->pTexture._get() : nullptr);
	Set(ShaderBindings::Texture("s_hdr_grid"), LocalEnabled ? Grid.Image._get() : nullptr);
	Set(ShaderBindings::Texture("s_hdr_broad"), LocalEnabled ? Broad[0]->pTexture._get() : nullptr);
	Set(ShaderBindings::Texture("s_hdr_stats"), Auto || LocalEnabled ? Stats[Index]->pTexture._get() : nullptr);
	Set(ShaderBindings::Texture("s_hdr_procedural"), Auto ? Procedural._get() : nullptr);
	Set(ShaderBindings::Texture("s_hdr_grade"), Auto && HasGrade ? Grade.Image._get() : nullptr);
	Set(ShaderBindings::Texture("s_hdr_masked"), Auto && Mask ? Masked._get() : nullptr);
	Set(ShaderBindings::Texture("s_hdr_mask"), Auto && Masked ? Mask._get() : nullptr);
}
