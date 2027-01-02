#include "stdafx.h"
#include "TextureStreamer.h"
#include "../../xrRHI/D3D11/MemoryStats.h"
#include "../xrRender/ResourceManager.h"
#include "../xrRender/dxRenderDeviceRender.h"
#include "../xrRender/FBasicVisual.h"
#include <DirectXTex.h>
#include <bit>
#include <utility>
#include "Platform/TextureBudget.h"
#include "../../xrCore/FTimer.h"

int g_TextureStreaming = 0;
int g_TextureIconCache = 8;
int g_TextureUIBudget = 64;
int g_TextureFrameBudget = 17;
int g_TextureStreamBudget = 0;
int g_TextureStreamUpload = 16;
float g_TextureStreamBias = 0.f;
float g_TextureStreamAggression = 1.f;
float g_TextureStreamPrefetch = 0.3f;

namespace
{
constexpr u64 MiB = 1024 * 1024;
constexpr u32 PlanInterval = 100;
constexpr u32 KeepFine = 1500;
constexpr u32 RetryDelay = 5000;
constexpr u32 MaxBatch = 12;

bool IsMaterialSlot(R_constant_table* Constants, u32 Slot)
{
	for (const char* Name : {"s_base", "s_bump", "s_bumpX"})
	{
		const auto Binding = Constants ? Constants->get(Name) : RCache.get_c(Name);
		if (Binding && Binding->type == RC_dx10texture && Binding->samp.index == Slot)
		{
			return true;
		}
	}
	return false;
}

template <typename Visit>
void VisitBindings(const Shader& Material, Visit Callback)
{
	for (const auto& Element : Material.E)
	{
		if (!Element)
		{
			continue;
		}
		for (const auto& Pass : Element->passes)
		{
			if (Pass && Pass->T)
			{
				for (const auto& [Slot, Texture] : *Pass->T)
				{
					if (Texture)
					{
						Callback(*Texture, Pass->constants._get(), Slot);
					}
				}
			}
		}
	}
}

bool IsModelTexture(xr_string_view Name)
{
	return Name.starts_with("act\\") || Name.starts_with("wpn\\") || Name.starts_with("item\\");
}

bool Excluded(const char* Name)
{
	xr_string Lower = Name;
	xr_strlwr(Lower);
	std::replace(Lower.begin(), Lower.end(), '/', '\\');
	for (const char* Prefix : {"ui\\", "hud\\", "fx\\", "shaders\\", "internal\\", "ed\\", "sky\\", "terrain\\", "lmap#", "level_", "terrain_"})
	{
		if (Lower.starts_with(Prefix))
		{
			return true;
		}
	}
	// A grass ground layer can be distinct from the level.details atlas.
	return Lower.find("grass") != xr_string::npos || Lower.find('$') != xr_string::npos || Lower.find("\\lmap#") != xr_string::npos;
}

// Only accept tightly packed, typed BC textures. The legacy and DX10
// headers occupy 128 and 148 bytes respectively, including the magic.
bool ReadLayout(IReader& Reader, StreamedTexture& Source)
{
	DirectX::TexMetadata Info{};
	if (Reader.length() < 128 || FAILED(DirectX::GetMetadataFromDDSMemory(Reader.pointer(), Reader.length(), DirectX::DDS_FLAGS_NONE, Info)) ||
		Info.dimension != DirectX::TEX_DIMENSION_TEXTURE2D || Info.arraySize != 1 || Info.IsCubemap() ||
		!DirectX::IsCompressed(Info.format) || DirectX::IsTypeless(Info.format) ||
		Info.mipLevels < 2 || Info.mipLevels > D3D11_REQ_MIP_LEVELS ||
		Info.width < 4 || Info.height < 4 || Info.width > D3D11_REQ_TEXTURE2D_U_OR_V_DIMENSION || Info.height > D3D11_REQ_TEXTURE2D_U_OR_V_DIMENSION ||
		!std::has_single_bit(Info.width) || !std::has_single_bit(Info.height) ||
		Info.mipLevels > std::bit_width(std::max(Info.width, Info.height)))
	{
		return false;
	}
	Source.Width = u32(Info.width);
	Source.Height = u32(Info.height);
	Source.Count = u32(Info.mipLevels);
	Source.Format = Info.format;
	const auto* Data = static_cast<const u8*>(Reader.pointer());
	Source.Header = memcmp(Data + 84, "DX10", 4) == 0 ? 148 : 128;
	for (u32 Index = Source.Count; Index > 0; --Index)
	{
		const u32 Mip = Index - 1;
		size_t Row = 0, Slice = 0;
		if (FAILED(DirectX::ComputePitch(Info.format, std::max(1u, Source.Width >> Mip), std::max(1u, Source.Height >> Mip), Row, Slice)))
		{
			return false;
		}
		Source.Bytes[Mip] = Source.Bytes[Index] + u32(Slice);
	}
	return Source.Header + Source.Bytes[0] == Reader.length();
}
} // namespace

TextureStreamer::NativeTexture TextureStreamer::Create(ID3D11Device& GraphicsDevice, const StreamedTexture& Source, u32 Mip, IReader& Reader)
{
	// FS maps loose DDS files and uncompressed archive entries. Never copy
	// or decompress the discarded top levels through a ScratchImage.
	const auto* Data = static_cast<const u8*>(Reader.pointer());
	D3D11_TEXTURE2D_DESC Desc{};
	Desc.Width = Source.Width >> Mip;
	Desc.Height = Source.Height >> Mip;
	Desc.MipLevels = Source.Count - Mip;
	Desc.ArraySize = 1;
	Desc.Format = Source.Format;
	Desc.SampleDesc.Count = 1;
	Desc.Usage = D3D11_USAGE_DEFAULT;
	Desc.BindFlags = D3D11_BIND_SHADER_RESOURCE;
	D3D11_SUBRESOURCE_DATA Levels[D3D11_REQ_MIP_LEVELS]{};
	for (u32 Index = Mip; Index < Source.Count; ++Index)
	{
		auto& Level = Levels[Index - Mip];
		Level.pSysMem = Data + (Reader.length() - Source.Bytes[Index]);
		Level.SysMemSlicePitch = Source.Bytes[Index] - Source.Bytes[Index + 1];
		Level.SysMemPitch = Level.SysMemSlicePitch / std::max(1u, (Source.Height >> Index) / 4);
	}
	ID3D11Texture2D* Texture = nullptr;
	if (FAILED(GraphicsDevice.CreateTexture2D(&Desc, Levels, &Texture)))
	{
		return {};
	}
	return NativeTexture(Texture);
}

IRHISurface* TextureStreamer::Load(CTexture& Owner, const char* Path, IReader& Reader, int BaseLod, u32& Size)
{
	// Model prefetch can precede level creation. Keep the DDS layout so the
	// first frame can register these textures without reopening their files.
	if (!RImplementation.Streamer && !IsModelTexture(*Owner.cName))
	{
		return nullptr;
	}
	if (Owner.StreamPinned || !Owner.CanReloadFromFile() || Excluded(*Owner.cName))
	{
		return nullptr;
	}
	StreamedTexture Layout;
	if (!ReadLayout(Reader, Layout))
	{
		return nullptr;
	}

	const u32 Small = std::min(Layout.Width, Layout.Height);
	const u32 Large = std::max(Layout.Width, Layout.Height);
	while (Layout.Coarsest + 1 < Layout.Count && (Small >> Layout.Coarsest) > 4 && (Large >> Layout.Coarsest) > 128)
	{
		++Layout.Coarsest;
	}
	if (int(Layout.Coarsest) <= BaseLod)
	{
		return nullptr;
	}
	Layout.Finest = u32(std::max(0, BaseLod));
	// CTexture::flags.MemoryUsage has 28 bits.
	if (Layout.Bytes[Layout.Finest] >= (1u << 28))
	{
		return nullptr;
	}
	Layout.Detail = xr_string_view(*Owner.cName).starts_with("detail\\");
	Layout.Path = Path;
	const bool ColdModel = RImplementation.Streamer && !RImplementation.Streamer->ModelsRegistered && IsModelTexture(*Owner.cName);
	const bool StartSmall = Owner.StreamWorld || ColdModel;
	Layout.Resident = Layout.Desired = StartSmall ? Layout.Coarsest : Layout.Finest;
	if (!StartSmall)
	{
		// Keep the normal loading path for unclassified textures. A dynamic
		// material can opt in later when it is actually drawn by the camera.
		Owner.Stream = xr_make_shared<StreamedTexture>(Layout);
		return nullptr;
	}
	auto Texture = Create(*RDevice, Layout, Layout.Resident, Reader);
	if (!Texture)
	{
		return nullptr;
	}
	auto* Surface = GRHI->CreateTextureFromMemory(Texture.get(), 0, RHITextureDesc{});
	if (Surface)
	{
		Texture.release();
		Size = Layout.Bytes[Layout.Resident];
		Owner.Stream = xr_make_shared<StreamedTexture>(Layout);
	}
	return Surface;
}

void TextureStreamer::PinDetails(const Shader& Material)
{
	VisitBindings(Material, [](CTexture& Texture, R_constant_table*, u32)
	{
		Texture.StreamPinned = true;
		if (Texture.Stream && Texture.Stream->Resident != Texture.Stream->Finest && Texture.CanReloadFromFile())
		{
			Texture.Unload();
			Texture.Load();
		}
	});
}

void TextureStreamer::Track(CTexture& Texture)
{
	Texture.StreamWorld = true;
	Tracked.emplace_back(&Texture);
}

void TextureStreamer::DumpDetails()
{
	if (!RImplementation.Details)
	{
		return;
	}
	xr_hash_set<CTexture*> Bindings;
	for (const auto& Object : RImplementation.Details->objects)
	{
		if (Object.shader)
		{
			VisitBindings(*Object.shader, [&](CTexture& Texture, R_constant_table*, u32)
			{
				Bindings.insert(&Texture);
			});
		}
	}
	u64 Bytes = 0;
	u32 Streaming = 0;
	u32 Pinned = 0;
	for (const auto* Texture : Bindings)
	{
		Bytes += Texture->flags.MemoryUsage;
		Streaming += Texture->StreamWorld;
		Pinned += Texture->StreamPinned;
	}
	Msg("* [autotest] R4 details=%zu pinned=%u streamed=%u texture_bytes=%llu", Bindings.size(), Pinned, Streaming, Bytes);
}

bool TextureStreamer::DeferLevelTexture(CTexture& Texture)
{
	// Delay only new immediate loads until level.details has pinned shared
	// atlases. Previously deferred resources must keep their lazy bindings.
	if (!Collecting)
	{
		return false;
	}
	Initial.emplace_back(&Texture);
	return true;
}

void TextureStreamer::RegisterLevel(const xr_vector<ref_shader>& Shaders)
{
	for (const auto& Material : Shaders)
	{
		if (Material)
		{
			VisitBindings(*Material, [this](CTexture& Texture, R_constant_table* Constants, u32 Slot)
			{
				if (!Texture.StreamPinned && !Texture.StreamWorld && Constants && !Excluded(*Texture.cName) &&
					(IsMaterialSlot(Constants, Slot) || xr_string_view(*Texture.cName).starts_with("detail\\")))
				{
					Track(Texture);
				}
			});
		}
	}

	Collecting = false;
	for (const auto& Texture : Initial)
	{
		if (!Texture->flags.bLoaded && Texture->dwReference.load(std::memory_order_relaxed) > 1)
		{
			Texture->LoadForPrecache();
		}
	}
	Initial.clear();
	MeasureLevelUV();
	IndexScene();
}

bool TextureStreamer::IconReady(const CTexture& Texture) const
{
	return !Texture.Stream || Texture.Stream->Resident == Texture.Stream->Finest;
}

void TextureStreamer::Observe(STextureList* Textures, float ProjectedSize, bool Hud, float Density)
{
	// The rotating precache camera draws the entire neighbourhood. Feeding
	// that sweep to the planner would promote all directions simultaneously.
	if (!Textures || (Device.dwPrecacheFrame && !Hud && !RImplementation.val_bUI) || RImplementation.phase != CRender::PHASE_NORMAL)
	{
		return;
	}
	for (const auto& [Slot, Texture] : *Textures)
	{
		if (!Texture || !Texture->Stream || Texture->StreamPinned)
		{
			continue;
		}
		if (!Texture->StreamWorld)
		{
			if (!Texture->Stream->Detail && !IsMaterialSlot(nullptr, Slot))
			{
				continue;
			}
			Track(*Texture);
		}
		auto& Source = *Texture->Stream;
		if (RImplementation.val_bUI)
		{
			Source.UI = true;
			Source.QuickSlot = SmallIcon;
			Source.LastUI = Device.dwTimeContinual;
			Source.Desired = Source.Finest;
		}
		// First-person weapons take precedence over scenery even at a narrow FOV.
		float Pixels = Hud || RImplementation.val_bUI ? 131072.f : std::min(ProjectedSize * Projection, 32768.f);
		if (Source.Detail)
		{
			// Terrain splats and procedural UVs may have no THM scale.
			// Keep their finest mip until a reliable derivative is available.
			const auto Detail = Density > 0.f ? RCache.get_c("dt_params") : nullptr;
			const auto* Scale = Detail ? CTextureDescrMngr::GetDetailScale(Detail->handler) : nullptr;
			Pixels = Scale && *Scale > 0.f ? Density * Projection / *Scale : 131072.f;
		}
		else if (Density > 0.f)
		{
			// Preserve distant detail while limiting oversampling on tiled meshes.
			Pixels = std::clamp(Density * Projection, Pixels * 0.5f, Pixels * 2.f);
		}
		if (!Device.dwPrecacheFrame && Source.Resident > Source.Finest &&
			(Hud || RImplementation.val_bUI || (!Source.Visible && Pixels >= 512.f)))
		{
			Urgent = true;
		}
		Source.Pixels = std::max(Source.Pixels, Pixels);
		Source.LastSeen = Device.dwTimeContinual;
	}
}

TextureStreamer::~TextureStreamer()
{
	Cancel();
	if (!ModelsRegistered)
	{
		RegisterModels();
	}
	for (auto& Texture : Tracked)
	{
		Texture->StreamWorld = false;
		if (Texture->Stream && Texture->Stream->Resident != Texture->Stream->Finest)
		{
			// A shared material may survive the transition into another level.
			Texture->Unload();
		}
	}
}

void TextureStreamer::Cancel()
{
	if (Worker.joinable())
	{
		Work.store(State::Stop, std::memory_order_release);
		Work.notify_one();
		Worker.join();
	}
	Batch.clear();
	InFlight.store(0, std::memory_order_relaxed);
	Pending.clear();
	Published = 0;
	LastPlan = 0;
}

void TextureStreamer::Run(ID3D11Device& GraphicsDevice)
{
	Platform::SetThreadName("X-Ray Texture Streaming");
	PROF_THREAD("X-Ray Texture Streaming");
	for (;;)
	{
		const auto Current = Work.load(std::memory_order_acquire);
		if (Current == State::Stop)
		{
			return;
		}
		if (Current != State::Loading)
		{
			Work.wait(Current, std::memory_order_acquire);
			continue;
		}

		// Exclusive ownership of Batch until Ready. No access to CTexture,
		// render context, shader bindings, or mutable scheduling fields here.
		for (auto& Job : Batch)
		{
			if (Work.load(std::memory_order_acquire) == State::Stop)
			{
				return;
			}
			const auto& Source = *Job.Source;
			CReaderGuarded Reader(FS.r_open(*Source.Path));
			StreamedTexture File;
			if (Reader && ReadLayout(*Reader, File) && File.Width == Source.Width && File.Height == Source.Height &&
				File.Format == Source.Format && File.Count == Source.Count && File.Header == Source.Header)
			{
				Job.Result = Create(GraphicsDevice, Source, Job.Mip, *Reader);
				if (Job.Result)
				{
					InFlight.fetch_add(Source.Bytes[Job.Mip], std::memory_order_relaxed);
				}
			}
		}
		State Expected = State::Loading;
		if (!Work.compare_exchange_strong(Expected, State::Ready, std::memory_order_release))
		{
			return;
		}
	}
}

namespace
{
constexpr float CellSize = 24.f;

int Cell(float Value)
{
	return iFloor(Value / CellSize);
}

u64 CellKey(int X, int Z)
{
	return (u64(u32(X)) << 32) | u32(Z);
}
} // namespace

void TextureStreamer::IndexScene()
{
	for (auto* Visual : RImplementation.Visuals)
	{
		if (Visual && Visual->shader)
		{
			const auto& Sphere = Visual->vis.sphere;
			if (Sphere.R > 0.f && Sphere.R < CellSize)
			{
				Cells[CellKey(Cell(Sphere.P.x), Cell(Sphere.P.z))].push_back(Visual);
			}
		}
	}
}

void TextureStreamer::Predict(u32 Now)
{
	const auto& Position = Device.vCameraPosition;
	const auto& Direction = Device.vCameraDirection;
	Fvector Motion, Turn;
	Motion.sub(Position, PreviousPosition);
	Turn.sub(Direction, PreviousDirection);
	PreviousPosition = Position;
	PreviousDirection = Direction;
	const float LookAhead = g_TextureStreamPrefetch;
	if (!LookAhead || !LastPlan || Now == LastPlan || Now - LastPlan > 500 || Device.dwPrecacheFrame ||
		Motion.square_magnitude() > 100.f || (Motion.square_magnitude() < 0.0025f && Turn.square_magnitude() < 0.0004f))
	{
		return;
	}
	PROF_EVENT("TextureStreamer::Predict");
	const float Steps = std::min(4.f, LookAhead * 1000.f / float(Now - LastPlan));
	Fvector Eye, Forward;
	Eye.mad(Position, Motion, Steps);
	Forward.mad(Direction, Turn, std::min(Steps, 1.f)).normalize_safe();
	const int X = Cell(Eye.x);
	const int Z = Cell(Eye.z);
	for (int I = X - 1; I <= X + 1; ++I)
	{
		for (int J = Z - 1; J <= Z + 1; ++J)
		{
			const auto It = Cells.find(CellKey(I, J));
			if (It == Cells.end())
			{
				continue;
			}
			for (const auto* Visual : It->second)
			{
				const auto& Sphere = Visual->vis.sphere;
				Fvector Offset;
				Offset.sub(Sphere.P, Eye);
				const float Distance = Offset.magnitude();
				if (Distance > CellSize || Offset.dotproduct(Forward) + Sphere.R < Distance * 0.8f || !Visual->shader)
				{
					continue;
				}
				const float Pixels = std::min(512.f, Projection * Sphere.R / std::max(Distance, 1.f));
				if (Pixels <= 128.f)
				{
					continue;
				}
				const auto& Element = Visual->shader->E[0];
				if (!Element || Element->passes.empty() || !Element->passes[0] || !Element->passes[0]->T)
				{
					continue;
				}
				for (const auto& [Slot, Texture] : *Element->passes[0]->T)
				{
					if (Texture && Texture->StreamWorld && Texture->Stream && !Texture->StreamPinned)
					{
						auto& Source = *Texture->Stream;
						if (Source.Pixels == 0.f && !Source.Detail)
						{
							Source.Forecast = std::max(Source.Forecast, Pixels);
							Source.LastForecast = Now;
						}
					}
				}
			}
		}
	}
}

void TextureStreamer::Plan(u32 Now)
{
	PROF_EVENT("TextureStreamer::Plan");
	Predict(Now);
	LastPlan = Now;
	// Smooth pressure and shorten retention only as the streamed pool fills.
	const float Occupancy = Budget ? float(Used) / float(Budget) : (Used ? 1.f : 0.f);
	Pressure += (std::clamp((Occupancy - 0.7f) / 0.25f, 0.f, 1.f) - Pressure) * 0.25f;
	const u32 Retention = u32(KeepFine * (1.f - 0.85f * Pressure) / g_TextureStreamAggression);
	EffectiveRetention = Retention;
	const u32 IconRetention = g_TextureUIBudget && IconBytes > u64(g_TextureUIBudget) * MiB ? 100 : 350;
	IconBytes = 0;
	Pending.clear();
	Used = 0;
	Active = 0;
	u64 Minimum = 0;
	std::erase_if(Tracked, [](const ref_texture& Texture)
	{
		if (Texture->dwReference.load(std::memory_order_relaxed) == 1)
		{
			Texture->StreamWorld = false;
			return true;
		}
		return false;
	});

	const float Bias = std::exp2(-g_TextureStreamBias);
	for (const auto& Texture : Tracked)
	{
		if (!Texture->Stream || Texture->StreamPinned || !Texture->GetLoadedStaticView() || !Texture->CanReloadFromFile())
		{
			continue;
		}
		auto& Source = *Texture->Stream;
		++Active;
		Used += Source.Bytes[Source.Resident];
		Minimum += Source.Bytes[Source.Coarsest];

		const bool WasIcon = Source.UI;
		Source.UI = Source.UI && Now - Source.LastUI < (Source.QuickSlot ? KeepFine : IconRetention);
		const bool ReleasedIcon = WasIcon && !Source.UI && !Source.QuickSlot;
		if (Source.UI && !Source.QuickSlot)
		{
			IconBytes += Source.Bytes[Source.Resident];
		}
		const float Demand = std::exchange(Source.Pixels, 0.f);
		const float Forecast = std::exchange(Source.Forecast, 0.f);
		Source.Visible = Demand > 0.f;
		Source.Predicted = !Source.Visible && Forecast > 0.f;
		const float Pixels = std::max(Demand, Forecast) * Bias;
		const u32 Extent = std::max(Source.Width, Source.Height);
		u32 Target = Source.Coarsest;
		while (Target > Source.Finest && float(Extent >> Target) < Pixels)
		{
			--Target;
		}
		if (Source.Detail && Demand >= 131072.f)
		{
			Target = Source.Finest;
		}
		// Delay demotions, including oscillation near a mip boundary.
		if (Target <= Source.Resident || Pixels > float(Extent >> Source.Resident) * 0.4f)
		{
			Source.LastFine = Now;
		}
		if (ReleasedIcon && !Source.Visible)
		{
			Source.LastFine = Now - Retention;
		}
		if (Target > Source.Resident && ((Now - Source.LastSeen < Retention || Now - Source.LastForecast < Retention) && Now - Source.LastFine < Retention))
		{
			Target = Source.Resident;
		}
		Source.Desired = Target;
		if (Source.LastFailure && Now - Source.LastFailure < RetryDelay)
		{
			Minimum += Source.Bytes[Source.Resident] - Source.Bytes[Source.Coarsest];
			Source.Desired = Source.Resident;
			continue;
		}
		// 3D icons share materials with world objects. Reserve their full chain
		// before distributing the remaining budget across visible geometry.
		if (Source.UI)
		{
			Minimum += Source.Bytes[Source.Finest] - Source.Bytes[Source.Coarsest];
			Source.Desired = Source.Finest;
		}
		if (Source.Desired == Source.Coarsest && Source.Desired == Source.Resident)
		{
			continue;
		}
		float Priority = 1.f / (1.f + float(Now - Source.LastSeen));
		if (Source.Visible || Source.UI)
		{
			Priority = Source.UI ? (Source.QuickSlot ? 524288.f : 262144.f) : Pixels + 2.f;
		}
		else if (Source.Predicted)
		{
			Priority = 1.f + Forecast / 1024.f;
		}
		Pending.push_back({Texture._get(), Priority});
	}

	Budget = TextureBudget::Available(*RDevice, Used, u64(g_TextureStreamBudget) * MiB);
	u64 Free = Budget > Minimum ? Budget - Minimum : 0;
	std::sort(Pending.begin(), Pending.end(), [](const Candidate& A, const Candidate& B)
	{
		if (A.Priority != B.Priority)
		{
			return A.Priority > B.Priority;
		}
		return std::less<CTexture*>{}(A.Texture, B.Texture);
	});

	u64 Growth = 0;
	for (auto& Item : Pending)
	{
		auto& Source = *Item.Texture->Stream;
		const u32 Floor = Source.Bytes[Source.UI ? Source.Finest : Source.Coarsest];
		while (Source.Bytes[Source.Desired] - Floor > Free)
		{
			++Source.Desired;
		}
		Free -= Source.Bytes[Source.Desired] - Floor;
		if (Source.Desired < Source.Resident)
		{
			Growth += Source.Bytes[Source.Desired] - Source.Bytes[Source.Resident];
		}
	}
	// Process visible materials first. Under pressure reclaim the least
	// visible textures before allocating upgrades.
	std::erase_if(Pending, [](const Candidate& Item)
	{
		const auto& Source = *Item.Texture->Stream;
		return Source.Desired == Source.Resident;
	});
	std::reverse(Pending.begin(), Pending.end());
	if (Used + Growth <= Budget)
	{
		return;
	}
	const auto Split = std::stable_partition(Pending.begin(), Pending.end(), [](const Candidate& Item)
	{
		const auto& Source = *Item.Texture->Stream;
		return Source.Desired < Source.Resident;
	});
	std::reverse(Split, Pending.end());
}

void TextureStreamer::Submit()
{
	const bool Busy = g_TextureFrameBudget && FrameCost > g_TextureFrameBudget;
	const u64 Limit = u64(Busy ? std::max(1, g_TextureStreamUpload / 2) : g_TextureStreamUpload) * MiB;
	BatchLimit = Busy ? MaxBatch / 2 : MaxBatch;
	u64 Bytes = 0;
	while (!Pending.empty() && Batch.size() < BatchLimit)
	{
		auto* Texture = Pending.back().Texture;
		if (!Texture->Stream || Texture->StreamPinned)
		{
			Pending.pop_back();
			continue;
		}
		const auto& Source = *Texture->Stream;
		const u32 Cost = Source.Bytes[Source.Desired];
		// An indivisible mip chain larger than the limit gets its own batch.
		if (!Batch.empty() && Bytes + Cost > Limit)
		{
			break;
		}
		Pending.pop_back();
		if (Source.Desired == Source.Resident || (Source.Desired > Source.Resident && !Source.Visible && Source.Pixels > 0.f))
		{
			continue;
		}
		Bytes += Cost;
		Batch.push_back({ref_texture(Texture), Texture->Stream, Source.Desired, {}});
	}
	if (!Batch.empty())
	{
		if (!Worker.joinable())
		{
			Work.store(State::Idle, std::memory_order_relaxed);
			Worker = std::jthread([this, GraphicsDevice = RDevice] { Run(*GraphicsDevice); });
		}
		Work.store(State::Loading, std::memory_order_release);
		Work.notify_one();
	}
}

void TextureStreamer::Publish(u32 Now)
{
	PROF_EVENT("TextureStreamer::Publish");
	CTimer Timer;
	Timer.Start();
	while (Published < Batch.size())
	{
		auto& Job = Batch[Published++];
		auto& Owner = *Job.Owner;
		auto& Source = *Job.Source;
		if (Job.Result)
		{
			InFlight.fetch_sub(Source.Bytes[Job.Mip], std::memory_order_relaxed);
		}
		if (Owner.Stream != Job.Source || Owner.StreamPinned || !Owner.CanReloadFromFile() || !Owner.GetLoadedStaticView() ||
			Job.Mip != Source.Desired || (Job.Mip > Source.Resident && !Source.Visible && Source.Pixels > 0.f) ||
			(!Source.UI && Job.Mip < Source.Resident && Now - Source.LastSeen > KeepFine && Now - Source.LastForecast > KeepFine))
		{
			Job.Result.reset();
			continue;
		}
		auto* Surface = Job.Result ? GRHI->CreateTextureFromMemory(Job.Result.get(), 0, RHITextureDesc{}) : nullptr;
		if (Surface)
		{
			Job.Result.release();
		}
		auto* View = Surface ? GRHI->CreateShaderResourceView(Surface, nullptr) : nullptr;
		if (View)
		{
			// Publish both handles together. surface_set would mark the DDS as external.
			auto* PreviousView = std::exchange(Owner.m_pSRView, View);
			auto* PreviousSurface = std::exchange(Owner.pSurface, Surface);
			D3D11Memory::TrackRetiredTexture(*static_cast<ID3D11Texture2D*>(PreviousSurface->GetRawTexture()), Source.Bytes[Source.Resident]);
			_RELEASE(PreviousView);
			_RELEASE(PreviousSurface);
			const u32 Bytes = Source.Bytes[Job.Mip];
			Owner.flags.MemoryUsage = Bytes;
			Used = Used - Source.Bytes[Source.Resident] + Bytes;
			if (Source.Predicted && Job.Mip < Source.Resident)
			{
				++Prefetched;
			}
			Source.Resident = Job.Mip;
			Source.LastFailure = 0;
			Uploaded += Bytes;
			++Swaps;
		}
		else
		{
			_RELEASE(Surface);
			Source.LastFailure = Now;
			++Failures;
			Msg("! Texture streaming: failed to load mip %u of %s", Job.Mip, *Source.Path);
		}
		const float TimeLimit = g_TextureFrameBudget && FrameCost > g_TextureFrameBudget ? 0.00025f : 0.001f;
		if (Timer.GetElapsed_sec() >= TimeLimit)
		{
			break;
		}
	}
	if (Published == Batch.size())
	{
		Batch.clear();
		Published = 0;
		Work.store(State::Idle, std::memory_order_release);
	}
}

void TextureStreamer::RegisterModels()
{
	auto* Resources = dxRenderDeviceRender::Instance().Resources;
	xrCriticalSectionGuard Guard(Resources->creationGuard);
	for (const auto& [Name, Texture] : Resources->m_textures)
	{
		if (!Texture->StreamWorld && !Texture->StreamPinned && Texture->Stream && IsModelTexture(Name))
		{
			Track(*Texture);
		}
	}
}

void TextureStreamer::Update()
{
	// Precached model libraries include materials that may never be drawn.
	// Enrol only validated DDS sources, once loading threads have finished.
	if (!ModelsRegistered && (!WarmupStarted || !Device.dwPrecacheFrame))
	{
		// Release unused model mips during the camera sweep. The second
		// scan includes any models first bound during that sweep.
		RegisterModels();
		WarmupStarted = true;
		ModelsRegistered = !Device.dwPrecacheFrame;
	}
	const u32 Now = Device.dwTimeContinual;
	if (LastUpdate && Now - LastUpdate < 100 && !Device.dwPrecacheFrame)
	{
		FrameCost += (float(Now - LastUpdate) - FrameCost) * 0.2f;
	}
	LastUpdate = Now;
	Projection = float(RCache.get_height()) * std::abs(Device.mProject._22);
	// A single acquire decides ownership for this frame. Loading can become
	// Ready at any time, but only the render thread can return it to Idle.
	const auto Current = Work.load(std::memory_order_acquire);
	if (Current == State::Loading)
	{
		return;
	}
	if (Current == State::Ready)
	{
		Publish(Now);
		if (!Batch.empty())
		{
			return;
		}
	}
	if (!LastPlan || Now - LastPlan >= PlanInterval || (Urgent && Now - LastPlan >= 16))
	{
		Urgent = false;
		Plan(Now);
	}
	Submit();
}

void TextureStreamer::Dump() const
{
	Msg("* [R4 planner] retention_ms=%u frame_ms=%.2f batch_limit=%u inventory_MiB=%.2f", EffectiveRetention, FrameCost, BatchLimit, double(IconBytes) / MiB);
	Msg("* R4 texture streaming: %u active / %zu tracked, %.1f / %.1f MiB, %zu pending, %zu in batch, %u swaps, %.1f MiB uploaded, %u failures, %u prefetched",
		Active,
		Tracked.size(),
		double(Used) / MiB,
		double(Budget) / MiB,
		Pending.size(),
		Batch.size() - Published,
		Swaps,
		double(Uploaded) / MiB,
		Failures,
		Prefetched);
}
