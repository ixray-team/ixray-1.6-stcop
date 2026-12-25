/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#include "stdafx.h"
#include "ixr.h"
#include "xrRender_console.h"
#include "dxRenderDeviceRender.h"
#include "ShaderConstants.h"
#include "../../xrEngine/IGame_Level.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "dxEnvironmentRender.h"
#include "AmbientCubeLevel.h"
#include "DetailManager.h"
#include "r__types.h"
#include "../../../shaders/common/debug_view.hlsli"

namespace
{
// The grid by g_VolumetricFog: its layers of depth and how far it reaches at most (m view depth). It ends at the
// weather's fog_far, where the air closes, or at this where that is further: past the grid the sun in the air has no
// shadow, and the shafts of far hills and buildings (the heightfield's shadows) were all out there. The layers are as
// many to an e-fold of depth as 64 and 128 were to 128 and 256 m. Across and down it has a froxel every
// r_vfog_pixel_size pixels of the view
struct Grid
{
	u32 Depth;
	float Distance;
};

constexpr Grid Grids[] = { { 0, 0.0f }, { 80, 512.0f }, { 144, 1024.0f } };

// Device is a macro NriDevice.h does not survive: the editors are asked before it is taken away
bool IsEditor()
{
	return Device.IsEditorMode();
}
} // namespace

#include "ixr_fullscreen_pass.h"

#undef Device
#include "../../xrRHI/Nri/NriDevice.h"

VolumetricFog::~VolumetricFog()
{
	Destroy();
}

void VolumetricFog::Destroy()
{
	for (nri::Descriptor** View : { &MediaWrite, &IntegralWrite, &HistoryWrite[0], &HistoryWrite[1] })
	{
		if (*View && GRHI && GRHI->Nri)
		{
			GRHI->Nri->Retire(*View);
		}

		*View = nullptr;
	}

	for (ref_texture* Volume : { &Media, &Integral, &History[0], &History[1] })
	{
		if (*Volume)
		{
			(*Volume)->surface_set(nullptr);
			*Volume = nullptr;
		}
	}

	Debug = nullptr;
	Seen[0] = nullptr;
	Seen[1] = nullptr;
	Column = nullptr;
	HistoryIndex = 0;
	HistoryFrame = u32(-1);
	HasSun = false;
	PrevViewProject.identity();
	PrevDepth.set(1.0f, 2.0f, 1.0f, 1.0f);
	DepthPass = nullptr;
	SpreadPass = nullptr;
	HasLobes = false;
	Lobes[0] = nullptr;
	Lobes[1] = nullptr;
	Capture[0] = nullptr;
	Capture[1] = nullptr;
	LobesPass = nullptr;
	LobesFrame = u32(-1);
	LobesIndex = 0;
	Inject = nullptr;
	Integrate = nullptr;
	DebugPass = nullptr;
	ApplyPass = nullptr;
	Width = Height = Depth = 0;
	Frame = DebugFrame = u32(-1);
	FailedGrid = 0;
	IsClear = false;
}

bool VolumetricFog::IsDrawn() const
{
	return Frame == RFrame.dwFrame && Integral;
}

CTexture* VolumetricFog::Integrated() const
{
	return Integral._get();
}

ref_texture VolumetricFog::DebugSlice() const
{
	return DebugFrame == RFrame.dwFrame && Debug ? Debug->pTexture : ref_texture();
}

bool VolumetricFog::Make(u32 GridWidth, u32 GridHeight, u32 GridDepth)
{
	Destroy();
	RHITextureDesc Desc;
	Desc.Width = GridWidth;
	Desc.Height = GridHeight;
	Desc.Depth = GridDepth;
	Desc.Format = ERHI_FORMAT::R16G16B16A16_FLOAT;
	Desc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE | ERHI_BIND_FLAG::UNORDERED_ACCESS;
	Media.create("$user$vfog_media");
	Media->Make(Desc, nullptr);
	Integral.create("$user$vfog_integrated");
	Integral->Make(Desc, nullptr);
	// The views the passes write through live as long as the volumes: made every frame, two descriptors a frame retired
	MediaWrite = Media->Resource().VolumeStorageView(0);
	IntegralWrite = Integral->Resource().VolumeStorageView(0);

	// The history: a byte a froxel
	Desc.Format = ERHI_FORMAT::R8_UNORM;

	for (u32 Index = 0; Index < 2; ++Index)
	{
		History[Index].create(Index ? "$user$vfog_history1" : "$user$vfog_history0");
		History[Index]->Make(Desc, nullptr);
		HistoryWrite[Index] = History[Index]->Resource().VolumeStorageView(0);
	}

	if (!MediaWrite || !IntegralWrite || !Media->BoundView() || !Integral->BoundView() || !HistoryWrite[0] || !HistoryWrite[1] || !History[0]->BoundView() || !History[1]->BoundView())
	{
		Msg("! Volumetric fog: its %ux%ux%u volumes could not be made, the frame keeps the distance fog", GridWidth, GridHeight, GridDepth);
		Destroy();
		return false;
	}

	Inject = DEV->_CreateCS("vfog_inject");
	Integrate = DEV->_CreateCS("vfog_integrate");
	DebugPass = DEV->_CreateCS("vfog_debug");
	ApplyPass.create("vfog_apply");
	LobesPass = DEV->_CreateCS("vfog_lobes");
	DepthPass = DEV->_CreateCS("vfog_depth");
	SpreadPass = DEV->_CreateCS("vfog_spread");
	Capture[0] = DEV->_CreateTexture(r2_RT_env_fwd);
	Capture[1] = DEV->_CreateTexture(r2_RT_env_temp);
	Width = GridWidth;
	Height = GridHeight;
	Depth = GridDepth;
	Msg("* Volumetric fog: %ux%ux%u froxels", Width, Height, Depth);
	return true;
}

// The air of the weather, even through the grid from its fog_near on, closed at its fog_far and lit by the light around:
// the colour of its fog and the mean of its sky, one colour all over the view, and near the eye what the cube the
// reflections keep around it holds (vfog_lobes); and by the sun through its cascades and the frame's lamps through
// their maps, more of them scattered forward (vfog_inject). The distance fog's reach, laid by how much air there is in
// front of a point rather than by a ramp.
// The height of the air comes in a later stage
// (docs/engine/volumetric-fog.md)
void VolumetricFog::Render(GfxCmdList& Cmd)
{
	CBVolumetricFog& Block = Cmd.Constants.Write<CBVolumetricFog>();
	Block.vfog_grid.w = 0.0f;
	const u32 Tier = std::min<u32>(g_VolumetricFog, u32(std::size(Grids)) - 1);
	// The view's size as the passes over the frame's colour have it, and the lamps' tiles (DispatchLightTiles): whatever
	// drew last may have left a shadow map's on Cmd
	const ref_rt& Colour = RImplementation.Target->rt_Generic_0;
	const u32 ViewWidth = Colour ? Colour->ViewWidth() : 0;
	const u32 ViewHeight = Colour ? Colour->ViewHeight() : 0;

	if (!Tier || ForwardShadingQuality() < 1 || !g_pGameLevel || IsEditor() || !RFrame.HasEnv() || ViewWidth < 1 || ViewHeight < 1)
	{
		// Turned off, the fog keeps no volumes, and a grid that could not be made is asked for again once it is back on:
		// what took the memory may be gone. Kept through that, the fog stayed off until the view changed its size
		if (!Tier)
		{
			if (Width)
			{
				Destroy();
			}

			FailedGrid = 0;
		}

		return;
	}

	// A froxel covers the same count of pixels at any size of the view: a grid of one size stood twice as coarse at
	// twice the resolution. No more than 512 across and down, 37.7 million froxels of 8 bytes in each volume at 144 layers
	const Grid& Tiered = Grids[Tier];
	const u32 Pixels = u32(std::clamp(g_VFogPixelSize, 4, 32));
	const struct
	{
		u32 Width;
		u32 Height;
		u32 Depth;
		float Distance;
	} Wanted = { std::clamp((ViewWidth + Pixels - 1) / Pixels, 16u, 512u), std::clamp((ViewHeight + Pixels - 1) / Pixels, 9u, 512u), g_VFogSlices ? g_VFogSlices : Tiered.Depth, Tiered.Distance };

	if (Width != Wanted.Width || Height != Wanted.Height || Depth != Wanted.Depth)
	{
		// A grid that could not be made is not asked for again; another size is
		const u64 Key = u64(Wanted.Width) | u64(Wanted.Height) << 16 | u64(Wanted.Depth) << 32;

		if (FailedGrid == Key)
		{
			return;
		}

		if (!Make(Wanted.Width, Wanted.Height, Wanted.Depth))
		{
			FailedGrid = Key;
			return;
		}
	}

	// Without its pass over the opaque colour the surfaces, which leave the fog to it, would go clear
	if (!Inject || !Integrate || !ApplyPass)
	{
		return;
	}

	const CEnvDescriptorMixer& Env = RFrame.Env();
	// The grid ends no further than the weather's fog_far, where nothing is left of a point: layers past it were layers
	// nothing showed, and the ones in front of it stand closer together for them
	const float Far = std::max(std::min(g_VFogDistance > 0.0f ? g_VFogDistance : Wanted.Distance, Env.fog_far), 8.0f);
	const float Near = std::clamp(g_VFogNear, 0.1f, Far * 0.25f);
	const float Span = std::log(Far / Near);
	// The air starts at the weather's fog_near, where the distance fog started. From there it is as thick as leaves a
	// fiftieth of a point at fog_far through it in the weather's densest fog, half as thick in its clearest: the
	// distance fog reached its colour there whatever its density. Begun at the eye, the air of a room hid its walls
	const float Start = std::clamp(Env.fog_near, 0.0f, std::max(Env.fog_far, 0.0f));
	const float Density = std::clamp(Env.fog_density, 0.0f, 1.0f);
	const float Extinction = std::log(50.0f) * (0.5f + 0.5f * Density) / std::max(Env.fog_far - Start, 1.0f) * g_VFogDensityScale;
	// The light the air scatters is one colour all over the view, the weather's fog colour: the light around reaches
	// a point of the air from every side. Taken from the sky each column looks at, the fog showed the sky through
	// the level, as handing a far point to the sky behind it did
	// Nothing is left of a point at the weather's fog_far, where the view ends: the air closes over the last fifth
	// of the way there, as the distance fog hid the edge of the level whole
	const float End = std::max(Env.fog_far, Start + 1.0f);
	// No sooner than the air starts: closed in front of it, a point no air stood before was dimmed
	const float Closing = std::max(std::min(0.2f * End, End - Start), 1.0f);
	// The sky's light around a point of the air under an open sky: the mean colour of the weather's ambient cubes, which
	// light the level's surfaces, as the sky is drawn from its own (by sky_color, a fifth brighter), over the whole
	// sphere with the ground dark. One colour all over the view, as the fog's is; measured when the weather loads
	// The procedural sky's own mean, with the clouds of r_clouds in it, as far as it stands for the weather's
	const LightUnits& Units = RImplementation.Units;
	Fvector3 Sky;
	Fvector3 FarLight;
	const Fvector3 Fog = LightUnits::Decode(Env.fog_color);

	// With the one unit of light (LightUnits) the fog's colour is a hue of that light: added to it, it lit the air twice
	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		Sky[Channel] = Units.Sky[Channel] * 5.0f / 6.0f * g_VFogIblScale * (1.0f + (Units.FogTint[Channel] - 1.0f) * Units.Share);
		FarLight[Channel] = Fog[Channel] * g_VFogAmbientScale * (1.0f - Units.Share) + Sky[Channel] * (1.0f + (g_VFogAmbientScale - 1.0f) * Units.Share);
	}

	// Far off the air is lit as the sky over the horizon is, brighter and warmer towards the sun: with one colour all
	// round, the edge of the level was as dull against a sunset as away from it. Three terms round the horizon, no
	// picture of the sky: read along each pixel's ray it showed through the level. The weather's fog colour gives it half
	// of its own hue. Under a closed cover of clouds there is no such horizon, and the one colour stays
	Fvector3 Rim[3] = {};
	float RimShare = 0.0f;

	if (g_VFogHorizon > 0.0f && g_VFogIblScale > 0.0f)
	{
		RimShare = RImplementation.Sky.Horizon(Rim) * std::min(g_VFogHorizon, 1.0f);
		const float Cover = RImplementation.Clouds.IsReplacing() ? RImplementation.Clouds.Cloudiness() : Env.CloudCover;
		const float Closed = std::clamp((Cover - 0.5f) / 0.4f, 0.0f, 1.0f);
		RimShare *= 1.0f - Closed * Closed * (3.0f - 2.0f * Closed);
		const float Scale = g_VFogIblScale * ProceduralSky::Flash(Env) * (1.0f + (g_VFogAmbientScale - 1.0f) * Units.Share);

		for (u32 Channel = 0; Channel < 3; ++Channel)
		{
			for (Fvector3& Term : Rim)
			{
				Term[Channel] *= Units.FogTint[Channel] * Scale;
			}
		}
	}

	const Fmatrix& Project = RFrame.mProject;
	Fmatrix InvView;
	InvView.invert(RFrame.mView);

	if (!std::isfinite(Extinction) || !std::isfinite(Span) || Project._11 == 0.0f || Project._22 == 0.0f)
	{
		return;
	}

	const u32 Slice = g_VFogDebugSlice >= 0 ? std::min(u32(g_VFogDebugSlice), Depth - 1) : 0;
	Block.vfog_inv_view = InvView;
	Block.vfog_grid.set(float(Width), float(Height), float(Depth), 1.0f);
	Block.vfog_depth.set(Near, Far, Span, float(g_VFogDebugSun));
	Block.vfog_ray.set(1.0f / Project._11, 1.0f / Project._22, std::clamp(g_VFogSky, 0.0f, 1.0f), float(Slice));
	Block.vfog_screen.set(1.0f / float(ViewWidth), 1.0f / float(ViewHeight), std::clamp(g_VFogDither, 0.0f, 4.0f), std::clamp(g_VFogSpread, 0.0f, 1.0f));
	Block.vfog_medium.set(Extinction, Start, float(std::clamp(g_VFogSunSamples, 1, 8)), float(std::clamp(g_VFogLampSamples, 1, 4)));
	Block.vfog_scatter.set(FarLight.x, FarLight.y, FarLight.z, std::clamp(g_VFogDensityScale, 0.0f, 1.0f));
	Block.vfog_tail_medium.set(Extinction, End, 1.0f / Closing, g_VFogCubic ? 1.0f : 0.0f);
	Block.vfog_sky.set(Sky.x, Sky.y, Sky.z, g_VFogLocalRadius);
	// Whole from half of the way to fog_far on: near the eye the air is lit as what stands in it
	Block.vfog_horizon.set(Rim[0].x, Rim[0].y, Rim[0].z, RimShare);
	Block.vfog_horizon_sun.set(Rim[1].x, Rim[1].y, Rim[1].z, 2.0f / End);
	Block.vfog_horizon_turn.set(Rim[2].x, Rim[2].y, Rim[2].z, std::clamp(g_VFogThin, 0.0f, 1.0f) / std::max(g_VFogTop, 1.0f));
	// The sun and a lamp light a surface that faces them by their colour doubled and decoded, with no division by pi:
	// air that scatters evenly sends a quarter of that to the eye (pi over the sphere's four pi), times the phase
	const float Lamps = 0.25f * g_VFogLocalScale;
	// No sun in the air without its cascades (r_shadow_quality off): past them a point is taken as lit, and with none
	// the sun stood in every room
	const auto Sun = [](float Value) { return g_RenderFeatures.SunShadows ? LightUnits::Decode(Value * ps_r2_sun_lumscale) * 0.25f * g_VFogSunScale : 0.0f; };
	Block.vfog_local.set(0.0f, 0.0f, g_VFogIblScale, Lamps);
	Block.vfog_sun.set(Sun(Env.sun_color.x), Sun(Env.sun_color.y), Sun(Env.sun_color.z), std::clamp(g_VFogAnisotropy, 0.0f, 0.9f));
	// Light that goes through thick air turns many times on its way and comes from all round: past the density of a
	// weather that shows some 330 m the phase evens out, by e every 1 / r_vfog_even per metre of extinction more. Below it
	// the glow round the sun is as r_vfog_anisotropy has it
	Block.vfog_dense.set(std::max(g_VFogEven, 0.0f), 0.012f, std::clamp(g_VFogAmbientShade, 0.0f, 1.0f), 0.0f);

	// The billows of the air: the clouds' noise, made with or without them, thickens and thins what the froxels hold
	// (vfog_billows). The global wind carries it, by what it did each frame and never by the time played times the wind
	// of now, and it rises a tenth as fast, so the billows change as they go. The wind around the eye, where the grass
	// has composed one, is set in Light. Carried no further than a repeat of the noise
	{
		const CDetailManager* const Details = RImplementation.GetDetails();
		const Fvector2 Wind = Details ? Details->Wind.Weather : Fvector2();
		const float Size = std::clamp(g_VFogNoiseSize, 8.0f, 512.0f);

		if (Frame != RFrame.dwFrame)
		{
			const float Way = std::max(g_VFogNoiseSpeed, 0.0f) * std::clamp(RFrame.fTimeDelta, 0.0f, 0.25f);
			const auto Wrap = [Size](float Value) { return Value - Size * std::floor(Value / Size); };
			NoiseDrift.set(Wrap(NoiseDrift.x + Wind.x * Way), Wrap(NoiseDrift.y + 0.1f * Wind.magnitude() * Way), Wrap(NoiseDrift.z + Wind.y * Way));
		}

		const bool HasNoise = g_VFogNoise > 0.0f && RImplementation.Clouds.NoiseFor(Cmd);
		Block.vfog_noise.set(HasNoise ? std::min(g_VFogNoise, 2.0f) : 0.0f, 1.0f / Size, 0.0f, 0.25f * Size);
		Block.vfog_noise_drift.set(NoiseDrift.x, NoiseDrift.y, NoiseDrift.z, 0.0f);
		Block.vfog_wind.set(0.0f, 0.0f, 0.0f, 0.0f);
	}
	// The air takes the sun this frame: its shadow is looked up and what reached a froxel is a share to keep
	HasSun = Block.vfog_sun.x + Block.vfog_sun.y + Block.vfog_sun.z > 0.0f;
	// The air in front of fog_near is the same air, r_vfog_haze of it: not a layer of its own, which stood twice where the
	// weather brings fog_near to the eye (fog_density 1). The low air thins with height from its base up. A lamp and
	// the sun are scattered by no less than r_vfog_beam and r_vfog_beam_sun, so a beam shows in air too thin to hide
	// anything; r_vfog_density_scale scales all of it. Not by a light the air does not take this frame: its least
	// extinction made air in front of fog_near, where the points of the other light were then placed, of no light at all
	const float Haze = std::clamp(g_VFogHaze, 0.0f, 1.0f);
	const float Ground = std::max(g_VFogGroundDensity, 0.0f) * g_VFogDensityScale;
	const float Beam = Lamps > 0.0f ? std::max(g_VFogBeam, 0.0f) * g_VFogDensityScale : 0.0f;
	const float BeamSun = HasSun ? std::max(g_VFogBeamSun, 0.0f) * g_VFogDensityScale : 0.0f;
	const bool HasNearAir = Haze > 0.0f || Ground > 0.0f || Beam > 0.0f || BeamSun > 0.0f;
	Block.vfog_air.set(Haze, Beam, std::max(g_VFogTop, 1.0f), HasNearAir ? 0.0f : Start);
	Block.vfog_ground.set(Ground, g_VFogGroundBase, 1.0f / std::max(g_VFogGroundHeight, 0.1f), BeamSun);

	// What of the sun reached a froxel is kept over frames, a point of the froxel a frame (vfog_inject): the share kept
	// falls by e every r_vfog_temporal_time seconds, at any frame rate. None of it after a frame without the fog, a new
	// grid or a cut of the camera, nor after a frame the air took no sun in (Light), which wrote every froxel as
	// reached: the sun back on, a room showed it through its roof for as long as the history holds. None either once
	// r_vfog_debug_sun picks another of the sun's shadows, or the sun has turned by more than a degree since the frame
	// before (the time of day set by hand): what was kept is another shadow's. Nothing of the lamps is kept.
	// .w: 1 the fixed points are shifted every frame (r_vfog_jitter)
	Fvector3 SunWay = Env.sun_dir;
	SunWay.normalize_safe();
	const bool IsSunSame = PrevSunSource == g_VFogDebugSun && PrevSunWay.dotproduct(SunWay) > 0.9998f;
	PrevSunSource = g_VFogDebugSun;
	PrevSunWay = SunWay;
	const bool IsKept = g_VFogTemporal && HistoryFrame + 1 == RFrame.dwFrame && !RFrame.IsCameraCut() && IsSunSame;
	const float Keep = IsKept ? std::min(std::exp(-RFrame.fTimeDelta / std::clamp(g_VFogTemporalTime, 0.03f, 0.5f)), 0.99f) : 0.0f;
	IsClear = Extinction <= 0.0f && Ground <= 0.0f;
	Block.vfog_prev_view_project = PrevViewProject;
	Block.vfog_prev_depth = PrevDepth;
	Block.vfog_temporal.set(Keep, float(RFrame.dwFrame & 15u), float(g_VFogShadowFilter), g_VFogJitter ? 1.0f : 0.0f);
	PrevViewProject.mul(RFrame.mProject, RFrame.mView);
	PrevDepth.set(Near, Far, Span, HasNearAir ? 0.0f : Start);

	NriPass& Nri = RImplementation.NriPasses;

	// The light near the eye from the cube the reflections keep around it, the frame before's: six lobes settled over
	// frames. Without the cube (r_offscreen_reflection_quality off, its first frames) the air keeps the far light
	bool IsLocal = false;

	// None in the frame of a cut: the cube is the old place's, and with the history dropped it was all the air had
	if (!IsClear && !RFrame.IsCameraCut() && g_VFogIblScale > 0.0f && g_VFogLocalRadius > 0.0f && LobesPass && RImplementation.HasReflectionCube() && RImplementation.ReflectionCube)
	{
		for (u32 Index = 0; Index < 2; ++Index)
		{
			if (!Lobes[Index])
			{
				Lobes[Index].create(Index ? "$user$vfog_lobes1" : "$user$vfog_lobes0", 6, 2, ERHI_FORMAT::R16G16B16A16_FLOAT, 1, CRT::USE_UAV_FLAG);
			}
		}

		NriBinding Reads[3];
		u32 ReadCount = 0;

		for (u32 Index = 0; Index < 2; ++Index)
		{
			if (CTexture* Texture = Capture[Index]._get())
			{
				if (nri::Descriptor* View = Texture->BoundView())
				{
					Reads[ReadCount++] = { Index, nullptr, 0, View };
				}
				else if (Texture->pSurface)
				{
					Reads[ReadCount++] = { Index, Texture->pSurface };
				}
			}
		}

		if (ReadCount == 2 && Lobes[0]->pSurface && Lobes[1]->pSurface)
		{
			GPU_EVENT(vfog_lobes);
			const u32 To = LobesIndex ^ 1u;
			// A frame without them drops their history: the eye may be elsewhere. Kept by the time, 0.9 of it at 60 frames a
			// second
			const float Held = LobesFrame + 1 == RFrame.dwFrame ? std::exp(-RFrame.fTimeDelta / 0.16f) : 0.0f;
			Block.vfog_local.set(1.0f, Held, g_VFogIblScale, Lamps);
			Reads[2] = { 2, Lobes[LobesIndex]->pSurface };
			const NriBinding Write = { 0, Lobes[To]->pSurface };

			if (Nri.Dispatch(Cmd, LobesPass._get(), Reads, 3, &Write, 1, 1, 1, 1))
			{
				LobesIndex = To;
				LobesFrame = RFrame.dwFrame;
				IsLocal = true;
			}
			else
			{
				Block.vfog_local.set(0.0f, 0.0f, g_VFogIblScale, Lamps);
			}
		}
	}

	HasLobes = IsLocal;
	Frame = RFrame.dwFrame;

	// Air with no extinction is no grid from the frame's start: nothing lays or reads one (Apply), and a debug view of
	// what the air lets through, which the surfaces draw before Apply, showed the grid of the last frame that had air
	if (IsClear)
	{
		Block.vfog_grid.w = 3.0f;
	}
}

// The froxels' passes, once the depth of everything opaque is in rt_Position: how deep each column of the grid is seen,
// the air's light, the march along the view, the debug slice. A point of a froxel is not taken behind what the eye sees
// in front of it, and a froxel no pixel reads is not lit: placed before the frame had a depth, a froxel a wall cuts
// through took the light behind the wall and showed it on the wall, a froxel at a time. False: a pass NRI turned down
bool VolumetricFog::Light(GfxCmdList& Cmd)
{
	NriPass& Nri = RImplementation.NriPasses;
	CRenderTarget& Target = *RImplementation.Target;

	for (u32 Index = 0; Index < 2; ++Index)
	{
		if (!Seen[Index])
		{
			// Of the nine columns and of the twenty-five
			Seen[Index].create(Index ? "$user$vfog_depth1" : "$user$vfog_depth0", Width, Height, ERHI_FORMAT::R32G32_FLOAT, 1, CRT::USE_UAV_FLAG);
		}
	}

	if (!Column)
	{
		Column.create("$user$vfog_column", Width, Height, ERHI_FORMAT::R32_FLOAT, 1, CRT::USE_UAV_FLAG);
	}

	// This frame's depth and history go where the ones of two frames ago are
	const u32 To = HistoryIndex ^ 1u;

	if (!DepthPass || !SpreadPass || !Seen[0]->pSurface || !Seen[1]->pSurface || !Column->pSurface || !Target.rt_Position || !Target.rt_Position->pSurface)
	{
		return false;
	}

	bool IsRecorded = false;

	{
		GPU_EVENT(vfog_depth);
		const NriBinding Read = { 0, Target.rt_Position->pSurface };
		const NriBinding Write = { 0, Column->pSurface };
		// A group a column: its threads share the column's pixels out
		IsRecorded = Nri.Dispatch(Cmd, DepthPass._get(), &Read, 1, &Write, 1, Width, Height, 1);
	}

	if (IsRecorded)
	{
		// The deepest of the columns around each, once a column: vfog_inject asked it of every froxel
		GPU_EVENT(vfog_spread);
		const NriBinding Read = { 0, Column->pSurface };
		const NriBinding Write = { 0, Seen[To]->pSurface };
		IsRecorded = Nri.Dispatch(Cmd, SpreadPass._get(), &Read, 1, &Write, 1, (Width + 7) / 8, (Height + 7) / 8, 1);
	}

	if (!IsRecorded)
	{
		return false;
	}

	{
		GPU_EVENT(vfog_inject);
		// What lights the air and what hides it: the lobes, the columns' depth, the frame's depth, the history and the
		// columns' depth of the frame before, the lamps' tiles, the
		// heightfield, the sun's cascades, the clouds' shadow, the lamps' atlas, their records and what the spots project, by the registers
		// of surface_light.hlsli
		static const u32 ProjectorSlots[8] = { 36, 38, 39, 41, 42, 43, 44, 45 };
		NriBinding Reads[13 + std::size(ProjectorSlots)];
		u32 ReadCount = 0;
		const auto Read = [&](u32 Slot, IRHISurface* Surface, nri::Descriptor* View = nullptr)
		{
			if (Surface || View)
			{
				Reads[ReadCount++] = { Slot, View ? nullptr : Surface, 0, View };
			}
		};
		Read(0, HasLobes ? Lobes[LobesIndex]->pSurface : nullptr);
		Read(1, Seen[To]->pSurface);
		Read(2, Target.rt_Position->pSurface);
		Read(3, nullptr, History[HistoryIndex]->BoundView());
		Read(4, Seen[HistoryIndex]->pSurface);
		Read(48, Target.rt_LightTiles ? Target.rt_LightTiles->pSurface : nullptr);
		Read(49, RImplementation.HeightfieldShadows.Shadow());
		Read(50, Target.rt_smap_depth_sun ? Target.rt_smap_depth_sun->pSurface : nullptr);
		Read(51, Target.rt_smap_depth_tex);
		Read(56, nullptr, RImplementation.SurfaceLightRecords);
		Read(60, RImplementation.Clouds.Shadow());

		// The air's billows: the clouds' noise and, by r_vfog_noise_wind, the wind around the eye as the grass last
		// composed it, by which the noise is carried ahead of where the global wind alone has it
		Fvector4 Place = { 0.0f, 0.0f, 0.0f, 0.0f };
		nri::Descriptor* const Wind = g_VFogNoiseWind > 0.0f ? RImplementation.Scene.WindMap(Place) : nullptr;
		CBVolumetricFog& Block = Cmd.Constants.Write<CBVolumetricFog>();
		Block.vfog_wind.set(Place);
		Block.vfog_noise.z = Wind ? g_VFogNoiseWind : 0.0f;
		CTexture* const Noise = RImplementation.Clouds.Noise();
		Read(5, nullptr, Noise ? Noise->BoundView() : nullptr);
		Read(6, nullptr, Wind);

		for (u32 Slot = 0; Slot < std::min(RImplementation.SurfaceProjectors.size(), std::size(ProjectorSlots)); ++Slot)
		{
			CTexture* Texture = RImplementation.SurfaceProjectors[Slot];
			Read(ProjectorSlots[Slot], Texture->pSurface, Texture->BoundView());
		}

		const NriBinding Writes[2] = { { 0, nullptr, 0, MediaWrite, nullptr, false, Media->Resource().Texture }, { 1, nullptr, 0, HistoryWrite[To], nullptr, false, History[To]->Resource().Texture } };
		IsRecorded = Nri.Dispatch(Cmd, Inject._get(), Reads, ReadCount, Writes, 2, (Width + 3) / 4, (Height + 3) / 4, (Depth + 3) / 4);

		if (IsRecorded)
		{
			HistoryIndex = To;
			// A frame the air took no sun in wrote no share of it
			HistoryFrame = g_VFogTemporal && HasSun ? RFrame.dwFrame : u32(-1);
		}
	}

	if (IsRecorded)
	{
		GPU_EVENT(vfog_integrate);
		const NriBinding Read = { 0, nullptr, 0, Media->BoundView() };
		const NriBinding Write = { 0, nullptr, 0, IntegralWrite, nullptr, false, Integral->Resource().Texture };
		IsRecorded = Nri.Dispatch(Cmd, Integrate._get(), &Read, 1, &Write, 1, (Width + 7) / 8, (Height + 7) / 8, 1);
	}

	if (!IsRecorded || g_VFogDebugSlice < 0 || !DebugPass)
	{
		return IsRecorded;
	}

	if (!Debug)
	{
		Debug.create("$user$vfog_debug", Width, Height, ERHI_FORMAT::R16G16B16A16_FLOAT, 1, CRT::USE_UAV_FLAG);
	}

	if (Debug->pSurface)
	{
		GPU_EVENT(vfog_debug);
		const NriBinding Read = { 0, nullptr, 0, g_VFogDebugVolume == 0 ? Media->BoundView() : g_VFogDebugVolume == 1 ? Integral->BoundView() : History[HistoryIndex]->BoundView() };
		const NriBinding Write = { 0, Debug->pSurface };

		if (Nri.Dispatch(Cmd, DebugPass._get(), &Read, 1, &Write, 1, (Width + 7) / 8, (Height + 7) / 8, 1))
		{
			DebugFrame = RFrame.dwFrame;
		}
	}

	return true;
}

// Over the colour by the depth of everything opaque the frame has drawn: the grass, the far cards and the late
// opaque surfaces included, which the depth pass leaves out. Under r_msaa the depth is the window's, the nearest
// sample of each pixel, as the frame's other passes read it. The froxels are lit here, by that depth (Light). The
// colour is left as it is under the two views of the fog, which the surfaces show: fogged over, the grey on a wall was
// no longer what the air lets through
void VolumetricFog::Apply(GfxCmdList& Cmd)
{
	if (!IsDrawn() || !ApplyPass)
	{
		return;
	}

	// Air with no extinction hides nothing and scatters nothing, at any depth: no pass at all, and what blends takes the
	// same from the constants alone (vfog_grid.w = 3, set by Render)
	if (IsClear)
	{
		return;
	}

	GPU_EVENT(vfog_apply);
	CRenderTarget& Target = *RImplementation.Target;
	IRHIDepthStencilView* const SceneDepth = RDepth;

	if (Target.ForwardWindowDepth && Target.s_depth_resolve_ms)
	{
		RDepth = Target.ForwardWindowDepth;
		Target.u_setrt(Cmd, u32(Cmd.GetWidth()), u32(Cmd.GetHeight()), nullptr, nullptr, nullptr, RDepth);
		Cmd.SetPass(Target.s_depth_resolve_ms->E[0]);
		Cmd.SetStencil(false);
		DrawFullscreen(Cmd, 3);
	}

	Target.copy_position();
	RDepth = SceneDepth;
	// The surfaces left their fog to this pass. Where a pass of the froxels was turned down the fog is still laid, as
	// the weather's air with no grid: every point by its distance alone, what blends after it the same (vfog_grid.w = 3)
	const float Laid = Light(Cmd) ? 2.0f : 3.0f;

	// A debug view of anything else shows its own colours, not fogged over. The fog's own two are drawn by the pass:
	// what the surfaces wrote of them is the frame before's
	if (ps_r_debug_view != DebugView_None && ps_r_debug_view != DebugView_VFogTransmittance && ps_r_debug_view != DebugView_VFogSlice)
	{
		Target.u_setrt(Cmd, Target.rt_Generic_0, nullptr, RDepth);
		return;
	}

	Cmd.Constants.Write<CBVolumetricFog>().vfog_grid.w = Laid > 2.5f ? 3.0f : 1.0f;
	Target.u_setrt(Cmd, Target.rt_Generic_0, nullptr, nullptr);
	Cmd.SetPass(ApplyPass->E[0]);
	Cmd.SetStencil(false);
	Cmd.SetTexture(ERHI_SHADER_TYPE::PS, ShaderBindings::Texture("s_vfog"), Integrated());
	DrawFullscreen(Cmd, 3);

	Target.u_setrt(Cmd, Target.rt_Generic_0, nullptr, RDepth);
	Cmd.Constants.Write<CBVolumetricFog>().vfog_grid.w = Laid;
}
