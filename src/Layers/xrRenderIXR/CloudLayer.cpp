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
#include "CloudLayer.h"
#include "xrRender_console.h"
#include "dxRenderDeviceRender.h"
#include "ShaderConstants.h"
#include "../../xrEngine/IGame_Level.h"
#include "../../xrEngine/Environment.h"

namespace
{
constexpr const char* MapName = "shaders\\volumetrics\\cloudlayout";
constexpr const char* ProfileName = "shaders\\volumetrics\\cloud_profile";
constexpr const char* NoiseName = "shaders\\volumetrics\\cloudnoise";
constexpr const char* ErosionName = "shaders\\volumetrics\\nubisnoise";
constexpr u32 NoiseSize = 128;
constexpr u32 NoiseMips = 5;
// The volume of the light in the clouds, over MapSpan and the layer's height
constexpr u32 LightSize = 256;
constexpr u32 LightLayers = 32;
// How much of the world the map covers before it repeats, m, and the largest octave of the noise and that of the fine one
// (clouds.hlsli): the wind's way is wrapped by them. A storm reads the map at twice its size
constexpr float MapSpan = 20000.0f;
constexpr float NoiseSpan = 2000.0f;
constexpr float ErosionSpan = 800.0f;
// The noises are this much lower than they are wide
constexpr float NoiseFlat = 1.7f;
// The wind carries what shapes the clouds at speeds of its own, so that they roll over themselves as they go: how much faster
// than the large forms the fine ones, the noise and what frays the edges go, and how fast the last two rise, as shares of
// the wind's speed. Times r_cloud_roll
constexpr float FineAhead = 0.25f;
constexpr float NoiseAhead = 0.15f;
constexpr float NoiseRise = 0.25f;
constexpr float ErosionAhead = 0.35f;
constexpr float ErosionRise = 0.4f;
// The clouds bend down to the horizon as on a planet sixteen times smaller: a base 700 m up meets the horizon 24 km away,
// where the map is still worth drawing, not 94
constexpr float BendRadius = 400000.0f;
// What a metre of the thickest cloud takes of the light
constexpr float Extinction = 0.04f;
// The shadow's map, as far round the camera as a level's fog lets see
constexpr float ShadowSpan = 6144.0f;
// A ray to the sun goes no flatter than this many metres along for one up (6 degrees): from there on it crosses clouds
// all the way to the horizon
constexpr float FlattestRay = 10.0f;
// The eye went further in a frame than it can walk, m: the map is made whole again
constexpr float DomeJump = 50.0f;
// Nor does a weather that comes in change them so in a frame: their share of the sky, their heights, m, and the cosine
// of the sun's way. Else the parts of a map would not fit each other
constexpr float CoverLeap = 0.05f;
constexpr float HeightLeap = 100.0f;
constexpr float SunLeap = 0.9994f;

// How the clouds of a type are shaped (clouds.hlsli), and what they do to the sky as a whole: measured on the march of
// lighting\cloud_dome.hlsl and on that of the shadow, by these shapes, the map and the profile. With other ones all of it is
// to be measured again
struct CloudType
{
	// How much of the layer they fill, by how much their profile is that of a fuller sky, times what the noise takes, how
	// uneven their base is, how much the map's fine forms tell and how much of the map is read at twice its size
	float Top;
	float Fuller;
	float Erosion;
	float Floor;
	float Fine;
	float Large;
	// How much of the map is to be cloud for them to hide FormCovers of the sky at a thickness of Thick, m, and by which powers
	// thicker and denser ones hide more of it
	float Forms[13];
	float Thick;
	float Rising;
	float Denser;
	// By which power of that share the sun overhead is hidden, how much sooner a lower one is, by how far its ray goes along
	// for one up and by the square of it, and by which power of the thickness that grows
	float Upright;
	float Slanting;
	float Bending;
	float Taller;
	// What a sky full of them sends of the light of the sky, of a low sun and of one overhead, and the share of the sun's
	// that has turned once, by LightCovers
	float OfSky[4];
	float OfLowSun[4];
	float OfHighSun[4];
	float Once[4];
	// The powers by which denser and thicker clouds send less of a sun overhead and of a low one
	float FallHigh[4];
	float FallLow[4];
};

constexpr float FormCovers[] = { 0.0f, 0.05f, 0.1f, 0.2f, 0.3f, 0.4f, 0.5f, 0.6f, 0.7f, 0.8f, 0.9f, 0.97f, 1.0f };
constexpr float LightCovers[] = { 0.1f, 0.5f, 0.9f, 1.0f };
// The powers by which denser and thicker clouds send less of the light of the sky, by the same covers, all types alike
constexpr float FallSky[] = { 0.02f, 0.06f, 0.1f, 0.2f };

// Stratus, stratocumulus, cumulus, storm
constexpr CloudType CloudTypes[] =
{
	{
		0.75f, 0.12f, 0.45f, 0.8f, 0.1f, 0.0f,
		{ 0.212f, 0.262f, 0.304f, 0.36f, 0.4f, 0.435f, 0.465f, 0.494f, 0.522f, 0.554f, 0.59f, 0.634f, 0.68f }, 500.0f, 0.4f, 0.29f, 1.41f, 0.18f, 0.0f, 0.0f,
		{ 0.652f, 0.55f, 0.456f, 0.394f }, { 1.5f, 1.05f, 0.584f, 0.388f }, { 2.55f, 2.27f, 1.93f, 1.62f }, { 0.25f, 0.195f, 0.09f, 0.03f }, { 0.06f, 0.14f, 0.28f, 0.5f }, { 0.1f, 0.3f, 0.55f, 1.3f }
	},
	{
		0.95f, 0.04f, 1.0f, 0.6f, 0.1f, 0.0f,
		{ 0.229f, 0.279f, 0.32f, 0.369f, 0.408f, 0.442f, 0.471f, 0.501f, 0.533f, 0.569f, 0.615f, 0.667f, 0.715f }, 700.0f, 0.42f, 0.28f, 1.48f, 0.17f, 0.0085f, 0.0f,
		{ 0.65f, 0.554f, 0.442f, 0.342f }, { 1.57f, 1.04f, 0.478f, 0.212f }, { 2.46f, 2.16f, 1.74f, 1.21f }, { 0.24f, 0.185f, 0.095f, 0.01f }, { 0.06f, 0.14f, 0.27f, 0.57f }, { 0.1f, 0.3f, 0.45f, 1.6f }
	},
	{
		1.0f, 0.1f, 1.15f, 0.15f, 0.07f, 0.0f,
		{ 0.201f, 0.251f, 0.291f, 0.341f, 0.379f, 0.412f, 0.441f, 0.47f, 0.501f, 0.534f, 0.574f, 0.617f, 0.665f }, 1200.0f, 0.46f, 0.22f, 1.57f, 0.16f, 0.024f, 0.45f,
		{ 0.629f, 0.531f, 0.416f, 0.308f }, { 1.5f, 0.94f, 0.306f, 0.086f }, { 2.14f, 1.83f, 1.41f, 0.86f }, { 0.2f, 0.155f, 0.085f, 0.005f }, { 0.06f, 0.15f, 0.3f, 0.65f }, { 0.1f, 0.3f, 0.6f, 1.8f }
	},
	{
		1.0f, 0.3f, 1.0f, 0.7f, 0.05f, 1.0f,
		{ 0.167f, 0.217f, 0.255f, 0.307f, 0.345f, 0.376f, 0.402f, 0.423f, 0.444f, 0.47f, 0.515f, 0.565f, 0.61f }, 2600.0f, 0.47f, 0.13f, 1.64f, 0.2f, 0.025f, 1.0f,
		{ 0.54f, 0.448f, 0.355f, 0.291f }, { 1.34f, 0.74f, 0.193f, 0.07f }, { 1.6f, 1.25f, 0.87f, 0.6f }, { 0.145f, 0.115f, 0.055f, 0.01f }, { 0.1f, 0.22f, 0.4f, 0.75f }, { 0.1f, 0.3f, 0.6f, 1.7f }
	},
};

// A table's value between its entries
template <size_t Count>
float ReadTable(const float (&Places)[Count], const float (&Values)[Count], float Place)
{
	size_t Index = 1;

	while (Index + 1 < Count && Places[Index] < Place)
	{
		++Index;
	}

	const float Way = std::clamp((Place - Places[Index - 1]) / (Places[Index] - Places[Index - 1]), 0.0f, 1.0f);
	return Values[Index - 1] + (Values[Index] - Values[Index - 1]) * Way;
}

// Whether a light or a share of one has changed in a frame by more than two parts of the dome may differ by: a tenth, and
// next to no light at all does not count
bool IsJump(float Before, float After)
{
	return std::abs(After - Before) > 0.1f * std::max(std::abs(Before), std::abs(After)) + 0.0005f;
}

bool IsJump(const Fvector4& Before, const Fvector4& After)
{
	return IsJump(Before.x, After.x) || IsJump(Before.y, After.y) || IsJump(Before.z, After.z);
}

// Device is a macro NriDevice.h does not survive: the editors are asked before it is taken away
bool IsEditor()
{
	return Device.IsEditorMode();
}
} // namespace

#undef Device
#include "../../xrRHI/Nri/NriDevice.h"

#include <NRI.h>

CloudLayer::~CloudLayer()
{
	Destroy();
}

void CloudLayer::Destroy()
{
	DropMaps();

	for (MippedNoise* Volume : { &LargeNoise, &FineNoise })
	{
		for (nri::Descriptor* View : Volume->Writes)
		{
			if (View && GRHI && GRHI->Nri)
			{
				GRHI->Nri->Retire(View);
			}
		}

		if (Volume->Volume)
		{
			Volume->Volume->surface_set(nullptr);
		}

		*Volume = {};
	}

	if (LightWrite && GRHI && GRHI->Nri)
	{
		GRHI->Nri->Retire(LightWrite);
	}

	LightWrite = nullptr;

	if (LightVolume)
	{
		LightVolume->surface_set(nullptr);
		LightVolume = nullptr;
	}

	Map = nullptr;
	Profile = nullptr;
	LightPass = nullptr;
	LightLayer = -1;
	IsLightMade = false;
	ShadowPass = nullptr;
	DomePass = nullptr;
	IsOn = false;
	HasFailed = false;
	HasNoNoise = false;
}

void CloudLayer::DropMaps()
{
	for (u32 Index = 0; Index < std::size(Domes); ++Index)
	{
		for (nri::Descriptor** View : { &DomeWrites[Index], &TakenWrites[Index] })
		{
			if (*View && GRHI && GRHI->Nri)
			{
				GRHI->Nri->Retire(*View);
			}

			*View = nullptr;
		}

		for (ref_texture* Texture : { &Domes[Index], &Takens[Index] })
		{
			if (*Texture)
			{
				(*Texture)->surface_set(nullptr);
				*Texture = nullptr;
			}
		}
	}

	ShadowMap = nullptr;
	HasOld = false;
	HasLast = false;
	IsTileMade = false;
}

bool CloudLayer::MakeMaps()
{
	RHITextureDesc Desc;
	Desc.Width = Detail.DomeSize;
	Desc.Height = Detail.DomeSize;
	Desc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE | ERHI_BIND_FLAG::UNORDERED_ACCESS;
	static constexpr const char* DomeNames[] = { "$user$cloud_dome0", "$user$cloud_dome1", "$user$cloud_dome2" };
	static constexpr const char* TakenNames[] = { "$user$cloud_taken0", "$user$cloud_taken1", "$user$cloud_taken2" };
	bool IsMade = true;

	for (u32 Index = 0; Index < std::size(Domes) && IsMade; ++Index)
	{
		Desc.Format = ERHI_FORMAT::R16G16B16A16_FLOAT;
		Domes[Index].create(DomeNames[Index]);
		Domes[Index]->Make(Desc, nullptr);
		DomeWrites[Index] = Domes[Index]->Resource().VolumeStorageView(0);
		Desc.Format = ERHI_FORMAT::R16_FLOAT;
		Takens[Index].create(TakenNames[Index]);
		Takens[Index]->Make(Desc, nullptr);
		TakenWrites[Index] = Takens[Index]->Resource().VolumeStorageView(0);
		IsMade = DomeWrites[Index] && Domes[Index]->BoundView() && TakenWrites[Index] && Takens[Index]->BoundView();
	}

	ShadowMap.create(r2_RT_cloud_shadow, Detail.ShadowSize, Detail.ShadowSize, ERHI_FORMAT::R16_FLOAT, 1, CRT::USE_UAV_FLAG);
	return IsMade && ShadowMap->pSurface;
}

// A noise's volume and what fills it, by themselves: the froxel fog reads the large one with no clouds in the sky (NoiseFor)
bool CloudLayer::MakeNoise(MippedNoise& Of, const char* FileName, const char* Name, const char* PassName, ERHI_FORMAT Format)
{
	// Made once; one that came out without its views is not tried again
	if (Of.Volume)
	{
		return Of.Writes.size() == NoiseMips && Of.Writes.back() && Of.Pass;
	}

	string_path Path = {};

	if (!FS.exist(Path, _game_textures_, FileName, ".dds"))
	{
		Msg("! Clouds: no texture '%s'", FileName);
		return false;
	}

	Of.Source = DEV->_CreateTexture(FileName);
	Of.Source->EnsureLoaded();
	nri::Texture* const Loaded = Of.Source->Resource().Texture;

	if (!Loaded || GRHI->Nri->CoreApi().GetTextureDesc(*Loaded).depth < NoiseSize)
	{
		Msg("! Clouds: '%s' is no volume of %u or more", FileName, NoiseSize);
		return false;
	}

	RHITextureDesc Desc;
	Desc.Width = NoiseSize;
	Desc.Height = NoiseSize;
	Desc.Depth = NoiseSize;
	Desc.MipLevels = NoiseMips;
	Desc.Format = Format;
	Desc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE | ERHI_BIND_FLAG::UNORDERED_ACCESS;
	Of.Volume.create(Name);
	Of.Volume->Make(Desc, nullptr);
	bool IsMade = Of.Volume->BoundView() && Of.Source->BoundView();

	for (u32 Mip = 0; Mip < NoiseMips && IsMade; ++Mip)
	{
		Of.Writes.push_back(Of.Volume->Resource().VolumeStorageView(Mip));
		IsMade = Of.Writes.back() != nullptr;
	}

	Of.Pass = DEV->_CreateCS(PassName);
	return IsMade && Of.Pass;
}

bool CloudLayer::MakeLargeNoise()
{
	return MakeNoise(LargeNoise, NoiseName, "$user$cloud_noise", "cloud_noise", ERHI_FORMAT::R8G8_UNORM);
}

bool CloudLayer::Make()
{
	string_path Path = {};

	for (const char* Name : { MapName, ProfileName })
	{
		if (!FS.exist(Path, _game_textures_, Name, ".dds"))
		{
			Msg("! Clouds: no texture '%s'", Name);
			return false;
		}
	}

	if (!MakeLargeNoise() || !MakeNoise(FineNoise, ErosionName, "$user$cloud_erosion", "cloud_erosion", ERHI_FORMAT::R8G8B8A8_UNORM))
	{
		return false;
	}

	Map = DEV->_CreateTexture(MapName);
	Map->EnsureLoaded();
	Profile = DEV->_CreateTexture(ProfileName);
	Profile->EnsureLoaded();

	RHITextureDesc Desc;
	Desc.Width = LightSize;
	Desc.Height = LightSize;
	Desc.Depth = LightLayers;
	Desc.Format = ERHI_FORMAT::R16G16_FLOAT;
	Desc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE | ERHI_BIND_FLAG::UNORDERED_ACCESS;
	LightVolume.create("$user$cloud_lightmap");
	LightVolume->Make(Desc, nullptr);
	LightWrite = LightVolume->Resource().VolumeStorageView(0);
	LightPass = DEV->_CreateCS("cloud_lightmap");
	DomePass = DEV->_CreateCS("cloud_dome");
	ShadowPass = DEV->_CreateCS("cloud_shadow");
	return Map->BoundView() && Profile->BoundView() && LightWrite && LightVolume->BoundView() && LightPass && DomePass && ShadowPass && MakeMaps();
}

IRHISurface* CloudLayer::Shadow() const
{
	return IsActive() && ShadeMap.x > 0.0f && ShadowMap ? ShadowMap->pSurface : nullptr;
}

// The map of the shadow for the frame. Light: the way the sun's light goes
void CloudLayer::Cast(const Fvector3& Light)
{
	const float Strength = std::clamp(Now.Shadow * g_CloudShadow, 0.0f, 1.0f);

	if (!(Strength > 0.0f))
	{
		return;
	}

	const float Up = std::max(-Light.y, 1e-4f);
	Fvector2 Slope = { -Light.x / Up, -Light.z / Up };
	const float Flat = Slope.magnitude();

	if (Flat > FlattestRay)
	{
		Slope.mul(FlattestRay / Flat);
	}

	// The camera's own ray is in the middle, whatever its height; by whole texels, so that the shadows do not crawl as
	// the camera moves
	const Fvector3& Eye = RFrame.vCameraPosition;
	const float Texel = ShadowSpan / float(Detail.ShadowSize);
	const auto Snap = [Texel](float Value) { return std::floor(Value / Texel + 0.5f) * Texel; };
	Shade.set(Slope.x, Slope.y, Snap(Eye.x - Slope.x * Eye.y), Snap(Eye.z - Slope.y * Eye.y));
	ShadeMap.set(1.0f / ShadowSpan, 1.0f - Strength * (1.0f - Through(Flat)), Strength, 1.0f);
}

CloudLayer::Settings CloudLayer::Read()
{
	const CEnvDescriptorMixer& Env = RFrame.Env();
	Settings Wanted = { Env.CloudCover, Env.CloudDensity, Env.CloudBase, Env.CloudThickness, Env.CloudSpeed, Env.CloudShadow, Env.CloudTint, { Env.CloudSun, Env.CloudScattering, Env.CloudAmbient }, Env.CloudHaze, Env.CloudTypes };

	if (g_Clouds == 2)
	{
		Wanted = { g_CloudCover, g_CloudDensity, g_CloudBase, g_CloudThickness, g_CloudSpeed, 1.0f, { 1.0f, 1.0f, 1.0f }, { 1.0f, 1.0f, 1.0f }, CEnvDescriptor::CloudHazeDefault, { 0.0f, 0.0f, 0.0f, 0.0f } };
		Wanted.Types[std::min<u32>(g_CloudType, 3)] = 1.0f;
	}

	float Sum = 0.0f;

	for (u32 Type = 0; Type < 4; ++Type)
	{
		Wanted.Types[Type] = std::max(Wanted.Types[Type], 0.0f);
		Sum += Wanted.Types[Type];
	}

	if (Sum > 1e-4f)
	{
		Wanted.Types.mul(1.0f / Sum);
	}
	else
	{
		Wanted.Types.set(0.0f, 0.0f, 1.0f, 0.0f);
	}

	Wanted.Haze *= std::max(g_CloudHaze, 0.0f);
	return Wanted;
}

CloudLayer::Fineness CloudLayer::Wanted()
{
	// Low, medium, high, ultra: about a tenth, a third, all and three times of high's work on the dome
	static constexpr Fineness Tiers[] = { { 512, 48, 1, 256, 32 }, { 768, 64, 2, 384, 32 }, { 1024, 96, 2, 512, 48 }, { 1536, 128, 3, 768, 72 } };
	Fineness Result = Tiers[std::min<u32>(g_CloudQuality, u32(std::size(Tiers)) - 1)];
	Result.DomeSize = g_CloudDomeSize ? g_CloudDomeSize : Result.DomeSize;
	Result.ShadowSize = g_CloudShadowSize ? g_CloudShadowSize : Result.ShadowSize;
	Result.SunSteps = g_CloudSunSteps ? u32(g_CloudSunSteps) : Result.SunSteps;
	Result.Tiles = g_CloudDomeTiles;

	// Fewer than these lose whole clouds between two steps
	if (g_CloudSteps)
	{
		Result.Steps = std::max(u32(g_CloudSteps), 16u);
	}

	if (g_CloudShadowSteps)
	{
		Result.ShadowSteps = std::max(u32(g_CloudShadowSteps), 8u);
	}

	return Result;
}

float CloudLayer::Thickness() const
{
	return 1.0f - std::exp(-16.0f * Now.Density * Now.Thickness / 1200.0f);
}

float CloudLayer::Closed() const
{
	const float Way = std::clamp((Now.Cover - 0.85f) * 10.0f, 0.0f, 1.0f);
	return std::clamp(Now.Cover + 0.05f * Way * Way * (3.0f - 2.0f * Way), 0.0f, 1.0f);
}

// How much of the map is to be cloud for the types, mixed, to cover what they are to
float CloudLayer::FormOf() const
{
	const float Cover = std::min(Closed(), 0.9999f);
	float Result = 0.0f;

	for (u32 Type = 0; Type < std::size(CloudTypes); ++Type)
	{
		const CloudType& Of = CloudTypes[Type];
		// The thicker and denser the clouds, the more of the sky the same ones hide: fewer are wanted
		const float More = std::pow(Now.Thickness / Of.Thick, Of.Rising) * std::pow(std::clamp(Now.Density, 0.25f, 4.0f), Of.Denser);
		Result += Now.Types[Type] * ReadTable(FormCovers, Of.Forms, Cover < 0.9999f ? 1.0f - std::pow(1.0f - Cover, 1.0f / More) : 1.0f);
	}

	return Result;
}

// The numbers clouds.hlsli shapes them by
void CloudLayer::ShapeUp()
{
	const float Full = FormOf();
	float Top = 0.0f;
	float Fuller = 0.0f;
	float Taken = 0.0f;
	float Floor = 0.0f;
	float Fine = 0.0f;
	float Large = 0.0f;

	for (u32 Type = 0; Type < std::size(CloudTypes); ++Type)
	{
		const CloudType& Of = CloudTypes[Type];
		const float Part = Now.Types[Type];
		Top += Part * Of.Top;
		Fuller += Part * Of.Fuller;
		Taken += Part * Of.Erosion;
		Floor += Part * Of.Floor;
		Fine += Part * Of.Fine;
		Large += Part * Of.Large;
	}

	Form.set(std::clamp(Full + Fuller, 0.0f, 1.0f), Fine, Large, 0.0f);
	Shape.set(1.0f / Top, Taken, Floor, std::clamp((Now.Thickness - 700.0f) / 1300.0f, 0.0f, 1.0f));
	// The value of the map a cloud begins at, the lower the more of them there is
	const float Edge = std::pow(1.0f - Full / 2.1667f, 3.0f) - 0.25f;
	FineDrift.z = Edge;
	FineDrift.w = 1.0f / (1.0f - Edge);
}

// How far the wind has got in a frame with each of what shapes the clouds. Along: the way of the large forms, m
void CloudLayer::Blow(const Fvector3& Along)
{
	const float Roll = std::max(g_CloudRoll, 0.0f);
	const float Way = Along.magnitude();
	const auto Carry = [](float Before, float Axis, float Speed, float Span) { return std::fmod(Before + Axis * Speed, Span); };
	Drift.x = Carry(Drift.x, Along.x, 1.0f, 2.0f * MapSpan);
	Drift.z = Carry(Drift.z, Along.z, 1.0f, 2.0f * MapSpan);
	FineDrift.x = Carry(FineDrift.x, Along.x, 1.0f + FineAhead * Roll, MapSpan);
	FineDrift.y = Carry(FineDrift.y, Along.z, 1.0f + FineAhead * Roll, MapSpan);
	NoiseDrift.x = Carry(NoiseDrift.x, Along.x, 1.0f + NoiseAhead * Roll, NoiseSpan);
	NoiseDrift.y = Carry(NoiseDrift.y, Way, NoiseRise * Roll * NoiseFlat, NoiseSpan);
	NoiseDrift.z = Carry(NoiseDrift.z, Along.z, 1.0f + NoiseAhead * Roll, NoiseSpan);
	ErosionDrift.x = Carry(ErosionDrift.x, Along.x, 1.0f + ErosionAhead * Roll, ErosionSpan);
	ErosionDrift.y = Carry(ErosionDrift.y, Way, ErosionRise * Roll * NoiseFlat, ErosionSpan);
	ErosionDrift.z = Carry(ErosionDrift.z, Along.z, 1.0f + ErosionAhead * Roll, ErosionSpan);
}

// Measured: the share of the sun that gets by the clouds, less of it the flatter the rays and the thicker the layer
float CloudLayer::Through(float Flat) const
{
	const float Way = std::min(Flat, FlattestRay);
	const float Cover = Closed();
	float Result = 0.0f;

	for (u32 Type = 0; Type < std::size(CloudTypes); ++Type)
	{
		const CloudType& Of = CloudTypes[Type];
		const float Hidden = std::pow(Cover, std::max(Of.Upright + 1.1f * (Cover - 0.5f), 1.0f)) * Thickness();
		Result += Now.Types[Type] * std::pow(std::max(1.0f - Hidden, 0.0f), 1.0f + Way * (Of.Slanting + Of.Bending * Way) * std::pow(Now.Thickness / Of.Thick, Of.Taller));
	}

	return Result;
}

Fvector3 CloudLayer::LightParts() const
{
	return { Now.Parts.x * g_CloudSun, Now.Parts.y * g_CloudScattering, Now.Parts.z * g_CloudAmbient };
}

// The light on the clouds: the sun's, and the mean of the sky, the weather's by its ambient cubes or the procedural one's.
// Without a flash of lightning: a map of the dome holds the light of many frames, it would keep the flash in a part of
// it. The flash is laid on the finished map. Light: the way the sun's light goes
void CloudLayer::LightUp(const Fvector3& Light)
{
	const CEnvDescriptorMixer& Env = RFrame.Env();
	const float Bright = std::max(g_CloudBrightness, 0.0f);
	// The higher, the less air the sun has gone through: a setting one reddens the base before the tops, and leaves the
	// ground before both
	const auto SunAt = [&](float Metres)
	{
		return RImplementation.Units.SunOver(Cloudiness(), RImplementation.Sky.SunThroughAt(Metres * 0.001f, Env.SkySun.y));
	};

	const Fvector3 Top = SunAt(Now.Base + Now.Thickness);
	const Fvector3 Base = SunAt(Now.Base);

	// As it lights a surface that faces it, and a quarter of it: what evenly scattering air sends to the eye
	// (VolumetricFog.cpp)
	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		const float Scale = 0.25f * Now.Tint[Channel] * Bright;
		SunHigh[Channel] = Top[Channel] * Scale;
		SunLow[Channel] = Base[Channel] * Scale;
		SunLight[Channel] = 0.5f * (SunHigh[Channel] + SunLow[Channel]);
	}

	SunLow.w = Now.Haze;
	const Fvector3 Shares = LightParts();
	Parts.set(Shares.x, Shares.y, Shares.z, RImplementation.Sky.AirHaze());
	Fvector3 Way = Light;
	Way.normalize();
	SunWay.set(-Way.x, -Way.y, -Way.z, Through(std::sqrt(Way.x * Way.x + Way.z * Way.z) / std::max(-Way.y, 1e-4f)));
	Fvector3 Around = LightUnits::WeatherSky(Env.SteadySkyColor);
	RImplementation.Sky.MixLight(Around);
	SkyLight.set(Around.x * Now.Tint.x * Bright, Around.y * Now.Tint.y * Bright, Around.z * Now.Tint.z * Bright, ProceduralSky::Flash(Env));
	// Air scatters evenly what comes from all round: the half over it is the sky with the clouds, the half under it the
	// ground, which sends back a fifth of that
	float Hidden = 0.0f;
	const Fvector3 Shaded = Below(Around, 1.0f, Hidden);
	AirLight.set(Shaded.x * 0.6f, Shaded.y * 0.6f, Shaded.z * 0.6f, SunWay.w);
}

void CloudLayer::Cover(Fvector3& Light, bool IsFlashed) const
{
	if (!IsActive())
	{
		return;
	}

	// Measured, as the tables of the types are: what the thickened air leaves of the clouds' light, and how much light, in shares
	// of the clear sky's, it has itself in front of a layer that hides all of the sky
	const float Dim = std::pow(1.0f + 0.75f * Now.Haze, -0.47f);
	const float Glow = 0.165f * std::pow(Middle(), 0.72f) + 0.863f * std::log(1.0f + 1.25f * Now.Haze);
	float Hidden = 0.0f;
	const Fvector3 Clear = Light;
	// A flash of lightning is laid on the clouds and the air before them alone, as on the screen
	const float Flash = IsFlashed ? SkyLight.w : 1.0f;
	const Fvector3 Seen = Below(Clear, Dim * Flash, Hidden);

	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		const float Air = AirLight[Channel] + (Clear[Channel] - AirLight[Channel]) * AirLight.w;
		Light[Channel] = Seen[Channel] + Air * Glow * Hidden * Flash;
	}
}

Fvector3 CloudLayer::Below(const Fvector3& Clear, float Sent, float& Hidden) const
{
	// What a sky full of these clouds sends, each type by its part of them. Air as clear as it gets is in the measures
	const float Cover = Closed();
	float OfSky = 0.0f;
	float OfLowSun = 0.0f;
	float OfHighSun = 0.0f;
	float Once = 0.0f;

	for (u32 Type = 0; Type < std::size(CloudTypes); ++Type)
	{
		const CloudType& Of = CloudTypes[Type];
		const float Part = Now.Types[Type];
		const float Depth = std::clamp(Now.Density * Now.Thickness / Of.Thick, 0.25f, 8.0f);
		OfSky += Part * ReadTable(LightCovers, Of.OfSky, Cover) * std::pow(Depth, -ReadTable(LightCovers, FallSky, Cover));
		OfLowSun += Part * ReadTable(LightCovers, Of.OfLowSun, Cover) * std::pow(Depth, -ReadTable(LightCovers, Of.FallLow, Cover));
		OfHighSun += Part * ReadTable(LightCovers, Of.OfHighSun, Cover) * std::pow(Depth, -ReadTable(LightCovers, Of.FallHigh, Cover));
		Once += Part * ReadTable(LightCovers, Of.Once, Cover);
	}

	const float There = Thickness();
	const float Up = std::clamp(SunWay.y, 0.0f, 1.0f);
	// From overhead, 0, down to the low sun of the measures, 6 degrees, 1
	const float Lowness = std::clamp(std::log(std::max(Up, 0.01f)) / std::log(0.105f), 0.0f, 1.0f);
	const float High = 1.0f - std::pow(Lowness, 1.05f - 0.35f * Cover);
	// The ground sends back a fifth of what the sun lays on it through the gaps, and they have some two fifths of that
	const float OfGround = 0.8f * Up * SunWay.w * 0.41f;
	const float OfSun = (Once * Parts.x + (1.0f - Once) * Parts.y) * (OfLowSun + (OfHighSun - OfLowSun) * High) + OfGround * Parts.z;
	OfSky *= Parts.z;

	Hidden = Cover * There;
	Fvector3 Light;

	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		const float Own = (OfSky * SkyLight[Channel] + OfSun * SunLight[Channel]) * Sent;
		Light[Channel] = Clear[Channel] + (Own - Clear[Channel]) * Hidden;
	}

	return Light;
}

// Which part of which map of the dome this frame makes, and where the clouds of each have got to since. Carried: how far
// the wind has taken them this frame. IsLeap: they are not what they were a frame ago
void CloudLayer::TurnDome(const Fvector3& Carried, bool IsLeap)
{
	const int TileCount = int(Detail.Tiles * Detail.Tiles);
	const Fvector3& Eye = RFrame.vCameraPosition;
	Fvector3 Step;
	Step.sub(Eye, DomeEye).sub(Carried);
	const bool IsFresh = IsLeap || !HasLast || DomeFrame + 1 != RFrame.dwFrame || RFrame.IsCameraCut() || Step.magnitude() > DomeJump;
	DomeEye = Eye;
	DomeFrame = RFrame.dwFrame;

	// Their light whole till it has been made so once, then a layer a frame
	if (IsFresh)
	{
		LightLayer = -1;
	}
	else if (IsLightMade)
	{
		LightLayer = (LightLayer + 1) % int(LightLayers);
	}

	IsLightMade = false;

	if (IsFresh)
	{
		HasOld = false;
		DomeTile = -1;

		for (Fvector3& Way : DomeWays)
		{
			Way.set(0.0f, 0.0f, 0.0f);
		}
	}
	else
	{
		for (Fvector3& Way : DomeWays)
		{
			Way.add(Step);
		}

		DomeTile += IsTileMade ? 1 : 0;

		if (DomeTile >= TileCount)
		{
			const u32 Freed = OldDome;
			OldDome = LastDome;
			LastDome = NextDome;
			NextDome = Freed;
			HasOld = true;
			DomeTile = 0;
			++DomesMade;
		}

		if (DomeTile == 0)
		{
			DomeWays[NextDome].set(0.0f, 0.0f, 0.0f);
		}
	}

	IsTileMade = false;
	const Fvector3& New = DomeWays[NextDome];
	const Fvector3& Old = DomeWays[OldDome];
	const Fvector3& Last = DomeWays[LastDome];
	DomeNew.set(New.x, New.y, New.z, float(DomeTile));
	// The newer map comes in while the next is made, and is all there is as the last part of that is done
	DomeOld.set(Old.x, Old.y, Old.z, HasOld ? float(DomeTile + 1) / float(TileCount) : 1.0f);
	DomeLast.set(Last.x, Last.y, Last.z, HasLast ? 1.0f : 0.0f);
}

bool CloudLayer::DrawDome(GfxCmdList& Cmd)
{
	GPU_EVENT(cloud_dome);
	NriBinding Reads[7];
	u32 ReadCount = ReadShapes(Reads);
	Reads[ReadCount++] = { 6, nullptr, 0, LightVolume->BoundView() };

	// The air in front of the clouds. The weather's own sky has none to light: they fade into it
	if (RImplementation.Sky.IsActive())
	{
		Reads[ReadCount++] = { 2, nullptr, 0, RImplementation.Sky.ThroughTable()->BoundView() };
		Reads[ReadCount++] = { 3, nullptr, 0, RImplementation.Sky.MultipleTable()->BoundView() };
	}

	const NriBinding Writes[2] = { { 0, nullptr, 0, DomeWrites[NextDome], nullptr, false, Domes[NextDome]->Resource().Texture }, { 1, nullptr, 0, TakenWrites[NextDome], nullptr, false, Takens[NextDome]->Resource().Texture } };
	const u32 Groups = (DomeTile < 0 ? Detail.DomeSize : Detail.DomeSize / Detail.Tiles) / 8;

	if (!RImplementation.NriPasses.Dispatch(Cmd, DomePass._get(), Reads, ReadCount, Writes, 2, Groups, Groups, 1))
	{
		return false;
	}

	IsTileMade = true;

	// A map made whole is drawn in the same frame
	if (DomeTile < 0)
	{
		std::swap(LastDome, NextDome);
		HasLast = true;
		++DomesMade;
	}

	return true;
}

void CloudLayer::Prepare(const Fvector3& Light)
{
	IsOn = false;
	Layer.w = 0.0f;
	DomeLast.w = 0.0f;
	ShadeMap.set(0.0f, 1.0f, 0.0f, 0.0f);

	if (!g_Clouds)
	{
		// Its volumes are let go with it
		if (Map || HasFailed)
		{
			Destroy();
		}

		return;
	}

	const Fineness Before = std::exchange(Detail, Wanted());
	const bool IsRefined = Detail != Before;

	if (Detail.DomeSize != Before.DomeSize || Detail.ShadowSize != Before.ShadowSize)
	{
		DropMaps();

		// The volumes stay. Maps that did not fit may at another size: all of it is tried again
		if (HasFailed || (Map && !MakeMaps()))
		{
			Destroy();
		}
	}

	if (HasFailed || ForwardShadingQuality() < 1 || !g_pGameLevel || IsEditor() || !RFrame.HasEnv())
	{
		return;
	}

	PROF_EVENT("CloudLayer::Prepare");

	const Settings Last = Now;
	Now = Read();
	// The wind's way goes on under a clear sky
	const bool IsNewFrame = DriftFrame != RFrame.dwFrame;
	Fvector3 Carried = { 0.0f, 0.0f, 0.0f };

	if (IsNewFrame)
	{
		DriftFrame = RFrame.dwFrame;
		const float Way = Now.Speed * RFrame.fTimeDelta;
		Fvector3 Wind;
		Wind.setHP(RFrame.Env().wind_direction, 0.0f);
		Carried.set(Wind.x * Way, 0.0f, Wind.z * Way);
		Blow(Carried);
	}

	// A clear sky is one without the old clouds' shadow too
	ShadeMap.w = 1.0f;

	if (!(Now.Cover > 0.0f))
	{
		return;
	}

	if (!Map && !Make())
	{
		Msg("! Clouds: their volumes could not be made, there are none until r_clouds is turned off and on");
		Destroy();
		HasFailed = true;
		ShadeMap.w = 0.0f;
		return;
	}

	Layer.set(Now.Base, 1.0f / Now.Thickness, 0.5f / BendRadius, Extinction * Now.Density);
	Drift.w = 1.0f / MapSpan;
	ShapeUp();
	Weather.set(Closed(), RFrame.vCameraPosition.x, RFrame.vCameraPosition.z, RFrame.vCameraPosition.y);
	Cast(Light);

	// The clouds are lit from where the sky has its sun, however low; Light is the one the level's shadows are cast by, never
	// under a degree and a frame old. The moon stands where its light comes from. Neither is turned by a flash of lightning
	const CEnvDescriptorMixer& Env = RFrame.Env();
	Fvector3 FromSun = Env.SteadySunDir;

	if (!Env.IsMoon)
	{
		FromSun.invert(Env.SkySun);
	}

	const Fvector3 WayBefore = { SunWay.x, SunWay.y, SunWay.z };
	const Fvector4 SunBefore = SunLight;
	const Fvector4 SkyBefore = SkyLight;
	const Fvector4 PartsBefore = Parts;
	const auto IsLit = [this] { return SunLight.x + SunLight.y + SunLight.z > 1e-5f; };
	const bool WasLit = IsLit();
	LightUp(FromSun);

	if (IsNewFrame)
	{
		// The sun gives way to the moon with no light on the clouds: nothing of the finished maps is wrong by it
		const bool IsLeap = IsRefined || std::abs(Now.Cover - Last.Cover) > CoverLeap || std::abs(Now.Base - Last.Base) > HeightLeap || std::abs(Now.Thickness - Last.Thickness) > HeightLeap ||
			IsJump(Last.Density, Now.Density) || IsJump(Last.Haze, Now.Haze) || IsJump(SunBefore, SunLight) || IsJump(SkyBefore, SkyLight) || IsJump(PartsBefore, Parts) || ((WasLit || IsLit()) && WayBefore.x * SunWay.x + WayBefore.y * SunWay.y + WayBefore.z * SunWay.z < SunLeap);
		bool IsRetyped = false;

		for (u32 Type = 0; Type < 4; ++Type)
		{
			IsRetyped = IsRetyped || std::abs(Now.Types[Type] - Last.Types[Type]) > CoverLeap;
		}

		TurnDome(Carried, IsLeap || IsRetyped);
	}

	Form.w = float(LightLayer);

	IsOn = true;
}

bool CloudLayer::FillNoise(GfxCmdList& Cmd, MippedNoise& Of)
{
	const NriBinding Read = { 0, nullptr, 0, Of.Source->BoundView() };

	for (u32 Mip = 0; Mip < NoiseMips; ++Mip)
	{
		const u32 Groups = ((NoiseSize >> Mip) + 3) / 4;
		const NriBinding Write = { 0, nullptr, 0, Of.Writes[Mip], nullptr, false, Of.Volume->Resource().Texture };

		if (!RImplementation.NriPasses.Dispatch(Cmd, Of.Pass._get(), &Read, 1, &Write, 1, Groups, Groups, Groups))
		{
			return false;
		}
	}

	Of.IsFilled = true;
	Of.Source = nullptr;
	return true;
}

bool CloudLayer::FillLargeNoise(GfxCmdList& Cmd)
{
	if (LargeNoise.IsFilled)
	{
		return true;
	}

	GPU_EVENT(cloud_noise);
	return FillNoise(Cmd, LargeNoise);
}

bool CloudLayer::FillErosion(GfxCmdList& Cmd)
{
	if (FineNoise.IsFilled)
	{
		return true;
	}

	GPU_EVENT(cloud_erosion);
	return FillNoise(Cmd, FineNoise);
}

CTexture* CloudLayer::NoiseFor(GfxCmdList& Cmd)
{
	if (HasNoNoise)
	{
		return nullptr;
	}

	if (!MakeLargeNoise() || !FillLargeNoise(Cmd))
	{
		Msg("! Clouds: their noise could not be made, the fog's air is even");
		HasNoNoise = true;
		return nullptr;
	}

	return LargeNoise.Volume._get();
}

// The textures of clouds.hlsli, by the registers of the shaders that march them. returns how many there are
u32 CloudLayer::ReadShapes(NriBinding* Reads) const
{
	Reads[0] = { 0, nullptr, 0, Map->BoundView() };
	Reads[1] = { 1, nullptr, 0, LargeNoise.Volume->BoundView() };
	Reads[2] = { 4, nullptr, 0, Profile->BoundView() };
	Reads[3] = { 5, nullptr, 0, FineNoise.Volume->BoundView() };
	return 4;
}

// How deep in the clouds each place of their layer is on its way to the sun, and how much of the sky it sees
bool CloudLayer::DrawLight(GfxCmdList& Cmd)
{
	GPU_EVENT(cloud_lightmap);
	NriBinding Reads[4];
	const u32 ReadCount = ReadShapes(Reads);
	const NriBinding Write = { 0, nullptr, 0, LightWrite, nullptr, false, LightVolume->Resource().Texture };
	IsLightMade = RImplementation.NriPasses.Dispatch(Cmd, LightPass._get(), Reads, ReadCount, &Write, 1, LightSize / 8, LightSize / 8, LightLayer < 0 ? LightLayers : 1);
	return IsLightMade;
}

bool CloudLayer::Fill(GfxCmdList& Cmd)
{
	NriPass& Nri = RImplementation.NriPasses;

	if (!FillLargeNoise(Cmd) || !FillErosion(Cmd))
	{
		return false;
	}

	if (IRHISurface* Shaded = Shadow())
	{
		GPU_EVENT(cloud_shadow);
		NriBinding Reads[4];
		const u32 ReadCount = ReadShapes(Reads);
		const NriBinding Write = { 0, Shaded };

		if (!Nri.Dispatch(Cmd, ShadowPass._get(), Reads, ReadCount, &Write, 1, Detail.ShadowSize / 8, Detail.ShadowSize / 8, 1))
		{
			return false;
		}
	}

	return (IsLightMade || DrawLight(Cmd)) && (IsTileMade || DrawDome(Cmd));
}

void CloudLayer::Render(GfxCmdList& Cmd)
{
	if (!IsOn)
	{
		return;
	}

	GPU_EVENT(CloudLayer);

	// The dispatch has told why
	HasFailed = !Fill(Cmd);
}
