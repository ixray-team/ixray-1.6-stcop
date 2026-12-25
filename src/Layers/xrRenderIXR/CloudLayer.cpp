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
constexpr const char* MapName = "shaders\\volumetrics\\cloudpattern";
constexpr const char* SourceName = "shaders\\volumetrics\\cloudnoise";
constexpr u32 CoverSize = 256;
// CLOUD_COVER_LAYERS of clouds.hlsli
constexpr u32 CoverLayers = 16;
constexpr u32 NoiseSize = 128;
constexpr u32 NoiseMips = 5;
// How much of the world the map covers before it repeats, m, and the largest octave of the noise (clouds.hlsli), which
// divides it: the wind's way is wrapped by them
constexpr float MapSpan = 20000.0f;
constexpr float LargeOctave = 4000.0f;
// The clouds bend down to the horizon as on a planet sixteen times smaller: a base 700 m up meets the horizon 24 km away,
// where the map is still worth drawing, not 94
constexpr float BendRadius = 400000.0f;
// What a metre of the thickest cloud takes of the light
constexpr float Extinction = 0.03f;
// The noise rises through the clouds as a share of the wind's speed: they change as they go
constexpr float Rise = 0.1f;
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
	NoiseWrites.push_back(CoverWrite);

	for (nri::Descriptor* View : NoiseWrites)
	{
		if (View && GRHI && GRHI->Nri)
		{
			GRHI->Nri->Retire(View);
		}
	}

	NoiseWrites.clear();
	CoverWrite = nullptr;

	for (ref_texture* Texture : { &CoverVolume, &NoiseVolume })
	{
		if (*Texture)
		{
			(*Texture)->surface_set(nullptr);
			*Texture = nullptr;
		}
	}

	Map = nullptr;
	Source = nullptr;
	CoverPass = nullptr;
	NoisePass = nullptr;
	ShadowPass = nullptr;
	DomePass = nullptr;
	IsOn = false;
	HasFailed = false;
	IsNoiseMade = false;
	HasNoNoise = false;
	MadeCover = -1.0f;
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

// The noise's volume and what fills it, by themselves: the froxel fog reads the noise with no clouds in the sky (NoiseFor)
bool CloudLayer::MakeNoise()
{
	// Made once; one that came out without its views is not tried again
	if (NoiseVolume)
	{
		return NoiseWrites.size() == NoiseMips && NoiseWrites.back() && NoisePass;
	}

	string_path Path = {};

	if (!FS.exist(Path, _game_textures_, SourceName, ".dds"))
	{
		Msg("! Clouds: no texture '%s'", SourceName);
		return false;
	}

	Source = DEV->_CreateTexture(SourceName);
	Source->EnsureLoaded();
	nri::Texture* const Loaded = Source->Resource().Texture;

	if (!Loaded || GRHI->Nri->CoreApi().GetTextureDesc(*Loaded).depth < NoiseSize)
	{
		Msg("! Clouds: '%s' is no volume of %u or more", SourceName, NoiseSize);
		return false;
	}

	RHITextureDesc Desc;
	Desc.Width = NoiseSize;
	Desc.Height = NoiseSize;
	Desc.Depth = NoiseSize;
	Desc.MipLevels = NoiseMips;
	Desc.Format = ERHI_FORMAT::R8G8_UNORM;
	Desc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE | ERHI_BIND_FLAG::UNORDERED_ACCESS;
	NoiseVolume.create("$user$cloud_noise");
	NoiseVolume->Make(Desc, nullptr);
	bool IsMade = NoiseVolume->BoundView() && Source->BoundView();

	for (u32 Mip = 0; Mip < NoiseMips && IsMade; ++Mip)
	{
		NoiseWrites.push_back(NoiseVolume->Resource().VolumeStorageView(Mip));
		IsMade = NoiseWrites.back() != nullptr;
	}

	NoisePass = DEV->_CreateCS("cloud_noise");
	return IsMade && NoisePass;
}

bool CloudLayer::Make()
{
	string_path Path = {};

	if (!FS.exist(Path, _game_textures_, MapName, ".dds"))
	{
		Msg("! Clouds: no texture '%s'", MapName);
		return false;
	}

	if (!MakeNoise())
	{
		return false;
	}

	Map = DEV->_CreateTexture(MapName);
	Map->EnsureLoaded();

	RHITextureDesc Desc;
	Desc.Width = CoverSize;
	Desc.Height = CoverSize;
	Desc.Depth = CoverLayers;
	Desc.Format = ERHI_FORMAT::R8_UNORM;
	Desc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE | ERHI_BIND_FLAG::UNORDERED_ACCESS;
	CoverVolume.create("$user$cloud_cover");
	CoverVolume->Make(Desc, nullptr);
	CoverWrite = CoverVolume->Resource().VolumeStorageView(0);
	const bool IsMade = CoverWrite && CoverVolume->BoundView() && Map->BoundView();
	CoverPass = DEV->_CreateCS("cloud_cover");
	DomePass = DEV->_CreateCS("cloud_dome");
	ShadowPass = DEV->_CreateCS("cloud_shadow");
	return IsMade && CoverPass && DomePass && ShadowPass && MakeMaps();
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
	Settings Wanted = { Env.CloudCover, Env.CloudDensity, Env.CloudBase, Env.CloudThickness, Env.CloudSpeed, Env.CloudShadow, Env.CloudTint, { Env.CloudSun, Env.CloudScattering, Env.CloudAmbient }, Env.CloudHaze };

	if (g_Clouds == 2)
	{
		Wanted = { g_CloudCover, g_CloudDensity, g_CloudBase, g_CloudThickness, g_CloudSpeed, 1.0f, { 1.0f, 1.0f, 1.0f }, { 1.0f, 1.0f, 1.0f }, CEnvDescriptor::CloudHazeDefault };
	}

	Wanted.Haze *= std::max(g_CloudHaze, 0.0f);
	return Wanted;
}

CloudLayer::Fineness CloudLayer::Wanted()
{
	// Low, medium, high, ultra: about a tenth, a third, all and three times of high's work on the dome
	static constexpr Fineness Tiers[] = { { 512, 48, 3, 256, 32 }, { 768, 64, 4, 384, 32 }, { 1024, 96, 5, 512, 48 }, { 1536, 128, 6, 768, 72 } };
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
	return 1.0f - std::exp(-8.0f * Now.Density * Now.Thickness / 1200.0f);
}

// Measured: the clear share of the sky, less of it the flatter the rays
float CloudLayer::Through(float Flat) const
{
	const float Closed = std::pow(Now.Cover, 1.15f) * Thickness();
	return std::pow(std::max(1.0f - Closed, 0.0f), 1.0f + 0.28f * std::min(Flat, FlattestRay));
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
	Parts.set(Now.Parts.x * g_CloudSun, Now.Parts.y * g_CloudScattering, Now.Parts.z * g_CloudAmbient, RImplementation.Sky.AirHaze());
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

	// Measured, as the table of Below is: what the thickened air leaves of the clouds' light, and how much light, in shares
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
	// The means over the upper half of the sky, measured on the march of lighting\cloud_dome.hlsl: what is left of the sky,
	// what the clouds send of the sky's light on them and of the sun's, low and overhead, for a density of 1 over 1200 m,
	// all times 1.14 for the air in front of them, which hides less than the fade it was measured with did,
	// and the power by which a denser one sends less of the sun's. Of the sun's the shares that have turned once and that
	// the ground has sent back up, the rest has turned many times
	struct Row
	{
		float Cover;
		float Left;
		float OfSky;
		float OfLowSun;
		float OfHighSun;
		float Fall;
		float Once;
		float OfGround;
	};

	static constexpr Row Rows[] =
	{
		{ 0.0f, 1.0f, 0.0f, 0.0f, 0.0f, 0.0f, 0.19f, 0.13f },
		{ 0.1f, 0.757f, 0.103f, 0.393f, 0.624f, 0.06f, 0.19f, 0.13f },
		{ 0.25f, 0.639f, 0.150f, 0.416f, 0.738f, 0.25f, 0.11f, 0.14f },
		{ 0.45f, 0.528f, 0.193f, 0.475f, 0.719f, 0.33f, 0.08f, 0.14f },
		{ 0.6f, 0.420f, 0.236f, 0.553f, 0.878f, 0.37f, 0.08f, 0.10f },
		{ 0.75f, 0.273f, 0.296f, 0.644f, 1.069f, 0.46f, 0.08f, 0.07f },
		{ 0.9f, 0.099f, 0.360f, 0.649f, 1.131f, 0.60f, 0.04f, 0.03f },
		{ 1.0f, 0.057f, 0.369f, 0.559f, 0.873f, 0.85f, 0.0f, 0.0f },
	};

	const float Share = std::clamp(Now.Cover, 0.0f, 1.0f);
	u32 Index = 1;

	while (Index + 1 < std::size(Rows) && Rows[Index].Cover < Share)
	{
		++Index;
	}

	const Row& Less = Rows[Index - 1];
	const Row& More = Rows[Index];
	const float Way = (Share - Less.Cover) / (More.Cover - Less.Cover);
	const auto Between = [&](float Row::* Field) { return Less.*Field + (More.*Field - Less.*Field) * Way; };
	const float Depth = Now.Density * Now.Thickness / 1200.0f;
	const float There = Thickness();
	const float Up = std::clamp(SunWay.y, 0.0f, 1.0f);
	const float Once = Between(&Row::Once);
	const float OfGround = Between(&Row::OfGround) * Up;
	const float Lit = Once * Parts.x + (1.0f - Once - OfGround) * Parts.y + OfGround * Parts.z;
	const float OfSun = Lit * (Between(&Row::OfLowSun) + (Between(&Row::OfHighSun) - Between(&Row::OfLowSun)) * Up * Up) * std::pow(std::clamp(Depth, 0.5f, 4.0f), -Between(&Row::Fall));
	const float OfSky = Between(&Row::OfSky) * Parts.z;
	const float Left = Between(&Row::Left);

	Hidden = (1.0f - Left) * There;
	Fvector3 Light;

	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		const float Own = (OfSky * SkyLight[Channel] + OfSun * SunLight[Channel]) * Sent;
		Light[Channel] = Clear[Channel] + (Clear[Channel] * Left + Own - Clear[Channel]) * There;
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
	NriBinding Reads[4] = { { 0, nullptr, 0, CoverVolume->BoundView() }, { 1, nullptr, 0, NoiseVolume->BoundView() } };
	u32 ReadCount = 2;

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
		if (CoverVolume || HasFailed)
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
		if (HasFailed || (CoverVolume && !MakeMaps()))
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
		Drift.x = std::fmod(Drift.x + Wind.x * Way, MapSpan);
		Drift.y = std::fmod(Drift.y + Rise * Way, LargeOctave);
		Drift.z = std::fmod(Drift.z + Wind.z * Way, MapSpan);
	}

	// A clear sky is one without the old clouds' shadow too
	ShadeMap.w = 1.0f;
	const float Share = Now.Cover;

	if (!(Share > 0.0f))
	{
		return;
	}

	if (!CoverVolume && !Make())
	{
		Msg("! Clouds: their volumes could not be made, there are none until r_clouds is turned off and on");
		Destroy();
		HasFailed = true;
		ShadeMap.w = 0.0f;
		return;
	}

	Layer.set(Now.Base, 1.0f / Now.Thickness, 0.5f / BendRadius, Extinction * Now.Density);
	Drift.w = 1.0f / MapSpan;
	// What of the map has to have clouds for the sky to be covered as asked: measured, the noise eats their edges
	Weather.set(0.15f + 0.68f * Share + 0.17f * std::pow(Share, 6.0f), RFrame.vCameraPosition.x, RFrame.vCameraPosition.z, RFrame.vCameraPosition.y);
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
		TurnDome(Carried, IsLeap);
	}

	IsOn = true;
}

bool CloudLayer::FillNoise(GfxCmdList& Cmd)
{
	if (IsNoiseMade)
	{
		return true;
	}

	GPU_EVENT(cloud_noise);
	const NriBinding Read = { 0, nullptr, 0, Source->BoundView() };

	for (u32 Mip = 0; Mip < NoiseMips; ++Mip)
	{
		const u32 Groups = ((NoiseSize >> Mip) + 3) / 4;
		const NriBinding Write = { 0, nullptr, 0, NoiseWrites[Mip], nullptr, false, NoiseVolume->Resource().Texture };

		if (!RImplementation.NriPasses.Dispatch(Cmd, NoisePass._get(), &Read, 1, &Write, 1, Groups, Groups, Groups))
		{
			return false;
		}
	}

	IsNoiseMade = true;
	Source = nullptr;
	return true;
}

CTexture* CloudLayer::NoiseFor(GfxCmdList& Cmd)
{
	if (HasNoNoise)
	{
		return nullptr;
	}

	if (!MakeNoise() || !FillNoise(Cmd))
	{
		Msg("! Clouds: their noise could not be made, the fog's air is even");
		HasNoNoise = true;
		return nullptr;
	}

	return NoiseVolume._get();
}

bool CloudLayer::Fill(GfxCmdList& Cmd)
{
	NriPass& Nri = RImplementation.NriPasses;

	if (!FillNoise(Cmd))
	{
		return false;
	}

	// Half a step of the cover's own 8 bits
	if (std::abs(MadeCover - Weather.x) > 0.002f)
	{
		GPU_EVENT(cloud_cover);
		const NriBinding Read = { 0, nullptr, 0, Map->BoundView() };
		const NriBinding Write = { 0, nullptr, 0, CoverWrite, nullptr, false, CoverVolume->Resource().Texture };

		if (!Nri.Dispatch(Cmd, CoverPass._get(), &Read, 1, &Write, 1, CoverSize / 4, CoverSize / 4, CoverLayers / 4))
		{
			return false;
		}

		MadeCover = Weather.x;
	}

	if (IRHISurface* Shaded = Shadow())
	{
		GPU_EVENT(cloud_shadow);
		const NriBinding Reads[2] = { { 0, nullptr, 0, CoverVolume->BoundView() }, { 1, nullptr, 0, NoiseVolume->BoundView() } };
		const NriBinding Write = { 0, Shaded };

		if (!Nri.Dispatch(Cmd, ShadowPass._get(), Reads, 2, &Write, 1, Detail.ShadowSize / 8, Detail.ShadowSize / 8, 1))
		{
			return false;
		}
	}

	return IsTileMade || DrawDome(Cmd);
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
