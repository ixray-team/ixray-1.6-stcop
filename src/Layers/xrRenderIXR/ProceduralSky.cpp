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
#include "ProceduralSky.h"
#include "xrRender_console.h"
#include "dxRenderDeviceRender.h"
#include "ShaderConstants.h"
#include "dxEnvironmentRender.h"
#include "../../xrEngine/IGame_Level.h"
#include "../../xrEngine/Environment.h"

namespace
{
constexpr u32 ViewWidth = 192;
constexpr u32 ViewHeight = 108;
constexpr u32 CubeSize = 128;
constexpr u32 CubeMips = 8;
// Preserve the reference daylight on an open white plane at 45 degrees. Exposure belongs to the camera.
constexpr float DayDiffuse = 0.27f;
// The sun's height, degrees, under which nothing is left of this sky, and from which it is all there is
constexpr float NightHeight = -8.0f;
constexpr float DuskHeight = -4.0f;
// With r_sky_sun luma the sun keeps its brightness down to the horizon; what is over the ground loses it this many degrees under
constexpr float HighDusk = 2.0f;
// How far from the sun's middle the clouds glow with it, radians: past 8 degrees less than shows
constexpr float DiscGlow = 0.14f;

float Luminance(const Fvector3& Colour)
{
	return LightUnits::Luminance(Colour);
}

// 1 by day, 0 at night: how much of the sky and of its sun is the procedural one
float DayShare(float SunUp)
{
	const float Dusk = std::clamp((rad2deg(std::asin(SunUp)) - NightHeight) / (DuskHeight - NightHeight), 0.0f, 1.0f);
	return Dusk * Dusk * (3.0f - 2.0f * Dusk);
}

// How much of the weather's own cubes is mixed into the sky by day: as the weather has it, or r_sky_cubemap for them all
float CubemapShare(const CEnvDescriptorMixer& Env)
{
	return std::clamp(g_SkyCubemap >= 0.0f ? g_SkyCubemap : Env.SkyCubemap, 0.0f, 1.0f);
}

// Device is a macro NriDevice.h does not survive: the editors are asked before it is taken away
bool IsEditor()
{
	return Device.IsEditorMode();
}
} // namespace

#undef Device
#include "../../xrRHI/Nri/NriDevice.h"

ProceduralSky::~ProceduralSky()
{
	Destroy();
}

void ProceduralSky::Destroy()
{
	CubeWrites.push_back(ViewWrite);
	CubeWrites.push_back(DiffuseWrite);

	for (nri::Descriptor* View : CubeWrites)
	{
		if (View && GRHI && GRHI->Nri)
		{
			GRHI->Nri->Retire(View);
		}
	}

	CubeWrites.clear();
	ViewWrite = nullptr;
	DiffuseWrite = nullptr;
	DiffusePass = nullptr;

	for (ref_texture* Texture : { &Transmittance, &Multiple, &ViewTable, &Cube, &Diffuse, &Weather[0], &Weather[1] })
	{
		if (*Texture)
		{
			(*Texture)->surface_set(nullptr);
			*Texture = nullptr;
		}
	}

	ViewPass = nullptr;
	CubePass = nullptr;
	IsOn = false;
	IsStanding = false;
	HasFailed = false;
	ViewSunUp = 2.0f;
	CubeScale = -1.0f;
}

bool ProceduralSky::MakeTables()
{
	const auto Upload = [](ref_texture& Texture, const char* Name, const xr_vector<Fvector4>& Table, u32 Width, u32 Height)
	{
		RHITextureDesc Desc;
		Desc.Width = Width;
		Desc.Height = Height;
		Desc.Format = ERHI_FORMAT::R32G32B32A32_FLOAT;
		Desc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE;
		RHISubResource Level = {};
		Level.Data = Table.data();
		Level.RowPitch = Width * sizeof(Fvector4);
		Level.DepthPitch = Level.RowPitch * Height;

		if (!Texture)
		{
			Texture.create(Name);
		}

		Texture->Make(Desc, &Level);
		return Texture->BoundView() != nullptr;
	};

	ViewSunUp = 2.0f;
	CubeScale = -1.0f;
	return Upload(Transmittance, "$user$sky_transmittance", Tables.TransmittanceTable(), Atmosphere::TransmittanceWidth, Atmosphere::TransmittanceHeight) &&
		Upload(Multiple, "$user$sky_multiple", Tables.MultipleTable(), Atmosphere::MultipleSize, Atmosphere::MultipleSize);
}

bool ProceduralSky::Make()
{
	RHITextureDesc Desc;
	Desc.Width = ViewWidth;
	Desc.Height = ViewHeight;
	Desc.Format = ERHI_FORMAT::R16G16B16A16_FLOAT;
	Desc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE | ERHI_BIND_FLAG::UNORDERED_ACCESS;
	ViewTable.create("$user$sky_view");
	ViewTable->Make(Desc, nullptr);
	ViewWrite = ViewTable->Resource().VolumeStorageView(0);

	// Nine signed RGB coefficients and the horizontal sky response packed in alpha.
	Desc.Width = 9;
	Desc.Height = 1;
	Diffuse.create("$user$sky_diffuse");
	Diffuse->Make(Desc, nullptr);
	DiffuseWrite = Diffuse->Resource().VolumeStorageView(0);

	Desc.Width = CubeSize;
	Desc.Height = CubeSize;
	Desc.ArraySize = 6;
	Desc.MipLevels = CubeMips;
	Desc.MiscFlags = u32(ERHI_RESOURCE_MISC_FLAG::TEXTURECUBE);
	Cube.create("$user$sky_cube");
	Cube->Make(Desc, nullptr);
	bool IsMade = ViewWrite && ViewTable->BoundView() && Cube->BoundView();

	for (u32 Mip = 0; Mip < CubeMips && IsMade; ++Mip)
	{
		CubeWrites.push_back(Cube->Resource().LayersStorageView(Mip));
		IsMade = CubeWrites.back() != nullptr;
	}

	Weather[0].create("$user$sky_weather0");
	Weather[1].create("$user$sky_weather1");
	ViewPass = DEV->_CreateCS("sky_view");
	CubePass = DEV->_CreateCS("sky_cube");
	DiffusePass = DEV->_CreateCS("sky_diffuse");
	return IsMade && ViewPass && CubePass && DiffusePass && DiffuseWrite && Diffuse->BoundView() && MakeTables();
}

// The aerosol by steps of six percent: the tables are made anew for each, which a weather that comes in would else ask for
// every frame
static float HazeOf(const CEnvDescriptorMixer& Env)
{
	const float Haze = g_SkyHaze * Env.SkyHaze;
	return Haze < 0.05f ? 0.0f : std::exp2(std::round(std::log2(Haze) * 12.0f) / 12.0f);
}

bool ProceduralSky::IsWanted() const
{
	return g_SkyModel && !HasFailed && ForwardShadingQuality() >= 1 && g_pGameLevel && !IsEditor() && RFrame.HasEnv();
}

void ProceduralSky::BuildAir(float Haze)
{
	if (Tables.IsBuilt(Haze))
	{
		return;
	}

	constexpr float Halfway = 0.70711f;
	Tables.Build(Haze);
	Fvector3 Reference;
	Tables.SkyMean(Halfway, &Reference);
	Unit = 1.0f / std::max(Luminance(Reference), 1e-6f);
	SunUnit = std::max(Luminance(Tables.SunAtGround(Halfway)), 1e-6f);
	MeanSunUp = 2.0f;
	RimSunUp = 2.0f;
	IsAirNew = true;
}

void ProceduralSky::TakeMean(float SunUp)
{
	if (std::abs(MeanSunUp - SunUp) > 1e-5f)
	{
		MeanSunUp = SunUp;
		Mean = Tables.SkyMean(SunUp, &Horizontal).mul(Unit);
		Horizontal.mul(Unit);
	}
}

float ProceduralSky::OwnShare(const CEnvDescriptorMixer& Env) const
{
	return IsWanted() ? 1.0f - CubemapShare(Env) : 0.0f;
}

Fvector3 ProceduralSky::SunThroughAt(float Over, float SunUp) const
{
	return SunShare > 0.0f ? Tables.SunAbove(Over, std::clamp(SunUp, -1.0f, 1.0f)) : Fvector3{ 1.0f, 1.0f, 1.0f };
}

Fvector3 ProceduralSky::ClearSun(const Fvector3& Through) const
{
	Fvector3 Light;
	Light.mul(Through, SunShare / SunUnit);
	return Light;
}

Fvector3 ProceduralSky::HighSun(const CEnvDescriptorMixer& Env, const Fvector3& Through) const
{
	Fvector3 Light = LightUnits::Decode(Env.SkySunColor);

	if (SunShare > 0.0f)
	{
		Fvector3 Own = Tint(LightUnits::Decode(Env.HighSunColor), Through);

		if (g_SkySun == 2)
		{
			Own.mul(std::clamp(1.0f + rad2deg(std::asin(std::clamp(Env.SkySun.y, -1.0f, 1.0f))) / HighDusk, 0.0f, 1.0f));
		}

		Light.lerp(Light, Own, SunShare);
	}

	return Light;
}

float ProceduralSky::AirHaze() const
{
	return IsWanted() ? HazeOf(RFrame.Env()) : 1.0f;
}

void ProceduralSky::LightWeather(CEnvDescriptorMixer& Env)
{
	SunShare = 0.0f;

	// The moon's light is as the weather has it: the air is worked out for the sun
	if (g_SkySun == 0 || Env.IsMoon || !IsWanted())
	{
		return;
	}

	const float SunUp = std::clamp(Env.SkySun.y, -1.0f, 1.0f);
	const float Share = DayShare(SunUp);

	if (!(Share > 0.0f))
	{
		return;
	}

	BuildAir(HazeOf(Env));
	SunShare = Share;
	// By the luma the weather says how bright the sun is, under the horizon too: the hue stays that of the horizon there
	SunThrough = Tables.SunAtGround(g_SkySun == 2 ? std::max(SunUp, 0.0f) : SunUp);
	const Fvector3 Flash = { Env.sun_color.x - Env.SkySunColor.x, Env.sun_color.y - Env.SkySunColor.y, Env.sun_color.z - Env.SkySunColor.z };
	Env.sun_color.add(SunColour(Env.SkySunColor), Flash);
}

Fvector3 ProceduralSky::SunColour(const Fvector3& Weather) const
{
	if (!(SunShare > 0.0f))
	{
		return Weather;
	}

	// The weather's colours are gamma, the air works on light
	const Fvector3 Light = LightUnits::Decode(Weather);
	const Fvector3 Tinted = Tint(Light, SunThrough);
	Fvector3 Result;

	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		Result[Channel] = LightUnits::Encode(Light[Channel] + (Tinted[Channel] - Light[Channel]) * SunShare);
	}

	return Result;
}

Fvector3 ProceduralSky::Tint(const Fvector3& Light, const Fvector3& Through) const
{
	const float Bright = Luminance(Light);

	if (!(Bright > 0.0f))
	{
		return { 0.0f, 0.0f, 0.0f };
	}

	// As bright as the weather has the sun
	Fvector3 Tinted;

	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		Tinted[Channel] = Through[Channel] * (1.0f + (Light[Channel] / Bright - 1.0f) * g_SkySunTint);
	}

	return Tinted.mul(Bright / (g_SkySun == 2 ? std::max(Luminance(Tinted), 1e-6f) : SunUnit));
}

void ProceduralSky::Prepare()
{
	IsOn = false;
	Sun.w = 0.0f;
	OwnDisc = 0.0f;
	DiscHigh.set(0.0f, 0.0f, 0.0f, 0.0f);
	DiscLow.set(0.0f, 0.0f, 0.0f, 0.0f);

	if (!g_SkyModel)
	{
		HasFailed = false;
		return;
	}

	if (!IsWanted())
	{
		return;
	}

	PROF_EVENT("ProceduralSky::Prepare");
	const CEnvDescriptorMixer& Env = RFrame.Env();
	const float SunUp = std::clamp(Env.SkySun.y, -1.0f, 1.0f);
	const float Share = DayShare(SunUp) * (1.0f - CubemapShare(Env));
	// Under the horizon too: the sprite does not come back there for a sun that has set
	OwnDisc = g_SkyDisc > 0.0f && !Env.IsMoon ? 1.0f - CubemapShare(Env) : 0.0f;

	if (!(Share > 0.0f))
	{
		return;
	}

	const float Haze = HazeOf(Env);
	BuildAir(Haze);

	if (!ViewTable ? !Make() : IsAirNew && !MakeTables())
	{
		Msg("! Procedural sky: its textures could not be made, the weather's sky stays");
		Destroy();
		HasFailed = true;
		return;
	}

	IsAirNew = false;

	TakeMean(SunUp);
	Sun.set(Env.SkySun.x, Env.SkySun.y, Env.SkySun.z, Share);
	Air.set(DayDiffuse * g_SkyBrightness, Unit, Haze, Env.weight);
	IsOn = true;
}

void ProceduralSky::LightDisc(const CloudLayer& Clouds)
{
	const float Radius = deg2rad(g_SkyDiscSize) * 0.5f;

	// All of it is under the horizon
	if (!IsOn || !(OwnDisc > 0.0f) || Sun.y < -Radius)
	{
		return;
	}

	// Near the horizon the air takes more of the lower edge than of the upper one. What is under the horizon is not drawn
	const float Cloudiness = Clouds.IsActive() ? Clouds.Cloudiness() : 0.0f;
	const auto Edge = [&](float SunUp)
	{
		return RImplementation.Units.SunOver(Cloudiness, SunThroughAt(0.0f, std::max(SunUp, 0.0f))).mul(g_SkyDisc * OwnDisc);
	};

	const Fvector3 Upper = Edge(Sun.y + Radius);
	const Fvector3 Lower = Edge(Sun.y - Radius);
	DiscHigh.set(Upper.x, Upper.y, Upper.z, Radius);
	DiscLow.set(Lower.x, Lower.y, Lower.z, DiscGlow);
}

void ProceduralSky::MixLight(Fvector3& Light, const CloudLayer* Over, bool IsFlashed, bool IsHorizontal) const
{
	if (!IsOn)
	{
		return;
	}

	Fvector3 Own;
	Own.mul(IsHorizontal ? Horizontal : Mean, Air.x);

	// The weather's sky has its clouds painted in it, this one is clear
	if (Over)
	{
		Over->Cover(Own, IsFlashed);
	}

	Light.lerp(Light, Own, Sun.w);
}

float ProceduralSky::Horizon(Fvector3 (&Terms)[3])
{
	if (!IsOn)
	{
		return 0.0f;
	}

	if (std::abs(RimSunUp - Sun.y) > 1e-5f)
	{
		PROF_EVENT("ProceduralSky::Horizon");
		RimSunUp = Sun.y;
		Tables.Horizon(Sun.y, Rim);
	}

	for (u32 Index = 0; Index < 3; ++Index)
	{
		Terms[Index].mul(Rim[Index], Unit * Air.x);
	}

	return Sun.w;
}

float ProceduralSky::Flash(const CEnvDescriptorMixer& Env)
{
	constexpr float Brightest = 4.0f;
	const float Ratio = (Luminance(Env.sky_color) + 0.02f) / (Luminance(Env.SteadySkyColor) + 0.02f);
	return std::clamp(LightUnits::Decode(Ratio), 1.0f, Brightest);
}

void ProceduralSky::Render(GfxCmdList& Cmd)
{
	if (IsOn)
	{
		// Every frame, so that a frame that keeps the table and the cube shows it does
		GPU_EVENT(ProceduralSky);
		NriPass& Nri = RImplementation.NriPasses;
		bool IsDrawn = true;

		if (std::abs(ViewSunUp - Sun.y) > 1e-5f)
		{
			GPU_EVENT(sky_view);
			const NriBinding Reads[2] = { { 0, nullptr, 0, Transmittance->BoundView() }, { 1, nullptr, 0, Multiple->BoundView() } };
			const NriBinding Write = { 0, nullptr, 0, ViewWrite, nullptr, false, ViewTable->Resource().Texture };
			IsDrawn = Nri.Dispatch(Cmd, ViewPass._get(), Reads, 2, &Write, 1, (ViewWidth + 7) / 8, (ViewHeight + 7) / 8, 1);
			ViewSunUp = IsDrawn ? Sun.y : 2.0f;
		}

		const CEnvDescriptorMixer& Env = RFrame.Env();
		const dxEnvDescriptorMixerRender& Mixer = *static_cast<const dxEnvDescriptorMixerRender*>(&*Env.m_pDescriptorMixer);
		const bool IsMixed = Sun.w < 1.0f;
		nri::Descriptor* Views[2] = {};

		for (u32 Index = 0; IsMixed && Index < 2 && Index < Mixer.sky_r_textures.size(); ++Index)
		{
			Weather[Index]->Alias(Mixer.sky_r_textures[Index].second._get());
			Views[Index] = Weather[Index]->BoundView();
		}

		// A twentieth of a degree or a two-hundredth of the brightness: less shows in no mirror. With the weather's sky in it
		// the cube follows that in the same steps, and the clouds in it each time a map of them is finished
		const u32 CloudTurn = RImplementation.Clouds.DomeTurn();
		const CloudWisps& Wisps = RImplementation.Wisps;
		const u32 WispTurn = Wisps.Turn();
		const Fvector4 Look = { Env.sky_color.x, Env.sky_color.y, Env.sky_color.z, Env.sky_rotation };
		const auto IsOff = [](float Held, float Wanted, float Step) { return std::abs(Held - Wanted) > Step; };
		const bool IsWeatherNew = IsMixed && (Views[0] != CubeViews[0] || Views[1] != CubeViews[1] || IsOff(CubeBlend, Air.w, 0.005f) || IsOff(CubeWeather.x, Look.x, 0.003f) ||
			IsOff(CubeWeather.y, Look.y, 0.003f) || IsOff(CubeWeather.z, Look.z, 0.003f) || IsOff(CubeWeather.w, Look.w, 0.001f));
		const bool IsCubeOld = CubeClouds != CloudTurn || CubeWisps != WispTurn || IsOff(CubeWispShare, Wisps.SkyLight.w, 0.01f) || IsWeatherNew || IsMixed != (CubeSun.w < 1.0f) || IsOff(CubeSun.w, Sun.w, 0.005f) || IsOff(CubeScale, Air.x, 0.005f * Air.x) ||
			_sqr(CubeSun.x - Sun.x) + _sqr(CubeSun.y - Sun.y) + _sqr(CubeSun.z - Sun.z) > 7.6e-7f;

		if (IsDrawn && IsCubeOld)
		{
			GPU_EVENT(sky_cube);
			NriBinding Reads[5] = { { 0, nullptr, 0, ViewTable->BoundView() } };
			u32 ReadCount = 1;

			for (u32 Index = 0; Index < 2; ++Index)
			{
				if (Views[Index])
				{
					Reads[ReadCount++] = { Index + 1, nullptr, 0, Views[Index] };
				}
			}

			if (CloudTurn)
			{
				Reads[ReadCount++] = { 3, nullptr, 0, RImplementation.Clouds.Dome(1)->BoundView() };
			}

			if (WispTurn)
			{
				Reads[ReadCount++] = { 4, nullptr, 0, Wisps.Picture()->BoundView() };
			}

			for (u32 Mip = 0; Mip < CubeMips && IsDrawn; ++Mip)
			{
				const u32 Groups = ((CubeSize >> Mip) + 7) / 8;
				const NriBinding Write = { 0, nullptr, 0, CubeWrites[Mip], nullptr, false, Cube->Resource().Texture };
				IsDrawn = Nri.Dispatch(Cmd, CubePass._get(), Reads, ReadCount, &Write, 1, Groups, Groups, 6);
			}

			if (IsDrawn)
			{
				GPU_EVENT(sky_diffuse);
				const NriBinding Source = { 0, nullptr, 0, Cube->BoundView() };
				const NriBinding Target = { 0, nullptr, 0, DiffuseWrite, nullptr, false, Diffuse->Resource().Texture };
				IsDrawn = Nri.Dispatch(Cmd, DiffusePass._get(), &Source, 1, &Target, 1, 1, 1, 1);
			}

			CubeSun = Sun;
			CubeWeather = Look;
			CubeBlend = Air.w;
			std::copy_n(Views, 2, CubeViews);
			CubeClouds = CloudTurn;
			CubeWisps = WispTurn;
			CubeWispShare = Wisps.SkyLight.w;
			CubeScale = IsDrawn ? Air.x : -1.0f;
		}

		// The dispatch has told why. The constants of this frame stay as they are, the next one has the weather's sky
		HasFailed = !IsDrawn;
	}

	const bool Stands = IsOn && !HasFailed;

	if (IsStanding != Stands)
	{
		IsStanding = Stands;
		dxEnvironmentRender::AliasSky();
	}
}
