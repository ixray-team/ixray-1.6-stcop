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
#include "LightUnits.h"
#include "xrRender_console.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/IGame_Persistent.h"

namespace
{
constexpr float Gamma = 2.2f;
// What the weathers were set by: at these the light is as they have it
constexpr float SunLumscale = 1.1f;
constexpr float HemiLumscale = 0.95f;
// The clear weather's sun at noon
constexpr float ClearSun = 0.85f;
// The least an open sky lights a level by: a night's sky texture goes down to next to nothing
constexpr float NightLight = 0.004f;
// The clouds, as a share of the sky, from which the weather's sun is taken to be the one under them, and at which it is
constexpr float BrokenClouds = 0.5f;
constexpr float ClosedClouds = 0.9f;
// How much of the fog's hue is the weather's
constexpr float FogHue = 0.5f;
} // namespace

float LightUnits::Decode(float Value)
{
	return std::pow(std::max(Value, 0.0f), Gamma);
}

float LightUnits::Encode(float Light)
{
	return std::pow(std::max(Light, 0.0f), 1.0f / Gamma);
}

Fvector3 LightUnits::Decode(const Fvector3& Colour)
{
	return { Decode(Colour.x), Decode(Colour.y), Decode(Colour.z) };
}

float LightUnits::Luminance(const Fvector3& Light)
{
	return Light.x * 0.2126f + Light.y * 0.7152f + Light.z * 0.0722f;
}

void LightUnits::LightSun(CEnvDescriptorMixer& Env)
{
	Share = RImplementation.Sky.OwnShare(Env);
	// The shaders decode the sun with r2_sun_lumscale in it: twice that was four and a half times the light
	const float Scale = std::max(ps_r2_sun_lumscale, 0.0f) / SunLumscale;
	SunScale = Scale > 0.0f ? 1.0f + (Encode(Scale) / Scale - 1.0f) * Share : 1.0f;
	Env.sun_color.mul(SunScale);
}

Fvector3 LightUnits::GroundSun() const
{
	Fvector3 Colour = RImplementation.Sky.SunColour(RFrame.Env().SkySunColor);
	Colour.mul(SunScale * std::max(ps_r2_sun_lumscale, 0.0f));
	return Decode(Colour);
}

Fvector3 LightUnits::SunOver(float Cloudiness, const Fvector3& Through) const
{
	Fvector3 Light = RImplementation.Sky.HighSun(RFrame.Env(), Through);
	Light.mul(Decode(SunScale * std::max(ps_r2_sun_lumscale, 0.0f)));
	const float Closed = std::clamp((Cloudiness - BrokenClouds) / (ClosedClouds - BrokenClouds), 0.0f, 1.0f);
	const float Lift = Closed * Closed * (3.0f - 2.0f * Closed) * Share;

	if (!(Lift > 0.0f))
	{
		return Light;
	}

	// An overcast weather has the sun its clouds let through, next to none: over them it is as on a clear day. The moon's
	// light is as the weather has it
	const Fvector3 Clear = RImplementation.Sky.ClearSun(Through);
	const float Scale = ClearSun * std::max(ps_r2_sun_lumscale, 0.0f) / SunLumscale;

	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		Light[Channel] += std::max(Clear[Channel] * Scale - Light[Channel], 0.0f) * Lift;
	}

	return Light;
}

Fvector3 LightUnits::WeatherSky(const Fvector3& Colour)
{
	const Fvector3& Cube = RFrame.AmbientCube;
	return Decode(Fvector3{ Cube.x * Colour.x * 1.2f, Cube.y * Colour.y * 1.2f, Cube.z * Colour.z * 1.2f });
}

void LightUnits::Settle(const Fvector3& AuthoredHemi, const Fvector3& Ambient)
{
	const CEnvDescriptorMixer& Env = RFrame.Env();
	const CloudLayer& Clouds = RImplementation.Clouds;
	Sky = WeatherSky(Env.sky_color);
	RImplementation.Sky.MixLight(Sky, &Clouds);
	// The level is not lit by a flash of lightning through its sky, only by the bolt
	Fvector3 Steady = WeatherSky(Env.SteadySkyColor);
	RImplementation.Sky.MixLight(Steady, &Clouds, false);
	const float SkyLevel = Luminance(Steady);

	const Fvector3 Fog = Decode(Env.fog_color);
	const float FogLevel = Luminance(Fog);
	Fvector3 FogLight;

	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		FogTint[Channel] = FogLevel > 1e-6f ? 1.0f + (Fog[Channel] / FogLevel - 1.0f) * FogHue : 1.0f;
		FogLight[Channel] = Fog[Channel] + (Sky[Channel] * FogTint[Channel] - Fog[Channel]) * Share;
		FogColour[Channel] = Share > 0.0f ? Encode(FogLight[Channel]) : Env.fog_color[Channel];
	}

	// A white level surface under an even sky is as bright as that sky. The shaders double the sum of the two and decode it.
	// The weather's ambient colour, which is all there is indoors, stays; so does a weather with no light of the sky
	const float HemiLevel = Luminance(Decode(AuthoredHemi));
	const float Scale = Env.m_fAmbientScale * ps_r2_sun_lumscale_hemi / HemiLumscale;
	// The SH holds absolute radiance. Black authored hemi still disables outdoor light.
	DiffuseScale = HemiLevel > 0.0f ? Scale : 0.0f;
	Hemi = AuthoredHemi;

	if (Share > 0.0f && HemiLevel > 0.0f)
	{
		for (u32 Channel = 0; Channel < 3; ++Channel)
		{
			// Too dark a sky keeps its hue, one with none to speak of takes the weather's
			const float Hue = SkyLevel > 1e-5f ? Steady[Channel] / SkyLevel : Decode(AuthoredHemi[Channel]) / HemiLevel;
			const float Around = Hue * std::max(SkyLevel, NightLight) * Scale;
			const float Own = std::max(0.5f * Encode(Around) - Ambient[Channel], 0.0f);
			Hemi[Channel] += (Own - Hemi[Channel]) * Share;
		}
	}

	// For the weather's editor
	EnvLightLevels& Levels = g_pGamePersistent->Environment().Levels;
	const Fvector3 Open = { 2.0f * (Hemi.x + Ambient.x), 2.0f * (Hemi.y + Ambient.y), 2.0f * (Hemi.z + Ambient.z) };
	Levels.Sun = Luminance(GroundSun());
	Levels.SunOver = Clouds.IsActive() ? Luminance(SunOver(Clouds.Cloudiness(), RImplementation.Sky.SunThroughAt(Clouds.Middle(), Env.SkySun.y))) : Levels.Sun;
	Levels.SunThrough = Clouds.SunThrough();
	Levels.Sky = SkyLevel;
	Levels.Ambient = Luminance(Decode(Open));
	if (RImplementation.Sky.IsActive())
	{
		// CPU estimate for the editor. The GPU integrates the actual cloud dome.
		Fvector3 Plane = WeatherSky(Env.SteadySkyColor);
		RImplementation.Sky.MixLight(Plane, &Clouds, false, true);
		const float Estimate = Luminance(Decode(Fvector3{ Ambient.x * 2.0f, Ambient.y * 2.0f, Ambient.z * 2.0f })) + Luminance(Plane) * DiffuseScale;
		Levels.Ambient += (Estimate - Levels.Ambient) * RImplementation.Sky.Sun.w;
	}
	Levels.Fog = Luminance(FogLight);
	Levels.Cloudiness = Clouds.IsReplacing() ? Clouds.Cloudiness() : Env.CloudCover;
	Levels.Share = Share;
}
