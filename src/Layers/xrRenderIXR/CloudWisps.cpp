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
#include "CloudWisps.h"
#include "xrRender_console.h"
#include "dxRenderDeviceRender.h"
#include "../../xrEngine/Environment.h"

namespace
{
constexpr const char* WispsSourceName = "shaders\\volumetrics\\cloudwisps";
// How high they are, m, and the way the wind takes a copy before it starts anew, in those heights
constexpr float WispsHeight = 9000.0f;
constexpr float WispsReach = 0.4f;
// The wind up there, times the one the low clouds go by
constexpr float WispsWindRise = 2.5f;
} // namespace

void CloudWisps::Destroy()
{
	Source = nullptr;
	HasFailed = false;
	SkyLight.w = 0.0f;
}

bool CloudWisps::Load()
{
	if (Source || HasFailed)
	{
		return !HasFailed;
	}

	string_path Path = {};

	if (FS.exist(Path, _game_textures_, WispsSourceName, ".dds"))
	{
		Source = DEV->_CreateTexture(WispsSourceName);
		Source->EnsureLoaded();
	}

	if (!Source || !Source->BoundView())
	{
		Msg("! Clouds: no texture '%s', there are no high ones", WispsSourceName);
		Source = nullptr;
		HasFailed = true;
	}

	return !HasFailed;
}

void CloudWisps::Prepare(const CloudLayer& Clouds)
{
	SkyLight.w = 0.0f;

	if (!g_Clouds)
	{
		Destroy();
		return;
	}

	if (!Clouds.IsReplacing())
	{
		return;
	}

	const CEnvDescriptorMixer& Env = RFrame.Env();

	// The wind goes on while they are not seen
	if (DriftFrame != RFrame.dwFrame)
	{
		DriftFrame = RFrame.dwFrame;
		Phase += Clouds.Speed() * WispsWindRise * RFrame.fTimeDelta / (WispsReach * WispsHeight);
		Phase -= std::floor(Phase);
	}

	const float Share = std::clamp((g_Clouds == 2 ? float(CEnvDescriptor::CloudWispsDefault) : Env.CloudWisps) * g_CloudWisps, 0.0f, 1.0f);

	if (!(Share > 0.0f) || !Load())
	{
		return;
	}

	PROF_EVENT("CloudWisps::Prepare");

	// Lit as the low clouds are (CloudLayer::LightUp), but from their own height, where a sun that has set for the ground
	// and for those still shines. A flash of lightning can be in it: nothing here outlives the frame
	const Fvector3 Tint = Clouds.Tint();
	const Fvector3 Parts = Clouds.LightParts();
	const float Bright = std::max(g_CloudBrightness, 0.0f) * ProceduralSky::Flash(Env);
	const Fvector3 Sun = RImplementation.Units.SunOver(Clouds.Cloudiness(), RImplementation.Sky.SunThroughAt(WispsHeight * 0.001f, Env.SkySun.y));
	Fvector3 Around = LightUnits::WeatherSky(Env.SteadySkyColor);
	RImplementation.Sky.MixLight(Around);

	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		SunLight[Channel] = 0.25f * Sun[Channel] * Tint[Channel] * Bright;
		SkyLight[Channel] = Around[Channel] * Tint[Channel] * Bright * Parts.z;
	}

	SkyLight.w = Share;
	SunLight.w = Phase;

	Fvector3 Way = Env.SkySun;

	if (Env.IsMoon)
	{
		Way.invert(Env.SteadySunDir);
	}

	Way.normalize();
	SunWay.set(Way.x, Way.y, Way.z, 0.0f);
	Fvector3 Wind;
	Wind.setHP(Env.wind_direction, 0.0f);
	Drift.set(Wind.x * WispsReach, Wind.z * WispsReach, Parts.x, Parts.y);
}
