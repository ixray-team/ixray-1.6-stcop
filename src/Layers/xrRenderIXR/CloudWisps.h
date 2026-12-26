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
#pragma once

#include "SH_Texture.h"

class CloudLayer;

// The high clouds of ice behind those of r_clouds: one picture of a whole sky of them (shaders\volumetrics\cloudwisps),
// drawn over the sky and lit anew every frame (common\cloud_wisps.hlsli). The wind carries two copies of it in turns, each
// back to where it began while the other one is seen. docs/engine/clouds.md
class CloudWisps final
{
public:
	CloudWisps() = default;
	CloudWisps(const CloudWisps&) = delete;
	CloudWisps& operator=(const CloudWisps&) = delete;

	void Destroy();
	// By the frame's weather, before its constants. Clouds: prepared for the frame
	void Prepare(const CloudLayer& Clouds);
	bool IsActive() const { return SkyLight.w > 0.0f; }
	CTexture* Picture() const { return Source._get(); }
	// Another number each time the wind has changed them so that a mirror shows it, 0 while there are none
	u32 Turn() const { return IsActive() ? 1 + u32(Phase * 64.0f) : 0; }

	// cloud_wisps, cloud_wisps_sun, cloud_wisps_way and cloud_wisps_drift of fixed_cb.hlsli
	Fvector4 SkyLight = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 SunLight = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 SunWay = { 0.0f, 1.0f, 0.0f, 0.0f };
	Fvector4 Drift = { 0.0f, 0.0f, 0.0f, 0.0f };

private:
	bool Load();

	ref_texture Source;
	// Not looked for again until the clouds are turned off
	bool HasFailed = false;
	// How much of a copy's way is gone, 0 to 1
	float Phase = 0.0f;
	u32 DriftFrame = u32(-1);
};
