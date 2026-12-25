/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Shaders
***************************************************************************************
* Anyone may use, copy, modify and distribute this shader file, changed or
* unchanged, as part of the IX-Ray engine, its games and their modifications.
* It may not be sold on its own.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of this file.
**************************************************************************************/
// What the clouds take of a light behind them that is far brighter than the sky: the maps lighting\cloud_dome.hlsl makes
// beside those of the dome, an older and a newer. With no clouds nothing is bound, which reads as 0
#ifndef CLOUD_TAKEN_HLSLI
#define CLOUD_TAKEN_HLSLI

#include "common\cloud_dome.hlsli"

Texture2D<float> s_cloud_taken0 : register(t25);
Texture2D<float> s_cloud_taken1 : register(t26);

// returns the share a light on a unit way loses
float cloud_taken(float3 way)
{
    float3 at = cloud_dome_point(way);
    float taken = s_cloud_taken1.SampleLevel(smp_rtlinear, cloud_dome_uv(at + cloud_dome_last.xyz), 0.0f);

    [branch] if (cloud_dome_old.w < 1.0f) {
        taken = lerp(s_cloud_taken0.SampleLevel(smp_rtlinear, cloud_dome_uv(at + cloud_dome_old.xyz), 0.0f), taken, cloud_dome_old.w);
    }

    return saturate(taken);
}
#endif
