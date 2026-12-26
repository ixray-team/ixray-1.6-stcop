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
// The high clouds of ice (CloudWisps.cpp, docs/engine/clouds.md): how much of the sky they cover on a way, and the light
// they send. Before the include, s_cloud_wisps, the picture of them, is declared by the shader
#ifndef CLOUD_WISPS_HLSLI
#define CLOUD_WISPS_HLSLI

#include "common\fixed_cb.hlsli"
#include "common\common_samplers.hlsli"

// The forward lobe of ice, its Henyey-Greenstein asymmetry, how much of the sun's light goes by it, and how much evenly, the
// light that has turned many times with it: as bright as the thin edges of the clouds under them (lighting\cloud_dome.hlsl)
#define WISPS_LOBE 0.8f
#define WISPS_ONCE 0.5f
#define WISPS_EVEN 1.1f
// The picture has an even veil between its wisps: what of it is left out, and how much the rest is drawn out
#define WISPS_VEIL 0.2f
#define WISPS_CONTRAST 1.5f
// The air in front of them: how much of them it hides overhead, and how flat a way it is that ends in it
#define WISPS_AIR 0.05f
#define WISPS_FLAT 0.06f

// returns the place of the picture a unit way over the horizon is found at: overhead in its middle, the horizon a circle
// that touches its sides
float2 cloud_wisps_uv(float3 way)
{
    return 0.5f + 0.5f * way.xz / (1.0f + way.y);
}

// returns the way on which they were before the wind took them a part of their whole way, for a unit way up
float3 cloud_wisps_before(float3 way, float part)
{
    return normalize(float3(way.x - cloud_wisps_drift.x * part * way.y, way.y, way.z - cloud_wisps_drift.y * part * way.y));
}

// returns the share of what lies behind them that they cover. Lod: the picture's level
float cloud_wisps_taken(float3 way, float lod)
{
    float taken = 0.0f;

    [branch] if (way.y > 0.0f) {
        // Each copy leaps back where the other one alone is seen. The second is turned half round: another sky
        float turn = cloud_wisps_sun.w;
        float2 first = cloud_wisps_uv(cloud_wisps_before(way, frac(turn + 0.5f) - 0.5f));
        float2 second = 1.0f - cloud_wisps_uv(cloud_wisps_before(way, turn - 0.5f));
        float held = lerp(s_cloud_wisps.SampleLevel(smp_linear, first, lod).x, s_cloud_wisps.SampleLevel(smp_linear, second, lod).x, 0.5f - 0.5f * cos(6.2831853f * turn));
        float seen = exp(-WISPS_AIR / (way.y + WISPS_FLAT)) * smoothstep(0.0f, 0.08f, way.y);
        taken = saturate((held - WISPS_VEIL) * WISPS_CONTRAST) * cloud_wisps.w * seen;
    }

    return taken;
}

// returns the light a whole cover of them sends along a unit way, linear
float3 cloud_wisps_light(float3 way)
{
    float square = 1.0f + WISPS_LOBE * WISPS_LOBE - 2.0f * WISPS_LOBE * dot(way, cloud_wisps_way.xyz);
    float lobe = (1.0f - WISPS_LOBE * WISPS_LOBE) / (square * sqrt(square));
    return cloud_wisps.rgb + cloud_wisps_sun.rgb * (WISPS_EVEN * cloud_wisps_drift.w + WISPS_ONCE * lobe * cloud_wisps_drift.z);
}
#endif
