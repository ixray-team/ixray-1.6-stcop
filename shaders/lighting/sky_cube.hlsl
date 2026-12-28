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
// The procedural sky as a cube laid as the weather's sky cubes are: linear HDR, the sky over the horizon drawn out over the
// five sides that are not the lower one. Everything that reads those cubes reads this one unchanged. A dispatch a level,
// each made from the sky itself. The clouds of r_clouds are in it, by the newest finished map of their dome, and the high ones behind them
#define SKY_READS
Texture2D<float4> s_sky_view : register(t0);
TextureCube<float4> s_sky0 : register(t1);
TextureCube<float4> s_sky1 : register(t2);
Texture2D<float4> s_cloud_dome : register(t3);
Texture2D<float> s_cloud_wisps : register(t4);
RWTexture2DArray<float4> u_sky_cube : register(u0);
#include "common\sky_common.hlsli"
#include "common\cloud_dome.hlsli"
#include "common\cloud_wisps.hlsli"

// The picture's level whose texel is about a ray of the cube's first level
#define SKY_WISPS_LEVEL 3.0f

// returns the way of the world a point of the cube stands for: RemapVector of common\common_functions.hlsli back
float3 sky_cube_way(uint side, float2 at)
{
    float3 way;

    switch (side) {
        case 0u: way = float3(1.0f, -at.y, -at.x); break;
        case 1u: way = float3(-1.0f, -at.y, at.x); break;
        case 2u: way = float3(at.x, 1.0f, at.y); break;
        case 3u: way = float3(at.x, -1.0f, -at.y); break;
        case 4u: way = float3(at.x, -at.y, 1.0f); break;
        default: way = float3(-at.x, -at.y, -1.0f); break;
    }

#ifndef USE_FULL_SKY_SPHERE
    if (side == 3u) {
        float far = min(1.0f / max(max(abs(way.x), abs(way.z)), 1e-4f), 3.0f);
        way = float3(way.x * far, 0.5f - 0.5f * far, way.z * far);
    } else {
        way.y = way.y * 0.5f + 0.5f;
    }
#endif

    return normalize(way);
}

// returns the light of the sky a unit way looks at, through the clouds in front of it
float3 sky_clouded(float3 way)
{
    float3 light = sky_light(way);

    [branch] if (cloud_wisps.w > 0.0f) {
        light = lerp(light, cloud_wisps_light(way), cloud_wisps_taken(way, SKY_WISPS_LEVEL));
    }

    [branch] if (cloud_dome_last.w > 0.0f) {
        float4 held = s_cloud_dome.SampleLevel(smp_rtlinear, cloud_dome_uv(cloud_dome_point(way) + cloud_dome_last.xyz), 0.0f);
        light = light * held.a + held.rgb;
    }

    return light;
}

[numthreads(8, 8, 1)]
void cs_main(uint3 id : SV_DispatchThreadID)
{
    uint width, height, sides;
    u_sky_cube.GetDimensions(width, height, sides);

    if (any(id.xy >= uint2(width, height))) {
        return;
    }

    // The map of the clouds is finer than the first level
    uint taps = clamp(128u / width, cloud_dome_last.w > 0.0f ? 2u : 1u, 8u);
    float3 light = 0.0f;

    for (uint row = 0u; row < taps; ++row) {
        for (uint column = 0u; column < taps; ++column) {
            float2 at = (float2(id.xy) + (float2(column, row) + 0.5f) / float(taps)) / float2(width, height) * 2.0f - 1.0f;
            light += sky_clouded(sky_cube_way(id.z, at));
        }
    }

    // SkyCubeLight distinguishes this linear cube from weather DDS by its alpha.
    u_sky_cube[id] = float4(max(light / float(taps * taps), 0.0f), -1.0f);
}
