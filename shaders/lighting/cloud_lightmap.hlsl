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
// The light in the clouds' layer (CloudLayer.cpp), a volume that repeats over the world as they do: how deep in them a place is
// on its way to the sun, and how much of an even sky gets to it. A layer of it a frame, cloud_form.w, or all of them. Coarse:
// cloud_dome.hlsl looks at what is near a place itself
Texture2D<float4> s_cloud_map : register(t0);
Texture3D<float2> s_cloud_noise : register(t1);
Texture2D<float4> s_cloud_profile : register(t4);
Texture3D<float4> s_cloud_erosion : register(t5);
RWTexture3D<float2> u_cloud_lightmap : register(u0); // x: the optical depth to the sun, y: the share of the sky, 0-1

#define CLOUD_SHADOW_NO_MAP
#include "common\clouds.hlsli"

// The steps of a ray, each this many times as long as the one before, and how far it goes at the most, m
#define CLOUD_LIGHT_GROWTH 1.35f
#define CLOUD_LIGHT_SUN_STEPS 12
#define CLOUD_LIGHT_SUN_REACH 6000.0f
#define CLOUD_LIGHT_SKY_STEPS 3
#define CLOUD_LIGHT_SKY_REACH 2500.0f
#define CLOUD_LIGHT_SKY_RAYS 4
// The length of a step the density is read at its level 0.5 for, m
#define CLOUD_LIGHT_STEP 25.0f

// returns the optical depth of the clouds along a way to where the layer ends. Lod: the finest the density is read at
float cloud_depth_along(float3 at, float3 way, float height, int steps, float reach, float lod)
{
    float left = height > 0.0f && way.y < 0.0f ? height / -way.y : (1.0f - height) / max(way.y, 1e-3f);
    float metres = min(left / cloud_layer.y, reach) * (CLOUD_LIGHT_GROWTH - 1.0f) / (pow(CLOUD_LIGHT_GROWTH, float(steps)) - 1.0f);
    float depth = 0.0f;
    float from = 0.0f;

    [loop] for (int step_idx = 0; step_idx < steps; ++step_idx) {
        depth += cloud_density(at + way * (from + 0.5f * metres), clamp(0.5f + 0.5f * log2(max(metres, 1.0f) / CLOUD_LIGHT_STEP), lod, 4.0f)) * metres;
        from += metres;
        metres *= CLOUD_LIGHT_GROWTH;
    }

    return depth * cloud_layer.w;
}

[numthreads(8, 8, 1)]
void cs_main(uint3 id : SV_DispatchThreadID)
{
    uint3 size;
    u_cloud_lightmap.GetDimensions(size.x, size.y, size.z);
    uint3 texel = uint3(id.xy, id.z + uint(max(cloud_form.w, 0.0f)));

    if (any(texel >= size)) {
        return;
    }

    // Of the places a texel stands for, the one nearest the eye: a storm repeats twice as far as this does
    float2 place = (float2(texel.xy) + 0.5f) / float2(size.xy) + cloud_drift.xz * cloud_drift.w;
    place += round(cloud_weather.yz * cloud_drift.w - place);
    place /= cloud_drift.w;
    float height = clamp(float(texel.z) / float(size.z - 1u), 0.002f, 0.998f);
    float2 away = place - cloud_weather.yz;
    float3 at = float3(place.x, cloud_layer.x + height / cloud_layer.y - dot(away, away) * cloud_layer.z, place.y);

    // An even sky by a few ways up, turned from texel to texel. Its light turns again and again too: the more orders of it, the
    // deeper they go, as the sun's in cloud_dome.hlsl
    float turn = float(texel.x * 7u + texel.y * 3u + texel.z) * 1.7f;
    float open = 0.0f;

    [loop] for (int ray = 0; ray < CLOUD_LIGHT_SKY_RAYS; ++ray) {
        float up = (float(ray) + 0.5f) / float(CLOUD_LIGHT_SKY_RAYS);
        float2 side;
        sincos(turn + 2.4f * float(ray), side.y, side.x);
        side *= sqrt(1.0f - up * up);
        float depth = cloud_depth_along(at, float3(side.x, up, side.y), height, CLOUD_LIGHT_SKY_STEPS, CLOUD_LIGHT_SKY_REACH, 1.5f);
        open += dot(exp(-depth * float4(1.0f, 0.25f, 0.0625f, 0.015625f)), float4(1.0f, 0.8f, 0.64f, 0.512f)) / 2.952f;
    }

    u_cloud_lightmap[texel] = float2(cloud_depth_along(at, cloud_sun_way.xyz, height, CLOUD_LIGHT_SUN_STEPS, CLOUD_LIGHT_SUN_REACH, 2.5f), open / float(CLOUD_LIGHT_SKY_RAYS));
}
