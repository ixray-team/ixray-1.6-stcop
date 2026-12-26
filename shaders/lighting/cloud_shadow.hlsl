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
// The clouds' shadow map, every frame (CloudLayer.cpp): a texel marches one ray to the sun through the layer.
// common\cloud_shadow.hlsli reads it
#define CLOUD_SHADOW_NO_MAP
#include "common\fixed_cb.hlsli"
#include "common\common_samplers.hlsli"

Texture2D<float4> s_cloud_map : register(t0);
Texture3D<float2> s_cloud_noise : register(t1);
Texture2D<float4> s_cloud_profile : register(t4);
Texture3D<float4> s_cloud_erosion : register(t5);
RWTexture2D<float> u_cloud_shadow : register(u0);

#include "common\clouds.hlsli"

// The most steps of a ray (cloud_march.z) go this far, m: 75 m each with 48 of them. A ray straight up takes a third
#define CLOUD_SHADOW_MARCH 3600.0f
// The length of a step the density is read at its level 2 for, m
#define CLOUD_SHADOW_STEP 75.0f

[numthreads(8, 8, 1)]
void cs_main(uint3 id : SV_DispatchThreadID)
{
    uint2 size;
    u_cloud_shadow.GetDimensions(size.x, size.y);

    if (any(id.xy >= size)) {
        return;
    }

    // Where the ray meets the world's zero, and its way for a metre up
    float2 start = cloud_shade.zw + ((float2(id.xy) + 0.5f) / float2(size) - 0.5f) / cloud_shade_map.x;
    float3 way = float3(cloud_shade.x, 1.0f, cloud_shade.y);
    float3 from = float3(start.x, 0.0f, start.y);
    float2 ends = cloud_ends(from, way);
    float metres = max(ends.y - ends.x, 0.0f) * length(way);
    float count = clamp(ceil(metres * cloud_march.z / CLOUD_SHADOW_MARCH), ceil(cloud_march.z / 3.0f), cloud_march.z);
    float lod = clamp(2.0f + log2(max(metres / count, 1.0f) / CLOUD_SHADOW_STEP), 2.0f, 4.0f);
    // What a step through the thickest cloud takes
    float most = cloud_layer.w * metres / count;
    float depth = 0.0f;

    // Past a depth of 7 a thousandth is left
    [loop] for (float index = 0.5f; index < count && depth < 7.0f; index += 1.0f) {
        float up = lerp(ends.x, ends.y, index / count);
        depth += cloud_density(from + way * up, lod) * most;
    }

    u_cloud_shadow[id.xy] = lerp(1.0f, exp(-depth), cloud_shade_map.z);
}
