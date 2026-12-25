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
// How much of a cloud there may be over every place and at every height, by how much of the sky they cover: made anew when
// that changes (CloudLayer.cpp). common\clouds.hlsli reads it
#include "common\fixed_cb.hlsli"
#include "common\common_samplers.hlsli"

Texture2D<float4> s_cloud_map : register(t0); // shaders\volumetrics\cloudpattern
RWTexture3D<float> u_cloud_cover : register(u0); // xy: the world's xz, z: the height in the layer

// How far a cloud takes to grow from nothing to its full height, in the shares of the map
#define CLOUD_EDGE 0.6f

[numthreads(4, 4, 4)]
void cs_main(uint3 id : SV_DispatchThreadID)
{
    uint3 size;
    u_cloud_cover.GetDimensions(size.x, size.y, size.z);

    if (any(id >= size)) {
        return;
    }

    float2 uv = (float2(id.xy) + 0.5f) / float2(size.xy);
    float2 step_uv = 0.25f / float2(size.xy);
    float2 map = 0.0f;

    for (int tap = 0; tap < 4; ++tap) {
        float2 to = float2(tap & 1, tap >> 1) * 2.0f - 1.0f;
        map += s_cloud_map.SampleLevel(smp_linear, uv + to * step_uv, 0.0f).ar * 0.25f;
    }

    // The map's alpha falls off exponentially: so the share of the map that lies under a value
    float place = 1.0f - exp(-3.7f * map.x);
    float from = (1.0f - cloud_weather.x) * (1.0f + CLOUD_EDGE) - CLOUD_EDGE;
    float grown = saturate((place - from) / CLOUD_EDGE);
    // The deeper in a cloud, the higher its top, and by the map's red not everywhere the same
    float top = 0.3f + 0.7f * grown * lerp(0.45f, 1.0f, sqrt(saturate(map.y)));
    float height = float(id.z) / float(size.z - 1u);
    u_cloud_cover[id] = grown * smoothstep(0.0f, 0.12f, height) * (1.0f - smoothstep(0.35f * top, top, height));
}
