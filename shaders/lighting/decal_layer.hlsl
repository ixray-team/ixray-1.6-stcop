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
#include "common\common_samplers.hlsli"

#define DECAL_LAYER 256

Texture2D<float4> s_decal_source : register(t0);
RWTexture2DArray<unorm float4> u_decal_layer : register(u0);

// A decal's texture as one level of its layer of s_decals: a texel is the box of the first level's texels under it
[numthreads(8, 8, 1)]
void cs_main(uint3 texel : SV_DispatchThreadID)
{
    uint3 size;
    u_decal_layer.GetDimensions(size.x, size.y, size.z);

    if (any(texel.xy >= size.xy)) {
        return;
    }

    uint2 source;
    s_decal_source.GetDimensions(source.x, source.y);
    float level = max(log2(float(max(source.x, source.y)) / DECAL_LAYER), 0.0f);
    uint box = DECAL_LAYER / size.x;
    float4 sum = 0.0f;

    for (uint index = 0; index < box * box; ++index) {
        float2 position = float2(texel.xy * box + uint2(index % box, index / box)) + 0.5f;
        sum += s_decal_source.SampleLevel(smp_linear, position / DECAL_LAYER, level);
    }

    u_decal_layer[uint3(texel.xy, 0)] = sum / float(box * box);
}
