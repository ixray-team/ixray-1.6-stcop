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
// A level of the noise that frays the clouds, out of shaders\volumetrics\nubisnoise, once (CloudLayer.cpp): the file has no
// levels of its own. Each is made from the file itself: a texture is not read while a level of it is written
#include "common\common_samplers.hlsli"

Texture3D<float4> s_cloud_source : register(t0);
RWTexture3D<float4> u_cloud_erosion : register(u0); // rg: curls, coarse and fine, ba: the walls between round cells, coarse and fine

[numthreads(4, 4, 4)]
void cs_main(uint3 id : SV_DispatchThreadID)
{
    uint3 size, source;
    u_cloud_erosion.GetDimensions(size.x, size.y, size.z);
    s_cloud_source.GetDimensions(source.x, source.y, source.z);

    if (any(id >= size)) {
        return;
    }

    uint3 taps = max(source / size, 1u);
    float4 sum = 0.0f;

    for (uint z = 0u; z < taps.z; ++z) {
        for (uint y = 0u; y < taps.y; ++y) {
            for (uint x = 0u; x < taps.x; ++x) {
                sum += s_cloud_source.Load(int4(id * taps + uint3(x, y, z), 0));
            }
        }
    }

    u_cloud_erosion[id] = sum / float(taps.x * taps.y * taps.z);
}
