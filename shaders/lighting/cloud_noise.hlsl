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
// A level of the clouds' noise out of shaders\volumetrics\cloudnoise, once (CloudLayer.cpp). Each is made from the file
// itself: a texture is not read while a level of it is written
#include "common\common_samplers.hlsli"

Texture3D<float4> s_cloud_source : register(t0);
RWTexture3D<float2> u_cloud_noise : register(u0); // x: large billows, y: small ones

[numthreads(4, 4, 4)]
void cs_main(uint3 id : SV_DispatchThreadID)
{
    uint3 size, source;
    u_cloud_noise.GetDimensions(size.x, size.y, size.z);
    s_cloud_source.GetDimensions(source.x, source.y, source.z);

    if (any(id >= size)) {
        return;
    }

    uint3 taps = max(source / size, 1u);
    float2 sum = 0.0f;

    for (uint z = 0u; z < taps.z; ++z) {
        for (uint y = 0u; y < taps.y; ++y) {
            for (uint x = 0u; x < taps.x; ++x) {
                sum += s_cloud_source.Load(int4(id * taps + uint3(x, y, z), 0)).ga;
            }
        }
    }

    // The file's green is dark in the middle of a billow. Both keep to a third of their range there, here they fill it
    float2 noise = sum / float(taps.x * taps.y * taps.z);
    u_cloud_noise[id] = saturate((float2(1.0f - noise.x, noise.y) - 0.5f) * 2.5f + 0.5f);
}
