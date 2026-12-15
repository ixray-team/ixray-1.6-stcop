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
// A level of the froxel fog's scattered image added to the one twice its size, which the pass blends over
// (phase_vfog_scatter): nine taps a texel of the source apart, as the bloom's way up
#include "common\common.hlsli"
#include "common\post_cb.hlsli"

float4 ps_main(PSInputFullscreen I) : SV_Target
{
    float2 step = 2.0f * upsample_params.zw * view_uv.xy;
    float4 sum = 0.0f;

    for (int y = -1; y <= 1; ++y) {
        for (int x = -1; x <= 1; ++x) {
            sum += s_image.SampleLevel(smp_rtlinear, min(I.texcoord + step * float2(x, y), view_uv.zw), 0.0f) * ((2.0f - abs(float(x))) * (2.0f - abs(float(y))));
        }
    }

    return sum / 16.0f;
}
