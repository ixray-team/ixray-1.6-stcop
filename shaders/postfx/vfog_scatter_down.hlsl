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
// A level of the froxel fog's scattered image from the one twice its size (phase_vfog_scatter): four taps between its
// texels, sixteen of them weighed as a tent
#include "common\common.hlsli"
#include "common\post_cb.hlsli"

float4 ps_main(PSInputFullscreen I) : SV_Target
{
    float2 step = 0.5f * downsample_params.zw * view_uv.xy;
    return 0.25f * (s_image.SampleLevel(smp_rtlinear, min(I.texcoord + step * float2(-1.0f, -1.0f), view_uv.zw), 0.0f)
        + s_image.SampleLevel(smp_rtlinear, min(I.texcoord + step * float2(1.0f, -1.0f), view_uv.zw), 0.0f)
        + s_image.SampleLevel(smp_rtlinear, min(I.texcoord + step * float2(-1.0f, 1.0f), view_uv.zw), 0.0f)
        + s_image.SampleLevel(smp_rtlinear, min(I.texcoord + step * float2(1.0f, 1.0f), view_uv.zw), 0.0f));
}
