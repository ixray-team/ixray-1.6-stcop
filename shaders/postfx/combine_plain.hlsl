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
#include "common\common.hlsli"
#include "common\post_cb.hlsli"

// The whole of low shading quality's frame after the scene, in place of the scale, the bloom, the exposure and
// combine_2: the gamma scene scaled to the target, what lies above the knee rolled off below one, the saturation
// and the vignette. No exposure: the classic frame is shown as it is lit
static const float knee = 0.75f;

float3 ps_main(PSInputFullscreen I) : SV_Target
{
    float3 color = max(s_image.SampleLevel(smp_rtlinear, I.texcoord, 0.0f).rgb, 0.0f);
    float3 over = max(color - knee, 0.0f);
    color = min(color, knee) + over / (1.0f + over / (1.0f - knee));
    color = max(lerp(dot(color, 0.33f).xxx, color, spp_params.x), 0.0f);

    [branch] if (spp_params.y > 0.5f) {
        color *= 1.0f - saturate(distance(I.texcoord / view_uv.xy, float2(0.5f, 0.5f)));
    }

    return color;
}
