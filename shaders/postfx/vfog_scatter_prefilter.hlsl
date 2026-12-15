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
// The first level of the froxel fog's scattered image (CRenderTarget::phase_vfog_scatter, docs/engine/volumetric-fog.md):
// the picture at half size ($user$bloomA) taken to a quarter, every texel by how much of it the fog hides, with that
// share in alpha. Blurred down and up it is what the air smears of the scene behind it; divided by its alpha no texel
// the fog does not hide is in it, so the hands and a near wall do not darken the fog around them. The sky by
// r_vfog_sky and scatter_params.y of its share; the HUD by none
#include "common\common.hlsli"
#include "common\vfog_common.hlsli"
#include "common\post_cb.hlsli"

float4 scatter_tap(float2 uv)
{
    uv = min(uv, view_uv.zw);
    float depth = s_position.SampleLevel(smp_nofilter, uv, 0.0f).x;
    float hidden = 0.0f;

    [branch] if (depth >= 0.02f) {
        bool is_sky = depth >= 1.0f;
        hidden = (1.0f - vfog_sample(uv / view_uv.xy, is_sky ? vfog_sky_depth(uv / view_uv.xy) : GbufferGetViewZ(depth)).a) * (is_sky ? vfog_ray.z * scatter_params.y : 1.0f);
    }

    return float4(min(s_image.SampleLevel(smp_rtlinear, uv, 0.0f).rgb, 64.0f), 1.0f) * hidden;
}

float4 ps_main(PSInputFullscreen I) : SV_Target
{
    // The four texels of the source under the pixel
    float2 step = 0.25f * downsample_params.zw * view_uv.xy;
    return 0.25f * (scatter_tap(I.texcoord + step * float2(-1.0f, -1.0f)) + scatter_tap(I.texcoord + step * float2(1.0f, -1.0f))
        + scatter_tap(I.texcoord + step * float2(-1.0f, 1.0f)) + scatter_tap(I.texcoord + step * float2(1.0f, 1.0f)));
}
