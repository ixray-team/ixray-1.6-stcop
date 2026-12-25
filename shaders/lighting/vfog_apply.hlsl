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
// The froxel fog laid once over everything opaque the frame has drawn, the marks on it included, by the frame's depth
// (VolumetricFog::Apply, docs/engine/volumetric-fog.md). Blended one, srcalpha over the colour's rgb: what is there
// is dimmed by what the air leaves of it and the air's light is added. A mark that multiplies is then fogged as the
// surface under it: laid by each surface, the fog under a mark was multiplied by the mark
#define VFOG_CUBIC
#include "common\common.hlsli"
#include "common\vfog_common.hlsli"

// returns what the pass blends, with a noise in it (r_vfog_dither, vfog_screen.z: how many steps of the colour it
// spans, 0 none). The colour is R11G11B10: a step is 1/64 to 1/128 of a value in red and green and twice that in blue,
// and the fog is the slowest gradient of the frame, laid over all of it: rounded to those steps it stood in bands, in
// the dark most of all, and the grid's own steps showed sharp in it. The pass does not see the colour under it, so
// the noise is a share of the whole sum: what the air adds and what it leaves are scaled by it together. One noise for
// the three channels, so it is grain and no colour; the sum of two (a triangle), so how much of it shows does not
// change with where a value lies between two steps; another every frame, for the eye or the temporal pass to
// average. What is left of a pixel is not touched where the air hides nothing of it: a pixel with no fog has no grain
float4 vfog_dithered(float4 laid, float2 pixel)
{
    float turn = frac(timers.x) * 1024.0f;
    float noise = (Hash(float3(pixel, turn)) + Hash(float3(pixel + 37.0f, turn)) - 1.0f) * vfog_screen.z / 96.0f;
    return float4(laid.rgb * (1.0f + noise * float3(1.0f, 1.0f, 2.0f)), laid.a * (1.0f + noise * saturate((1.0f - laid.a) * 32.0f)));
}

float4 ps_main(PSInputFullscreen input) : SV_Target
{
    float depth = s_position.Load(int3(input.hpos.xy, 0)).x;

    // The HUD keeps its own depth range and is left clear
    [branch] if (!VFOG_DRAWN || depth < 0.02f) {
        return float4(0.0f, 0.0f, 0.0f, 1.0f);
    }

    float2 uv = input.hpos.xy * vfog_screen.xy;

    // The sky writes no depth and stands behind all the air there is: fogged as a point past the weather's fog_far, by
    // r_vfog_sky of that (vfog_ray.z). Left clear, the edge of the level, which is the air's light there, stood out
    // against it as a line
    bool is_sky = depth >= 1.0f;
    float view_depth = is_sky ? vfog_sky_depth(uv) : GbufferGetViewZ(depth);
    float4 fog = vfog_sample(uv, view_depth);

    // The fog's two debug views (debug_view.hlsli), over what the surfaces showed of them: this frame's volume, where
    // theirs was the frame before's. Alpha 0: the colour under it is replaced
    uint mode = uint(debug_view.x);

    // What is left of the pixel as the pass lays it: of the sky by r_vfog_sky of the fog. Shown as the air's own, a
    // sky the fog was taken off (r_vfog_sky 0) still read as hidden
    if (mode == DebugView_VFogTransmittance) {
        return float4((is_sky ? 1.0f - (1.0f - fog.a) * vfog_ray.z : fog.a).xxx, 0.0f);
    }

    if (mode == DebugView_VFogSlice) {
        float k = vfog_layer(view_depth);
        return float4(k >= vfog_grid.z ? 0.35f : debug_hash_color(uint(k) + 1u), 0.0f);
    }

    float4 laid = is_sky ? float4(fog.rgb * vfog_ray.z, 1.0f - (1.0f - fog.a) * vfog_ray.z) : fog;

    [branch] if (vfog_screen.z > 0.0f) {
        laid = vfog_dithered(laid, input.hpos.xy);
    }

    return laid;
}
