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
// The cube around the eye (common\mirror_cube.hlsli) as six lobes, one along each of the world's axes, both ways: what
// the froxel fog knows of the light near the eye (VolumetricFog.cpp, docs/engine/volumetric-fog.md). A texel a lobe, two
// rows: row 0 the light the lobe's side of the cube holds, linear, by its share (.a: how much of the side is the
// scene, the rest the sky); row 1 .x how far that side is from the cube's middle, metres. Settled over frames: the
// cube's faces are drawn a few a frame and the eye moves
#include "common\fixed_cb.hlsli"
#include "common\common_samplers.hlsli"

Texture2D<float4> s_vfog_capture : register(t0); // the cube as its octahedral map, levels blurred by roughness
TextureCube<float> s_vfog_capture_dist : register(t1); // how far each texel of the cube is from the eye
Texture2D<float4> s_vfog_lobes_before : register(t2); // the lobes of the frame before
RWTexture2D<float4> u_vfog_lobes : register(u0);

#define VFOG_LOBE_TAPS 8

// returns where a direction lies in the octahedral map, as mirror_oct of common\mirror_cube.hlsli
float2 vfog_oct(float3 dir)
{
    dir /= abs(dir.x) + abs(dir.y) + abs(dir.z);
    float2 folded = (1.0f - abs(dir.zx)) * float2(dir.x >= 0.0f ? 1.0f : -1.0f, dir.z >= 0.0f ? 1.0f : -1.0f);
    return (dir.y >= 0.0f ? dir.xz : folded) * 0.5f + 0.5f;
}

[numthreads(6, 1, 1)]
void cs_main(uint3 lobe : SV_DispatchThreadID)
{
    // +x, -x, +y, -y, +z, -z
    float3 axis = float3(uint3(0u, 1u, 2u) == (lobe.x >> 1u)) * ((lobe.x & 1u) ? -1.0f : 1.0f);
    float3 side = axis.yzx;
    float3 up = axis.zxy;

    // The map's blurriest level is the side's light already; the middle of the side and its four quarters
    float width;
    float height;
    float levels;
    s_vfog_capture.GetDimensions(0u, width, height, levels);
    float level = min(max(levels - 1.0f, 0.0f), 6.0f);
    float4 light = s_vfog_capture.SampleLevel(smp_rtlinear, vfog_oct(axis), level) * 2.0f;
    light += s_vfog_capture.SampleLevel(smp_rtlinear, vfog_oct(axis + 0.5f * side + 0.5f * up), level);
    light += s_vfog_capture.SampleLevel(smp_rtlinear, vfog_oct(axis - 0.5f * side + 0.5f * up), level);
    light += s_vfog_capture.SampleLevel(smp_rtlinear, vfog_oct(axis + 0.5f * side - 0.5f * up), level);
    light += s_vfog_capture.SampleLevel(smp_rtlinear, vfog_oct(axis - 0.5f * side - 0.5f * up), level);
    light /= 6.0f;
    light = float4(min(max(light.rgb, 0.0f), 20.0f), saturate(light.a));

    // How far the side is: the harmonic mean over its face, which what is near weighs most in, as it does in the light
    // a point takes from it
    float near_sum = 0.0f;

    for (int row = 0; row < VFOG_LOBE_TAPS; ++row) {
        for (int column = 0; column < VFOG_LOBE_TAPS; ++column) {
            float2 at = (float2(column, row) + 0.5f) / float(VFOG_LOBE_TAPS) * 2.0f - 1.0f;
            float held = s_vfog_capture_dist.SampleLevel(smp_nofilter, axis + at.x * side + at.y * up, 0.0f);
            near_sum += 1.0f / max(held, 0.25f);
        }
    }

    float reach = float(VFOG_LOBE_TAPS * VFOG_LOBE_TAPS) / near_sum;

    // With no history kept the texels of the frame before are not read: what a new target holds is anything
    float keep = saturate(vfog_local.y);

    [branch] if (keep > 0.0f) {
        light = lerp(light, s_vfog_lobes_before.Load(int3(lobe.x, 0, 0)), keep);
        reach = lerp(reach, s_vfog_lobes_before.Load(int3(lobe.x, 1, 0)).x, keep);
    }

    u_vfog_lobes[uint2(lobe.x, 0u)] = light;
    u_vfog_lobes[uint2(lobe.x, 1u)] = float4(reach, 0.0f, 0.0f, 0.0f);
}
