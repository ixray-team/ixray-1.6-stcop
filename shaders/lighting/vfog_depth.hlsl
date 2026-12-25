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
// How deep each column of the froxel grid is seen (VolumetricFog::Light, docs/engine/volumetric-fog.md): the furthest
// view depth, m, of everything opaque in the pixels the column covers. vfog_inject lights no froxel that starts
// past what its column and the columns around it see: no pixel reads it. The sky and the HUD, which keeps its own depth
// range, count as endlessly far: nothing is hidden behind them.
// A group a column: its threads share the column's pixels out, four to a read, and meet in the group's memory. One
// thread a column walked up to 32 x 32 pixels a read at a time, and the pass cost as much as lighting the air
#define VFOG_NO_VOLUME
#include "common\vfog_common.hlsli"

// The threads of a group along each of its sides: at r_vfog_pixel_size 32 a thread reads sixteen times, at 10 one to
// four times, at 4 a quarter of them read at all
#define VFOG_DEPTH_SIDE 4u

Texture2D<float> s_frame_depth : register(t0);
SamplerState smp_nofilter : register(s0);
RWTexture2D<float> u_vfog_depth : register(u0);

groupshared float group_deepest[VFOG_DEPTH_SIDE * VFOG_DEPTH_SIDE];

[numthreads(VFOG_DEPTH_SIDE, VFOG_DEPTH_SIDE, 1)]
void cs_main(uint3 column : SV_GroupID, uint3 part : SV_GroupThreadID, uint part_idx : SV_GroupIndex)
{
    // To the nearest whole: one over one over 1920 is 1919.9999, and cut to a whole it lost the view's last column
    float2 size = round(1.0f / vfog_screen.xy);
    uint2 from = uint2(float2(column.xy) / vfog_grid.xy * size);
    uint2 to = min(uint2(ceil(float2(column.xy + 1u) / vfog_grid.xy * size)), uint2(size));

    // The column in blocks of two pixels by two, a read each, and the blocks that are this thread's
    uint2 blocks = (to - from + 1u) / 2u;
    uint2 first = blocks * part.xy / VFOG_DEPTH_SIDE;
    uint2 last = blocks * (part.xy + 1u) / VFOG_DEPTH_SIDE;

    // The view is held in the corner of the depth, which may be larger
    float2 depth_size;
    s_frame_depth.GetDimensions(depth_size.x, depth_size.y);
    float deepest = 0.0f;

    [loop] for (uint y = first.y; y < last.y; ++y) {
        [loop] for (uint x = first.x; x < last.x; ++x) {
            uint2 corner = from + uint2(x, y) * 2u;
            // A gather's texels: the lower left one, then counter-clockwise; w is the corner itself
            float4 depth = s_frame_depth.GatherRed(smp_nofilter, float2(corner + 1u) / depth_size);
            depth = depth < 0.02f ? 1.0f : depth;
            // A column an odd number of pixels wide or high: the block's far pixels are the next column's
            float2 inside = float2(corner + 1u < to);
            deepest = max(deepest, max(max(depth.w, depth.z * inside.x), max(depth.x, depth.y * inside.x) * inside.y));
        }
    }

    group_deepest[part_idx] = deepest;
    GroupMemoryBarrierWithGroupSync();

    if (part_idx != 0u) {
        return;
    }

    for (uint other_idx = 1u; other_idx < VFOG_DEPTH_SIDE * VFOG_DEPTH_SIDE; ++other_idx) {
        deepest = max(deepest, group_deepest[other_idx]);
    }

    u_vfog_depth[column.xy] = deepest >= 1.0f ? 1e6f : rcp(m_invP._43 * deepest + m_invP._44);
}
