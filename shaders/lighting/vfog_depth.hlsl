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
// range, count as endlessly far: nothing is hidden behind them
#define VFOG_NO_VOLUME
#include "common\vfog_common.hlsli"

Texture2D<float> s_frame_depth : register(t0);
RWTexture2D<float> u_vfog_depth : register(u0);

[numthreads(8, 8, 1)]
void cs_main(uint3 column : SV_DispatchThreadID)
{
    if (any(column.xy >= uint2(vfog_grid.xy))) {
        return;
    }

    // To the nearest whole: one over one over 1920 is 1919.9999, and cut to a whole it lost the view's last column
    float2 size = round(1.0f / vfog_screen.xy);
    uint2 from = uint2(float2(column.xy) / vfog_grid.xy * size);
    uint2 to = min(uint2(ceil(float2(column.xy + 1u) / vfog_grid.xy * size)), uint2(size));
    float deepest = 0.0f;

    [loop] for (uint y = from.y; y < to.y; ++y) {
        [loop] for (uint x = from.x; x < to.x; ++x) {
            float depth = s_frame_depth.Load(int3(x, y, 0));
            deepest = max(deepest, depth < 0.02f ? 1.0f : depth);
        }
    }

    u_vfog_depth[column.xy] = deepest >= 1.0f ? 1e6f : rcp(m_invP._43 * deepest + m_invP._44);
}
