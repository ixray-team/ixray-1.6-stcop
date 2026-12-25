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
// How deep the columns around each column of the froxel grid are seen (VolumetricFog::Light,
// docs/engine/volumetric-fog.md): the furthest of lighting\vfog_depth.hlsl over the column and the eight around it (x)
// and over the twenty-four around it (y). vfog_inject asks both of every froxel, the first of its history and the
// second of whether a pixel reads it; looked up there, a froxel of 144 layers a column read nine and twenty-five
// columns each
#define VFOG_NO_VOLUME
#include "common\vfog_common.hlsli"

Texture2D<float> s_vfog_column : register(t0);
RWTexture2D<float2> u_vfog_depth : register(u0);

[numthreads(8, 8, 1)]
void cs_main(uint3 column : SV_DispatchThreadID)
{
    if (any(column.xy >= uint2(vfog_grid.xy))) {
        return;
    }

    int2 last = int2(vfog_grid.xy) - 1;
    float2 deepest = 0.0f;

    for (int y = -2; y <= 2; ++y) {
        for (int x = -2; x <= 2; ++x) {
            float depth = s_vfog_column.Load(int3(clamp(int2(column.xy) + int2(x, y), 0, last), 0));
            deepest.y = max(deepest.y, depth);

            if (abs(x) <= 1 && abs(y) <= 1) {
                deepest.x = max(deepest.x, depth);
            }
        }
    }

    u_vfog_depth[column.xy] = deepest;
}
