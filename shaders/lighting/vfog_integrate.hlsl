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
// The froxels' air marched from the eye along each column of the grid (VolumetricFog.cpp). Each layer is taken as even
// air and integrated whole (Hillaire, Physically Based and Unified Volumetric Rendering, 2015): what it scatters is
// dimmed by itself as well as by what lies in front of it, so the result does not depend on how thick the layers are.
// Layer i stores, at its far boundary, the light scattered to the eye (rgb) and the share let through (a)
#define VFOG_NO_VOLUME
#include "common\vfog_common.hlsli"

Texture3D<float4> s_vfog_media : register(t0);
RWTexture3D<float4> u_vfog_integrated : register(u0);

[numthreads(8, 8, 1)]
void cs_main(uint3 column : SV_DispatchThreadID)
{
    uint3 size = uint3(vfog_grid.xyz);

    if (any(column.xy >= size.xy)) {
        return;
    }

    // Metres along the ray through the column's centre for a metre of view depth
    float ray = vfog_ray_length((float2(column.xy) + 0.5f) / vfog_grid.xy);
    float3 scattered = 0.0f;
    float through = 1.0f;
    float near = 0.0f;

    for (uint layer = 0u; layer < size.z; ++layer) {
        float far = vfog_boundary(float(layer + 1u));
        float4 media = s_vfog_media[uint3(column.xy, layer)];
        // What the layer scatters is dimmed by itself: its light times its length times (1 - left) / its optical depth,
        // which goes to one in air that hides nothing. A lamp's beam may be scattered by more than the air hides
        // (r_vfog_beam), down to air of no extinction at all; and a layer of none leaves the share let through as it
        // is, where a least extinction took it below one, which a half float keeps as 0.9995
        float span = (far - near) * ray;
        float depth = media.a * span;
        float left = exp(-depth);
        scattered += through * media.rgb * span * (depth > 1e-4f ? (1.0f - left) / depth : 1.0f - 0.5f * depth);
        through *= left;

        u_vfog_integrated[uint3(column.xy, layer)] = float4(scattered, through);
        near = far;
    }
}
