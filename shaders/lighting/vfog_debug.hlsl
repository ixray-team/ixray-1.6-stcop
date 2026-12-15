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
// One layer of a volume of the froxel fog as it is, for the Render debug window ($user$vfog_debug): the layer is
// r_vfog_debug_slice, the volume r_vfog_debug_volume (media: scattered light and extinction per metre; integrated:
// the light scattered in front of the layer's far end and the share let through; history: what of the sun's light
// reached each froxel, in red, as vfog_inject keeps it over frames)
#define VFOG_NO_VOLUME
#include "common\vfog_common.hlsli"

Texture3D<float4> s_vfog_shown : register(t0);
RWTexture2D<float4> u_vfog_debug : register(u0);

[numthreads(8, 8, 1)]
void cs_main(uint3 texel : SV_DispatchThreadID)
{
    if (any(texel.xy >= uint2(vfog_grid.xy))) {
        return;
    }

    u_vfog_debug[texel.xy] = s_vfog_shown[uint3(texel.xy, uint(vfog_ray.w))];
}
