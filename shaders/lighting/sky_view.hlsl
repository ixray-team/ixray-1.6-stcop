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
// The clear sky seen from the ground, for a sun that lights the air by sky_air.y: across, from the sun's side of the
// world to the side away from it, down the rows from the horizon to straight up, half of them in the lowest quarter. No
// disc of the sun in it.
Texture2D<float4> s_sky_transmittance : register(t0); // what the air lets through to its top, Atmosphere::SunLight
Texture2D<float4> s_sky_multiple : register(t1); // what is scattered more than once, Atmosphere::MultipleLight
RWTexture2D<float4> u_sky_view : register(u0);
#include "common\sky_air.hlsli"

#define SKY_STEPS 30

[numthreads(8, 8, 1)]
void cs_main(uint3 id : SV_DispatchThreadID)
{
    if (any(id.xy >= uint2(SKY_VIEW_SIZE))) {
        return;
    }

    float2 share = float2(id.xy) / (SKY_VIEW_SIZE - 1.0f);
    float lowest = sky_horizon();
    float up = sin(lerp(lowest, 0.5f * SKY_PI, share.y * share.y));
    float turn = 1.0f - 2.0f * share.x * share.x;
    float sun_up = clamp(sky_sun.y, -1.0f, 1.0f);
    float along = clamp(up * sun_up + sky_root(1.0f - up * up) * sky_root(1.0f - sun_up * sun_up) * turn, -1.0f, 1.0f);

    float3 light, left;
    sky_air_along(up, sun_up, along, sky_to_top(SKY_EYE, up), sky_air.z, 0.0f, SKY_STEPS, light, left);
    u_sky_view[id.xy] = float4(max(light, 0.0f) * sky_air.y, 1.0f);
}
