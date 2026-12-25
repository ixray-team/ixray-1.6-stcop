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
// The light the air of the procedural sky holds along a way from the eye, and what it lets through: all of it for the sky
// (lighting\sky_view.hlsl), a stretch for the clouds (lighting\cloud_dome.hlsl). Atmosphere::Integrate is the same march.
// Before the include, s_sky_transmittance, what the air lets through to its top (Atmosphere::SunLight), and
// s_sky_multiple, what is scattered more than once (Atmosphere::MultipleLight), are declared by the shader
#ifndef SKY_AIR_HLSLI
#define SKY_AIR_HLSLI

#include "common\sky_common.hlsli"

#define SKY_FORWARD 0.8f
#define SKY_SUN_DISC 0.0093f
// Clear air hides next to nothing of a cloud that is not far over the horizon, and a drawn distance is to be seen. Thickened,
// it is this many times as thick by the ground, from SKY_THICK_LOW km over the eye on less and less, as it is over
// SKY_THICK_HIGH, and up to SKY_THICK_FAR times that at SKY_THICK_REACH km from the eye. Over the bent layer of the clouds
#define SKY_THICK_GROUND 7.0f
#define SKY_THICK_FAR 5.0f
#define SKY_THICK_LOW 0.3f
#define SKY_THICK_HIGH 0.75f
#define SKY_THICK_REACH 10.0f
#define SKY_THICK_BEND 0.00125f // 1 / km, half of one over the radius the clouds bend by (CloudLayer.cpp)

float sky_air_thicker(float way, float up)
{
    float height = way * up + way * way * SKY_THICK_BEND;
    float low = 1.0f - saturate((height - SKY_THICK_LOW) / (SKY_THICK_HIGH - SKY_THICK_LOW));
    return lerp(1.0f, SKY_THICK_GROUND, low) * lerp(1.0f, SKY_THICK_FAR, saturate(way / SKY_THICK_REACH));
}

float3 sky_sun_light(float height, float up)
{
    float horizon = sky_root(sky_horizon_square(height));
    float longest = sky_root(sky_horizon_square(SKY_TOP));
    float shortest = SKY_TOP - height;
    float2 share = float2((sky_to_top(height, up) - shortest) / (horizon + longest - shortest), horizon / longest);
    float seen = saturate((up + horizon / (SKY_GROUND + height)) / SKY_SUN_DISC + 0.5f);
    return s_sky_transmittance.SampleLevel(smp_rtlinear, sky_table_uv(share, float2(256.0f, 64.0f)), 0.0f).rgb * seen;
}

// Up and sun_up: the sines of the way's height and of the sun's, along: the cosine between the two, reach: how far, km,
// haze: the aerosol, 1 a clear day's, thick: how much of SKY_THICK_... the air is thicker by, 0 as it is. light: for a sun
// that lights the air by 1
void sky_air_along(float up, float sun_up, float along, float reach, float haze, float thick, int steps, out float3 light, out float3 left)
{
    float square = SKY_FORWARD * SKY_FORWARD;
    float rayleigh_phase = 3.0f * (1.0f + along * along) / (16.0f * SKY_PI);
    float mie_phase = 3.0f * (1.0f - square) * (1.0f + along * along) / (8.0f * SKY_PI * (2.0f + square) * pow(1.0f + square - 2.0f * SKY_FORWARD * along, 1.5f));
    float radius = SKY_GROUND + SKY_EYE;
    left = 1.0f;
    light = 0.0f;

    for (int i = 0; i < steps; ++i) {
        float2 ends = float2(i, i + 1) / float(steps);
        ends *= ends;
        float way = reach * lerp(ends.x, ends.y, 0.3f);
        float stretch = reach * (ends.y - ends.x) * lerp(1.0f, sky_air_thicker(way, up), thick);
        float raised = sky_horizon_square(SKY_EYE) + way * way + 2.0f * radius * way * up;
        float height = clamp(raised / (sqrt(max(raised + SKY_GROUND * SKY_GROUND, 0.0f)) + SKY_GROUND), 0.0f, SKY_TOP);
        float up_there = clamp((radius * sun_up + way * along) / (SKY_GROUND + height), -1.0f, 1.0f);

        float3 rayleigh = float3(0.005802f, 0.013558f, 0.0331f) * exp(-height / 8.0f);
        float mie = exp(-height / 1.2f) * haze;
        float3 ozone = float3(0.00065f, 0.001881f, 0.000085f) * saturate(1.0f - abs(height - 25.0f) / 15.0f);
        float3 extinction = rayleigh + 0.00444f * mie + ozone;
        float3 around = s_sky_multiple.SampleLevel(smp_rtlinear, sky_table_uv(float2(up_there * 0.5f + 0.5f, height / SKY_TOP), 32.0f), 0.0f).rgb;
        float3 scattered = sky_sun_light(height, up_there) * (rayleigh * rayleigh_phase + 0.003996f * mie * mie_phase) + around * (rayleigh + 0.003996f * mie);

        float3 through = exp(-extinction * stretch);
        light += left * scattered * (1.0f - through) / max(extinction, 1e-9f);
        left *= through;
    }
}
#endif
