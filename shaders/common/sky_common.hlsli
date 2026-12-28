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
// The procedural sky (ProceduralSky.cpp, docs/engine/procedural-sky.md): how its table is laid out, how the weather's own
// sky cubes are read by a way in the world, and the two mixed. Before the include, s_sky_view and the cubes s_sky0,
// s_sky1 are declared by the shader where SKY_READS is defined
#ifndef SKY_COMMON_HLSLI
#define SKY_COMMON_HLSLI

#include "common\fixed_cb.hlsli"
#include "common\common_samplers.hlsli"

#define SKY_PI 3.14159265f
#define SKY_GAMMA 2.2f
#define SKY_GROUND 6360.0f
#define SKY_TOP 100.0f
#define SKY_EYE 0.1f

static const float2 SKY_VIEW_SIZE = float2(192.0f, 108.0f);

// Atmosphere.cpp has the same three
float sky_root(float value)
{
    return sqrt(max(value, 0.0f));
}

float sky_horizon_square(float height)
{
    return height * (2.0f * SKY_GROUND + height);
}

float sky_to_top(float height, float up)
{
    float radius = SKY_GROUND + height;
    return max(-radius * up + sky_root(radius * radius * up * up + sky_horizon_square(SKY_TOP) - sky_horizon_square(height)), 0.0f);
}

// returns the height, radians, of the horizon as the eye has it: the table's first row
float sky_horizon()
{
    return -asin(sky_root(sky_horizon_square(SKY_EYE)) / (SKY_GROUND + SKY_EYE));
}

// returns the uv at which a table holds a share of its side, 0 and 1 at the middles of its first and last texels
float2 sky_table_uv(float2 share, float2 size)
{
    return (0.5f + saturate(share) * (size - 1.0f)) / size;
}

#ifdef SKY_READS
// returns the clear sky's light a unit way looks at. Under the horizon it stays the horizon's: past the edge of a level
// there is no ground to see
float3 sky_procedural(float3 way)
{
    float lowest = sky_horizon();
    float row = sky_root((asin(clamp(way.y, -1.0f, 1.0f)) - lowest) / (0.5f * SKY_PI - lowest));
    float2 side = way.xz;
    float2 sun_side = sky_sun.xz;
    float reach = dot(side, side) * dot(sun_side, sun_side);
    float turn = reach > 1e-10f ? dot(side, sun_side) * rsqrt(reach) : 1.0f;
    float2 uv = sky_table_uv(float2(sky_root(0.5f - 0.5f * turn), row), SKY_VIEW_SIZE);
    return s_sky_view.SampleLevel(smp_rtlinear, uv, 0.0f).rgb * sky_air.x;
}

// returns the weather's sky a way looks at, linear: its cubes turned by sky_rotation and laid as effects\sky.hlsl has it
float3 sky_of_weather(float3 way)
{
    float2 turn;
    sincos(sky_weather.w, turn.x, turn.y);
    float3 at = float3(way.x * turn.y - way.z * turn.x, way.y, way.x * turn.x + way.z * turn.y);
#ifndef USE_FULL_SKY_SPHERE
    at /= max(abs(at.x), max(abs(at.y), abs(at.z)));
    at.y = at.y * 2.0f - 1.0f;
#endif
    float3 held = lerp(pow(abs(s_sky0.SampleLevel(smp_rtlinear, at, 0.0f).rgb), SKY_GAMMA), pow(abs(s_sky1.SampleLevel(smp_rtlinear, at, 0.0f).rgb), SKY_GAMMA), sky_air.w);
#ifdef USE_BGRA_SKYCOLOR
    held *= pow(abs(sky_weather.zyx), SKY_GAMMA);
#else
    held *= pow(abs(sky_weather.xyz), SKY_GAMMA);
#endif
    return held;
}

float3 sky_light(float3 way)
{
    float3 light = 0.0f;

    [branch] if (sky_sun.w > 0.0f) {
        light = sky_procedural(way) * sky_sun.w;
    }

    [branch] if (sky_sun.w < 1.0f) {
        light += sky_of_weather(way) * (1.0f - sky_sun.w);
    }

    return light;
}
#endif

#endif
