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
// The dome of the clouds (CloudLayer.cpp, docs/engine/clouds.md): the clouds over the eye as a square map of the ways up
// from the horizon, rgb the light they send, linear, a the share of what lies behind them that is seen. The upper half of
// an octahedron, turned by 45 degrees so that it fills the square: its edge is the horizon
#ifndef CLOUD_DOME_HLSLI
#define CLOUD_DOME_HLSLI

#include "common\fixed_cb.hlsli"

// returns the unit way a place of the map stands for
float3 cloud_dome_way(float2 uv)
{
    float2 at = uv * 2.0f - 1.0f;
    float2 side = float2(at.x + at.y, at.x - at.y) * 0.5f;
    return normalize(float3(side.x, 1.0f - abs(side.x) - abs(side.y), side.y));
}

// returns the place of the map a way, of any length, is found at. Under the horizon it is the horizon's
float2 cloud_dome_uv(float3 way)
{
    float up = max(way.y, 0.0f);
    float2 side = way.xz / max(abs(way.x) + up + abs(way.z), 1e-6f);
    return float2(side.x + side.y, side.x - side.y) * 0.5f + 0.5f;
}

// returns the point, from the eye, where the clouds on a unit way are taken to be: a third of the layer up. A map made
// where the eye and the wind had been a moment before has them along another way
float3 cloud_dome_point(float3 way)
{
    float over = max(cloud_layer.x + 0.3f / cloud_layer.y - cloud_weather.w, 50.0f);
    float up = max(way.y, 0.0f);
    return way * (2.0f * over / (up + sqrt(up * up + 4.0f * cloud_layer.z * over)));
}
#endif
