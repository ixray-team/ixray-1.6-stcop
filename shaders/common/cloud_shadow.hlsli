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
// The clouds' shadow (CloudLayer.cpp, docs/engine/clouds.md): how much of the sun's light the layer lets through along
// every ray to the sun, a map laid over the world round the camera. A ray is named by where it meets the world's zero
// height. The surfaces and the froxel fog read the one map, so a shadow on the ground and the shaft over it meet
#ifndef CLOUD_SHADOW_HLSLI
#define CLOUD_SHADOW_HLSLI

#include "common\fixed_cb.hlsli"
#include "common\common_samplers.hlsli"

// The clouds of r_clouds shade the frame, the sliding texture of the old ones (s_sunmask) does not
#define CLOUD_SHADOW_ON (cloud_shade_map.w > 0.0f)

// returns how high a point of the world is in the layer: 0 at its base, 1 at its top
float cloud_height(float3 at)
{
    float2 away = at.xz - cloud_weather.yz;
    return (at.y + dot(away, away) * cloud_layer.z - cloud_layer.x) * cloud_layer.y;
}

#ifndef CLOUD_SHADOW_NO_MAP
Texture2D<float> s_cloud_shadow : register(t60);

// returns how much of the sun's light gets through the clouds to a point of the world, linear, 0-1. Past the map it is
// the mean of the clouds' cover
float cloud_shadow(float3 at)
{
    float share = cloud_shade_map.y;

    [branch] if (cloud_shade_map.x > 0.0f) {
        float2 place = (at.xz - cloud_shade.xy * at.y - cloud_shade.zw) * cloud_shade_map.x;
        float inside = saturate((0.5f - max(abs(place.x), abs(place.y))) * 16.0f);
        share = lerp(share, s_cloud_shadow.SampleLevel(smp_rtlinear, place + 0.5f, 0.0f), inside);
        // Above the layer's base less of it is in the way
        float height = cloud_height(at);

        [branch] if (height > 0.0f) {
            share = pow(max(share, 1e-4f), saturate(1.0f - height));
        }
    }

    return share;
}

// returns cloud_shadow as a share of a light that is decoded after it (a gamma value, as L_sun_color is)
float cloud_shadow_encoded(float3 at)
{
    return pow(max(cloud_shadow(at), 0.0f), 1.0f / 2.2f);
}
#endif
#endif
