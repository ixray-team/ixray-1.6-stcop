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
// The clouds' density (CloudLayer.cpp, docs/engine/clouds.md): one function for everything that marches them, the ray of a
// pixel and the ray to the sun alike. Before the include, s_cloud_cover and s_cloud_noise are declared by the shader
#ifndef CLOUDS_HLSLI
#define CLOUDS_HLSLI

#include "common\fixed_cb.hlsli"
#include "common\common_samplers.hlsli"
#include "common\cloud_shadow.hlsli"

// The sizes of the noise's octaves, m: each divides the one before and the size of the map, so that the wind's way can be
// wrapped (CloudLayer.cpp)
#define CLOUD_OCTAVE_LARGE 4000.0f
#define CLOUD_OCTAVE_MIDDLE 1000.0f
#define CLOUD_OCTAVE_SMALL 200.0f
#define CLOUD_COVER_LAYERS 16.0f
#define CLOUD_SHARPNESS 3.0f

// returns how far along a way from a point of the world, in the way's own lengths, the ray goes into the layer and out of
// it, for a ray that climbs. The layer bends down round the camera, so the ray's height in it is a square of how far it is
float2 cloud_ends(float3 from, float3 way)
{
    float2 away = from.xz - cloud_weather.yz;
    float bend = dot(way.xz, way.xz) * cloud_layer.z;
    float climb = way.y + 2.0f * dot(away, way.xz) * cloud_layer.z;
    float2 over = float2(cloud_layer.x, cloud_layer.x + 1.0f / cloud_layer.y) - from.y - dot(away, away) * cloud_layer.z;
    float2 ends = 2.0f * over / max(climb + sqrt(max(climb * climb + 4.0f * bend * over, 0.0f)), 1e-3f);
    return max(ends, 0.0f);
}

// returns how much of a cloud there may be at a point, 0-1: nothing where it is 0, whatever the noise
float cloud_cover(float3 at, float height)
{
    float cover = 0.0f;

    [branch] if (cloud_layer.w > 0.0f && height > 0.0f && height < 1.0f) {
        // The map repeats, the heights do not: the lowest and the highest layer hold nothing
        float3 uvw = float3((at.xz - cloud_drift.xz) * cloud_drift.w, (height * (CLOUD_COVER_LAYERS - 1.0f) + 0.5f) / CLOUD_COVER_LAYERS);
        cover = s_cloud_cover.SampleLevel(smp_linear, uvw, 0.0f);
    }

    return cover;
}

// returns a cloud's density at a point, 0-1, times cloud_layer.w what a metre there takes of the light. Lod: the noise's
// level for its middle octave, a texel of which is 8 m at 0; at 2 the optical depth of a column stays within 2 percent
float cloud_density(float3 at, float lod)
{
    float height = cloud_height(at);
    float cover = cloud_cover(at, height);
    float density = 0.0f;

    [branch] if (cover > 0.0f) {
        // By the height in the layer, not in the world: the noise bends with it
        float3 carried = float3(at.x - cloud_drift.x, height / cloud_layer.y - cloud_drift.y, at.z - cloud_drift.z);
        float large = s_cloud_noise.SampleLevel(smp_linear, carried / CLOUD_OCTAVE_LARGE, max(lod - 2.0f, 0.0f)).x;
        float middle = s_cloud_noise.SampleLevel(smp_linear, carried / CLOUD_OCTAVE_MIDDLE, lod).x;
        float small = 0.5f;

        [branch] if (lod < 3.0f) {
            small = s_cloud_noise.SampleLevel(smp_linear, carried / CLOUD_OCTAVE_SMALL, lod).y;
            // Wisps under the cloud, billows above
            small = lerp(1.0f - small, small, saturate(height * 5.0f));
        }

        float noise = large * 0.5f + middle * 0.35f + small * 0.15f;
        density = saturate((cover + noise - 1.0f) * CLOUD_SHARPNESS);
    }

    return density;
}
#endif
