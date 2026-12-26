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
// pixel and the ray to the sun alike. Before the include s_cloud_map, s_cloud_noise, s_cloud_profile and s_cloud_erosion are
// declared by the shader.
// Four things shape them, one after the other. The map holds the large forms: where it is over a threshold, by how much of the
// sky they cover, there is a cloud, the deeper the farther over. The profile, by that cover and the height, makes heaps of
// them: a shallow place ends low, a deep one goes up to the top. The large noise takes billows out of the sides, the fine one
// frays what is left. What remains is how dense the cloud is: it grows from the edge inwards, there is no wall
#ifndef CLOUDS_HLSLI
#define CLOUDS_HLSLI

#include "common\fixed_cb.hlsli"
#include "common\common_samplers.hlsli"
#include "common\cloud_shadow.hlsli"

// The sizes of the noises, m: CloudLayer.cpp wraps the wind's way by them
#define CLOUD_NOISE_LARGE 2000.0f
#define CLOUD_NOISE_MIDDLE 1000.0f
#define CLOUD_EROSION 800.0f
// They are this much lower than they are wide (CloudLayer.cpp)
#define CLOUD_NOISE_FLAT 1.7f
// How much the large noise takes, and the fine one
#define CLOUD_BILLOWS 1.2f
#define CLOUD_FRAY 0.5f
// How far the large noise bends the fine one, in the sizes of it
#define CLOUD_CURL 0.12f
// Up to where a cloud counts as thin for the fine noise: under half of it wisps, over it billows
#define CLOUD_THIN 0.08f
// The means of the fine noise, wisps and billows: it takes and gives as much
#define CLOUD_WISP_MEAN 0.12f
#define CLOUD_BILLOW_MEAN 0.4f
// How soon the density comes near its most
#define CLOUD_CORE 250.0f
// At the least so far, m, a unit of the map under its threshold is from a cloud
#define CLOUD_MAP_SLOPE 900.0f
#define CLOUD_GAP_MOST 320.0f
// A texel of the noise at level 0 for its octave of 1000 m, m: what a level of cloud_density stands for
#define CLOUD_LEVEL_TEXEL 7.8f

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

// returns the large noise, about a half in the middle of its range
float cloud_billow(float3 at, float lod)
{
    return 0.52f + (s_cloud_noise.SampleLevel(smp_linear, at, lod).x - 0.5f) * 0.6f;
}

// returns a cloud's density at a point, 0-1, times cloud_layer.w what a metre there takes of the light. Lod: how coarse it is
// wanted, a texel of 8 m at 0, twice that at 1. Gap: where there is none, how far it is about to where there is some, m, 0
// where that is not known
float cloud_density_gap(float3 at, float lod, out float gap)
{
    float height = cloud_height(at);
    float density = 0.0f;
    gap = 0.0f;

    [branch] if (cloud_layer.w > 0.0f && height > 0.0f && height < 1.0f) {
        // x: the large forms, z: how uneven the base is, w: how high the tops go. The fine forms, y, are carried faster: the
        // clouds change as they go
        float3 map = s_cloud_map.SampleLevel(smp_linear, (at.xz - cloud_drift.xz) * cloud_drift.w, 0.0f).xzw;
        float fine = s_cloud_map.SampleLevel(smp_linear, (at.xz - cloud_drift_fine.xy) * cloud_drift.w, 0.0f).y;

        // A storm's forms are twice as wide: as tall as it is, the others would stand as pillars
        [branch] if (cloud_form.z > 0.0f) {
            map.x = lerp(map.x, s_cloud_map.SampleLevel(smp_linear, (at.xz - cloud_drift.xz) * cloud_drift.w * 0.5f + float2(0.37f, 0.11f), 0.0f).x, cloud_form.z);
        }

        float over = map.x + (fine * 2.0f - 1.0f) * cloud_form.y - cloud_drift_fine.z;

        [branch] if (over <= 0.0f) {
            gap = min(-over * CLOUD_MAP_SLOPE, CLOUD_GAP_MOST);
        }
        else {
            float place = height * cloud_shape.x / lerp(0.75f, 1.0f, saturate(map.z * 1.6f - 0.3f));
            place = lerp(place, 1.0f, -map.y * map.y * cloud_shape.z);

            [branch] if (place < 1.0f) {
                // By the cover and, from the top down, the height. x: how deep a place has to be, y: how dense it is there,
                // z: how much the noise takes
                float3 profile = s_cloud_profile.SampleLevel(smp_rtlinear, float2(cloud_form.x, 1.0f - saturate(place)), 0.0f).xyz;
                float inside = min(over * cloud_drift_fine.w, 1.0f) - (1.0f - profile.x);

                [branch] if (inside > 0.0f) {
                    // By the height in the layer, not in the world: the noise bends with it
                    float3 point_at = float3(at.x, height / cloud_layer.y * CLOUD_NOISE_FLAT, at.z);
                    float3 carried = point_at - cloud_drift_noise.xyz;
                    float middle = cloud_billow(carried / CLOUD_NOISE_MIDDLE, lod);
                    float large = cloud_billow(carried / CLOUD_NOISE_LARGE, max(lod - 1.0f, 0.0f));
                    float noise = lerp(middle, large * 0.6f + middle * 0.4f, cloud_shape.w);
                    inside -= noise * noise * noise * CLOUD_BILLOWS * profile.z * cloud_shape.y;

                    [branch] if (inside > -0.5f * CLOUD_FRAY) {
                        // rg: curls, coarse and fine, ba: the walls between round cells, coarse and fine. Curls eat into the thin
                        // edges, the walls into what is dense: it stands out in heaps
                        float4 erosion = s_cloud_erosion.SampleLevel(smp_linear, (point_at - cloud_drift_erosion.xyz) / CLOUD_EROSION + float3(middle, large, 1.0f - middle) * CLOUD_CURL, max(lod - 0.7f, 0.0f));
                        float wisps = dot(erosion.xy, float2(0.6f, 0.4f)) - CLOUD_WISP_MEAN;
                        float walls = dot(erosion.zw, float2(0.6f, 0.4f)) - CLOUD_BILLOW_MEAN;
                        inside -= lerp(wisps, walls, smoothstep(0.35f, 0.65f, saturate(inside / CLOUD_THIN))) * CLOUD_FRAY * lerp(0.5f, 1.0f, profile.z);
                        // It rises steeply at the edge and evens out in the middle: an overcast sky still lets light through
                        float thick = max(inside, 0.0f) * profile.y * profile.y * profile.y * CLOUD_CORE;
                        density = thick / (1.0f + thick);
                    }
                }
            }
        }
    }

    return density;
}

float cloud_density(float3 at, float lod)
{
    float gap;
    return cloud_density_gap(at, lod, gap);
}
#endif
