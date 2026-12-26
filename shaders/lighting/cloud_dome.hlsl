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
// A part of the dome of the clouds, or all of it (cloud_dome_new.w, CloudLayer.cpp): a texel marches one way up from where
// the eye was when the map was begun, moved with the wind since. effects\cloud_sky.hlsl draws it over the sky
#define CLOUD_SHADOW_NO_MAP
#include "common\fixed_cb.hlsli"
#include "common\common_samplers.hlsli"

Texture2D<float4> s_cloud_map : register(t0);
Texture3D<float2> s_cloud_noise : register(t1);
Texture2D<float4> s_sky_transmittance : register(t2);
Texture2D<float4> s_sky_multiple : register(t3);
Texture2D<float4> s_cloud_profile : register(t4);
Texture3D<float4> s_cloud_erosion : register(t5);
Texture3D<float2> s_cloud_lightmap : register(t6); // x: the optical depth to the sun, y: the share of the sky (cloud_lightmap.hlsl)
RWTexture2D<float4> u_cloud_dome : register(u0);
RWTexture2D<float> u_cloud_taken : register(u1); // what they take of the sun's disc (common\cloud_taken.hlsli)

#include "common\clouds.hlsli"
#include "common\cloud_dome.hlsli"
#include "common\sky_air.hlsli"

// A step by a cloud, m, with this many of them a ray at the most (cloud_march.x), and how far away it is twice that. Between
// the clouds a step goes most of the way to the nearest one
#define CLOUD_STEP 30.0f
#define CLOUD_STEPS 96.0f
#define CLOUD_STEP_FAR 5000.0f
#define CLOUD_STEP_CLEAR 0.8f
// How far the steps to the sun go before the volume of light tells the rest, m, and the length of a step the density is read at
// its level 0.5 for
#define CLOUD_SUN_NEAR 80.0f
#define CLOUD_SUN_STEP 25.0f
// Where that volume ends for a storm, which repeats twice as far as it does: from here to there from the eye, m, five steps of
// this length in all take over
#define CLOUD_LIGHT_EDGE 9300.0f
#define CLOUD_LIGHT_END 9900.0f
#define CLOUD_SUN_MARCH 775.0f
// What a cloud sends of the sky's light where none of it gets by a straight way, and what is added in the open
#define CLOUD_SKY_LEAST 0.15f
#define CLOUD_SKY_OPEN 0.52f
// The sum of the texels of a side of the map, radians
#define CLOUD_DOME_ARC 2.46f
#define CLOUD_BOUNCES 4
// A ray ends where no more than this is left to see
#define CLOUD_END 0.01f
// The steps of the air in front of the clouds: within 2 percent of twelve times as many, thickened too
#define CLOUD_AIR_STEPS 8
// Under this height, a sine, the clouds give way to the sky, all but a closed layer: under a degree a texel of the map is
// longer than a cloud
#define CLOUD_LOWEST 0.015f

// Henyey-Greenstein, 1 all round at 0 (vfog_phase)
float cloud_phase(float cosine, float g)
{
    return (1.0f - g * g) / pow(max(1.0f + g * g - 2.0f * g * cosine, 1e-4f), 1.5f);
}

// returns the optical depth of the clouds over the first metres of the way to the sun, in steps each twice as long as the one before
float cloud_depth_near(float3 at, float3 to_sun, float metres, float steps, float lod)
{
    float depth = 0.0f;
    float from = 0.0f;
    metres /= exp2(steps) - 1.0f;

    [loop] for (float step_idx = 0.0f; step_idx < steps; step_idx += 1.0f) {
        depth += cloud_density(at + to_sun * (from + 0.5f * metres), clamp(lod + 0.5f * log2(max(metres, 1.0f) / CLOUD_SUN_STEP), 0.0f, 4.0f)) * metres;
        from += metres;
        metres *= 2.0f;
    }

    return depth * cloud_layer.w;
}

// returns what the volume of light holds at a point
float2 cloud_lightmap(float3 at)
{
    uint3 size;
    s_cloud_lightmap.GetDimensions(size.x, size.y, size.z);
    float layer = (saturate(cloud_height(at)) * float(size.z - 1u) + 0.5f) / float(size.z);
    float2 place = (at.xz - cloud_drift.xz) * cloud_drift.w;
    return s_cloud_lightmap.SampleLevel(smp_linear, float3(place, layer), 0.0f);
}

// returns x: the optical depth of the clouds between a point and the sun, y: how much of the sky it sees, 0-1
float2 cloud_light_at(float3 at, float3 to_sun, float height)
{
    float2 light = 0.0f;
    float2 away = abs(at.xz - cloud_weather.yz);
    float apart = cloud_form.z > 0.0f ? smoothstep(CLOUD_LIGHT_EDGE, CLOUD_LIGHT_END, max(away.x, away.y)) : 0.0f;

    [branch] if (apart < 1.0f) {
        // To the end of the layer at the most: what is near by its fine shape, the rest by the volume
        float metres = min(CLOUD_SUN_NEAR, (1.0f - height) / (cloud_layer.y * max(to_sun.y, 1e-3f)));
        light.x = cloud_depth_near(at, to_sun, max(metres, 1.0f), cloud_march.y, 0.5f) + cloud_lightmap(at + to_sun * metres).x;
        light.y = cloud_lightmap(at).y;
    }

    [branch] if (apart > 0.0f) {
        light = lerp(light, float2(cloud_depth_near(at, to_sun, CLOUD_SUN_MARCH, 5.0f, 1.5f), lerp(0.2f, 1.0f, height)), apart);
    }

    return light;
}

// returns the light a cloud sends to the eye from a point, for all that falls on it. Phases: how much of the sun's each order
// of scattering sends that way
float3 cloud_source(float3 at, float3 to_sun, float phases[CLOUD_BOUNCES], float3 ground)
{
    float height = saturate(cloud_height(at));
    float2 light = cloud_light_at(at, to_sun, height);
    float direct = 0.0f;
    float share = 1.0f;
    float reach = 1.0f;

    [unroll] for (int bounce = 0; bounce < CLOUD_BOUNCES; ++bounce) {
        direct += (bounce == 0 ? cloud_light.x : cloud_light.y) * share * phases[bounce] * exp(-reach * light.x);
        share *= 0.8f;
        reach *= 0.25f;
    }

    return lerp(cloud_sun_low.rgb, cloud_sun.rgb, height) * direct + (cloud_sky.rgb * (CLOUD_SKY_LEAST + CLOUD_SKY_OPEN * light.y) + ground * lerp(0.5f, 0.1f, height)) * cloud_light.z;
}

[numthreads(8, 8, 1)]
void cs_main(uint3 id : SV_DispatchThreadID)
{
    uint2 size;
    u_cloud_dome.GetDimensions(size.x, size.y);
    uint2 texel = id.xy;

    if (cloud_dome_new.w >= 0.0f) {
        uint tile = uint(cloud_dome_new.w);
        uint across = max(uint(cloud_march.w), 1u);
        texel += uint2(tile % across, tile / across) * (size / across);
    }

    if (any(texel >= size)) {
        return;
    }

    float3 way = cloud_dome_way((float2(texel) + 0.5f) / float2(size));
    float3 eye = float3(cloud_weather.y, cloud_weather.w, cloud_weather.z) - cloud_dome_new.xyz;
    float2 ends = cloud_ends(eye, way);
    // Not L_sun_color and L_sun_dir_w: a flash of lightning is in them, and would stay in this part of the map
    float3 to_sun = cloud_sun_way.xyz;
    float cosine = dot(way, to_sun);
    float phases[CLOUD_BOUNCES];
    float turn = 1.0f;

    // More of it goes on forward, some back. Light that has been scattered again and again goes on deeper, weaker and more evenly
    [unroll] for (int order = 0; order < CLOUD_BOUNCES; ++order) {
        phases[order] = lerp(cloud_phase(cosine, -0.25f * turn), cloud_phase(cosine, 0.75f * turn), 0.7f);
        turn *= 0.5f;
    }

    // The ground under them: a fifth of the light that falls on it, the sun's through their gaps
    float3 ground = 0.2f * (cloud_sun_low.rgb * 4.0f * max(to_sun.y, 0.0f) * cloud_sun_way.w + cloud_sky.rgb);
    float3 light = 0.0f;
    float through = 1.0f;
    float far = 0.0f;

    float along = ends.x;
    float stride = 0.0f;
    float density_before = 0.0f;
    float3 source_before = 0.0f;

    [loop] for (float index = 0.0f; index < cloud_march.x && through > CLOUD_END && along <= ends.y; index += 1.0f) {
        // From a quarter of the steps on they grow so that the last ones reach the end
        float each = max(CLOUD_STEP * (1.0f + along / CLOUD_STEP_FAR) * CLOUD_STEPS / cloud_march.x, (ends.y - along) / (cloud_march.x - index) * saturate(2.0f * index / cloud_march.x - 0.5f));
        float3 at = eye + way * along;
        // As fine as a step or a texel shows
        float lod = clamp(log2(max(0.5f * each, along * CLOUD_DOME_ARC / float(size.x)) / CLOUD_LEVEL_TEXEL), 0.0f, 4.0f);
        float gap;
        float density = cloud_density_gap(at, lod, gap);
        float3 source = 0.0f;

        [branch] if (density > 0.0f) {
            source = cloud_source(at, to_sun, phases, ground);
        }

        // What lies between two points is between what they are: a step into a cloud leaves no edge of its own length
        float both = density_before + density;

        [branch] if (both > 0.0f) {
            float left = exp(-0.5f * both * cloud_layer.w * stride);
            float taken = through * (1.0f - left);
            light += (source_before * density_before + source * density) / both * taken;
            far += (along - 0.5f * stride) * taken;
            through *= left;
        }

        density_before = density;
        source_before = source;
        stride = max(each, gap * CLOUD_STEP_CLEAR);

        if (along < ends.y) {
            stride = min(stride, max(ends.y - along, 1.0f));
        }

        along += stride;
    }

    // A closed layer goes down to the horizon and stays there under it, as the sky does
    float closed = smoothstep(0.6f, 0.92f, cloud_weather.x);
    float raised = smoothstep(0.0f, CLOUD_LOWEST, way.y);
    float4 held = float4(0.0f, 0.0f, 0.0f, 1.0f);

    [branch] if (through < 1.0f) {
        // The air between them and the eye takes of their light and adds its own, a part of that of the sky they hide. The
        // weather's own sky has no such part to give: before it they fade into what is behind them
        float3 air, clear;
        sky_air_along(way.y, clamp(sky_sun.y, -1.0f, 1.0f), clamp(dot(way, sky_sun.xyz), -1.0f, 1.0f), far / (1.0f - through) * 0.001f, cloud_light.w, cloud_sun_low.w, CLOUD_AIR_STEPS, air, clear);
        float hidden = 1.0f - through;
        float faded = (1.0f - dot(clear, float3(0.2126f, 0.7152f, 0.0722f))) * (1.0f - sky_sun.w);
        // Under the clouds the sun lights as much of that air as they let through. The rest has their own light, from below
        float3 lit = max(air, 0.0f) * (sky_air.x * sky_air.y * sky_sun.w);
        held.rgb = light * clear + lerp(cloud_air.rgb * (1.0f - clear), lit, cloud_air.w) * (hidden * sky_sun.w);
        held.a = through + hidden * faded;
        held = lerp(float4(0.0f, 0.0f, 0.0f, 1.0f), held, max(raised, closed));
    }

    u_cloud_dome[texel] = held;

    // The air in front of the clouds hides none of what they take of the sun, and what is left at the end of a ray would be
    // seen of a disc this bright. By the horizon, where the clouds are not drawn, an overcast sky alone hides it
    float taken = saturate((1.0f - through) / (1.0f - CLOUD_END));
    u_cloud_taken[texel] = lerp(closed, taken, raised);
}
