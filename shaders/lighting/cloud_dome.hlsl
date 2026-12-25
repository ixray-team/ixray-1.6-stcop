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

Texture3D<float> s_cloud_cover : register(t0);
Texture3D<float2> s_cloud_noise : register(t1);
Texture2D<float4> s_sky_transmittance : register(t2);
Texture2D<float4> s_sky_multiple : register(t3);
RWTexture2D<float4> u_cloud_dome : register(u0);
RWTexture2D<float> u_cloud_taken : register(u1); // what they take of the sun's disc (common\cloud_taken.hlsli)

#include "common\clouds.hlsli"
#include "common\cloud_dome.hlsli"
#include "common\sky_air.hlsli"

// The most steps of a ray (cloud_march.x) go this far, m: 40 m each with 96 of them. A ray straight up takes a third
#define CLOUD_MARCH 3840.0f
// How far the steps to the sun go, m, and the length of a step the noise is read at its level 1.5 for
#define CLOUD_SUN_MARCH 775.0f
#define CLOUD_SUN_STEP 25.0f
// A texel of the noise's level 0 for its middle octave, m, and the sum of the texels of a side of the map, radians
#define CLOUD_NOISE_TEXEL 7.8f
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

// returns the optical depth of the clouds between a point and the sun, cloud_march.y steps, each twice as long as the one before
float cloud_depth_to_sun(float3 at, float3 to_sun)
{
    float depth = 0.0f;
    float from = 0.0f;
    float metres = CLOUD_SUN_MARCH / (exp2(cloud_march.y) - 1.0f);

    [loop] for (float step_idx = 0.0f; step_idx < cloud_march.y; step_idx += 1.0f) {
        depth += cloud_density(at + to_sun * (from + 0.5f * metres), clamp(1.5f + 0.5f * log2(metres / CLOUD_SUN_STEP), 0.0f, 4.0f)) * metres;
        from += metres;
        metres *= 2.0f;
    }

    return depth * cloud_layer.w;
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
    float metres = ends.y - ends.x;
    float count = clamp(ceil(metres * cloud_march.x / CLOUD_MARCH), ceil(cloud_march.x / 3.0f), cloud_march.x);
    float each = metres / count;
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

    [loop] for (float index = 0.5f; index < count && through > CLOUD_END; index += 1.0f) {
        float along = ends.x + index * each;
        float3 at = eye + way * along;
        // As fine as a step or a texel shows
        float lod = clamp(log2(max(0.5f * each, along * CLOUD_DOME_ARC / float(size.x)) / CLOUD_NOISE_TEXEL), 0.0f, 4.0f);
        float density = cloud_density(at, lod);

        [branch] if (density > 0.0f) {
            float depth = cloud_depth_to_sun(at, to_sun);
            float direct = 0.0f;
            float share = 1.0f;
            float reach = 1.0f;

            [unroll] for (int bounce = 0; bounce < CLOUD_BOUNCES; ++bounce) {
                direct += (bounce == 0 ? cloud_light.x : cloud_light.y) * share * phases[bounce] * exp(-reach * depth);
                share *= 0.8f;
                reach *= 0.25f;
            }

            float height = saturate(cloud_height(at));
            float3 source = lerp(cloud_sun_low.rgb, cloud_sun.rgb, height) * direct + (cloud_sky.rgb * lerp(0.25f, 0.8f, height) + ground * lerp(0.5f, 0.1f, height)) * cloud_light.z;
            float left = exp(-density * cloud_layer.w * each);
            float taken = through * (1.0f - left);
            light += source * taken;
            far += along * taken;
            through *= left;
        }
    }

    // A closed layer goes down to the horizon and stays there under it, as the sky does
    float closed = smoothstep(0.55f, 0.85f, cloud_weather.x);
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
