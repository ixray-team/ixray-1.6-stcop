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
// The wind around the main eye, composed once a frame: a texel a metre of SCENE_GRASS_WIND, the global wind turned by the
// level's flow (GrassWind), then its painted flow, the boxes, three layers of gusts, the sources and a floor of movement.
// xy is the wind, zw the trees' wind: the same, lagging behind it by a smoothing carried from the frame before's texture.
// Grass and trees read it at their roots (wind_field.hlsli). WIND_VIEW: r_debug_view wind, the texture at every pixel's
// place over the finished frame

#include "common\scene_tables.hlsli"

#ifdef WIND_VIEW
#include "common\fixed_cb.hlsli"

Texture2D<float> g_depth : register(t0);
Texture2D<float2> g_wind : register(t1);
Texture2D<float4> g_flow : register(t2);
// 0 xy: the texture's origin, zw: the flow's corner; 1 xy: the flow's cells across and down, z: one over a cell's side,
// w: 0 where the blades take the weather's wind alone; 2 xy: the weather's wind
StructuredBuffer<float4> g_view : register(t3);
RWTexture2D<float4> g_colour : register(u0);

[numthreads(8, 8, 1)]
void main(uint3 pixel : SV_DispatchThreadID)
{
    if (any(pixel.xy >= uint2(scaled_screen_res.xy))) {
        return;
    }

    float4 place = g_view[0];
    float4 grid = g_view[1];
    float2 weather = g_view[2].xy;
    float2 at = (float2(pixel.xy) + 0.5f) / scaled_screen_res.xy * float2(2.0f, -2.0f) + float2(-1.0f, 1.0f) - m_taa_jitter.xy;
    float4 seen = mul(m_invP, float4(at, g_depth[pixel.xy], 1.0f));
    float2 world = mul(m_invV, float4(seen.xyz / seen.w, 1.0f)).xz;
    float2 texel = world - place.xy;
    bool is_inside = grid.w != 0.0f && all(texel >= 0.0f) && all(texel < float(SCENE_GRASS_WIND));
    float2 wind = is_inside ? g_wind[uint2(texel)] : weather;

    float speed = length(wind);
    float hue = frac(atan2(wind.y, wind.x) * (0.5f / 3.14159265f));
    float3 colour = saturate(abs(frac(hue + float3(0.0f, 2.0f / 3.0f, 1.0f / 3.0f)) * 6.0f - 3.0f) - 1.0f) * saturate(speed / 12.0f);

    // An obstacle of the flow: both its fields are still
    float2 cell = (world - place.zw) * grid.z;
    bool is_grid = all(cell >= 0.0f) && all(cell < grid.xy);
    float4 flow = is_grid ? g_flow[uint2(cell)] : float4(1.0f, 0.0f, 0.0f, 1.0f);
    colour *= dot(flow, flow) > 0.0f ? (is_inside ? 1.0f : 0.5f) : 0.25f;
    g_colour[pixel.xy] = float4(colour, 1.0f);
}
#else
#include "common\wind_field.hlsli"

cbuffer GrassWindBlock : register(b0)
{
    float4 wind_place; // xy: the world's xz at the corner of the texture written, zw: the corner of the level's maps
    float4 wind_flow; // xy: the maps' cells across and down, z: one over a cell's side, w: the time in seconds
    float4 wind_weather; // xy: the global wind in m/s along x and z, z: what the gusts are scaled by (1 + the storm) times the level's gusts, w: the share of the way the trees' wind goes this frame
    float4 wind_counts; // x: the boxes, y: the sources in g_items, zw: this texture's corner less the frame before's, texels
    float4 wind_gusts[3]; // a layer: xy its noise carried downwind, in its cells, zw the cosine and sine of its turn off the wind (GpuSceneWind.cpp GustLayers)
    float4 wind_gust_cells; // xyz: one over each layer's side in metres
    float4 wind_gust_strength; // xyz: each layer's push as a share of the wind's speed
}

Texture2D<float4> g_flow : register(t0);
Texture2D<float4> g_painted : register(t1);
Texture2D<float4> g_before : register(t2); // the frame before's composed texture
// Four rows a box: the rows that take the world's xz to its footprint's x and z over its half extents, xy: its forward
// axis on the ground, z: its speed, w: its turn, then x: 1 for a speed in m/s and 0 for a multiplier, y: one over its
// edge fade, z: its gusts, w: its weight. After them two rows a
// source: xy its place, z its radius, w its strength, then x its WindSourceKind, y the share of its life gone
// (GpuSceneWind.cpp)
StructuredBuffer<float4> g_items : register(t3);
SamplerState smp_flow : register(s0);
RWTexture2D<float4> g_wind : register(u0);

// repeats every 256 cells, so a carried offset is kept within them (GpuSceneWind.cpp GustPeriod)
float wind_hash(int2 cell)
{
    uint2 wrapped = uint2(cell) & 255u;
    uint bits = (wrapped.x * 0x9E3779B1u) ^ (wrapped.y * 0x85EBCA77u);
    bits ^= bits >> 15;
    bits *= 0x2C1B3C6Du;
    bits ^= bits >> 12;
    return float(bits >> 8) * (1.0f / 16777216.0f);
}

// returns value noise in [0, 1] of at, in cells of the noise
float wind_noise(float2 at)
{
    float2 low = floor(at);
    float2 share = at - low;
    int2 cell = int2(low);
    share *= share * (3.0f - 2.0f * share);
    float near_row = lerp(wind_hash(cell), wind_hash(cell + int2(1, 0)), share.x);
    float far_row = lerp(wind_hash(cell + int2(0, 1)), wind_hash(cell + int2(1, 1)), share.x);
    return lerp(near_row, far_row, share.y);
}

// returns curl-like noise at at, in cells of the noise, up to about 1 long: it fades to nothing where the noise is flat
// instead of flipping its heading there
float2 wind_curl(float2 at)
{
    float middle = wind_noise(at);
    float2 curl = float2(wind_noise(at + float2(0.0f, 0.25f)) - middle, middle - wind_noise(at + float2(0.25f, 0.0f)));
    return curl * rsqrt(dot(curl, curl) + 0.01f);
}

[numthreads(8, 8, 1)]
void main(uint3 texel : SV_DispatchThreadID)
{
    float2 world = wind_place.xy + float2(texel.xy) + 0.5f;
    float2 weather = wind_weather.xy;
    float global_speed = length(weather);

    // The flow of a unit wind along x and along z, then the painted flow; outside the level's grid the wind blows as it does
    float2 cell = (world - wind_place.zw) * wind_flow.z;
    float2 base = weather;

    if (all(cell >= 0.0f) && all(cell <= wind_flow.xy)) {
        float2 uv = clamp(cell, 0.5f, wind_flow.xy - 0.5f) / wind_flow.xy;
        float4 flow = g_flow.SampleLevel(smp_flow, uv, 0.0f);
        base = wind_painted(weather.x * flow.rg + weather.y * flow.ba, g_painted.SampleLevel(smp_flow, uv, 0.0f).rgb, global_speed);
    }

    // The boxes: each turns the wind towards its arrow, sets or multiplies its speed and scales the gusts, over its
    // footprint faded in across its edge. Where they overlap the wind is their average by their shares, whatever their order
    float gust_scale = wind_weather.z;
    uint box_count = uint(wind_counts.x);
    float base_speed = length(base);
    float2 base_along = base / max(base_speed, 1e-4f);
    float3 wanted = 0.0f;
    float share_sum = 0.0f;
    float untouched = 1.0f;

    for (uint box_idx = 0u; box_idx < box_count; box_idx++) {
        float4 to_x = g_items[box_idx * 4u];
        float4 to_z = g_items[box_idx * 4u + 1u];
        float4 push = g_items[box_idx * 4u + 2u];
        float4 kind = g_items[box_idx * 4u + 3u];
        float2 inside = 1.0f - abs(float2(dot(to_x.xy, world) + to_x.z, dot(to_z.xy, world) + to_z.z));
        float share = saturate(min(inside.x, inside.y) * kind.y) * kind.w;
        float2 along = lerp(base_along, push.xy, push.w);
        float speed = kind.x != 0.0f ? push.z : base_speed * push.z;
        wanted += share * float3(along * (speed * rsqrt(max(dot(along, along), 1e-6f))), kind.z);
        share_sum += share;
        untouched *= 1.0f - share;
    }

    if (share_sum > 0.0f) {
        wanted /= share_sum;
        base = lerp(base, wanted.xy, 1.0f - untouched);
        gust_scale *= lerp(1.0f, wanted.z, 1.0f - untouched);
    }

    // Three layers of gusts, broad to small, each carried downwind and pushing along a heading of its own off the local
    // wind: puffs of smoothed noise, so the wind swells and turns between them without a step. The wind never turns back
    base_speed = length(base);
    base_along = base / max(base_speed, 1e-4f);
    float2 base_across = float2(-base_along.y, base_along.x);
    float2 wind = base;

    [unroll] for (uint layer = 0u; layer < 3u; layer++) {
        float puff = smoothstep(0.2f, 0.8f, wind_noise(world * wind_gust_cells[layer] + wind_gusts[layer].xy + float(layer) * 61.3f)) - 0.5f;
        float2 heading = base_along * wind_gusts[layer].z + base_across * wind_gusts[layer].w;
        wind += heading * (base_speed * wind_gust_strength[layer] * gust_scale * puff);
    }

    wind -= base_along * min(dot(wind, base_along) - 0.2f * base_speed, 0.0f);

    // The sources: outward, around counter-clockwise seen from above with a third inward, outward in a ring, or a
    // blast's wave
    uint source_count = uint(wind_counts.y);

    for (uint source_idx = 0u; source_idx < source_count; source_idx++) {
        float4 source = g_items[box_count * 4u + source_idx * 2u];
        float2 shape = g_items[box_count * 4u + source_idx * 2u + 1u].xy;
        float2 away = world - source.xy;
        float dist = length(away);
        float radius = max(source.z, 1e-3f);
        float reach = dist / radius;
        float2 outward = away / max(dist, 1e-3f);

        [branch] if (shape.x < 2.5f) {
            float2 push = shape.x < 0.5f ? outward * (1.0f - reach) : shape.x < 1.5f ? (float2(-outward.y, outward.x) - outward * (1.0f / 3.0f)) * (1.0f - reach) : outward * (1.0f - abs(2.0f * reach - 1.0f));
            wind += reach < 1.0f ? push * source.w : 0.0f;
        } else {
            // The front runs out fast and slows, a weaker pull back behind it; inside it the air churns, dying out
            float left = 1.0f - shape.y;
            float front = radius * (1.0f - left * left);
            float width = max(radius * 0.12f, 2.5f);
            float ring = (dist - front) / width;
            float behind = (dist - (front - 2.0f * width)) / (1.5f * width);
            wind += outward * (source.w * sqrt(saturate(1.0f - front / radius)) * (exp(-ring * ring) - 0.35f * exp(-behind * behind)));
            wind += dist < front ? wind_curl(away * 0.25f + source.xy * 0.173f + shape.y * 3.0f) * (0.25f * source.w * left * left) : 0.0f;
        }
    }

    // A floor of movement that nothing above takes away: curl-like noise of 6 m drifting in time, up to 0.5 m/s and a
    // twentieth of the global speed
    wind += wind_curl(world * (1.0f / 6.0f) + frac(wind_flow.w * (1.0f / 4096.0f)) * float2(512.0f, 256.0f)) * (0.5f + 0.05f * global_speed);

    // The trees' wind eases towards it from the frame before's at the same place; new ground starts from it
    int2 before_texel = int2(texel.xy) + int2(wind_counts.zw);
    float2 steady = wind;

    [branch] if (all(before_texel >= 0) && all(before_texel < int(SCENE_GRASS_WIND))) {
        steady = lerp(g_before.Load(int3(before_texel, 0)).zw, wind, wind_weather.w);
    }

    g_wind[texel.xy] = float4(wind, steady);
}
#endif
