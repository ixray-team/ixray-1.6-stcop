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
// The wind's debris moved once a frame, a thread a piece (GpuSceneDebris.cpp). A live piece goes with the wind of its
// place at its height and dies out of the box around the eye, out of the level's maps, over an obstacle of the flow or
// past its life. A dead one tries one place a frame, a mote anywhere on the ground of the box and a leaf on the ground by a tree, and is born
// there when its own share is below what the wind there wants: from nothing at 4 m/s to the frame's amount at 16 m/s
#include "common\scene_tables.hlsli"
#include "common\wind_field.hlsli"
#include "common\wind_debris.hlsli"

// 0 xyz: the eye, w: the step in seconds; 1 xy: the corner of this frame's wind texture, zw: the corner of the level's
// maps; 2 xy: the maps' cells across and down, z: the time in seconds, w: the frame's number; 3 xy: the global wind in
// m/s, z: the leaves' amount, w: the dust's; 4 x: 1 when every piece dies, y: the trees. Then two rows a tree: its root
// and its height, its crown's radius
StructuredBuffer<float4> g_rows : register(t0);
Texture2D<float4> g_wind : register(t1);
Texture2D<float4> g_flow : register(t2);
Texture2D<float4> g_painted : register(t3);
Texture2D<float> g_ground : register(t4);
RWStructuredBuffer<debris_piece> g_pieces : register(u0);

// returns the height of the ground at cell, in cells from the maps' corner, filtered by hand and clamped to their edge
float debris_ground(float2 cell, int2 size)
{
    float2 at = cell - 0.5f;
    float2 part = at - floor(at);
    int2 low = clamp(int2(floor(at)), 0, size - 1);
    int2 high = min(low + 1, size - 1);
    float near_row = lerp(g_ground.Load(int3(low.x, low.y, 0)), g_ground.Load(int3(high.x, low.y, 0)), part.x);
    float far_row = lerp(g_ground.Load(int3(low.x, high.y, 0)), g_ground.Load(int3(high.x, high.y, 0)), part.x);
    return lerp(near_row, far_row, part.y);
}

// returns whether a piece may be at cell: inside the maps, and not over an obstacle, where both flows are still
bool debris_free(float2 cell, int2 size)
{
    [branch] if (any(cell < 0.0f) || any(cell >= float2(size))) {
        return false;
    }

    float4 flow = g_flow.Load(int3(int2(cell), 0));
    return dot(flow, flow) > 0.0f;
}

// returns the wind at 10 m at world, in m/s
float2 debris_wind(float2 world)
{
    float4 maps = g_rows[1];
    return wind_window(g_wind, g_flow, g_painted, float4(maps.zw, g_rows[2].xy), g_rows[3].xy, world - maps.xy, world, false);
}

void debris_kill(uint index)
{
    debris_piece piece = (debris_piece)0;
    piece.age = -1.0f;
    g_pieces[index] = piece;
}

[numthreads(64, 1, 1)]
void main(uint3 id : SV_DispatchThreadID)
{
    uint index = id.x;
    float4 eye = g_rows[0];
    float4 maps = g_rows[1];
    float4 clock = g_rows[2];
    float4 setup = g_rows[4];
    int2 size = int2(clock.xy);
    bool is_leaf = index < DEBRIS_LEAVES;
    float amount = is_leaf ? g_rows[3].z : g_rows[3].w;
    float share = debris_hash(index * 0x9E3779B9u + 0x7F4A7C15u);
    debris_piece piece = g_pieces[index];

    [branch] if (setup.x != 0.0f) {
        debris_kill(index);
        return;
    }

    [branch] if (piece.age < 0.0f) {
        uint draw = (index * 0x85EBCA77u) ^ (uint(clock.w) * 0xC2B2AE3Du);
        float4 pick = float4(debris_hash(draw), debris_hash(draw + 1u), debris_hash(draw + 2u), debris_hash(draw + 3u));
        uint trees = uint(setup.y);
        uint seed = draw * 0x27D4EB2Fu + 0x165667B1u;
        // Both are born lying on the ground: a mote anywhere in the box, a leaf within 1.5 crowns of the root of one of
        // the trees nearest the eye
        float3 place = float3(eye.x + (pick.x * 2.0f - 1.0f) * DEBRIS_HALF, 0.0f, eye.z + (pick.y * 2.0f - 1.0f) * DEBRIS_HALF);

        [branch] if (is_leaf) {
            [branch] if (trees == 0u) {
                return;
            }

            uint tree = min(uint(pick.x * float(trees)), trees - 1u);
            float reach = sqrt(pick.z) * g_rows[6u + tree * 2u].x * 1.5f;
            float angle = pick.y * 6.2831853f;
            place.xz = g_rows[5u + tree * 2u].xz + float2(cos(angle), sin(angle)) * reach;
        }

        float2 cell = (place.xz - maps.zw) * 0.25f;

        [branch] if (!debris_free(cell, size) || any(abs(place.xz - eye.xz) > DEBRIS_HALF)) {
            return;
        }

        place.y = debris_ground(cell, size) + (is_leaf ? 0.05f : 0.15f);
        float2 wind_there = debris_wind(place.xz);
        float wanted = saturate((length(wind_there) - 4.0f) * (1.0f / 12.0f)) * amount;

        [branch] if (share >= wanted || abs(place.y - eye.y) > DEBRIS_UP) {
            return;
        }

        // It starts at rest and the wind takes it up; a mote's spin is where it was heading a moment ago, which bends it
        // as it is drawn
        piece.position = place;
        piece.age = 0.0f;
        piece.drift = 0.0f;
        piece.spin = is_leaf ? pick.z * 6.2831853f : atan2(wind_there.y, wind_there.x);
        piece.seed = seed;
        g_pieces[index] = piece;
        return;
    }

    float dt = eye.w;
    float2 cell = (piece.position.xz - maps.zw) * 0.25f;
    piece.age += dt;

    [branch] if (piece.age > debris_life(index, piece.seed) || any(abs(piece.position.xz - eye.xz) > DEBRIS_HALF) || abs(piece.position.y - eye.y) > DEBRIS_UP || !debris_free(cell, size)) {
        debris_kill(index);
        return;
    }

    float ground = debris_ground(cell, size);
    float height = piece.position.y - ground;
    float2 wind = debris_wind(piece.position.xz);
    float speed = length(wind);
    float phase = debris_hash(piece.seed) * 6.2831853f;
    float time = clock.z;
    float2 wobble = float2(sin(time * 1.3f + phase) + 0.5f * sin(time * 2.9f + phase * 2.0f), cos(time * 1.1f + phase * 3.0f) + 0.5f * cos(time * 3.7f + phase));
    bool is_lying = is_leaf && height < 0.07f;
    float rise;

    // Both keep to the ground and follow it as the wind carries them over it. A leaf lies and slides, and a gust
    // makes it hop, no higher than 0.1 m and 3 cm more a m/s of wind. A mote hangs at a height of its own, 0.25 to 0.9 m
    float cap;

    [branch] if (is_leaf) {
        rise = -0.8f + speed * 0.12f * (0.2f + 0.6f * sin(time * 1.7f + phase * 5.0f) + 0.4f * sin(time * 4.3f + phase * 7.0f));
        cap = 0.1f + 0.03f * speed;
        wobble *= 0.25f + 0.06f * speed;
    } else {
        rise = clamp((lerp(0.25f, 0.9f, debris_hash(piece.seed ^ 0x68E31DA4u)) - height) * 1.5f, -3.0f, 1.0f) + 0.1f * sin(time * 0.9f + phase);
        cap = 1.2f;
        wobble *= 0.12f + 0.03f * speed;
    }

    float2 wanted = (wind * wind_profile(height) + wobble) * (is_lying ? 0.3f : 1.0f);
    piece.drift = lerp(wanted, piece.drift, exp(-dt * (is_leaf ? 3.0f : 6.0f)));
    piece.position.xz += piece.drift * dt;
    piece.position.y = debris_ground((piece.position.xz - maps.zw) * 0.25f, size) + clamp(height + rise * dt, is_leaf ? 0.05f : 0.1f, cap);

    [branch] if (is_leaf) {
        piece.spin = frac((piece.spin + dt * (1.5f + 0.5f * speed) * (is_lying ? 0.1f : 1.0f)) * 0.15915494f) * 6.2831853f;
    } else if (dot(piece.drift, piece.drift) > 1e-4f) {
        // The heading follows the flight with a lag of about 0.7 s, the short way round
        float turn = frac((atan2(piece.drift.y, piece.drift.x) - piece.spin) * 0.15915494f + 0.5f) - 0.5f;
        piece.spin += turn * 6.2831853f * (1.0f - exp(-dt * 1.5f));
    }

    g_pieces[index] = piece;
}
