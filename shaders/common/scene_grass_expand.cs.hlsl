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
// The game's grass of a view, grown every frame from the level's grass tables: a group a work item of the view (a cell of
// 8 m and a candidate of its texels, GpuScene::DrawGrass), a lane a texel of 1 m. A blade the view keeps takes the next
// place of the view's region of the instances, which scene_grass_cull then culls as it culls stored ones (limits.y 3)

#include "common\scene_tables.hlsli"
#include "common\grass_tables.hlsli"

cbuffer SceneGrassBlock : register(b0)
{
    SceneGrassView grass;
}

// The main view, for the depth pyramid a cell is tested on (limits.w)
cbuffer SceneViewBlock : register(b1)
{
    SceneView view;
}

StructuredBuffer<GrassSpecies> g_species : register(t0);
StructuredBuffer<GrassCell> g_cells : register(t1);
Buffer<uint> g_kinds : register(t2);
Buffer<uint> g_density : register(t3);
Buffer<uint> g_ground : register(t4);
Buffer<uint> g_runs : register(t5); // the bin of every key, then from groups.x the view's work
Texture2D<float> g_hiz : register(t6);
Buffer<uint> g_sums : register(t7);

#include "common\scene_occlusion.hlsli"

RWStructuredBuffer<SceneGrassItem> g_items : register(u2);
RWBuffer<uint> g_places : register(u3);
RWBuffer<uint> g_counters : register(u4);

// returns a number in [0, 1) of a and b, another for every salt
float grass_random(uint a, uint b, uint salt)
{
    uint bits = (a * 0x9E3779B1u) ^ (b * 0x85EBCA77u) ^ (salt * 0xC2B2AE3Du);
    bits ^= bits >> 15;
    bits *= 0x2C1B3C6Du;
    bits ^= bits >> 12;
    bits *= 0x297A2D39u;
    bits ^= bits >> 15;
    return float(bits >> 8) * (1.0f / 16777216.0f);
}

[numthreads(64, 1, 1)]
void main(uint3 group_id : SV_GroupID, uint texel : SV_GroupIndex)
{
    uint group = group_id.y * grass.groups.z + group_id.x;

    if (group >= grass.groups.y) {
        return;
    }

    uint work = g_runs[grass.groups.x + group];
    uint cell = work & 0xFFFFFFu;
    uint candidate = work >> 24;
    uint tile = g_cells[cell].tile;

    // A candidate grows the species whose block holds its pick among the densities of the texel: none past their sum
    uint texel_key = texel | (candidate << 8);
    float pick = grass_random(cell, texel_key, 3u) * float(GRASS_FULL_DENSITY);

    if (pick >= float((g_sums[tile * 16u + texel / 4u] >> (texel % 4u * 8u)) & 255u)) {
        return;
    }

    float2 corner = asfloat(grass.field.xy) + float2(cell % grass.field.z, cell / grass.field.z) * float(GRASS_CELL_SIDE);
    float base = g_cells[cell].base;
    float span = g_cells[cell].span;

    [branch] if (grass.limits.w != 0u) {
        float3 half_size = float3(GRASS_CELL_SIDE * 0.5f, span * 0.5f + 1.5f, GRASS_CELL_SIDE * 0.5f);

        if (box_occluded(g_hiz, float3(corner.x, base, corner.y) + half_size, half_size)) {
            return;
        }
    }

    // The candidates of a texel are in the order of their lots, so a view that thins by its candidates and the cull that
    // thins by the lot drop the same blades
    float lot = (float(candidate) + grass_random(cell, texel, 0u)) / float(grass.expand.w);
    float2 local = float2(texel % GRASS_CELL_SIDE, texel / GRASS_CELL_SIDE) + float2(grass_random(cell, texel_key, 1u), grass_random(cell, texel_key, 2u));

    // The ground from the four nearest texels of the tile that have it
    uint ground = tile * GRASS_TILE_SIDE * GRASS_TILE_SIDE;
    float2 at = local * (float(GRASS_TILE_SIDE) / float(GRASS_CELL_SIDE)) - 0.5f;
    int2 low = int2(floor(at));
    float2 blend = at - float2(low);
    float weight = 0.0f;
    float height = 0.0f;
    float2 slope = 0.0f;

    [unroll] for (uint corner_idx = 0u; corner_idx < 4u; corner_idx++) {
        int2 next = int2(corner_idx & 1u, corner_idx >> 1);
        uint2 place = uint2(clamp(low + next, 0, int(GRASS_TILE_SIDE) - 1));
        uint word = g_ground[ground + place.y * GRASS_TILE_SIDE + place.x];
        float2 share = lerp(1.0f - blend, blend, float2(next));

        if ((word & 0xFFFFu) != GRASS_NO_GROUND) {
            weight += share.x * share.y;
            height += share.x * share.y * float(word & 0xFFFFu);
            slope += share.x * share.y * float2(int(word << 8) >> 24, int(word) >> 24);
        }
    }

    if (weight <= 0.0f) {
        return;
    }

    slope /= weight * 127.0f;
    float3 normal = normalize(float3(slope.x, sqrt(saturate(1.0f - dot(slope, slope))), slope.y));
    float3 position = float3(corner.x + local.x, base + height / weight * (1.0f / 65535.0f) * span, corner.y + local.y);

    // Thinned by the main view's eye as the cull thins, a shadow view by its share as well (scene_grass_cull)
    float away = distance(position, grass.thin.xyz);
    float kept = max(grass.thin.w * grass.thin.w / max(away * away, 1e-4f), 1.0f / 16.0f);

    if (grass.limits.z == 0u) {
        kept = min(kept, 1.25f * clamp(64.0f / max(away * away, 1e-4f), 0.25f, 1.0f));
    }

    if (away > grass.reach.x || lot >= kept) {
        return;
    }

    // The species: the share of the texel's candidates each block of the cell grows. The pick is under their sum, so the
    // last block holds it when no other does
    uint blocks = g_cells[cell].blocks;
    uint first = blocks & 0xFFFFFFu;
    uint last = (blocks >> 24) - 1u;
    float sum = 0.0f;
    uint block = 0u;

    for (; block < last; block++) {
        sum += float((g_density[(first + block) * 16u + texel / 4u] >> (texel % 4u * 8u)) & 255u);

        if (pick < sum) {
            break;
        }
    }

    uint kind = g_kinds[first + block];
    uint variant = (g_species[kind].flags & GRASS_STILL) != 0u ? 0u : grass_random(cell, texel_key, 4u) < 0.5f ? 1u : 2u;
    uint key = g_species[kind].model * 3u + variant;
    uint bin = key < grass.field.w ? g_runs[key] : 0xFFFFFFFFu;

    if (bin >= grass.counts.y) {
        return;
    }

    // The model's own sphere is not known here: twice the scale holds the largest the old cull met
    float scale = lerp(g_species[kind].scale_min, g_species[kind].scale_max, grass_random(cell, texel_key, 5u));

    for (uint plane = 0u; plane < grass.counts.z; plane++) {
        if (dot(grass.planes[plane].xyz, position) + grass.planes[plane].w > scale * 2.0f) {
            return;
        }
    }

    // A turn about the up axis, then the shortest one from up to the ground's normal, w positive as the readers rebuild
    // it. detail_rotation turns by the conjugate: the vector part is stored negated
    float2 spin;
    sincos((grass_random(cell, texel_key, 6u) - 0.5f) * 3.14159265f, spin.y, spin.x);
    float tilt_scale = rsqrt(2.0f + 2.0f * normal.y);
    float2 tilt = float2(normal.z, -normal.x) * tilt_scale;
    float tilt_w = (1.0f + normal.y) * tilt_scale;
    float3 turn = float3(tilt.x * spin.x - tilt.y * spin.y, tilt_w * spin.y, tilt.x * spin.y + tilt.y * spin.x);

    // The light of the old slot of 2 m the blade stands in: the sky in the high nibble, the sun in the low one
    uint slot = min(uint(local.y * 0.5f), 3u) * 4u + min(uint(local.x * 0.5f), 3u);
    uint light = (g_cells[cell].light[slot / 4u] >> (slot % 4u * 8u)) & 255u;
    float hemi = float(light >> 4) / 15.0f + 1e-5f;

    uint offset;
#if __SHADER_TARGET_MAJOR >= 6
    uint before = WavePrefixCountBits(true);
    uint need = WaveActiveCountBits(true);
    offset = 0u;

    if (WaveIsFirstLane()) {
        InterlockedAdd(g_counters[grass.expand.z], need, offset);
    }

    offset = WaveReadLaneFirst(offset) + before;
#else
    InterlockedAdd(g_counters[grass.expand.z], 1u, offset);
#endif

    if (offset >= grass.expand.y) {
        return;
    }

    SceneGrassItem item;
    item.quat = -turn;
    item.scale = scale;
    item.pos = position;
    item.hemi = float(light & 15u) / 15.0f > 0.07f ? hemi : -hemi;
    g_items[grass.expand.x + offset] = item;
    g_places[grass.expand.x + offset] = bin | (min(uint(lot * 16777216.0f), 0xFFFFFFu) << 8);
}
