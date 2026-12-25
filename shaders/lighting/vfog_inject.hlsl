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
// The air of each froxel (VolumetricFog.cpp): rgb the light it scatters per metre (scattering times the light that
// reaches it), a its extinction per metre. The weather's air, even through the grid from the weather's fog_near on.
// The light around reaches a point of it from every side, so what it scatters of that does not depend on where the
// eye looks: read from the sky the column looks at, the fog showed the sky through the level. The sun and the frame's
// lamps reach it along one way each, through their shadow maps, and the air scatters more of them forward
// (vfog_phase). What of the sun reached a froxel is kept over frames (r_vfog_temporal): a frame takes it at one point
// of the froxel, another every frame, and the history's mean is the froxel's. The light itself is never kept, only
// the share of it that the shadows let through. Nothing of the lamps is kept: a lamp on a head moves or stands from
// frame to frame, and a share kept for the lamps of a froxel together was another lamp's as often as its own. Every
// lamp is lit and shadowed by itself (vfog_lamp_light). The height of the air is a later stage
// (docs/engine/volumetric-fog.md)
#define VFOG_NO_VOLUME
#include "common\vfog_common.hlsli"
#include "common\common_samplers.hlsli"
#include "common\pcf_filter.hlsli"

SamplerComparisonState smp_smap : register(s5);

// The lights as a surface takes them (common\surface_light.hlsli), without a surface's own filters: the shadow maps
// by r_vfog_shadow_filter
#define SURFACE_REFLECTION_FACE
#define SURFACE_SHADOW_FILTER vfog_temporal.z
// r_vfog_debug_sun: which of the sun's shadows a lookup takes (surface_sun_shadow), set before each
static int vfog_sun_source = 0;
#define SURFACE_SUN_SOURCE vfog_sun_source
// How wide the froxel a lamp's shadow is looked up for is, m, set before each: the filter's taps are spread over it
static float vfog_lamp_width = 0.0f;
// The g of the phase in the froxel's air (vfog_even), for the lamps
static float vfog_lamp_even = 0.0f;
#define SURFACE_SHADOW_WIDTH vfog_lamp_width
#define SURFACE_LIGHT_LAMP_SHADOWS
// A lamp that wants a shadow lights no air it has no map for: lit whole, as a surface is then, the air behind a wall glowed
#define SURFACE_LAMP_NEEDS_MAP
#ifdef USE_SURFACE_SUN_SHADOWS
#define SURFACE_LIGHT_SUN
#endif
#include "common\surface_options_fixed.hlsli"
#include "common\surface_light.hlsli"
#include "common\scene_tables.hlsli"

Texture2D<float4> s_vfog_lobes : register(t0); // the cube around the eye as six lobes (lighting\vfog_lobes.hlsl)
Texture2D<uint> s_light_tiles : register(t48); // per 16 px tile of the view a bit a lamp that reaches it (lighting\light_tiles.hlsl)
Texture2D<float2> s_vfog_depth : register(t1); // per column of the grid the furthest view depth the columns around it are seen at: x of the nine, y of the twenty-five (lighting\vfog_spread.hlsl)
Texture2D<float> s_frame_depth : register(t2); // the frame's depth, everything opaque
Texture3D<float> s_vfog_history : register(t3); // the frame before's: what of the sun's light reached each froxel
Texture2D<float2> s_vfog_depth_prev : register(t4); // s_vfog_depth of the frame before
Texture3D<float2> s_vfog_noise : register(t5); // the clouds' noise with its levels ($user$cloud_noise, lighting\cloud_noise.hlsl), 128 texels a side: x large billows, y small ones
Texture2D<float4> s_vfog_wind : register(t6); // the wind around the eye, a texel a metre of SCENE_GRASS_WIND (common\scene_grass_wind.cs.hlsl): xy m/s along x and z
RWTexture3D<float4> u_vfog_media : register(u0);
RWTexture3D<float> u_vfog_history : register(u1);

// The lamps that may light each of the group's four layers of 4x4 froxels, two words of bits a layer, by the lamps'
// order in g_surface_lights (vfog_group_lamp)
groupshared uint group_lamps[8];

// returns whether a pixel may read the froxel: it starts no deeper than its column is seen, or than one of the columns
// two to each side is, which the cubic lookup of vfog_apply weighs with it. A pixel reads the layer its depth is in and
// the one before; the froxels past that are hidden, and lighting them was most of what the pass cost indoors. The
// deepest of the twenty-five columns is taken once a column (vfog_spread), not once a froxel
bool vfog_is_read(uint3 froxel)
{
    return vfog_boundary(float(froxel.z)) <= s_vfog_depth.Load(int3(froxel.xy, 0)).y;
}

// returns the light around a point of the air near the eye, linear: at is the point from the cube's middle, along
// the world's axes, far how far it is from the eye. Each of the cube's six sides lights the point by its light and,
// where it is open, by the sky's (not the side that faces the ground: no sky is below), weighed by how much nearer the
// point stands to it than the cube's middle does: the air by a lit wall is lit by it. A point takes its light from
// every side, so this changes with where the point is, never with where the eye looks. It holds for the place the
// eye is in, a room or a yard, and goes over to the light far from the eye (vfog_scatter) by r_vfog_local_radius of
// the cube's mean distances: the air past a window is not the room's. shade: what is left of the far light where the
// sun does not reach (cs_main); the cube's own light is the place's as it is and takes none of it
float3 vfog_near_light(float3 at, float far, float3 light_far, float shade)
{
    float3 light = 0.0f;
    float weights = 0.0f;
    float near_sum = 0.0f;

    for (uint lobe = 0u; lobe < 6u; ++lobe) {
        float3 axis = float3(uint3(0u, 1u, 2u) == (lobe >> 1u)) * ((lobe & 1u) ? -1.0f : 1.0f);
        float4 held = s_vfog_lobes.Load(int3(lobe, 0, 0));
        float reach = max(s_vfog_lobes.Load(int3(lobe, 1, 0)).x, 0.25f);
        // No nearer than a quarter of the way: at the wall itself the weight has no end
        float left = max(reach - dot(at, axis), 0.25f * reach);
        float weight = (reach * reach) / (left * left);
        float3 sky = lobe == 3u ? 0.0f : vfog_sky.rgb * 1.2f;
        light += weight * (held.rgb * vfog_local.z + (1.0f - held.a) * sky);
        weights += weight;
        near_sum += 1.0f / reach;
    }

    light /= weights;
    float radius = max(vfog_sky.w * 6.0f / near_sum, 1.0f);
    float near = saturate(1.0f - far / radius);
    near = near * near * (3.0f - 2.0f * near);
    return max(light_far * lerp(shade, 1.0f, near) + near * (light - vfog_sky.rgb), 0.0f);
}

// returns how much of a lamp's light the air at a point scatters to the eye with nothing in its way, for one of its
// colour: its falloff, its cone and the phase, as a surface there takes the lamp (scene_light.cs.hlsl) with no cosine
// of a surface. at: the point; way: from the eye to it; width: how wide the froxel is there, m; to_light: from the point
// to the lamp. The edge of a cone that projects fades over what a froxel spans as its lamp sees it: cut sharp as on a
// surface, it stepped from froxel to froxel
float vfog_lamp_reach(surface_light light, float3 at, float3 way, float width, out float3 to_light)
{
    to_light = light.position.xyz - at;
    float dist_sq = dot(to_light, to_light);
    float3 light_dir = to_light * rsqrt(max(dist_sq, 1e-10f));
    float reach = dist_sq * light.position.w;
    float window = saturate(1.0f - reach);
    float cone = dot(-light_dir, light.direction.xyz);
    bool is_projected = light.color.w >= 1.0f && light.direction.w >= -1.0f;
    float band = sqrt(saturate(1.0f - light.direction.w * light.direction.w)) * width * rsqrt(max(dist_sq, 1e-10f));
    float edge = is_projected ? saturate((cone - light.direction.w) / max(band, 1e-4f) + 0.5f) : smoothstep(light.direction.w, light.direction.w + 0.1f, cone);
    return window * window / (1.0f + 2.0f * reach) * edge * vfog_phase(dot(way, light_dir), vfog_lamp_even);
}

// returns the view depth of what the eye sees at a pixel of the view, as far as it stands in a froxel's layer or past
// it (front: the layer's near boundary), endlessly far otherwise: a point of the froxel is taken no deeper. A froxel a
// wall cuts through took the light behind the wall, and the wall and the air in front of it showed it, a froxel at a
// time. Where the wall stands in front of the whole layer the froxel is one the pixels beside it read, and its points
// stay. The sky and the HUD hide nothing
float vfog_seen(float2 at_uv, float front)
{
    float depth = s_frame_depth.Load(int3(int2(clamp(at_uv, 0.0f, 0.9999f) / vfog_screen.xy), 0));

    if (depth < 0.02f || depth >= 1.0f) {
        return 1e9f;
    }

    float seen = rcp(m_invP._43 * depth + m_invP._44);
    return seen >= front ? seen : 1e9f;
}

// returns the point of a froxel shift froxels from its middle, across the view and in depth, in the world. layer: the
// froxel's; at_uv: where the point is seen in the view. The point lies at its view depth along its own ray, not the
// froxel's: by the middle ray's length it stood nearer the eye than asked towards the sides of the view. No point
// stands in front of where the air starts, unless what the eye sees there does: moved to the start after the depth was
// looked at, it went behind a wall nearer than that. Nor behind what the eye sees at its pixel (vfog_seen)
float3 vfog_place(float2 uv, float layer, float3 shift, out float2 at_uv)
{
    at_uv = uv + shift.xy / vfog_grid.xy;
    float ray = vfog_ray_length(at_uv);
    float deep = max(vfog_boundary(clamp(layer + 0.5f + shift.z, 0.0f, vfog_grid.z)), vfog_air.w / ray);
    deep = min(deep, vfog_seen(at_uv, vfog_boundary(layer)));
    return eye_position + vfog_way(at_uv) * (deep * ray);
}

// returns where point index of count lies in the fixed pattern of a froxel's points, the same in every froxel and
// every frame: xy across the view, in froxels from the froxel's middle, z along its depth, 0 to 1. A shadow's edge is
// finer than a froxel: taken at one point, the air was lit or dark a whole froxel at a time and the edge showed as
// steps. Across the view the points reach vfog_screen.w froxels to each side, thicker towards the middle (a tent): at
// 0.5 they stay inside the froxel, at 1 a froxel holds what the lookup between froxels makes of it (Kovalovs,
// Volumetric Fog of The Last of Us Part II, expanded froxel sampling). They come in pairs, one the other mirrored
// through the froxel's middle, and an odd count has its first in the middle: their mean is the middle, where two points
// both to one side of it shifted every froxel's light the same way. turn: 0, or what the pattern is shifted by this
// frame (r_vfog_jitter, vfog_shift): the points are then others every frame, and what smooths the picture over frames,
// the upscaler or the sun's history, is left to make their mean
float3 vfog_pattern(uint index, float count, float3 turn)
{
    uint order = index + 2u - (uint(count) & 1u);
    float3 at = frac(float3(0.5f + float(order >> 1u) * float2(0.7548777f, 0.5698403f), (float(index) + 0.5f) / count) + turn);
    float2 tent = lerp(sqrt(2.0f * at.xy) - 1.0f, 1.0f - sqrt(max(2.0f - 2.0f * at.xy, 0.0f)), step(0.5f, at.xy)) * vfog_screen.w;
    return float3(tent * ((order & 1u) ? -1.0f : 1.0f), at.z);
}

// returns point index of count around a froxel, in the world, by the fixed pattern (vfog_pattern): the sun's for a
// froxel with no history. In depth the points reach vfog_screen.w layers to each side as well, thicker towards the
// middle
float3 vfog_point(float2 uv, float layer, uint index, float count, float3 turn, out float2 at_uv)
{
    float3 at = vfog_pattern(index, count, turn);
    float deep = (at.z < 0.5f ? sqrt(2.0f * at.z) - 1.0f : 1.0f - sqrt(max(2.0f - 2.0f * at.z, 0.0f))) * vfog_screen.w;
    return vfog_place(uv, layer, float3(at.xy, deep), at_uv);
}

// returns the light of the frame's lamps the froxel's air scatters to the eye, linear, a lamp at a time: nothing of
// one lamp is in what another gives. The lamps are those that reach the 16 px tile of the view the froxel's middle
// ray runs through (s_light_tiles: tested by a tile's sides alone, so it holds at any depth), of them those that reach
// the froxel's layer of its group (lamps: group_lamps); every lamp of the frame tried at every point was 63 tries a
// point, and by the tile alone a lamp far behind a froxel was tried there too. Nothing is looked up for a froxel before a lamp is found to light it: the
// frame's depth and the points' rays were most of what a froxel no lamp reaches cost.
// near, far: the froxel's layer along its middle ray, m from the eye; ray: that ray's length a metre of view depth;
// way: the ray in the world; width: how wide the froxel is, m; turn: vfog_pattern's.
// A lamp lights the stretch of the middle ray that lies inside its range, within the part of the layer that holds air
// and that the eye sees. Its light with nothing in its way is the mean of four points of that stretch, times the
// stretch's share of the part (Kovalovs: a lamp's light is integrated along the froxel over where the ray crosses it,
// never kept over frames): taken at the layer's middle alone, a cone or a falloff thinner than a layer lit a froxel
// whole or not at all, and a lamp smaller than a layer fell between the points. The share of it its shadow map and
// what it projects let through is taken at r_vfog_lamp_samples points of the same stretch, spread across the view by
// the pattern, each weighed by the lamp's light there. Where the lamp lights none of those and does light the middle
// ray, the share is looked up once more, at the brightest of the four: taken as let through whole there, a lamp behind
// a wall that the points missed lit the air a frame and not the next. A lamp that wants a shadow and has no map for a
// point gives nothing there. The lamps' light and their shadows as one sum each over all of them made one lamp's
// shadow dim another's light
float3 vfog_lamp_light(float2 uv, uint3 froxel, uint2 lamps, float near, float far, float ray, float3 way, float width, float3 turn)
{
    // The part of the layer that holds air
    float from = max(near, vfog_air.w);

    // A layer no lamp reaches reads no tile
    if ((lamps.x | lamps.y) == 0u || far <= from) {
        return 0.0f;
    }

    // The frame has 63 lamps at most: two words of the bits of the tile the middle ray runs through. A lamp lights
    // the froxel by that ray alone (glow below), and one whose range misses the ray's tile misses the ray: the tiles
    // the other points fall in add no lamp that gives anything. The tiles of a frame with no lamps are an earlier
    // frame's; the group's lamps are always this one's
    uint2 home = uint2(uv / vfog_screen.xy) / SCENE_LIGHT_TILE;
    uint bits[2] = { lamps.x & s_light_tiles.Load(int3(home.x * SCENE_TILE_WORDS, home.y, 0)), lamps.y & s_light_tiles.Load(int3(home.x * SCENE_TILE_WORDS + 1u, home.y, 0)) };

    if ((bits[0] | bits[1]) == 0u) {
        return 0.0f;
    }

    float front = vfog_boundary(float(froxel.z));
    // As far as the eye sees along the middle ray: looked up at the first lamp whose range crosses the layer. Most
    // froxels under a lamp's tile are layers its range does not reach, and each read the frame's depth for nothing
    float to = far;
    bool is_seen = false;
    // The points the shadows are taken at: xyz the ray through each, w its length a metre of view depth; then how deep
    // the eye sees along it and where along a lamp's stretch the point lies. Made at the first lamp with a shadow map
    // or a picture that lights the froxel
    uint taps = (uint)vfog_medium.w;
    float4 tap_ray[4] = { float4(0.0f, 0.0f, 0.0f, 0.0f), float4(0.0f, 0.0f, 0.0f, 0.0f), float4(0.0f, 0.0f, 0.0f, 0.0f), float4(0.0f, 0.0f, 0.0f, 0.0f) };
    float2 tap_depth[4] = { float2(0.0f, 0.0f), float2(0.0f, 0.0f), float2(0.0f, 0.0f), float2(0.0f, 0.0f) };
    bool has_taps = false;
    float3 sum = 0.0f;
    vfog_lamp_width = width;

    for (uint word_idx = 0u; word_idx < 2u; ++word_idx) {
        uint word = bits[word_idx];

        [loop] while (word != 0u) {
            uint light_idx = word_idx * 32u + firstbitlow(word) + 1u;
            word &= word - 1u;
            surface_light light = g_surface_lights[light_idx];

            // Where the middle ray runs inside the lamp's range: by how far the ray passes the lamp, not by a difference
            // of two squared distances from the eye, which loses a small lamp far away
            float3 to_eye = eye_position - light.position.xyz;
            float nearest = -dot(to_eye, way);
            float3 past = to_eye + way * nearest;
            float half_sq = rcp(light.position.w) - dot(past, past);

            if (half_sq <= 0.0f) {
                continue;
            }

            float half_way = sqrt(half_sq);
            float first = max(from, nearest - half_way);

            // By the whole layer first, which needs no depth
            if (min(far, nearest + half_way) <= first) {
                continue;
            }

            [branch] if (!is_seen) {
                to = min(far, vfog_seen(uv, front) * ray);
                is_seen = true;
            }

            float last = min(to, nearest + half_way);

            if (last <= first) {
                continue;
            }

            bool is_caster = frac(light.color.w) >= 0.5f;
            float3 to_light;
            float glow = 0.0f;
            float best = 0.0f;
            float3 best_at = 0.0f;

            for (uint glow_idx = 0u; glow_idx < 4u; ++glow_idx) {
                float3 at = eye_position + way * lerp(first, last, (float(glow_idx) + 0.5f) * 0.25f);
                float reach = vfog_lamp_reach(light, at, way, width, to_light);

                // A lamp that wants a shadow and has no map for the point does not light it
                [branch] if (reach > 0.0f && is_caster) {
                    uint entry_idx = surface_lamp_entry(light, to_light);
                    reach = entry_idx == 0u || g_surface_lights[entry_idx + 1u].color.x == 0.0f ? 0.0f : reach;
                }

                glow += reach;

                if (reach > best) {
                    best = reach;
                    best_at = at;
                }
            }

            if (glow <= 0.0f) {
                continue;
            }

            // What the lamp's shadow map and what it projects let through. A lamp with no entry has neither
            float3 share = 1.0f;

            [branch] if (light.color.w >= 1.0f) {
                float3 lit = 0.0f;
                float weight = 0.0f;

                [branch] if (!has_taps) {
                    [loop] for (uint tap_idx = 0u; tap_idx < taps; ++tap_idx) {
                        float3 spot = vfog_pattern(tap_idx, vfog_medium.w, turn);
                        float2 spot_uv = uv + spot.xy / vfog_grid.xy;
                        tap_ray[tap_idx] = float4(vfog_way(spot_uv), vfog_ray_length(spot_uv));
                        tap_depth[tap_idx] = float2(vfog_seen(spot_uv, front), spot.z);
                    }

                    has_taps = true;
                }

                [loop] for (uint shade_idx = 0u; shade_idx < taps; ++shade_idx) {
                    float deep = min(lerp(first, last, tap_depth[shade_idx].y) / ray, tap_depth[shade_idx].x);
                    float3 at = eye_position + tap_ray[shade_idx].xyz * (deep * tap_ray[shade_idx].w);
                    float reach = vfog_lamp_reach(light, at, tap_ray[shade_idx].xyz, width, to_light);

                    [branch] if (reach > 0.0f) {
                        float3 shape = surface_lamp_shape(light, at, 0.0f, to_light);

                        if (shape.x >= 0.0f) {
                            lit += reach * pow(shape, 2.2f);
                            weight += reach;
                        }
                    }
                }

                [branch] if (weight > 0.0f) {
                    share = lit / weight;
                } else {
                    float3 shape = surface_lamp_shape(light, best_at, 0.0f, light.position.xyz - best_at);
                    share = shape.x >= 0.0f ? pow(shape, 2.2f) : 0.0f;
                }
            }

            sum += pow(max(light.color.rgb, 0.0f), 2.2f) * share * (glow * 0.25f * (last - first) / (to - from));
        }
    }

    return sum * vfog_local.w;
}

// returns the froxel's place this frame in a sequence of 16 that fills a cube evenly, each of the three from 0 to 1:
// every froxel enters it at its own turn, so the froxels beside each other do not step together. The turn is a noise
// with no low frequencies (Jimenez, interleaved gradient noise): by a sum of the froxel's three numbers the froxels of
// a plane shared a turn, and with r_vfog_jitter, where no history takes the mean, the planes showed as stripes
float3 vfog_shift(uint3 froxel)
{
    uint turn = uint(vfog_temporal.y) + uint(16.0f * frac(52.9829189f * frac(dot(float2(froxel.xy) + 5.588238f * float(froxel.z), float2(0.06711056f, 0.00583715f)))));
    return frac(float(turn) * float3(0.8191725f, 0.6710436f, 0.5497005f));
}

// returns the froxel's point of this frame, where its history is added to (r_vfog_temporal): evenly anywhere within
// vfog_screen.w froxels of the middle (vfog_shift). Over the frames the history holds, the points fill the froxel
float3 vfog_turn(float2 uv, uint3 froxel, out float2 at_uv)
{
    float3 at = frac(0.5f + vfog_shift(froxel));
    return vfog_place(uv, float(froxel.z), (2.0f * at - 1.0f) * vfog_screen.w, at_uv);
}

// returns the point the sun's shadow of a froxel is taken at: the frame's one where the froxel has a history, point
// index of count of the fixed ones where it has none
float3 vfog_shadowed(float2 uv, uint3 froxel, uint index, float count, bool is_kept, float3 turn, out float2 at_uv)
{
    [branch] if (is_kept) {
        return vfog_turn(uv, froxel, at_uv);
    }

    return vfog_point(uv, float(froxel.z), index, count, turn, at_uv);
}

// returns what the frame before kept at the froxel's middle, where that was in its grid: the share of the sun's light
// that reached it; kept: the share of it this frame keeps, 0 where there is none. None in a
// frame without a history (vfog_temporal.x), outside the grid of the frame before or within half a froxel of its edge,
// and where the froxels there were not lit then, hidden behind what the eye saw: by the columns' depth of that frame,
// the deepest of the nearest column and the eight around it, which every froxel the lookup weighs was lit by. Where
// only the deeper of its two layers was hidden, the nearer one alone is read. None either where the nearer layer held
// no air
float vfog_history(float2 uv, float layer, out float kept)
{
    kept = 0.0f;
    float3 world = eye_position + vfog_way(uv) * (vfog_boundary(layer + 0.5f) * vfog_ray_length(uv));
    float4 clip = mul(vfog_prev_view_project, float4(world, 1.0f));

    if (vfog_temporal.x <= 0.0f || clip.w <= 0.0f) {
        return 1.0f;
    }

    float2 at = clip.xy / clip.w * float2(0.5f, -0.5f) + 0.5f;
    float k = vfog_layer(clip.w, vfog_prev_depth);
    float2 edge = 0.5f / vfog_grid.xy;

    if (any(at < edge) || any(at > 1.0f - edge) || k < 0.5f || k > vfog_grid.z - 0.5f) {
        return 1.0f;
    }

    // The nearer of the two layers held no air then (it ended in front of where the air started): what it kept is not
    // a share of any light
    if (vfog_boundary(floor(k - 0.5f) + 1.0f, vfog_prev_depth) * vfog_ray_length(at) <= vfog_prev_depth.w) {
        return 1.0f;
    }

    // The deepest of the nearest column and the eight around it, as vfog_spread left it
    float seen = s_vfog_depth_prev.Load(int3(clamp(int2(at * vfog_grid.xy), 0, int2(vfog_grid.xy) - 1), 0)).x;

    float deeper = floor(k - 0.5f) + 1.0f;

    if (vfog_boundary(deeper, vfog_prev_depth) > seen) {
        if (vfog_boundary(deeper - 1.0f, vfog_prev_depth) > seen) {
            return 1.0f;
        }

        k = min(k, deeper - 0.5f);
    }

    kept = vfog_temporal.x;
    return s_vfog_history.SampleLevel(smp_rtlinear, float3(at, k / vfog_grid.z), 0.0f);
}

// Marks in group_lamps the layers of the group a lamp may light: a layer is taken as the sphere around its 4x4
// froxels, tested against the lamp's range and its cone, never less than what vfog_lamp_reach lights along the
// froxels' middle rays. lamp_idx: the lamp's place, from 0. A lamp with a quarter in color.w is left out
// (r_vfog_local_use_omni 0: the light a torch sheds all around)
void vfog_group_lamp(uint3 group, uint lamp_idx)
{
    surface_light light = g_surface_lights[lamp_idx + 1u];

    if (frac(light.color.w * 2.0f) >= 0.5f) {
        return;
    }

    // The ray through the middle of the 4x4 froxels, a metre of view depth long, and from it to their corners
    float2 ndc = (float2(group.xy) * 8.0f + 4.0f) / vfog_grid.xy - 1.0f;
    float2 middle = float2(ndc.x, -ndc.y) * vfog_ray.xy;
    float2 corner = 4.0f * vfog_ray.xy / vfog_grid.xy;
    float3 ray = mul((float3x3)vfog_inv_view, float3(middle, 1.0f));
    float ray_sq = dot(middle, middle) + 1.0f;
    float corner_sq = dot(corner, corner);
    float lean = dot(abs(middle), corner);
    float3 to_lamp = light.position.xyz - eye_position;
    float range = rsqrt(light.position.w);
    float sine = sqrt(saturate(1.0f - light.direction.w * light.direction.w));

    [loop] for (uint layer_idx = 0u; layer_idx < 4u; ++layer_idx) {
        float front = vfog_boundary(float(group.z * 4u + layer_idx));
        float back = vfog_boundary(float(group.z * 4u + layer_idx + 1u));
        float half_deep = 0.5f * (back - front);
        // The sphere, a centimetre wider for the rounding
        float radius = sqrt(half_deep * half_deep * ray_sq + back * back * corner_sq + 2.0f * half_deep * back * lean) + 0.01f;
        float3 from_lamp = ray * (0.5f * (front + back)) - to_lamp;
        float dist_sq = dot(from_lamp, from_lamp);

        if (dist_sq > (range + radius) * (range + radius)) {
            continue;
        }

        // The edge of a cone fades over a froxel's width, and over a small angle where the froxel is narrower than that
        if (light.direction.w >= -1.0f) {
            float deep = dot(from_lamp, light.direction.xyz);
            float fade = max(2.0f * back * vfog_ray.x / vfog_grid.x, 1e-4f * (sqrt(dist_sq) + radius) / max(sine, 1e-3f));

            if (light.direction.w * sqrt(max(dist_sq - deep * deep, 0.0f)) - sine * deep > radius + fade) {
                continue;
            }
        }

        InterlockedOr(group_lamps[layer_idx * 2u + (lamp_idx >> 5u)], 1u << (lamp_idx & 31u));
    }
}

// returns what the air at a point of the world is thicker or thinner by, 1 on the mean: the clouds' noise, a large and
// a small octave of it, as the wind has carried it. The global wind carries all of it alike (vfog_noise_drift). The wind
// around the eye, where the grass has composed one, differs from that by its gusts, the level's flow, the boxes and the
// blasts: the noise is taken as far ahead as the difference goes in vfog_noise.z seconds, no further than vfog_noise.w,
// so the billows bend and swell with the gusts and nothing of them is kept over frames. Carried by that wind's own
// way summed up, the noise sheared without end. span: how long the froxel is, m: the noise is read at the level a
// texel of which is as long, and each octave fades out where the froxel spans a quarter to a half of that octave's
// repeat, past which a froxel holds the mean
float vfog_billows(float3 world, float span)
{
    float lod = log2(max(span * 128.0f * vfog_noise.y, 1.0f));
    // The large octave and the one four times finer
    float2 share = saturate(float2(6.0f, 4.0f) - lod) * float2(0.65f, 0.35f);

    [branch] if (share.x <= 0.0f) {
        return 1.0f;
    }

    float3 carried = world - vfog_noise_drift.xyz;

    [branch] if (vfog_noise.z > 0.0f) {
        float2 texel = world.xz - vfog_wind.xy;
        float2 edge = min(texel, float(SCENE_GRASS_WIND) - texel);
        // Faded in over 16 m from the map's sides: the air past them has the global wind
        float inside = saturate(min(edge.x, edge.y) / 16.0f);
        float2 lead = (s_vfog_wind.SampleLevel(smp_rtlinear, texel / float(SCENE_GRASS_WIND), 0.0f).xy - vfog_wind.zw) * vfog_noise.z;
        carried.xz -= lead * (inside * min(1.0f, vfog_noise.w * rsqrt(max(dot(lead, lead), 1e-6f))));
    }

    float large = s_vfog_noise.SampleLevel(smp_linear, carried * vfog_noise.y, lod).x;
    float small = s_vfog_noise.SampleLevel(smp_linear, carried * (vfog_noise.y * 4.0f), lod + 2.0f).y;
    return max(1.0f + vfog_noise.x * dot(float2(large, small) * 2.0f - 1.0f, share), 0.0f);
}

[numthreads(4, 4, 4)]
void cs_main(uint3 froxel : SV_DispatchThreadID, uint3 group : SV_GroupID, uint thread_idx : SV_GroupIndex)
{
    // The group's lamps first, a lamp a thread: the frame has 63 at most. Before anything returns: every thread of the
    // group has to come to the barriers
    [branch] if (vfog_local.w > 0.0f) {
        if (thread_idx < 8u) {
            group_lamps[thread_idx] = 0u;
        }

        GroupMemoryBarrierWithGroupSync();

        if (thread_idx < (uint)g_surface_lights[0].position.x) {
            vfog_group_lamp(group, thread_idx);
        }

        GroupMemoryBarrierWithGroupSync();
    }

    if (any(froxel >= uint3(vfog_grid.xyz))) {
        return;
    }

    float2 uv = (float2(froxel.xy) + 0.5f) / vfog_grid.xy;
    float ray = vfog_ray_length(uv);
    // The froxel's layer along its ray, and the share of it past where the air starts
    float near = vfog_boundary(float(froxel.z)) * ray;
    float far = vfog_boundary(float(froxel.z + 1u)) * ray;
    float share = saturate((far - vfog_medium.y) / max(far - near, 1e-4f));
    // The weather's air past its fog_near and vfog_air.x of it in front, thinner the higher over the eye, and the low air at
    // the froxel's height
    float3 way = vfog_way(uv);
    float raised = way.y * 0.5f * (near + far);
    float extinction = max(vfog_medium.x, 0.0f) * lerp(vfog_air.x, 1.0f, share) * vfog_thin(raised) + vfog_low(eye_position.y + raised);
    // The air's billows (r_vfog_noise): the froxel's air and the least a beam is scattered by, thicker and thinner alike
    float billows = 1.0f;

    [branch] if (vfog_noise.x > 0.0f) {
        billows = vfog_billows(eye_position + way * (0.5f * (near + far)), far - near);
        extinction *= billows;
    }

    // What the froxel scatters of the sun and the lamps, per metre: by no less than vfog_ground.w and vfog_air.y of
    // extinction, so a beam shows in air that hides next to nothing
    float3 beams = 0.0f;
    float3 light = 0.0f;
    // What reached the froxel of the sun, for the frames after
    float held = 1.0f;

    // A froxel with no air scatters nothing, and one no pixel reads lights nothing: their lights are not looked up
    [branch] if (max(extinction, max(vfog_air.y, vfog_ground.w)) > 0.0f && vfog_is_read(froxel)) {
        // The middle of the froxel along its ray, from the eye
        float along = 0.5f * (near + far);
        light = vfog_around(vfog_horizon_light(way, vfog_sun_light(way, extinction) * cloud_shade_map.y), along);

        // With a history the sun's shadow is taken at the frame's one point and added to it; without (r_vfog_temporal 0,
        // a froxel the frame before did not light, a cut) at the fixed points, which need none. The fixed points are
        // shifted every frame with r_vfog_jitter (vfog_temporal.w)
        float kept;
        float history = vfog_history(uv, float(froxel.z), kept);
        bool is_kept = kept > 0.0f;
        float3 turn = vfog_temporal.w > 0.0f ? vfog_shift(froxel) : 0.0f;

#ifdef USE_SURFACE_SUN_SHADOWS
        // The sun by its cascades and, past them, the level's heightfield, as a surface with no normal there: the
        // answer a gamma value as a surface decodes it, the mean over the froxel's points. Not looked up with no sun,
        // and a frame with none leaves no history to the next (VolumetricFog::Light): what is written then is no share
        float2 at_uv;
        float sun_count = is_kept ? 1.0f : vfog_medium.z;
        float sun = dot(vfog_sun.rgb, 1.0f) > 0.0f ? 0.0f : sun_count;
        // r_vfog_debug_sun (vfog_depth.w). 3: the sun's light in the air coloured by what answers for its shadow at the
        // point: green the cascades, red the heightfield, blue nothing (the sun is taken as unblocked there)
        int shown = int(vfog_depth.w);
        float3 tint = shown == 3 ? 0.0f : sun_count;

        [loop] for (uint sun_idx = 0u; sun_idx < (dot(vfog_sun.rgb, 1.0f) > 0.0f ? (uint)sun_count : 0u); ++sun_idx) {
            float3 position = vfog_shadowed(uv, froxel, sun_idx, sun_count, is_kept, turn, at_uv);
            vfog_sun_source = shown == 3 ? 0 : shown;
            float2 cascade = surface_sun_shadow(position, 0.0f);
            sun += pow(lerp(1.0f, cascade.x, cascade.y), 2.2f);

            if (shown == 3) {
                vfog_sun_source = 2;
                float inside = surface_sun_shadow(position, 0.0f).y;
                float field = 0.0f;
#ifdef SURFACE_HEIGHTFIELD
                field = HeightfieldParams.x > 0.0f ? heightfield_coverage(heightfield_texel(position)) * (1.0f - inside) : 0.0f;
#endif
                tint += float3(field, inside, 1.0f - inside - field);
            }
        }

        held = lerp(sun / sun_count, history, kept);
        // The clouds' share is not kept with it: their map is smooth and whole every frame, and they move
        float clouded = cloud_shadow(eye_position + way * along);
        beams += vfog_sun_light(way, extinction) * held * clouded * (tint / sun_count) * max(extinction, vfog_ground.w * billows);
#endif
        // The light around in the sun's shadow (r_vfog_ambient_shade, vfog_dense.z): what keeps the sun from the air, a
        // roof, a wall, the trees, keeps much of the sky from it too, and the air beside it that the sun does not light
        // sends it none. The clouds' shadow takes nothing: the sky under them is the sky. With no sun held is 1
        float shade = lerp(1.0f - vfog_dense.z, 1.0f, saturate(held));

        [branch] if (vfog_local.x > 0.0f) {
            light = vfog_near_light(way * along + m_probe._14_24_34, along, light, shade);
        } else {
            light *= shade;
        }

        // The lamps, a lamp at a time and every frame anew (vfog_lamp_light), scattered by no less than vfog_air.y
        [branch] if (vfog_local.w > 0.0f) {
            vfog_lamp_even = vfog_even(extinction);
            float width = along / ray * 2.0f * vfog_ray.x / vfog_grid.x;
            uint layer_word = (froxel.z & 3u) * 2u;
            beams += vfog_lamp_light(uv, froxel, uint2(group_lamps[layer_word], group_lamps[layer_word + 1u]), near, far, ray, way, width, turn) * max(extinction, vfog_air.y * billows);
        }
    }

    // A byte a value: rounded up or down by chance, another every frame, so a share that changes by less than a byte's
    // step a frame still gets there
    float chance = frac(52.9829189f * frac(dot(float2(froxel.xy) + 5.588238f * (float(froxel.z) + vfog_temporal.y), float2(0.06711056f, 0.00583715f))));
    u_vfog_history[froxel] = saturate(held) + (chance - 0.5f) / 255.0f;
    u_vfog_media[froxel] = float4(light * extinction + beams, extinction);
}
