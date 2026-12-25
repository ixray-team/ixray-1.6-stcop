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
// The fog of the view's froxels (Wronski, Volumetric Fog, SIGGRAPH 2014): docs/engine/volumetric-fog.md. The grid
// is the view's frustum cut into vfog_grid.z layers of depth; layer 0 runs from the eye to vfog_depth.x, the rest
// grow exponentially to vfog_depth.y. The integrated volume holds at layer i the light the air in front of the far
// boundary of the layer scatters to the eye (rgb, linear) and the share of what lies behind it that reaches the eye (a)
#ifndef VFOG_COMMON_HLSLI
#define VFOG_COMMON_HLSLI

#include "common\fixed_cb.hlsli"

// Drawn this frame: a surface shades with the fog of the old model while it is not (the editors, a failed volume)
#define VFOG_DRAWN (vfog_grid.w > 0.0f)
// Past vfog_apply, which laid the fog over everything opaque by the frame's depth: what is drawn now (water, glass,
// the blended statics, the sorted surfaces) lays it itself at its own depth. Before it a surface lays none
#define VFOG_SELF (vfog_grid.w > 1.5f)
// No grid this frame: the air has no extinction, or a pass of the froxels was turned down. The fog is the weather's air
// alone, by a point's distance (vfog_tail from the eye on), on what is opaque and on what blends alike
#define VFOG_NO_GRID (vfog_grid.w > 2.5f)

// returns the view depth of the boundary k of the grid's layers, 0 to vfog_grid.z: the eye at 0, the end of the
// first layer at 1, the end of the grid at vfog_grid.z. range: the layers' vfog_depth, this frame's or the one before's
float vfog_boundary(float k, float4 range)
{
    return k <= 1.0f ? k * range.x : range.x * exp((k - 1.0f) * range.z / (vfog_grid.z - 1.0f));
}

float vfog_boundary(float k)
{
    return vfog_boundary(k, vfog_depth);
}

// returns where a view depth lies among the boundaries, as vfog_boundary's k
float vfog_layer(float depth, float4 range)
{
    return depth <= range.x ? max(depth, 0.0f) / range.x : 1.0f + (vfog_grid.z - 1.0f) * log(depth / range.x) / range.z;
}

float vfog_layer(float depth)
{
    return vfog_layer(depth, vfog_depth);
}

// returns how long the ray through the grid's uv is a metre of view depth
float vfog_ray_length(float2 uv)
{
    float2 ndc = float2(uv.x * 2.0f - 1.0f, 1.0f - uv.y * 2.0f);
    return length(float3(ndc * vfog_ray.xy, 1.0f));
}

// returns the way the ray through the grid's uv leaves the eye, in the world
float3 vfog_way(float2 uv)
{
    float2 ndc = float2(uv.x * 2.0f - 1.0f, 1.0f - uv.y * 2.0f);
    return normalize(mul((float3x3)vfog_inv_view, float3(ndc * vfog_ray.xy, 1.0f)));
}

// returns the g of the phase in air of this extinction, per metre: r_vfog_anisotropy in thin air, less in thick, where
// light turns more than once on its way
float vfog_even(float extinction)
{
    return vfog_sun.w * exp(-max(extinction - vfog_dense.y, 0.0f) * vfog_dense.x);
}

// returns how many times more of a light the air scatters to the eye than it would evenly (Henyey-Greenstein by g, 1 all
// round at 0). cosine: between the way to the light and the way from the eye, 1 where the eye looks into the light
float vfog_phase(float cosine, float g)
{
    return (1.0f - g * g) / pow(max(1.0f + g * g - 2.0f * g * cosine, 1e-4f), 1.5f);
}

// returns the sun's light the air scatters to the eye along a way from it, linear, with nothing in the sun's way.
// extinction: the air's, per metre.
// None where the sun has no cascades (a static sun): nothing would keep it out of a room
float3 vfog_sun_light(float3 way, float extinction)
{
#ifdef USE_SURFACE_SUN_SHADOWS
    return vfog_sun.rgb * vfog_phase(dot(way, -L_sun_dir_w.xyz), vfog_even(extinction));
#else
    return 0.0f;
#endif
}

// returns the light the air far off is lit by along a way from the eye, linear, in place of vfog_scatter: the procedural
// sky's over the horizon, by the turn from the sun alone. sun: what the air scatters of the sun there. The sky by the
// sun is bright by that very light, so as much of the horizon's gives way to it, down to a half
float3 vfog_horizon_light(float3 way, float3 sun)
{
    float2 side = sky_sun.xz * rsqrt(max(dot(sky_sun.xz, sky_sun.xz), 1e-6f));
    float turn = dot(way.xz, side);
    float3 light = max(vfog_horizon.rgb + vfog_horizon_sun.rgb * turn + vfog_horizon_turn.rgb * (2.0f * turn * turn - 1.0f), 0.25f * vfog_horizon.rgb);
    return light * (0.5f + 0.5f * light / max(light + sun, 1e-6f));
}

// returns the light around a point of the air this many metres along the ray, linear: one colour all over the view by the
// eye, the horizon's (vfog_horizon_light) far off
float3 vfog_around(float3 horizon, float along)
{
    return lerp(vfog_scatter.rgb, horizon, vfog_horizon.w * smoothstep(0.0f, 1.0f, along * vfog_horizon_sun.w));
}

// returns the share of the weather's air there is at a height above the eye, m: whole at the eye and under it, less by e
// every 1 / vfog_horizon_turn.w metres
float vfog_thin(float height)
{
    return exp(-max(height, 0.0f) * vfog_horizon_turn.w);
}

// returns how many metres of whole air a ray goes through on its first metres (along): climb is how much of the
// thinning a metre of it climbs. The closed form is a small difference of large numbers on a level ray
float vfog_thin_way(float along, float climb)
{
    float risen = along * climb;
    return risen < 0.01f ? along * (1.0f - 0.5f * risen) : (1.0f - exp(-risen)) / climb;
}

// returns the low air from its base up to a height over it, as metres of the air at the base; under the base it is whole
float vfog_low_column(float height)
{
    return height < 0.0f ? height : (1.0f - exp(-height * vfog_ground.z)) / vfog_ground.z;
}

// returns the low air's extinction at a height of the world, per metre: vfog_ground.x at its base and under it, less
// by e every 1 / vfog_ground.z metres above
float vfog_low(float height)
{
    return vfog_ground.x * exp(-max(height - vfog_ground.y, 0.0f) * vfog_ground.z);
}

// returns the optical depth of the air along a ray from the eye, between two distances along it, m. way: the ray in the
// world. The weather's air past vfog_medium.y and vfog_air.x of it in front, and the low air, each thinning with height:
// both integrated whole, so a thin layer far off is neither missed nor counted twice
float vfog_thickness(float3 way, float from, float to)
{
    float start = vfog_medium.y;
    float climb = max(way.y, 0.0f) * vfog_horizon_turn.w;
    float thick = vfog_tail_medium.x * (vfog_air.x * (vfog_thin_way(min(to, start), climb) - vfog_thin_way(min(from, start), climb))
        + vfog_thin_way(max(to, start), climb) - vfog_thin_way(max(from, start), climb));

    [branch] if (vfog_ground.x > 0.0f) {
        float low = eye_position.y - vfog_ground.y + way.y * from;
        float high = eye_position.y - vfog_ground.y + way.y * to;
        // A ray that is all but level stays in one air
        thick += vfog_ground.x * (abs(high - low) > 0.05f ? (vfog_low_column(high) - vfog_low_column(low)) / way.y
            : (to - from) * exp(-max(0.5f * (low + high), 0.0f) * vfog_ground.z));
    }

    return thick;
}

// returns what is left of the light past the grid, or from the eye on with no grid: the air there is lit by the light
// around alone (light, linear). way: the ray through uv, in the world
float4 vfog_tail(float2 uv, float depth, float3 light, float3 way)
{
    float ray = vfog_ray_length(uv);
    float from = VFOG_NO_GRID ? 0.0f : vfog_depth.y * ray;
    float through = exp(-vfog_thickness(way, from, max(depth * ray, from)));
    return float4(light * (1.0f - through), through);
}

// returns the view depth the sky at uv is fogged as: the air stands vfog_air.z metres above the eye, and a ray that
// climbs leaves it after that much height. Straight up that is all the air in front of the sky; towards the horizon
// the way through it has no end, and the sky there is hidden as the edge of the level is. Fogged as a point endlessly
// far all over, the zenith was as hidden as the horizon
float vfog_sky_depth(float2 uv)
{
    return min(vfog_air.z / max(vfog_way(uv).y, 1e-4f), 1e5f) / vfog_ray_length(uv);
}

#ifndef VFOG_NO_VOLUME
#include "common\common_samplers.hlsli"
#include "common\debug_view.hlsli"

Texture3D<float4> s_vfog : register(t59);

// returns the grid at uv of the view and w of its depth. Between froxels straight lines join what they hold, and where
// the fog's light changes fast, at a shaft's edge, the eye sees the grid in them as diamonds and bands. vfog_apply
// (VFOG_CUBIC) reads the grid across the view by a cubic B-spline in their place, four lookups that each weigh four
// froxels: smooth through every froxel, at the price of a little sharpness. In depth it stays linear
float4 vfog_fetch(float2 uv, float w)
{
#ifdef VFOG_CUBIC
    [branch] if (vfog_tail_medium.w > 0.0f) {
        float2 cell = uv * vfog_grid.xy - 0.5f;
        float2 base = floor(cell);
        float2 part = cell - base;
        float2 part2 = part * part;
        float2 part3 = part2 * part;
        float2 first = (1.0f - part) * (1.0f - part) * (1.0f - part) / 6.0f;
        float2 second = (3.0f * part3 - 6.0f * part2 + 4.0f) / 6.0f;
        float2 fourth = part3 / 6.0f;
        float2 low = first + second;
        float2 high = 1.0f - low;
        float2 at_low = (base - 0.5f + second / low) / vfog_grid.xy;
        float2 at_high = (base + 1.5f + fourth / high) / vfog_grid.xy;
        return (s_vfog.SampleLevel(smp_rtlinear, float3(at_low.x, at_low.y, w), 0.0f) * low.x + s_vfog.SampleLevel(smp_rtlinear, float3(at_high.x, at_low.y, w), 0.0f) * high.x) * low.y
            + (s_vfog.SampleLevel(smp_rtlinear, float3(at_low.x, at_high.y, w), 0.0f) * low.x + s_vfog.SampleLevel(smp_rtlinear, float3(at_high.x, at_high.y, w), 0.0f) * high.x) * high.y;
    }
#endif
    return s_vfog.SampleLevel(smp_rtlinear, float3(uv, w), 0.0f);
}

// returns the fog between the eye and the point at uv of the view and this view depth: rgb the light it adds, a the
// share of the point's own light that is left
float4 vfog_sample(float2 uv, float depth)
{
    float k = vfog_layer(depth);
    // Layer i holds the far boundary i + 1; in front of the first boundary the fog fades to none at the eye
    float w = (clamp(k, 1.0f, vfog_grid.z) - 0.5f) / vfog_grid.z;
    float4 fog = float4(0.0f, 0.0f, 0.0f, 1.0f);

    [branch] if (!VFOG_NO_GRID) {
        fog = lerp(fog, vfog_fetch(saturate(uv), w), saturate(k));
    }

    // The light of the air far from the eye: the light around, the horizon's the further off, and the sun's along this
    // ray, which only the mean of the clouds is taken to stand in the way of out there
    float3 way = vfog_way(uv);
    float along = depth * vfog_ray_length(uv);
    float3 sun = vfog_sun_light(way, vfog_tail_medium.x) * cloud_shade_map.y;
    float3 horizon = vfog_horizon_light(way, sun);

    [branch] if (depth > vfog_depth.y || VFOG_NO_GRID) {
        // Past the grid the air is lit by that light alone. Taken from the grid's last
        // layer as what it scattered per share it hid, it was a quotient of two half floats next to (0, 1) where the air
        // starts near the grid's end: none or half of the light in the middle of the view, a dark clear patch there
        // By the light halfway along it
        float from = VFOG_NO_GRID ? 0.0f : vfog_depth.y * vfog_ray_length(uv);
        float4 tail = vfog_tail(uv, depth, vfog_around(horizon, 0.5f * (from + along)) + sun, way);
        fog = float4(fog.rgb + fog.a * tail.rgb, fog.a * tail.a);
    }

    // The air closes over the last stretch to the weather's fog_far, where the view ends: what is left of a point goes
    // to none there and the air's own light takes its place, as the distance fog hid the edge of the level whole. Left
    // to its extinction alone, a fiftieth to a seventh of the edge stood against the sky. Less of it below
    // r_vfog_density_scale 1 and none at 0 (vfog_scatter.w): with no air nothing is hidden and nothing lit at any distance
    float closed = 1.0f - (1.0f - saturate((vfog_tail_medium.y - along) * vfog_tail_medium.z)) * vfog_scatter.w;
    float left = fog.a * closed;
    return float4(fog.rgb + (vfog_around(horizon, along) + sun) * (fog.a - left), left);
}

// returns the fog in front of a pixel of the view, from its place in the world; for the HUD the place and the eye are
// both camera relative
float4 vfog_at_pixel(float2 pixel, float3 position_world)
{
    float depth = dot(position_world - eye_position, eye_direction);
    return vfog_sample(pixel * vfog_screen.xy, depth);
}

// returns a debug view of the fog at a pixel, as the surfaces show it (debug_view.hlsli). Blue: not drawn
float3 vfog_debug_view(uint mode, float2 pixel, float3 position_world)
{
    [branch] if (!VFOG_DRAWN) {
        return float3(0.1f, 0.15f, 0.5f);
    }

    float depth = dot(position_world - eye_position, eye_direction);

    if (mode == DebugView_VFogSlice) {
        float k = vfog_layer(depth);
        // Past the grid: grey
        return k >= vfog_grid.z ? 0.35f : debug_hash_color(uint(k) + 1u);
    }

    return (float3)vfog_sample(pixel * vfog_screen.xy, depth).a;
}

// returns a colour a blended surface writes, fogged at its own depth once vfog_apply has fogged what lies behind it
// (VFOG_SELF): rgb dimmed by what is left of it and the air's light added; alpha, the share it covers, kept. Before
// vfog_apply, or not drawn, the colour as it is
float3 vfog_blended(float3 color, float2 pixel, float3 position_world)
{
    [branch] if (VFOG_SELF) {
        float4 fog = vfog_at_pixel(pixel, position_world);
        return color * fog.a + fog.rgb;
    }

    return color;
}

// returns what is left of a surface's light at its depth (VFOG_SELF), 1 before vfog_apply: the share a mark that
// multiplies or adds keeps of itself, as the old fog faded it out
float vfog_left(float2 pixel, float3 position_world)
{
    [branch] if (VFOG_SELF) {
        return vfog_at_pixel(pixel, position_world).a;
    }

    return 1.0f;
}
#endif

#endif
