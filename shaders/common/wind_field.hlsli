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
// The wind as its readers take it (GpuSceneWind.cpp): two textures around the eye composed by scene_grass_wind, this
// frame's and the frame before's, xy the wind and zw the trees' smoothed wind, and far from it the global wind turned by the level's baked flow and its painted flow.
// Every texture is filtered by hand: no stage that reads them has a sampler for them. The maps hold the wind at 10 m.
// origin, field and grid are SceneGrassView::wind_origin, wind and wind_grid. The includer has scene_tables.hlsli
#ifndef WIND_FIELD_HLSLI
#define WIND_FIELD_HLSLI

// returns what the wind at 10 m is scaled by at a height above the ground or a root: 0.37 at 0.3 m, 0.52 at 1 m, 0.82 at 5 m
float wind_profile(float height)
{
    return saturate(pow(max(height, 0.05f) / 10.0f, 0.28f));
}

// returns a texel of a level map at cell, in cells from its corner, filtered by hand and clamped to its edge
float4 wind_map(Texture2D<float4> map, float2 cell, int2 size)
{
    float2 at = cell - 0.5f;
    float2 part = at - floor(at);
    int2 low = clamp(int2(floor(at)), 0, size - 1);
    int2 high = min(low + 1, size - 1);
    float4 near_row = lerp(map.Load(int3(low.x, low.y, 0)), map.Load(int3(high.x, low.y, 0)), part.x);
    float4 far_row = lerp(map.Load(int3(low.x, high.y, 0)), map.Load(int3(high.x, high.y, 0)), part.x);
    return lerp(near_row, far_row, part.y);
}

// returns the wind with the painted flow over it by the painted weight: painted.xy is the painted heading times the square
// root of its gain over 32 (Nature::Wind::MaxGain), the gain in multiples of the global speed
float2 wind_painted(float2 wind, float3 painted, float global_speed)
{
    return lerp(wind, painted.xy * (length(painted.xy) * 32.0f * global_speed), painted.z);
}

// returns the wind far from the eye: the global wind turned by the baked flow, then the painted flow; outside their grid
// the global wind. A cell is 4 m (GrassWind::FlowSide)
float2 wind_far(Texture2D<float4> flow, Texture2D<float4> painted, float4 grid, float2 global_wind, float2 world)
{
    float2 cell = (world - grid.xy) * 0.25f;

    [branch] if (any(cell < 0.0f) || any(cell > grid.zw)) {
        return global_wind;
    }

    float4 turn = wind_map(flow, cell, int2(grid.zw));
    return wind_painted(global_wind.x * turn.rg + global_wind.y * turn.ba, wind_map(painted, cell, int2(grid.zw)).rgb, length(global_wind));
}

// returns the wind at world in m/s from a texture around the eye, at texels from its corner, the trees' smoothed wind
// when is_steady. Over its last 8 texels it gives way to the far wind, which is all there is past its edge
float2 wind_window(Texture2D<float4> window, Texture2D<float4> flow, Texture2D<float4> painted, float4 grid, float2 global_wind, float2 at, float2 world, bool is_steady)
{
    float2 edge = min(at, float(SCENE_GRASS_WIND) - at);
    float share = saturate(min(edge.x, edge.y) * 0.125f);
    float2 wind = 0.0f;

    [branch] if (share > 0.0f) {
        float2 cell = at - 0.5f;
        float2 part = cell - floor(cell);
        int2 low = clamp(int2(floor(cell)), 0, int(SCENE_GRASS_WIND) - 1);
        int2 high = min(low + 1, int(SCENE_GRASS_WIND) - 1);
        float4 near_row = lerp(window.Load(int3(low.x, low.y, 0)), window.Load(int3(high.x, low.y, 0)), part.x);
        float4 far_row = lerp(window.Load(int3(low.x, high.y, 0)), window.Load(int3(high.x, high.y, 0)), part.x);
        float4 both = lerp(near_row, far_row, part.y);
        wind = is_steady ? both.zw : both.xy;
    }

    [branch] if (share < 1.0f) {
        wind = lerp(wind_far(flow, painted, grid, global_wind, world), wind, share);
    }

    return wind;
}

// returns the wind at a blade's root in m/s, xy this frame's and zw the frame before's. The global wind alone where
// field.w is 0
float4 detail_wind(Texture2D<float4> wind0, Texture2D<float4> wind1, Texture2D<float4> flow, Texture2D<float4> painted, float4 origin, float4 field, float4 grid, float2 root)
{
    float4 wind = field.xyxy;

    [branch] if (field.w != 0.0f) {
        float2 first = wind_window(wind0, flow, painted, grid, field.xy, root - origin.xy, root, false);
        float2 second = wind_window(wind1, flow, painted, grid, field.xy, root - origin.zw, root, false);
        wind = field.z != 0.0f ? float4(second, first) : float4(first, second);
    }

    return wind;
}

// returns the wind at a tree's root in m/s, this frame's alone, smoothed in time: a tree follows the gusts with a lag
float2 tree_wind(Texture2D<float4> wind0, Texture2D<float4> wind1, Texture2D<float4> flow, Texture2D<float4> painted, float4 origin, float4 field, float4 grid, float2 root)
{
    float2 wind = field.xy;

    [branch] if (field.w != 0.0f && field.z != 0.0f) {
        wind = wind_window(wind1, flow, painted, grid, field.xy, root - origin.zw, root, true);
    } else if (field.w != 0.0f) {
        wind = wind_window(wind0, flow, painted, grid, field.xy, root - origin.xy, root, true);
    }

    return wind;
}

// returns where a swaying tree's vertex stands. position: in the world without wind, root: the tree's origin, wind:
// tree_wind, is_full: whether the frame reads the wind's textures (the minimal preset does not), wave: the frame's tree
// wave (xyz across the world, w its phase, both in cycles), old: the frame's tree sway (xz its heading times its
// amplitude, whose heading stands in while no wind is known; y the level's tree sway, 0..2, which scales everything
// that swings), weight: the vertex's sway weight.
// The trunk bends downwind by the height squared, up to 10 degrees: its foot stands still. A part more than 0.4 m from
// the trunk's axis and above the ground turns about the axis at its own height, level, up to 20 degrees 4 m out and
// 1.5 m up; a fifth of that swings at the wave's own tempo, less as a strong wind holds the tree over. Leaves shiver
// across the wind by their weight. Nothing moves up or down but the trunk's top as it bends: what makes a tree live is
// the gusts in the wind it reads, smoothed in time (tree_wind). Every term is smooth across the tree, so its mesh never
// tears, and whole cycles of the wave, whose phase wraps. Without the textures: the trunk's bend and the old cyclic sway
float3 tree_place(float3 position, float3 root, float2 wind, bool is_full, float4 wave, float3 old, float weight)
{
    float3 from_root = position - root;
    float height = max(from_root.y, 0.0f);
    float speed = length(wind);
    float amplitude = length(old.xz);
    float2 along = speed > 1e-3f ? wind / speed : old.xz / max(amplitude, 1e-6f);
    float cycles = (wave.w + dot(position, wave.xyz)) * 6.2832f;
    float felt = speed * wind_profile(height);
    float bent = felt / (felt + 14.0f);

    [branch] if (is_full) {
        float reach = length(from_root.xz);
        float2 spoke = from_root.xz / max(reach, 1e-4f);
        float swing = (0.6f * sin(cycles) + 0.4f * sin(cycles * 2.0f + 1.3f)) * (1.0f - 0.5f * smoothstep(8.0f, 24.0f, speed));
        // Nothing turns at the ground or within 0.4 m of the axis: the root and the trunk only bend
        float raised = smoothstep(0.0f, 1.5f, height);
        float2 turned = spoke + along * (0.34f * bent * raised * saturate((reach - 0.4f) * 0.28f) * (0.8f + 0.2f * old.y * swing));
        position.xz += turned * (reach * rsqrt(max(dot(turned, turned), 1e-8f))) - spoke * reach;
        position.xz += float2(-along.y, along.x) * (weight * 0.025f * bent * raised * old.y * sin(cycles * 7.0f + dot(position, float3(1.7f, 2.3f, 1.3f))));
    } else {
        position.xz -= along * (amplitude * wind_profile(height) * height * cos(cycles) * weight * old.y);
    }

    float lean = 0.17f * speed * speed / (speed * speed + 400.0f) * (1.0f + 0.1f * old.y * sin((wave.w + dot(root, wave.xyz)) * 6.2832f));
    float moved = lean * min(height * height * 0.05f, height);
    position.xz += along * moved;
    position.y -= moved * moved / max(2.0f * height, 1e-3f);
    return position;
}

#endif
