#ifndef DETAIL_SWAY_HLSLI
#define DETAIL_SWAY_HLSLI

// How a detail stands and sways, for every shader that places a detail's vertex. The includer supplies calc_cyclic,
// SCENE_GRASS_WIND (scene_tables.hlsli) and, where creatures press the blades down, DETAIL_TRAMPLE
#include "common\wind_field.hlsli"

float3x3 detail_rotation(float4 q)
{
    return float3x3(
        1.0f - 2.0f * (q.y * q.y + q.z * q.z), 2.0f * (q.x * q.y + q.w * q.z), 2.0f * (q.x * q.z - q.w * q.y),
        2.0f * (q.x * q.y - q.w * q.z), 1.0f - 2.0f * (q.x * q.x + q.z * q.z), 2.0f * (q.y * q.z + q.w * q.x),
        2.0f * (q.x * q.z + q.w * q.y), 2.0f * (q.y * q.z - q.w * q.x), 1.0f - 2.0f * (q.x * q.x + q.y * q.y));
}

// The blade turns downwind about its root, its length kept: a lean that grows with the wind's speed (11 degrees at
// 6 m/s, 30 at 12, 50 at 20, never flat) and a flutter on it. The flutter's wave runs downwind at 0.8 of the global
// wind's speed and its tempo rises with that speed (CDetailManager::Prepare makes wave: 0.3 Hz and 0.06 more a m/s);
// where the wind at the place is strong the wide wave gives way to one three times as fast and less than half as wide.
// wind: at the root, as the maps hold it at 10 m; the vertex takes it by its own height. The flutter never falls below
// what 35 % of the global wind gives. press: detail_press, a creature's turn added to the wind's and its flutter's share
float3 detail_bend(float3 position, float3 world, float2 wind, float2 global_wind, float4 wave, float4 dir, float height, float rigidity, float3 press)
{
    // 2.314 = 1 / wind_profile(0.5) = 1 / 0.05^0.28: the tip of a blade 0.5 m tall takes the wind as the maps hold it
    float lift = 2.314f * wind_profile(height);
    float local = length(wind);
    float global_speed = length(global_wind);
    float speed = local * lift;
    float stirred = max(local, 0.35f * global_speed) * lift;
    float2 along = local > 1e-3f ? wind / local : global_wind / max(global_speed, 1e-4f);
    float cycles = dot(world, wave.xyz) + wave.w;
    float flutter = lerp(calc_cyclic(cycles), 0.4f * calc_cyclic(cycles * 3.0f + 0.3f), smoothstep(5.0f, 18.0f, stirred));
    flutter *= length(dir.xz) * min(0.5f + stirred * 0.125f, 2.5f) * press.z;
    float turn = clamp(rigidity * (1.35f * speed * speed / (speed * speed + 225.0f) + flutter), -0.5f, 1.45f);

    // Pressed: the two turns as one, about the root, no further than the wind's own most
    if (press.z < 1.0f) {
        float2 tilt = along * turn + press.xy;
        turn = length(tilt);
        along = tilt / max(turn, 1e-4f);
        turn = min(turn, 1.45f);
    }

    float2 turned;
    sincos(turn, turned.x, turned.y);
    position.xz += along * (height * turned.x);
    position.y -= height * (1.0f - turned.y);
    return position;
}

#ifdef DETAIL_TRAMPLE
// returns in press and press_old (this frame's strengths and the frame before's) the turn the creatures' marks give a
// blade standing at root: xy the way it lies, out from the middle of the mark that presses it most (calm: the way where
// the root is at the middle), times the angle, 75 degrees at a full press; z what is left of its flutter. A mark presses
// by its strength left times smoothstep(1 - d / radius); marks do not add up. DETAIL_TRAMPLE names the frame's
// SceneGrassTrample
void detail_press(float3 root, float2 calm, out float3 press, out float3 press_old)
{
    press = float3(0.0f, 0.0f, 1.0f);
    press_old = press;
    float4 bound = DETAIL_TRAMPLE.bound;
    float3 to_bound = root - bound.xyz;

    [branch] if (dot(to_bound, to_bound) >= bound.w * bound.w) {
        return;
    }

    float2 strongest = 0.0f;
    float2 middle = root.xz;
    float2 middle_old = root.xz;

    [unroll] for (uint mark_idx = 0u; mark_idx < SCENE_GRASS_TRAMPLE; mark_idx++) {
        float4 mark = DETAIL_TRAMPLE.marks[mark_idx];
        float share = smoothstep(0.0f, 1.0f, saturate(1.0f - length(root - mark.xyz) * mark.w));
        float2 pressed = share * float2(DETAIL_TRAMPLE.left[mark_idx / 4u][mark_idx % 4u], DETAIL_TRAMPLE.left_old[mark_idx / 4u][mark_idx % 4u]);
        middle = pressed.x > strongest.x ? mark.xz : middle;
        middle_old = pressed.y > strongest.y ? mark.xz : middle_old;
        strongest = max(strongest, pressed);
    }

    float2 out_way = root.xz - middle;
    float2 out_way_old = root.xz - middle_old;
    float out_length = length(out_way);
    float out_length_old = length(out_way_old);
    // 1.309 rad: 75 degrees
    press = float3((out_length > 0.02f ? out_way / out_length : calm) * (1.309f * strongest.x), 1.0f - strongest.x);
    press_old = float3((out_length_old > 0.02f ? out_way_old / out_length_old : calm) * (1.309f * strongest.y), 1.0f - strongest.y);
}
#endif

// local: the model's vertex, rigidity: its sway weight, root: where the blade stands, world: where the vertex stands
// without wind, wind: detail_wind at its root, global: the global wind. position and position_old come in as world and
// leave as where it is this frame and was the frame before
void detail_sway(float4 wave, float4 dir, float4 wave_old, float4 dir_old, bool is_still, float3 local, float rigidity, float scale, float3 root, float3 world, float4 wind, float2 global_wind, inout float3 position, inout float3 position_old)
{
    if (is_still) {
        return;
    }

    float3 press = float3(0.0f, 0.0f, 1.0f);
    float3 press_old = press;
#ifdef DETAIL_TRAMPLE
    detail_press(root, global_wind / max(length(global_wind), 1e-4f), press, press_old);
#endif

    float height = local.y * scale;
    position = detail_bend(position, world, wind.xy, global_wind, wave, dir, height, rigidity, press);
    position_old = detail_bend(position_old, world, wind.zw, global_wind, wave_old, dir_old, height, rigidity, press_old);
}

#endif
