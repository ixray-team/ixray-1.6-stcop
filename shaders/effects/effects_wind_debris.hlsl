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
// The wind's debris drawn (GpuSceneDebris.cpp): a quad an instance, a piece of scene_wind_debris, collapsed where the
// piece is dead. A leaf tumbles about an axis of its own; a dust mote is a puff facing the eye that grows as it ages.
// Both take the game's particle sprites (effects_wind_debris.xml): a leaf one of the four of pfx_leaves_01 (green) or
// pfx_leaves_02 (brown), 2 x 2 frames of 32 texels each filled by its leaf's length; a mote one of the eight puffs of
// pfx_smokepuffs1, 4 x 2 frames of 128 texels of which the puff fills 0.7. Lit once a piece by the sun with a wrap and
// by the sky, fogged, blended over the scene's linear light
#include "common\common.hlsli"
#include "common\wind_debris.hlsli"

StructuredBuffer<debris_piece> g_debris_pieces : register(t0);
Texture2D s_leaves_green : register(t1);
Texture2D s_leaves_brown : register(t2);

struct debris_vertex
{
    float4 hpos : SV_POSITION;
    float2 at : TEXCOORD0; // -1..1 across the quad
    nointerpolation float4 colour : TEXCOORD1; // rgb the light on it and its fog's share folded in; a: the piece's opacity
    nointerpolation float4 frame : TEXCOORD2; // xy: its frame's corner in the sheet, zw: a frame's size, both in uv
    nointerpolation float3 fog : TEXCOORD3; // the fog's colour times its share
    nointerpolation float sheet : TEXCOORD4; // 0 the puffs, 1 the green leaves, 2 the brown
};

// returns v turned about the unit axis by angle radians
float3 debris_turn(float3 v, float3 axis, float angle)
{
    float s, c;
    sincos(angle, s, c);
    return v * c + cross(axis, v) * s + axis * (dot(axis, v) * (1.0f - c));
}

debris_vertex vs_main(PULL_INPUT, uint instance : SV_InstanceID)
{
    RingVertex corner = PullRing(VertexId);
    debris_piece piece = g_debris_pieces[instance];
    debris_vertex output = (debris_vertex)0;
    output.hpos = float4(0.0f, 0.0f, -1.0f, 1.0f);

    [branch] if (piece.age < 0.0f) {
        return output;
    }

    bool is_leaf = instance < DEBRIS_LEAVES;
    float2 away = abs(piece.position.xz - eye_position.xz);
    float3 to_sun = -L_sun_dir_w.xyz;
    // In over its first moments, out over its last second and the box's last 8 m
    float fade = saturate(piece.age * (is_leaf ? 3.0f : 2.0f)) * saturate(debris_life(instance, piece.seed) - piece.age) * saturate((DEBRIS_HALF - max(away.x, away.y)) / DEBRIS_EDGE) *
        saturate((DEBRIS_UP - abs(piece.position.y - eye_position.y)) / DEBRIS_EDGE);
    // Thinner with the distance: at the box's side 0.4 of what it is beside the eye
    fade *= 1.0f - 0.6f * smoothstep(DEBRIS_EDGE, DEBRIS_HALF, length(piece.position - eye_position));
    float3 view;
    float3 colour;
    float alpha;
    uint picked = piece.seed >> 8;
    // The way it flies and how far that draws it out: nothing in still air, all of it at 25 m/s
    float speed = length(piece.drift);
    float3 flight = float3(piece.drift.x, 0.0f, piece.drift.y) / max(speed, 1e-3f);
    float pull = saturate(speed * 0.04f);

    [branch] if (is_leaf) {
        float3 axis = normalize(float3(debris_hash(piece.seed ^ 0x1B873593u), debris_hash(piece.seed ^ 0xCC9E2D51u), debris_hash(piece.seed ^ 0xE6546B64u)) - 0.499f);
        // A frame is its leaf's length across: the quad is as wide as the leaf is long, 7 to 12 cm
        float size = lerp(0.07f, 0.12f, debris_hash(piece.seed ^ 0x9E3779B9u));
        float3 along = debris_turn(float3(0.5f * size, 0.0f, 0.0f), axis, piece.spin);
        float3 across = debris_turn(float3(0.0f, 0.0f, 0.5f * size), axis, piece.spin);
        output.frame = float4(float2(picked & 1u, (picked >> 1) & 1u) * 0.5f, 0.5f, 0.5f);
        output.sheet = 1.0f + float((picked >> 2) & 1u);
        float3 normal = normalize(cross(along, across));
        normal = dot(normal, eye_position - piece.position) < 0.0f ? -normal : normal;
        float facing = dot(normal, to_sun);
        // A thin leaf lets the sun through: lit from behind it keeps 60 % of its front's light
        float3 light = SceneFromGamma(L_sun_color.rgb) * (saturate((abs(facing) + 0.4f) / 1.4f) * (facing > 0.0f ? 1.0f : 0.6f)) + SceneFromGamma(L_hemi_color.rgb) * (0.5f + 0.5f * normal.y) + SceneFromGamma(L_ambient.rgb);
        colour = light * lerp(1.05f, 1.45f, debris_hash(piece.seed ^ 0x3C6EF372u));
        alpha = fade;
        // Curled along its length, by a share of its own and a flex that follows its tumble and grows with the wind;
        // then drawn out along its flight, to twice as long at 25 m/s
        float curl = lerp(0.05f, 0.15f, debris_hash(piece.seed ^ 0x7ED55D16u)) + 0.12f * pull * sin(piece.spin * 3.0f);
        float3 reach = along * corner.P.x + across * corner.P.y + cross(along, across) * (curl * (1.0f - corner.P.x * corner.P.x) / (0.25f * size));
        view = mul(m_V, float4(piece.position + reach + flight * (dot(reach, flight) * pull), 1.0f));
    } else {
        // A mote glows against the sun and fades out within 2 m of the eye
        float3 from_eye = piece.position - eye_position;
        float dist = length(from_eye);
        float glow = saturate(dot(from_eye, to_sun) / max(dist, 1e-3f));
        float3 light = SceneFromGamma(L_sun_color.rgb) * (0.45f + 0.55f * glow * glow) + SceneFromGamma(L_hemi_color.rgb) * 0.75f + SceneFromGamma(L_ambient.rgb);
        // The sheet's puffs are grey, 0.73 at their middle: the dust's tan over that
        colour = float3(0.62f, 0.55f, 0.43f) * (1.0f / 0.73f) * light;
        // The corner's colour is half the level's dust opacity (GpuSceneDebris.cpp)
        alpha = saturate(lerp(0.2f, 0.4f, debris_hash(piece.seed ^ 0x2545F491u)) * (corner.C.x * 2.0f)) * fade * saturate(dist - 1.0f);
        // A puff 0.5 to 1.3 m wide in a frame it fills 0.7 of, grown from 0.7 of that to 1.3 over its life
        float grown = 0.7f + 0.6f * saturate(piece.age / debris_life(instance, piece.seed));
        float half_side = lerp(0.35f, 0.95f, debris_hash(piece.seed ^ 0x9E3779B9u)) * grown;
        // Laid along its flight as the eye sees it and drawn out into a streak by the wind's strength: from round in
        // still air to 6 times as long and 0.6 as wide at 9 m/s of flight (a wind of about 20 m/s) seen from the side,
        // round when it flies at the eye, thinner as it stretches so the flow does not thicken. Its tail points where
        // it was heading a moment ago (its spin), so it bends where the wind turns and the eye sees the turn. Half of
        // the motes are mirrored
        float2 seen = mul(m_V, float4(flight, 0.0f)).xy;
        float shown = length(seen);
        float streak = smoothstep(0.5f, 9.0f, speed) * shown;
        alpha *= 1.0f - 0.3f * streak;
        float2 ahead = shown > 1e-3f ? seen / shown : float2(1.0f, 0.0f);
        float2 seen_before = mul(m_V, float4(cos(piece.spin), 0.0f, sin(piece.spin), 0.0f)).xy;
        float2 before = dot(seen_before, seen_before) > 1e-6f ? normalize(seen_before) : ahead;
        float2 heading = lerp(before, ahead, corner.P.x * 0.5f + 0.5f);
        heading = dot(heading, heading) > 1e-4f ? normalize(heading) : ahead;
        float2 turned = heading * (corner.P.x * (1.0f + 5.0f * streak)) + float2(-heading.y, heading.x) * (corner.P.y * rsqrt(1.0f + 2.0f * streak) * ((piece.seed & 0x40u) != 0u ? 1.0f : -1.0f));
        view = mul(m_V, float4(piece.position, 1.0f)) + float3(turned * half_side, 0.0f);
        output.frame = float4(float2(picked & 3u, (picked >> 2) & 1u) * float2(0.25f, 0.5f), 0.25f, 0.5f);
    }

    float fogged = calc_fogging(piece.position);
    output.hpos = mul(m_P, float4(view, 1.0f));
    output.hpos.xy += m_taa_jitter.xy * output.hpos.w;
    // A sheet's leaf lies along v: the strip's length is its v
    output.at = is_leaf ? corner.P.yx : corner.P.xy;
    output.colour = float4(colour * (1.0f - fogged), alpha);
    output.fog = SceneFromGamma(fog_color.rgb) * fogged;
    return output;
}

float4 ps_main(debris_vertex input) : SV_Target0
{
    // Half a texel of the smallest frame kept from the frame's edge, so that its neighbours stay out
    float2 uv = input.frame.xy + clamp(float2(input.at.x, -input.at.y) * 0.5f + 0.5f, 1.0f / 64.0f, 63.0f / 64.0f) * input.frame.zw;
    float2 across = ddx(uv);
    float2 down = ddy(uv);
    float4 texel;

    [branch] if (input.sheet < 0.5f) {
        texel = s_base.SampleGrad(smp_linear, uv, across, down);
    } else if (input.sheet < 1.5f) {
        texel = s_leaves_green.SampleGrad(smp_linear, uv, across, down);
    } else {
        texel = s_leaves_brown.SampleGrad(smp_linear, uv, across, down);
    }

    return float4(SceneFromGamma(texel.rgb) * input.colour.rgb + input.fog, texel.a * input.colour.a);
}
