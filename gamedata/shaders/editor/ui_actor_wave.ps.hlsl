#include "common.hlsli"

float4 main(float2 uv : TEXCOORD0, float4 tint : COLOR0) : COLOR
{
    float radius = length(uv * 2.0f - 1.0f);
    float core = 1.0f - smoothstep(0.0f, 0.14f, radius);
    float glow = (1.0f - smoothstep(0.08f, 0.58f, radius)) * 0.42f;
    float wave = 0.5f + 0.5f * sin((radius * 4.25f - timers.x * 1.15f) * 6.2831853f);
    float rings = pow(wave, 4.0f) * smoothstep(0.14f, 0.28f, radius) * (1.0f - smoothstep(0.64f, 0.92f, radius)) * 0.58f;

    float3 green = float3(126.0f, 255.0f, 143.0f) / 255.0f;
    float3 color = green * (glow * 0.9f + rings * 1.1f) + lerp(green, 1.0f, 0.85f) * core * 1.25f;
    float alpha = saturate(core + glow + rings) * tex2D(s_base, uv).a;
    return float4(color, alpha) * tint;
}
