#include "common.hlsli"

uniform float4 m_affects;
uniform float4 m_timearrow;

float4 main(float2 uv : TEXCOORD0) : COLOR
{
    float2 coords = uv;
#ifdef CLOCK_HAND
    float2 rotation = m_timearrow.CLOCK_HAND;
    float2 offset = uv - 0.5f;
    coords = 0.5f + offset * rotation.y + float2(offset.y, -offset.x) * rotation.x;
#endif

    float4 color = tex2D(s_base, coords);
    color.rgb += tex2D(s_lmap, uv).rgb * (2.0f * m_affects.x);
#ifndef CLOCK_HAND
    color.rgb += 0.1f;
#endif
    return color;
}
