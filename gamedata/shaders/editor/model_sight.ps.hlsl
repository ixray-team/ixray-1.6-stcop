#include "common.hlsli"

float4 main(float2 uv : TEXCOORD0, float3 viewPosition : TEXCOORD1, float3 viewNormal : TEXCOORD2) : COLOR
{
    float4 color = tex2D(s_base, uv);
    color.a *= abs(dot(normalize(viewPosition), normalize(viewNormal)));
    return color;
}
