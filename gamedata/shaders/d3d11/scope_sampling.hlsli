#ifndef SCOPE_SAMPLING_HLSLI
#define SCOPE_SAMPLING_HLSLI

uniform float4 ScopeViewSampling;
uniform float4 ScopeViewBounds;

float2 ScopeSampleUV(float2 UV, float Scale)
{
	float2 Inset = ScopeViewSampling.zw * (0.5f / Scale);
	UV = clamp(UV, ScopeViewBounds.xy + Inset, ScopeViewBounds.zw - Inset);
	return (UV - 0.5f) * Scale + 0.5f;
}

#endif
