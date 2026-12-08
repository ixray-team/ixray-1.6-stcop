#ifndef SCOPE_UI_HLSLI
#define SCOPE_UI_HLSLI

Texture2D s_scope_ui;
Texture2D s_scope_lens_mask;

static const float ScopeUICoverageSharpness = 8.0f;

float4 SampleScopeUI(float2 Pixel)
{
	float4 UI = s_scope_ui.Load(int3(Pixel, 0));
	UI.xyz /= max(UI.w, EPS_S);
	return UI;
}

float4 SampleScopeLensMask(float2 TexCoord)
{
	float2 JitteredTexCoord = TexCoord + m_taa_jitter.xy * float2(0.5f, -0.5f);
	return s_scope_lens_mask.SampleLevel(smp_rtlinear, JitteredTexCoord, 0);
}

#endif
