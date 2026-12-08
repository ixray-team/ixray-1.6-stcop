#ifndef SCOPE_LENS_HLSLI
#define SCOPE_LENS_HLSLI

#include "scope_sampling.hlsli"
#include "scope_optics.hlsli"

static const float ScopeLensReactiveScale = 0.9f;

Texture2D s_scope_velocity;

struct ScopeLensOutput
{
	float4 Color : SV_Target0;
#ifndef DISABLE_MOTION_VECTORS
	float4 Velocity : SV_Target1;
#endif
	float4 Mask : SV_Target3;
};

void WriteScopeLensData(inout ScopeLensOutput O, float2 ScreenPosition, float SceneVisibility, float GlassWeight, float Transmission = 1.0f)
{
	O.Color.xyz *= Transmission;
	SceneVisibility *= Transmission;
	GlassWeight *= Transmission;
	float Alpha = O.Color.w;
	O.Mask = float4((1.0f - SceneVisibility) * ScopeLensReactiveScale, SceneVisibility, 1.0f, Alpha);
#ifndef DISABLE_MOTION_VECTORS
	float SceneWeight = SceneVisibility * Alpha;
	float Weight = saturate(SceneWeight + GlassWeight);
	float Scale = ScopeViewSampling.x;
	float2 UV = ScopeSampleUV(ScreenPosition * ScopeViewSampling.zw, Scale);
	float2 Velocity = s_scope_velocity.Load(int3(UV / ScopeViewSampling.zw, 0)).xy * SceneWeight / (Scale * max(Weight, EPS_S));
	O.Velocity = float4(Velocity, 0.0f, Weight);
#endif
}

float4 SampleScopeScene(float2 LensUV, float2 ScreenPosition)
{
	float Scale = ScopeViewSampling.y;
	float2 SceneUV = ScreenPosition * ScopeViewSampling.zw;
	float4 Color = s_image.SampleLevel(smp_rtlinear, ScopeSampleUV(SceneUV, Scale), 0);
	[branch]
	if (m_hud_params.z > 0.0f)
	{
		// Gunslinger separates red and blue diagonally, increasingly towards the lens edge.
		float2 Offset = distance(LensUV, float2(0.5f, 0.5f)) * m_hud_params.zz;
		Color.r = s_image.SampleLevel(smp_rtlinear, ScopeSampleUV(SceneUV + Offset, Scale), 0).r;
		Color.b = s_image.SampleLevel(smp_rtlinear, ScopeSampleUV(SceneUV - Offset, Scale), 0).b;
	}
	return Color;
}

#endif
