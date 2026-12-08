#ifndef SCOPE_OPTICS_HLSLI
#define SCOPE_OPTICS_HLSLI

uniform float4 ScopeOptics;

struct ScopeLensState
{
	float2 ReticleUV;
	float Transmission;
};

ScopeLensState EvaluateScopeLens(float2 LensUV, float4 Position)
{
	ScopeLensState Lens;
	Lens.ReticleUV = LensUV;
	Lens.Transmission = 1.0f;

	[branch]
	if (ScopeOptics.z >= 0.0f)
	{
		float2 Local = LensUV - 0.5f;
		float3 Projected = float3(Local, 1.0f) * Position.w;
		float3 Dx = ddx_fine(Projected);
		float3 Dy = ddy_fine(Projected);
		float2 NdcToPixels = scaled_screen_res.xy * float2(0.5f, -0.5f);
		float2 ToEye = scaled_screen_res.xy * 0.5f + m_taa_jitter.xy * NdcToPixels - Position.xy;
		float3 Eye = Projected + Dx * ToEye.x + Dy * ToEye.y;
		float2 EyeOffset = Eye.xy / max(Eye.z, EPS_S);
		float2 Shift = ScopeOptics.xy * NdcToPixels;
		float3 Focus = Eye + Dx * Shift.x + Dy * Shift.y;
		float2 ReticleOffset = Focus.xy / max(Focus.z, EPS_S);
		float Rim = smoothstep(0.22f, 0.49f, length(Local));
		float Travel = min(1.0f, 0.1f / max(length(ReticleOffset), EPS_S));
		Lens.ReticleUV -= ReticleOffset * (Travel * ScopeOptics.w * (1.0f - Rim));

		float Coverage = smoothstep(0.0f, 0.03f, length(EyeOffset));
		float Occlusion = smoothstep(0.45f, 0.53f, length(Local - 2.0f * EyeOffset));
		Lens.Transmission = 1.0f - ScopeOptics.z * Coverage * Occlusion;
	}
	return Lens;
}

float4 SampleScopeReticle(float2 LensUV, float2 ReticleUV)
{
	return s_base.SampleGrad(smp_base, ReticleUV, ddx(LensUV), ddy(LensUV));
}

float4 SampleScopeReticlePair(float2 LensUV, float2 ReticleUV, float Blend)
{
	float2 Scale = float2(0.5f, 1.0f);
	float2 AtlasUV = ReticleUV * Scale;
	float2 Dx = ddx(LensUV) * Scale;
	float2 Dy = ddy(LensUV) * Scale;
	float4 First = s_base.SampleGrad(smp_base, AtlasUV, Dx, Dy);
	float4 Second = s_base.SampleGrad(smp_base, AtlasUV + float2(0.5f, 0.0f), Dx, Dy);
	return lerp(First, Second, Blend);
}

#endif
