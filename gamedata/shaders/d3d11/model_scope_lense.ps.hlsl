#include "common.hlsli"

#include "scope_lens.hlsli"


struct v2p
{
    float2 tc0: TEXCOORD0;
    float3 tc1: TEXCOORD1;
    float4 c0: COLOR0;
};

float parralax_fade(in float2 tc, in float3 Point)
{
    // Get edge vectors of the pixel triangle
    float3 dp1 = ddx_fine(Point);
    float3 dp2 = ddy_fine(Point);
	
    float2 duv1 = ddx_fine(tc);
    float2 duv2 = ddy_fine(tc);
	
	float3 N = normalize(cross(dp1, dp2));

    // Solve the linear system
    float3 dp2perp = cross(dp2, N);
    float3 dp1perp = cross(N, dp1);
	
    float3 T = dp2perp * duv1.x + dp1perp * duv2.x;
    float3 B = dp2perp * duv1.y + dp1perp * duv2.y;
    float invmax = rsqrt(max(dot(T, T), dot(B, B)));

	T *= invmax;
    B *= invmax;
	
	float3x3 TBN = float3x3
	(
		T.x, B.x, N.x,
		T.y, B.y, N.y,
		T.z, B.z, N.z
	);
	
	float3 viewDir = mul(transpose(TBN),-Point);
 	viewDir = normalize(viewDir);
	
	tc.xy = tc.xy - viewDir.xy/viewDir.z * 1.0f;
	return smoothstep(0.5, 0.4, length(tc.xy - 0.5));
}

ScopeLensOutput main(v2p I, float4 pos2d : SV_POSITION)
{
	ScopeLensOutput O = (ScopeLensOutput)0;
    if (m_hud_params.y * m_hud_params.a < 0.0001f)
	{
		return O;
	}

	// Differentiate the interpolated position, avoiding quantization in the HUD depth range.
	ScopeLensState Lens = EvaluateScopeLens(I.tc0, pos2d);
	float Fade = ScopeOptics.z < 0.0f ? parralax_fade(I.tc0, I.tc1) : 1.0f;

	float4 t_base = SampleScopeReticle(I.tc0, Lens.ReticleUV);
	t_base.xyz = detonemap(t_base.xyz);
	
    float4 t_vp2 = SampleScopeScene(I.tc0, pos2d.xy);

	float alpha = m_hud_params.y * m_hud_params.a;
	float Visibility = saturate(alpha * 2.0f - 1.0f) * Fade;
	t_vp2 *= Visibility;
	
    float3 final = lerp(t_vp2.xyz, t_base.xyz, t_base.a);
	O.Color = float4(final.xyz, saturate(alpha * 2.0f));
	WriteScopeLensData(O, pos2d.xy, Visibility * (1.0f - t_base.a), 0.0f, Lens.Transmission);
	return O;
}

