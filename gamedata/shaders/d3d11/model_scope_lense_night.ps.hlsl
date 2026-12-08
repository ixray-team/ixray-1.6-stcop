#include "common.hlsli"
#include "scope_lens.hlsli"
#include "pnv.hlsli"

float ScopePostprocessActive;


struct v2p
{
    float2 tc0: TEXCOORD0;
    float3 tc1: TEXCOORD1;
    float4 c0: COLOR0;
};

ScopeLensOutput main(v2p I, float4 pos2d : SV_POSITION)
{
	ScopeLensOutput O = (ScopeLensOutput)0;
    if (m_hud_params.y * m_hud_params.a < 0.0001f)
	{
		return O;
	}
	
	ScopeLensState Lens = EvaluateScopeLens(I.tc0, pos2d);
	float4 t_base = SampleScopeReticle(I.tc0, Lens.ReticleUV);
	t_base.xyz = detonemap(t_base.xyz);
	
    float4 t_vp2 = SampleScopeScene(I.tc0, pos2d.xy);
	
	// A configured PPE profile has already processed the snapshot, as in a 2D scope.
	// Apply the material NVG only for scopes without an active PPE effect.
	[branch]
	if (ScopePostprocessActive < 0.5f && m_zoom_deviation.z > 0.0f)
	{
		t_vp2.xyz = LinearToGamma(t_vp2.xyz) * 3.5f; t_vp2.xyz /= t_vp2.xyz + 1.0f;
		t_vp2.xyz = calc_night_vision_effect(I.tc0, t_vp2, float3(1.0, 2.0, 1.0)).xyz;
		t_vp2.xyz = GammaToLinear(t_vp2.xyz);
	}
	
	float alpha = m_hud_params.y * m_hud_params.a;
	float Visibility = saturate(alpha * 2.0f - 1.0f);
	t_vp2 *= Visibility;

    float3 final = lerp(t_vp2.xyz, t_base.xyz, t_base.a);
	O.Color = float4(final.xyz, saturate(alpha * 2.0f));
	WriteScopeLensData(O, pos2d.xy, Visibility * (1.0f - t_base.a), 0.0f, Lens.Transmission);
	return O;
}

