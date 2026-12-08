#include "common.hlsli"
#include "scope_optics.hlsli"

struct ScopeMaskOutput
{
	float Depth : SV_Depth;
	float DofMask : SV_Target0;
};

ScopeMaskOutput main(in PSInputFullscreen I)
{
	float Depth = s_position.Load(int3(I.hpos.xy, 0)).x;
	float Alpha = m_hud_params.y * m_hud_params.w;
	float Point = I.hpos.z * 0.02f;
	
	ScopeLensState Lens = EvaluateScopeLens(I.texcoord, I.hpos);
#ifdef USE_LENSE_LERP
	float4 t_base = SampleScopeReticlePair(I.texcoord, Lens.ReticleUV, ScopeOptics.z < 0.0f ? 0.0f : m_zoom_deviation.z);
#else
	float4 t_base = SampleScopeReticle(I.texcoord, Lens.ReticleUV);
#endif
	
	ScopeMaskOutput Result;
	Result.Depth = Depth;
	Result.DofMask = 0.0f;
	if(Depth > Point && Alpha >= 0.5f && t_base.w < 1.0f)
	{
		Result.Depth = 1.0f;
		Result.DofMask = 1.0f;
	}
	
	return Result;
}
