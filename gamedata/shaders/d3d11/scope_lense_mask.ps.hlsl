#include "common.hlsli"
uniform float4 m_hud_params;

float main(in PSInputFullscreen I) : SV_Depth
{
	float Depth = s_position.Load(int3(I.hpos.xy, 0)).x;
	float Alpha = m_hud_params.y * m_hud_params.w;
#ifdef IXR_REVERSED_Z
	// The mask uses the same HUD viewport as the geometry it compares against.
	float Point = I.hpos.z;
#else
	float Point = HudViewportDepth(I.hpos.z);
#endif
	
#ifdef USE_LENSE_LERP
	I.texcoord.x *= 0.5f;
#endif
	
    float4 t_base = s_base.Sample(smp_base, I.texcoord.xy);
	
	if (SceneCloser(Point, Depth) && Alpha >= 0.5f && t_base.w < 1.0f)
	{
		return SceneFarDepth;
	}
	
	return Depth;
}