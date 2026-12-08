#include "common.hlsli"

Texture2D s_scope_source;

float4 main(PSInputFullscreen I) : SV_Target
{
	return float4(s_scope_source.SampleLevel(smp_rtlinear, I.texcoord.xy, 0).xyz, 1.0f);
}
