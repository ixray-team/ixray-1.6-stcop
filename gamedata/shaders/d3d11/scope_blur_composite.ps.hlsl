#include "common.hlsli"
#include "scope_ui.hlsli"

Texture2D s_scope_blur;
uniform float4 scope_blur_params;

float4 main(PSInputFullscreen I) : SV_Target
{
	float Coverage = saturate(SampleScopeLensMask(I.texcoord.xy).z);
	float3 Blurred = s_scope_blur.SampleLevel(smp_rtlinear, I.texcoord.xy, 0).xyz;
	return float4(Blurred, scope_blur_params.x * (1.0f - Coverage));
}
