#include "common.hlsli"
#include "scope_ui.hlsli"

float4 main(PSInputFullscreen I) : SV_Target
{
	float Visibility = SampleScopeLensMask(I.texcoord.xy).y;
	float4 UI = SampleScopeUI(I.hpos.xy);
	float Coverage = saturate(UI.w) * saturate(Visibility * ScopeUICoverageSharpness);
	float Exposure = max(s_tonemap.Load(int3(0, 0, 0)).x, EPS_S);
	return float4(detonemap(saturate(UI.xyz)) / Exposure * Visibility, Coverage);
}
