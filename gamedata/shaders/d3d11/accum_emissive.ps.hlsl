#include "common.hlsli"

uniform float4 ui_emissive_tint;
uniform float surface_emissive_scale;

float4 main(p_bumped_new I) : SV_Target
{
	float3 Color = s_base.Sample(smp_base, I.tcdh.xy).xyz * 4.0f;
    return float4(GammaToLinear(Color) * ui_emissive_tint.xyz * surface_emissive_scale, 1.0f);
}

