#include "common.hlsli"

Texture2D s_scope_source;
uniform float4 scope_blur_step;

static const float GaussWeights[3] = { 0.2270270270f, 0.3162162162f, 0.0702702703f };
static const float GaussOffsets[3] = { 0.0f, 1.3846153846f, 3.2307692308f };

float4 main(PSInputFullscreen I) : SV_Target
{
	float3 Color = s_scope_source.SampleLevel(smp_rtlinear, I.texcoord.xy, 0).xyz * GaussWeights[0];

	[unroll]
	for (int Index = 1; Index < 3; ++Index)
	{
		float2 Offset = scope_blur_step.xy * GaussOffsets[Index];
		Color += s_scope_source.SampleLevel(smp_rtlinear, I.texcoord.xy + Offset, 0).xyz * GaussWeights[Index];
		Color += s_scope_source.SampleLevel(smp_rtlinear, I.texcoord.xy - Offset, 0).xyz * GaussWeights[Index];
	}

	return float4(Color, 1.0f);
}
