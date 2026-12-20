#include "common.hlsli"

float4 main(float4 Position : SV_POSITION, float2 UV : TEXCOORD0, float4 Color : COLOR0) : SV_TARGET
{
	float Depth = s_position.SampleLevel(smp_nofilter, Position.xy * screen_res.zw, 0).x;
	clip(Depth - Position.z + 0.00001);
	float4 Texel = s_base.Sample(smp_base, UV) * Color;
	return Texel;
}
