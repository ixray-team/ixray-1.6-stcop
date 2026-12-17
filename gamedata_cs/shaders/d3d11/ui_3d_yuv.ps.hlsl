#include "common.hlsli"

// Pixel: Theora frames are stored as packed YUV (Y in B, U in G, V in R).
float4 main(p_TL I) : SV_Target
{
	float3 YUV = s_base.Sample(smp_base, I.Tex0).xyz;

	float Y = YUV.z;
	float U = YUV.y;
	float V = YUV.x;

	float c = 1.16406f;
	float3 _Y = float3(c, c, c) * Y;
	float3 _U = float3(0.0f, -0.390625f, 2.01562f) * U;
	float3 _V = float3(1.59765f, -0.8125f, 0.0f) * V;
	float3 _S = float3(-0.86961f, 0.53076f, -1.0786f);

	return float4(_Y + _U + _V + _S, 1.0f) * I.Color;
}
