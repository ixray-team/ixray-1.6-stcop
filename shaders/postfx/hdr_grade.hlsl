#include "common\fixed_cb.hlsli"
#include "postfx\hdr_color.hlsli"

Texture3D<float4> Look0 : register(t0);
Texture3D<float4> Look1 : register(t1);
Texture3D<float4> Look2 : register(t2);
Texture3D<float4> Look3 : register(t3);
Texture2D<float4> Bands : register(t4);
SamplerState smp_rtlinear : register(s1);
RWTexture3D<float4> Grade : register(u0);

float3 Factor(float4 P)
{
	return max(.0001, P.rgb * P.w);
}

float3 BandWeights(float Y, float3 Range)
{
	float A = smoothstep(0, Range.x, Y);
	float B = smoothstep(Range.y, Range.z, Y);
	return float3(1 - A, saturate(A - B), B);
}

float3 LinearBand(float3 RGB, float Y, uint I)
{
	float3 Offset = Bands[uint2(I, 0)].rgb + Bands[uint2(I, 0)].w;
	float3 Gamma = Factor(Bands[uint2(I + 1, 0)]);
	float3 Gain = max(0, Bands[uint2(I + 2, 0)].rgb * Bands[uint2(I + 2, 0)].w);
	float3 Sat = Bands[uint2(I + 3, 0)].rgb * Bands[uint2(I + 3, 0)].w;
	float3 Contrast = Factor(Bands[uint2(I + 4, 0)]);
	float Pivot = max(.0001, Bands[uint2(I + 5, 0)].x);
	float3 C = max(0, lerp(Y.xxx, RGB, Sat));
	C = Pivot * pow(C / Pivot, Contrast);
	return Gain * pow(max(0, C + Offset), 1 / Gamma);
}

float3 LogBands(float3 RGB)
{
	float Y = GradeY(RGB);
	float3 Range = HdrRanges[1].xyz;
	Range.xy += float2(.33, -.33) * max(0, Range.y - Range.x);
	float3 W = BandWeights(EncodeHdr(Y.xxx).x, Range);
	W /= max(1e-6, W.x + W.y + W.z);
	float3 Offset = 0, LogGamma = 0, EV = 0, Sat = 0, Contrast = 0;
	float Pivot = 0;
	[unroll]
	for (uint J = 0; J < 3; ++J)
	{
		uint I = 18 + 6 * J;
		Offset += W[J] * (Bands[uint2(I, 0)].rgb + Bands[uint2(I, 0)].w);
		LogGamma += W[J] * log2(Factor(Bands[uint2(I + 1, 0)]));
		EV += W[J] * (Bands[uint2(I + 2, 0)].rgb + Bands[uint2(I + 2, 0)].w);
		Sat += W[J] * Bands[uint2(I + 3, 0)].rgb * Bands[uint2(I + 3, 0)].w;
		Contrast += W[J] * Factor(Bands[uint2(I + 4, 0)]);
		Pivot += W[J] * max(.0001, Bands[uint2(I + 5, 0)].x);
	}
	float3 C = (max(0, lerp(Y.xxx, RGB, Sat)) + Offset) * exp2(EV);
	float3 Code = Pivot * pow(max(0, EncodeHdr(C) / Pivot), Contrast);
	return DecodeHdr(pow(Code, exp2(-LogGamma)));
}

[numthreads(4, 4, 4)]
void cs_main(uint3 Id : SV_DispatchThreadID)
{
	if (any(Id >= 33))
	{
		return;
	}
	float3 RGB = DecodeHdr(float3(Id) / 32);
	if (HdrLayers.x > 0)
	{
		float Y = GradeY(RGB);
		float3 W = BandWeights(Y, HdrRanges[0].xyz);
		RGB = W.x * LinearBand(RGB, Y, 0) + W.y * LinearBand(RGB, Y, 6) + W.z * LinearBand(RGB, Y, 12);
	}
	if (HdrLayers.y > 0)
	{
		RGB = LogBands(RGB);
	}
	float3 UVW = Center33(EncodeHdr(RGB));
	float3 Mixed = HdrLayers.z * RGB;
	Mixed += HdrWeights.x * DecodeHdr(Look0.SampleLevel(smp_rtlinear, UVW, 0).rgb);
	Mixed += HdrWeights.y * DecodeHdr(Look1.SampleLevel(smp_rtlinear, UVW, 0).rgb);
	Mixed += HdrWeights.z * DecodeHdr(Look2.SampleLevel(smp_rtlinear, UVW, 0).rgb);
	Mixed += HdrWeights.w * DecodeHdr(Look3.SampleLevel(smp_rtlinear, UVW, 0).rgb);
	Grade[Id] = float4(saturate(EncodeHdr(Mixed)), 1);
}
