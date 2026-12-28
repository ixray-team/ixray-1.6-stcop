#include "postfx\hdr_common.hlsli"

Texture2D<float> Source : register(t0);
RWTexture2D<float> Blurred : register(u0);
SamplerState smp_rtlinear : register(s1);

// Bilinear pairs of the symmetric 29-tap filter.
static const float2 Kernel[8] = {
	float2(.66191065, .12218050), float2(2.47336674, .14404778),
	float2(4.45216131, .10720532), float2(6.43112850, .06739248),
	float2(8.41033936, .03578349), float2(10.38986683, .01604798),
	float2(12.36977768, .00607871), float2(14, .001263752)
};

[numthreads(8, 8, 1)]
void cs_main(uint3 Id : SV_DispatchThreadID)
{
	if (any(Id.xy >= uint2(HdrSize.zw)))
	{
		return;
	}
	float2 Center = Id.xy + .5;
	float2 Last = HdrSize.zw - .5;
	float Sum = 0;
	[unroll]
	for (uint I = 0; I < 8; ++I)
	{
		float2 D = HdrLocal.xy * Kernel[I].x;
		Sum += Kernel[I].y * (Source.SampleLevel(smp_rtlinear, min(Center + D, Last) * HdrLocal.zw, 0)
			+ Source.SampleLevel(smp_rtlinear, max(Center - D, .5) * HdrLocal.zw, 0));
	}
	Blurred[Id.xy] = Sum;
}
