#include "postfx\hdr_common.hlsli"

Texture3D<float2> s_hdr_grid : register(t52);
Texture2D<float> s_hdr_broad : register(t53);
Texture2D<float4> s_hdr_stats : register(t54);

float LocalGain(float3 Color, float2 Pixel, float ExposureEV)
{
	float2 Limits = log2(s_hdr_stats[uint2(4, 0)].yz + 1e-8);
	float LogY = log2(HdrY(Color) + 1e-8);
	float Z = saturate((LogY - Limits.x) / max(1e-6, Limits.y - Limits.x));
	float2 GridUV = min(Pixel / 64, ceil(HdrSize.xy / 64) - .5) * HdrGrid.xy;
	float2 Pair = s_hdr_grid.SampleLevel(smp_rtlinear, float3(GridUV, (31 * Z + .5) / 32), 0);
	float2 BroadUV = min(Pixel / 8, HdrSize.zw - .5) * HdrGrid.zw;
	float Broad = s_hdr_broad.SampleLevel(smp_rtlinear, BroadUV, 0);
	// hdr_grid stores both moments at half scale.
	const float MinWeight = .5 * .001;
	float Bilateral = Pair.y < MinWeight ? Broad : Pair.x / max(MinWeight, Pair.y);
	float BaseLog = lerp(Bilateral, Broad, HdrLocal.w);
	float Detail = LogY - BaseLog;
	float BaseRelative = BaseLog + ExposureEV - log2(HdrExposure.x);
	float Slope = BaseRelative > 0 ? HdrLocal.y : HdrLocal.x;
	// Subtract the unmodified signal in stops before applying the gain to linear RGB.
	return exp2((Slope - 1) * BaseRelative + (HdrLocal.z - 1) * Detail);
}
