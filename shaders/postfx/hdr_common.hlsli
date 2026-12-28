#ifndef HDR_COMMON_HLSLI
#define HDR_COMMON_HLSLI
#include "common\fixed_cb.hlsli"

float HdrY(float3 RGB)
{
	return dot(RGB, float3(.2125, .7154, .0721));
}

float3 HdrSafe(float3 RGB)
{
	return all(isfinite(RGB)) ? clamp(RGB, 0, 65504) : 0;
}

float HdrAxis(float P, float3 Values)
{
	float A = lerp(Values.x, Values.y, saturate(2 * P));
	float B = lerp(Values.y, Values.z, saturate(2 * P - 1));
	return lerp(A, B, P);
}

// Symmetric unity baseline. The camera's position-dependent offsets are profile-specific.
float HdrFieldGain(float2 UV, float3 Rows, float3 Columns)
{
	float2 Offset = float2(HdrAxis(UV.x, Columns), HdrAxis(UV.y, Rows));
	float2 Gain = clamp(1 + HdrCamera.w * Offset, .5, 1.5);
	return Gain.x * Gain.y;
}

uint HdrWeight(float Z)
{
	float Weight = Z < 5 ? lerp(.8734, .1, smoothstep(3, 5, Z)) : lerp(.1, .01, smoothstep(5, 7.00001, Z));
	return (uint)(16384 * Weight);
}

uint2 HdrStart()
{
	return uint2(HdrSize.zw) / 4u;
}

uint2 HdrEnd()
{
	return uint2(HdrSize.zw) * 3u / 4u;
}

#endif
