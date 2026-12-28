#include "common\post_cb.hlsli"
#include "postfx\hdr_local.hlsli"
#include "postfx\hdr_color.hlsli"

Texture3D<float4> s_hdr_display : register(t50);
Texture2D<float4> s_hdr_eye : register(t51);
Texture3D<float4> s_hdr_procedural : register(t55);
Texture3D<float4> s_hdr_grade : register(t56);
Texture3D<float4> s_hdr_masked : register(t60);
Texture2D<float4> s_hdr_mask : register(t61);

float DepthBlend(float Depth, float4 Range)
{
	float2 F = saturate((Depth - Range.xz) / max(.0001, Range.yw - Range.xz));
	return F.x * (1 - F.y);
}

float3 ApplyCamera(float3 Color, float2 Pixel, float2 UV)
{
	Color = HdrSafe(Color);
	float ExposureEV = HdrCamera.y;
	float Gain = exp2(ExposureEV);
	[branch]
	if (HdrCamera.x == 2)
	{
		float2 Eye = s_hdr_eye[uint2(0, 0)].xy;
		ExposureEV = Eye.y + bloom_params.w;
		Gain = Eye.x * exp2(bloom_params.w);
	}
	[branch]
	if (HdrCamera.z > 0)
	{
		Color *= LocalGain(Color, Pixel, ExposureEV);
	}
	Color *= Gain;
	[branch]
	if (HdrCamera.x == 1)
	{
		float3 Fixed = EncodeHdr(Color);
		return s_hdr_display.SampleLevel(smp_rtlinear, (63 * saturate(Fixed) + .5) / 64, 0).rgb;
	}

	float3 Code = EncodeHdr(Color);
	[branch]
	if (HdrLooks.x > 0)
	{
		Code = s_hdr_procedural.SampleLevel(smp_rtlinear, Center33(Code), 0).rgb;
		Color = DecodeHdr(Code);
	}
	[branch]
	if (HdrWhite.x > 0)
	{
		float3x3 Balance = float3x3(s_hdr_eye[uint2(3, 0)].rgb, s_hdr_eye[uint2(4, 0)].rgb, s_hdr_eye[uint2(5, 0)].rgb);
		Code = EncodeHdr(max(0, mul(Balance, Color)));
	}
	[branch]
	if (HdrLooks.y + HdrLooks.z > 0)
	{
		float D = s_position.SampleLevel(smp_nofilter, UV, 0).x;
		float Depth = D >= 1 ? 1e5 : GbufferGetViewZ(D);
		if (HdrLooks.y > 0)
		{
			float3 Graded = s_hdr_grade.SampleLevel(smp_rtlinear, Center33(Code), 0).rgb;
			Code = lerp(Code, Graded, DepthBlend(Depth, HdrDepth[0]));
		}
		if (HdrLooks.z > 0)
		{
			float Mask = GradeY(s_hdr_mask.SampleLevel(smp_rtlinear, UV / view_uv.xy, 0).rgb);
			float3 Local = s_hdr_masked.SampleLevel(smp_rtlinear, Center33(Code), 0).rgb;
			Code = lerp(Code, Local, saturate(Mask) * DepthBlend(Depth, HdrDepth[1]));
		}
	}
	return s_hdr_display.SampleLevel(smp_rtlinear, (63 * saturate(Code) + .5) / 64, 0).rgb;
}
