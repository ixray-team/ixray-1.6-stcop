// Cached SDR 64^3 profile. Column vectors, scene-linear Rec.709 in, display code out.
#include "common\fixed_cb.hlsli"
RWTexture3D<float4> Display : register(u0);

// Shared with the grading bake, dispatched separately.
#define ToneDisplay HdrRanges[0] // transfer power, surround, black, white
#define ToneEffects HdrRanges[1] // glow, red modifier, gamut compression, luminance mix
#define ToneCurve HdrWeights // rendering saturation, output saturation, middle input, high slope

static const float3x3 Rec709ToXYZ = float3x3(
	.4123909,.3575843,.18048084, .21263906,.71516860,.072192334,
	.01933082,.11919472,.95053232);
static const float3x3 XYZToRec709 = float3x3(
	3.24096942,-1.53738296,-.498610765, -.969243884,1.87596786,.0415551,
	.05563002,-.20397684,1.05697131);
static const float3x3 D65ToD60 = float3x3(
	1.01303,.00610531,-.014971, .00769823,.998165,-.00503203,
	-.00284131,.00468516,.924507);
static const float3x3 D60ToD65 = float3x3(
	.987224,-.00611327,.0159533, -.00759836,1.00186,.00533002,
	.00307257,-.00509595,1.08168);
static const float3x3 XYZToAP0 = float3x3(
	1.049811,0,-.00009748, -.495903,1.373313,.09824003, 4e-8,0,.991252124);
static const float3x3 AP0ToAP1 = float3x3(
	1.45143950,-.236510813,-.214928553, -.07655388,1.17623007,-.09967594,
	.00831613,-.00603245,.997716248);
static const float3x3 AP1ToAP0 = float3x3(
	.695452154,.140678689,.163869053, .044794612,.859670937,.095534317,
	-.00552587,.00402521,1.001500726);
static const float3x3 AP1ToXYZ = float3x3(
	.662454128,.134004205,.156187683, .272228718,.674081683,.053689521,
	-.00557466,.00406073,1.01033902);
static const float3x3 XYZToAP1 = float3x3(
	1.641024,-.324803352,-.236424714, -.6636631,1.61533189,.01675635,
	.01172191,-.00828444,.988394916);

static const float Rendering[10] = {
	-4, -4, -3.15737653, -.485249996, 1.84773242,
	-.718548238, 2.08103061, 3.66812420, 4, 4
};
static const float Output[18] = {
	-1.69896996, -1.69896996, -1.4779, -1.2291, -.8648, -.448, .00518, .45110804, .91137445,
	.51543868, .84704375, 1.1358, 1.3802, 1.5197, 1.5985, 1.6467, 1.67460918, 1.68787336
};

float Spline(float3 P, float T)
{
	float2 Ends = 0.5 * (P.xy + P.yz);
	float LogValue = lerp(lerp(Ends.x, P.y, T), lerp(P.y, Ends.y, T), T);
	return exp2(3.321928095 * LogValue);
}

float RenderChannel(float X)
{
	float V = log2(X > 0 ? X : 6.103515625e-5);
	bool Low = V * .301029996 < -.744727492;
	float U = clamp(Low ? V * .199999988 + 3.49478626 : V * .166666657 + .412321836, 0, 3);
	uint Span = min(2u, (uint)U);
	uint K = Span + (Low ? 0u : 5u);
	return Spline(float3(Rendering[K], Rendering[K+1], Rendering[K+2]), U - Span);
}

float DisplayChannel(float X)
{
	const float Low = .002879895968, High = 1005.719116;
	float Mid = ToneCurve.z;
	if (X <= Low)
	{
		return .02;
	}
	if (X >= High)
	{
		return 48 * pow(X / High, ToneCurve.w);
	}
	float A = X < Mid ? Low : Mid;
	float B = X < Mid ? Mid : High;
	float U = clamp(7 * log2(X / A) / log2(B / A), 0, 7);
	uint Span = min(6u, (uint)U);
	uint K = Span + (X < Mid ? 0u : 9u);
	return Spline(float3(Output[K], Output[K+1], Output[K+2]), U - Span);
}

float3 CompressGamut(float3 C)
{
	const float3 Threshold = float3(.814453125, .8017578125, .8798828125);
	const float3 Width = float3(1.146484375, 1.263671875, 1.3095703125) - Threshold;
	const float Power = 1.197265625;
	float3 Scale = Width / pow(pow(Width / (1 - Threshold), Power) - 1, 1 / Power);
	float Peak = max(C.r, max(C.g, C.b));
	float3 Distance = (Peak - C) / max(abs(Peak), 1e-12);
	float3 Excess = max(Distance - Threshold, 0);
	return Peak - abs(Peak) * (min(Distance, Threshold) + Excess / pow(1 + pow(Excess / Scale, Power), 1 / Power));
}

float3 GlowRed(float3 C)
{
	float Hi = max(C.r, max(C.g, C.b));
	float Lo = min(C.r, min(C.g, C.b));
	float Sat = (max(Hi, 1e-10) - max(Lo, 1e-10)) / max(.01, Hi);
	float Chroma = sqrt(max(0, dot(C, C - C.yzx)));
	float Yc = (C.r + C.g + C.b + 1.75 * Chroma) / 3;
	float W = saturate(1 - 2.5 * abs(Sat - .4));
	C *= 1 + ToneEffects.x * .025 * (1 + sign(Sat - .4) * (1 - W * W)) * saturate(.08 / max(Yc, 1e-12) - .5);

	float X = 2 * C.r - C.g - C.b;
	float Y = 1.732050808 * abs(C.g - C.b);
	float T = X > 0 ? min(2, degrees(atan(Y / max(X, 1e-12))) / 33.75) : 2;
	float Window = T < 1 ? 2.0 / 3 - T * T * (1 - .5 * T) : pow(max(0, 2 - T), 3) / 6;
	C.r += ToneEffects.y * .27 * Sat * (.03 - C.r) * Window;
	return max(0, C);
}

[numthreads(4, 4, 4)]
void cs_main(uint3 Id : SV_DispatchThreadID)
{
	float3 Scene = .18 * exp2(14 * (float3(Id) / 63 - .41837731)) - .00310495216;
	float3 AP0 = mul(XYZToAP0, mul(D65ToD60, mul(Rec709ToXYZ, Scene)));
	float3 AP1 = mul(AP0ToAP1, AP0);
	AP1 = lerp(AP1, CompressGamut(AP1), ToneEffects.z);
	AP0 = GlowRed(mul(AP1ToAP0, AP1));
	AP1 = clamp(mul(AP0ToAP1, AP0), 0, 65504);
	AP1 = lerp(dot(AP1, AP1ToXYZ[1]).xxx, AP1, ToneCurve.x);
	float3 Rendered = float3(RenderChannel(AP1.r), RenderChannel(AP1.g), RenderChannel(AP1.b));
	AP1 = mul(AP0ToAP1, mul(AP1ToAP0, Rendered));
	float3 Light = float3(DisplayChannel(AP1.r), DisplayChannel(AP1.g), DisplayChannel(AP1.b));
	if (ToneEffects.w > 0)
	{
		float Y = dot(AP1, AP1ToXYZ[1]);
		float3 ByLuma = Y > 0 ? AP1 * (DisplayChannel(Y) / Y) : 0;
		Light = lerp(Light, ByLuma, ToneEffects.w);
	}
	float3 XYZ = mul(AP1ToXYZ, max(0, Light - ToneDisplay.z) / (ToneDisplay.w - ToneDisplay.z));
	// Change Y keeping chromaticity fixed.
	XYZ *= pow(max(XYZ.y, 1e-10), ToneDisplay.y - 1);
	AP1 = mul(XYZToAP1, XYZ);
	AP1 = lerp(dot(AP1, AP1ToXYZ[1]).xxx, AP1, ToneCurve.y);
	float3 RGB = mul(XYZToRec709, mul(D60ToD65, mul(AP1ToXYZ, AP1)));
	Display[Id] = float4(pow(saturate(RGB), 1.0 / ToneDisplay.x), 1);
}
