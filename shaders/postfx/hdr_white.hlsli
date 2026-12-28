// The color meter and its Bradford transform run once per frame in hdr_eye.
static const float3x3 WhiteXYZ = float3x3(
	.4124564, .3575761, .1804375, .2126729, .7151522, .0721750, .0193339, .1191920, .9503041);
static const float3x3 WhiteRGB = float3x3(
	3.240455, -1.537139, -.4985316, -.9692664, 1.876011, .04155608, .05564342, -.2040258, 1.057225);
static const float3x3 Bradford = float3x3(
	.8951, .2664, -.1614, -.7502, 1.7135, .0367, .0389, -.0685, 1.0296);
static const float3x3 InverseBradford = float3x3(
	.9869929, -.1470543, .1599627, .4323053, .5183603, .0492912, -.0085287, .0400428, .9684867);

float2 EstimateWhite(float3 RGB)
{
	float3 XYZ = mul(WhiteXYZ, RGB);
	float2 XY = XYZ.xy / max(1e-8, XYZ.x + XYZ.y + XYZ.z);
	float Denom = .1858 - XY.y;
	float N = (XY.x - .332) / (abs(Denom) < 1e-6 ? 1e-6 : Denom);
	float T = 5514.31 + N * (6861 + N * (3601 + 437 * N));
	float2 D = float2(4, 9) * XY / (3 - 2 * XY.x + 12 * XY.y) - float2(.292, .24);
	float R = max(length(D), 1e-6);
	float A = acos(clamp(D.x / R, -1, 1));
	float Tint = R + .471106 + A * (-1.92586505 + A * (2.42437863 + A * (-1.53174031 +
		A * (.517972171 + A * (-.089394398 + .00616793 * A)))));
	return float2(log(clamp(T, 2500, 40000)), clamp(Tint, -1, 1));
}

float2 Chromaticity(float2 UV)
{
	return UV * float2(3, 2) / (4 + 2 * UV.x - 8 * UV.y);
}

float3 ConeWhite(float T, float Tint)
{
	const float2 A = float2(.860117733, .317398727);
	const float2 B = float2(.000154118257, 4.22806261e-5);
	const float2 C = float2(1.28641219e-7, 4.20481676e-8);
	const float2 D = float2(.0008424202, -2.897418e-5);
	const float2 E = float2(7.08145137e-7, 1.61456057e-7);
	float2 Num = A + T * (B + T * C);
	float2 Den = 1 + T * (D + T * E);
	float2 Tangent = ((B + 2 * T * C) * Den - Num * (D + 2 * T * E)) / (Den * Den);
	float2 UV = Num / Den;
	float2 XY = Chromaticity(UV);
	if (T >= 4000)
	{
		float R = .999443948 / T;
		float X = T * 1.00055635 > 7000 ? .23704 + R * (247.48 + R * (1901800 - 2006400000.0 * R))
			: .244063 + R * (99.11 + R * (2967800 - 4607000000.0 * R));
		XY = float2(X, 2.87 * X - .275 - 3 * X * X);
	}
	XY += Chromaticity(UV + .05 * Tint * normalize(float2(Tangent.y, -Tangent.x))) - Chromaticity(UV);
	return max(1e-5, mul(Bradford, float3(XY, 1 - XY.x - XY.y) / max(1e-6, XY.y)));
}

void StoreBalance(float4 Meter)
{
	float2 Track = Meter.w > 1e-6 ? EstimateWhite(Meter.rgb) : float2(log(6500.0), 0);
	if (HdrTime.y > 0)
	{
		float2 Old = Previous[uint2(2, 0)].xy;
		float Rate = .15 * HdrTime.x;
		Track = Meter.w > 1e-6 ? Old + clamp(Track - Old, -Rate, Rate) : Old;
	}
	float Source = exp(Track.x);
	float Requested = lerp(1e6 / Source, 1e6 / 6500, HdrWhite.y) + HdrWhite.z;
	float Effective = clamp(Requested, 50, 666.6667);
	float Dest = 1e6 / Effective;
	float Power = (1 + saturate(abs(Requested - Effective) / 80)) * HdrWhite.x;
	float3 Ratio = ConeWhite(Dest, 0) / ConeWhite(Source, clamp(Track.y * HdrWhite.w, -1, 1));
	float3 LMS = pow(Ratio, Power);
	float3x3 Scale = float3x3(LMS.x, 0, 0, 0, LMS.y, 0, 0, 0, LMS.z);
	float3x3 M = mul(mul(WhiteRGB, InverseBradford), mul(Scale, mul(Bradford, WhiteXYZ)));
	Eye[uint2(2, 0)] = float4(Track, Source, Dest);
	Eye[uint2(3, 0)] = float4(M[0], 0);
	Eye[uint2(4, 0)] = float4(M[1], 0);
	Eye[uint2(5, 0)] = float4(M[2], 0);
}
