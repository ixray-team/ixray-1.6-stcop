#include "postfx\hdr_common.hlsli"

Texture2D<float4> Field : register(t0);
Texture2D<float> Distance : register(t1);
Texture2D<float4> Previous : register(t2);
RWTexture2D<float4> Stats : register(u0);

groupshared float4 Levels[256], White[256];
groupshared float3 Rows[256], Columns[256];

float3 Band(uint P, uint Size, float Value)
{
	return P * 3 < Size ? float3(Value, 0, 0) : P * 3 < 2 * Size ? float3(0, Value, 0) : float3(0, 0, Value);
}

float3 Deviation(float3 Sum, float4 Frame)
{
	float3 Values = Sum * (3 / max(Frame.w, 1));
	float3 Relative = (Values - Frame.x) / (max(Values.x, max(Values.y, Values.z)) + 1e-6);
	float Contrast = abs(min(Relative.x, min(Relative.y, Relative.z))) + abs(max(Relative.x, max(Relative.y, Relative.z)));
	return Relative * lerp(2, -.5, saturate(Contrast));
}

// A strided reduction over the whole field, including incomplete tiles.
[numthreads(256, 1, 1)]
void cs_main(uint I : SV_GroupIndex)
{
	uint2 Size = uint2(HdrSize.zw);
	float4 L = float4(0, 65504, 0, 0);
	float4 W = 0;
	float3 R = 0;
	float3 C = 0;
	[loop]
	for (uint J = I; J < Size.x * Size.y; J += 256)
	{
		uint2 P = uint2(J % Size.x, J / Size.x);
		if (Distance[P] >= 0)
		{
			float4 Sample = Field[P];
			float Y = max(1e-6, Sample.a);
			L = float4(L.x + Y, min(Y, L.y), max(Y, L.z), L.w + 1);
			W += float4(Sample.rgb, 1) * HdrY(Sample.rgb);
			R += Band(P.y, Size.y, Y);
			C += Band(P.x, Size.x, Y);
		}
	}
	Levels[I] = L;
	White[I] = W;
	Rows[I] = R;
	Columns[I] = C;
	GroupMemoryBarrierWithGroupSync();
	[unroll]
	for (uint Step = 128; Step > 0; Step >>= 1)
	{
		if (I < Step)
		{
			float4 B = Levels[I + Step];
			Levels[I].xw += B.xw;
			Levels[I].y = min(Levels[I].y, B.y);
			Levels[I].z = max(Levels[I].z, B.z);
			White[I] += White[I + Step];
			Rows[I] += Rows[I + Step];
			Columns[I] += Columns[I + Step];
		}
		GroupMemoryBarrierWithGroupSync();
	}
	if (I == 0)
	{
		float4 Frame = Levels[0];
		Frame.x /= max(1, Frame.w);
		if (Frame.w == 0)
		{
			Frame.xyz = HdrExposure.xxx;
		}
		float3 Range = Frame.xyz;
		float3 Row = Deviation(Rows[0], Frame);
		float3 Col = Deviation(Columns[0], Frame);
		if (HdrTime.y > 0)
		{
			Range = lerp(Previous[uint2(4, 0)].xyz, Range, 1 - exp(-3.15 * HdrTime.x));
			Row = lerp(Previous[uint2(2, 0)].xyz, Row, 1 - exp(-.3 * HdrTime.x));
			Col = lerp(Previous[uint2(3, 0)].xyz, Col, 1 - exp(-.3 * HdrTime.x));
		}
		Stats[uint2(0, 0)] = Frame;
		Stats[uint2(1, 0)] = float4(White[0].rgb / max(1e-8, White[0].a), White[0].a);
		Stats[uint2(2, 0)] = float4(Row, 0);
		Stats[uint2(3, 0)] = float4(Col, 0);
		Stats[uint2(4, 0)] = float4(Range, Frame.w);
	}
}
