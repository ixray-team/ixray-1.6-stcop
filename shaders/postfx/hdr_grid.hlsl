#include "postfx\hdr_common.hlsli"
Texture2D<float4> Scene : register(t0);
Texture2D<float4> Stats : register(t1);
Texture2D<float3> Bloom : register(t2);
SamplerState smp_rtlinear : register(s1);
RWTexture3D<float2> Grid : register(u0);
RWTexture2D<float> Broad : register(u1);

// Each lane owns the 32 bins of one 8x8 footprint. No floating point atomics.
groupshared float2 Bins[32 * 64];

[numthreads(8, 8, 1)]
void cs_main(uint3 Group : SV_GroupID, uint3 Id : SV_DispatchThreadID, uint Lane : SV_GroupIndex)
{
	[unroll]
	for (uint Slice = 0; Slice < 32; ++Slice)
	{
		Bins[Slice * 64 + Lane] = 0;
	}
	float2 Range = log2(Stats[uint2(4, 0)].yz + 1e-8);
	float Span = max(Range.y - Range.x, 1e-6);
	float3 Rows = Stats[uint2(2, 0)].xyz;
	float3 Columns = Stats[uint2(3, 0)].xyz;
	uint2 First = Id.xy * 8;
	uint2 Last = min(First + 8, uint2(HdrSize.xy));
	float Sum = 0;
	[loop]
	for (uint Y = First.y; Y < Last.y; ++Y)
	{
		[loop]
		for (uint X = First.x; X < Last.x; ++X)
		{
			uint2 P = uint2(X, Y);
			float3 RGB = Scene[P].rgb;
			if (HdrCamera.w > 0)
			{
				RGB *= HdrFieldGain((P + .5) / HdrSize.xy, Rows, Columns);
			}
			if (HdrRender.w > 0)
			{
				float2 UV = (P + .5) * HdrBloom.xy;
				RGB += Bloom.SampleLevel(smp_rtlinear, min(UV, HdrBloom.zw), 0) * HdrRender.w;
			}
			float L = HdrY(HdrSafe(RGB));
			Sum += L;
			float LogY = clamp(log2(L + 1e-8), Range.x, Range.y);
			float Z = 31 * saturate((LogY - Range.x) / Span);
			uint Lo = (uint)Z;
			// A half tile sum can overflow FP16 at black. Scale both moments equally.
			float2 Pair = float2(LogY, 1) * .5;
			Bins[Lo * 64 + Lane] += Pair * (1 - frac(Z));
			Bins[min(31u, Lo + 1) * 64 + Lane] += Pair * frac(Z);
		}
	}
	if (all(First < Last))
	{
		uint2 Size = Last - First;
		Broad[Id.xy] = log2(Sum / (Size.x * Size.y) + 1e-8);
	}
	GroupMemoryBarrierWithGroupSync();
	if (Lane < 32)
	{
		float2 Total = 0;
		[loop]
		for (uint J = 0; J < 64; ++J)
		{
			Total += Bins[Lane * 64 + J];
		}
		Grid[uint3(Group.xy, Lane)] = Total;
	}
}
