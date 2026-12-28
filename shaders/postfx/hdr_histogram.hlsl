#include "postfx\hdr_common.hlsli"
Texture2D<float4> Field : register(t0);
Texture2D<float> Distance : register(t1);
Texture2D<float4> Stats : register(t2);
RWTexture2D<uint2> Stripes : register(u0);
groupshared uint Counts[256], Weights[256];

[numthreads(16, 16, 1)]
void cs_main(uint3 Id : SV_DispatchThreadID, uint3 Group : SV_GroupID, uint I : SV_GroupIndex)
{
	Counts[I] = 0;
	Weights[I] = 0;
	GroupMemoryBarrierWithGroupSync();
	float2 Limits = Stats[uint2(0, 0)].yz;
	float Span = max(1e-8, log2(Limits.y / Limits.x));
	uint2 P = HdrStart() + Id.xy;
	if (P.x < HdrEnd().x)
	{
		[loop]
		for (; P.y < HdrEnd().y; P.y += 16)
		{
			float Z = Distance[P];
			if (Z >= 0)
			{
				float Y = max(1e-6, Field[P].a);
				uint Bin = (uint)(255 * saturate(log2(Y / Limits.x) / Span));
				InterlockedAdd(Counts[Bin], 1);
				InterlockedAdd(Weights[Bin], HdrWeight(Z));
			}
		}
	}
	GroupMemoryBarrierWithGroupSync();
	Stripes[uint2(I, Group.x)] = uint2(Counts[I], Weights[I]);
}
