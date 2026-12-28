#include "common\fixed_cb.hlsli"
#include "postfx\hdr_common.hlsli"

Texture2D<float4> Scene : register(t0);
Texture2D<float> Depth : register(t1);
RWTexture2D<float4> Field : register(u0);
RWTexture2D<float> Distance : register(u1);

// Each output pixel covers up to 8x8 output pixels. Compress only the scalar signal.
// A negative distance excludes an all-HUD footprint from both meters.
[numthreads(8, 8, 1)]
void cs_main(uint3 Id : SV_DispatchThreadID)
{
	if (any(Id.xy >= uint2(HdrSize.zw)))
	{
		return;
	}
	uint2 First = Id.xy * 8u;
	uint2 Last = min(First + 8u, uint2(HdrSize.xy));
	float3 RGB = 0;
	float Level = 0;
	float Count = 0;
	float Z = 0;
	[loop]
	for (uint Y = First.y; Y < Last.y; Y += 2)
	{
		[loop]
		for (uint X = First.x; X < Last.x; X += 2)
		{
			float Compressed = 0;
			float Denominator = 0;
			float N = 0;
			[unroll]
			for (uint K = 0; K < 4; ++K)
			{
				uint2 P = uint2(X, Y) + uint2(K & 1, K >> 1);
				if (all(P < Last))
				{
					uint2 Q = min(uint2((P + .5) * HdrRender.xy / HdrSize.xy), uint2(HdrRender.xy) - 1);
					float D = Depth[Q];
					if (D >= .02 && (HdrLayers.w == 0 || D < 1))
					{
						float3 C = HdrSafe(Scene[P].rgb);
#ifdef HDR_DECODE_SDR
						// Decode each channel before luminance, highlight rejection and averaging.
						C = pow(C, HdrLooks.w);
#endif
						float L = HdrY(C);
						RGB += C;
						float Weight = rcp(1 + L);
						Compressed += L * Weight;
						Denominator += Weight;
						N += 1;
						Z = max(Z, D >= 1 ? 1e5 : rcp(max(1e-5, m_invP._43 * D + m_invP._44)));
					}
				}
			}
			Level += N * Compressed / max(Denominator, 1e-8);
			Count += N;
		}
	}
	Field[Id.xy] = float4(RGB, Level) / max(Count, 1);
	Distance[Id.xy] = Count > 0 ? Z : -1;
}
