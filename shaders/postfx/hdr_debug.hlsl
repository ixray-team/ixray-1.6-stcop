#include "postfx\hdr_common.hlsli"

Texture2D<uint2> Bins : register(t0);
Texture2D<float4> Stats : register(t1);
Texture2D<float4> Field : register(t2);
Texture2D<float> Distance : register(t3);
Texture2D<float4> Eye : register(t4);
Texture2D<float> Bias : register(t5);
Texture2D<float> Legacy : register(t6);
Texture2D<float4> PixelSource : register(t7);
Texture2D<float> Depth : register(t8);
SamplerState smp_rtlinear : register(s1);
RWTexture2D<float4> Snapshot : register(u0);

#define HDR_DIAGNOSTICS
#include "postfx\hdr_resolve.hlsli"

// Bin the actual metering cells again. Reprojecting the camera's bin edges
// would collapse distinct shades and would move samples across the SDR white point.
// Split Q14 into two sums to avoid overflow when a large flat view lands in one bin.
groupshared uint3 LinearBins[256], StopBins[256];

float2 BinPair(uint3 Values)
{
	return float2(Values.x, (Values.y + 256.0 * Values.z) / 16384.0);
}

void CompareField(uint I)
{
	LinearBins[I] = 0;
	StopBins[I] = 0;
	GroupMemoryBarrierWithGroupSync();
	uint2 Size = HdrEnd() - HdrStart();
	[loop]
	for (uint J = I; J < Size.x * Size.y; J += 256)
	{
		uint2 P = HdrStart() + uint2(J % Size.x, J / Size.x);
		float Z = Distance[P];
		if (Z >= 0)
		{
			float Y = Field[P].a;
			uint W = HdrWeight(Z);
			uint L = (uint)(255 * saturate(Y));
			uint S = (uint)(255 * saturate((log2(max(Y, 1e-6)) + 12) / 16));
			InterlockedAdd(LinearBins[L].x, 1);
			InterlockedAdd(LinearBins[L].y, W & 255u);
			InterlockedAdd(LinearBins[L].z, W >> 8);
			InterlockedAdd(StopBins[S].x, 1);
			InterlockedAdd(StopBins[S].y, W & 255u);
			InterlockedAdd(StopBins[S].z, W >> 8);
		}
	}
	GroupMemoryBarrierWithGroupSync();
}

// Three plots, the camera state and three raw pixels. Each dispatch owns one plot
// and its pixel. The first two finish before post effects reuse the frame targets.
[numthreads(256, 1, 1)]
void cs_main(uint I : SV_GroupIndex)
{
	const uint PlotWidth = 259 + 256;
	const uint CameraOffset = 3 * PlotWidth;
	// HdrLayers holds pixel XY, stage and a flag for surface lighting.
	uint Stage = (uint)HdrLayers.z;
	uint Offset = Stage * PlotWidth;
	CompareField(I);
	Snapshot[uint2(Offset + 259 + I, 0)] = float4(BinPair(LinearBins[I]), BinPair(StopBins[I]));
	CollectBin(Bins, I);
	MiddleCounts[I] = 0;
	GroupMemoryBarrierWithGroupSync();

	float4 Frame = Stats[uint2(0, 0)];
	if (I == 0)
	{
		HistogramResult Result = ResolveHistogram(Frame);
		Snapshot[uint2(Offset + 256, 0)] = Frame;
		Snapshot[uint2(Offset + 257, 0)] = float4(Result.Means, Result.Total);
		Snapshot[uint2(Offset + 258, 0)] = float4(Result.Middle, Result.Unweighted, Result.MiddleWeight, Result.Low);
		uint2 Q = min(uint2((HdrLayers.xy + .5) * HdrRender.xy / HdrSize.xy), uint2(HdrRender.xy) - 1);
		bool Sky = HdrLayers.w > 0 && Depth[Q] >= 1;
		Snapshot[uint2(CameraOffset + 2 + Stage, 0)] = float4(PixelSource[uint2(HdrLayers.xy)].rgb, Sky ? 0.0 : 1.0);
		if (Stage == 0)
		{
			float4 State = 0;
			float4 Extra = 0;
			if (HdrCamera.x == 2)
			{
				State = Eye[uint2(0, 0)];
				Extra.xy = Eye[uint2(2, 0)].zw;
				Extra.z = HdrCorrection(State.w);
			}
			else if (HdrCamera.x == 0)
			{
				Extra.w = Legacy[uint2(0, 0)];
			}
			Snapshot[uint2(CameraOffset, 0)] = State;
			Snapshot[uint2(CameraOffset + 1, 0)] = Extra;
		}
	}
	GroupMemoryBarrierWithGroupSync();
	float Level = BinLevel(Frame, log2(Frame.z / Frame.y), I);
	Snapshot[uint2(Offset + I, 0)] = float4(Counts[I], Weights[I], Level, MiddleCounts[I]);
}
