groupshared uint Counts[256];
groupshared float Weights[256];

#ifdef HDR_DIAGNOSTICS
groupshared uint MiddleCounts[256];
#endif

void CollectBin(Texture2D<uint2> Source, uint I)
{
	uint N = 0;
	float Q = 0;
	[loop]
	for (uint J = 0; J < (uint)HdrRender.z; ++J)
	{
		uint2 Pair = Source[uint2(I, J)];
		N += Pair.x;
		Q += Pair.y;
	}
	Counts[I] = N;
	Weights[I] = Q / 16384;
}

float HdrCorrection(float Base)
{
	float U = saturate((Base + 15.014689) / 22.003721);
	return Bias.SampleLevel(smp_rtlinear, float2(U, .5), 0) * HdrExposure.w;
}

float BinLevel(float4 Frame, float Span, uint K)
{
	return clamp(Frame.y * exp2(Span * (K / 255.0)), Frame.y, Frame.z);
}

struct HistogramResult
{
	float3 Means;
	uint Total;
	float Middle;
#ifdef HDR_DIAGNOSTICS
	float Unweighted;
	float MiddleWeight;
	uint Low;
#endif
};

// One thread resolves the ordered sample ranks after all bins are visible.
HistogramResult ResolveHistogram(float4 Frame)
{
	uint Total = 0;
	[loop]
	for (uint B = 0; B < 256; ++B)
	{
		Total += Counts[B];
	}
	// Preserve nominal quotas on an unobstructed frame. Remove HUD holes from the population.
	uint2 Rect = HdrEnd() - HdrStart();
	float Area = Total == Rect.x * Rect.y ? HdrSize.z * HdrSize.w * .25 : (float)Total;
	uint Low = (uint)round(.1 * Area);
	uint High = Low + (uint)round(Area - 2.0 * Low);
	float Span = log2(Frame.z / Frame.y);
	float3 Sum = 0;
	float3 Mass = 0;
#ifdef HDR_DIAGNOSTICS
	float Plain = 0;
	uint Samples = 0;
#endif
	uint Start = 0;
	[loop]
	for (uint K = 0; K < 256; ++K)
	{
		uint Count = Counts[K];
		if (Count > 0)
		{
			uint End = Start + Count;
			uint Dark = min(Low, End) - min(Low, Start);
			uint Bright = max(High, End) - max(High, Start);
			float3 Share = float3(Dark, Count - Dark - Bright, Bright) * (Weights[K] / Count);
			float Level = BinLevel(Frame, Span, K);
			Sum += Share * Level;
#ifdef HDR_DIAGNOSTICS
			Plain += (Count - Dark - Bright) * Level;
			Samples += Count - Dark - Bright;
			MiddleCounts[K] = Count - Dark - Bright;
#endif
			Mass += Share;
			Start = End;
		}
	}
	HistogramResult Result;
	Result.Means = Sum / max(Mass, 1e-10);
	Result.Total = Total;
	Result.Middle = Mass.y > 0 ? Result.Means.y : Frame.x;
#ifdef HDR_DIAGNOSTICS
	Result.Unweighted = Samples > 0 ? Plain / Samples : Frame.x;
	Result.MiddleWeight = Mass.y;
	Result.Low = Low;
#endif
	return Result;
}
