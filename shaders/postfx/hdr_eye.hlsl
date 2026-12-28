#include "postfx\hdr_common.hlsli"
Texture2D<uint2> Stripes : register(t0);
Texture2D<float4> Stats : register(t1);
Texture2D<float4> Previous : register(t2);
Texture2D<float> Bias : register(t3);
SamplerState smp_rtlinear : register(s1);
RWTexture2D<float4> Eye : register(u0);
#include "postfx\hdr_white.hlsli"
#include "postfx\hdr_resolve.hlsli"

float Adapt(float Old, float Goal)
{
	float Dt = HdrTime.x;
	if (Dt <= 0)
	{
		return Old;
	}
	float Delta = Goal - Old;
	float Speed = clamp(abs(Delta) * saturate(Dt * HdrTime.z) / Dt, .01, 100);
	return Old + sign(Delta) * min(abs(Delta), Speed * Dt);
}

[numthreads(256, 1, 1)]
void cs_main(uint I : SV_GroupIndex)
{
	CollectBin(Stripes, I);
	GroupMemoryBarrierWithGroupSync();
	if (I != 0)
	{
		return;
	}

	float4 Frame = Stats[uint2(0, 0)];
	HistogramResult Result = ResolveHistogram(Frame);
	float G = Result.Middle;
	float Base = log2(HdrExposure.x / max(G, 1e-6));
	float Correction = HdrCorrection(Base);
	float Goal = clamp(Base + Correction + HdrTime.w, HdrExposure.y, HdrExposure.z);
	float EV = Goal;
	if (HdrTime.y > 0)
	{
		float Old = Previous[uint2(0, 0)].y;
		EV = Frame.w > 0 && Frame.z > 1e-6 ? Adapt(Old, Goal) : Old;
	}
	else if (Frame.z <= 1e-6)
	{
		EV = 0;
	}
	EV = clamp(EV, HdrExposure.y, HdrExposure.z);
	Eye[uint2(0, 0)] = float4(exp2(EV), EV, Goal, Base);
	Eye[uint2(1, 0)] = float4(Result.Means, Result.Total);
	StoreBalance(Stats[uint2(1, 0)]);
}
