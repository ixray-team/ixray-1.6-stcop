#ifndef SHADOW_H
#define SHADOW_H

#include "common.hlsli"
#include "pcf_filter.hlsli"

Texture2DArray<float> s_smap_sun; //Sun, three cascades
Texture2D<float> s_smap; //Point-spot, rain

//LVutner: This should go into the same cbuffer as sunmask
float4x4 m_shadow_sun[3];
float4 SunCaptureDirectionDepth[3];
float4 SunReceiverWarpBias[3];
float4 SunCacheParams;
float4x4 m_shadow;

SamplerComparisonState smp_smap;

SamplerState smp_jitter;
Texture2D jitter0;
Texture2D jitter1;

bool IsSunWarpCoordValid(float3 Coord)
{
	const float Margin = 4.0f / SMAP_size;
	return all(Coord.xy > Margin) && all(Coord.xy < 1.0f - Margin) && Coord.z > 0.0f && Coord.z < 1.0f;
}

// Use the captured coordinates if the receiver cannot be reprojected safely.
float3 CorrectSunShadowCoord(float3 Original, float4x4 CaptureTransform, int Index)
{
	float3 Warp = SunReceiverWarpBias[Index].xyz;
	[branch]
	if (!any(Warp != 0.0f) || !IsSunWarpCoordValid(Original))
	{
		return Original;
	}
	float3 Corrected = Original;

	float3 TextureWarp = mul(CaptureTransform, float4(Warp, 0.0f)).xyz;
	float ReceiverDepth = Original.z - SunReceiverWarpBias[Index].w;
	[unroll]
	for (int Iteration = 0; Iteration < 2; ++Iteration)
	{
		int2 Base = int2(floor(Corrected.xy * SMAP_size - 0.5f));
		float BlockerSum = 0.0f;
		float BlockerCount = 0.0f;
		[unroll]
		for (int Y = 0; Y < 2; ++Y)
		{
			[unroll]
			for (int X = 0; X < 2; ++X)
			{
				float Depth = s_smap_sun.Load(int4(Base + int2(X, Y), Index, 0));
				if (Depth < 1.0f && Depth < ReceiverDepth - 1e-5f)
				{
					BlockerSum += Depth;
					BlockerCount += 1.0f;
				}
			}
		}
		float Distance = BlockerCount > 0.0f ? max(0.0f, ReceiverDepth - BlockerSum / max(BlockerCount, 1.0f)) * SunCaptureDirectionDepth[Index].w : 0.0f;
		Corrected = Original + Distance * TextureWarp;
		if (!IsSunWarpCoordValid(Corrected))
		{
			return Original;
		}
	}
	return Corrected;
}

float SampleSunShaft(float3 Coord)
{
	[branch]
	if (SunCacheParams.x > 0.0f && SunCaptureDirectionDepth[2].w <= 0.0f)
	{
		return 1.0f;
	}
	[branch]
	if (SunCacheParams.x >= 2.0f)
	{
		Coord = CorrectSunShadowCoord(Coord, m_shadow_sun[2], 2);
	}
	// Undo the surface bias after reprojection so volume samples stay behind thin occluders.
	Coord.z -= SunReceiverWarpBias[2].w;
	return s_smap_sun.SampleCmpLevelZero(smp_smap, float3(Coord.xy, 2), Coord.z);
}

// Index 3 means the receiver is outside the usable shadow maps.
bool calc_cascades(in float3 position, in float4x4 smap_vp_matrix[3], out int cascade_index, out float3 smap_texcoord)
{
	for (cascade_index = 0; cascade_index < 3; ++cascade_index)
	{
		float4 Projected = mul(smap_vp_matrix[cascade_index], float4(position, 1.0f));
		smap_texcoord = Projected.xyz / Projected.w;
		if (!all(abs(smap_texcoord - 0.5f) < 0.5f) ||
			(SunCacheParams.x > 0.0f && SunCaptureDirectionDepth[cascade_index].w <= 0.0f))
		{
			continue;
		}
		[branch]
		if (SunCacheParams.x >= 2.0f)
		{
			smap_texcoord = CorrectSunShadowCoord(smap_texcoord, smap_vp_matrix[cascade_index], cascade_index);
		}
		return true;
	}
	smap_texcoord = 0.0f;
	return false;
}

float GetFarSunShadowFade(float3 Coord, bool HasShadowMap, float OuterEdge, float InnerEdge)
{
	float3 Factor = smoothstep(OuterEdge, InnerEdge, abs(Coord - 0.5f));
	return HasShadowMap ? Factor.x * Factor.y * Factor.z : 0.0f;
}

//Rainmap (LVutner: Well, you can make wider kernel...)
float shadow_rain(float3 texcoord)
{
	float bias = 1e-5;
	float2 smap_dims = float2(SMAP_size, 1.0 / SMAP_size);

	return pcf_3x3(s_smap, smp_smap, texcoord, smap_dims, bias);
}

//Local light shadows
float shadow_local(float3 texcoord)
{
	float bias = 1e-5;
	float2 smap_dims = float2(SMAP_size, 1.0 / SMAP_size);

	return pcf_3x3(s_smap, smp_smap, texcoord, smap_dims, bias);
}

//Sun shadows
float shadow_sun(float3 texcoord, int cascade_index)
{
	float bias = 1e-5;
	float2 smap_dims = float2(SMAP_size, 1.0 / SMAP_size);

#if SUN_QUALITY == 0 //Low
	return pcf_3x3(s_smap_sun, smp_smap, texcoord, smap_dims, bias, cascade_index);
#elif SUN_QUALITY == 1 //Medium
	return pcf_5x5(s_smap_sun, smp_smap, texcoord, smap_dims, bias, cascade_index);
#else //High
	return pcf_7x7(s_smap_sun, smp_smap, texcoord, smap_dims, bias, cascade_index);
#endif
}

float3x4 m_sunmask;

float sunmask(float4 P)
{
    return 0.25f + 0.75f * s_lmap.SampleLevel(smp_linear, mul(m_sunmask, P).xy, 0.0).w;
}


#endif

