/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Shaders
***************************************************************************************
* Anyone may use, copy, modify and distribute this shader file, changed or
* unchanged, as part of the IX-Ray engine, its games and their modifications.
* It may not be sold on its own.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of this file.
**************************************************************************************/
// One group per rebuilt linear sky cube. Equal solid angles in world space avoid
// both cube-face area bias and the horizon stretch of the weather projection.
#include "common\common_samplers.hlsli"
#include "common\sky_cube_way.hlsli"

TextureCube<float4> s_sky_radiance : register(t0);
RWTexture2D<float4> u_sky_diffuse : register(u0);

#define SKY_LANES 64
#define SKY_RAYS 512
groupshared float3 partial[10][SKY_LANES];

[numthreads(SKY_LANES, 1, 1)]
void cs_main(uint lane : SV_GroupIndex)
{
	float3 moments[10];
	[unroll] for (uint k = 0; k < 10; ++k)
	{
		moments[k] = 0.0f;
	}

	[loop] for (uint ray = lane; ray < SKY_RAYS; ray += SKY_LANES)
	{
		float y = (float(ray) + 0.5f) / SKY_RAYS;
		float2 azimuth;
		sincos(float(ray) * 2.39996323f, azimuth.x, azimuth.y);
		float2 side = azimuth * sqrt(1.0f - y * y);
		float3 dir = float3(side.x, y, side.y);
#ifndef USE_FULL_SKY_SPHERE
		dir = sky_cube_way(dir, 1.0f / 128.0f);
#endif
		// sky_cube already includes weather, wisps and clouds, and excludes the solar disc.
		float3 L = s_sky_radiance.SampleLevel(smp_rtlinear, dir, 0.0f).rgb / SKY_RAYS;
		float x = side.x;
		float z = side.y;
		// Real SH through l=2. Fold projection (2*pi/N), cosine convolution
		// (pi, 2*pi/3, pi/4), Lambert 1/pi and both basis normalizations into RGB.
		moments[0] += L * 0.5f;
		moments[1] += L * x;
		moments[2] += L * y;
		moments[3] += L * z;
		moments[4] += L * (1.875f * x * y);
		moments[5] += L * (1.875f * y * z);
		moments[6] += L * (1.875f * z * x);
		moments[7] += L * (0.15625f * (3.0f * y * y - 1.0f));
		moments[8] += L * (0.46875f * (x * x - z * z));
		moments[9] += L * (2.0f * y);
	}

	[unroll] for (uint term = 0; term < 10; ++term)
	{
		partial[term][lane] = moments[term];
	}
	[unroll] for (uint stride = SKY_LANES / 2; stride > 0; stride >>= 1)
	{
		GroupMemoryBarrierWithGroupSync();
		if (lane < stride)
		{
			[unroll] for (uint i = 0; i < 10; ++i)
			{
				partial[i][lane] += partial[i][lane + stride];
			}
		}
	}
	GroupMemoryBarrierWithGroupSync();
	if (lane < 9)
	{
		float horizontal = lane < 3 ? partial[9][0][min(lane, 2u)] : 1.0f;
		u_sky_diffuse[uint2(lane, 0)] = float4(partial[lane][0], horizontal);
	}
}
