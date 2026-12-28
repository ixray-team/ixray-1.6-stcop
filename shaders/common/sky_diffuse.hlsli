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
#ifndef SKY_DIFFUSE_HLSLI
#define SKY_DIFFUSE_HLSLI

Texture2D<float4> s_sky_diffuse : register(t61);

// Coefficients already include the Lambert factor. Hemi controls access to
// both hemispheres. The sky-only debug view excludes reflected ground light.
float3 sky_diffuse_light(float3 normal, bool sky_only)
{
	float3 n = normal * rsqrt(max(dot(normal, normal), 1e-8f));
	float4 dc = s_sky_diffuse[uint2(0, 0)];
	float4 x = s_sky_diffuse[uint2(1, 0)];
	float4 y = s_sky_diffuse[uint2(2, 0)];
	float3 sky = dc.rgb + x.rgb * n.x + y.rgb * n.y + s_sky_diffuse[uint2(3, 0)].rgb * n.z;
	sky += s_sky_diffuse[uint2(4, 0)].rgb * (n.x * n.y);
	sky += s_sky_diffuse[uint2(5, 0)].rgb * (n.y * n.z);
	sky += s_sky_diffuse[uint2(6, 0)].rgb * (n.z * n.x);
	sky += s_sky_diffuse[uint2(7, 0)].rgb * (3.0f * n.y * n.y - 1.0f);
	sky += s_sky_diffuse[uint2(8, 0)].rgb * (n.x * n.x - n.z * n.z);

	// Uniform Lambert ground under the integrated sky and the mean transmitted sun.
	// The cosine-weighted fraction of the lower hemisphere is (1 - N.y) / 2.
	float3 ground = (float3(dc.a, x.a, y.a) + sky_ground_sun.rgb) * sky_diffuse_params.z;
	return (max(sky, 0.0f) + (sky_only ? 0.0f : ground * (0.5f - 0.5f * n.y))) * sky_diffuse_params.y;
}
#endif
