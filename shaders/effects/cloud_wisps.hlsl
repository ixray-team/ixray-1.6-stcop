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
// The high clouds of ice over the sky and behind the clouds of r_clouds. Drawn on the sky's box, which stands as the world
// does; blended by what they let through
#include "common\common.hlsli"

Texture2D<float> s_cloud_wisps : register(t25);
#include "common\cloud_wisps.hlsli"

struct v2p
{
    float3 p : TEXCOORD0;
    float4 hpos : SV_POSITION;
};

void vs_main(PULL_INPUT, out v2p o)
{
    float4 P = float4(PullRing(VertexId).P, 1.0f);
    o.hpos = mul(m_WVP, P);
    o.p = P.xyz;
    o.hpos.xy += m_taa_jitter.xy * o.hpos.w;
}

float4 ps_main(in v2p I) : SV_Target
{
    float3 way = normalize(I.p);
    // The wind's leap back changes no more than which part is read: the level is by where the way itself is found
    float lod = s_cloud_wisps.CalculateLevelOfDetail(smp_linear, cloud_wisps_uv(float3(way.x, max(way.y, 0.0f), way.z)));
    float taken = cloud_wisps_taken(way, lod);
    // No dither where there are none: it would lift the sky
    float3 light = taken > 0.0f ? max(DitherR11G11B10(cloud_wisps_light(way) * taken, I.hpos.xy), 0.0f) : 0.0f;
    return float4(light, 1.0f - taken);
}
