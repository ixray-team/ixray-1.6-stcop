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
// The clouds of r_clouds over the sky: their dome, two maps of it blended as the newer comes in. Drawn on the sky's box,
// which stands as the world does; blended by what the clouds let through
#include "common\common.hlsli"
#include "common\cloud_dome.hlsli"

Texture2D<float4> s_cloud_dome0 : register(t25);
Texture2D<float4> s_cloud_dome1 : register(t26);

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
    // Under the horizon as at it: there is only a closed layer to see there
    float3 at = cloud_dome_point(normalize(I.p));
    float4 held = s_cloud_dome1.SampleLevel(smp_rtlinear, cloud_dome_uv(at + cloud_dome_last.xyz), 0.0f);

    [branch] if (cloud_dome_old.w < 1.0f) {
        held = lerp(s_cloud_dome0.SampleLevel(smp_rtlinear, cloud_dome_uv(at + cloud_dome_old.xyz), 0.0f), held, cloud_dome_old.w);
    }

    held.rgb *= cloud_sky.w;
    // No dither where there is no cloud: it would lift the sky
    float3 light = any(held.rgb > 0.0f) ? max(DitherR11G11B10(held.rgb, I.hpos.xy), 0.0f) : 0.0f;
    return float4(light, held.a);
}
