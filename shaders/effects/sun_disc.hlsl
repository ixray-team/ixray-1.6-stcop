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
// The sun's disc of the procedural sky, added over the sky and its clouds: far brighter than either, so that what the
// clouds leave of it is seen through all but the thick ones. Darker towards its edge. Round it the clouds it shines
// through glow by the narrow forward lobe of their light, which the map of them is too coarse for
#include "common\common.hlsli"
#include "common\cloud_taken.hlsli"

// The narrow lobe: its Henyey-Greenstein asymmetry and its share of the light
#define SUN_GLOW_LOBE 0.97f
#define SUN_GLOW_SHARE 0.55f
// How bright the disc is at its edge, 1 in its middle, and on the whole
#define SUN_DISC_EDGE 0.2f
#define SUN_DISC_MEAN 0.733f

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
    float3 off = way - sky_sun.xyz;
    float apart = dot(off, off);
    float radius = sky_disc_high.w;
    float across = sqrt(apart) / radius;
    float3 colour = lerp(sky_disc_low.rgb, sky_disc_high.rgb, saturate(off.y / radius * 0.5f + 0.5f));
    float left = 1.0f - cloud_taken(way);

    float inside = saturate((1.0f - across) / max(fwidth(across), 1e-4f) + 0.5f);
    float disc = inside * lerp(SUN_DISC_EDGE, 1.0f, sqrt(saturate(1.0f - across * across)));

    // A slab turns towards the eye, once, its depth times what it leaves of the light. radius^2 / 4 is the disc's share of
    // all the ways there are
    float square = (1.0f - SUN_GLOW_LOBE) * (1.0f - SUN_GLOW_LOBE) + SUN_GLOW_LOBE * apart;
    float lobe = SUN_GLOW_SHARE * (1.0f - SUN_GLOW_LOBE * SUN_GLOW_LOBE) / (square * sqrt(square));
    float glow = SUN_DISC_MEAN * 0.25f * radius * radius * lobe * cloud_light.x * -left * log(max(left, 1e-4f));
    glow *= 1.0f - smoothstep(0.5f, 1.0f, sqrt(apart) / max(sky_disc_low.w, 1e-4f));

    // The horizon hides it where the level ends short of it
    float3 light = colour * (disc * left + glow) * smoothstep(-0.004f, 0.0f, way.y);
    return float4(any(light > 0.0f) ? max(DitherR11G11B10(light, I.hpos.xy), 0.0f) : 0.0f, 0.0f);
}
