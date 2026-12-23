#include "common.hlsli"

struct v2p
{
    float4 factor : COLOR0;
    float3 tc0 : TEXCOORD0;
    float3 tc1 : TEXCOORD1;
};

uniform samplerCUBE s_sky0 : register(s0);
uniform samplerCUBE s_sky1 : register(s1);

float4 main(v2p I) : COLOR0
{
    float3 s0 = texCUBE(s_sky0, I.tc0);
    float3 s1 = texCUBE(s_sky1, I.tc1);
#ifdef USE_BGRA_SKYCOLOR
    float3 sky = L_sky_color.zyx * lerp(s0, s1, I.factor.w);
#else
    float3 sky = L_sky_color.xyz * lerp(s0, s1, I.factor.w);
#endif

#ifdef USE_LEGACY_SKY_TONEMAP
    sky = InverseSkyTonemap(sky * 0.66f);
#endif
    return sky.xyzz;
}
