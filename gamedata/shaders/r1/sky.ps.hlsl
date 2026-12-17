#include "common.hlsli"

struct v2p
{
    float4 factor : COLOR0;
    float3 tc0 : TEXCOORD0;
    float3 direction : TEXCOORD1;
};

uniform samplerCUBE s_sky0 : register(s0);
uniform samplerCUBE s_sky1 : register(s1);
uniform float3 color;

// Pixel
float4 main(v2p I) : COLOR
{
    float3 s0 = texCUBE(s_sky0, I.tc0);
    float3 s1 = texCUBE(s_sky1, I.tc0);
#ifdef USE_BGRA_SKYCOLOR
    float3 sky = I.factor.bgr * lerp(s0, s1, I.factor.w);
#else
    float3 sky = I.factor * lerp(s0, s1, I.factor.w);
#endif

    // Fully fogged terrain and the lower sky must meet at the same color.
    float elevation = normalize(I.direction).y;
    float skyWeight = smoothstep(0.04f, 0.22f, elevation);
    return float4(lerp(fog_color.rgb, sky, skyWeight), 1.0f);
}
