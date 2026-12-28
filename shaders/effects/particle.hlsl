#include "common\common.hlsli"

struct v2p
{
    float2 tc : TEXCOORD0;
    float4 c : COLOR0;
    float4 hpos : SV_POSITION;
    float fog : FOG;
    // Last: the vertex stages of surface/faded.hlsl, which have none, link with the hard pixel stage
#ifndef DISABLE_SOFT_PARTICLES
    float3 tctexgen : TEXCOORD1;
#endif
};

v2p vs_main(PULL_INPUT)
{
    v2p o;
    RingVertex V = PullRing(VertexId);
    float4 P = float4(V.P, 1.0f);

    o.hpos = mul(m_WVP, P); // xform, input in world coords
    o.tc = V.UV;
    o.c = V.C;

    o.hpos.xy += m_taa_jitter.xy * o.hpos.w;
#ifndef DISABLE_SOFT_PARTICLES
    o.tctexgen.xyz = mul(m_WV, P).xyz;
#endif
	
    o.fog = 1.0f - calc_fogging(V.P); // fog, input in world coords
    return o;
}

#ifdef EDITOR_MODE
// x: 1 in the unlit editor view: no scene depth (soft particles) and no weather (fog)
#include "common\extra_cb.hlsli"
#define EDITOR_LIT (editor_params.x < 0.5f)
#else
#define EDITOR_LIT true
#endif

// Pixel
void ps_main(v2p I, out IXRayForward O)
{
    O = (IXRayForward)0;
    float4 result = I.c * s_base.Sample(smp_base, I.tc);
    result.rgb = SceneFromGamma(result.rgb);

#if defined(USE_SOFT_PARTICLES) && !defined(DISABLE_SOFT_PARTICLES)
    if (EDITOR_LIT)
    {
        float3 Point = GbufferGetPoint(I.hpos.xy).xyz;
        float spaceDepth = Point.z - I.tctexgen.z;
        result *= Contrast(saturate(spaceDepth * 1.3f), 2.0f);
    }
#endif

    O.Color = EDITOR_LIT ? lerp(float4(SceneFromGamma(fog_color.rgb), fog_color.a), result, I.fog) : result;
	clip(O.Color.w - EPS);
	
#ifndef DISABLE_MOTION_VECTORS
	O.Velocity = 0.0f;
#endif
}
