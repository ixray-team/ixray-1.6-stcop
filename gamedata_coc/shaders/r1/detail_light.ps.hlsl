#include "common.hlsli"
#include "shared\dxt1.hlsli"

struct v2p
{
    float2 tc : TEXCOORD0;
    float3 position : TEXCOORD1;
    float fog : FOG;
};

float4 main(v2p I) : COLOR
{
    float4 base = CorrectDXT1Alpha(tex2D(s_base, I.tc));
#ifdef DETAIL_SPOT
    float4 projected = mul(L_dynamic_xform, float4(I.position, 1.0f));
    clip(min(projected.z, 1.0f - projected.z));
    float3 attenuation = tex2Dproj(s_lmap, projected.xyww).rgb * tex2D(s_att, projected.zz).rgb;
#else
    float3 offset = (I.position - L_dynamic_pos.xyz) * L_dynamic_pos.w;
    float3 attenuation = tex2D(s_lmap, offset.xz + 0.5f).rgb * tex2D(s_att, offset.xy + 0.5f).rgb;
#endif
    // Two-sided foliage has no vertex normals.
    return float4(2.0f * base.rgb * L_dynamic_color.rgb * attenuation * I.fog, base.a);
}
