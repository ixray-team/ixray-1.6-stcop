#include "common.hlsli"
#include "skin.hlsli"

struct vf
{
    float4 hpos : POSITION;
    float2 uv : TEXCOORD0;
    float3 viewPosition : TEXCOORD1;
    float3 viewNormal : TEXCOORD2;
};

vf _main(v_model v)
{
    vf o;
    o.hpos = mul(m_WVP, v.P);
    o.uv = v.tc;
    o.viewPosition = mul(m_WV, v.P);
    o.viewNormal = mul((float3x3)m_WV, v.N);
    return o;
}

#define SKIN_VF vf
#include "skin_main.hlsli"
