#include "common.hlsli"
#include "skin.hlsli"

struct vf
{
    float4 hpos : POSITION;
    float2 uv : TEXCOORD0;
    float4 screenPosition : TEXCOORD1;
};

vf _main(v_model v)
{
    vf o;
    o.hpos = mul(m_WVP, v.P);
    o.uv = v.tc;
    o.screenPosition = float4(o.hpos.xy * float2(0.5f, -0.5f) + o.hpos.w * 0.5f, 0.0f, o.hpos.w);
    return o;
}

#define SKIN_VF vf
#include "skin_main.hlsli"
