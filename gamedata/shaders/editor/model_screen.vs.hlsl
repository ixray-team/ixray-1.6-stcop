#include "common.hlsli"
#include "skin.hlsli"

struct vf
{
    float4 hpos : POSITION;
    float2 uv : TEXCOORD0;
    float fog : FOG;
};

vf _main(v_model v)
{
    vf o;
    o.hpos = mul(m_WVP, v.P);
    o.uv = v.tc;
    o.fog = calc_fogging(mul(m_W, v.P));
    return o;
}

#define SKIN_VF vf
#include "skin_main.hlsli"
