#include "common.hlsli"

#ifdef MU_INSTANCING
uniform float4 MuShadowQuant;
struct MuInstance
{
    float4 Row0 : TEXCOORD2;
    float4 Row1 : TEXCOORD3;
    float4 Row2 : TEXCOORD4;
};
uniform float4 wave;
uniform float4 wind;
void main(in MuInstance Instance, in v_tree I, out p_shadow O)
{
    float3x4 m_xform = float3x4(Instance.Row0, Instance.Row1, Instance.Row2);
    float4 consts = MuShadowQuant;
#else
uniform float3x4 m_xform;
uniform float3x4 m_xform_v;
uniform float4 consts;
uniform float4 c_scale, c_bias, wind, wave;

// Vertex
void main(in v_tree I, out p_shadow O)
{
#endif
    float4 pos = float4(mul(m_xform, I.P).xyz, 1.0f);

#ifdef USE_TREEWAVE
    float base = m_xform._24;
    float dp = calc_cyclic(wave.w + dot(pos.xyz, wave.xyz));
    float H = pos.y - base;
    float inten = H * dp;
    float frac = I.tc.z * consts.x;
    pos.xz += calc_xz_wave(wind.xz * inten, frac);
#endif

    O.hpos = mul(m_VP, pos);
    O.tc0 = I.tc.xy * consts.xy;

#ifndef USE_HWSMAP
    O.depth = O.hpos.z;
#endif
}
