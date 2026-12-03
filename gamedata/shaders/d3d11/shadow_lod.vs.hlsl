#include "common.hlsli"

uniform float4 consts; // {1/quant,1/quant,???,???}
uniform float4 wind, wave;
Buffer<float4> TreeInstances : register(t0);

// Vertex
void main(in v_shadow_direct_aref I, uint InstanceIndex : TREE_INSTANCE, out p_shadow O)
{
    uint Row = InstanceIndex * 6u;
    float3x4 Transform = float3x4(TreeInstances[Row], TreeInstances[Row + 1], TreeInstances[Row + 2]);
    float4 pos = float4(mul(Transform, I.P).xyz, 1.0f);

#ifdef USE_TREEWAVE
    float base = Transform._24;
    float dp = calc_cyclic(wave.w + dot(pos.xyz, wave.xyz));
    float H = pos.y - base;
    float inten = H * dp;
    float frac = I.tc.z * consts.x;
    pos.xz += calc_xz_wave(wind.xz * inten, frac);
#endif

    O.hpos = mul(m_VP, pos);
    O.tc0 = I.tc.xy * consts.xy;
}

