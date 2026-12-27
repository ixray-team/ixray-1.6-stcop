#include "common.hlsli"
#include "light_volume.hlsli"


// Vertex
v2p_volume main(float4 P : POSITION)
{
    v2p_volume O;
    P = LightVolumePosition(P);
    O.hpos = mul(m_WVP, P);
    O.tc = mul(m_texgen, P);
    return O;
}

