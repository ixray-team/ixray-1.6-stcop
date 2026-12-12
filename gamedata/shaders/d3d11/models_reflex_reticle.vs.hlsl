#include "common.hlsli"
#include "skin.hlsli"

// Vertex to Pixel struct
struct vf
{
    float2 tc0 : TEXCOORD0;
	
    float3 v_pos : TEXCOORD1;
    float3 v_nrm : TEXCOORD2;
	
#ifndef DISABLE_MOTION_VECTORS
    float4 hpos_curr : TEXCOORD3;
    float4 hpos_old  : TEXCOORD4;
#endif
	
    float4 hpos : SV_Position;
};

vf _main(v_model v)
{
    vf o;

    o.hpos = mul(m_WVP, v.P); // Homogenous position
    o.tc0 = v.tc.xy; //Texture coordinates

    o.v_pos = mul(m_WV, v.P).xyz; // Position in view space
    o.v_nrm = mul(m_WV, v.N).xyz; // Normal in view space

#ifndef DISABLE_MOTION_VECTORS
	o.hpos_curr = o.hpos;
    o.hpos_old = mul(m_WVP_old, v.P_old);
#endif
	
    o.hpos.xy += m_taa_jitter.xy * o.hpos.w;

    return o;
}

//Skinning
#ifdef SKIN_NONE
vf main(v_model v) { return _main(v); }
#endif

#ifdef SKIN_0
vf main(v_model_skinned_0 v) { return _main(skinning_0(v)); }
#endif

#ifdef SKIN_1
vf main(v_model_skinned_1 v) { return _main(skinning_1(v)); }
#endif

#ifdef SKIN_2
vf main(v_model_skinned_2 v) { return _main(skinning_2(v)); }
#endif

#ifdef SKIN_3
vf main(v_model_skinned_3 v) { return _main(skinning_3(v)); }
#endif

#ifdef SKIN_4
vf main(v_model_skinned_4 v) { return _main(skinning_4(v)); }
#endif

#ifdef SKIN_8
vf main(v_model_skinned_8 v) { return _main(skinning_8(v)); }
#endif
