#ifndef SKIN_H
#define SKIN_H

#include "common.hlsli"

struct v_model_skinned_0
{
    float4 P : POSITION;
    float3 N : NORMAL;
    float3 T : TANGENT;
    float3 B : BINORMAL;
    float2 tc : TEXCOORD0;
};

struct v_model_skinned_1
{
    float4 P : POSITION;
    float4 N : NORMAL;
    float3 T : TANGENT;
    float3 B : BINORMAL;
    float2 tc : TEXCOORD0;
};

struct v_model_skinned_2
{
    float4 P : POSITION;
    float4 N : NORMAL;
    float3 T : TANGENT;
    float3 B : BINORMAL;
    float4 tc : TEXCOORD0;
};

struct v_model_skinned_3
{
    float4 P : POSITION;
    float4 N : NORMAL;
    float4 T : TANGENT;
    float4 B : BINORMAL;
    float4 tc : TEXCOORD0;
};

struct v_model_skinned_4
{
    float4 P : POSITION;
    float4 N : NORMAL;
    float4 T : TANGENT;
    float4 B : BINORMAL;
    float2 tc : TEXCOORD0;
    float4 ind : TEXCOORD1;
};

struct v_model_skinned_8
{
    float4 P : POSITION;
    float4 N : NORMAL;
    float4 T : TANGENT;
    float4 B : BINORMAL;
    float2 tc : TEXCOORD0;
    float4 ind0 : TEXCOORD1;
    float4 w3_6 : TEXCOORD2;
    float4 ind1 : TEXCOORD3;
};

#define MAX_BONES_COUNT 128

cbuffer SkinConstants
{
	float4 sbones_array[MAX_BONES_COUNT * 3];
	
#ifndef DISABLE_MOTION_VECTORS
	float4 sbones_array_old[MAX_BONES_COUNT * 3];
#endif
}

float3 skinning_dir(float3 dir, float3 m0, float3 m1, float3 m2)
{
    float3 U = unpack_normal(dir);
	
    return float3
	(
        dot(m0, U),
        dot(m1, U),
        dot(m2, U)
	);
}

float4 skinning_pos(float4 pos, float4 m0, float4 m1, float4 m2)
{
    float4 P = float4(pos.xyz, 1.f);
	
    return float4
	(
		dot(m0, P),
		dot(m1, P),
		dot(m2, P),
		1.0f
	);
}

v_model skinning_0(v_model_skinned_0 v)
{
    v_model o;
    o.P = float4(v.P.xyz, 1.f);
	
#ifndef DISABLE_MOTION_VECTORS
    o.P_old = o.P;
#endif

    o.N = unpack_normal(v.N);
    o.T = unpack_normal(v.T);
    o.B = unpack_normal(v.B);

    o.tc = v.tc;
    return o;
}

v_model skinning_1(v_model_skinned_1 v)
{
    int mid = v.N.w * 765 + 0.3;
    float4 m0 = sbones_array[mid + 0];
    float4 m1 = sbones_array[mid + 1];
    float4 m2 = sbones_array[mid + 2];

    v_model o;
	
    o.P = skinning_pos(v.P, m0, m1, m2);
    o.N = skinning_dir(v.N.xyz, m0.xyz, m1.xyz, m2.xyz);
    o.T = skinning_dir(v.T.xyz, m0.xyz, m1.xyz, m2.xyz);
    o.B = skinning_dir(v.B.xyz, m0.xyz, m1.xyz, m2.xyz);
	
    o.tc = v.tc;

#ifndef DISABLE_MOTION_VECTORS
    float4 m0_old = sbones_array_old[mid + 0];
    float4 m1_old = sbones_array_old[mid + 1];
    float4 m2_old = sbones_array_old[mid + 2];

    o.P_old = skinning_pos(v.P, m0_old, m1_old, m2_old);
#endif

    return o;
}

v_model skinning_2(v_model_skinned_2 v)
{
    int id_0 = v.tc.z * 3;
	
    float4 m0_0 = sbones_array[id_0 + 0];
    float4 m1_0 = sbones_array[id_0 + 1];
    float4 m2_0 = sbones_array[id_0 + 2];
	
    int id_1 = v.tc.w * 3;
	
    float4 m0_1 = sbones_array[id_1 + 0];
    float4 m1_1 = sbones_array[id_1 + 1];
    float4 m2_1 = sbones_array[id_1 + 2];
	
    float w = v.N.w;
	
    float4 m0 = lerp(m0_0, m0_1, w);
    float4 m1 = lerp(m1_0, m1_1, w);
    float4 m2 = lerp(m2_0, m2_1, w);
	
    v_model o;
	
    o.P = skinning_pos(v.P, m0, m1, m2);
    o.N = skinning_dir(v.N.xyz, m0.xyz, m1.xyz, m2.xyz);
    o.T = skinning_dir(v.T.xyz, m0.xyz, m1.xyz, m2.xyz);
    o.B = skinning_dir(v.B.xyz, m0.xyz, m1.xyz, m2.xyz);
	
    o.tc = v.tc.xy;

#ifndef DISABLE_MOTION_VECTORS
    float4 m0_0_old = sbones_array_old[id_0 + 0];
    float4 m1_0_old = sbones_array_old[id_0 + 1];
    float4 m2_0_old = sbones_array_old[id_0 + 2];

    float4 m0_1_old = sbones_array_old[id_1 + 0];
    float4 m1_1_old = sbones_array_old[id_1 + 1];
    float4 m2_1_old = sbones_array_old[id_1 + 2];

    float4 m0_old = lerp(m0_0_old, m0_1_old, w);
    float4 m1_old = lerp(m1_0_old, m1_1_old, w);
    float4 m2_old = lerp(m2_0_old, m2_1_old, w);
	
    o.P_old = skinning_pos(v.P, m0_old, m1_old, m2_old);
#endif

    return o;
}

v_model skinning_3(v_model_skinned_3 v)
{
    int id_0 = v.tc.z * 3;
	
    float4 m0_0 = sbones_array[id_0 + 0];
    float4 m1_0 = sbones_array[id_0 + 1];
    float4 m2_0 = sbones_array[id_0 + 2];
	
    int id_1 = v.tc.w * 3;
	
    float4 m0_1 = sbones_array[id_1 + 0];
    float4 m1_1 = sbones_array[id_1 + 1];
    float4 m2_1 = sbones_array[id_1 + 2];
	
    int id_2 = v.B.w * 765 + 0.3;
	
    float4 m0_2 = sbones_array[id_2 + 0];
    float4 m1_2 = sbones_array[id_2 + 1];
    float4 m2_2 = sbones_array[id_2 + 2];

    // lerp
    float w0 = v.N.w;
    float w1 = v.T.w;
    float w2 = 1.0f - w0 - w1;

    float4 m0 = m0_0 * w0;
    float4 m1 = m1_0 * w0;
    float4 m2 = m2_0 * w0;

    m0 += m0_1 * w1;
    m1 += m1_1 * w1;
    m2 += m2_1 * w1;

    m0 += m0_2 * w2;
    m1 += m1_2 * w2;
    m2 += m2_2 * w2;

    v_model o;
	
    o.P = skinning_pos(v.P, m0, m1, m2);
    o.N = skinning_dir(v.N.xyz, m0.xyz, m1.xyz, m2.xyz);
    o.T = skinning_dir(v.T.xyz, m0.xyz, m1.xyz, m2.xyz);
    o.B = skinning_dir(v.B.xyz, m0.xyz, m1.xyz, m2.xyz);
	
    o.tc = v.tc.xy;

#ifndef DISABLE_MOTION_VECTORS
    float4 m0_0_old = sbones_array_old[id_0 + 0];
    float4 m1_0_old = sbones_array_old[id_0 + 1];
    float4 m2_0_old = sbones_array_old[id_0 + 2];

    float4 m0_1_old = sbones_array_old[id_1 + 0];
    float4 m1_1_old = sbones_array_old[id_1 + 1];
    float4 m2_1_old = sbones_array_old[id_1 + 2];

    float4 m0_2_old = sbones_array_old[id_2 + 0];
    float4 m1_2_old = sbones_array_old[id_2 + 1];
    float4 m2_2_old = sbones_array_old[id_2 + 2];

    float4 m0_old = m0_0_old * w0;
    float4 m1_old = m1_0_old * w0;
    float4 m2_old = m2_0_old * w0;

    m0_old += m0_1_old * w1;
    m1_old += m1_1_old * w1;
    m2_old += m2_1_old * w1;

    m0_old += m0_2_old * w2;
    m1_old += m1_2_old * w2;
    m2_old += m2_2_old * w2;

    o.P_old = skinning_pos(v.P, m0_old, m1_old, m2_old);
#endif

    return o;
}

v_model skinning_4(v_model_skinned_4 v)
{
    v.ind = unpack_D3DCOLOR(v.ind);

    float id[4];
    float4 m[4][3];
	
#ifndef DISABLE_MOTION_VECTORS
    float4 m_old[4][3];
#endif

    [unroll]
    for (int i = 0; i < 4; ++i)
    {
        id[i] = v.ind[i] * 765 + 0.3;

        [unroll]
        for (int j = 0; j < 3; ++j)
        {
            m[i][j] = sbones_array[id[i] + j];
#ifndef DISABLE_MOTION_VECTORS
            m_old[i][j] = sbones_array_old[id[i] + j];
#endif
        }
    }

    float w[4];
	
    w[0] = v.N.w;
    w[1] = v.T.w;
    w[2] = v.B.w;
    w[3] = 1.0f - w[0] - w[1] - w[2];

    float4 m0 = m[0][0] * w[0];
    float4 m1 = m[0][1] * w[0];
    float4 m2 = m[0][2] * w[0];

#ifndef DISABLE_MOTION_VECTORS
    float4 m0_old = m_old[0][0] * w[0];
    float4 m1_old = m_old[0][1] * w[0];
    float4 m2_old = m_old[0][2] * w[0];
#endif

    [unroll]
    for (int k = 1; k < 4; ++k)
    {
        m0 += m[k][0] * w[k];
        m1 += m[k][1] * w[k];
        m2 += m[k][2] * w[k];

#ifndef DISABLE_MOTION_VECTORS
        m0_old += m_old[k][0] * w[k];
        m1_old += m_old[k][1] * w[k];
        m2_old += m_old[k][2] * w[k];
#endif
    }

    v_model o;
	
    o.P = skinning_pos(v.P, m0, m1, m2);
    o.N = skinning_dir(v.N.xyz, m0.xyz, m1.xyz, m2.xyz);
    o.T = skinning_dir(v.T.xyz, m0.xyz, m1.xyz, m2.xyz);
    o.B = skinning_dir(v.B.xyz, m0.xyz, m1.xyz, m2.xyz);
	
    o.tc = v.tc;

#ifndef DISABLE_MOTION_VECTORS
    o.P_old = skinning_pos(v.P, m0_old, m1_old, m2_old);
#endif

    return o;
}

v_model skinning_8(v_model_skinned_8 v)
{
    float4 ind0 = unpack_D3DCOLOR(v.ind0);
    float4 ind1 = unpack_D3DCOLOR(v.ind1);

    float id[8];
    id[0] = ind0.x * 765 + 0.3;
    id[1] = ind0.y * 765 + 0.3;
    id[2] = ind0.z * 765 + 0.3;
    id[3] = ind0.w * 765 + 0.3;
    id[4] = ind1.x * 765 + 0.3;
    id[5] = ind1.y * 765 + 0.3;
    id[6] = ind1.z * 765 + 0.3;
    id[7] = ind1.w * 765 + 0.3;

    float w[8];
    w[0] = v.N.w;
    w[1] = v.T.w;
    w[2] = v.B.w;
    w[3] = v.w3_6.x;
    w[4] = v.w3_6.y;
    w[5] = v.w3_6.z;
    w[6] = v.w3_6.w;
    
    w[7] = max(0.0, 1.0f - w[0] - w[1] - w[2] - w[3] - w[4] - w[5] - w[6]);

    float total_w = w[0] + w[1] + w[2] + w[3] + w[4] + w[5] + w[6] + w[7];
    if (total_w > 0.0)
    {
        w[0] /= total_w; w[1] /= total_w; w[2] /= total_w; w[3] /= total_w;
        w[4] /= total_w; w[5] /= total_w; w[6] /= total_w; w[7] /= total_w;
    }

    float4 m0 = 0, m1 = 0, m2 = 0;
#ifndef DISABLE_MOTION_VECTORS
    float4 m0_old = 0, m1_old = 0, m2_old = 0;
#endif

    [unroll]
    for (int i = 0; i < 8; ++i)
    {
        int idx = (int)id[i];
        
        if (idx >= 0 && idx < MAX_BONES_COUNT * 3) 
        {
            m0 += sbones_array[idx + 0] * w[i];
            m1 += sbones_array[idx + 1] * w[i];
            m2 += sbones_array[idx + 2] * w[i];

#ifndef DISABLE_MOTION_VECTORS
            m0_old += sbones_array_old[idx + 0] * w[i];
            m1_old += sbones_array_old[idx + 1] * w[i];
            m2_old += sbones_array_old[idx + 2] * w[i];
#endif
        }
        else
        {
            m0 += float4(1,0,0,0) * w[i];
            m1 += float4(0,1,0,0) * w[i];
            m2 += float4(0,0,1,0) * w[i];
        }
    }

    v_model o;
    o.P = skinning_pos(v.P, m0, m1, m2);
    o.N = skinning_dir(v.N.xyz, m0.xyz, m1.xyz, m2.xyz);
    o.T = skinning_dir(v.T.xyz, m0.xyz, m1.xyz, m2.xyz);
    o.B = skinning_dir(v.B.xyz, m0.xyz, m1.xyz, m2.xyz);
    o.tc = v.tc;

#ifndef DISABLE_MOTION_VECTORS
    o.P_old = skinning_pos(v.P, m0_old, m1_old, m2_old);
#endif

    return o;
}

#endif
