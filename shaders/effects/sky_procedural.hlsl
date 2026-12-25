/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Shaders
***************************************************************************************
* Anyone may use, copy, modify and distribute this shader file, changed or
* unchanged, as part of the IX-Ray engine, its games and their modifications.
* It may not be sold on its own.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of this file.
**************************************************************************************/
// The sky of r_sky_model procedural over the box of effects\sky.hlsl, which stands unturned: a point of it is a way of
// the world
#include "common\common.hlsli"

#define SKY_READS
TextureCube s_sky0 : register(t25);
TextureCube s_sky1 : register(t26);
Texture2D<float4> s_sky_view : register(t28);
#include "common\sky_common.hlsli"

struct v2p
{
    float3 p : TEXCOORD0;

#ifndef DISABLE_MOTION_VECTORS
    float4 hpos_curr : TEXCOORD1;
    float4 hpos_old : TEXCOORD2;
#endif

    float4 hpos : SV_POSITION;
};

void vs_main(PULL_INPUT, out v2p o)
{
    float4 P = float4(PullRing(VertexId).P, 1.0f);
    o.hpos = mul(m_WVP, P);
    o.p = P.xyz;

#ifndef DISABLE_MOTION_VECTORS
    o.hpos_curr = o.hpos;
    o.hpos_old = mul(m_WVP_old, P);
#endif

    o.hpos.xy += m_taa_jitter.xy * o.hpos.w;
}

struct sky
{
    float4 Color : SV_Target0;
#ifndef DISABLE_MOTION_VECTORS
    float2 Velocity : SV_Target1;
#endif
};

void ps_main(in v2p I, out sky O)
{
    O.Color = float4(DitherR11G11B10(sky_light(normalize(I.p)), I.hpos.xy), 0.0f);

#ifndef DISABLE_MOTION_VECTORS
    O.Velocity = I.hpos_curr.xy / I.hpos_curr.w - I.hpos_old.xy / I.hpos_old.w;
#endif
}
