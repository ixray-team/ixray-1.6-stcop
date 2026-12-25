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
// The flares of the sun and its gradient, laid over the finished frame: as much of them as the clouds leave of the sun
#include "common\common.hlsli"
#include "common\cloud_taken.hlsli"

float4 ps_main(p_TL I) : SV_Target
{
    float4 colour = s_base.Sample(smp_base, I.Tex0) * I.Color;
    colour.a *= 1.0f - cloud_taken(cloud_sun_way.xyz);
    return colour;
}
