#ifndef SHARED_COMMON_H
#define SHARED_COMMON_H

uniform float3x4 m_W;
uniform float3x4 m_V;
uniform float4x4 m_P;
uniform float3x4 m_WV;
uniform float4x4 m_VP;
uniform float4x4 m_WVP;
uniform float4 timers;
uniform float4 fog_plane;
uniform float4 fog_params; // (-near / (far - near), near, far, 1 / (far - near))
uniform float4 fog_color;
uniform float3 L_sun_color;
uniform float3 L_sun_dir_w;
uniform float3 L_sun_dir_e;
uniform float4 L_hemi_color;
uniform float4 L_ambient; // L_ambient.w = skynbox-lerp-factor
uniform float3 eye_position;
uniform float3 eye_direction;
uniform float3 eye_normal;
uniform float4 dt_params;

//GUNSLINGER**************************//
uniform	float4 		m_hud_params;
//uniform	float4		screen_res;
uniform	float4		m_zoom_deviation;
uniform	float4 		m_actor_params;
uniform	float4 		m_affects;
uniform	float4 		m_timearrow;
uniform	float4 		m_timearrow2;
uniform	float4 		m_digiclock;
//************************************//

float3 unpack_normal(float3 v)
{
    return 2.0f * v - 1.0f;
}
float3 unpack_bx2(float3 v)
{
    return 2.0f * v - 1.0f;
}
float3 unpack_bx4(float3 v)
{
    return 4.0f * v - 2.0f;
}

float2 unpack_tc_base(float2 tc, float du, float dv)
{
    return (tc.xy + float2(du, dv)) * (32.f / 32768.f);
}

float2 unpack_tc_lmap(float2 tc)
{
    return tc * (1.f / 32768.f);
} // [-1  .. +1 ]

float calc_cyclic(float x)
{
    float f = 1.4142f * sin(x * 3.14159f);
    return f * f - 1.0f;
}

float2 calc_xz_wave(float2 dir2D, float frac)
{
    return dir2D * frac;
}

#endif
