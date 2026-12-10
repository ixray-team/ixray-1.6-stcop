#include "common.hlsli"

uniform	float4 		m_affects;

struct 	v2p
{
 	float2 	tc0: 		TEXCOORD0;	// base
 	float3 	tc1: 		TEXCOORD1;	// environment
  	float4	c0:			COLOR0;		// sun.(fog*fog)
};

Texture2D 	s_vp2;
Texture2D 	s_load;

float4 SamplePdaUI(float2 UV, float2 MeshUV)
{
	float2 StepX = ddx(MeshUV);
	float2 StepY = ddy(MeshUV);
	float2 OffsetA = (3.0f * StepX + StepY) * 0.125f;
	float2 OffsetB = (3.0f * StepY - StepX) * 0.125f;

	float4 Color = s_vp2.SampleLevel(smp_rtlinear, UV + OffsetA, 0);
	Color += s_vp2.SampleLevel(smp_rtlinear, UV - OffsetA, 0);
	Color += s_vp2.SampleLevel(smp_rtlinear, UV + OffsetB, 0);
	Color += s_vp2.SampleLevel(smp_rtlinear, UV - OffsetB, 0);
	return Color * 0.25f;
}

float4 problems_main(p_bumped_new I)
{
    // Получаем базовые UV-координаты из tcdh.xy
    float2 base_uv = I.tcdh.xy;
    
    // Узкая полоска искажений
    float problems = frac(timers.z * 5 * (1 + 2 * m_affects.x));    
    base_uv.x += (m_affects.x > 0.09 && base_uv.y > problems - 0.01 && base_uv.y < problems) ? 
                 sin((base_uv.y - problems) * 5 * m_affects.y) : 0;

    // Широкая полоска искажений    
    problems = cos((frac(timers.z * 2) - 0.5) * 3.1416) * 2 - 0.8;
    float AMPL = 0.13;
    base_uv.x -= (m_affects.x > 0.15 && base_uv.y > problems - AMPL && base_uv.y < problems + AMPL) ? 
                 cos(4.71 * (base_uv.y - problems) / AMPL) * sin(frac(timers.z) * 6.2831 * 90) * 0.02 * 
                 (AMPL - abs(base_uv.y - problems)) / AMPL : 0;        
    
    // Тряска влево-вправо в финальной стадии
    base_uv.x += (m_affects.x > 0.38) ? (m_affects.y - 0.5) * 0.04 : 0;    
    
    // Выбор текстуры в зависимости от состояния эффекта
    float4 t_vp2 = (m_affects.x < 0.27) ? 
                   SamplePdaUI(base_uv, I.tcdh.xy) :
                   s_base.Sample(smp_base, base_uv);  
    
    // Шум при выбросе
    float noise = get_noise(base_uv * timers.z) * m_affects.x * m_affects.x * 20;        
    t_vp2.r += noise;
    t_vp2.g += noise;
    t_vp2.b += noise;

    // Отключение экрана
    t_vp2.rgb = (m_affects.x > 0.41) ? 0 : t_vp2.rgb;

    return t_vp2;
}

float4 loading_main( p_bumped_new I )
{
    float4 t_load = s_load.Sample ( smp_base, I.tcdh.xy);
	return t_load;
}

void main(p_bumped_new I, out IXRayForward O)
{
    float4 final = 1.0f;

    [branch]
    if (m_affects.a > 0 && m_affects.x >= 0.08)
    {
        final.xyz = loading_main(I).xyz;
    }
    else
    {
        final.xyz = problems_main(I).xyz;
    }

	float AmbientLight = smoothstep(0.0f, 0.0375f, L_material.x);
	float ScreenBrightness = lerp(0.55f, 0.8f, AmbientLight);
	final.xyz = detonemap(final.xyz * ScreenBrightness);
    
	O.Color = final;
	O.Reactive = 0.0f;

#ifndef DISABLE_MOTION_VECTORS
	O.Velocity.xy = I.hpos_curr.xy / I.hpos_curr.w - I.hpos_old.xy / I.hpos_old.w;
	O.Velocity.zw = 1.0f;
#endif
}
