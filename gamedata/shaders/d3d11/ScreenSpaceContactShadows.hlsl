#ifndef screenspacecontactshadows_hlsl_included
#define screenspacecontactshadows_hlsl_included

#ifndef HUD_SHADOWS_STEPS
#define HUD_SHADOWS_STEPS 35
#endif

#ifndef HUD_SHADOWS_TRACE_LEN
	#define HUD_SHADOWS_TRACE_LEN 0.07f
#endif

float RayTraceContactShadow(float2 HPos, float2 TexCoord, float3 Point, float3 LightDir)
{
	Point.xyz *= 0.99f;
	LightDir *= min(Point.z, HUD_SHADOWS_TRACE_LEN);
	
    uint Frame = uint(uint(m_taa_jitter.w) % 32);

    if((Frame & 2u) != 0u) HPos = float2(-HPos.y, HPos.x);
    if((Frame & 1u) != 0u) HPos.x = -HPos.x;
	
    // http://extremelearning.com.au/unreasonable-effectiveness-of-quasirandom-sequences/#dither
    float Jit =  frac(HPos.x * 0.7548776662 + HPos.y * 0.56984029 + float(Frame) * 0.41421356);
	
	float4 StartProj = mul(m_P_hud, float4(Point, 1.0f)); StartProj.xyz /= StartProj.w;
	float4 EndProj = mul(m_P_hud, float4(Point - LightDir, 1.0f)); EndProj.xyz /= EndProj.w;
	
	StartProj.xy = StartProj.xy * float2(0.5f, -0.5f) + 0.5f; StartProj.z = HudViewportDepth(StartProj.z);
	EndProj.xy = EndProj.xy * float2(0.5f, -0.5f) + 0.5f; EndProj.z = HudViewportDepth(EndProj.z);
	
	LightDir = EndProj.xyz - StartProj.xyz;
	StartProj.xy = TexCoord.xy;
	
	float Len = GetMaxDirLength(StartProj.xyz, rcp(LightDir));
	
	LightDir *= min(1.0f, Len);
	LightDir *= rcp(HUD_SHADOWS_STEPS);
	
	float ContactShadow = 0.0f;	
	
	[loop]
	for (int i = 0; i < HUD_SHADOWS_STEPS; i+=2)
	{
		float2 inc = (Jit + float2(i, i + 1));
		float4 rt_coords = StartProj.xyxy + LightDir.xyxy * inc.xxyy;

		float2 rt_depth;
		rt_depth.x = s_position.SampleLevel(smp_rtlinear, rt_coords.xy, 0).x;
		rt_depth.y = s_position.SampleLevel(smp_rtlinear, rt_coords.zw, 0).x;

		float2 rt_z = StartProj.zz + LightDir.zz * inc.xy;
		
		[unroll]
		for(int j = 0; j < 2; j++)
		{
			if (!SceneCloser(rt_z[j], rt_depth[j]))
			{
				ContactShadow += 0.2f;
				
				if (ContactShadow >= 1.0f)
				{
					break;
				}
			}
		}
	}
	
	return 1.0f - saturate(ContactShadow);
}
#endif

