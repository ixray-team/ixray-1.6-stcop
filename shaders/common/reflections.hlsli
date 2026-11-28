#ifndef reflections_h_2134124_inc
#define reflections_h_2134124_inc

// Screen Space Sky Reflections off
#define SKYBLED_FADE
#define USE_BASE_HUD_REFLECTIONS

#define USE_VASYAN_CUTOFF

// Pixel whose ray is stored in texel Texel of the sslr_render targets. Half resolution traces one pixel of every 2x2 quad,
// the pick rotates each frame (Stachowiak, SIGGRAPH 2015), and the results stay packed in the top-left quarter
uint2 SslrTracedPixel(uint2 Texel)
{
#ifdef USE_SSLR_HQ
	return Texel;
#else
	static const uint2 QuadPick[4] = { uint2(0, 0), uint2(1, 1), uint2(1, 0), uint2(0, 1) };
	return Texel * 2 + QuadPick[uint(m_taa_jitter.w) % 4];
#endif
}


float3 gbuf_unpack_position(float2 uv)
{
	float4 Point = float4
	(
		uv,	s_position.SampleLevel(smp_rtlinear, ViewToTarget(uv), 0).x, 1.0f
	);
	
	Point.x = Point.x * 2.0f - 1.0f;
	Point.y = 1.0f - Point.y * 2.0f;
	
	Point = mul(m_invP, Point);
    return Point.xyz / Point.w;
}

float2 gbuf_unpack_uv(float3 position)
{
	float4 Point = mul(m_P, float4(position, 1.0f));
	Point.xy = Point.xy * float2(0.5f, -0.5f) * rcp(Point.w) + 0.5f;
	
    return saturate(Point.xy);
}

#define SSLR_STEPS 20
#define MAX_FIND_STEP 4

float BinaryRefinement(inout float3 EndProj, float3 Reflect)
{
	float HitDepth = 0.0f;
	
	[unroll]
	for(int i = 0; i < MAX_FIND_STEP; ++i)
	{
		HitDepth = s_env_dist.SampleLevel(smp_nofilter, EndProj.xyz, 0).x;
		HitDepth *= HitDepth;
		
		Reflect *= 0.5f;
		EndProj += dot(EndProj, EndProj) > HitDepth ? -Reflect : Reflect;
	}
	
	HitDepth = s_env_dist.SampleLevel(smp_nofilter, EndProj.xyz, 0).x;
	HitDepth *= HitDepth;
	
	return HitDepth;
}

float BinaryRefinementHUD(inout float3 EndProj, float3 Reflect)
{
	float HitDepth = 0.0f;
	
	[unroll]
	for(int i = 0; i < MAX_FIND_STEP; ++i)
	{
		HitDepth = s_position.SampleLevel(smp_nofilter, ViewToTarget(EndProj.xy), 0).x;
		
		Reflect *= 0.5f;
		EndProj += EndProj.z > HitDepth ? -Reflect : Reflect;
	}
	
	HitDepth = s_position.SampleLevel(smp_nofilter, ViewToTarget(EndProj.xy), 0).x;
	
	return HitDepth;
}

#define VSLR_STEPS 12
#define VSLR_GROWTH 1.5f

float4 FastViewReflections(float3 Point, float3 Reflect, float LStart, float Noise)
{
	// NOTE(vertver): temporal reprojection fix
	Point = mul(m_probe, float4(Point, 1.0f));
	Reflect = mul((float3x3)m_probe, Reflect);

	float DistanceS = dot(Point, Point);
	float Range = fog_params.z - sqrt(DistanceS) - LStart;

	if (DistanceS >= fog_params.z * fog_params.z || Range <= 0.0f)
	{
		return float4(Reflect, 0.0f);
	}

	float Scale = Range / (pow(VSLR_GROWTH, VSLR_STEPS) - 1.0f);
	float Growth = pow(VSLR_GROWTH, Noise);

	float3 SamplePoint = Point;
	float L = LStart + 0.011f;
	float PrevL = L;

	float Delta = 0.0f;
	float OldDelta = 0.0f;
	float SampleHitPointLen = 0.0f;
	float MaxLen = 0.0f;
	bool Valid = false;
	bool Fade = false;

	[loop]
	for (uint i = 0; i < VSLR_STEPS; ++i)
	{
		float NextL = LStart + 0.011f + Scale * (Growth - 1.0f);
		Growth *= VSLR_GROWTH;

		float3 CurrentSample = Point + Reflect * NextL;
		float CurrentSampleLen = s_env_dist.SampleLevel(smp_nofilter, CurrentSample, 0).x;
		CurrentSampleLen *= CurrentSampleLen;

		PrevL = L;
		L = NextL;
		SamplePoint = CurrentSample;
		SampleHitPointLen = CurrentSampleLen;
		Valid = true;

		MaxLen = max(MaxLen, SampleHitPointLen);
		Delta = dot(SamplePoint, SamplePoint) - SampleHitPointLen;

		[branch]
		if (Delta > 0 && OldDelta <= 0)
		{
			float3 JReflect = Reflect * (L - PrevL) * 0.5f;
			float3 HitPoint = SamplePoint - JReflect;
			float HitLen = BinaryRefinement(HitPoint, JReflect);
			float HitDist = sqrt(HitLen);

			bool OnSurface = abs(length(HitPoint) - HitDist) < 0.25f + 0.02f * HitDist;

			// Far behind a surface nearer the eye than the origin the ray passes behind an object between them (a pole);
			// far behind one no nearer it is inside a wall: going on, the ray came out through windows to the sky and
			// chimneys the eye sees there, and every pane copied them
			[branch]
			if (OnSurface || SampleHitPointLen >= DistanceS)
			{
				SamplePoint = OnSurface ? HitPoint : SamplePoint;
				SampleHitPointLen = OnSurface ? HitLen : SampleHitPointLen;
				Fade = true;
				break;
			}
		}

		OldDelta = Delta;
	}

	SamplePoint = normalize(SamplePoint) * sqrt(SampleHitPointLen);
	MaxLen = Fade ? 1.0f : (Valid ? 1.0f - saturate(2.5f * sqrt(MaxLen) * fog_params.w + fog_params.x) : 0.0f);

	return float4(mul(SamplePoint - m_probe._14_24_34, (float3x3)m_probe), MaxLen);
}

// March offset of a pixel (interleaved gradient noise): fixed in screen space without TAA, a new one every frame with it
float SslrPixelNoise(float2 HPos)
{
	HPos += m_taa_jitter.z < 0.0f ? 0.0f : 5.588238f * float(uint(m_taa_jitter.w) % 64);
	return frac(52.9829189f * frac(dot(HPos, float2(0.06711056f, 0.00583715f))));
}

// Noise shifts every sample of the ray by the same share of its step: a per-step random length hits or misses thin geometry
// per pixel and reshuffles whenever the ray moves
float4 FastViewReflectionsSSR(float3 Point, float3 Reflect, bool is_hud, float Noise)
{
	float4 StartProj, EndProj;
	float3 ReflectBase = Reflect;
	
	float Step = rcp(SSLR_STEPS + 1);
	bool Fade = false;

	if(is_hud) 
	{
		StartProj = mul(m_P_hud, float4(Point, 1.0f)); StartProj.xyz /= StartProj.w;
		EndProj = mul(m_P_hud, float4(Point + Reflect * Point.z, 1.0f)); EndProj.xyz /= EndProj.w;
		
		StartProj.z *= 0.02f;
		EndProj.z *= 0.02f;
	} 
	else 
	{
		StartProj = mul(m_P, float4(Point, 1.0f)); StartProj.xyz /= StartProj.w;
		EndProj = mul(m_P, float4(Point + Reflect * Point.z, 1.0f)); EndProj.xyz /= EndProj.w;
	}
	
	Reflect = EndProj.xyz - StartProj.xyz;
	
	StartProj.xy = StartProj.xy * float2(0.5f, -0.5f) + 0.5f;
	Reflect.xy = Reflect.xy * float2(0.5f, -0.5f);
	
	Reflect.xyz = normalize(Reflect.xyz);
	Step *= GetMaxDirLength(StartProj.xyz, rcp(Reflect));
	
	float L = 0.001f;
	
	float StepScale = 1.21f;
	Step *= 0.1f * pow(StepScale, Noise - 0.5f);
	
	float Delta = 0.0f;
	float OldDelta = 0.0f;
	
	[loop]
	for(uint i = 0; i < SSLR_STEPS; ++i)
	{
		float JStep = Step;
		L += JStep;
		
		Step *= StepScale;
		
		EndProj.xyz = StartProj.xyz + Reflect * L;
		
		float HitDepth = s_position.SampleLevel(smp_nofilter, ViewToTarget(EndProj.xy), 0).x;		
		Delta = EndProj.z - HitDepth;
		
		if(!GetBorderAtten(EndProj.xy))
		{
			return 0.0f;
		}
		
		if (Delta > 0 && OldDelta <= 0 && (is_hud || HitDepth > 0.02f))
		{
			float3 JReflect = Reflect * JStep * 0.5f;
			EndProj.xyz -= JReflect;
			
			HitDepth = BinaryRefinementHUD(EndProj.xyz, JReflect);
			
			float RayZ = GbufferGetViewZ(EndProj.z);
		 	Fade = is_hud || abs(GbufferGetViewZ(HitDepth) - RayZ) < 0.03f * RayZ + 0.1f;
			EndProj.z = HitDepth;

			if (Fade)
			{
				break;
			}
		}
#ifdef USE_OFFSCREEN_REFLECTIONS
		else if(!is_hud && HitDepth < 0.02f)
		{
			return 0.0f;
		}
#endif
		OldDelta = Delta;
	}
	
	if(is_hud)
	{
		Fade = Fade && EndProj.z < 0.02f;
	
#ifdef USE_BASE_HUD_REFLECTIONS
		if(!Fade && ReflectBase.z > 0.0f) 
		{
			EndProj = mul(m_P, float4(ReflectBase, 1.0f)); EndProj.xyz /= EndProj.w;
			EndProj.xy = EndProj.xy * float2(0.5f, -0.5f) + 0.5f;
			EndProj.xy = saturate(EndProj.xy);
			
			EndProj.z = s_position.SampleLevel(smp_nofilter, ViewToTarget(EndProj.xy), 0).x;
			Fade = GetBorderAtten(EndProj.xy) && EndProj.z > 0.02f && EndProj.z < 1.0f;
		}
#endif
	}
	else
	{
		Fade = Fade && EndProj.z < 1.0f && EndProj.z > 0.02f;
	}
	
	float3 ReflPoint = GbufferGetPointRealUnjitter(EndProj.xy, EndProj.z);
	return float4(ReflPoint, Fade);
}

#include "common\hiz_trace.hlsli"

// VslrStart: view-space length along the ray from which the cube march has to continue, -1 when the trace reached the sky
float4 HiZTraceSSR(float3 Point, float3 Reflect, uint MaxIterations, out float VslrStart)
{
	float4 Hit = HiZTrace(Point, Reflect, MaxIterations, VslrStart);
	return float4(GbufferGetPointRealUnjitter(Hit.xy, Hit.z), Hit.w);
}

float4 ScreenSpaceLocalReflections(float3 Point, float3 Reflect, bool MatchProbe, float Noise)
{
    float Fade = saturate(dot(Reflect, normalize(Point)) * 4.0f);
    if (Fade < 0.001f)
    {
       return 0.0f;
    }

    float4 Hit = FastViewReflectionsSSR(Point, Reflect, false, Noise);
    Fade *= Hit.w;

    if (Fade <= 0.0f)
    {
       return 0.0f;
    }

    float3 HitPos = Hit.xyz;
    Fade *= step(-0.4f, length(HitPos) - length(Point));

    float2 ReflUV = gbuf_unpack_uv(HitPos);
    float Attention = GetBorderAtten(ReflUV, 0.125f);

	float4 PrevSpecularUV = mul(m_VP_old, float4(mul(m_invV, float4(HitPos.xyz, 1.0f)).xyz, 1.0f));
	ReflUV.xy = PrevSpecularUV.xy / PrevSpecularUV.w * float2(0.5f, -0.5f) + 0.5f;
	
#ifndef USE_OFFSCREEN_REFLECTIONS
    Fade *= min(Attention, GetBorderAtten(ReflUV, 0.125f));
#else
    Fade *= min(Attention, GetBorderAtten(ReflUV, 0.025f));
#endif
	
#ifdef SKYBLED_FADE
    float Fog = saturate(length(HitPos.xyz) * fog_params.w + fog_params.x);
    Fade *= 1.f - Fog * Fog;
#endif

    float3 Color = s_image.SampleLevel(smp_rtlinear, ReflUV, 0).xyz;
#ifdef USE_OFFSCREEN_REFLECTIONS
	if (MatchProbe)
	{
		uint2 size;
		s_env_dist.GetDimensions(size.x, size.y);

		float2 coord = 0.5f * float2(m_P._11, m_P._22) / float(size.x);
		float3 s0 = s_image.SampleLevel(smp_rtlinear, ReflUV + coord, 0).xyz;
		float3 s1 = s_image.SampleLevel(smp_rtlinear, ReflUV - coord, 0).xyz;
		float3 s2 = s_image.SampleLevel(smp_rtlinear, ReflUV + float2(coord.x, -coord.y), 0).xyz;
		float3 s3 = s_image.SampleLevel(smp_rtlinear, ReflUV + float2(-coord.x, coord.y), 0).xyz;

		Color = 0.25f * (s0 + s1 + s2 + s3);
	}
#endif
	Color = clamp(Color, 0.0f, 20.0f);
	
    return float4(Color, Fade);
}
#endif

