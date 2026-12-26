#include "common.hlsli"
#include "sload.hlsli"
#include "hud_raindrops.hlsli"
#include "shadow.hlsli"

#ifdef USE_OFFSCREEN_REFLECTIONS
	#define USE_VIEW_REFLECTIONS
#endif

#include "metalic_roughness_light.hlsli"
#include "metalic_roughness_ambient.hlsli"

#ifdef WINDOW_LIGHT_LIMIT
#include "car_glass_raindrops.hlsli"

// Drop size on vehicle glass: lower values give larger drops (weapons use kHudRainUvScale = 1.25).
static const float kCarGlassRainUvScale = 0.4f;

cbuffer cb_window_lights : register(b6)
{
	float4 WindowLightData[1 + 3 * WINDOW_LIGHT_LIMIT]; // count/rain amount/rain time/procedural drops, then position/invRange², color/specular, axis/cosOuter
	float4 DryGlassMin, DryGlassMax;
};
#endif

	
#ifndef USE_LENGTH_BUFFER
	#define OutStructure IXRayForward
#else
	#define OutStructure IXRayVSLRGBuffer
#endif

void main(p_bumped_new I, out OutStructure O)
{
    O = (OutStructure)0;
    IXRayMaterial M = (IXRayMaterial)NULL;

    M.Sun = I.tcdh.w;
    M.Hemi = I.tcdh.z;
	
    M.Depth = I.position.z;
    M.Point = I.position.xyz;

#ifdef USE_HUD_RAINDROPS
    HudRainDrops hudRain = HudRain_Evaluate(I.drops_basis.xyz, I.drops_basis.w);
    HudRain_OffsetColorUv(I.tcdh.xy, hudRain);
#elif defined(WINDOW_LIGHT_LIMIT)
    // Drops stick to the glass in bind pose, so they follow opened doors. Side windows get
    // them too, less densely than the windshield.
    float glassFacing = abs(I.drops_basis.w) * 0.6f + 0.4f;
    bool dashboard = all(I.drops_basis.xyz > DryGlassMin.xyz) && all(I.drops_basis.xyz < DryGlassMax.xyz);
    HudRainDrops glassRain;
    [branch]
    if (WindowLightData[0].w > 0.5f)
    {
        glassRain = CarGlassRain_EvaluateProcedural(I.drops_basis.xyz, glassFacing, WindowLightData[0].y, WindowLightData[0].z);
    }
    else
    {
        glassRain = CarGlassRain_EvaluateTexture(I.drops_basis.xyz, glassFacing, WindowLightData[0].y, WindowLightData[0].z, kCarGlassRainUvScale);
    }
    if (dashboard)
        glassRain = (HudRainDrops)0;
#endif

    SloadNew(I, M);
	
#if defined(USE_LENGTH_BUFFER) && defined(USE_AREF)
	clip(M.Color.w - def_aref);
	
    #ifdef USE_DXT1_HACK
		M.Color.xyz *= M.Color.w > 0.0f ? rcp(M.Color.w) : 0.0f;
    #endif
#endif

#if defined(USE_BUMP) || defined(USE_TDETAIL_BUMP)
    M.Normal = mul(float3x3(I.M1, I.M2, I.M3), M.Normal);
#else
	M.Normal = float3(I.M1.z, I.M2.z, I.M3.z);
#endif

    M.Normal = normalize(M.Normal);

#ifdef USE_HUD_RAINDROPS
#if defined(USE_BUMP) || defined(USE_TDETAIL_BUMP)
    HudRain_Perturb(M.Normal, hudRain, HudRain_NormalScale(true), M.Point);
#else
    HudRain_Perturb(M.Normal, hudRain, HudRain_NormalScale(false), M.Point);
#endif
    HudRain_Wet(M, hudRain);
#elif defined(WINDOW_LIGHT_LIMIT)
    HudRain_Perturb(M.Normal, glassRain, 3.0f, M.Point);
    HudRain_Wet(M, glassRain);
    // A drop refracts the bright sky above it: lighten it instead of darkening the tinted glass,
    // and add only a little opacity so the scene stays visible through it.
    float dropMask = saturate(glassRain.coverage * 2.0f);
    M.Color.xyz = lerp(M.Color.xyz, max(M.Color.xyz, 0.3f), dropMask);
    M.Color.w = lerp(M.Color.w, max(M.Color.w, 0.2f), dropMask);
#endif

#ifdef USE_LM_HEMI
    float4 hs = s_hemi.Sample(smp_rtlinear, I.tcdh.zw);

    M.Sun = get_sun(hs);
    M.Hemi = get_hemi(hs);
#endif

    M.Sun = saturate(M.Sun * 2.0f);

#ifdef USE_LEGACY_LIGHT
	M.Material = L_material.w;
#else
    M.Color.xyz = GammaToLinear(M.Color.xyz);
	M.Specular = M.Specular * M.Specular * 0.16f;
#endif
	
	float3 LightDir = mul((float3x3)m_V, L_sun_dir_w.xyz);
	
#ifndef USE_R2_STATIC_SUN
	float4 Point = float4(M.Point.xyz, 1.f);
	
	#ifdef USE_LENGTH_BUFFER
		Point.xyz += M.Normal * 0.05f;
	#else
		Point.xyz += M.Normal * 0.025f;
	#endif
	
	Point.xyz = mul(m_invV, Point).xyz;

	int cascade_index;
	float3 smap_texcoord;
	
	bool is_in_bounds = calc_cascades(Point.xyz, m_shadow_sun, cascade_index, smap_texcoord);

	float Shadow = 1.0;

	if(is_in_bounds)
	{
		Shadow = pcf_3x3(s_smap_sun, smp_smap, smap_texcoord, float2(SMAP_size, 1.0 / SMAP_size), 0.0, cascade_index);
	}

	if (cascade_index >= 2 && (SunCacheParams.x == 0.0f || is_in_bounds))
	{
		float3 Factor = smoothstep(0.499f, 0.498f, abs(smap_texcoord - 0.5f));
		float Fade = Factor.x * Factor.y * Factor.z;

		float FarShadow = saturate(M.Hemi * 8.0f - 2.0f);
		Shadow = lerp(FarShadow, Shadow, Fade);
	
#ifdef USE_LENGTH_BUFFER
		float3 FlatNormal = normalize(cross(ddx(M.Point.xyz), ddy(M.Point.xyz)));
		Shadow *= step(0.0f, dot(FlatNormal, -LightDir));
#endif
	}
	
	M.Sun = Shadow;
#endif

	float4 LightColor = float4(L_sun_color.xyz, 0.5f);
	
	float ViewLength = length(M.Point);
	float3 View = M.Point.xyz * rcp(ViewLength);
	
	#ifndef USE_LEGACY_LIGHT
		float3 Diffuse = M.Color.xyz * float(1.0f - M.Metalness);
		float3 Specular = lerp(M.Specular, M.Color.xyz, M.Metalness);
		
		float3 Light = GammaToLinear(M.Sun) * DirectLight(LightColor, mul((float3x3)m_V, L_sun_dir_w.xyz), M.Normal, View, Diffuse, Specular, M.Roughness);
		float3 Ambient = GammaToLinear(M.AO) * AmbientLighting(View, M.Normal, Diffuse, Specular, M.Roughness, M.Hemi);
	#else
		float3 Light = M.Sun * DirectLightLegacy(LightColor, mul((float3x3)m_V, L_sun_dir_w.xyz), M.Normal, View, M.Color.xyz, M.Material, M.Gloss);
		float3 Ambient = AmbientLightingLegcay(View, M.Normal, M.Color.xyz, M.Material, M.Gloss, M.Hemi);
	#endif
	
#ifdef WINDOW_LIGHT_LIMIT
	[loop]
	for (int Index = 0; Index < (int)WindowLightData[0].x; ++Index)
	{
		float4 PosRange = WindowLightData[1 + 3 * Index];
		float3 Ray = M.Point - PosRange.xyz;
		float Attenuation = GetLightAttention(Ray, PosRange.w, 2.0f);
		if (Attenuation <= 0.0f)
		{
			continue;
		}

		float3 LocalLightDir = Ray * rsqrt(max(dot(Ray, Ray), 1e-12f));
		float4 Spot = WindowLightData[3 + 3 * Index];
		if (Spot.w >= 0.0f)
		{
			float Edge = dot(Spot.xyz, LocalLightDir) - Spot.w;
			if (Edge <= 0.0f)
			{
				continue;
			}
			Attenuation *= saturate(Edge / max(0.2f * (1.0f - Spot.w), 1e-5f));
		}
		float4 Color = WindowLightData[2 + 3 * Index];
	#ifndef USE_LEGACY_LIGHT
		Light += Attenuation * DirectLight(Color, LocalLightDir, M.Normal, View, Diffuse, Specular, M.Roughness);
	#else
		Light += Attenuation * DirectLightLegacy(Color, LocalLightDir, M.Normal, View, M.Color.xyz, M.Material, M.Gloss);
	#endif
	}
#elif defined(FORWARD_LIGHT)
	float3 LocalLightDir = normalize(M.Point - L_model_light_dir.xyz);
	
	#ifndef USE_LEGACY_LIGHT
		Light += DirectLight(L_model_light_color, LocalLightDir, M.Normal, View, Diffuse, Specular, M.Roughness);
	#else
		Light += DirectLightLegacy(L_model_light_color, LocalLightDir, M.Normal, View, M.Color.xyz, M.Material, M.Gloss);
	#endif
#endif
	
#ifdef USE_LENGTH_BUFFER	
	#ifdef USE_LM_HEMI
		float3 Lmap = s_lmap.Sample(smp_rtlinear, I.tcdh.zw).xyz;
	#else
		float3 Lmap = I.lmap;
	#endif
	
	#ifndef USE_LEGACY_LIGHT
		Light += 1.6f * DirectLight(Lmap.xyzy, View, M.Normal, View, Diffuse, Specular, M.Roughness);
	#else
		Light += 1.6f * DirectLightLegacy(Lmap.xyzy, View, M.Normal, View, M.Color.xyz, M.Material, M.Gloss);
	#endif
#endif
	
    O.Color.xyz = Ambient + Light.xyz;

#ifndef USE_LENGTH_BUFFER
    O.Color.w = M.Color.w;
	
    float Fog = saturate(ViewLength * fog_params.w + fog_params.x);
    O.Color = lerp(O.Color, GammaToLinear(fog_color), Fog * Fog);
	
	#ifndef DISABLE_MOTION_VECTORS
		O.Velocity.xy = I.hpos_curr.xy / I.hpos_curr.w - I.hpos_old.xy / I.hpos_old.w;
		O.Velocity.zw = saturate(M.Color.w * 2.0f - 1.0f);
	#endif
	
	#if defined(ALLOW_WBOIT_TRANSPARENCY) && defined(USE_WBOIT_TRANSPARENCY)
		WboitBufferPack(O, M.Point);
	#endif
#else
	O.Length = ViewLength;
#endif
}
