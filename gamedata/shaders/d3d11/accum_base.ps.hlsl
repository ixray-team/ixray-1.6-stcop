#include "common.hlsli"
#include "shadow.hlsli"

#include "metalic_roughness_light.hlsli"
#include "ScreenSpaceContactShadows.hlsl"
#include "light_beam.hlsli"


[earlydepthstencil] //LVutner: Force early-z
float4 main(p_volume I, float4 pos2d : SV_POSITION) : SV_Target
{
    IXRayGbuffer O = (IXRayGbuffer)NULL;
    GbufferUnpack((uint2)pos2d.xy, O);

    float4 Point = float4(Ldynamic_hud > 0 ? O.PointHud.xyz : O.Point.xyz, 1.0f);
#ifdef USE_LMAP
	// O.Point of a HUD pixel lies on the near plane, outside of the narrow start of the cone
	const bool IsHudPixel = Ldynamic_hud <= 0 && O.Depth < 0.02f;
	const float3 BeamPoint = IsHudPixel ? O.PointReal.xyz : Point.xyz;
#else
	const float3 BeamPoint = Point.xyz;

	// The small glow of a headlamp hangs at the eye: HUD pixels get only some of its parts, with straight edges between them
	const float HeadlampInvRadius2 = 0.4f;
	const float HeadlampDistance = 0.6f;
	[branch]
	if (Ldynamic_hud <= 0 && O.Depth < 0.02f && Ldynamic_pos.w > HeadlampInvRadius2 && length(Ldynamic_pos.xyz) < HeadlampDistance)
	{
		return 0.0f;
	}
#endif
	float3 LightDirection = normalize(O.PointReal.xyz - Ldynamic_pos.xyz);
	
#ifdef USE_LEGACY_LIGHT
    float3 Light = DirectLightLegacy(Ldynamic_color, LightDirection, O.Normal, O.View.xyz, O.Color, O.Material, O.Gloss);
#else
    float3 Light = DirectLight(Ldynamic_color, LightDirection, O.Normal, O.View.xyz, O.Color, O.Specular, O.Roughness);
#endif

    float3 Lightmap = GetLightAttention(BeamPoint - Ldynamic_pos.xyz, Ldynamic_pos.w, 2.0f);
#ifdef USE_LMAP
    [flatten]
    if (LightBeamEnabled())
    {
        Lightmap = LightBeamAttenuation(BeamPoint - Ldynamic_pos.xyz, Ldynamic_pos.w);
    }
#endif
    float NormalOffset = 0.025f;
#ifdef USE_SHADOW
    [flatten]
    if (Ldynamic_hud <= 0)
    {
        // Low resolution maps have texels wider than the fixed offset, so surfaces lit at a grazing angle shadow themselves
        float4 MapPoint = mul(m_shadow, Point);
        float TexelsPerUnit = length(m_shadow[0].xyz - m_shadow[3].xyz * (MapPoint.x / MapPoint.w)) * SMAP_size / max(MapPoint.w, EPS);
        NormalOffset = clamp(2.0f / max(TexelsPerUnit, EPS), NormalOffset, 0.12f);
    }
#endif
#ifdef USE_LMAP
    [flatten]
    if (LightBeamEnabled())
    {
        NormalOffset = LightBeamNormalOffset(Point.xyz - Ldynamic_pos.xyz, O.Normal);
    }
#endif
    Point.xyz = O.Normal * NormalOffset + Point.xyz;

    float4 PS = mul(m_shadow, Point);

#ifdef USE_SHADOW
    float LocalShadow = max(Ldynamic_hud, shadow_local(PS.xyz / PS.w));
#ifdef USE_LMAP
	[branch]
	if (IsHudPixel)
	{
	#ifdef USE_LMAPXFORM
		float2 TileUv = float2(dot(Point, m_lmap[0]), dot(Point, m_lmap[1])) / PS.w;
	#else
		float2 TileUv = PS.xy / PS.w;
	#endif
		// There is no shadow map outside of the tile of this light
		LocalShadow = PS.w > 0.0f && all(abs(TileUv - 0.5f) < 0.49f) ? LocalShadow : 1.0f;
	}
#endif
    Lightmap *= LocalShadow;

    #ifdef USE_HUD_SHADOWS
		[branch]
		if (O.Depth < 0.02f && dot(Lightmap.xyz, Light.xyz) > EPS_S)
		{
			Lightmap *= RayTraceContactShadow(I.tc.xy / I.tc.w, O.PointHud, LightDirection);
		}
    #endif
#endif

#if defined(USE_LMAP) || defined(USE_SMAP)
	Point = float4(O.Point.xyz, 1.0f);
#ifdef USE_LMAP
	Point.xyz = IsHudPixel ? BeamPoint : Point.xyz;
#endif
	PS = mul(m_shadow, Point);
#endif

#ifdef USE_SMAP
	Lightmap *= O.Depth > 0.02f ? s_mask.SampleLevel(smp_rtlinear, PS.xy / PS.w, 0.0f).xyz : 1.0f;
#endif

#ifdef USE_LMAP
    #ifdef USE_LMAPXFORM
		PS.x = dot(Point, m_lmap[0]);
		PS.y = dot(Point, m_lmap[1]);
    #endif
	
    [branch]
    if (LightBeamEnabled())
    {
        Lightmap *= LightBeamProfile(PS.xy / PS.w);
    }
    else
    {
        Lightmap *= GammaToLinear(s_lmap.SampleLevel(smp_rtlinear, PS.xy / PS.w, 0.0f).xyz);
    }
#endif
	
    return float4(Lightmap * Light, 0.0f);
}


