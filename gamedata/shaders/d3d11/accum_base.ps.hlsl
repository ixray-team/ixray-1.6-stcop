#include "common.hlsli"
#include "shadow.hlsli"

#include "metalic_roughness_light.hlsli"
#include "ScreenSpaceContactShadows.hlsl"

#ifdef USE_LMAP
#include "light_beam.hlsli"
#endif

uniform float4 m_lmap[2];
uniform float4 m_lmap_w;
uniform int Ldynamic_hud;

#if defined(USE_LMAP) && (defined(USE_SHADOW) || defined(USE_SMAP))
uniform float4 m_shadow_tile;

bool IsInsideSpotShadow(float4 Projected)
{
    return Projected.w > EPS_S && Projected.z >= 0.0f && Projected.z <= Projected.w &&
        all(Projected.xy >= m_shadow_tile.xy * Projected.w) && all(Projected.xy <= m_shadow_tile.zw * Projected.w);
}
#endif

[earlydepthstencil] //LVutner: Force early-z
float4 main(p_volume I, float4 pos2d : SV_POSITION) : SV_Target
{
    IXRayGbuffer O = (IXRayGbuffer)NULL;
    GbufferUnpack((uint2)pos2d.xy, O);

    float4 Point = float4(Ldynamic_hud > 0 ? O.PointHud.xyz : O.Point.xyz, 1.0f);
	float3 LightDirection = normalize(O.PointReal.xyz - Ldynamic_pos.xyz);
	
#ifdef USE_LEGACY_LIGHT
    float3 Light = DirectLightLegacy(Ldynamic_color, LightDirection, O.Normal, O.View.xyz, O.Color, O.Material, O.Gloss);
#else
    float3 Light = DirectLight(Ldynamic_color, LightDirection, O.Normal, O.View.xyz, O.Color, O.Specular, O.Roughness);
#endif

    float3 Lightmap = GetLightAttention(Point.xyz - Ldynamic_pos.xyz, Ldynamic_pos.w, 2.0f);
    float4 PS = mul(m_shadow, Point);
    float2 ShadowUV = PS.xy / PS.w;
    float3 ShadowGradX = (m_shadow[0].xyz - ShadowUV.x * m_shadow[3].xyz) / PS.w;
    float3 ShadowGradY = (m_shadow[1].xyz - ShadowUV.y * m_shadow[3].xyz) / PS.w;
    float ShadowTexelWorld = 1.0f / (SMAP_size * max(min(length(ShadowGradX), length(ShadowGradY)), 1e-6f));
    float NormalOffset = max(0.025f, 2.0f * ShadowTexelWorld);
    float3 ShadowNormal = O.Normal;
#ifdef USE_LMAP
    [branch]
    if (LightBeamEnabled())
    {
        float3 Delta = Point.xyz - Ldynamic_pos.xyz;
        float NearBoost = Ldynamic_beam_range.y;

        // Alpha-tested meshes also use FOLIAGE_ID. Only thin surfaces transmit light.
        if (O.MaterialID == FOLIAGE_ID && O.SSS > 0.0f)
        {
            float Transmission = saturate(O.SSS);
            float NdotL = dot(O.Normal, -LightDirection);
            float WrappedDiffuse = 0.15f + 0.85f * abs(NdotL);
#ifdef USE_LEGACY_LIGHT
            float3 Irradiance = Ldynamic_color.xyz;
#else
            float3 Irradiance = GammaToLinear(Ldynamic_color.xyz);
#endif
            Light = lerp(Light, Irradiance * O.Color * WrappedDiffuse, 0.65f * Transmission);

            // Limit the near-field boost while keeping the beam's distance fade.
            NearBoost = lerp(NearBoost, min(NearBoost, 1.0f), Transmission);

            // Bias along the light ray so a back face cannot shadow itself.
            ShadowNormal = -LightDirection;
        }
        else
        {
            NormalOffset = max(NormalOffset, LightBeamNormalOffset(Delta, O.Normal));
        }
        Lightmap = LightBeamAttenuation(Delta, Ldynamic_pos.w, NearBoost);
    }
#endif
    Point.xyz += ShadowNormal * NormalOffset;

    PS = mul(m_shadow, Point);

#ifdef USE_SHADOW
    #ifdef USE_LMAP
        // The captured shadow frustum can lag behind a moving light.
        [branch]
        if (IsInsideSpotShadow(PS))
        {
            Lightmap *= max(Ldynamic_hud, shadow_local(PS.xyz / PS.w));
        }
    #else
        Lightmap *= max(Ldynamic_hud, shadow_local(PS.xyz / PS.w));
    #endif

    #ifdef USE_HUD_SHADOWS
		[branch]
		if (SceneIsHud(O.Depth) && dot(Lightmap.xyz, Light.xyz) > EPS_S)
		{
			Lightmap *= RayTraceContactShadow(pos2d, I.tc.xy / I.tc.w, O.PointHud, LightDirection);
		}
    #endif
#endif

#ifdef USE_SMAP
    PS = mul(m_shadow, float4(O.Point.xyz, 1.0f));
    #ifdef USE_LMAP
        if (!SceneIsHud(O.Depth) && IsInsideSpotShadow(PS))
        {
            Lightmap *= s_mask.SampleLevel(smp_rtlinear, PS.xy / PS.w, 0.0f).xyz;
        }
    #else
        Lightmap *= !SceneIsHud(O.Depth) ? s_mask.SampleLevel(smp_rtlinear, PS.xy / PS.w, 0.0f).xyz : 1.0f;
    #endif
#endif

#ifdef USE_LMAP
    float4 CookiePoint = float4(O.Point.xyz, 1.0f);
    float2 CookieXY = float2(dot(CookiePoint, m_lmap[0]), dot(CookiePoint, m_lmap[1]));
    float CookieW = dot(CookiePoint, m_lmap_w);
    float2 CookieUV = CookieXY / max(CookieW, EPS_S);
    [branch]
    if (LightBeamEnabled())
    {
        Lightmap *= CookieW > EPS_S ? LightBeamProfile(CookieUV) : 0.0f;
    }
    else
    {
        Lightmap *= CookieW > EPS_S ? GammaToLinear(s_lmap.SampleLevel(smp_rtlinear, CookieUV, 0.0f).xyz) : 0.0f;
    }
#endif
	
    return float4(Lightmap * Light, 0.0f);
}


