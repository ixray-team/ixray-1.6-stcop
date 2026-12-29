#include "common.hlsli"

uniform float4 m_hud_params;
uniform float4 m_zoom_deviation;
uniform float4 screen_res;

#include "r1\scope_lens.hlsli"
#ifdef NIGHT_VISION
#include "r1\pnv.hlsli"
#endif

float4 main(float2 uv : TEXCOORD0, float4 screenPosition : TEXCOORD1) : COLOR
{
    float2 sceneUV = GetScopeSceneUV(screenPosition) + 0.5f * screen_res.zw;
    float4 scene = SampleScopeScene(uv, sceneUV);
#ifdef NIGHT_VISION
    scene = calc_night_vision_effect(sceneUV, scene, float3(1.0f, 2.0f, 1.0f));
#endif

#ifdef DUAL_RETICLE
    float2 left = float2(uv.x * 0.5f, uv.y);
    float4 reticle = lerp(tex2D(s_base, left), tex2D(s_base, left + float2(0.5f, 0.0f)), m_zoom_deviation.z);
#else
    float4 reticle = tex2D(s_base, uv);
#endif
    return float4(lerp(scene.rgb, reticle.rgb, reticle.a), GetScopeLensAlpha());
}
