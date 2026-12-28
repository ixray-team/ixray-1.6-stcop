#include "common\common.hlsli"
#include "common\mblur.hlsli"
#include "postfx\dof.hlsli"

#ifdef USE_HDR_CAMERA
#include "postfx\hdr_apply.hlsli"
#endif
Texture3D s_lut : register(t25);

#include "common\post_cb.hlsli"
#include "common\vfog_common.hlsli"

Texture2D s_scatter : register(t49); // the froxel fog's scattered image (postfx\vfog_scatter_prefilter.hlsl)

// The share of the tone curve's shoulder each channel takes by itself
static const float TonemapChannelMix = 0.5f;

float3 ps_main(PSInputFullscreen I) : SV_Target
{
    float3 Color = max(0.0f, dof(I.texcoord));
    // Low shading quality sums its light in gamma and has no bloom: it is exposed and curved as the linear frame is
#ifdef USE_SURFACE_CLASSIC
    Color = pow(Color, 2.2f);
#else
#ifndef USE_HDR_CAMERA
    // Keep the scene target in light units for the meter. Apply lit's grey material only on display.
    [branch]
    if (spp_params.z > 0.0f)
    {
        if (s_position.SampleLevel(smp_nofilter, I.texcoord, 0).x < 1.0f)
        {
            Color *= pow(0.5f, 2.2f);
        }
    }
#endif
    // What the froxel fog hides of a pixel is seen through air that scatters it: by scatter_params.x of that share the
    // pixel gives way to the scene blurred around it, of the pixels the fog hides alone (s_scatter over its alpha). A
    // pixel the fog does not hide, the hands, a near wall, keeps its colour and is in no other pixel's blur. Before the
    // bloom, which was built from the picture as it was
    [branch]
    if (scatter_params.x > 0.0f)
    {
        float Depth = s_position.SampleLevel(smp_nofilter, I.texcoord, 0.0f).x;
        float4 Blur = s_scatter.SampleLevel(smp_rtlinear, min(I.texcoord, view_uv.zw), 0.0f);

        [branch]
        if (Depth >= 0.02f && Blur.a > 1e-4f)
        {
            bool IsSky = Depth >= 1.0f;
            float Hidden = (1.0f - vfog_sample(I.texcoord / view_uv.xy, IsSky ? vfog_sky_depth(I.texcoord / view_uv.xy) : GbufferGetViewZ(Depth)).a) * (IsSky ? vfog_ray.z * scatter_params.y : 1.0f);
            Color = lerp(Color, Blur.rgb / Blur.a, scatter_params.x * Hidden);
        }
    }

#ifdef USE_HDR_CAMERA
    [branch]
    if (HdrCamera.w > 0)
    {
        Color *= HdrFieldGain(I.hpos.xy / HdrSize.xy, s_hdr_stats[uint2(2, 0)].xyz, s_hdr_stats[uint2(3, 0)].xyz);
    }
#endif

    // bloom_params.x: the bloom amount, zero without bloom. The bloom was built from this frame's own colours, which
    // already stand where the other frame's do after it makes room for its bloom: it is added, and nothing is taken
    // away for it
    [branch]
    if (bloom_params.x > 0.0f)
    {
#ifdef USE_HDR_CAMERA
        Color += s_bloom.SampleLevel(smp_rtlinear, min(I.texcoord, HdrBloom.zw), 0).rgb * 0.1666f * bloom_params.x;
#else
        Color += s_bloom.Sample(smp_rtlinear, I.texcoord).rgb * 0.1666f * bloom_params.x;
#endif
    }
#endif
#ifdef USE_HDR_CAMERA
    Color = ApplyCamera(Color, I.hpos.xy, I.texcoord);
    if (HdrCamera.x == 1)
    {
        // The reference profile ends here, before display looks, saturation and vignette.
        return Color;
    }
#else
    Color *= exp2(bloom_params.w);

    // The exposure and its tone curve are set up for display values: the stops, the toe and where the curve starts
    // to compress are all counted in gamma. s_tonemap: the scene's average log2 luminance; tonemap_params.w: the bias
    float Exposure = DisplayExposure(s_tonemap.Load(uint3(0, 0, 0)).x, tonemap_params.w);
#ifdef USE_LEGACY_LIGHT
    Color = LegacyToneMapping(pow(max(Color, 0.0f), 1.0f / 2.2f) * Exposure);
#else
    Color = CommerceToneMapping(pow(max(Color, 0.0f), 1.0f / 2.2f) * Exposure, tonemap_params.x, tonemap_params.y, TonemapChannelMix, tonemap_params.z);
#endif

#if defined(USE_CGIM_COLOR_TWEAK) && !defined(USE_SURFACE_CLASSIC)
    Color = Uncharted2Tonemap(Color);
#endif
#endif

#ifndef USE_SURFACE_CLASSIC
	
#ifdef USE_LUT_TEXTURE
 	Color = s_lut.Sample(smp_rtlinear, saturate(Color)).xyz;
#endif
#endif

    // spp_params.x: the saturation, one leaves the colours as they are
    Color.xyz = max(lerp(dot(Color.xyz, 0.33f).xxx, Color.xyz, spp_params.x), 0.0f);

    [branch]
    if (spp_params.y > 0.5f)
    {
        Color.xyz *= 1.0f - saturate(distance(I.texcoord / view_uv.xy, float2(0.5f, 0.5f)));
    }
    
	return Color;
}
