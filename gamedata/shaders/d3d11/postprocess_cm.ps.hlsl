#include "common.hlsli"
#include "scope_postprocess.hlsli"
#ifdef SCOPE_POSTPROCESS
#include "scope_sampling.hlsli"
#endif

Texture2D s_base0;
Texture2D s_base1;
Texture2D s_noise;

Texture2D s_grad0;
Texture2D s_grad1;


// Pixel
float4 main(p_postpr I) : SV_Target
{
#ifdef SCOPE_POSTPROCESS
	I.Tex0 = ScopeSampleUV(I.Tex0, ScopeViewSampling.x);
	I.Tex1 = ScopeSampleUV(I.Tex1, ScopeViewSampling.x);
#endif
    float3 t_0 = PreparePostprocessColor(s_base0.Sample(smp_rtlinear, I.Tex0.xy).xyz);
    float3 t_1 = PreparePostprocessColor(s_base1.Sample(smp_rtlinear, I.Tex1.xy).xyz);
    float3 image_o = (t_0 + t_1) * 0.5f;

    float grad_i = dot(image_o, 0.3333f);

    float3 image0 = s_grad0.SampleLevel(smp_rtlinear, float2(grad_i, 0.5f), 0).xyz;
    float3 image1 = s_grad1.SampleLevel(smp_rtlinear, float2(grad_i, 0.5f), 0).xyz;
	
    float3 image = lerp(image0, image1, c_colormap.y);
    image = lerp(image_o, image, c_colormap.x);

    float gray = dot(image, I.Gray.xyz);
    image = lerp(gray, image, I.Gray.w);

    float3 t_noise = s_noise.SampleLevel(smp_linear, I.Tex2.xy, 0).xyz;
    float3 noised = image * t_noise * 2.0f;
	
    image = lerp(noised, image, I.Color.w);
    image = (image * I.Color.xyz + c_brightness.xyz) * 2.0f;

    return float4(RestorePostprocessColor(image), 1.0h);
}