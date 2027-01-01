#include "common.hlsli"

uniform float4x4 m_invVP_old;
uniform float4 scaled_screen_res;

inline void get_3x3_depth(float2 texcoord, inout float d_3x3[9])
{
	float2 gather_texcoord = texcoord + scaled_screen_res.zw * 0.5;
	
	float4 d_gather0 = s_position.Gather(smp_nofilter, gather_texcoord);
	float4 d_gather1 = s_position.Gather(smp_nofilter, gather_texcoord, int2(-1, -1));

	d_3x3[0] = d_gather1.w;	d_3x3[1] = d_gather1.z;	
	d_3x3[3] = d_gather1.x;	d_3x3[4] = d_gather0.w;	
	d_3x3[5] = d_gather0.z;	d_3x3[7] = d_gather0.x;
	d_3x3[8] = d_gather0.y;
	
	d_3x3[2] = s_position.SampleLevel(smp_nofilter, texcoord, 0, int2(1, -1)).x;
	d_3x3[6] = s_position.SampleLevel(smp_nofilter, texcoord, 0, int2(-1, 1)).x;
}

void main(in PSInputFullscreen I, out float Depth : SV_Target0
#ifdef IXR_UPSCALER_DEPTH
	, out float UpscalerDepth : SV_Target1
#endif
)
{	
	float d_3x3[9];
	get_3x3_depth(I.texcoord.xy, d_3x3);
	
	float mid_depth = d_3x3[4];
#ifdef IXR_UPSCALER_DEPTH
	// Export the unfiltered centre sample before temporal blending or HUD rejection.
	UpscalerDepth = mid_depth;
#endif
	float min_depth = min(d_3x3[0], min(d_3x3[1], min(d_3x3[2], min(d_3x3[3], min(d_3x3[4], min(d_3x3[5], min(d_3x3[6], min(d_3x3[7], d_3x3[8]))))))));
	float max_depth = max(d_3x3[0], max(d_3x3[1], max(d_3x3[2], max(d_3x3[3], max(d_3x3[4], max(d_3x3[5], max(d_3x3[6], max(d_3x3[7], d_3x3[8]))))))));
	
	float2 texcoord_old = I.texcoord.xy + s_velocity.SampleLevel(smp_nofilter, I.texcoord.xy, 0).xy * float2(-0.5f, 0.5f);
	float depth_old = SceneHistoryDepth(s_image.SampleLevel(smp_rtlinear, saturate(texcoord_old.xy), 0.0f).x);
#ifdef IXR_REVERSED_Z
	// World reprojection cannot reuse depth from the weapon camera.
	if (SceneIsHud(mid_depth) || SceneIsHud(depth_old))
	{
		Depth = mid_depth;
		return;
	}
#endif
	
	float2 OldNdc = texcoord_old * float2(2.0f, -2.0f) + float2(-1.0f, 1.0f);
	float4 old_project = float4(OldNdc, WorldProjectionDepth(depth_old), 1.0f);
	old_project = mul(m_invVP_old, old_project);
	old_project = mul(m_VP, old_project);
	
	if (old_project.w <= 0.0f || any(texcoord_old != saturate(texcoord_old)))
	{
		Depth = SceneHistoryDepth(mid_depth);
		return;
	}

	depth_old = WorldViewportDepth(old_project.z / old_project.w);
	depth_old = min_depth > depth_old || depth_old > max_depth ? mid_depth : depth_old;
	
	Depth = SceneHistoryDepth(lerp(mid_depth, depth_old, 0.97f));
}

