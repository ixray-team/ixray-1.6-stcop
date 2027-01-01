#include "fluid_common_render.hlsli"

//	Vertex
//	TODO: DX10: replace WorldViewProjection with m_WVP
PS_INPUT_RAYCAST main(VS_INPUT input)
{
    PS_INPUT_RAYCAST output = (PS_INPUT_RAYCAST)0;
    output.pos = float4(input.pos, 1);
    float4 NearPoint = mul(InvWorldViewProjection, float4(input.pos.xy, SceneNearDepth, 1.0f));
    output.posInGrid = NearPoint.xyz / NearPoint.w;
    return output;
}

