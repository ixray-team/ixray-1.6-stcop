#include "common.hlsli"

struct PreviewVertex
{
	float4 Position : SV_POSITION;
	float2 UV : TEXCOORD0;
	float4 Color : COLOR0;
};

PreviewVertex main(v_TL Input)
{
	PreviewVertex Output;
	Output.Position = mul(m_WVP, Input.P);
	Output.UV = Input.Tex0;
	Output.Color = Input.Color.bgra;
	return Output;
}
