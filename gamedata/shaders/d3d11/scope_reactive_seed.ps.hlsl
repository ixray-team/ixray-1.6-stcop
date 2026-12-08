#include "common.hlsli"

Texture2D s_reactive;

float4 main(PSInputFullscreen I) : SV_Target
{
	return float4(s_reactive.Load(int3(I.hpos.xy, 0)).x, 0.0f, 0.0f, 0.0f);
}
