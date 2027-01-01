#define GBUFFER_MRT 1
#include "rain_render.cs.hlsl"

IXRayGbufferPack main(float4 Position : SV_POSITION)
{
	IXRayGbufferPack O;
	if (!ApplyRain(uint2(Position.xy), O))
	{
		discard;
	}
	return O;
}
