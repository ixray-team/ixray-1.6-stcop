#ifndef GBUFFER_MRT
RWTexture2D<unorm float4> u_color : register(u0);
RWTexture2D<unorm float4> u_normal : register(u1);
RWTexture2D<unorm float4> u_surface : register(u2);

void StoreGBufferUpdate(uint2 DTid, IXRayGbufferPack O)
{
	u_color[DTid] = O.Color;
	u_normal[DTid] = O.Normal;
	u_surface[DTid] = O.Material;
}
#endif

IXRayGbufferPack LoadGBufferForUpdate(uint2 DTid)
{
	IXRayGbufferPack O = (IXRayGbufferPack)0;
#ifdef GBUFFER_MRT
	O.Color = s_diffuse[DTid];
	O.Normal = s_normal[DTid];
	O.Material = s_surface[DTid];
#else
	O.Color = u_color[DTid];
	O.Normal = u_normal[DTid];
	O.Material = u_surface[DTid];
#endif
	return O;
}
