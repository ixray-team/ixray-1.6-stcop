#include "stdafx.h"

void CRenderTarget::phase_smap_direct(light* L, u32 sub_phase, bool ClearDepth)
{
	u_setrt(nullptr, nullptr, nullptr, rt_smap_depth->pZRT);
	if (ClearDepth)
	{
		GRHI->ClearDepthStencil(rt_smap_depth->pZRT, ERHI_CLEAR_TARGET::DEPTH, 1.0f, 0L);
	}
	
	//	Prepare viewport for shadow map rendering
	if(sub_phase != SE_SUN_RAIN_SMAP)
	{
		RImplementation.rmNormal();
	}
	else
	{
		RHIViewport VP = 
		{
			(float)L->X.D.minX,(float)L->X.D.minY,
			(float)(L->X.D.maxX - L->X.D.minX),
			(float)(L->X.D.maxY - L->X.D.minY),
			0.0f, 1.0f
		};

		GRHI->SetViewport(VP);
	}

	// Stencil	- disable
	RCache.set_Stencil(false);
}

void CRenderTarget::phase_smap_direct_tsh(light* L, u32 sub_phase)
{
	RCache.set_ColorWriteEnable();
	RImplementation.rmNormal();

	GRHI->ClearTarget(RCache.get_RT(), ERTColor::Black);
}
