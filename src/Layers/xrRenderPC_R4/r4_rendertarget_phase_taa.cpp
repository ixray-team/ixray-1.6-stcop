#include "stdafx.h"
#include "r4_rendertarget.h"

void CRenderTarget::phase_taa()
{
	if (!rt_Generic_0_prev)
	{
		rt_Generic_0_prev.create(r2_RT_generic0_prev, rt_Generic_0->dwWidth, rt_Generic_0->dwHeight, ERHI_FORMAT::R16G16B16A16_FLOAT);
	}

    u_setrt(rt_Generic_2, nullptr, nullptr, nullptr);
    GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);

    RCache.set_Element(s_taa->E[0]);
	RCache.set_Geometry(FSTriangleGeom);
	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, 3, 0, 1);
	
	//Save previous frame
	GRHI->CopySurface(rt_Generic_0_prev->pSurface, rt_Generic_2->pSurface);
	GRHI->CopySurface(rt_Generic_0->pSurface, rt_Generic_2->pSurface);
}

void CRenderTarget::phase_mblur()
{
	if (ps_r4_mblur_power < EPS || !ps_r4_mblur_quality)
	{
		return;
	}

	GPU_EVENT(PhaseMBlur);

	for (u32 i = 1; i <= ps_r4_mblur_quality; ++i) 
	{
		u_setrt(rt_Generic_2, nullptr, nullptr, nullptr);
		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);

		RCache.set_Element(s_taa->E[1]);
		RCache.set_c("mblur_params", ps_r4_mblur_power / i, i, 1.0f / dwWidth, 1.0f / dwHeight);
		RCache.set_Geometry(FSTriangleGeom);
		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, 3, 0, 1);
		GRHI->CopySurface(rt_Generic_0->pSurface, rt_Generic_2->pSurface);
	}
}

ID3D11Texture2D* CRenderTarget::GetUpscalerDepth() const
{
	const auto& Depth = SceneDepth::Reversed() ? UpscalerDepth : rt_Position;
	if (!Depth || !Depth->pSurface || (SceneDepth::Reversed() && !Depth->pRT))
	{
		return nullptr;
	}
	return static_cast<ID3D11Texture2D*>(Depth->pSurface->GetRawTexture());
}

void CRenderTarget::phase_depth_upscale()
{
	u_setrt(rt_upscaled_depth, UpscalerDepth, nullptr, nullptr);
	Fmatrix invVP_old;
	invVP_old.invert44(SceneDepth::Reversed() ? RCache.xforms.m_vp_old : Device.mFullTransform_old);

	RCache.set_Element(s_taa->E[UpscalerDepth ? 3 : 2]);
	RCache.set_Geometry(FSTriangleGeom);

	RCache.set_c("m_invVP_old", invVP_old);

	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, 3, 0, 1);
	GRHI->CopySurface(rt_upscaled_depth_old->pSurface, rt_upscaled_depth->pSurface);
}