#include "stdafx.h"
#include "blender_scope_blur.h"

CBlender_scope_blur::CBlender_scope_blur() { description.CLS = 0; }
CBlender_scope_blur::~CBlender_scope_blur() {}

void CBlender_scope_blur::Compile(CBlender_Compile& C)
{
	IBlender::Compile(C);

	switch (C.iElement)
	{
	case ScopeBlurElement::Downsample:
		C.r_Pass("stub_fullscreen_triangle", "scope_blur_downsample", false, false, false);
		C.r_dx10Texture("s_scope_source", r2_RT_generic);
		C.r_dx10Sampler("smp_rtlinear");
		C.r_End();
		break;
	case ScopeBlurElement::Horizontal:
		C.r_Pass("stub_fullscreen_triangle", "scope_blur_gauss", false, false, false);
		C.r_dx10Texture("s_scope_source", r2_RT_scope_blur0);
		C.r_dx10Sampler("smp_rtlinear");
		C.r_End();
		break;
	case ScopeBlurElement::Vertical:
		C.r_Pass("stub_fullscreen_triangle", "scope_blur_gauss", false, false, false);
		C.r_dx10Texture("s_scope_source", r2_RT_scope_blur1);
		C.r_dx10Sampler("smp_rtlinear");
		C.r_End();
		break;
	case ScopeBlurElement::Composite:
		C.r_Pass("stub_fullscreen_triangle", "scope_blur_composite", false, false, false, true, D3DBLEND_SRCALPHA, D3DBLEND_INVSRCALPHA);
		C.r_dx10Texture("s_scope_blur", r2_RT_scope_blur0);
		C.r_dx10Texture("s_scope_lens_mask", r2_RT_scope_lens_mask);
		C.r_dx10Sampler("smp_rtlinear");
		C.r_End();
		break;
	}
}
