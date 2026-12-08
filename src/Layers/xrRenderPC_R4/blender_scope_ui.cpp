#include "stdafx.h"
#include "blender_scope_ui.h"

CBlender_scope_ui::CBlender_scope_ui() { description.CLS = 0; }
CBlender_scope_ui::~CBlender_scope_ui() {}

void CBlender_scope_ui::Compile(CBlender_Compile& C)
{
	IBlender::Compile(C);

	switch (C.iElement)
	{
	case ScopeUIElement::Composite:
		C.r_Pass("stub_fullscreen_triangle", "scope_ui_composite", false, false, false, true, D3DBLEND_SRCALPHA, D3DBLEND_INVSRCALPHA);
		C.r_dx10Texture("s_scope_ui", r_ui_pda);
		C.r_dx10Texture("s_scope_lens_mask", r2_RT_scope_lens_mask);
		C.r_dx10Texture("s_tonemap", r2_RT_luminance_cur);
		C.r_dx10Sampler("smp_rtlinear");
		C.r_End();
		break;
	case ScopeUIElement::ReactiveSeed:
		C.r_Pass("stub_fullscreen_triangle", "scope_reactive_seed", false, false, false);
		C.r_dx10Texture("s_reactive", r2_RT_reactive);
		C.r_End();
		break;
	}
}
