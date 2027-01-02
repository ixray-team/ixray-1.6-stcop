#include "stdafx.h"
#include "blender_cas.h"

CBlender_cas::CBlender_cas() { description.CLS = 0; }
CBlender_cas::~CBlender_cas() {}

void CBlender_cas::Compile(CBlender_Compile& C)
{
    IBlender::Compile(C);

	if (C.iElement == 0)
	{
		C.r_Pass("stub_fullscreen_triangle", "contrast_adaptive_sharpening", false, false, false);
		C.r_dx10Texture("s_image", r2_RT_backbuffer_final);
		C.r_dx10Sampler("smp_rtlinear");
		C.r_dx10Sampler("smp_nofilter");
		C.r_End();
	}
	else if (C.iElement == 1)
	{
		C.r_Pass("stub_fullscreen_triangle", "ui_postprocess_fill", false, false, false);
		C.r_dx10Texture("s_image", r2_RT_backbuffer_lut);
		C.r_dx10Sampler("smp_rtlinear");
		C.r_dx10Sampler("smp_nofilter");
		C.r_End();
	}
	else if (C.iElement == 2)
	{
		C.r_Pass("stub_fullscreen_triangle", "ui_postprocess", false, false, false, true, D3DBLEND_ONE, D3DBLEND_INVSRCALPHA);
		C.r_dx10Texture("s_image", r2_RT_ui_color);
		C.r_dx10Sampler("smp_rtlinear");
		C.r_dx10Sampler("smp_nofilter");
		C.r_End();
	}
	else if (C.iElement == 3)
	{
		// Blend opaque icon samples over the current linear background at 2x.
		RImplementation.addShaderOption("FILTER_TYPE", "smp_nofilter");
		C.r_Pass("stub_fullscreen_triangle", "copy_image", false, false, false, true, D3DBLEND_ONE, D3DBLEND_INVSRCALPHA);
		C.r_dx10Texture("s_image", "$user$ui_icon_source");
		C.r_dx10Sampler("smp_nofilter");
		C.r_End();
	}
}
