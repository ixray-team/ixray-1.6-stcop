#include "stdafx.h"

#include "../xrRender/blender_actor_state_fx.h"

void CBlender_ActorStateFx::Compile(CBlender_Compile& C)
{
	IBlender::Compile(C);

	C.r_Pass("stub_fullscreen_triangle", PixelShader.c_str(), false, false, false);
	C.r_dx10Texture("s_image", r2_RT_backbuffer_final);

	ForEachTexture([&C](const char* Name, const char* TexturePath)
	{
		C.r_dx10Texture(Name, TexturePath);
	});

	C.r_dx10Sampler("smp_nofilter");
	C.r_dx10Sampler("smp_rtlinear");
	C.r_dx10Sampler("smp_linear");
	C.r_dx10Sampler("smp_base");

	C.r_End();
}
