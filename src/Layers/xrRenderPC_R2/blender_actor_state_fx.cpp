#include "stdafx.h"

#include "../xrRender/blender_actor_state_fx.h"

void CBlender_ActorStateFx::Compile(CBlender_Compile& C)
{
	IBlender::Compile(C);

	C.r_Pass("null", PixelShader.c_str(), false, false, false);
	C.r_Sampler_clf("s_image", r2_RT_albedo);

	ForEachTexture([&C](const char* Name, const char* TexturePath)
	{
		C.r_Sampler(Name, TexturePath);
	});

	C.r_End();
}
