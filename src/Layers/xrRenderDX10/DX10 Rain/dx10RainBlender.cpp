#include "stdafx.h"
#include "dx10RainBlender.h"

void CBlender_rain::Compile(CBlender_Compile& C)
{
	IBlender::Compile(C);

	if (C.iElement > 1)
	{
		return;
	}

	RImplementation.addShaderOption("DISABLE_MOTION_VECTORS", "1");

	if (!C.L_textures.empty())
	{
		RImplementation.addShaderOption("USE_RAIN_MASK", "1");
	}

	if (RImplementation.o.UseGBufferUAV)
	{
		C.r_ComputePass("rain_render");
	}
	else
	{
		C.r_Pass("stub_fullscreen_triangle", "rain_render", false, false, false);
		C.r_dx10Texture("s_diffuse", r2_RT_generic1);
		C.r_dx10Texture("s_normal", r2_RT_N_temp);
		C.r_dx10Texture("s_surface", r2_RT_S_temp);
	}

	C.r_dx10Texture("s_position", r2_RT_P);
	C.r_dx10Texture("s_smap", r2_RT_smap_depth);
	C.r_dx10Texture("s_lmap", r2_sunmask);

	C.r_dx10Texture("s_blue_noise", "shaders\\blue_noise_3x3");

	C.r_dx10Texture("s_waterFall", "water\\water_flowing_nmap");
	C.r_dx10Texture("s_water", "water\\water_SBumpVolume");

	if(!C.L_textures.empty())
	{
		C.r_dx10Texture("s_mask", C.L_textures[0]);
	}

	C.r_dx10Sampler("smp_nofilter");
	C.r_dx10Sampler("smp_rtlinear");
	C.r_dx10Sampler("smp_linear");
	C.r_dx10Sampler("smp_smap");

	C.r_End();
}

