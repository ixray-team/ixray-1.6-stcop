#include "stdafx.h"

#include "../xrRender/blender_screen_postprocess.h"
#include "../xrRender/uber_deffer.h"

CBlender_SPP::CBlender_SPP() { description.CLS = 0; }
CBlender_SPP::~CBlender_SPP() {}

void CBlender_SPP::Compile(CBlender_Compile& C)
{
    IBlender::Compile(C);

    if (C.iElement == ScreenPostProcessType::Winter)
    {
        static auto texture_name = pSettings->section_exist("custom_textures")
            && pSettings->line_exist("custom_textures", "snow_texture")
            ? pSettings->r_string("custom_textures", "snow_texture") : "shaders\\snowmask\\snow";

        C.L_textures.resize(std::max(C.L_textures.size(), (size_t)1));
        C.L_textures[0]._set(texture_name);

		if (!RImplementation.o.UseGBufferUAV)
		{
			RImplementation.addShaderOption("GBUFFER_MRT", "1");
			RImplementation.addShaderOption("DISABLE_MOTION_VECTORS", "1");
		}

		uber_deffer(C, true, "stub_fullscreen_triangle", "snowing_main", false, nullptr, true);

		C.PassSET_ZB(false, false);
		if (RImplementation.o.UseGBufferUAV)
		{
			C.PassSET_Blend(true, D3DBLEND_SRCALPHA, D3DBLEND_INVSRCALPHA, true, 0);
		}
		else
		{
			C.PassSET_Blend(false, D3DBLEND_ONE, D3DBLEND_ZERO, false, 0);
			C.r_dx10Texture("s_diffuse", r2_RT_generic1);
			C.r_dx10Texture("s_normal", r2_RT_N_temp);
			C.r_dx10Texture("s_surface", r2_RT_S_temp);
		}

        C.r_dx10Texture("s_position", r2_RT_P);

        C.r_dx10Sampler("smp_nofilter");
        C.r_dx10Sampler("smp_rtlinear");

        C.r_End();
        return;
    }

    switch (C.iElement)
    {
        case ScreenPostProcessType::Vignette:
        {
            C.r_Pass("stub_fullscreen_triangle", "vignette", false, false, false);
            break;
        }
        case ScreenPostProcessType::Aberration:
        {
            C.r_Pass("stub_fullscreen_triangle", "chromatic_aberration", false, false, false);
            break;
        }
        case ScreenPostProcessType::Saturation:
        {
            C.r_Pass("stub_fullscreen_triangle", "saturation", false, false, false);
            break;
        }
        case ScreenPostProcessType::Raindrops:
        {
            C.r_Pass("stub_fullscreen_triangle", "raindrops", false, false, false);
            C.r_dx10Texture("s_droplets", "shaders\\fx_hud_droplets");
            break;
        }
		case ScreenPostProcessType::ProceduralRaindrops:
		{
			C.r_Pass("stub_fullscreen_triangle", "procedural_raindrops", false, false, false);
			break;
		}
    }

    C.r_dx10Texture("s_image", r2_RT_backbuffer_final);

    C.r_dx10Sampler("smp_nofilter");
    C.r_dx10Sampler("smp_rtlinear");

    C.r_End();
}