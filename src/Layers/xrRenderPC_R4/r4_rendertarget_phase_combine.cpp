#include "stdafx.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"

#include "dxEnvironmentRender.h"

ENGINE_API extern bool turn_nvg; //Переместить в более подходящее место

void CRenderTarget::DoAsyncScreenshot()
{
	//	Igor: screenshot will not have postprocess applied.
	//	TODO: fox that later
	if (RImplementation.m_bMakeAsyncSS)
	{
		HRESULT hr;
		ID3DTexture2D* pBuffer = nullptr;
		hr = RSwapchain->GetBuffer(0, IID_PPV_ARGS(&pBuffer));
		RContext->CopyResource( t_ss_async, pBuffer );
		

		RImplementation.m_bMakeAsyncSS = false;
	}
}

float hclip(float v, float dim) {
	return 2.f * v / dim - 1.f;
}

struct v_aa {
	Fvector4 p;
	Fvector2 uv0;
	Fvector2 uv1;
	Fvector2 uv2;
	Fvector2 uv3;
	Fvector2 uv4;
	Fvector4 uv5;
	Fvector4 uv6;
};

void CRenderTarget::PhaseCombineScene()
{
	const bool parallelScene = g_pGameLevel != nullptr && g_pGameLevel->IsParallel();
	bool _menu_pp = !parallelScene && g_pGamePersistent ? g_pGamePersistent->OnRenderPPUI_query() : false;

	{
		PROF_EVENT("PHASE_AMBIENT_OCCLUSION");

		switch(ps_r_ssao_mode)
		{
			case 0: GRHI->ClearTarget(rt_ssao_temp->pRT, ERTColor::Black); break;
			case 1: phase_ssao(); break;
			case 2: phase_gtao(); break;
		}
	}

	RImplementation.rmNormal();

	if(RImplementation.o.deffered_reflecitons && !RImplementation.o.dx11_use_legacy_light)
	{
		if (RImplementation.GetViewPolicy().DrawsScreenSpaceReflections)
		{
			phase_sslr();
		}
		else
		{
			GRHI->ClearTarget(rt_sslr->pRT, ERTColor::Transparent);
		}
	}

	u_setrt(rt_Generic_0, 0, 0, RDepth);

	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
	RCache.set_Stencil(FALSE);

	// draw skybox
	g_pGamePersistent->Environment().RenderClouds();

	RCache.set_Stencil(TRUE, D3DCMP_LESSEQUAL, 0x01, 0xff, 0x00);	// stencil should be >= 1

	if (RImplementation.o.nvstencil) {
		u_stencil_optimize(CRenderTarget::SO_Combine);
		RCache.set_ColorWriteEnable();
	}

	// Draw full-screen quad textured with our scene image
	if (!_menu_pp)
	{
		GPU_EVENT(combine_1);

		light* fuckingsun = (light*)RImplementation.Lights.sun_adapted._get();
		Fmatrix m_clouds_shadow{};

		{
			static float w_shift = 0.0f;

			Fvector normal;
			normal.setHP(g_pGamePersistent->Environment().CurrentEnv->wind_direction, 0);
			if (RImplementation.GetViewPolicy().AdvancesFrameState)
			{
				w_shift += 0.003f * Device.fTimeDelta;
			}

			Fvector position;
			position.set(0, 0, 0);

			Fmatrix m_xform;
			m_xform.build_camera_dir(position, fuckingsun->direction, normal);

			Fvector localnormal;
			m_xform.transform_dir(localnormal, normal);
			localnormal.normalize();

			m_clouds_shadow.mul(m_xform, RCache.xforms.m_invv);
			m_xform.scale(0.002f, 0.002f, 1.f);
			m_clouds_shadow.mulA_44(m_xform);
			m_xform.translate(localnormal.mul(w_shift));
			m_clouds_shadow.mulA_44(m_xform);
		}

		Fvector4 sunclr, sundir;

		// sun-params
		{
			Fvector L_dir, L_clr;
			L_clr.set(fuckingsun->color.r, fuckingsun->color.g, fuckingsun->color.b);

			Device.mView.transform_dir(L_dir, fuckingsun->direction);
			L_dir.normalize ();

			sunclr.set(L_clr.x, L_clr.y, L_clr.z, u_diffuse2s(L_clr));
			sundir.set(L_dir.x, L_dir.y, L_dir.z, 0);
		}

		CEnvDescriptorMixer& envdesc = *g_pGamePersistent->Environment().CurrentEnv;
		dxEnvDescriptorMixerRender* envdescren = (dxEnvDescriptorMixerRender*)(envdesc.m_pDescriptorMixer ? &*envdesc.m_pDescriptorMixer : nullptr);

		// Setup textures. A texture-less or mixer-less environment (menu state,
		// a sandbox before its weather mixes) binds no envmap instead of
		// crashing on a null mixer or empty texture list.
		IRHISurface* e0 = nullptr;
		IRHISurface* e1 = nullptr;
		if (!_menu_pp && envdescren != nullptr)
		{
			if (envdescren->sky_r_textures_env.size() > 0 && envdescren->sky_r_textures_env[0].second._get())
				e0 = envdescren->sky_r_textures_env[0].second->surface_get();
			if (envdescren->sky_r_textures_env.size() > 1 && envdescren->sky_r_textures_env[1].second._get())
				e1 = envdescren->sky_r_textures_env[1].second->surface_get();
		}

		t_envmap_0->surface_set		(e0);	_RELEASE(e0);
		t_envmap_1->surface_set		(e1);	_RELEASE(e1);
	
		DrawPassSQ(s_combine, 0, [&]
		{
			RCache.set_c("Ldynamic_color", sunclr);
			RCache.set_c("Ldynamic_dir", sundir);
			RCache.set_c("m_sunmask", m_clouds_shadow);
		});
	}

	if (!_menu_pp && RImplementation.GetViewPolicy().DrawsPuddles && RImplementation.o.dx11_use_legacy_light && RImplementation.o.ProceduralRainPuddles)
	{
		PhaseRainPuddles();
	}

	if (RImplementation.o.dx11_allow_wboit_transparency)
	{
		GRHI->ClearTarget(rt_Forward->pRT);
		GRHI->ClearTarget(rt_Revealage->pRT, ERTColor::Black);
	}

	if (!m_bHasActiveVolumetric)
	{
		GRHI->ClearTarget(rt_Generic_2->pRT);
	}

	GRHI->ClearTarget(ReactiveMask->pRT);

	// Forward rendering
	{
		GPU_EVENT(Forward_rendering);
		phase_scene_forward();

		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);

		RCache.set_Stencil(FALSE);
		RCache.set_ColorWriteEnable();

		RImplementation.render_forward();
	}
}

void CRenderTarget::phase_combine()
{
	GPU_EVENT(phase_combine);

	PhaseCombineScene();

	//	Igor: for volumetric lights
	//	combine light volume here

	//if(g_pGamePersistent)
	//{
	//	g_pGamePersistent->OnRenderPPUI_PP();
	//}

	u_setrt(rt_Generic_0, 0, 0, RDepth);

	if (g_pGamePersistent) 
	{
		g_pGamePersistent->OnRenderPPUI_main(!RImplementation.IsSecondaryScene);
	}

	copy_position();

	if(ps_r_scale_mode < 2) 
	{
		if(ps_r2_aa_type == 1) 
		{
			GPU_EVENT(phase_fxaa);
			PhaseEffectSQ(EffectSQ::FXAA);

			RCache.set_Stencil(FALSE);
		}
		else if(ps_r2_aa_type == 2) 
		{
			GPU_EVENT(phase_smaa);
			phase_smaa();

			RCache.set_Stencil(FALSE);
		}
		else if(ps_r2_aa_type == 3 && !RImplementation.IsSecondaryScene)
		{
			GPU_EVENT(phase_taa);
			phase_taa();
		}
	}

	if (RImplementation.NeedMotionVectors())
	{
		phase_depth_upscale();
		phase_mblur();
	}

	u_setrt(get_width(), get_height(), 0, 0, 0, 0);
	RImplementation.rmNormal();

	switch(RImplementation.IsSecondaryScene ? 0 : ps_r_scale_mode)
	{
		case 4:
		{
			if(!phase_xess())
			{
				ps_proxy_r_scale_mode = ps_r_scale_mode = 1;
			}
			break;
		}
		case 3:
		{
			if(!phase_fsr()) 
			{
				ps_proxy_r_scale_mode = ps_r_scale_mode = 1;
			}
			break;
		}
		case 2:
		{
			if(!phase_dlss())
			{
				Msg("! DLSS failed, falling back to FSR until video restart");
				ps_r_scale_mode = 3;
			}
			break;
		}
		default:
		{
			phase_scale();
		}
		break;
	}

	ScopePasses.Composite();

	dwWidth = get_target_width();
	dwHeight = get_target_height();
	RImplementation.rmNormal();

	RCache.set_Stencil(FALSE);

	phase_bloom_downsample();
	phase_bloom_upsample();
	phase_new_luminance();
	const bool IsDofActive = LightingModeIsDynamicRender() && (ps_r2_ls_flags.test(R2FLAG_DOF) ||
		(!RImplementation.IsSecondaryScene && g_pGamePersistent && (g_pGamePersistent->IsDofForced() || g_pGamePersistent->IsDofCameraForced())));
	if (IsDofActive)
	{
		phase_new_dof();
	}
	else
	{
		DofCameraInitialized = false;
	}

	u_setrt(rt_Back_Buffer, 0, 0, 0);
	RImplementation.rmNormal();

	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
	RCache.set_Stencil(FALSE);

	{
		GPU_EVENT(combine_2);

		DrawPassSQ(s_combine, 2, [&]
		{
			const float Width = float(Device.TargetWidth);
			const float Height = float(Device.TargetHeight);
			const float PixelScale = std::max(Width / float(rt_dof_blur1->dwWidth), Height / float(rt_dof_blur1->dwHeight));
			RCache.set_c("dof_combine_params", Width, Height, PixelScale, IsDofActive ? DofKernel.z : 0.0f);
			RCache.set_c("dof_focus_point", DofFocusPoint);
			RCache.set_c("dof_kernel", DofKernel);
			RCache.set_c("autoexposure_params", ps_r2_autoexposure_key, ps_r2_autoexposure_min, ps_r2_autoexposure_max, ps_r2_autoexposure_bias);
			RCache.set_c("bloom_params", Device.Grade(1, ps_r2_bloom_amount), ps_r2_bloom_desaturation, ps_r2_bloom_tint_amount, Device.Grade(0, 0.0f));
			RCache.set_c("tonemap_params", ps_r2_tonemap_compression, ps_r2_tonemap_desaturation, ps_r2_tonemap_crossfeed, ps_r2_tonemap_vibrance);
			RCache.set_c("bloom_tint", ps_r2_bloom_tint_color.x, ps_r2_bloom_tint_color.y, ps_r2_bloom_tint_color.z, 1.f);
			RCache.set_c("spp_params",
				ps_r2_ls_flags_ext.test(R2FLAG_SPP_SATURATION) ? 1.0f : 0.0f,
				ps_r2_ls_flags_ext.test(R2FLAG_SPP_VIGNETTE) ? 1.0f : 0.0f,
				0.0f, 0.0f);
		});
	}

	RCache.set_Stencil		(FALSE);

	//	if FP16-BLEND !not! supported - draw flares here, overwise they are already in the bloom target
	g_pGamePersistent->Environment().RenderFlares();	// lens-flares

	if(ps_r4_cas_sharpening > EPS) {
		GPU_EVENT(phase_cas);
		PhaseEffectSQ(EffectSQ::CAS);
	}

	extern bool UseGasmak;
	if (UseGasmak)
	{
		PhaseEffectSQ(EffectSQ::Gasmask);
	}

	PhaseEffectSQ(EffectSQ::Raindrops);

	if(ps_r2_ls_flags_ext.test(R2FLAG_SPP_ABERRATION)) {
		GPU_EVENT(PhaseAberration);
		PhaseEffectSQ(EffectSQ::Aberration);
	}

	
	//Aight, so here we should enable/disable nvg
	if (turn_nvg)
	{
		GPU_EVENT(phase_nvg);
		PhaseEffectSQ(EffectSQ::NVG);
	}
	else
	{
		NightVisionInterferenceInitialized = false;
	}
	
	{
		GPU_EVENT(phase_pp);
		phase_pp();
	}
	
	//	Re-adapt luminance
	RCache.set_Stencil(FALSE);

#ifdef DEBUG
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
	static	xr_vector<Fplane>		saved_dbg_planes;
	if (bDebug)		saved_dbg_planes= dbg_planes;
	else			dbg_planes		= saved_dbg_planes;
	if (1) for (u32 it=0; it<dbg_planes.size(); it++)
	{
		Fplane&		P	=	dbg_planes[it];
		Fvector		zero	;
		zero.mul	(P.n,P.d);
		
		Fvector             L_dir,L_up=P.n,L_right;
		L_dir.set           (0,0,1);                if (std::abs(L_up.dotproduct(L_dir))>.99f)  L_dir.set(1,0,0);
		L_right.crossproduct(L_up,L_dir);           L_right.normalize       ();
		L_dir.crossproduct  (L_right,L_up);         L_dir.normalize         ();

		Fvector				p0_,p1_,p2,p3;
		float				sz	= 100.f;
		p0_.mad				(zero,L_right,sz).mad	(L_dir,sz);
		p1_.mad				(zero,L_right,sz).mad	(L_dir,-sz);
		p2.mad				(zero,L_right,-sz).mad	(L_dir,-sz);
		p3.mad				(zero,L_right,-sz).mad	(L_dir,+sz);
		RCache.dbg_DrawTRI	(Fidentity,p0_,p1_,p2,0xffffffff);
		RCache.dbg_DrawTRI	(Fidentity,p2,p3,p0_,0xffffffff);
	}

	static	xr_vector<dbg_line_t>	saved_dbg_lines;
	if (bDebug)		saved_dbg_lines	= dbg_lines;
	else			dbg_lines		= saved_dbg_lines;
	if (1) for (u32 it=0; it<dbg_lines.size(); it++)
	{
		RCache.dbg_DrawLINE		(Fidentity,dbg_lines[it].P0,dbg_lines[it].P1,dbg_lines[it].color);
	}

	dbg_spheres.clear	();
	dbg_lines.clear		();
	dbg_planes.clear	();
#endif
}

void CRenderTarget::phase_wallmarks()
{
	if (LightingModeIsStaticRender())
	{
		u_setrt(rt_Generic_0, nullptr, RDepth);
		RCache.set_Stencil(false);
		return;
	}
	// Targets
	u_setrt(rt_Color, nullptr, nullptr, RDepth);
	// Stencil	- draw only where stencil >= 0x1
	RCache.set_Stencil(TRUE, D3DCMP_LESSEQUAL, 0x01, 0xff, 0x00);
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
	RCache.set_ColorWriteEnable(D3DCOLORWRITEENABLE_RED | D3DCOLORWRITEENABLE_GREEN | D3DCOLORWRITEENABLE_BLUE);
}

void CRenderTarget::phase_combine_volumetric()
{
	if (!m_bHasActiveVolumetric)
	{
		return;
	}

	GPU_EVENT(phase_combine_volumetric);

	DrawPassSQ(s_combine_volumetric, 0);
}

