#include "stdafx.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/ScreenEffectParams.h"
#include "../../xrEngine/IGame_Menu.h"
#include "../../xrEngine/Environment.h"

#include "../xrRender/dxEnvironmentRender.h"
#include "../xrRender/dxRenderDeviceRender.h"

ENGINE_API extern bool turn_nvg; //Переместить в более подходящее место

void CRenderTarget::DoAsyncScreenshot()
{
	//	Igor: screenshot will not have postprocess applied.
	//	TODO: fox that later
	if (RImplementation.m_bMakeAsyncSS)
	{
		if (RSwapchain)
		{
			ID3DTexture2D* pBuffer = nullptr;
			const HRESULT hr = RSwapchain->GetBuffer(0, IID_PPV_ARGS(&pBuffer));
			if (SUCCEEDED(hr))
			{
				RContext->CopyResource(t_ss_async, pBuffer);
				pBuffer->Release();
			}
		}
		else if (GRHI && GRHI->DevicePtr)
		{
			if (GRHI->DevicePtr->SwapChainRTV && GRHI->DevicePtr->SwapChainRTV->GetSurface())
			{
				RContext->CopyResource(t_ss_async, reinterpret_cast<ID3DResource*>(GRHI->DevicePtr->SwapChainRTV->GetSurface()->GetRawTexture()));
			}
			else if (GRHI->DevicePtr->RenderTexture)
			{
				RContext->CopyResource(t_ss_async, reinterpret_cast<ID3DResource*>(GRHI->DevicePtr->RenderTexture));
			}
		}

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

namespace
{
	const light* FindViewFlashlight(const light_Package& Lights, const CObject* Viewer)
	{
		const light* Best = nullptr;
		float BestScore = 0.0f;
		for (const auto* List : { &Lights.v_spot, &Lights.v_shadowed })
		{
			for (const light* Source : *List)
			{
				if (Source->ignore_object != Viewer || !Source->IsBeamEnabled())
				{
					continue;
				}

				const float Facing = Source->direction.dotproduct(Device.vCameraDirection);
				const float Score = Source->color.intensity() * Source->Beam.Intensity * Facing;
				if (Facing > 0.0f && Score > BestScore)
				{
					Best = Source;
					BestScore = Score;
				}
			}
		}
		return Best;
	}

	void SetFlashlightFog(bool Menu)
	{
		RCache.set_c("beam_fog_color", 0.f, 0.f, 0.f, 0.f);
		if (Menu || !ps_r2_ls_flags_ext.test(R4FLAG_FLASHLIGHT_BEAM) || !g_pGameLevel || !g_pGamePersistent)
		{
			return;
		}

		const CObject* Viewer = g_pGameLevel->CurrentViewEntity();
		const auto* Env = g_pGamePersistent->Environment().CurrentEnv;
		if (!Viewer || !Env)
		{
			return;
		}

		// Suppress local scattering in clear weather and ease it in as visibility drops.
		const float Haze = clampr((320.f - Env->fog_distance) / 260.f, 0.f, 1.f);
		const float Density = Haze * Haze * (3.f - 2.f * Haze) * clampr(Env->fog_density, 0.f, 1.f);
		if (Density <= EPS)
		{
			return;
		}

		const light* Source = FindViewFlashlight(RImplementation.Lights.package, Viewer);
		if (!Source || Source->range <= EPS)
		{
			return;
		}

		Fvector Origin, Direction;
		Device.mView.transform_tiny(Origin, Source->position);
		Device.mView.transform_dir(Direction, Source->direction);

		// Project two sections of the cone into view slopes, preserving parallax near the lamp.
		const float Spread = std::tan(Source->cone * 0.5f) * clampr(Source->Beam.BeamSize, 0.05f, 1.f);
		const auto Section = [&](float Distance, float Width)
		{
			Fvector Center;
			Center.mad(Origin, Direction, Distance);
			const float Depth = std::max(Center.z, 0.1f);
			const float Radius = std::max(Distance * Spread * Width, 0.01f);
			return Fvector4{ Center.x / Depth, Center.y / Depth, _sqr(Depth / Radius), 1.f / Depth };
		};

		const float Reach = std::min(Source->range, 20.f);
		const float Gain = 0.06f * Density * Source->Beam.Intensity * clampr(Direction.z * 2.f, 0.f, 1.f);
		RCache.set_c("beam_fog_near", Section(Reach * 0.14f, 1.25f));
		RCache.set_c("beam_fog_far", Section(Reach * 0.42f, 0.85f));
		RCache.set_c("beam_fog_color", Source->color.r * Gain, Source->color.g * Gain, Source->color.b * Gain, Gain);
	}
}

void CRenderTarget::phase_combine()
{
	GPU_EVENT(phase_combine);

	//	TODO: DX10: Remove half poxel offset
	bool _menu_pp = g_pGamePersistent ? g_pGamePersistent->OnRenderPPUI_query() : false;

	u32 Offset = 0;
	Fvector2 p0, p1;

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
		phase_sslr();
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
			w_shift += 0.003f * Device.fTimeDelta;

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
		dxEnvDescriptorMixerRender &envdescren = *(dxEnvDescriptorMixerRender*)(&*envdesc.m_pDescriptorMixer);

		const auto& SkyTextures = envdescren.sky_r_textures_env;
		t_envmap_0->SetSurfaceFromTexture(!_menu_pp && !SkyTextures.empty() ? SkyTextures[0].second._get() : nullptr);
		t_envmap_1->SetSurfaceFromTexture(!_menu_pp && SkyTextures.size() >= 2 ? SkyTextures[1].second._get() : nullptr);
	
		// Draw
		RCache.set_Element (s_combine->E[0]);
		RCache.set_Geometry (FSTriangleGeom);

		RCache.set_c ("Ldynamic_color", sunclr);
		RCache.set_c ("Ldynamic_dir", sundir);

		RCache.set_c ("m_sunmask", m_clouds_shadow);

		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, 3, 0, 1);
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

	// Forward rendering
	{
		GPU_EVENT(Forward_rendering);
		phase_scene_forward();

		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);

		RCache.set_Stencil(FALSE);
		RCache.set_ColorWriteEnable();

		RImplementation.render_forward();
	}

	//	Igor: for volumetric lights
	//	combine light volume here

	//if(g_pGamePersistent)
	//{
	//	g_pGamePersistent->OnRenderPPUI_PP();
	//}

	u_setrt(rt_Generic_0, 0, 0, RDepth);

	if (g_pGamePersistent) 
	{
		g_pGamePersistent->OnRenderPPUI_main();
	}

	copy_position();

	if(ps_r_scale_mode < 2) 
	{
		if(ps_r2_aa_type == 1) 
		{
			GPU_EVENT(phase_fxaa);
			phase_fxaa();

			RCache.set_Stencil(FALSE);
		}
		else if(ps_r2_aa_type == 2) 
		{
			GPU_EVENT(phase_smaa);
			phase_smaa();

			RCache.set_Stencil(FALSE);
		}
		else if(ps_r2_aa_type == 3)
		{
			GPU_EVENT(phase_taa);
			phase_taa();
		}
	}

	phase_depth_upscale();
	phase_mblur();

	u_setrt(get_width(), get_height(), 0, 0, 0, 0);
	RImplementation.rmNormal();

	switch(ps_r_scale_mode)
	{
		case 4:
		{
			if(!phase_xess())
			{
				ps_proxy_r_scale_mode = ps_r_scale_mode = 1;
				dxRenderDeviceRender::Instance().NeedScaleReset = true;
			}
			break;
		}
		case 3:
		{
			if(!phase_fsr()) 
			{
				ps_proxy_r_scale_mode = ps_r_scale_mode = 1;
				dxRenderDeviceRender::Instance().NeedScaleReset = true;
			}
			break;
		}
		case 2:
		{
			if(!phase_dlss())
			{
				ps_proxy_r_scale_mode = ps_r_scale_mode = 3;
				dxRenderDeviceRender::Instance().NeedScaleReset = true;
			}
			break;
		}
		default:
		{
			phase_scale();
		}
		break;
	}

	dwWidth = get_target_width();
	dwHeight = get_target_height();
	RImplementation.rmNormal();

	RCache.set_Stencil(FALSE);

	const bool BloomEnabled = ps_r2_bloom_amount > 0.0f;
	if (BloomEnabled)
	{
		phase_bloom_downsample();
		phase_bloom_upsample();
	}
	phase_new_luminance(BloomEnabled);

	u_setrt(rt_Back_Buffer, 0, 0, 0);
	RImplementation.rmNormal();

	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
	RCache.set_Stencil(FALSE);

	{
		GPU_EVENT(combine_2);

		//	Set up variable
		Fvector2 vDofKernel;
		vDofKernel.set(0.5f / Device.TargetWidth, 0.5f / Device.TargetHeight);
		vDofKernel.mul(ps_r2_dof_kernel_size);

		// Draw COLOR
		RCache.set_Element(s_combine->E[BloomEnabled ? 2 : 4]);	// look at blender_combine.cpp
		SetFlashlightFog(_menu_pp);

		Fvector3 dof;
		g_pGamePersistent->GetCurrentDof(dof);
		RCache.set_c("dof_params", dof.x, dof.y, dof.z, ps_r2_dof_sky);
		RCache.set_c("dof_kernel", vDofKernel.x, vDofKernel.y, ps_r2_dof_kernel_size, 0);
		RCache.set_c("autoexposure_params", ps_r2_autoexposure_key, ps_r2_autoexposure_min, ps_r2_autoexposure_max, ps_r2_autoexposure_bias);
		RCache.set_c("tonemap_params", ps_r2_tonemap_compression, ps_r2_tonemap_desaturation, ps_r2_tonemap_crossfeed, ps_r2_tonemap_vibrance);
		if (BloomEnabled)
		{
			RCache.set_c("bloom_params", ps_r2_bloom_amount, ps_r2_bloom_desaturation, ps_r2_bloom_tint_amount, 0.f);
			RCache.set_c("bloom_tint", ps_r2_bloom_tint_color.x, ps_r2_bloom_tint_color.y, ps_r2_bloom_tint_color.z, 1.f);
		}
		RCache.set_Geometry(FSTriangleGeom);
		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, Offset, 0, 3, 0, 1);
	}

	RCache.set_Stencil		(FALSE);

	//	if FP16-BLEND !not! supported - draw flares here, overwise they are already in the bloom target
	g_pGamePersistent->Environment().RenderFlares();	// lens-flares

	if(ps_r4_cas_sharpening > EPS) {
		GPU_EVENT(phase_cas);
		phase_cas();
	}

	extern bool UseGasmak;
	if (g_pGamePersistent->CanRenderVisorEffects())
	{
		if (UseGasmak)
		{
			PhaseGasmask();
		}

		PhaseRaindrops();
	}

	if (ps_r2_ls_flags_ext.test(R2FLAG_SPP_SATURATION)) {
		GPU_EVENT(PhaseSaturation);
		PhaseSaturation();
	}

	if(ps_r2_ls_flags_ext.test(R2FLAG_SPP_VIGNETTE)) {
		GPU_EVENT(PhaseVignette);
		PhaseVignette();
	}

	if(ps_r2_ls_flags_ext.test(R2FLAG_SPP_ABERRATION)) {
		GPU_EVENT(PhaseAberration);
		PhaseAberration();
	}

	
	//Aight, so here we should enable/disable nvg
	const bool MenuActive = g_pGamePersistent && g_pGamePersistent->m_pMainMenu && g_pGamePersistent->m_pMainMenu->IsActive();
	if (turn_nvg && !MenuActive)
	{
		GPU_EVENT(phase_nvg);
		phase_nvg();
	}
	else
	{
		NightVisionInterferenceInitialized = false;
	}

	if (!MenuActive && g_ScreenEffects.PassCount > 0)
	{
		GPU_EVENT(PhaseActorStateFx);
		PhaseActorStateFx();
	}

	{
		GPU_EVENT(phase_pp);
		phase_pp();
	}

	if (ps_r4_framegen > 0 && GRHI)
	{
		static Fmatrix PrevViewProj = Fidentity;
		static bool HasPrevViewProj = false;
		static u32 LastFgFrame = 0;
		static bool PrevInMenu = true;
		static Fvector PrevCamPos = {};
		static Fvector PrevCamDir = {};

		Fmatrix InvProj;
		InvProj.invert(Device.mProject);
		Fmatrix InvCurrVP;
		InvCurrVP.invert(Device.mFullTransform);
		Fmatrix ClipToPrevClip;
		if (HasPrevViewProj)
		{
			// Fmatrix::mul(A, B) applies B then A, so InvCurrVP then PrevViewProj maps current clip to previous clip.
			ClipToPrevClip.mul(PrevViewProj, InvCurrVP);
		}
		else
		{
			ClipToPrevClip.identity();
		}

		const auto* Env = g_pGamePersistent ? g_pGamePersistent->Environment().CurrentEnv : nullptr;
		const bool InMenuOrLoading = _menu_pp || Device.Paused() || !g_pGameLevel;
		const bool CameraReset = !HasPrevViewProj
			|| PrevInMenu
			|| (Device.dwFrame != LastFgFrame + 1)
			|| (Device.vCameraPosition.distance_to_sqr(PrevCamPos) > 100.0f)
			|| (Device.vCameraDirection.dotproduct(PrevCamDir) < 0.0f);

		const auto& Gamma = dxRenderDeviceRender::Instance().m_Gamma;
		const auto ColorGrading = Gamma.cBalance;
		const float Brightness = (Gamma.fBrightness - Gamma.fContrast) * 0.25f;
		const float Contrast = Gamma.fContrast * 0.5f + 0.5f;
		const float GammaPower = 1.0f / std::max(EPS_S, Gamma.fGamma);

		RHIFrameGenFrame FgFrame{};
		FgFrame.HudlessColorTex = (rt_BackbufferLUT && rt_BackbufferLUT->pSurface) ? rt_BackbufferLUT->pSurface->GetRawTexture() : nullptr;
		FgFrame.DepthTex = (rt_Position && rt_Position->pSurface) ? rt_Position->pSurface->GetRawTexture() : nullptr;
		FgFrame.MotionVectorsTex = (rt_Velocity && rt_Velocity->pSurface) ? rt_Velocity->pSurface->GetRawTexture() : nullptr;
		FgFrame.RenderWidth = get_width();
		FgFrame.RenderHeight = get_height();
		FgFrame.DisplayWidth = get_target_width();
		FgFrame.DisplayHeight = get_target_height();
		FgFrame.JitterX = ps_r_taa_jitter_full.x;
		FgFrame.JitterY = ps_r_taa_jitter_full.y;
		FgFrame.NearPlane = Device.fViewportNear;
		FgFrame.FarPlane = Env ? Env->far_plane : 1000.0f;
		FgFrame.FovY = deg2rad(Device.fFOV);
		FgFrame.DeltaTimeMs = std::max(1.0f + EPS_L, float(Device.dwTimeDelta));
		memcpy(FgFrame.View, &Device.mView, sizeof(FgFrame.View));
		memcpy(FgFrame.Proj, &Device.mProject, sizeof(FgFrame.Proj));
		memcpy(FgFrame.InvProj, &InvProj, sizeof(FgFrame.InvProj));
		memcpy(FgFrame.ClipToPrevClip, &ClipToPrevClip, sizeof(FgFrame.ClipToPrevClip));
		FgFrame.CameraPosition[0] = Device.vCameraPosition.x;
		FgFrame.CameraPosition[1] = Device.vCameraPosition.y;
		FgFrame.CameraPosition[2] = Device.vCameraPosition.z;
		FgFrame.CameraUp[0] = Device.vCameraTop.x;
		FgFrame.CameraUp[1] = Device.vCameraTop.y;
		FgFrame.CameraUp[2] = Device.vCameraTop.z;
		FgFrame.CameraRight[0] = Device.vCameraRight.x;
		FgFrame.CameraRight[1] = Device.vCameraRight.y;
		FgFrame.CameraRight[2] = Device.vCameraRight.z;
		FgFrame.CameraForward[0] = Device.vCameraDirection.x;
		FgFrame.CameraForward[1] = Device.vCameraDirection.y;
		FgFrame.CameraForward[2] = Device.vCameraDirection.z;
		FgFrame.GammaParams[0] = Contrast;
		FgFrame.GammaParams[1] = GammaPower;
		FgFrame.GammaParams[2] = Brightness;
		FgFrame.GammaParams[3] = 0.0f;
		FgFrame.ColorGrading[0] = ColorGrading.r;
		FgFrame.ColorGrading[1] = ColorGrading.g;
		FgFrame.ColorGrading[2] = ColorGrading.b;
		FgFrame.ColorGrading[3] = 0.0f;
		FgFrame.MotionVectorsJittered = false;
		FgFrame.CameraReset = CameraReset;
		FgFrame.InMenuOrLoading = InMenuOrLoading;
		GRHI->SubmitFrameGenInputs(FgFrame);

		PrevViewProj = Device.mFullTransform;
		HasPrevViewProj = true;
		LastFgFrame = Device.dwFrame;
		PrevInMenu = InMenuOrLoading;
		PrevCamPos = Device.vCameraPosition;
		PrevCamDir = Device.vCameraDirection;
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

	RCache.set_Element(s_combine_volumetric->E[0]);
	RCache.set_Geometry(FSTriangleGeom);

	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, 3, 0, 1);
}
