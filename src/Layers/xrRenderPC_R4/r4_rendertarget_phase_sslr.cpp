#include "stdafx.h"

#include "r4_rendertarget.h"

#include <cstring>

void CRenderTarget::phase_sslr()
{
	if (RImplementation.o.dx11_use_legacy_light || !RImplementation.o.deffered_reflecitons)
		return;

	GPU_EVENT(phase_sslr);

	//groups
	const UINT tgroupsX = (RCache.get_width() + 7u) / 8u;
	const UINT tgroupsY = (RCache.get_height() + 7u) / 8u;

	{
		GPU_EVENT(sslr_render);

		//Dummy
		ID3D11UnorderedAccessView* uav_dummy[2] = { nullptr, nullptr };
		ID3D11ShaderResourceView* srv_dummy[16] = {};

		//Shader setup... can't use set_element because of set_PS bullshit
	    ShaderElement* S;
        S = (&*(s_sslr->E[0]));
        SPass& P = *(S->passes[0]);
        RCache.set_States(P.state);
        RCache.set_Constants(P.constants);
        RCache.set_Textures(P.T);
        RCache.set_CS(P.cs);

		//Bind UAVs
		UINT UAVInitialCounts = 1;

		ID3D11UnorderedAccessView* our_uav[2] = {
            reinterpret_cast<ID3D11UnorderedAccessView*>(rt_sslr->pUAView->GetRaw()),
            reinterpret_cast<ID3D11UnorderedAccessView*>(rt_sslr_data->pUAView->GetRaw())
		};

		RContext->CSSetUnorderedAccessViews(0, 2, our_uav, &UAVInitialCounts);

		//Dispatch
		RCache.Compute(tgroupsX, tgroupsY, 1);

		//Unbind
		RContext->CSSetUnorderedAccessViews(0, 2, uav_dummy, &UAVInitialCounts);
		RContext->CSSetShaderResources(0, 16, srv_dummy);
	}


	{
		GPU_EVENT(sslr_filter);

		ID3D11UnorderedAccessView* uav_dummy = nullptr;
		ID3D11ShaderResourceView* srv_dummy[16] = {};

	    ShaderElement* S;
        S = (&*(s_sslr->E[1]));
        SPass& P = *(S->passes[0]);
        RCache.set_States(P.state);
        RCache.set_Constants(P.constants);
        RCache.set_Textures(P.T);
        RCache.set_CS(P.cs);

		UINT UAVInitialCounts = 1;

		ID3D11UnorderedAccessView* our_uav = reinterpret_cast<ID3D11UnorderedAccessView*>(rt_sslr_temp->pUAView->GetRaw());

		RContext->CSSetUnorderedAccessViews(0, 1, &our_uav, &UAVInitialCounts);

		RCache.Compute(tgroupsX, tgroupsY, 1);

		RContext->CSSetUnorderedAccessViews(0, 1, &uav_dummy, &UAVInitialCounts);
		RContext->CSSetShaderResources(0, 16, srv_dummy);
	}

	{
		GPU_EVENT(sslr_temporal);

		ID3D11UnorderedAccessView* uav_dummy = nullptr;
		ID3D11ShaderResourceView* srv_dummy[16] = {};

	    ShaderElement* S;
        S = (&*(s_sslr->E[2]));
        SPass& P = *(S->passes[0]);
        RCache.set_States(P.state);
        RCache.set_Constants(P.constants);
        RCache.set_Textures(P.T);
        RCache.set_CS(P.cs);

		UINT UAVInitialCounts = 1;

		ID3D11UnorderedAccessView* our_uav = reinterpret_cast<ID3D11UnorderedAccessView*>(rt_sslr->pUAView->GetRaw());

		RContext->CSSetUnorderedAccessViews(0, 1, &our_uav, &UAVInitialCounts);

		RCache.Compute(tgroupsX, tgroupsY, 1);

		RContext->CSSetUnorderedAccessViews(0, 1, &uav_dummy, &UAVInitialCounts);
		RContext->CSSetShaderResources(0, 16, srv_dummy);

		//LVutner: Meh.
		GRHI->CopySurface(rt_sslr_old->pSurface, rt_sslr->pSurface);
	}
}

void CRender::render_reflections()
{
	if (o.dx11_use_legacy_light || !o.offscreen_reflecitons)
		return;

	GPU_EVENT(RENDER_REFLECTIONS);

	if (const auto* CurrentEnv = g_pGamePersistent->Environment().CurrentEnv)
	{
		Device.Statistic->TEST2.Begin();

		GPU_EVENT(FORWARD_REFLECTIONS);

		extern float g_fSCREEN;

		extern float r_ssaDISCARD;
		extern float r_ssaDONTSORT;
		extern float r_ssaLOD_A;
		extern float r_ssaLOD_B;
		extern float r_ssaHZBvsTEX;
		extern float r_ssaGLOD_start, r_ssaGLOD_end;

		auto saved_g_fSCREEN = g_fSCREEN;
		auto saved_r_ssaDISCARD = r_ssaDISCARD;
		auto saved_r_ssaDONTSORT = r_ssaDONTSORT;
		auto saved_r_ssaLOD_A = r_ssaLOD_A;
		auto saved_r_ssaLOD_B = r_ssaLOD_B;
		auto saved_r_ssaGLOD_start = r_ssaGLOD_start;
		auto saved_r_ssaGLOD_end = r_ssaGLOD_end;
		auto saved_r_ssaHZBvsTEX = r_ssaHZBvsTEX;

		u32 dwSize = Target->rt_Reflection->dwSize;

		float fov_factor = _sqr(90.f / Device.fFOV);
		g_fSCREEN = _sqr((float)dwSize) * fov_factor * (EPS_S + ps_r__LOD);

		r_ssaDISCARD = _sqr(ps_r__ssaDISCARD) / g_fSCREEN;
		r_ssaDONTSORT = _sqr(ps_r__ssaDONTSORT / 3) / g_fSCREEN;

		r_ssaLOD_A = _sqr(ps_r2_ssaLOD_A / 3) / g_fSCREEN;
		r_ssaLOD_B = _sqr(ps_r2_ssaLOD_B / 3) / g_fSCREEN;

		r_ssaGLOD_start = _sqr(ps_r__GLOD_ssa_start / 3) / g_fSCREEN;
		r_ssaGLOD_end = _sqr(ps_r__GLOD_ssa_end / 3) / g_fSCREEN;
		r_ssaHZBvsTEX = _sqr(ps_r__ssaHZBvsTEX / 3) / g_fSCREEN;

		Fmatrix EnvProject;

		Fvector cmNorm[6];
		Fvector cmDir[6];

		cmDir[2].mul(Device.vCameraTop, +1.0f);
		cmDir[3].mul(Device.vCameraTop, -1.0f);

		cmNorm[2].mul(Device.vCameraDirection, -1.0f);
		cmNorm[3].mul(Device.vCameraDirection, +1.0f);

		cmDir[0].mul(Device.vCameraRight, +1.0f);
		cmDir[1].mul(Device.vCameraRight, -1.0f);

		cmNorm[0].mul(Device.vCameraTop, +1.0f);
		cmNorm[1].mul(Device.vCameraTop, +1.0f);

		cmDir[4].mul(Device.vCameraDirection, +1.0f);
		cmDir[5].mul(Device.vCameraDirection, -1.0f);

		cmNorm[4].mul(Device.vCameraTop, +1.0f);
		cmNorm[5].mul(Device.vCameraTop, +1.0f);

		EnvProject.build_projection
		(
			PI_DIV_2, 1.0f,
			Device.fViewportNear,
			CurrentEnv->far_plane * 0.4f
		);

		Fvector4 fog_color4 = 
		{
			CurrentEnv->fog_far,
			0.0f, 0.0f, 0.0f,
		};

		is_render_cubemap = true;

		phase = PHASE_REFLECT;
		r_pmask(true, false);

		const auto Options = GetSubspaceOptions();
		const bool DrawStatic = psDeviceFlags.test(rsDrawStatic);
		const bool DrawPortals = psGameFlags.test(rsDrawPortals);
		const float NearPlane = Device.fViewportNear;

		for (u32 Face = 0; Face < ReflectionGraphs.size(); ++Face)
		{
			GRHI->ClearTarget(Target->rt_Reflection->pRT[Face]);
			GRHI->ClearTarget(Target->rt_Reflection_temp->pRT[Face], &fog_color4.x);
			if (!pLastSector)
			{
				continue;
			}

			Fmatrix FaceView;
			FaceView.build_camera_dir(Device.vCameraPosition, cmDir[Face], cmNorm[Face]);
			Fmatrix Transform;
			Transform.mul(EnvProject, FaceView);
			auto& Cached = ReflectionGraphs[Face];
			if (!Cached)
			{
				Cached.emplace();
			}
			auto& Graph = *Cached;
			// Each cube face must match the camera that will sample it this frame.
			if (Graph.Sector != pLastSector || Graph.DrawStatic != DrawStatic || Graph.DrawPortals != DrawPortals ||
				Graph.NearPlane != NearPlane || !(Graph.Options == Options) ||
				std::memcmp(&Graph.Transform, &Transform, sizeof(Transform)) != 0)
			{
				PROF_EVENT("Render.VSLR.BuildGraph");
				Graph.Type = SubspaceCapture::ViewType::Reflection;
				Graph.Index = Face;
				Graph.Frame = Device.dwFrame;
				Graph.Sector = pLastSector;
				Graph.Transform = Transform;
				Graph.Options = Options;
				Graph.Origin = Device.vCameraPosition;
				Graph.NearPlane = NearPlane;
				Graph.DrawStatic = DrawStatic;
				Graph.DrawPortals = DrawPortals;
				Graph.DrawDynamic = false;
				SubspaceCapture::BuildStatic(Graph, ReflectionTraverser);
			}

			SubspaceCapture::GraphScope Scope(*this, &Graph);
			SubspaceCapture::ApplyPortals(&Graph);

			bool bRender = mapNormalPasses[0][0].size() || mapMatrixPasses[0][0].size();
			bRender |= mapNormalPasses[1][0].size() || mapMatrixPasses[1][0].size() || mapSorted.size();

			if (!bRender)
			{
				continue;
			}

			GRHI->ClearDepthStencil(Target->rt_Depth->pZRT, ERHI_CLEAR_TARGET::DEPTH, 1.0f, 0L);

			Target->u_setrt(dwSize, dwSize, Target->rt_Reflection->pRT[Face], Target->rt_Reflection_temp->pRT[Face], NULL, Target->rt_Depth->pZRT);
			RImplementation.rmNormal();

			RCache.set_Stencil(FALSE);
			RCache.set_ColorWriteEnable();

			RCache.set_xform_project(EnvProject);
			RCache.set_xform_view(FaceView);

			r_dsgraph_render_graph(0);
		}

		RCache.set_xform_project(SceneDepth::Projection(Device.mProject));
		RCache.set_xform_view(Device.mView);

		is_render_cubemap = false;
		phase = PHASE_NORMAL;

		g_fSCREEN = saved_g_fSCREEN;
		r_ssaDISCARD = saved_r_ssaDISCARD;
		r_ssaDONTSORT = saved_r_ssaDONTSORT;
		r_ssaLOD_A = saved_r_ssaLOD_A;
		r_ssaLOD_B = saved_r_ssaLOD_B;
		r_ssaGLOD_start = saved_r_ssaGLOD_start;
		r_ssaGLOD_end = saved_r_ssaGLOD_end;
		r_ssaHZBvsTEX = saved_r_ssaHZBvsTEX;

		Target->u_setrt(Target->rt_Reflection_forward, nullptr, nullptr);
		RImplementation.rmNormal();

		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);

		RCache.set_Element(Target->s_sslr->E[3]);
		RCache.set_Geometry(Target->FSTriangleGeom);

		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, 3, 0, 1);

		Target->u_setrt(dwSize, dwSize, nullptr, nullptr, nullptr, nullptr);
		GRHI->GenerateMips(Target->rt_Reflection_forward->pTexture->get_SRView());

		Device.Statistic->TEST2.End();
	}
}
