#include "stdafx.h"
#include "r1_GlowManager.h"
#include "StaticTraversalStats.h"
#include "dx10FixedConstants.h"

#include "../../xrEngine/IGame_Persistent.h"
#include "FBasicVisual.h"
#include "FVisual.h"
#include "../../xrEngine/CustomHUD.h"
#include "../../xrEngine/xr_object.h"

#include "QueryHelper.h"
#include "EditorDrawContext.h"

#include "OverlayAPI/FSR3Wrapper.h"

#include "../../xrEngine/GameFont.h"
#include "../../xrEngine/x_ray.h"
#include "SkeletonCustom.h"
#include "EditorRenderHost.h"
#include "../../xrEngine/IGame_Actor.h"
#include "../../xrEngine/IGame_UICustom.h"
#include "r1_LightPPA.h"

ICF	float	CalcSSADynamic				(const Fvector& C, float R)
{
    Fvector4 v_res1, v_res2;
	const Fmatrix& ViewProjection = RImplementation.GetViewProjection();
	ViewProjection.transform(v_res1, C);
	ViewProjection.transform(v_res2, Fvector(C).mad(Device.vCameraRight, R));
	return	v_res1.sub(v_res2).magnitude();
}
constexpr float base_fov = 67.f;

// Aproximate, adjusted by fov, distance from camera to position (For right work when looking though binoculars and scopes)
ICF float GetDistFromCamera(const Fvector& from_position)
{
	float distance = Device.vCameraPosition.distance_to(from_position);
	float fov_K = base_fov / RImplementation.GetViewFOV();
	float adjusted_distane = distance / fov_K;

	return adjusted_distane;
}

void CRender::render_main	(bool deffered, bool zfill)
{
	GPU_EVENT(render_main);
	if (Device.IsEditorMode())
	{
		EditorRenderMain(deffered);
		return;
	}

//	Msg						("---begin");
	if (deffered && phase == PHASE_NORMAL)
		RuntimeTerrainDrawCalls = 0;
	marker					++;
	CFrustum& SceneFrustum = IsScopeViewPass() ? ScopeFrustum : ViewBase;
	bool dont_test_sectors = Sectors.size() <= 1;

	// A level without a sector structure (procedural/sandbox levels carry no
	// scene hierarchy) still renders its dynamic objects: run the traversal when
	// the camera has a sector, or when there are no sectors at all.
	if (pLastSector || Sectors.empty())
	{
		//!!!
		//!!! BECAUSE OF PARALLEL HOM RENDERING TRY TO DELAY ACCESS TO HOM AS MUCH AS POSSIBLE
		//!!!
		if(deffered)
		{
			// Traverse object database
			g_SpatialSpace->q_frustum
			(
			lstRenderablesMain,
			ISpatial_DB::O_ORDERED,
			ESPATIAL_TYPE::RENDERABLE | ESPATIAL_TYPE::RENDERABLESHADOW | ESPATIAL_TYPE::PARTICLE | ESPATIAL_TYPE::LIGHTSOURCE,
			SceneFrustum);

			// Determine visibility for dynamic part of scene
			set_Object							(0);
			u32 uID_LTRACK						= 0xffffffff;
			if (phase == CRender::PHASE_NORMAL && GetViewPolicy().AdvancesFrameState)
			{
				// update light-vis for current entity / actor
				if (CObject* O = g_pGameLevel->CurrentViewEntity())
				{
					if(!O->getDestroy())
					{
						if (CROS_impl*	R = (CROS_impl*)O->ROS())
						{
							R->update(O);
						}
					}
				}

				if (lstRenderablesMain.size())
				{
					uLastLTRACK	++;
					uID_LTRACK = uLastLTRACK%lstRenderablesMain.size();

					// update light-vis for selected entity
					// track lighting environment
					if (IRenderable* renderable = (IRenderable*)lstRenderablesMain[uID_LTRACK]->dcast_Renderable())
					{
						if (CROS_impl* T = (CROS_impl*)renderable->renderable_ROS())
							T->update(renderable);
					}
				}
			}
		}
		Fmatrix mftrans;
		if(zfill)
		{
			Fmatrix m_project;
			m_project.build_projection(
				deg2rad(GetViewFOV()),
				Device.fASPECT, Device.fViewportNear,
				ps_r2_zfill * g_pGamePersistent->Environment().CurrentEnv->far_plane);
			if (IsScopeViewPass())
			{
				ScopeView.GetCamera().NarrowZFillProject(m_project);
			}
			mftrans.mul(m_project,Device.mView);
		}
		else
			mftrans = GetViewCullTransform();
		// Traverse sector/portal structure
		if (pLastSector && !dont_test_sectors)
		{
			PortalTraverser.traverse
				(
				pLastSector,
				SceneFrustum,
				vLastCameraPos,
				mftrans,
				(GetViewPolicy().UsesOcclusionCulling ? CPortalTraverser::VQ_HOM : 0) | CPortalTraverser::VQ_SSA | CPortalTraverser::VQ_FADE
				//. disabled scissoring (HW.Caps.bScissor?CPortalTraverser::VQ_SCISSOR:0)	// generate scissoring info
				);
		}

		// Dynamic objects are collected before static geometry: worker threads calculate their
		// skeletons while the static hierarchy is traversed
		CollectMainDynamic(deffered, dont_test_sectors);
		SkeletonUpdates.Launch();

		if (deffered && IsScopeViewPass() && !ScopeHOMReady)
		{
			ScopeHOMReady = HOM.IsReadyForMainView();
		}

		// Determine visibility for static geometry hierrarhy
		if(psDeviceFlags.test(rsDrawStatic))
		{
			PROF_EVENT("add_static")

			if (dont_test_sectors)
			{
				PROF_EVENT("add_static: non sector")
				// A sectorless level (sandbox) has no static hierarchy at all.
				if (!Sectors.empty())
				{
					CSector* sector = (CSector*)Sectors[0];
					set_Frustum(&SceneFrustum);
					add_Geometry(sector->root());
				}
			}
			else
			{
				if (psDeviceFlags.test(rsClearBB))
				{
					for (auto visual : Visuals)
					{
						r_dsgraph_insert_static(visual);
					}
				}
				else
				{
					const bool CaptureStats = deffered && phase == PHASE_NORMAL && !IsScopeViewPass() && !CaptureScopeStats && g_StaticTraversalStats.BeginFrame();
					for (u32 s_it = 0; s_it < PortalTraverser.r_sectors.size(); s_it++)
					{
						CSector* sector = (CSector*)PortalTraverser.r_sectors[s_it];
						dxRender_Visual* root = sector->root();
						if (CaptureStats)
						{
							g_StaticTraversalStats.BeginSector(sector);
						}

						for (u32 v_it = 0; v_it < sector->r_frustums.size(); v_it++)
						{
							set_Frustum(&(sector->r_frustums[v_it]));
							add_Geometry(root);
						}
						if (CaptureStats)
						{
							g_StaticTraversalStats.EndSector();
						}
					}
					if (CaptureStats)
					{
						g_StaticTraversalStats.EndFrame();
					}
				}
			}
		}
		PROF_EVENT("add_dynamic")
		SkeletonUpdates.Wait();
		RenderMainDynamic();

		if (g_pGameLevel && (!g_pGameLevel->IsParallel() || (g_hud != nullptr && g_pGameLevel->CurrentViewEntity() != nullptr)) && psDeviceFlags.test(rsDrawDynamic) && (phase==PHASE_NORMAL) && (GetViewPolicy().DrawsHud || ScopeView.DrawsHud()))
		{
			PROF_EVENT("Render HUD");
			g_hud->Render_Last();		// HUD
		}
	}
	else
	{
		set_Object(0);
		if (g_pGameLevel && (!g_pGameLevel->IsParallel() || (g_hud != nullptr && g_pGameLevel->CurrentViewEntity() != nullptr)) && psDeviceFlags.test(rsDrawDynamic) && (phase == PHASE_NORMAL) && (GetViewPolicy().DrawsHud || ScopeView.DrawsHud()))
		{
			PROF_EVENT("Render HUD");
			g_hud->Render_Last();		// HUD
		}
	}
}

void CRender::CollectMainDynamic(bool deffered, bool dont_test_sectors)
{
	PROF_EVENT("collect_dynamic")
	MainDynamic.clear();

	const bool use_full_detail_distance = ps_r1_full_detail_distance_scale < 1.f;
	const float full_detail_distance = use_full_detail_distance ?
		std::max(100.f, g_pGamePersistent->Environment().CurrentEnv->far_plane * ps_r1_full_detail_distance_scale) : 0.f;
	// Traverse frustums
	for (u32 o_it=0; o_it<lstRenderablesMain.size(); o_it++)
	{
		ISpatial*	spatial	= lstRenderablesMain[o_it].get();
		if	(0==spatial) continue;

		if (use_full_detail_distance &&
			Device.vCameraPosition.distance_to_sqr(spatial->sphere.P) > _sqr(full_detail_distance + spatial->sphere.R))
		{
			light* L = (spatial->type & ESPATIAL_TYPE::LIGHTSOURCE) != ESPATIAL_TYPE::NONE ?
				(light*)spatial->dcast_Light() : nullptr;
			if (!L || !L->flags.bHudMode)
				continue;
		}

		spatial->spatial_updatesector();
		CSector* sector = (CSector*)spatial->sector;
		if	(0==sector) continue;

		if ((spatial->type & ESPATIAL_TYPE::LIGHTSOURCE) != ESPATIAL_TYPE::NONE && deffered)
		{
			// hud lightsource
			if(light* L = (light*)(spatial->dcast_Light()))
			{
				if(L->flags.bHudMode)
				{
					MainDynamic.push_back({ nullptr, L, nullptr });
					continue;
				}
			}
		}

		const bool CheckScopeHOM = ScopeHOMReady && (spatial->type & ESPATIAL_TYPE::LIGHTSOURCE) == ESPATIAL_TYPE::NONE;
		if ((GetViewPolicy().UsesOcclusionCulling || CheckScopeHOM) && !HOM.visible(spatial->sphere, CheckScopeHOM ? CHOM::ScopeMargin : 0.0f))
		{
			continue;
		}
		if (L_Glows && phase == PHASE_NORMAL)
		{
			if (CGlow* glow = spatial->dcast_CGlow())
			{
				L_Glows->add(glow);
				continue;
			}
		}

		if ((spatial->type & ESPATIAL_TYPE::LIGHTSOURCE) != ESPATIAL_TYPE::NONE && deffered)
		{
			// lightsource
			if(light* L = (light*)(spatial->dcast_Light()))
			{
				if (L->get_LOD()>EPS_L&&!L->flags.bHudMode)
					MainDynamic.push_back({ nullptr, L, nullptr });
			}
			continue;
		}
		if (dont_test_sectors)
		{
			CollectMainRenderable(spatial, deffered);
		}
		else
		{
			if	(PortalTraverser.i_marker != sector->r_marker)	continue;	// inactive (untouched) sector
			for (u32 v_it=0; v_it<sector->r_frustums.size(); v_it++)
			{
				CFrustum&	view	= sector->r_frustums[v_it];
				if (!view.testSphere_dirty(spatial->sphere.P,spatial->sphere.R))	continue;

				CollectMainRenderable(spatial, deffered);
				if (IsScopeViewPass())
				{
					break;
				}
			}
		}
	}
}

void CRender::CollectMainRenderable(ISpatial* spatial, bool deffered)
{
	if ((spatial->type & ESPATIAL_TYPE::RENDERABLE) != ESPATIAL_TYPE::NONE && psDeviceFlags.test(rsDrawDynamic))
	{
		// renderable
		if (IRenderable* renderable = spatial->dcast_Renderable())
		{
			if (Device.vCameraPosition.distance_to_sqr(spatial->sphere.P) < _sqr(g_pGamePersistent->Environment().CurrentEnv->fog_distance))
			{
				CKinematics* pKin = nullptr;
				bool Render = spatial->sphere.R <= 1.f;
				if (CalcSSADynamic(spatial->sphere.P, spatial->sphere.R) > spatial->ssa_dyn_factor && GetDistFromCamera(spatial->sphere.P) < spatial->ssa_d_cam)
				{
					if (deffered)
					{
						pKin = PCKinematics((dxRender_Visual*)renderable->renderable.visual);
						if (pKin)
						{
							SkeletonUpdates.Add(pKin);
						}
					}
					Render = true;
				}

				if (Render)
				{
					MainDynamic.push_back({ renderable, nullptr, pKin });
				}
			}
		}
	}

	if ((spatial->type & ESPATIAL_TYPE::PARTICLE) != ESPATIAL_TYPE::NONE && (!deffered || LightingModeIsStaticRender()))
	{
		// renderable
		if	(IRenderable* renderable = spatial->dcast_Renderable())
		{
			MainDynamic.push_back({ renderable, nullptr, nullptr });
		}
	}
}

void CRender::RenderMainDynamic()
{
	for (const MainDynamicItem& Item : MainDynamic)
	{
		if (Item.Light)
		{
			Lights.add_light(Item.Light);
			continue;
		}

		if (Item.Skeleton)
		{
			Item.Skeleton->CalculateWallmarks();
		}

		if (WireframeObjectId == RenderWireframeStatic || (WireframeMode == 2 && WireframeObjectId == RenderWireframeTerrain))
			continue;

		const CObject* object = Item.Renderable->dcast_CObject();
		const bool selected = WireframeObjectId == RenderWireframeAll || (object != nullptr && object->ID() == WireframeObjectId);
		if (WireframeMode == 2 && !selected)
			continue;

		set_Object(Item.Renderable);
		if (WireframeMode == 1 || WireframeObjectId == RenderWireframeAll)
			Item.Renderable->renderable_Render();
		if (WireframeMode != 0 && selected && WireframeObjectId != RenderWireframeAll && Item.Renderable->renderable.visual != nullptr)
		{
			GRHI->StateManager->OverrideFillMode(true, D3DFILL_WIREFRAME);
			Models->RenderSingle((dxRender_Visual*)Item.Renderable->renderable.visual, Item.Renderable->renderable.xform, 1.f);
			GRHI->StateManager->OverrideFillMode(false, D3DFILL_SOLID);
		}
		set_Object(0);
	}
}

void CRender::RenderSceneLodsAndDetails(bool UpdateVisibility)
{
	r_dsgraph_render_lods(true, true);
	if (CDetailManager* ActiveDetails = GetDetails())
	{
		ActiveDetails->Render(UpdateVisibility);
	}
	DetailLayers_RenderBrush3D();
}

void CRender::RenderSceneGraphWireframe()
{
	if (WireframeMode == 0)
	{
		r_dsgraph_render_graph(0, true, true);
		return;
	}
	if (WireframeObjectId == RenderWireframeTerrain)
	{
		if (WireframeMode == 1)
			r_dsgraph_render_graph(0);
		if (RuntimeTerrainVisual != nullptr)
		{
			GRHI->StateManager->OverrideFillMode(true, D3DFILL_WIREFRAME);
			Models->RenderSingle(RuntimeTerrainVisual, Fidentity, 1.f);
			GRHI->StateManager->OverrideFillMode(false, D3DFILL_SOLID);
		}
		return;
	}
	if (WireframeObjectId != RenderWireframeAll && WireframeObjectId != RenderWireframeStatic)
	{
		if (WireframeMode == 1)
			r_dsgraph_render_graph(0);
		return;
	}
	if (WireframeMode == 2)
		GRHI->StateManager->OverrideFillMode(true, D3DFILL_WIREFRAME);
	r_dsgraph_render_graph(0);
	if (WireframeMode == 1)
	{
		GRHI->StateManager->OverrideFillMode(true, D3DFILL_WIREFRAME);
		r_dsgraph_render_graph(0);
	}
	GRHI->StateManager->OverrideFillMode(false, D3DFILL_SOLID);
}

void CRender::render_menu() {
	GPU_EVENT(render_menu);
	//	Globals
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
	RCache.set_Stencil(false);
	RCache.set_ColorWriteEnable();

	// Main Render
	{
		Target->u_setrt(Target->rt_Generic, 0, 0, 0);		// LDR RT
		rmNormal();

		g_pGamePersistent->OnRenderPPUI_main(!IsSecondaryScene);	// PP-UI
	}

	// Distort
	{
		Target->u_setrt(Target->rt_Generic_1, 0, 0, 0);		// Now RT is a distortion mask
		rmNormal();
		GRHI->ClearTarget(Target->rt_Generic_1->pRT, ERTColor::Gray);
		g_pGamePersistent->OnRenderPPUI_PP(!IsSecondaryScene);	// PP-UI
	}

	// Actual Display
	Target->u_setrt((u32)RCache.get_target_width(), (u32)RCache.get_target_height(), RImplementation.Target->rt_BackbufferLUT->pRT, nullptr, nullptr, nullptr);
	rmNormal();

	RCache.set_Shader(Target->s_menu);
	RCache.set_Geometry(Target->g_menu);

	Fvector2 p0, p1;
	u32 Offset;
	constexpr auto C = color_rgba(255, 255, 255, 255);
	float	_w = RCache.get_target_width();
	float	_h = RCache.get_target_height();
	float	d_Z = EPS_S;
	float	d_W = 1.f;

	p0.set(.5f / _w, .5f / _h);
	p1.set((_w + .5f) / _w, (_h + .5f) / _h);

	FVF::TL* pv = (FVF::TL*)RCache.Vertex.Lock(4, Target->g_menu->vb_stride, Offset);

	pv->set(EPS, float(_h + EPS), d_Z, d_W, C, p0.x, p1.y);	pv++;
	pv->set(EPS, EPS, d_Z, d_W, C, p0.x, p0.y);	pv++;
	pv->set(float(_w + EPS), float(_h + EPS), d_Z, d_W, C, p1.x, p1.y);	pv++;
	pv->set(float(_w + EPS), EPS, d_Z, d_W, C, p1.x, p0.y);	pv++;

	RCache.Vertex.Unlock(4, Target->g_menu->vb_stride);
	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, Offset, 0, 4, 0, 2);
}

#include "../../Include/xrRender/UIRender.h"

void CRender::RenderUI(Fcolor* color)
{
	auto pRT_0 = RCache.get_RT(0);
	auto pRT_1 = RCache.get_RT(1);
	auto pRT_2 = RCache.get_RT(2);
	auto pRT_3 = RCache.get_RT(3);

	auto dwWidth = Target->get_width();
	auto dwHeight = Target->get_height();

	auto pZRT = GRHI->GetDepthStencilView();

	ps_r_taa_jitter.set(0, 0, -1);
	ps_r_taa_jitter_full.set(ps_r_taa_jitter);

	GRHI->ClearDepthStencil(Target->rt_ui_depth->pZRT, ERHI_CLEAR_TARGET::DEPTH, 1.0f, 0L);
	Target->u_setrt(Target->rt_ui_color, NULL, Target->rt_ui_depth->pZRT);

	auto Scissor = UIRender->GetScissor();
	Scissor.mul(2, 2);

	UIRender->SetScissor(&Scissor);
	rmNormal();

	const bool HasBackground = Target->rt_BackbufferLUT->pRT == pRT_0;
	if (HasBackground)
	{
		Target->phase_ui_postprocess_copy();
	}
	else
	{
		GRHI->ClearTarget(Target->rt_ui_color->pRT, ERTColor::Transparent);
	}

	bool ui_saved = val_bUI;
	set_UI(true);
	r_dsgraph_render_ui();
	r_dsgraph_render_sorted_ui();
	set_UI(ui_saved);

	Scissor.div(2, 2);

	Target->u_setrt(dwWidth, dwHeight, pRT_0, pRT_1, pRT_2, pRT_3, pZRT);

	UIRender->SetScissor(&Scissor);
	RImplementation.rmNormal();

	Target->phase_ui_postprocess(color, HasBackground);
	++marker;
}

void CRender::Render()
{
	CRenderSceneScope SceneScope(this);
	GPU_EVENT(CRender_Render);
	VERIFY(0 == mapDistort.size() + mapHUDDistort.size());

	// The editors render their scene without a level, HUD or menu
	const bool EditorMode = Device.IsEditorMode();

	if (!EditorMode)
	{
		if (!IsSecondaryScene)
		{
			// A secondary scene may have rendered since the device frame began.
			RCache.set_xform_view(Device.mView);
			RCache.set_xform_project(Device.mProject);
			RCache.set_xform_view_old(Device.mView_old);
			RCache.set_xform_project_old(Device.mProject_old);
			rmNormal();
		}

		FixedConstants::UpdateFrame();
		FixedConstants::UpdateView();

		bool _menu_pp = g_pGamePersistent ? g_pGamePersistent->OnRenderPPUI_query() : false;

		// A parallel (viewer) session renders its scene, not the menu.
		if (_menu_pp && !(g_pGameLevel && g_pGameLevel->IsParallel()))
		{
			render_menu();
			return;
		};

		IMainMenu* pMainMenu = g_pGamePersistent ? g_pGamePersistent->m_pMainMenu : 0;
		bool bMenu = pMainMenu ? pMainMenu->CanSkipSceneRendering() : false;

		// A parallel scene is rendered even when its HUD resource is disabled.
		if (g_pGameLevel && g_pGameLevel->IsParallel())
			bMenu = false;
		else
			bMenu |= !(g_pGameLevel && g_hud);

		if (bMenu)
		{
			Target->u_setrt((u32)RCache.get_target_width(), (u32)RCache.get_target_height(), RImplementation.Target->rt_BackbufferLUT->pRT, nullptr, nullptr, nullptr);
			return;
		}
	}

	// A scene without a sun light (procedural/sandbox levels) gets the default
	// down-facing sun: the deferred pipeline dereferences sun_adapted freely.
	if (Lights.sun_adapted._get() == nullptr)
		Lights.LoadEditor();

	if (m_bFirstFrameAfterReset)
	{
		xrRender_apply_tf();
		m_bFirstFrameAfterReset = false;

		// Editors and independent scene targets redraw on demand: no skipped frame.
		if (!EditorMode && !IsSecondaryScene)
		{
			return;
		}
	}

	// Depth of a recent frame for the occlusion culling of this one
	if (EditorMode && EditorOcclusionCulling)
	{
		EditorHiZ.Fetch();
	}

	if (EditorMode && !EditorIsLit())
	{
		EditorRenderUnlit();
		return;
	}

	if (!EditorMode && LightingModeIsStaticRender())
	{
		render_static();
		return;
	}

	RImplementation.o.distortion = false;
	BeginSunShadowFrame();

	if (o.offscreen_reflecitons && !o.dx11_use_legacy_light)
	{
		ps_r_taa_jitter.set(0, 0, -1);
		ps_r_taa_jitter_full.set(ps_r_taa_jitter);

		render_reflections();
	}

	if(!IsSecondaryScene && (ps_r_scale_mode > 1 || ps_r2_aa_type == 3))
	{
		int32_t jitterPhaseCount = ffxFsr3UpscalerGetJitterPhaseCount((int32_t)RCache.get_width(), (int32_t)RCache.get_target_width());
		ffxFsr3UpscalerGetJitterOffset(&ps_r_taa_jitter_full.x, &ps_r_taa_jitter_full.y, Device.dwFrame, jitterPhaseCount);

		ps_r_taa_jitter_full = ps_r_taa_jitter_full.mul(ps_r_taa_jitter_scale);

		ps_r_taa_jitter.x = 2.0f * ps_r_taa_jitter_full.x / RCache.get_width();
		ps_r_taa_jitter.y = -2.0f * ps_r_taa_jitter_full.y / RCache.get_height();
		ps_r_taa_jitter.z = float(Device.dwFrame % jitterPhaseCount) / float(jitterPhaseCount) + EPS;
	}
	else
	{
		ps_r_taa_jitter.set(0, 0, -1);
		ps_r_taa_jitter_full.set(ps_r_taa_jitter);
	}

	Device.ScopePostprocessActive = false;
	Target->ScopePasses.BeginFrame();
	const bool HasScopeView = !EditorMode && !IsSecondaryScene && ScopeView.Prepare();
	// Shared item UI is rendered once before any world or HUD passes.
	GRHI->ClearTarget(Target->rt_ui_pda->pRT, ERTColor::Transparent);
	if (GActorInterface)
	{
		Target->u_setrt(Target->rt_ui_pda, 0, 0);
		rmNormal();

		GActorInterface->RenderItemUI();
	}

	SunShadowsShared = HasScopeView && HasSunLighting();
	if (SunShadowsShared)
	{
		RCache.set_Stencil(false);
		RCache.set_ColorWriteEnable();
		CaptureSunShadows();
	}

	ViewBase.CreateFromMatrix(Device.mFullTransform, FRUSTUM_P_LRTB | FRUSTUM_P_FAR);
	if (HasScopeView)
	{
		Fmatrix CullTransform = ScopeView.GetCamera().GetCullTransform();
		ScopeFrustum.CreateFromMatrix(CullTransform, FRUSTUM_P_LRTB | FRUSTUM_P_FAR);
		CaptureScopeStats = ScopeStatsRequested.exchange(false);
		ScopeView.Render(*this);
		ScopeHOMReady = false;
		Lights.package.clear();
	}
	else
	{
		ScopeView.DropHistory();
	}

	RenderScene(!HasScopeView);
	CaptureScopeStats = false;
}

void CRender::RenderScene(bool FirstView)
{
	const bool EditorMode = Device.IsEditorMode();
	const SViewPolicy& Policy = GetViewPolicy();

	if (NeedMotionVectors())
	{
		Target->u_setrt(Target->rt_Generic_0, Target->rt_Velocity, 0, 0);
		rmNormal();

		GRHI->ClearTarget(Target->rt_Generic_0->pRT);
		GRHI->ClearTarget(Target->rt_Velocity->pRT);
	}
	else
	{
		Target->u_setrt(Target->rt_Generic_0, 0, 0, 0);
		rmNormal();

		GRHI->ClearTarget(Target->rt_Generic_0->pRT);
	}

	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
	RCache.set_Stencil(false);

	g_pGamePersistent->Environment().RenderSky();

	RCache.set_xform_world(Fidentity);

	View = 0;

	if (Device.IsEditorMode() && g_EditorRenderHost)
	{
		g_EditorRenderHost->PrepareScene();
	}

	if (FirstView && !ps_r2_ls_flags.test(R2FLAG_EXP_MT_CALC))
	{
		HOM.Enable();
		HOM.Render(ViewBase);
	}
	ScopeHOMReady = IsScopeViewPass() && HOM.IsReadyForMainView();

	//******* Z-prefill calc - DEFERRER RENDERER
	{
		GPU_EVENT(DEFER_ZPREFILL);
		if (ps_r2_ls_flags.test(R2FLAG_ZFILL))
		{
			Device.Statistic->RenderCALC.Begin();
			r_pmask(true, false);	// enable priority "0"
			phase = PHASE_SMAP;
			render_main(false, true);
			r_pmask(true, false);	// disable priority "1"
			Device.Statistic->RenderCALC.End();

			// flush
			Target->phase_scene_prepare();
			RCache.set_ColorWriteEnable(false);
			{
				CEditorFillModeScope FillModeScope(EditorMode);
				r_dsgraph_render_graph(0);
			}
			RCache.set_ColorWriteEnable();
		}
		else
		{
			Target->phase_scene_prepare();
		}
	}

	//******* Main calc - DEFERRER RENDERER
	// Main calc
	Device.Statistic->RenderCALC.Begin			();
	r_pmask										(true,false,true);	// enable priority "0",+ capture wmarks
	phase										= PHASE_NORMAL;

	if (CaptureScopeStats)
	{
		CStaticTraversalStats::SectorCounters Counters;
		g_StaticTraversalStats.Current = &Counters;
		render_main(true);
		g_StaticTraversalStats.Current = nullptr;
		const bool Scope = IsScopeViewPass();
		const u32 Beams = u32(std::ranges::count_if(Lights.package.v_spot, [](const light* Light)
		{
			return Light->flags.HasBeamParams;
		}));
		Msg("* [scope] frame=%u view=%s fov=%.2f detail_fov=%.2f scale=%.3f hom_ready=%u visited=%u frustum=%u hom=%u duplicates=%u discard=%u inserted=%u unshadowed_beams=%u",
			Device.dwFrame, Scope ? "PiP" : "main", GetViewFOV(), Scope ? ScopeView.GetCamera().GetDetailFOV() : Device.fFOV,
			Scope ? ScopeView.GetCamera().GetScale() : 1.0f, u32(Scope ? ScopeHOMReady : HOM.IsReadyForMainView()),
			Counters.Visited, Counters.RejectFrustum, Counters.RejectHOM, Counters.InsertDuplicates, Counters.InsertDiscarded, Counters.Inserted, Beams);
	}
	else
	{
		render_main(true);
	}
	r_pmask										(true,false);	// disable priority "1"
	Device.Statistic->RenderCALC.End			();

	bool	split_the_scene_to_minimize_wait		= false;
	if (ps_r2_ls_flags.test(R2FLAG_EXP_SPLIT_SCENE))	split_the_scene_to_minimize_wait=true;

	if (mapHUDScopeMask.size() > 0 || !Policy.AllowsSceneSplit)
	{
		split_the_scene_to_minimize_wait = FALSE;
	}

	rmNormal();

	Target->u_setrt((u32)RCache.get_width(), (u32)RCache.get_height(), nullptr, nullptr, nullptr, RDepth);

	//******* Main render :: PART-0	-- first
	if (!split_the_scene_to_minimize_wait)
	{
		GPU_EVENT(DEFER_PART0_NO_SPLIT);
		CEditorFillModeScope FillModeScope(EditorMode);
		// level, DO NOT SPLIT
		Target->phase_scene_begin				();
		if (Policy.DrawsHud)
		{
			r_dsgraph_render_hud				();
			ScopeView.CaptureLens				(mapHUDScopeMask);
			r_dsgraph_render_scope				();
			Target->phase_scene_begin			();
		}
		else if (ScopeView.DrawsHud())
		{
			ScopeView.RenderHud					(*this);
		}
		RenderSceneGraphWireframe				();
		RenderSceneLodsAndDetails(Policy.AdvancesFrameState);
		Target->phase_scene_end					();
	}
	else
	{
		GPU_EVENT(DEFER_PART0_SPLIT);
		CEditorFillModeScope FillModeScope(EditorMode);
		// level, SPLIT
		Target->phase_scene_begin				();
		RenderSceneGraphWireframe				();
		Target->disable_aniso					();
	}

	{
		GPU_EVENT(DEFER_TEST_LIGHT_VIS);
		if(Lights.package.v_point.empty()&&Lights.package.v_spot.empty()&&Lights.package.v_shadowed.empty())
		{
			if (Policy.AdvancesFrameState)
			{
				HWOCC.occq_refresh();
			}
		}
		else
		{

			//******* Occlusion testing of volume-limited light-sources
			Target->phase_occq							();
			LP_normal.clear								();
			LP_pending.clear							();
			{
				// perform tests
				size_t	count = 0;
				light_Package&	LP	= Lights.package;

				// stats
				stats.l_shadowed	= (u32)LP.v_shadowed.size();
				stats.l_unshadowed	= (u32)(LP.v_point.size() + LP.v_spot.size());
				stats.l_total		= stats.l_shadowed + stats.l_unshadowed;

				// perform tests
				count = std::max(count, LP.v_point.size());
				count = std::max(count, LP.v_spot.size());
				count = std::max(count, LP.v_shadowed.size());
				for (size_t it = 0; it < count; it++)	{
					if (it<LP.v_point.size())		{
						light*	L			= LP.v_point	[it];
						if(UsesLightOcclusion(L))
						{
							L->vis_prepare		();
							if (L->vis.pending)	LP_pending.v_point.push_back	(L);
							else				LP_normal.v_point.push_back		(L);
						}
						else
							LP_normal.v_point.push_back		(L);
					}
					if (it<LP.v_spot.size())		{
						light*	L			= LP.v_spot		[it];
						if(UsesLightOcclusion(L))
						{
							L->vis_prepare		();
							if (L->vis.pending)	LP_pending.v_spot.push_back		(L);
							else				LP_normal.v_spot.push_back		(L);
						}
						else
							LP_normal.v_spot.push_back		(L);
					}
					if (it<LP.v_shadowed.size())	{
						light*	L			= LP.v_shadowed	[it];
						if(UsesLightOcclusion(L))
						{
							L->vis_prepare		();
							if (L->vis.pending)	LP_pending.v_shadowed.push_back	(L);
							else				LP_normal.v_shadowed.push_back	(L);
						}
						else
							LP_normal.v_shadowed.push_back	(L);
					}
				}
			}
			LP_normal.sort							();
			LP_pending.sort							();
		}
	}

   //******* Main render :: PART-1 (second)
	if (split_the_scene_to_minimize_wait)
	{
		GPU_EVENT(DEFER_PART1_SPLIT);
		CEditorFillModeScope FillModeScope(EditorMode);

		// level
		Target->phase_scene_begin				();
		r_dsgraph_render_hud					();
		RenderSceneLodsAndDetails(Policy.AdvancesFrameState);
		Target->phase_scene_end					();
	}

	Target->copy_position();

	if (EditorMode && EditorOcclusionCulling)
	{
		EditorHiZ.Build();
	}

	if (!!o.dx11_disable_motion_vectors && NeedMotionVectors())
	{
		Target->pharse_velocity();
	}

	static bool UseWinterPass = EngineExternal()[EEngineExternalRender::UseDynamicSnowMask];
	if(Policy.DrawsWinterMask && UseWinterPass && g_pGameLevel && g_pGameLevel->UseSnowmask)
	{
		GPU_EVENT(PhaseWinter);

		Target->u_setrt((u32)RCache.get_width(), (u32)RCache.get_height(), nullptr, nullptr, nullptr, nullptr);

		GRHI->SetUnorderedAccessViews(Target->rt_Color->pUAView, 0);
		GRHI->SetUnorderedAccessViews(Target->rt_Normal->pUAView, 1);
		GRHI->SetUnorderedAccessViews(Target->rt_Surface->pUAView, 2);

		Target->PhaseEffectSQ(EffectSQ::Winter);

		GRHI->SetUnorderedAccessViews(NULL, 0);
		GRHI->SetUnorderedAccessViews(NULL, 1);
		GRHI->SetUnorderedAccessViews(NULL, 2);
	}

	// Wall marks
	if(Wallmarks)
	{
		GPU_EVENT(DEFER_WALLMARKS);

		Target->phase_wallmarks();
		Wallmarks->Render(Policy.AdvancesFrameState);
	}

	// Update incremental shadowmap-visibility solver
	if (Policy.AdvancesFrameState)
	{
		GPU_EVENT(DEFER_FLUSH_OCCLUSION);

		for (u32 it = 0; it < Lights_LastFrame.size(); it++)
		{
			if (0 == Lights_LastFrame[it])
			{
				continue;
			}

			try
			{
				Lights_LastFrame[it]->svis.flushoccq();
			}
			catch (...)
			{
				Msg("! Failed to flush-OCCq on light [%d] %X", it, *(u32*)(&Lights_LastFrame[it]));
			}
		}

		Lights_LastFrame.clear	();
	}

	//	TODO: DX10: Implement DX10 rain.
	const bool PbrRainPuddles = !o.dx11_use_legacy_light && ps_r2_ls_flags_ext.test(R4FLAG_RAIN_PUDDLES) && (o.HasRainPuddleMask || o.ProceduralRainPuddles);
	if (Policy.DrawsRainWetness && (ps_r2_ls_flags.test(R3FLAG_DYN_WET_SURF) || PbrRainPuddles))
	{
		GPU_EVENT(DEFER_RAIN);
		render_rain();
	}

	rmNormal();

	if (HasSunLighting())
	{
		GPU_EVENT(DEFER_SUN);

		RImplementation.stats.l_visible++;
		render_sun_cascades();
		Target->increment_light_marker();
	}

	phase = PHASE_NORMAL;

	{
		GPU_EVENT(DEFER_SELF_ILLUM);
		Target->phase_accumulator();

		// Render emissive geometry, stencil - write 0x0 at pixel pos
		RCache.set_xform_project(GetViewProject());
		RCache.set_xform_view(Device.mView);

		// Stencil - write 0x1 at pixel pos -
		RCache.set_Stencil(true, D3DCMP_ALWAYS, 0x01, 0xff, 0xff, D3DSTENCILOP_KEEP, D3DSTENCILOP_REPLACE, D3DSTENCILOP_KEEP);
		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
		RCache.set_ColorWriteEnable();
		RImplementation.r_dsgraph_render_emissive();
	}

	// Lighting, non dependant on OCCQ
	{
		GPU_EVENT(DEFER_LIGHT_NO_OCCQ);
		Target->phase_accumulator();
		render_lights(LP_normal);
	}

	// Lighting, dependant on OCCQ
	{
		GPU_EVENT(DEFER_LIGHT_OCCQ);
		render_lights(LP_pending);
	}

	phase = PHASE_NORMAL;

	if (Policy.AppliesPostProcess)
	{
		GPU_EVENT(DEFER_LIGHT_COMBINE);
		Target->phase_combine();
	}
	else
	{
		Target->PhaseCombineScene();
	}

	VERIFY(0 == mapDistort.size() + mapHUDDistort.size());
}

void CRender::render_forward()
{
	VERIFY(0 == mapDistort.size() + mapHUDDistort.size());
	RImplementation.o.distortion = RImplementation.o.distortion_enabled;

	// level enable priority "1"
	r_pmask(false, true);
	phase = PHASE_NORMAL;

	EditorForwardPass = true;
	render_main(false);
	EditorForwardPass = false;
	mapLOD.clear();

	bool bSpecial = mapNormalPasses[1][0].size() || mapMatrixPasses[1][0].size();
	bSpecial |= mapNormalPasses[1][1].size() || mapMatrixPasses[1][1].size();

	if (GetViewPolicy().DrawsPuddles && ps_r2_ls_flags_ext.test(R4FLAG_PUDDLES))
	{
		GPU_EVENT(Forward_rendering_puddles);
		bSpecial |= Target->phase_puddles();
	}

	// May be WBOIT
	{
		CEditorFillModeScope FillModeScope(Device.IsEditorMode());
		r_dsgraph_render_graph(1);
	}

	bool bDistort = RImplementation.mapDistort.size() || RImplementation.mapHUDDistort.size();
	GRHI->ClearTarget(Target->rt_Generic_1->pRT, ERTColor::Gray);

	if (bDistort)
	{
		GPU_EVENT(render_distort_objects);
		Target->u_setrt(Target->rt_Generic_1, 0, 0, RDepth);

		RImplementation.rmNormal();
		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
		RCache.set_Stencil(FALSE);
		RCache.set_ColorWriteEnable();
		RImplementation.r_dsgraph_render_distort();
	}

	if(bDistort || bSpecial)
	{
		Target->u_setrt(Target->rt_Accumulator, 0, 0, 0);

		RCache.set_Element(Target->s_combine->E[1]);
		RCache.set_Geometry(Target->FSTriangleGeom);

		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, 3, 0, 1);
		Target->ScopePasses.CopySceneColor(Target->rt_Generic_0->pSurface, Target->rt_Accumulator->pSurface);
	}

	RImplementation.o.distortion = false;

	if(RImplementation.o.dx11_disable_motion_vectors)
	{
		Target->u_setrt(Target->rt_Generic_0, nullptr, RDepth);
	}
	else
	{
		Target->u_setrt(Target->rt_Generic_0, Target->rt_Velocity, RDepth);
	}

	PortalTraverser.fade_render();

	// Editor helpers under the blended geometry
	if (Device.IsEditorMode() && g_EditorRenderHost)
	{
		g_EditorRenderHost->DrawSceneHelpers();
	}

	{
		CEditorFillModeScope FillModeScope(Device.IsEditorMode());
		r_dsgraph_render_sorted(false);
	}

	// Item UI that lives in the scene keeps the world camera matrices, so it
	// stays attached to its holder instead of following the HUD camera.
	if (!IsScopeViewPass() && !IsSecondaryScene && g_hud && g_hud->RenderWorldItemUIQuery())
	{
		RCache.set_xform_world(Fidentity);
		RCache.set_xform_view(Device.mView);
		RCache.set_xform_project(GetViewProject());
		RCache.set_Stencil(FALSE);
		RCache.set_Z(TRUE);
		g_hud->RenderWorldItemUI();
		RCache.set_xform_world(Fidentity);
	}

	// Car 3D UI (dashboard text/video) is world-space and depth-tested; draw
	// it while the scene depth buffer is still bound, before post-processing.
	if (!IsScopeViewPass() && g_pGameLevel != nullptr &&
		(!IsSecondaryScene || g_pGameLevel->IsParallel()) &&
		g_pGameLevel->RenderCarUI3DQuery())
	{
		const Fmatrix SavedWorld = RCache.get_xform_world();
		const Fmatrix SavedView = RCache.get_xform_view();
		const Fmatrix SavedProject = RCache.get_xform_project();
		RCache.set_xform_world(Fidentity);
		RCache.set_xform_view(Device.mView);
		RCache.set_xform_project(GetViewProject());
		RCache.set_Stencil(FALSE);
		RCache.set_Z(TRUE);
		g_pGameLevel->RenderCarUI3D();
		RCache.set_xform_world(SavedWorld);
		RCache.set_xform_view(SavedView);
		RCache.set_xform_project(SavedProject);
	}

	g_pGamePersistent->Environment().RenderLast();
	if (GetViewPolicy().DrawsVolumetric)
	{
		Target->phase_combine_volumetric();
	}

	if (!GetViewPolicy().DrawsHud)
	{
		if (ScopeView.DrawsHud())
		{
			ScopeView.RenderSortedHud(*this);
		}
		return;
	}

	const bool bHUD_UI = g_hud && g_hud->RenderActiveItemUIQuery();
	if(bSpecial = mapHUDSorted.size() > 0; bSpecial || mapHUDEmissive.size() > 0 || bHUD_UI)
	{
		if(bSpecial)
		{
			bool HasLens = false;
			bool LensOnly = true;
			for (const auto& Node : mapHUDSorted)
			{
				HasLens |= Node.val.se->flags.WritesLensMask;
				LensOnly &= Node.val.se->flags.WritesLensMask;
				if (!Node.val.se->flags.ScopePostprocess)
				{
					Device.ScopePostprocessActive = false;
				}
			}
			HasLens = HasLens && Device.ScopeView.IsSupported();
			Target->ScopePasses.PrepareLensColor(HasLens, LensOnly);

			if (HasLens)
			{
				ScopeView.CaptureLens(mapHUDSorted);
				Target->ScopePasses.StoreMainViewIfMissing(false, true);
				Target->ScopePasses.BeginLensDraw();
			}
		}

		r_dsgraph_render_sorted_hud();
	}
}
