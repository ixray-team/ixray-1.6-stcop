#include "stdafx.h"
#include "../../xrEngine/Autotest.h"
#include "Platform/TextureBudget.h"
#include "../xrRender/ResourceManager.h"

#include "../../xrEngine/IGame_Persistent.h"
#include "../xrRender/FBasicVisual.h"
#include "../../xrEngine/CustomHUD.h"
#include "../../xrEngine/xr_object.h"

#include "../xrRender/QueryHelper.h"

#include "OverlayAPI/FSR3Wrapper.h"

#include "../../xrEngine/GameFont.h"
#include "../../xrEngine/x_ray.h"
#include "../xrRender/SkeletonCustom.h"
#include "../../xrEngine/IGame_Actor.h"
#include "../xrRender/FullDetailDistance.h"
#include "../xrRender/dxRenderDeviceRender.h"
#include "../../xrCore/FTimerScope.h"
#include <cstring>

ICF float CalcSSADynamic(const Fvector& C, float R, const Fmatrix& ViewProjection = Device.mFullTransform, const Fvector& CameraRight = Device.vCameraRight)
{
	Fvector4 v_res1, v_res2;
	ViewProjection.transform(v_res1, C);
	ViewProjection.transform(v_res2, Fvector(C).mad(CameraRight, R));
	return	v_res1.sub(v_res2).magnitude();
}
constexpr float base_fov = 67.f;

// Aproximate, adjusted by fov, distance from camera to position (For right work when looking though binoculars and scopes)
ICF float GetDistFromCamera(const Fvector& from_position, const Fvector& Camera = Device.vCameraPosition)
{
	float distance = Camera.distance_to(from_position);
	float fov_K = base_fov / Device.fFOV;
	float adjusted_distane = distance / fov_K;

	return adjusted_distane;
}

static void QueryMainRenderables(xr_vector<ISpatialShared>& Renderables, const CFrustum& Frustum)
{
	g_SpatialSpace->q_frustum(Renderables, ISpatial_DB::O_ORDERED,
		ESPATIAL_TYPE::RENDERABLE | ESPATIAL_TYPE::RENDERABLESHADOW | ESPATIAL_TYPE::PARTICLE | ESPATIAL_TYPE::LIGHTSOURCE, Frustum);
}

void CRender::QueryCameraObjects()
{
	PROF_EVENT("Render.Camera.QueryObjects");
	// The camera uses current visibility. Resolve its mutable sector cache
	// before shadow selection reads the same spatial nodes on the game task.
	CFrustum Frustum;
	Frustum.CreateFromMatrix(WorldBoneView, FRUSTUM_P_LRTB | FRUSTUM_P_FAR);
	QueryMainRenderables(WorldRenderables, Frustum);
	for (const auto& Spatial : WorldRenderables)
	{
		Spatial->spatial_updatesector();
	}
}

void CRender::BuildNextDynamics()
{
	PROF_EVENT("Render.Subspace.PrepareNext");
	xr_vector<ISpatialShared> Scene;
	QueueWorldBones(&Scene);
	Subspaces.PrepareDynamics(Scene, WorldBoneInputs, CaptureActorShadow);
	// 3D UI rendering temporarily replaces the live camera while this task runs.
	Subspaces.SubmitCasters(Device.vCameraPosition_saved, Device.fFOV);
}

void CRender::QueueWorldBones(xr_vector<ISpatialShared>* Scene)
{
	PROF_EVENT("Render.WorldBones.Queue");
	CFrustum Frustum;
	Frustum.CreateFromMatrix(WorldBoneView, FRUSTUM_P_LRTB | FRUSTUM_P_FAR);
	if (Scene)
	{
		// A zero plane mask includes off-camera casters in the same traversal.
		CFrustum All;
		All.CreateFromMatrix(WorldBoneView, 0);
		QueryMainRenderables(*Scene, All);
		WorldBoneInputs.clear();
		for (const auto& Spatial : *Scene)
		{
			if (Frustum.testSphere_dirty(Spatial->sphere.P, Spatial->sphere.R))
			{
				WorldBoneInputs.push_back(Spatial);
			}
		}
	}
	else
	{
		QueryMainRenderables(WorldRenderables, Frustum);
	}
	const auto& Camera = Device.vCameraPosition_saved;
	const bool CollectEarlyLights = !Scene && g_SpotShadowRecordingMode == 2;
	WorldLights.clear();

	const auto* ViewObject = g_pGameLevel->CurrentViewEntity();
	const auto* ViewRoot = ViewObject ? ViewObject->H_Root() : nullptr;
	const auto* ActorObject = g_pGameLevel->CurrentEntity();
	const auto* ActorRoot = ActorObject ? ActorObject->H_Root() : nullptr;
	const float FogDistanceSquared = _sqr(g_pGamePersistent->Environment().CurrentEnv->fog_distance);
	const float FullDetail = FullDetailDistance::Get();
	for (const auto& Spatial : (Scene ? WorldBoneInputs : WorldRenderables))
	{
		if (CollectEarlyLights && (Spatial->type & ESPATIAL_TYPE::LIGHTSOURCE) != ESPATIAL_TYPE::NONE)
		{
			WorldLights.push_back(Spatial.get());
		}
		if ((Spatial->type & ESPATIAL_TYPE::RENDERABLE) == ESPATIAL_TYPE::NONE ||
			Camera.distance_to_sqr(Spatial->sphere.P) >= FogDistanceSquared ||
			FullDetailDistance::IsBeyond(*Spatial, FullDetail, Camera) ||
			CalcSSADynamic(Spatial->sphere.P, Spatial->sphere.R, WorldBoneView, Device.vCameraRight_saved) <= Spatial->ssa_dyn_factor ||
			GetDistFromCamera(Spatial->sphere.P, Camera) >= Spatial->ssa_d_cam)
		{
			continue;
		}
		const auto* Object = Spatial->dcast_CObject();
		if (!Object || Object->getDestroy())
		{
			continue;
		}
		if (PublishWorldPoses)
		{
			if (auto* Renderable = Spatial->dcast_Renderable())
			{
				Subspaces.QueuePose(Renderable->renderable.visual);
			}
			continue;
		}
		const auto* Root = Object->H_Root();
		if (Root != ViewRoot && Root != ActorRoot)
		{
			WorldBoneInputs.push_back(Spatial);
		}
	}
}

void CRender::CalculateWorldBones()
{
	PROF_EVENT("Render.WorldBones.Prepare");
	u32 Calculated = 0;
	for (const auto& Spatial : WorldBoneInputs)
	{
		auto* Renderable = Spatial->dcast_Renderable();
		auto* Bones = Renderable ? static_cast<CKinematics*>(PKinematics(Renderable->renderable.visual)) : nullptr;
		if (Bones && !Bones->HasCurrentPose())
		{
			Bones->CalculateBones(true);
			++Calculated;
		}
	}
#if defined(IXRAY_PROFILER)
	OPTICK_TAG("World skeletons calculated", Calculated);
#endif
}

void CRender::WaitForWorldBones()
{
	auto State = WorldBones.load(std::memory_order_acquire);
	if (State == WorldBoneState::Pending &&
		WorldBones.compare_exchange_strong(State, WorldBoneState::Idle, std::memory_order_acq_rel))
	{
		// A queued game task can still be picked up by the primary thread at the end of the frame.
		PROF_EVENT("Render.WorldBones.GameTaskLate");
		return;
	}
	if (State == WorldBoneState::Running)
	{
		PROF_EVENT("Render.WorldBones.Wait");
		WorldBones.wait(State, std::memory_order_acquire);
	}
}

void CRender::UpdateWorldSkeleton(IRenderable& Renderable)
{
	if (auto* Bones = static_cast<CKinematics*>(PKinematics(Renderable.renderable.visual)))
	{
		if (!PublishWorldPoses && (!g_PrepareWorldBones || !Bones->HasCurrentPose()))
		{
			PROF_EVENT("Render.WorldBones.Immediate");
			Bones->CalculateBones(true);
		}
		Bones->CalculateWallmarks();
	}
}

void CRender::UpdateMainLightTracking()
{
	if (auto* Object = g_pGameLevel->CurrentViewEntity(); Object && !Object->getDestroy())
	{
		if (auto* Tracker = static_cast<CROS_impl*>(Object->ROS()))
		{
			Tracker->update(Object);
		}
	}
	if (!lstRenderablesMain.empty())
	{
		++uLastLTRACK;
		const auto Index = uLastLTRACK % lstRenderablesMain.size();
		if (auto* Renderable = lstRenderablesMain[Index]->dcast_Renderable())
		{
			if (auto* Tracker = static_cast<CROS_impl*>(Renderable->renderable_ROS()))
			{
				Tracker->update(Renderable);
			}
		}
	}
}

void CRender::CollectMainLight(ISpatial& Spatial, float DetailDistance)
{
	auto* Light = static_cast<light*>(Spatial.dcast_Light());
	if (!Light || (FullDetailDistance::IsBeyond(Spatial, DetailDistance) && !Light->flags.bHudMode))
	{
		return;
	}
	Spatial.spatial_updatesector();
	if (Spatial.sector && (Light->flags.bHudMode || (HOM.visible(Spatial.sphere) && Light->get_LOD() > EPS_L)))
	{
		Lights.add_light(Light);
	}
}

CRender::SpotDetailPreparation CRender::PrepareSpotShadowRecording()
{
	const bool PrepareDetails = Details && g_SpotShadowRecordingMode == 2 && g_SpotShadowDetailsWorker &&
		ps_r2_ls_flags.test(R2FLAG_LIGHTS_DETAILS) && !Lights.package.v_shadowed.empty();
	const bool DetailsPrepared = PrepareDetails && Details->PrepareRender();
	if (g_SpotShadowRecordingMode)
	{
		if (!SpotShadowRecorder)
		{
			SpotShadowRecorder = xr_make_unique<SpotShadowRecording>();
		}
		SpotShadowRecorder->Prepare(*this, Lights.package, g_SpotShadowRecordingMode, DetailsPrepared);
	}
	else if (SpotShadowRecorder)
	{
		SpotShadowRecorder.reset();
	}
	if (!PrepareDetails)
	{
		return SpotDetailPreparation::DrawNormally;
	}
	return DetailsPrepared ? SpotDetailPreparation::Prepared : SpotDetailPreparation::Unavailable;
}

bool CRender::render_main(bool deffered, bool DrawStaticBeforeBones, SpotDetailPreparation* EarlySpotDetails)
{
	DiscardCameraStaticDraws();
	bool StaticDrawn = false;
	bool HudCollected = false;
	const auto CollectHud = [&]
	{
		PROF_EVENT("Render HUD");
		// First-person legs use world projection but keep the pose copied by player_hud.
		const bool Previous = CollectingHud;
		CollectingHud = true;
		xr_scope_exit RestoreHud([this, Previous] { CollectingHud = Previous; });
		g_hud->Render_Last();
		HudCollected = true;
	};
	GPU_EVENT(render_main);
//	Msg						("---begin");
	marker					++;
	bool dont_test_sectors = Sectors.size() <= 1;

	// Calculate sector(s) and their objects
	if (pLastSector)		
	{
		const bool UsePreparedFrustum = deffered && WorldBoneFrame == Device.dwFrame &&
			std::memcmp(&WorldBoneView, &Device.mFullTransform, sizeof(Fmatrix)) == 0;
		if (deffered)
		{
			set_Object(nullptr);
			if (phase == PHASE_NORMAL && WorldBoneFrame != Device.dwFrame)
			{
				UpdateMainLightTracking();
			}
		}
		if (deffered)
		{
			if (UsePreparedFrustum)
			{
				lstRenderablesMain.swap(WorldRenderables);
			}
			else
			{
				QueryMainRenderables(lstRenderablesMain, ViewBase);
			}
		}
		const bool HasScope = DrawStaticBeforeBones && (mapHUDScopeMask.size() != 0 || DEV->HasScopeMaskElements());
		const bool CollectScopeEarly = HasScope && PublishWorldPoses && CaptureActorShadow;
		const bool DrawStaticEarly = DrawStaticBeforeBones && (!HasScope || CollectScopeEarly);
		// Traverse sector/portal structure
		if (!dont_test_sectors)
		{
			PortalTraverser.traverse	
				(
				pLastSector,
				ViewBase,
				vLastCameraPos,
				Device.mFullTransform,
				CPortalTraverser::VQ_HOM + CPortalTraverser::VQ_SSA + CPortalTraverser::VQ_FADE,
				StaticCapture && psDeviceFlags.test(rsDrawStatic)
				//. disabled scissoring (HW.Caps.bScissor?CPortalTraverser::VQ_SCISSOR:0)	// generate scissoring info
				);
		}
		const float full_detail_distance = FullDetailDistance::Get();
		if (EarlySpotDetails)
		{
			PROF_EVENT("Render.SpotShadow.QueueEarly");
			if (UsePreparedFrustum && !PublishWorldPoses)
			{
				for (auto* Spatial : WorldLights)
				{
					CollectMainLight(*Spatial, full_detail_distance);
				}
			}
			else
			{
				for (const auto& Spatial : lstRenderablesMain)
				{
					if (Spatial && (Spatial->type & ESPATIAL_TYPE::LIGHTSOURCE) != ESPATIAL_TYPE::NONE)
					{
						CollectMainLight(*Spatial, full_detail_distance);
					}
				}
			}
			*EarlySpotDetails = PrepareSpotShadowRecording();
		}
		// Determine visibility for static geometry hierrarhy
		if (psDeviceFlags.test(rsDrawStatic) && !AdoptStaticScene(deffered, dont_test_sectors))
		{
			PROF_EVENT("add_static")

			if (dont_test_sectors)
			{
				CSector* sector = (CSector*)Sectors[0];
				set_Frustum(&ViewBase);
				add_Geometry(sector->root());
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
					for (u32 s_it = 0; s_it < PortalTraverser.r_sectors.size(); s_it++)
					{
						CSector* sector = (CSector*)PortalTraverser.r_sectors[s_it];
						dxRender_Visual* root = sector->root();

						for (u32 v_it = 0; v_it < sector->r_frustums.size(); v_it++) 
						{
							set_Frustum(&(sector->r_frustums[v_it]));
							add_Geometry(root);
						}
					}
				}
			}
		}
		if (DrawStaticEarly)
		{
			if (CollectScopeEarly)
			{
				CollectHud();
				set_Object(nullptr);
			}
			Device.Statistic->RenderCALC.End();
			{
				PROF_EVENT("Render.GBuffer.EarlyStatic");
				CScopeTimer Timer(Device.Statistic->RenderDUMP);
				rmNormal();
				Target->phase_scene_begin();
				if (HudCollected && mapHUDScopeMask.size())
				{
					// The lens samples HUD depth before the world writes it.
					r_dsgraph_render_hud();
					r_dsgraph_render_scope();
					Target->phase_scene_begin();
				}
				DrawCameraOpaqueStatic();
			}
			Device.Statistic->RenderCALC.Begin();
			StaticDrawn = true;
		}
		if (deffered && phase == PHASE_NORMAL && WorldBoneFrame == Device.dwFrame)
		{
			if (!PublishWorldPoses)
			{
				WaitForWorldBones();
			}
			UpdateMainLightTracking();
		}
		PROF_EVENT("add_dynamic")
#if defined(IXRAY_PROFILER)
		OPTICK_TAG("World bones preparation mode", g_PrepareWorldBones);
#endif
		// Traverse frustums
		for (u32 o_it=0; o_it<lstRenderablesMain.size(); o_it++)
		{
			ISpatial*	spatial	= lstRenderablesMain[o_it].get();
			if	(0==spatial) continue;

			const bool IsLight = (spatial->type & ESPATIAL_TYPE::LIGHTSOURCE) != ESPATIAL_TYPE::NONE;
			if (deffered && IsLight)
			{
				if (!EarlySpotDetails)
				{
					CollectMainLight(*spatial, full_detail_distance);
				}
				continue;
			}
			if (FullDetailDistance::IsBeyond(*spatial, full_detail_distance))
			{
				const auto* L = IsLight ? static_cast<light*>(spatial->dcast_Light()) : nullptr;
				if (!L || !L->flags.bHudMode)
					continue;
			}

			spatial->spatial_updatesector();
			CSector* sector = (CSector*)spatial->sector;
			if	(0==sector) continue;

			if(!HOM.visible(spatial->sphere)) continue;

			if (dont_test_sectors)
			{
				if ((spatial->type & ESPATIAL_TYPE::RENDERABLE) != ESPATIAL_TYPE::NONE && psDeviceFlags.test(rsDrawDynamic))
				{
					// renderable
					if (IRenderable* renderable = spatial->dcast_Renderable())
					{
						if (Device.vCameraPosition.distance_to_sqr(spatial->sphere.P) < _sqr(g_pGamePersistent->Environment().CurrentEnv->fog_distance))
						{
							if (CalcSSADynamic(spatial->sphere.P, spatial->sphere.R) > spatial->ssa_dyn_factor && GetDistFromCamera(spatial->sphere.P) < spatial->ssa_d_cam)
							{
								if (deffered)
								{
									UpdateWorldSkeleton(*renderable);
								}
								if (spatial->sphere.R > 1.f)
								{
									// Rendering
									set_Object(renderable);
									renderable->renderable_Render();
									set_Object(0);
								}
							}
							if (spatial->sphere.R <= 1.f)
							{
								// Rendering
								set_Object(renderable);
								renderable->renderable_Render();
								set_Object(0);
							}
						}
					}
				}
				
				if ((spatial->type & ESPATIAL_TYPE::PARTICLE) != ESPATIAL_TYPE::NONE && !deffered)
				{
					// renderable
					if	(IRenderable* renderable = spatial->dcast_Renderable())
					{
						// Rendering
						set_Object						(renderable);
						renderable->renderable_Render();
						set_Object						(0);
					}
				}
			}
			else
			{
				if	(PortalTraverser.i_marker != sector->r_marker)	continue;	// inactive (untouched) sector
				for (u32 v_it=0; v_it<sector->r_frustums.size(); v_it++)
				{
					CFrustum&	view	= sector->r_frustums[v_it];
					if (!view.testSphere_dirty(spatial->sphere.P,spatial->sphere.R))	continue;

					if ((spatial->type & ESPATIAL_TYPE::RENDERABLE) != ESPATIAL_TYPE::NONE && psDeviceFlags.test(rsDrawDynamic))
					{
						// renderable
						if	(IRenderable* renderable = spatial->dcast_Renderable())
						{
							if(Device.vCameraPosition.distance_to_sqr(spatial->sphere.P)<_sqr(g_pGamePersistent->Environment().CurrentEnv->fog_distance))
							{
								if(CalcSSADynamic(spatial->sphere.P,spatial->sphere.R)>spatial->ssa_dyn_factor&&GetDistFromCamera(spatial->sphere.P)<spatial->ssa_d_cam)
								{
									if(deffered)
									{
										UpdateWorldSkeleton(*renderable);
									}
									if(spatial->sphere.R>1.f)
									{
										// Rendering
										set_Object						(renderable);
										renderable->renderable_Render();
										set_Object						(0);
									}
								}
								if(spatial->sphere.R<=1.f)
								{
									// Rendering
									set_Object						(renderable);
									renderable->renderable_Render();
									set_Object						(0);
								}
							}
						}
					}

					if ((spatial->type & ESPATIAL_TYPE::PARTICLE) != ESPATIAL_TYPE::NONE && !deffered)
					{
						// renderable
						if	(IRenderable* renderable = spatial->dcast_Renderable())
						{
							// Rendering
							set_Object						(renderable);
							renderable->renderable_Render();
							set_Object						(0);
						}
					}
				}
			}
		}
	}
	else
	{
		set_Object(0);
	}
	if (!HudCollected && g_pGameLevel && psDeviceFlags.test(rsDrawDynamic) && phase == PHASE_NORMAL)
	{
		CollectHud();
	}
	return StaticDrawn;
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

		g_pGamePersistent->OnRenderPPUI_main();	// PP-UI
	}

	// Distort
	{
		Target->u_setrt(Target->rt_Generic_1, 0, 0, 0);		// Now RT is a distortion mask
		rmNormal();
		GRHI->ClearTarget(Target->rt_Generic_1->pRT, ERTColor::Gray);
		g_pGamePersistent->OnRenderPPUI_PP();	// PP-UI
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

CRenderTarget::IconEntry* CRender::FindIcon(const Irect& Rect, bool& Hit)
{
	const u32 Now = Device.dwTimeContinual;
	const u32 CacheBudget = u32(g_TextureIconCache) * 1024 * 1024;
	const u32 TileWidth = u32(Rect.right - Rect.left) * 2;
	const u32 TileHeight = u32(Rect.bottom - Rect.top) * 2;
	const u32 TileBytes = TileWidth * TileHeight * 8;
	auto* Root = std::exchange(IconVisual, nullptr);
	auto* Bones = Root ? Root->dcast_PKinematics() : nullptr;
	bool Eligible = Streamer && Bones && CacheBudget >= TileBytes && TileWidth <= 512 && TileHeight <= 512 &&
		mapUI.size() && !mapUIEmissive.size() && !mapUISorted.size() && Target->IconPass();

	// Cache only opaque, fully resident draws. Keep a complete key instead
	// of relying on model names shared by weapons with different attachments.
	xr_vector<u8> Key;
	const auto Append = [&Key](const auto& Value)
	{
		const auto* First = reinterpret_cast<const u8*>(&Value);
		Key.insert(Key.end(), First, First + sizeof(Value));
	};
	if (Eligible)
	{
		Key.reserve(512);
		Append(Root);
		Append(Rect);
		Append(TileWidth);
		Append(TileHeight);
		Append(Device.mProject);
		Append(Device.mView);
		Append(dxRenderDeviceRender::Instance().UIIconTint);
		if (const auto* Light = Device.m_pRender->GetUIIconLighting())
		{
			Append(*Light);
		}
		for (u16 Bone = 0; Bone < Bones->LL_BoneCount(); ++Bone)
		{
			Append(Bones->LL_GetBoneVisible(Bone));
			Append(Bones->LL_GetBoneInstance(Bone).mRenderTransform);
		}
		for (const auto& Node : mapUI)
		{
			Append(Node.val.pVisual);
			Append(Node.val.Matrix);
			Append(Node.val.se);
			for (const auto& Pass : Node.val.se->passes)
			{
				if (!Pass || !Pass->T)
				{
					Eligible = false;
					break;
				}
				for (const auto& [Slot, Texture] : *Pass->T)
				{
					if (Texture && !Texture->isUser())
					{
						const auto* View = Texture->GetLoadedStaticView();
						Eligible &= View && Streamer->IconReady(*Texture);
						Append(View);
					}
				}
			}
		}
	}

	CRenderTarget::IconEntry* Entry = nullptr;
	if (Eligible)
	{
		auto& Entries = Target->IconCache;
		u32 Bytes = 0;
		for (auto& Candidate : Entries)
		{
			Bytes += Candidate.Bytes;
			if (Candidate.Key == Key)
			{
				Entry = &Candidate;
				Hit = Now - Entry->Rendered < 1000;
				break;
			}
		}
		if (!Entry && Bytes + TileBytes <= CacheBudget && Entries.size() < 64)
		{
			Entry = &Entries.emplace_back();
			string64 Name;
			xr_sprintf(Name, "$user$icon_cache_%u", Target->IconSerial++);
			Entry->Image.create(Name, TileWidth, TileHeight, ERHI_FORMAT::R16G16B16A16_FLOAT);
			Entry->Key = std::move(Key);
			Entry->Bytes = TileBytes;
		}
		if (Entry)
		{
			Entry->LastDraw = Now;
		}
	}

	return Entry;
}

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

	const auto Rect = UIRender->GetScissor();
	const bool CanCrop = GRHI->DevicePtr->FeatureLevel >= D3D_FEATURE_LEVEL_11_0 &&
		Rect.left >= 0 && Rect.top >= 0 && Rect.right <= int(dwWidth) && Rect.bottom <= int(dwHeight) &&
		Rect.right > Rect.left && Rect.bottom > Rect.top;
	const u32 Width = CanCrop ? u32(Rect.right - Rect.left) : dwWidth;
	const u32 Height = CanCrop ? u32(Rect.bottom - Rect.top) : dwHeight;
	const int Left = CanCrop ? Rect.left : 0;
	const int Top = CanCrop ? Rect.top : 0;
	Target->EnsureIconTargets(Width * 2, Height * 2);

	const bool HasBackground = Target->rt_BackbufferLUT->pRT == pRT_0;
	bool Hit = false;
	if (Streamer)
	{
		Streamer->SmallIcon = Width * 1080 <= 64 * dwHeight && Height * 1080 <= 64 * dwHeight;
	}
	auto* Entry = CanCrop ? FindIcon(Rect, Hit) : nullptr;
	IconVisual = nullptr;

	// Shift the original viewport instead of changing projection or sample density.
	Irect Scissor = Rect;
	Scissor.sub(Left, Top);
	Scissor.mul(2, 2);
	UIRender->SetScissor(&Scissor);
	RHIViewport IconView{-2.f * Left, -2.f * Top, 2.f * dwWidth, 2.f * dwHeight};
	const auto Background = [&]()
	{
		Target->u_setrt(Target->rt_ui_color, nullptr, Target->rt_ui_depth->pZRT);
		GRHI->SetViewport(IconView);
		if (HasBackground)
		{
			Target->phase_ui_postprocess_copy();
		}
		else
		{
			GRHI->ClearTarget(Target->rt_ui_color->pRT, ERTColor::Transparent);
		}
	};

	if (Hit)
	{
		++Target->IconHits;
		const bool SavedUI = val_bUI;
		set_UI(true);
		for (const auto& Node : mapUI)
		{
			for (const auto& Pass : Node.val.se->passes)
			{
				Streamer->Observe(Pass->T._get(), 0.f);
			}
		}
		set_UI(SavedUI);
		mapUI.clear();
	}
	else
	{
		++Target->IconMisses;
		GRHI->ClearDepthStencil(Target->rt_ui_depth->pZRT, ERHI_CLEAR_TARGET::DEPTH, 1.0f, 0L);
		if (Entry)
		{
			Target->u_setrt(Target->rt_ui_color, nullptr, Target->rt_ui_depth->pZRT);
			GRHI->SetViewport(IconView);
			GRHI->ClearTarget(Target->rt_ui_color->pRT, ERTColor::Transparent);
			Entry->Rendered = Device.dwTimeContinual;
		}
		else
		{
			Background();
		}

		// Inventory models have a separate, forward-Z D16 target and a custom camera.
		if (SceneDepth::Reversed())
		{
			RCache.set_xform_project(Device.mProject);
		}

		const bool SavedUI = val_bUI;
		set_UI(true);
		r_dsgraph_render_ui();
		r_dsgraph_render_sorted_ui();
		set_UI(SavedUI);
	}
	if (Entry)
	{
		if (!Hit)
		{
			// The scratch target also serves large previews. Store only this icon.
			RCache.set_RT(nullptr, 0);
			GRHI->ApplyRenderTargetChange();
			const D3D11_BOX Region{0, 0, 0, Width * 2, Height * 2, 1};
			auto* Destination = static_cast<ID3D11Texture2D*>(Entry->Image->pSurface->GetRawTexture());
			auto* Source = static_cast<ID3D11Texture2D*>(Target->rt_ui_color->pSurface->GetRawTexture());
			RContext->CopySubresourceRegion(Destination, 0, 0, 0, 0, Source, 0, &Region);
		}
		// The background changes every frame. Composite the cached samples
		// before downsampling so partially covered edge pixels stay correct.
		Background();
		RHIViewport TileView{0.f, 0.f, float(Width * 2), float(Height * 2)};
		GRHI->SetViewport(TileView);
		Target->IconSource->SetSurfaceFromTexture(Entry->Image->pTexture._get());
		RCache.set_Element(Target->IconPass());
		RCache.set_Geometry(Target->FSTriangleGeom);
		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, 3, 0, 1);
		Target->IconSource->SetSurfaceFromTexture(nullptr);
	}

	Target->u_setrt(dwWidth, dwHeight, pRT_0, pRT_1, pRT_2, pRT_3, pZRT);
	Scissor = Rect;
	UIRender->SetScissor(&Scissor);
	RHIViewport CompositeView{float(Left), float(Top), Target->rt_ui_color->dwWidth * 0.5f, Target->rt_ui_color->dwHeight * 0.5f};
	GRHI->SetViewport(CompositeView);
	Target->phase_ui_postprocess(color, HasBackground);
	RImplementation.rmNormal();
	++marker;
}

void CRender::Render()
{
	GPU_EVENT(CRender_Render);
	VERIFY(0 == mapDistort.size() + mapHUDDistort.size());

	bool _menu_pp = g_pGamePersistent ? g_pGamePersistent->OnRenderPPUI_query() : false;

	if (_menu_pp)
	{
		render_menu();
		return;
	};

	IMainMenu* pMainMenu = g_pGamePersistent ? g_pGamePersistent->m_pMainMenu : 0;
	bool bMenu = pMainMenu ? pMainMenu->CanSkipSceneRendering() : false;
	bMenu |= !(g_pGameLevel && g_hud);

	if (bMenu)
	{
		Target->u_setrt((u32)RCache.get_target_width(), (u32)RCache.get_target_height(), RImplementation.Target->rt_BackbufferLUT->pRT, nullptr, nullptr, nullptr);
		return;
	}

	if(m_bFirstFrameAfterReset)
	{
		xrRender_apply_tf();
		m_bFirstFrameAfterReset = false;
		return;
	}

	if (Streamer)
	{
		Streamer->Update();
	}

	if (VRAMProfileFrames && !Device.dwPrecacheFrame && --VRAMProfileFrames == 0)
	{
		dxRenderDeviceRender::Instance().Resources->DumpVRAM(FullVRAMProfile);
	}

	if (Autotest::Active() && Device.dwPrecacheFrame && Device.dwFrame % 10 == 0)
	{
		Msg("* [autotest] R4 precache=%u frame=%u local_bytes=%llu", Device.dwPrecacheFrame, Device.dwFrame, TextureBudget::Query(*RDevice).Usage);
	}

	if (Autotest::Active() && !Device.dwPrecacheFrame && Device.dwFrame % 60 == 0)
	{
		const auto Local = TextureBudget::Query(*RDevice, true);
		Msg("* [autotest] R4 frame=%u time_ms=%u streaming=%u local_bytes=%llu budget_bytes=%llu nonlocal_bytes=%llu", Device.dwFrame, Device.dwTimeContinual, unsigned(Streamer != nullptr), Local.Usage, Local.Budget, Local.NonLocal);
		TextureStreamer::DumpDetails();
		Msg("* [R4 icons] hits=%u misses=%u entries=%zu", Target->IconHits, Target->IconMisses, Target->IconCache.size());
		if (Streamer)
		{
			Streamer->Dump();
		}
	}

	RImplementation.o.distortion = false;
	BeginSunShadowFrame();
	const bool DrawSun = PrepareSunShadows();
	auto* RainShadowGraph = ps_r2_ls_flags.test(R3FLAG_DYN_WET_SURF) ? PrepareRainShadow() : nullptr;

	ViewBase.CreateFromMatrix(Device.mFullTransform, FRUSTUM_P_LRTB | FRUSTUM_P_FAR);
	const bool DrawReflections = o.offscreen_reflecitons && !o.dx11_use_legacy_light;
	HOM.PrepareStaticView(ViewBase, StaticCapture ? StaticCapture->GetReadyOcclusion() : nullptr);

	if (DrawReflections)
	{
		ps_r_taa_jitter.set(0, 0, -1);
		ps_r_taa_jitter_full.set(ps_r_taa_jitter);

		render_reflections();
	}

	if(ps_r_scale_mode > 1 || ps_r2_aa_type == 3)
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
	// Shared item UI is rendered once before any world or HUD passes.
	const bool DrawItem = GActorInterface && GActorInterface->NeedsItemUI();
	Target->PrepareItemUI(DrawItem);
	if (DrawItem)
	{
		Target->u_setrt(Target->rt_ui_pda, 0, 0);
		rmNormal();
		GActorInterface->RenderItemUI();
	}

	Target->u_setrt(Target->rt_Generic_0, Target->rt_Velocity, 0, 0);
	rmNormal();

	GRHI->ClearTarget(Target->rt_Generic_0->pRT);
	GRHI->ClearTarget(Target->rt_Velocity->pRT);

	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
	RCache.set_Stencil(false);

	if (SceneDepth::Reversed())
	{
		// Restore both camera transforms after item UI and offscreen rendering.
		RCache.set_xform_project(SceneDepth::Projection(Device.mProject));
		RCache.set_xform_project_old(SceneDepth::Projection(Device.mProject_old));
	}
	g_pGamePersistent->Environment().RenderSky();

	RCache.set_xform_world(Fidentity);

	ViewBase.CreateFromMatrix(Device.mFullTransform, FRUSTUM_P_LRTB + FRUSTUM_P_FAR);
	View = 0;

	Target->phase_scene_prepare();

	//******* Main calc - DEFERRER RENDERER
	// Main calc
	Device.Statistic->RenderCALC.Begin			();
	r_pmask										(true,false,true);	// enable priority "0",+ capture wmarks
	phase										= PHASE_NORMAL;

	const bool SplitScene = ps_r2_ls_flags.test(R2FLAG_EXP_SPLIT_SCENE);
	SpotDetailPreparation SpotDetails = SpotDetailPreparation::NotQueued;
	const bool StaticDrawn = render_main(true,
		g_DrawStaticBeforeWorldBones && SplitScene && WorldBoneFrame == Device.dwFrame,
		g_SpotShadowRecordingMode == 2 ? &SpotDetails : nullptr);
#if defined(IXRAY_PROFILER)
	OPTICK_TAG("Early static G-buffer mode", g_DrawStaticBeforeWorldBones);
	OPTICK_TAG("Early static G-buffer used", int(StaticDrawn));
#endif
	r_pmask										(true,false);	// disable priority "1"
	Device.Statistic->RenderCALC.End			();
	QueueLightShadows(Lights.package);
	if (SpotDetails == SpotDetailPreparation::NotQueued)
	{
		SpotDetails = PrepareSpotShadowRecording();
	}
	const auto DrawDetails = [&]
	{
		if (SpotDetails == SpotDetailPreparation::Prepared)
		{
			Details->RenderPrepared();
		}
		else if (Details && SpotDetails == SpotDetailPreparation::DrawNormally)
		{
			Details->Render();
		}
	};

	const bool split_the_scene_to_minimize_wait = SplitScene && mapHUDScopeMask.size() == 0;
	rmNormal();
	if (!StaticDrawn)
	{
		Target->u_setrt((u32)RCache.get_width(), (u32)RCache.get_height(), nullptr, nullptr, nullptr, RDepth);
	}

	//******* Main render :: PART-0	-- first
	if (!split_the_scene_to_minimize_wait)
	{
		GPU_EVENT(DEFER_PART0_NO_SPLIT);
		// level, DO NOT SPLIT
		Target->phase_scene_begin				();
		r_dsgraph_render_hud					();
		r_dsgraph_render_scope					();
		Target->phase_scene_begin				();
		DrawCameraOpaque();
		r_dsgraph_render_lods					(true,true);
		DrawDetails();
		Target->phase_scene_end					();
	} 
	else 
	{
		GPU_EVENT(DEFER_PART0_SPLIT);
		if (StaticDrawn)
		{
			PROF_EVENT("Render.GBuffer.Dynamic");
			CScopeTimer Timer(Device.Statistic->RenderDUMP);
			if (std::ranges::any_of(mapNormalPasses[0], [](auto& Pass) { return Pass.size() != 0; }))
			{
				DrawStaticPasses(mapNormalPasses[0], true);
			}
			DrawMatrixPasses(0, true, nullptr, false);
		}
		else
		{
			Target->phase_scene_begin();
			DrawCameraOpaque();
		}
		Target->disable_aniso					();
	}

	{
		GPU_EVENT(DEFER_TEST_LIGHT_VIS);
		HWOCC.RecycleDeferredQueries();
		if(Lights.package.v_point.empty()&&Lights.package.v_spot.empty()&&Lights.package.v_shadowed.empty())
			HWOCC.occq_refresh();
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
						if(L->flags.bOccq&&!L->flags.bHudMode)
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
						if(L->flags.bOccq&&!L->flags.bHudMode)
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
						if(L->flags.bOccq&&!L->flags.bHudMode)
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
		
		// level
		Target->phase_scene_begin				();
		r_dsgraph_render_hud					();
		r_dsgraph_render_lods					(true,true);
		DrawDetails();
		Target->phase_scene_end					();
	}
	PrepareNormalLightPages(DrawSun);

	Target->copy_position();

	if (!!o.dx11_disable_motion_vectors)
	{
		Target->pharse_velocity();
	}

	static bool UseWinterPass = EngineExternal()[EEngineExternalRender::UseDynamicSnowMask];
	if(UseWinterPass && g_pGameLevel->UseSnowmask)
	{
		GPU_EVENT(PhaseWinter);

		Target->PhaseWinter();
	}

	// Wall marks
	if(Wallmarks)
	{
		GPU_EVENT(DEFER_WALLMARKS);

		Target->phase_wallmarks();
		Wallmarks->Render();
	}

	// Update incremental shadowmap-visibility solver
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
	if (RainShadowGraph)
	{
		GPU_EVENT(DEFER_RAIN);
		render_rain(*RainShadowGraph);
	}

	rmNormal();

	PrepareNormalLightPages(DrawSun);
	if (DrawSun)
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
		RCache.set_xform_project(SceneDepth::Projection(Device.mProject));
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
		PROF_EVENT("Render.Lights.Normal");
#if defined(IXRAY_PROFILER)
		OPTICK_TAG("Spot shadow recording mode", g_SpotShadowRecordingMode);
		OPTICK_TAG("Spot light recording mode", g_SpotLightRecording);
		OPTICK_TAG("Spot shadow opaque profile", g_SpotShadowOpaqueProfile);
#endif
		Target->phase_accumulator();
		render_lights(LP_normal);
	}

	// Lighting, dependant on OCCQ
	{
		GPU_EVENT(DEFER_LIGHT_OCCQ);
#if defined(IXRAY_PROFILER)
		OPTICK_TAG("Light occlusion async mode", g_AsyncLightOcclusion);
#endif
		render_lights(LP_pending);
	}

	phase = PHASE_NORMAL;

	// Postprocess
	{
		GPU_EVENT(DEFER_LIGHT_COMBINE);
		Target->phase_combine();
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

	render_main(false);
	mapLOD.clear();

	bool bSpecial = mapNormalPasses[1][0].size() || mapMatrixPasses[1][0].size();
	bSpecial |= mapNormalPasses[1][1].size() || mapMatrixPasses[1][1].size();

	if (PuddlesEnabled())
	{
		GPU_EVENT(Forward_rendering_puddles);
		bSpecial |= Target->phase_puddles();
	}

	// May be WBOIT
	r_dsgraph_render_graph(1);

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
		GRHI->CopySurface(Target->rt_Generic_0->pSurface, Target->rt_Accumulator->pSurface);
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
	r_dsgraph_render_sorted();

	g_pGamePersistent->Environment().RenderLast();
	Target->phase_combine_volumetric();

	const bool bHUD_UI = g_hud && g_hud->RenderActiveItemUIQuery();
	if(bSpecial = mapHUDSorted.size() > 0; bSpecial || mapHUDEmissive.size() > 0 || bHUD_UI)
	{
		if(bSpecial)
		{
			for (const auto& Node : mapHUDSorted)
			{
				if (!Node.val.se->flags.ScopePostprocess)
				{
					Device.ScopePostprocessActive = false;
					break;
				}
			}
			if (Device.ScopePostprocessActive)
			{
				Target->phase_pp(&Device.ScopePostprocess);
				if (RImplementation.o.dx11_disable_motion_vectors)
				{
					Target->u_setrt(Target->rt_Generic_0, nullptr, RDepth);
				}
				else
				{
					Target->u_setrt(Target->rt_Generic_0, Target->rt_Velocity, RDepth);
				}
			}
			else
			{
				GRHI->CopySurface(Target->rt_Accumulator->pSurface, Target->rt_Generic_0->pSurface);
			}
		}

		r_dsgraph_render_sorted_hud();
	}
}
