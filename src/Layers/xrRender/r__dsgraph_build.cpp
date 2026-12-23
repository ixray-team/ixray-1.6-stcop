#include "stdafx.h"

#include "FHierrarhyVisual.h"
#include "SkeletonCustom.h"
#include "../../xrEngine/Fmesh.h"
#include "../../xrEngine/IRenderable.h"

#include "FLOD.h"
#include "FVisual.h"
#include "ParticleGroup.h"
#include "FTreeVisual.h"
#include "ParticleEffect.h"
#include "newproject_dsgraph_constants.h"

using namespace R_dsgraph;

#if RENDER == R_R4
thread_local const StaticGraphOptions* R_dsgraph_structure::SubspaceOptions = nullptr;
#endif

////////////////////////////////////////////////////////////////////////////////////////////////////
// Scene graph actual insertion and sorting ////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////////////////////////
float r_ssaDISCARD;
float r_ssaDONTSORT;
float r_ssaLOD_A;
float r_ssaLOD_B;
float r_ssaGLOD_start;
float r_ssaGLOD_end;
float r_ssaHZBvsTEX;

ICF bool FullDetailRejectStatic(dxRender_Visual* pVisual, const StaticGraphOptions* Options)
{
	const float FullDetailScale = Options ? Options->FullDetailScale : ps_r1_full_detail_distance_scale;
	const u32 Phase = Options ? Options->Phase : RImplementation.phase;
	if (FullDetailScale >= 1.f || Phase != CRender::PHASE_NORMAL || pVisual->IsIgnoreOptimize ||
		(!Options && (!g_pGamePersistent || !g_pGamePersistent->Environment().CurrentEnv)))
		return false;

	switch (pVisual->Type)
	{
	case MT_LOD:
	//case MT_LOD1:
	//case MT_LOD2:
	//case MT_LOD3:
	//case MT_LOD4:
	//case MT_MESH_LODS:
		return false;
	}

	const float far_plane = Options ? Options->FarPlane : g_pGamePersistent->Environment().CurrentEnv->far_plane;
	const float full_detail_distance = std::max(100.f, far_plane * FullDetailScale);
	const auto& Camera = Options ? Options->Camera : Device.vCameraPosition;
	const float dist_sq = Camera.distance_to_sqr(pVisual->vis.sphere.P) + EPS;
	const float nearest_distance = _sqrt(dist_sq) - pVisual->vis.sphere.R;
	if (nearest_distance <= full_detail_distance)
		return false;

	const float transition_range = std::max(1.f, far_plane - full_detail_distance);
	const float transition = clampr((nearest_distance - full_detail_distance) / transition_range, 0.f, 1.f);
	const float ssa = pVisual->vis.sphere.R / dist_sq;
	return ssa <= (Options ? Options->Discard : r_ssaDISCARD) * (1.f + transition * 11.f);
}

// Aproximate, adjusted by fov, distance from camera to position (For right work when looking though binoculars and scopes)
ICF float GetDistFromCamera(const Fvector& from_position)
{
	float distance = Device.vCameraPosition.distance_to(from_position);
	float fov_K = BASE_FOV / Device.fFOV;
	float adjusted_distane = distance / fov_K;

	return adjusted_distane;
}

static bool IsValuableToRender(float sphere_volume, float adjusted_distance, bool isStatic, bool OptimizeShadows, int opt_level)
{
	// Настройки для статических и динамических объектов
	static Fvector4 static_sizes[12] =
	{
		o_optimize_static_l1_size, o_optimize_static_l2_size, o_optimize_static_l3_size,
		o_optimize_static_l4_size, o_optimize_static_l5_size, o_optimize_static_l6_size,
		o_optimize_static_l7_size, o_optimize_static_l8_size, o_optimize_static_l9_size,
		o_optimize_static_l10_size, o_optimize_static_l11_size, o_optimize_static_l12_size
	};
	static Fvector4 static_dists[12] =
	{
		o_optimize_static_l1_dist, o_optimize_static_l2_dist, o_optimize_static_l3_dist,
		o_optimize_static_l4_dist, o_optimize_static_l5_dist, o_optimize_static_l6_dist,
		o_optimize_static_l7_dist, o_optimize_static_l8_dist, o_optimize_static_l9_dist,
		o_optimize_static_l10_dist, o_optimize_static_l11_dist, o_optimize_static_l12_dist
	};
	static Fvector4 dynamic_sizes[5] =
	{
		o_optimize_dynamic_l1_size, o_optimize_dynamic_l2_size, o_optimize_dynamic_l3_size,
		o_optimize_dynamic_l4_size, o_optimize_dynamic_l5_size
	};
	static Fvector4 dynamic_dists[5] =
	{
		o_optimize_dynamic_l1_dist, o_optimize_dynamic_l2_dist, o_optimize_dynamic_l3_dist,
		o_optimize_dynamic_l4_dist, o_optimize_dynamic_l5_dist
	};

	auto CheckLevelLabmda = [](Fvector4* sizes, Fvector4* dists, int count, int opt_level, float sphere_volume, float adjusted_distance) -> bool
	{
		for (int i = 0; i < count; ++i)
		{
			Fvector4 sz = sizes[i];
			Fvector4 ds = dists[i];

			float level_size = sz.x;
			float level_dist = ds.x;

			// Определяем компоненту по opt_level
			switch (opt_level)
			{
				case 2: level_size = sz.y; level_dist = ds.y; break;
				case 3: level_size = sz.z; level_dist = ds.z; break;
				case 4: level_size = sz.w; level_dist = ds.w; break;
			}

			if (sphere_volume < level_size && adjusted_distance > level_dist)
			{
				return false;
			}
		}
		return true;
	};

	if (OptimizeShadows)
	{
		if (sphere_volume < 50000.f && adjusted_distance > 160.f)
		{
			return false;
		}

		if (!CheckLevelLabmda(static_sizes, static_dists, std::size(static_sizes), opt_level, sphere_volume, adjusted_distance))
		{
			return false;
		}
	}

	if (isStatic)
	{
		return CheckLevelLabmda(static_sizes, static_dists, std::size(static_sizes), opt_level, sphere_volume, adjusted_distance);
	}

	return CheckLevelLabmda(dynamic_sizes, dynamic_dists, std::size(dynamic_sizes), opt_level, sphere_volume, adjusted_distance);
}

ICF bool IsValuableToRender(dxRender_Visual* pVisual, bool isStatic, bool sm, const Fmatrix& transform_matrix,
	bool ignore_optimize = false, const StaticGraphOptions* Options = nullptr)
{
	const int opt_level = Options ? Options->OptimizationLevel : isStatic ? opt_static : opt_dynamic;
	if (ignore_optimize || opt_level < 1)
	{
		return true;
	}

	const auto& Sphere = pVisual->getVisData().sphere;
	Fvector pos = Sphere.P;
	if (!isStatic)
	{
		transform_matrix.transform_tiny(pos, Sphere.P);
	}

	const float adjusted_distance = Options ? Options->Camera.distance_to(pos) * (Options->Fov / BASE_FOV) : GetDistFromCamera(pos);
	const bool OptimizeShadows = sm && (Options ? Options->OptimizeShadows : ps_r__common_flags.test(RFLAG_OPT_SHAD_GEOM));
	return IsValuableToRender(Sphere.volume(), adjusted_distance, isStatic, OptimizeShadows, opt_level);
}

#if RENDER == R_R4
bool R_dsgraph::IsDynamicShadowVisualValuable(const Fsphere& Sphere, const Fvector& Center,
	const StaticGraphOptions& Options, int Optimization, bool IgnoreOptimization)
{
	return IgnoreOptimization || Optimization < 1 ||
		IsValuableToRender(Sphere.volume(), Options.Camera.distance_to(Center) * (Options.Fov / BASE_FOV),
			false, Options.OptimizeShadows, Optimization);
}
#endif

ICF R_dsgraph::_NormalItem MakeNormalItem(float ssa, dxRender_Visual* pVisual, u32 Phase)
{
	R_dsgraph::_NormalItem I = { ssa, pVisual->vis.sphere.R, pVisual, nullptr, 0, 0, 0, 0 };

	if (MT_NORMAL != pVisual->Type)
		return I;

	Fvisual* V = (Fvisual*)pVisual;
	IRender_Mesh* M = V;

#if (RENDER==R_R2) || (RENDER==R_R4)
	if (V->m_fast && Phase == CRender::PHASE_SMAP)
		M = V->m_fast;
#endif

	I.geom		= M->rm_geom._get();
	I.vBase		= M->vBase;
	I.vCount	= M->vCount;
	I.iBase		= M->iBase;
	I.pCount	= M->dwPrimitives;

	return I;
}

ICF	float CalcSSA(float& distSQ, Fvector& C, dxRender_Visual* V)
{
	float R = V->vis.sphere.R + 0;
	distSQ = Device.vCameraPosition.distance_to_sqr(C) + EPS;
	return	R / distSQ;
}

ICF	float CalcSSA(float& distSQ, Fvector& C, float R)
{
	distSQ = Device.vCameraPosition.distance_to_sqr(C) + EPS;
	return	R / distSQ;
}

void R_dsgraph::InsertMatrixPasses(mapMatrixPasses_T (&Passes)[2], ShaderElement& Element, const bool* Mask, const _MatrixItem& Item)
{
	for (u32 iPass = 0; iPass < Element.passes.size(); ++iPass)
	{
		// the most common node
		if (Element.passes[iPass] == nullptr)
		{
			continue;
		}

		SPass& pass = *Element.passes[iPass];
		u32 iPriority = pass.iPriority != u8(-1) ? pass.iPriority : Element.flags.iPriority;

		if (!Mask[iPriority / 2])
		{
			continue;
		}

		mapMatrix_T& map = Passes[iPriority / 2][iPass];

#ifdef USE_RESOURCE_DEBUGGER
	#ifdef USE_DX11
		mapMatrixVS::TNode*			Nvs		= map.insert		(pass.vs);
		mapMatrixGS::TNode*			Ngs		= Nvs->val.insert	(pass.gs);
		mapMatrixPS::TNode*			Nps		= Ngs->val.insert	(pass.ps);
	#else //USE_DX11
		mapMatrixVS::TNode*			Nvs		= map.insert		(pass.vs);
		mapMatrixPS::TNode*			Nps		= Nvs->val.insert	(pass.ps);
	#endif
#else
	#ifdef USE_DX11
		mapMatrixVS::TNode*			Nvs		= map.insert		(&*pass.vs);
		mapMatrixGS::TNode*			Ngs		= Nvs->val.insert	(pass.gs->gs);
		mapMatrixPS::TNode*			Nps		= Ngs->val.insert	(pass.ps->ps);
	#else //USE_DX11
		mapMatrixVS::TNode*			Nvs		= map.insert		(pass.vs->vs);
		mapMatrixPS::TNode*			Nps		= Nvs->val.insert	(pass.ps->ps);
	#endif
#endif

#ifdef USE_DX11
#	ifdef USE_RESOURCE_DEBUGGER
		Nps->val.hs = pass.hs;
		Nps->val.ds = pass.ds;
		mapMatrixCS::TNode*			Ncs		= Nps->val.mapCS.insert	(pass.constants._get());
#	else
		Nps->val.hs = pass.hs->sh;
		Nps->val.ds = pass.ds->sh;
		mapMatrixCS::TNode*			Ncs		= Nps->val.mapCS.insert	(pass.constants._get());
#	endif
#else
		mapMatrixCS::TNode*			Ncs		= Nps->val.insert	(pass.constants._get());
#endif
		mapMatrixStates::TNode*		Nstate	= Ncs->val.insert	(pass.state->state);
		mapMatrixTextures::TNode*	Ntex	= Nstate->val.insert(pass.T._get());

		Ntex->val.visuals.push_back(Item);
	}
}

void R_dsgraph_structure::r_dsgraph_insert_dynamic(dxRender_Visual* pVisual, Fvector& Center)
{
	CRender& RI = RImplementation;

	if (pVisual->vis.marker == RI.marker)	
	{
		return;
	}

	pVisual->vis.marker = RI.marker;

#if RENDER==R_R1
	if (RI.o.vis_intersect && (pVisual->vis.accept_frame != Device.dwFrame)) return;
	pVisual->vis.accept_frame = Device.dwFrame;
#endif

	float distSQ;
	float SSA = CalcSSA(distSQ, Center, pVisual);
	IRenderable* Object = RI.val_pObject;
	if (SSA <= r_ssaDISCARD) return;

	// Distortive geometry should be marked and R2 special-cases it
	// a) Allow to optimize RT order
	// b) Should be rendered to special distort buffer in another pass

	if (!pVisual->shader._get()) return;

	bool bHUD = !!RI.val_bHUD;

	if (auto pParticle = pVisual->dcast_ParticleCustom())
	{
		if (pParticle->GetHudMode())
		{
			bHUD = true;
		}
	}

	ShaderElement* sh_d = pVisual->shader->E[4] ? &*pVisual->shader->E[4] : nullptr;

	if (!RI.val_bUI && RImplementation.o.distortion && sh_d && sh_d->flags.bDistort && pmask[sh_d->flags.iPriority / 2] && !psDeviceFlags.test(rsClearBB))
	{
		mapSorted_T& test = bHUD ? mapHUDDistort : mapDistort;
		mapSorted_Node* N = test.insertInAnyWay(distSQ);

		N->val.ssa = SSA;
		N->val.pObject = Object;
		N->val.pVisual = pVisual;
		N->val.Matrix = *RI.val_pTransform;
		N->val.se = sh_d;		// 4=L_special
	}

	// R1 submits the HUD again for local lights after the camera has consumed its scope masks.
	if (sh_d && sh_d->flags.bScopeMask && bHUD && !RI.val_bUI && pmask[0] && GetCollectionPhase() == CRender::PHASE_NORMAL)
	{
		mapHUDScopeMask.insertInAnyWay(distSQ, { SSA, Object, pVisual, *RI.val_pTransform, sh_d });
	}

	ShaderElement* sh = RImplementation.rimp_select_sh_dynamic(pVisual, distSQ, bHUD);

	if (!sh || RI.val_bInvisible)
	{
		return;
	}

	// UI rendering
	if (RI.val_bUI)
	{
		if (sh->flags.bStrictB2F || sh->flags.iPriority > 1)
		{
			mapUISorted.insertInAnyWay(distSQ, { SSA, Object, pVisual, *RI.val_pTransform, sh });
		}
		else
		{
			mapUI.insertInAnyWay(distSQ, { SSA, Object, pVisual, *RI.val_pTransform, sh });
#ifdef USE_DX11
			if (sh->flags.bEmissive && sh_d && sh != sh_d)
			{
				mapUIEmissive.insertInAnyWay(distSQ, { SSA, Object, pVisual, *RI.val_pTransform, sh_d });
			}
#endif
		}

		return;
	}

	if (pmask[sh->flags.iPriority / 2])
	{
		// HUD rendering
		if (bHUD)
		{
			if (sh->flags.bStrictB2F || sh->flags.iPriority > 1)
			{
				mapHUDSorted.insertInAnyWay(distSQ, { SSA, Object, pVisual, *RI.val_pTransform, sh });
			}
			else
			{
				mapHUD.insertInAnyWay(distSQ, { SSA, Object, pVisual, *RI.val_pTransform, sh });
#if RENDER!=R_R1
				if (sh->flags.bEmissive && sh_d)
				{
					mapHUDEmissive.insertInAnyWay(distSQ, { SSA, Object, pVisual, *RI.val_pTransform, sh_d });
				}
#endif	//	RENDER!=R_R1
			}
			return;
		}

		// Shadows registering
#if RENDER==R_R1
		_MatrixItem item = { SSA,Object,pVisual,*RI.val_pTransform };
		RI.L_Shadows->add_element(item);
#endif

		// strict-sorting selection
		if (sh->flags.bStrictB2F || pVisual->dcast_ParticleCustom())
		{
			mapSorted.insertInAnyWay(distSQ, { SSA, Object, pVisual, *RI.val_pTransform, sh });
			return;
		}

#if RENDER!=R_R1
		if (sh->flags.bEmissive && sh_d)
		{
			mapEmissive.insertInAnyWay(distSQ, { SSA, Object, pVisual, *RI.val_pTransform, sh_d });
		}

		if (sh->flags.bWmark && pmask[2])
		{
			mapWmark.insertInAnyWay(distSQ, { SSA, Object, pVisual, *RI.val_pTransform, sh });
			return;
		}
#endif
	}

#if RENDER == R_R4
	SubspaceCapture::InvalidateDrawnSpotMatrixList();
#endif
	InsertMatrixPasses(mapMatrixPasses, *sh, pmask, { SSA, Object, pVisual, *RI.val_pTransform });
}

static void InsertStatic(dxRender_Visual* pVisual, StaticGraphCapture* Capture, bool AlreadyMarked = false)
{
	CRender& RI = RImplementation;
	const auto* Options = Capture ? &Capture->Options : RI.GetSubspaceCaptureOptions();
	auto& Graph = Capture ? static_cast<StaticGraphQueues&>(*Capture) : static_cast<StaticGraphQueues&>(RI);
	const auto* PassMask = Options ? Options->PassMask : RI.pmask;

	if (!AlreadyMarked)
	{
		if (pVisual->vis.marker == RI.marker)
		{
			return;
		}
		pVisual->vis.marker = RI.marker;
	}

#if RENDER==R_R1
	if (RI.o.vis_intersect && (pVisual->vis.accept_frame != Device.dwFrame))
	{
		return;
	}

	pVisual->vis.accept_frame = Device.dwFrame;
#endif

	const auto& Camera = Options ? Options->Camera : Device.vCameraPosition;
	const float distSQ = Camera.distance_to_sqr(pVisual->vis.sphere.P) + EPS;
	const float SSA = pVisual->vis.sphere.R / distSQ;
	if (SSA <= (Options ? Options->Discard : r_ssaDISCARD))
	{
		return;
	}

	// Distortive geometry should be marked and R2 special-cases it
	// a) Allow to optimize RT order
	// b) Should be rendered to special distort buffer in another pass
	if (!pVisual->shader._get()) return;
	ShaderElement* sh_d = pVisual->shader->E[4] ? &*pVisual->shader->E[4] : nullptr;

	const bool Distortion = Options ? Options->Distortion : RI.o.distortion;
	const bool ClearBB = Options ? Options->ClearBB : psDeviceFlags.test(rsClearBB);
	if (Distortion && sh_d && sh_d->flags.bDistort && PassMask[sh_d->flags.iPriority/2] && !ClearBB)
	{
		Graph.mapDistort.insertInAnyWay(distSQ, { SSA, nullptr, pVisual, Fidentity, sh_d });
	}

	// Select shader
#if RENDER == R_R4
	ShaderElement* sh = RI.rimp_select_sh_static(pVisual, distSQ, Options);
#else
	ShaderElement* sh = RImplementation.rimp_select_sh_static(pVisual, distSQ);
#endif
	if (!sh) 
	{
		return;
	}

	if (PassMask[sh->flags.iPriority / 2])
	{
		// strict-sorting selection
		if (sh->flags.bStrictB2F)
		{
			Graph.mapSorted.insertInAnyWay(distSQ, { SSA, nullptr, pVisual, Fidentity, sh });
			return;
		}

#if RENDER!=R_R1
		if (sh->flags.bEmissive && sh_d)
		{
			Graph.mapEmissive.insertInAnyWay(distSQ, { SSA, nullptr, pVisual, Fidentity, sh_d });
		}

		if (sh->flags.bWmark && PassMask[2])
		{
			Graph.mapWmark.insertInAnyWay(distSQ, { SSA, nullptr, pVisual, Fidentity, sh });
			return;
		}
#endif

		if (Capture)
		{
			++Capture->StaticCount;
		}
		else
		{
			if (RI.val_feedback && RI.counter_S == RI.val_feedback_breakp)
			{
				RI.val_feedback->rfeedback_static(pVisual);
			}
			++RI.counter_S;
		}
	}

	for (u32 iPass = 0; iPass < sh->passes.size(); ++iPass)
	{
		if (sh->passes[iPass] == nullptr)
		{
			continue;
		}

		SPass& pass = *sh->passes[iPass];
		u32 iPriority = pass.iPriority != u8(-1) ? pass.iPriority : sh->flags.iPriority;

		if (!PassMask[iPriority / 2])
		{
			continue;
		}

#if RENDER == R_R4
		if (!Capture && iPriority / 2 == 0)
		{
			RI.DiscardCameraStaticDraws();
		}
#endif
		mapNormal_T& map = Graph.mapNormalPasses[iPriority / 2][iPass];

#ifdef USE_DX11
		mapNormalVS::TNode*			Nvs		= map.insert		(&*pass.vs);
		mapNormalGS::TNode*			Ngs		= Nvs->val.insert	(pass.gs->gs);
		mapNormalPS::TNode*			Nps		= Ngs->val.insert	(pass.ps->ps);
#	else //USE_DX11
		mapNormalVS::TNode*			Nvs		= map.insert		(pass.vs->vs);
		mapNormalPS::TNode*			Nps		= Nvs->val.insert	(pass.ps->ps);
#	endif

#ifdef USE_DX11
		Nps->val.hs = pass.hs->sh;
		Nps->val.ds = pass.ds->sh;
		auto* Constants = pass.constants._get();
#if RENDER == R_R4
		if (Capture && Options->Phase == CRender::PHASE_NORMAL && iPriority / 2 == 0 && Constants)
			Constants = Constants->StaticDrawTable();
#endif
		mapNormalCS::TNode* Ncs = Nps->val.mapCS.insert(Constants);
#else
		mapNormalCS::TNode*			Ncs		= Nps->val.insert	(pass.constants._get());
#endif
		mapNormalStates::TNode*		Nstate	= Ncs->val.insert	(pass.state->state);
		mapNormalTextures::TNode*	Ntex	= Nstate->val.insert(pass.T._get());

		Ntex->val.push_back(MakeNormalItem(SSA, pVisual, Options ? Options->Phase : RI.phase));
	}
}

void R_dsgraph_structure::r_dsgraph_insert_static(dxRender_Visual* pVisual)
{
#if RENDER == R_R4
	// Shadow visibility can append a caster while the published queues are borrowed.
	SubspaceCapture::InvalidateDrawnSpotList();
#endif
	InsertStatic(pVisual, nullptr);
}

////////////////////////////////////////////////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////////////////////////
void R_dsgraph_structure::add_leafs_Dynamic(dxRender_Visual *pVisual, bool IgnoreObject)
{
	if (0 == pVisual) return;

	if (!IsValuableToRender(pVisual, false, GetCollectionPhase() == CRender::PHASE_SMAP, *val_pTransform, IgnoreObject))
	{
		return;
	}
	
	// Visual is 100% visible - simply add it
	switch (pVisual->Type)
	{
	case MT_PARTICLE_GROUP:
		{
			// Add all children, doesn't perform any tests
			PS::CParticleGroup* pG = (PS::CParticleGroup*)pVisual;
			xrCriticalSectionGuard guard(pG->onframe_lock);
			for (PS::CParticleGroup::SItem& item : pG->items)
			{
				if (item.root_effect)
					add_leafs_Dynamic(item.root_effect);

				for (dxRender_Visual* pEffect : item.children_related)
					add_leafs_Dynamic(pEffect);

				for (dxRender_Visual* pEffect : item.children_free)
					add_leafs_Dynamic(pEffect);
			}
		}
		return;
	case MT_HIERRARHY:
		{
			// Add all children, doesn't perform any tests
			FHierrarhyVisual* pV = (FHierrarhyVisual*)pVisual;
			for (dxRender_Visual* V : pV->children)
				add_leafs_Dynamic(V, IgnoreObject);
		}
		return;
	case MT_SKELETON_ANIM:
	case MT_SKELETON_RIGID:
		{
			// Add all children, doesn't perform any tests
			CKinematics * pV = (CKinematics*)pVisual;
			bool _use_lod = false;
			if (pV->m_lod)				
			{
				Fvector Tpos; float D;
				const auto& Sphere = pV->getVisData().sphere;
				val_pTransform->transform_tiny(Tpos, Sphere.P);
				float ssa =	CalcSSA(D,Tpos,Sphere.R/2.f);// assume dynamics never consume full sphere
				const auto* Options = GetSubspaceCaptureOptions();
				if (ssa < (Options ? Options->LodA : r_ssaLOD_A))
					_use_lod= true;
			}
			if (_use_lod)				
				add_leafs_Dynamic(pV->m_lod, IgnoreObject);
			else
			{
#if RENDER==R_R1
				pV->CalculateBones			(true);
				pV->CalculateWallmarks		();		//. bug?
#endif
#if RENDER == R_R4
				const auto* Pose = pV->GetWorldRenderPose();
				for (auto* Child : Pose ? Pose->Children : pV->children)
#else
				for (auto* Child : pV->children)
#endif
				{
					add_leafs_Dynamic(Child, IgnoreObject);
				}
			}
		}
		return;
	default:
		{
			// General type of visual
			// Calculate distance to it's center
			Fvector Tpos;
			val_pTransform->transform_tiny(Tpos, pVisual->vis.sphere.P);
			r_dsgraph_insert_dynamic(pVisual,Tpos);
		}
		return;
	}
}

static void CollectStatic(dxRender_Visual* Visual, const CFrustum* Frustum, u32 Planes, StaticGraphCapture* Capture, StaticGraphCapture* Forward);

static void InsertStaticLod(FLOD* Visual, StaticGraphCapture* Capture, StaticGraphCapture* Forward)
{
	CRender& RI = RImplementation;
	const auto* Options = Capture ? &Capture->Options : RI.GetSubspaceCaptureOptions();
	auto& Graph = Capture ? static_cast<StaticGraphQueues&>(*Capture) : static_cast<StaticGraphQueues&>(RI);
	const auto& Camera = Options ? Options->Camera : Device.vCameraPosition;
	const float Distance = Camera.distance_to_sqr(Visual->vis.sphere.P) + EPS;
	const float Ssa = Visual->vis.sphere.R / Distance * Visual->lod_factor;
	if (Ssa < (Options ? Options->LodA : r_ssaLOD_A))
	{
		if (Ssa < (Options ? Options->Discard : r_ssaDISCARD))
		{
			return;
		}
		Graph.mapLOD.insertInAnyWay(Distance, {Ssa, Visual});
		if (Forward)
		{
			Forward->mapLOD.insertInAnyWay(Distance, {Ssa, Visual});
		}
	}

	bool DrawChildren = Ssa > (Options ? Options->LodB : r_ssaLOD_B);
#if RENDER != R_R1
	DrawChildren |= (Options ? Options->Phase : RI.phase) == CRender::PHASE_SMAP;
#endif
	if (DrawChildren)
	{
		for (auto* Child : Visual->children)
		{
			CollectStatic(Child, nullptr, 0, Capture, Forward);
		}
	}
}

static void CollectStatic(dxRender_Visual* Visual, const CFrustum* Frustum, u32 Planes, StaticGraphCapture* Capture, StaticGraphCapture* Forward)
{
	if (Capture && Capture->Cancelled())
	{
		return;
	}

	CRender& RI = RImplementation;
	const auto* Options = Capture ? &Capture->Options : RI.GetSubspaceCaptureOptions();
	const u32 Phase = Options ? Options->Phase : RI.phase;
	auto& Vis = Visual->vis;
	auto CullBySize = [&]
	{
		return !Visual->IsIgnoreOptimize && !IsValuableToRender(Visual, true,
			Phase == CRender::PHASE_SMAP, Fidentity, false, Options);
	};

	EFC_Visible Visibility = fcvFully;
	if (Frustum)
	{
		if (CullBySize())
		{
			return;
		}
		Visibility = Frustum->testSAABB(Vis.sphere.P, Vis.sphere.R, Vis.box.data(), Planes);
		if (Visibility == fcvNone)
		{
			return;
		}
	}

	if (FullDetailRejectStatic(Visual, Options))
	{
		return;
	}
#if RENDER != R_R1
	if (Phase == CRender::PHASE_NORMAL)
#endif
	{
		if (!(Capture ? Capture->Visible(Vis) : RI.HOM.visible(Vis)))
		{
			return;
		}
	}
	if (!Frustum && CullBySize())
	{
		return;
	}
	const auto& Camera = Options ? Options->Camera : Device.vCameraPosition;
	const float FogDistance = Options ? Options->FogDistance : g_pGamePersistent->Environment().CurrentEnv->fog_distance;
	if (Camera.distance_to_sqr(Vis.sphere.P) > _sqr(FogDistance + Vis.sphere.R))
	{
		return;
	}

	switch (Visual->Type)
	{
	case MT_HIERRARHY:
		for (auto* Child : static_cast<FHierrarhyVisual*>(Visual)->children)
		{
			CollectStatic(Child, Visibility == fcvPartial ? Frustum : nullptr, Planes, Capture, Forward);
		}
		break;
	case MT_LOD:
		InsertStaticLod(static_cast<FLOD*>(Visual), Capture, Forward);
		break;
	default:
		if (Capture)
		{
#if RENDER == R_R4
			if (!Capture->Seen.insert(Visual).second)
			{
				return;
			}
#else
			if (Visual->vis.marker == RI.marker)
			{
				return;
			}
			Visual->vis.marker = RI.marker;
#endif
		}
		InsertStatic(Visual, Capture, Capture != nullptr);
		if (Forward)
		{
			InsertStatic(Visual, Forward, true);
		}
		break;
	}
}

void R_dsgraph_structure::add_Static(dxRender_Visual* Visual, u32 Planes)
{
	CollectStatic(Visual, RImplementation.View, Planes, nullptr, nullptr);
}

void R_dsgraph_structure::CaptureStaticRoot(dxRender_Visual* Visual, const CFrustum& Frustum, StaticGraphCapture& Capture, StaticGraphCapture* Forward)
{
	CollectStatic(Visual, &Frustum, Frustum.getMask(), &Capture, Forward);
}

#if RENDER == R_R1 || RENDER == R_R2
void R_dsgraph_structure::PrepareCameraGraph()
{
	auto& Graph = CameraGraph;
	auto& Renderer = RImplementation;
	const auto& Environment = *g_pGamePersistent->Environment().CurrentEnv;
	Graph.Frame = Device.dwFrame;
	Graph.StaticCount = 0;
	Graph.Options = {Device.vCameraPosition, Device.fFOV, Environment.far_plane, Environment.fog_distance,
		ps_r1_full_detail_distance_scale, r_ssaDISCARD, r_ssaLOD_A, r_ssaLOD_B, 0.f,
		Renderer.phase, opt_static, false, Renderer.o.distortion != 0, psDeviceFlags.test(rsClearBB) != 0,
		{pmask[0], pmask[1], pmask[2]}};
	Renderer.HOM.CopyStaticView(Graph.Occlusion);
}
#endif

#if RENDER == R_R4
StaticGraphOptions R_dsgraph_structure::GetStaticGraphOptions() const
{
	const auto& Environment = *g_pGamePersistent->Environment().CurrentEnv;
	auto* Target = RImplementation.Target;
	const float Screen = float(Target->get_width() * Target->get_height()) *
		_sqr(90.f / Device.fFOV) * (EPS_S + ps_r__LOD);
	return {Device.vCameraPosition, Device.fFOV, Environment.far_plane, Environment.fog_distance,
		ps_r1_full_detail_distance_scale, _sqr(ps_r__ssaDISCARD) / Screen,
		_sqr(ps_r2_ssaLOD_A / 3.f) / Screen, _sqr(ps_r2_ssaLOD_B / 3.f) / Screen,
		ps_r2_df_parallax_range * Screen / (1024.f * 768.f),
		RImplementation.phase, opt_static, ps_r__common_flags.test(RFLAG_OPT_SHAD_GEOM) != 0,
		RImplementation.o.distortion != 0, psDeviceFlags.test(rsClearBB) != 0, {pmask[0], pmask[1], pmask[2]}};
}

StaticGraphOptions R_dsgraph_structure::GetSubspaceOptions() const
{
	extern float r_dtex_range;
	auto Options = GetStaticGraphOptions();
	Options.Discard = r_ssaDISCARD;
	Options.LodA = r_ssaLOD_A;
	Options.LodB = r_ssaLOD_B;
	Options.DetailRange = r_dtex_range;
	return Options;
}

StaticGraphOptions R_dsgraph_structure::GetShadowSubspaceOptions(bool Translucent) const
{
	auto Options = GetSubspaceOptions();
	Options.Phase = CRender::PHASE_SMAP;
	Options.PassMask[0] = true;
	Options.PassMask[1] = Translucent;
	Options.PassMask[2] = false;
	return Options;
}
#endif


CDB::MODEL* R_dsgraph_structure::GetHOMModel()
{
	return RImplementation.HOM.GetHOMModel();
}
xr_vector<u32>* R_dsgraph_structure::GetHOMInvaltids()
{
	return RImplementation.HOM.get_invaltids();
};
