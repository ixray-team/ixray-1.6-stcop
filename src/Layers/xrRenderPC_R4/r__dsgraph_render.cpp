#include "stdafx.h"

#include "../../xrEngine/Render.h"
#include "../../xrEngine/IRenderable.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/CustomHUD.h"
#include "../../xrEngine/xr_object.h"

#include "FBasicVisual.h"
#include "FVisual.h"
#include "CHudInitializer.h"
#include "SkeletonCustom.h"
#include "WindowLighting.h"
#include "SVGStorage.h"
#include "../../xrEngine/Fmesh.h"

using namespace		R_dsgraph;

extern float		r_ssaDISCARD;
extern float		r_ssaDONTSORT;
extern float		r_ssaHZBvsTEX;
extern float		r_ssaGLOD_start,	r_ssaGLOD_end;

ICF float calcLOD	(float ssa/*fDistSq*/, float R)
{
	return _sqrt(clampr((ssa - r_ssaGLOD_end)/(r_ssaGLOD_start-r_ssaGLOD_end),0.f,1.f));
}

namespace
{
	enum class GeometryGroup
	{
		Static,
		Terrain,
		Trees,
		Dynamic
	};

	struct DrawCounts
	{
		u32 Calls = 0;
		u32 Triangles = 0;

		void Add(u32 PreviousCalls, u32 PreviousTriangles)
		{
			Calls += RCache.stat.calls - PreviousCalls;
			Triangles += RCache.stat.polys - PreviousTriangles;
		}
	};

	class GeometryMetrics final
	{
	public:
		void Begin(GeometryGroup Group, bool Tessellated)
		{
			Finish();
			Current = &Counts[u32(Group)];
			Tessellation = Tessellated;
			Calls = RCache.stat.calls;
			Triangles = RCache.stat.polys;
		}

		void Dump(bool Scope)
		{
			Finish();
			const auto& Static = Counts[u32(GeometryGroup::Static)];
			const auto& Terrain = Counts[u32(GeometryGroup::Terrain)];
			const auto& Trees = Counts[u32(GeometryGroup::Trees)];
			const auto& Dynamic = Counts[u32(GeometryGroup::Dynamic)];
			Msg("* [scope] frame=%u view=%s draws/input_triangles static=%u/%u terrain=%u/%u trees=%u/%u dynamic=%u/%u tessellated_static_subset=%u/%u merged=%u",
				Device.dwFrame, Scope ? "PiP" : "main", Static.Calls, Static.Triangles, Terrain.Calls, Terrain.Triangles,
				Trees.Calls, Trees.Triangles, Dynamic.Calls, Dynamic.Triangles, Tessellated.Calls, Tessellated.Triangles, Merged);
		}

		u32 Merged = 0;

	private:
		void Finish()
		{
			if (Current)
			{
				Current->Add(Calls, Triangles);
				if (Tessellation)
				{
					Tessellated.Add(Calls, Triangles);
				}
			}
		}

		DrawCounts Counts[4]{};
		DrawCounts Tessellated;
		DrawCounts* Current = nullptr;
		u32 Calls = 0;
		u32 Triangles = 0;
		bool Tessellation = false;
	};

	void MergeScopeDraws(mapNormalItems::iterator& Current, const mapNormalItems::iterator End, bool UsesLod, float Lod, u32& VertexCount, u32& PrimitiveCount)
	{
		const _NormalItem& First = *Current;
		for (auto Next = Current + 1; Next != End; ++Next)
		{
			if (Next->geom != First.geom || Next->vBase != First.vBase ||
				u64(First.iBase) + u64(PrimitiveCount) * 3 != Next->iBase || (UsesLod && calcLOD(Next->ssa, Next->R) != Lod))
			{
				break;
			}
			VertexCount = std::max(VertexCount, Next->vCount);
			PrimitiveCount += Next->pCount;
			Current = Next;
		}
	}
}

void R_dsgraph_structure::r_dsgraph_render_graph(u32 _priority, bool _clear, bool OpaqueScene)
{
	PROF_EVENT("r_dsgraph_render_graph");
	CRender& Renderer = RImplementation;
	const bool ScopeGeometry = OpaqueScene && Renderer.IsScopeViewPass();
	const bool Capture = OpaqueScene && Renderer.IsCapturingScopeStats();
	GeometryMetrics Metrics;
	CScopeTimer Timer(Device.Statistic->RenderDUMP);

	// **************************************************** NORMAL
	// Perform sorting based on ScreenSpaceArea
	// Sorting by SSA and changes minimizations
	{
		RCache.set_xform_world			(Fidentity);
		{
			// Render several passes
			PROF_EVENT("NORMAL_SHADER_PASSES");
			for ( u32 iPass = 0; iPass<SHADER_PASSES_MAX; ++iPass)
			{
				//mapNormalVS&	vs				= mapNormal	[_priority];
				mapNormalVS&	vs				= mapNormalPasses[_priority][iPass];
				for (mapNormalVS::TNode& Nvs : vs)
				{
					RCache.set_VS					(Nvs.key);
	
					//	GS setup
					mapNormalGS&		gs			= Nvs.val;
					for (mapNormalGS::TNode& Ngs : gs)
					{
						GRHI->SetShader(Ngs.key, ERHI_SHADER_TYPE::GS);
						mapNormalPS&		ps			= Ngs.val;
						for (mapNormalPS::TNode& Nps : ps)
						{
							RCache.set_PS(Nps.key);
							const bool Terrain = Capture && Nps.key && Nps.key->cName && xr_string_view(*Nps.key->cName).starts_with("deffer_impl");
							const bool Tessellated = Nps.val.hs && Nps.val.ds;
							const int MaxFactor = ScopeGeometry && Tessellated ? ps_r4_scope_tess_max : 7;
							mapNormalCS&		cs			= Nps.val.mapCS;
							GRHI->SetShader(Nps.val.hs, ERHI_SHADER_TYPE::HS);
							GRHI->SetShader(Nps.val.ds, ERHI_SHADER_TYPE::DS);
							for (mapNormalCS::TNode& Ncs : cs)
							{
								RCache.set_Constants			(Ncs.key);
								const bool UsesLod = !ScopeGeometry || Tessellated || RCache.LOD.c_LOD != nullptr;
	
								mapNormalStates&	states		= Ncs.val;
								for (mapNormalStates::TNode& Nstate : states)
								{
									RCache.set_States					(Nstate.key);
	
									mapNormalTextures&		tex			= Nstate.val;
									for (mapNormalTextures::TNode& Ntex : tex)
									{
										RCache.set_Textures					(Ntex.key);
										Renderer.apply_lmaterial();
	
										mapNormalItems&				items	= Ntex.val;
										const bool MergeDraws = ScopeGeometry && items.size() > 1 && !RCache.hemi.WindowLightData &&
											!Ngs.key && !Nps.val.hs && !Nps.val.ds;
										for (auto It = items.begin(); It != items.end(); ++It)
										{
											const _NormalItem& Ni = *It;
											if (Capture)
											{
												const bool Tree = !Ni.geom && (Ni.pVisual->Type == MT_TREE_ST || Ni.pVisual->Type == MT_TREE_PM);
												const bool Landscape = Terrain || Ni.pVisual == Renderer.RuntimeTerrainVisual;
												const auto Group = Tree ? GeometryGroup::Trees : Landscape ? GeometryGroup::Terrain : GeometryGroup::Static;
												Metrics.Begin(Group, Tessellated);
											}
											VERIFY(!SpotShadowCachedCasters || !SpotShadowCachedCasters->contains(Ni.pVisual));
											if (SpotShadowPass && (!SpotShadowBuild || !SpotShadowBuild->IsDepthCacheBuild))
											{
												++SpotShadowStaticItems;
											}
											float LOD = 1.0f;
											if (UsesLod || !Ni.geom)
											{
												LOD = SpotShadowBuild ? 1.0f : calcLOD(Ni.ssa, Ni.R);
												RCache.LOD.set_LOD(LOD, -1.0f, MaxFactor);
											}
											if (Ni.geom)
											{
												if (RCache.hemi.WindowLightData)
												{
													WindowLighting::ApplyRigid(Ni.pVisual->vis.box, Fidentity);
												}
												u32 VertexCount = Ni.vCount;
												u32 PrimitiveCount = Ni.pCount;
												if (MergeDraws)
												{
													const auto First = It;
													MergeScopeDraws(It, items.end(), UsesLod, LOD, VertexCount, PrimitiveCount);
													if (Capture)
													{
														Metrics.Merged += u32(It - First);
													}
												}
												RCache.set_Geometry(Ni.geom);
												RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, Ni.vBase, 0, VertexCount, Ni.iBase, PrimitiveCount);
												RCache.stat.r.s_static.add(VertexCount);
											}
											else
											{
												Ni.pVisual->Render(LOD);
											}
										}
										if(_clear)items.clear();
									}if(_clear) tex.clear();
								}if(_clear) states.clear();
							}if(_clear) cs.clear();
	
						}if(_clear) ps.clear();
					}if(_clear) gs.clear();
				}if(_clear) vs.clear();
			}
		}
	}

	{
		// **************************************************** MATRIX
		// Perform sorting based on ScreenSpaceArea
		// Sorting by SSA and changes minimizations
		// Render several passes
		PROF_EVENT("MATRIX_SHADER_PASSES");
		if (Capture)
		{
			Metrics.Begin(GeometryGroup::Dynamic, false);
		}
		for ( u32 iPass = 0; iPass<SHADER_PASSES_MAX; ++iPass)
		{
			//mapMatrixVS&	vs				= mapMatrix	[_priority];
			mapMatrixVS&	vs				= mapMatrixPasses[_priority][iPass];
			for (mapMatrixVS::TNode& Nvs : vs)
			{
				RCache.set_VS					(Nvs.key);	
				mapMatrixGS&		gs			= Nvs.val;
				for (mapMatrixGS::TNode& Ngs : gs)
				{
					GRHI->SetShader(Ngs.key, ERHI_SHADER_TYPE::GS);
	
					mapMatrixPS&		ps			= Ngs.val;
					for (mapMatrixPS::TNode& Nps : ps)
					{
						RCache.set_PS(Nps.key);
						mapMatrixCS&		cs			= Nps.val.mapCS;
						GRHI->SetShader(Nps.val.hs, ERHI_SHADER_TYPE::HS);
						GRHI->SetShader(Nps.val.ds, ERHI_SHADER_TYPE::DS);
						for (mapMatrixCS::TNode& Ncs : cs)
						{
							RCache.set_Constants			(Ncs.key);
	
							mapMatrixStates&	states		= Ncs.val;
							for (mapMatrixStates::TNode& Nstate : states)
							{
								RCache.set_States					(Nstate.key);
	
								mapMatrixTextures&		tex			= Nstate.val;
								for (mapMatrixTextures::TNode& Ntex : tex)
								{
									RCache.set_Textures					(Ntex.key);
	
									mapMatrixItems& items = Ntex.val;
									auto& visuals = items.visuals;
									if(!visuals.empty())
									{
										for (_MatrixItem& Ni : visuals)
										{
											VERIFY(!SpotShadowCachedCasters || !SpotShadowCachedCasters->contains(Ni.pVisual));
											if (Ni.pVisual->shader == nullptr)
											{
												continue;
											}
											RCache.set_xform_world(Ni.Matrix);
											if (SpotShadowPass)
											{
												++SpotShadowDynamicItems;
											}
											Renderer.apply_object(Ni.pObject);
											Renderer.apply_lmaterial();
	
											float LOD = calcLOD(Ni.ssa, Ni.pVisual->vis.sphere.R);
											// Distance lets tessellation fade out with it (see R_LOD::set_LOD).
											const float tess_dist = Device.vCameraPosition.distance_to(Ni.Matrix.c) - Ni.pVisual->vis.sphere.R;
											RCache.LOD.set_LOD(LOD, tess_dist);
											Ni.pVisual->Render(LOD);
										}if (_clear)items.visuals.clear();
										continue;
									}
	
									auto& particles = items.particles;
									for (dxRender_Visual* pVisual : particles)
									{
										VERIFY(!SpotShadowCachedCasters || !SpotShadowCachedCasters->contains(pVisual));
										if (SpotShadowPass)
										{
											++SpotShadowDynamicItems;
										}
										pVisual->Render(0);
										}
									if (_clear)items.particles.clear();
	
								}if(_clear) tex.clear();
							}if(_clear) states.clear();
						}if(_clear) cs.clear();
					}if(_clear) ps.clear();
				}if(_clear) gs.clear();
			}if(_clear) vs.clear();
		}
	}
	if (Capture)
	{
		Metrics.Dump(ScopeGeometry);
	}
}

ICF void RenderNode(mapSorted_Node& N, bool emissive = false)
{
	dxRender_Visual* V = N.val.pVisual;

	VERIFY(V && V->shader._get());
	RCache.set_Element(N.val.se);

	if (auto* Constant = RCache.get_c("ui_emissive_tint")._get())
	{
		const auto* Settings = RImplementation.val_bUI ? Device.m_pRender->GetUIIconLighting() : nullptr;
		if (Settings)
		{
			RCache.set_c(Constant, Settings->Color.x * Settings->Intensity, Settings->Color.y * Settings->Intensity, Settings->Color.z * Settings->Intensity, 1.0f);
		}
		else
		{
			RCache.set_c(Constant, 1.0f, 1.0f, 1.0f, 1.0f);
		}
	}

	if (emissive)
	{
		GRHI->StateManager->SetRenderState(D3DRS_ALPHABLENDENABLE, TRUE);
		GRHI->StateManager->SetRenderState(D3DRS_SRCBLEND, D3DBLEND_ONE);
		GRHI->StateManager->SetRenderState(D3DRS_DESTBLEND, D3DBLEND_ONE);
		RCache.set_ColorWriteEnable(D3DCOLORWRITEENABLE_RED | D3DCOLORWRITEENABLE_GREEN | D3DCOLORWRITEENABLE_BLUE);
	}
	else if (RImplementation.val_bUI && N.val.se->flags.bEmissive)
	{
		RCache.set_ColorWriteEnable();
		GRHI->StateManager->SetRenderState(D3DRS_ZWRITEENABLE, TRUE);
	}

	if (V->dcast_ParticleCustom())
	{
		V->Render(0);
		return;
	}

	RCache.set_xform_world(N.val.Matrix);

	RImplementation.apply_object(N.val.pObject);
	RImplementation.apply_lmaterial();

	V->Render(calcLOD(N.val.ssa, V->vis.sphere.R));
}

ICF void sorted_L1(mapSorted_Node* N)
{
	RenderNode(*N);
}

ICF void sorted_scope_hud(mapSorted_Node* N)
{
	const ShaderElement* Element = N->val.se;
	if (!Element->flags.bScopeMask && !Element->flags.WritesLensMask && !Element->flags.bDistort)
	{
		RenderNode(*N);
	}
}

ICF void RenderMap(mapSorted_T& Map, bool emissive = false)
{
	for (auto& Node : Map)
	{
		RenderNode(Node, emissive);
	}

	Map.clear();
}

void R_dsgraph_structure::r_dsgraph_render_ui()
{
	RenderMap(mapUI);
}

void R_dsgraph_structure::r_dsgraph_render_sorted_ui()
{
	RenderMap(mapUIEmissive);

	mapUISorted.traverseRL(sorted_L1);
	mapUISorted.clear();
}

void R_dsgraph_structure::r_dsgraph_render_hud()
{
	PROF_EVENT("r_dsgraph_render_hud");
	CHudInitializer initalizer(true, true);

	RenderMap(mapHUD);

}

void R_dsgraph_structure::r_dsgraph_render_hud_ui()
{
	PROF_EVENT("r_dsgraph_render_hud_ui");
	VERIFY(g_hud && g_hud->RenderActiveItemUIQuery());

	CHudInitializer initalizer(true, true);


	g_hud->RenderActiveItemUI();
}

void R_dsgraph_structure::r_dsgraph_render_sorted(bool render_hud)
{
	PROF_EVENT("r_dsgraph_render_sorted");

	mapSorted.traverseRL(sorted_L1);
	mapSorted.clear();

	if (render_hud)
	{
		r_dsgraph_render_sorted_hud();
	}
}

void R_dsgraph_structure::r_dsgraph_render_sorted_hud()
{
	PROF_EVENT("r_dsgraph_render_sorted_hud");

	CHudInitializer initalizer(true, true);
	auto velocity_target = RCache.get_RT(1);
	RCache.set_RT(nullptr, 1);
	RenderMap(mapHUDEmissive, true);
	RCache.set_RT(velocity_target, 1);

	if (g_hud && g_hud->RenderActiveItemUIQuery())
	{
		r_dsgraph_render_hud_ui();
	}

	mapHUDSorted.traverseRL(sorted_L1);
	mapHUDSorted.clear();
}

void R_dsgraph_structure::r_dsgraph_render_emissive()
{
	PROF_EVENT("r_dsgraph_render_emissive");

	RenderMap(mapEmissive);
}

void R_dsgraph_structure::r_dsgraph_render_scope()
{
	GPU_EVENT(SCOPE_BUFFER_RENDER);
	RImplementation.Target->LensDofFactor = mapHUDScopeMask.size() > 0 && Device.hudViewportData.isRenderActive ? clampr(Device.hudViewportData.renderZoomRotateFactor, 0.0f, 1.0f) : 0.0f;
	RImplementation.Target->copy_position();

	RImplementation.Target->u_setrt(RImplementation.Target->rt_DofScopeMask, nullptr, RDepth);

	CHudInitializer initalizer(true);
	RenderMap(mapHUDScopeMask);
}

class CScopeHudXform final
{
public:
	CScopeHudXform(const Fmatrix& View, const Fmatrix& Project) : SavedView(Device.mView), SavedProject(Device.mProject), SavedFullTransform(Device.mFullTransform)
	{
		Device.mView = View;
		Device.mProject = Project;
		Device.mFullTransform.mul(Project, View);
		RCache.set_xform_view(View);
		RCache.set_xform_project(Project);
		RCache.set_xform_view_old(View);
		RCache.set_xform_project_old(Project);
		::Render->rmNear();
	}

	~CScopeHudXform()
	{
		::Render->rmNormal();
		Device.mView = SavedView;
		Device.mProject = SavedProject;
		Device.mFullTransform = SavedFullTransform;
	}

private:
	const Fmatrix SavedView;
	const Fmatrix SavedProject;
	const Fmatrix SavedFullTransform;
};

void R_dsgraph_structure::r_dsgraph_render_scope_hud(const Fmatrix& View, const Fmatrix& Project)
{
	PROF_EVENT("r_dsgraph_render_scope_hud");
	{
		const CScopeHudXform Xform(View, Project);
		RenderMap(mapHUD);
	}

	mapHUDScopeMask.clear();
	mapHUDDistort.clear();
}

void R_dsgraph_structure::r_dsgraph_render_scope_hud_sorted(const Fmatrix& View, const Fmatrix& Project)
{
	PROF_EVENT("r_dsgraph_render_scope_hud_sorted");
	{
		const CScopeHudXform Xform(View, Project);
		auto VelocityTarget = RCache.get_RT(1);
		RCache.set_RT(nullptr, 1);
		RenderMap(mapHUDEmissive, true);
		RCache.set_RT(VelocityTarget, 1);

		mapHUDSorted.traverseRL(sorted_scope_hud);
	}

	mapHUDSorted.clear();
	mapHUDScopeMask.clear();
	mapHUDDistort.clear();
}

void R_dsgraph_structure::r_dsgraph_render_wmarks()
{
	PROF_EVENT("r_dsgraph_render_wmarks");

	RenderMap(mapWmark);
}

void R_dsgraph_structure::r_dsgraph_render_distort()
{
	PROF_EVENT("r_dsgraph_render_distort");
	RenderMap(mapDistort);

	if (RImplementation.GetViewPolicy().DrawsHud && mapHUDDistort.size() != 0)
	{
		CHudInitializer Initializer(true, true);
		RenderMap(mapHUDDistort);
	}
}

//////////////////////////////////////////////////////////////////////////
// sub-space rendering - shortcut to render with frustum extracted from matrix
void	R_dsgraph_structure::r_dsgraph_render_subspace	(IRender_Sector* _sector, Fmatrix& mCombined, Fvector& _cop, bool _dynamic, bool _precise_portals, CObject* O)
{
	CFrustum Frustum;
	Frustum.CreateFromMatrix(mCombined, FRUSTUM_P_ALL & ~FRUSTUM_P_NEAR);
	r_dsgraph_render_subspace(_sector, &Frustum, mCombined, _cop, _dynamic, _precise_portals, O);
}

void R_dsgraph_structure::r_dsgraph_render_subspace(IRender_Sector* Sector, Fmatrix& Combined, Fvector& Origin, SubspaceGeometry Geometry, CObject* Ignore)
{
	CFrustum Frustum;
	Frustum.CreateFromMatrix(Combined, FRUSTUM_P_ALL & ~FRUSTUM_P_NEAR);
	r_dsgraph_render_subspace(Sector, &Frustum, Combined, Origin, Geometry, false, Ignore);
}

void R_dsgraph_structure::r_dsgraph_render_subspace(IRender_Sector* Sector, CFrustum* Frustum, Fmatrix& Combined, Fvector& Origin, bool Dynamic, bool PrecisePortals, CObject* Ignore)
{
	r_dsgraph_render_subspace(Sector, Frustum, Combined, Origin, Dynamic ? SubspaceGeometry::All : SubspaceGeometry::StaticOnly, PrecisePortals, Ignore);
}

void R_dsgraph_structure::r_dsgraph_render_subspace(IRender_Sector* _sector, CFrustum* _frustum, Fmatrix& mCombined, Fvector& _cop, SubspaceGeometry Geometry, bool _precise_portals, CObject* O)
{
	// The editors have no sectors: collect their scene for the frustum
	if (Device.IsEditorMode())
	{
		RImplementation.EditorRenderSubspace(*_frustum);
		return;
	}

	PROF_EVENT("r_dsgraph_render_subspace")
	if (!_sector)
	{
		return;
	}
	VERIFY							(_sector);
	RImplementation.marker			++;			// !!! critical here

	// Save and build new frustum, disable HOM
	CFrustum	ViewSave			= ViewBase;
	ViewBase						= *_frustum;
	View							= &ViewBase;

	// Traverse sector/portal structure
	PortalTraverser.traverse		( _sector, ViewBase, _cop, mCombined, 0 );

	// Dynamic objects are collected before static geometry: worker threads calculate their skeletons
	// while the static hierarchy is traversed
	const bool DrawDynamic = Geometry != SubspaceGeometry::StaticOnly && psDeviceFlags.test(rsDrawDynamic);
	if (DrawDynamic)
	{
		CollectSubspaceDynamic(ViewSave);
		SkeletonUpdates.Launch();
	}

	{
		PROF_EVENT("add_static");
	// Determine visibility for static geometry hierrarhy
		if (Geometry != SubspaceGeometry::DynamicOnly && psDeviceFlags.test(rsDrawStatic))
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

	if (DrawDynamic)
	{
		PROF_EVENT("add_dynamic")
		set_Object(0);
		SkeletonUpdates.Wait();

		for (const SubspaceItem& Item : SubspaceDynamic)
		{
			set_Frustum(Item.Frustum);
			if (O != nullptr)
			{
				if (O->dcast_Renderable() == Item.Renderable)
				{
					continue;
				}

				CObject* Object = Item.Renderable->dcast_CObject();
				if (Object != nullptr && Object->H_Root() == O)
				{
					continue;
				}
			}

			if (phase != CRender::PHASE_SMAP)
			{
				set_Object(Item.Renderable);
			}

			Item.Renderable->renderable_Render();
		}

		set_Object(0);
	}

	// Restore
	ViewBase = ViewSave;
	View = 0;
}

void R_dsgraph_structure::CollectSubspaceDynamic(const CFrustum& MainView)
{
	PROF_EVENT("collect_dynamic");
	SubspaceDynamic.clear();

	// Traverse object database
	g_SpatialSpace->q_frustum
	(
		lstRenderables,
		ISpatial_DB::O_ORDERED,
		ESPATIAL_TYPE::RENDERABLE | ESPATIAL_TYPE::RENDERABLESHADOW,
		ViewBase
	);

	// Determine visibility for dynamic part of scene
	for (u32 o_it=0; o_it<lstRenderables.size(); o_it++)
	{
		ISpatial*	spatial		= lstRenderables[o_it].get();
		CSector*	sector		= (CSector*)spatial->sector;
		if	(0==sector)										continue;	// disassociated from S/P structure
		if	(PortalTraverser.i_marker != sector->r_marker)	continue;	// inactive (untouched) sector
		for (CFrustum& view : sector->r_frustums)
		{
			if (!view.testSphere_dirty(spatial->sphere.P,spatial->sphere.R))	continue;

			// renderable
			IRenderable* renderable = spatial->dcast_Renderable();
			if (0 == renderable)				continue;					// unknown, but renderable object (r1_glow???)
			if(Device.vCameraPosition.distance_to_sqr(renderable->renderable.xform.c)<=10000.f)
			{
				// Shadow casters, and objects the main view did not calculate
				const bool ShadowCaster = (spatial->type & ESPATIAL_TYPE::RENDERABLESHADOW) != ESPATIAL_TYPE::NONE;
				const bool OutsideMainView = (spatial->type & ESPATIAL_TYPE::RENDERABLE) != ESPATIAL_TYPE::NONE &&
					!MainView.testSphere_dirty(spatial->sphere.P, spatial->sphere.R);
				if (ShadowCaster || OutsideMainView)
				{
					if (CKinematics* pKin = PCKinematics((dxRender_Visual*)renderable->renderable.visual))
					{
						SkeletonUpdates.Add(pKin);
					}
				}
			}
			SubspaceDynamic.push_back({ renderable, &view });
		}
	}
}

#include "FHierrarhyVisual.h"
#include "SkeletonCustom.h"
#include "../../xrEngine/Fmesh.h"
#include "FLOD.h"

void	R_dsgraph_structure::r_dsgraph_render_R1_box	(IRender_Sector* _S, Fbox& BB, int sh)
{
	CSector*	S			= (CSector*)_S;
	if (S == nullptr || S->root() == nullptr)
		return;
	lstVisuals.clear		();
	lstVisuals.push_back	(S->root());
	
	for (u32 test=0; test<lstVisuals.size(); test++)
	{
		dxRender_Visual*	V		= 	lstVisuals[test];
		if (V == nullptr)
			continue;
		
		// Visual is 100% visible - simply add it
		xr_vector<dxRender_Visual*>::iterator I,E;	// it may be usefull for 'hierrarhy' visuals
		
		switch (V->Type) {
		case MT_HIERRARHY:
			{
				// Add all children
				FHierrarhyVisual* pV = (FHierrarhyVisual*)V;
				I = pV->children.begin	();
				E = pV->children.end		();
				for (; I!=E; I++)		{
					dxRender_Visual* T			= *I;
					if (BB.intersect(T->vis.box))	lstVisuals.push_back(T);
				}
			}
			break;
		case MT_SKELETON_ANIM:
		case MT_SKELETON_RIGID:
			{
				// Add all children	(s)
				CKinematics * pV		= (CKinematics*)V;
				pV->CalculateBones		(true);
				I = pV->children.begin	();
				E = pV->children.end		();
				for (; I!=E; I++)		{
					dxRender_Visual* T				= *I;
					if (BB.intersect(T->vis.box))	lstVisuals.push_back(T);
				}
			}
			break;
		case MT_LOD:
			{
				FLOD		* pV		=	(FLOD*) V;
				I = pV->children.begin		();
				E = pV->children.end		();
				for (; I!=E; I++)		{
					dxRender_Visual* T				= *I;
					if (BB.intersect(T->vis.box))	lstVisuals.push_back(T);
				}
			}
			break;
		case MT_LOD1:
			{
				FLOD		* pV		=	(FLOD*) V;
				I = pV->children.begin		();
				E = pV->children.end		();
				for (; I!=E; I++)		{
					dxRender_Visual* T				= *I;
					if (BB.intersect(T->vis.box))	lstVisuals.push_back(T);
				}
			}
			break;
		case MT_LOD2:
			{
				FLOD		* pV		=	(FLOD*) V;
				I = pV->children.begin		();
				E = pV->children.end		();
				for (; I!=E; I++)		{
					dxRender_Visual* T				= *I;
					if (BB.intersect(T->vis.box))	lstVisuals.push_back(T);
				}
			}
			break;
		case MT_LOD3:
			{
				FLOD		* pV		=	(FLOD*) V;
				I = pV->children.begin		();
				E = pV->children.end		();
				for (; I!=E; I++)		{
					dxRender_Visual* T				= *I;
					if (BB.intersect(T->vis.box))	lstVisuals.push_back(T);
				}
			}
			break;
		case MT_LOD4:
			{
				FLOD		* pV		=	(FLOD*) V;
				I = pV->children.begin		();
				E = pV->children.end		();
				for (; I!=E; I++)		{
					dxRender_Visual* T				= *I;
					if (BB.intersect(T->vis.box))	lstVisuals.push_back(T);
				}
			}
			break;
		default:
			{
				if (V->shader._get() == nullptr)
					break;
				// Renderable visual
				ShaderElement* E_	= V->shader->E[sh]._get();
				if (E_ && !(E_->flags.bDistort))
				{
					for (u32 pass=0; pass<E_->passes.size(); pass++)
					{
						RCache.set_Element			(E_,pass);
						V->Render					(-1.f);
					}
				}
			}
			break;
		}
	}
}

#include "dxRenderDeviceRender.h"

void R_dsgraph_structure::renderImGuiDebugWindow_SVGStorage()
{
	if (ImGui::Begin("Render Debug - SVG Storage"), &Engine.External.EditorStates[static_cast<u8>(EditorUI::Tools_RenderDebug_SVGStorageViewer)])
	{
		if (DEV)
		{
			CSVGStorage* pStorage = DEV->GetSVGStorage();

			if (pStorage)
			{
				if (ImGui::CollapsingHeader("Runtime"))
				{
					CTextureAtlas* pDefault = pStorage->get_atlas(_kSVGStorage_DefaultAtlasID);

					auto p_atlas_draw = [](const CTextureAtlas* pAtlas)->void {
						ImGui::PushID(static_cast<int>(pAtlas->getID()));

						static bool _ViewerState_EnableDeleting = false;
						static xr_stack_string<256> _ViewerState_QueryResult;
						static float _ViewerState_QueryWidth = 0.0f;
						static float _ViewerState_QueryHeight = 0.0f;

						char name[32];
						xr_sprintf(name, sizeof(name), "[%d] %s", pAtlas->getID(), _kSVGStorage_DefaultAtlasName);

						if (ImGui::CollapsingHeader(name))
						{
							const auto& elements = pAtlas->getElements();

							ImGui::SeparatorText("Atlas Info");

							ImGui::Text("width: %.2f", float(pAtlas->getWidth()));
							ImGui::Text("height: %.2f", float(pAtlas->getHeight()));

							ImGui::Checkbox("Deleting", &_ViewerState_EnableDeleting);

							ImGui::DragFloat("w", &_ViewerState_QueryWidth);
							ImGui::DragFloat("h", &_ViewerState_QueryHeight);

							if (ImGui::Button("find nearest"))
							{
								const auto* pElement = pAtlas->findNearest(_ViewerState_QueryWidth, _ViewerState_QueryHeight);

								if (pElement)
								{
									xr_sprintf(_ViewerState_QueryResult.data(), _ViewerState_QueryResult.max_size(), "w: %.2f h: %.2f\nx: %.2f y: %.2f\nu0: %.2f v0: %.2f u1: %.2f v1: %.2f", pElement->w(), pElement->h(), pElement->x(), pElement->y(), pElement->u0(pAtlas->getWidth()), pElement->v0(pAtlas->getHeight()), pElement->u1(pAtlas->getWidth()), pElement->v1(pAtlas->getHeight()));
								}
								else
								{
									_ViewerState_QueryResult.clear();
									xr_sprintf(_ViewerState_QueryResult.data(), _ViewerState_QueryResult.max_size(), "failed to obtain element!");
								}
							}

							if (_ViewerState_QueryResult.empty() == false)
							{
								ImGui::SameLine();
								if (ImGui::Button("Reset"))
								{
									_ViewerState_QueryResult.clear();
								}

								ImGui::Text("Nearest Query:");
								ImGui::Text("%s", _ViewerState_QueryResult.c_str());
							}


							ImGui::SeparatorText("Elements");
							ImGui::Text("amount: %zu", elements.size());

							ImGui::SeparatorText("Atlas");

							float atlasPixelW = pAtlas->getWidth();
							float atlasPixelH = pAtlas->getHeight();

							ImVec2 atlasDisplaySize = ImVec2((float)atlasPixelW, (float)atlasPixelH);

							ImGui::Image(pAtlas->getResource(), atlasDisplaySize, ImVec2(0, 0), ImVec2(1, 1), ImVec4(1, 1, 1, 1), ImVec4(1, 1, 1, 1));

							ImVec2 atlasMin = ImGui::GetItemRectMin();
							ImVec2 atlasMax = ImGui::GetItemRectMax();
							ImVec2 atlasOnScreenSize = ImVec2(atlasMax.x - atlasMin.x,
								atlasMax.y - atlasMin.y);

							float scaleX = atlasOnScreenSize.x / (float)atlasPixelW;
							float scaleY = atlasOnScreenSize.y / (float)atlasPixelH;

							ImVec2 parentCursorBackup = ImGui::GetCursorPos();

							int hoveredIndex = -1;
							ImVec2   hoveredSubMin, hoveredSubSize;

							ImVec2 mousePos = ImGui::GetMousePos();

							bool break_called = false;
							u32 hovered_icon_w;
							u32 hovered_icon_h;
							float hovered_icon_x;
							float hovered_icon_y;

							float hovered_icon_u0;
							float hovered_icon_v0;
							float hovered_icon_u1;
							float hovered_icon_v1;

							int i = 0;
							for (const auto& element : elements)
							{

								ImVec2 subMin = ImVec2(
									atlasMin.x + 1 + element.x() * scaleX,
									atlasMin.y + 1 + element.y() * scaleY
								);

								ImVec2 subSize = ImVec2(
									element.w() * scaleX,
									element.h() * scaleY
								);
								ImVec2 subMax = ImVec2(subMin.x + subSize.x,
									subMin.y + subSize.y);


								if (mousePos.x >= subMin.x && mousePos.x <= subMax.x &&
									mousePos.y >= subMin.y && mousePos.y <= subMax.y)
								{
									hoveredIndex = i;

									hovered_icon_w = element.w();
									hovered_icon_h = element.h();
									hovered_icon_x = element.x();
									hovered_icon_y = element.y();

									hovered_icon_u0 = element.u0(pAtlas->getWidth());
									hovered_icon_v0 = element.v0(pAtlas->getHeight());

									hovered_icon_u1 = element.u1(pAtlas->getWidth());
									hovered_icon_v1 = element.v1(pAtlas->getHeight());

									hoveredSubMin = subMin;
									hoveredSubSize = subSize;
									break_called = true;
									break; // stop after first hit (assuming subregions donâ€™t overlap)
								}

								++i;
							}

							i = 0;

							bool hovered_icon_clicked = false;
							for (const auto& element : elements)
							{
								ImVec2 subMin = ImVec2(
									atlasMin.x + 1 + element.x() * scaleX,
									atlasMin.y + 1 + element.y() * scaleY
								);
								ImVec2 subSize = ImVec2(
									element.w() * scaleX,
									element.h() * scaleY
								);


								ImU32 borderColor = (i == hoveredIndex)
									? IM_COL32(255, 255, 0, 255) // yellow
									: IM_COL32(255, 0, 0, 255); // red


								ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(0, 0));
								ImGui::PushStyleColor(ImGuiCol_ChildBg, ImVec4(0, 0, 0, 0));

								ImGuiWindowFlags childFlags =
									ImGuiWindowFlags_NoTitleBar |
									ImGuiWindowFlags_NoResize |
									ImGuiWindowFlags_NoMove |
									ImGuiWindowFlags_NoScrollbar |
									ImGuiWindowFlags_NoScrollWithMouse |
									ImGuiWindowFlags_NoSavedSettings;

								ImGui::SetCursorScreenPos(subMin);
								char subRegionChildId[48];
								xr_sprintf(subRegionChildId, sizeof(subRegionChildId), "SubRegion##%d", i);
								ImGui::BeginChild(
									subRegionChildId,
									subSize,
									/*border=*/false,
									childFlags
								);


								ImDrawList* dl = ImGui::GetWindowDrawList();
								ImVec2 rectMin = ImVec2(subMin.x - 0.5f,
									subMin.y);
								ImVec2 rectMax = ImVec2(subMin.x + subSize.x + 0.5f,
									subMin.y + subSize.y);

								dl->AddRect(rectMin,
									rectMax,
									borderColor,
									0.0f,
									0,
									2.0f);


								ImGui::Dummy(subSize);

								if (i == hoveredIndex)
								{
									hovered_icon_clicked = ImGui::IsItemClicked();
								}

								ImGui::EndChild();
								ImGui::PopStyleColor();
								ImGui::PopStyleVar();


								ImGui::SetCursorPos(parentCursorBackup);

								++i;
							}


							if (hoveredIndex >= 0 && hovered_icon_w && hovered_icon_h)
							{
								bool clicked = ImGui::IsItemClicked();

								if (_ViewerState_EnableDeleting)
								{
									if (hovered_icon_clicked)
									{
										// yeah slow (prob dumb), but it is for debug purposes, so there's no need to point out on that thing, seriously :/
										// upd: we don't need to make removeElement as const since it is obvious write operation and must be accessible only when we have non const pointer (like we don't read, but this viewer is for reading mainly)
										const_cast<CTextureAtlas*>(pAtlas)->removeElement(hovered_icon_w, hovered_icon_h);
									}
								}

								ImGui::BeginTooltip();
								ImGui::Text("Lookup id: %d", hoveredIndex);
								ImGui::SeparatorText("Dimensions");
								ImGui::Text("w=%.2f h=%.2f", float(hovered_icon_w), float(hovered_icon_h), hovered_icon_x, hovered_icon_y);
								ImGui::SeparatorText("Offset");
								ImGui::Text("x=%.2f y=%.2f", hovered_icon_x, hovered_icon_y);
								ImGui::SeparatorText("UV");
								ImGui::Text("u0=%.2f v0=%.2f\nu1=%.2f v1=%.2f", hovered_icon_u0, hovered_icon_v0, hovered_icon_u1, hovered_icon_v1);


								ImGui::EndTooltip();
							}
						}
						ImGui::PopID();
						};

					p_atlas_draw(pDefault);
					const auto& atlases = pStorage->get_atlases();

					for (const auto& atlas : atlases)
					{
						p_atlas_draw(&atlas);
					}
				}

				if (ImGui::CollapsingHeader("Cache"))
				{
#ifdef DEBUG
					xr_vector<CSVGStorage::SvgDebugCacheTableRow> rows;
					pStorage->DebugCollectSvgCacheRows(rows);
					if (ImGui::Button("Invalidate document LRU"))
						pStorage->InvalidateAllSvgDocuments();
					ImGui::Text(
						"doc LRU hits: %llu misses: %llu",
						static_cast<unsigned long long>(pStorage->DebugGetSvgDocCacheHits()),
						static_cast<unsigned long long>(pStorage->DebugGetSvgDocCacheMisses()));
					ImGui::Text("new atlas allocations: %llu", static_cast<unsigned long long>(pStorage->DebugGetSvgNewAtlasAllocCount()));
					if (pStorage->DebugGetSvgRenderToBitmapSamples() > 0)
					{
						const double avgNs = static_cast<double>(pStorage->DebugGetSvgRenderToBitmapNsAccum()) /
							static_cast<double>(pStorage->DebugGetSvgRenderToBitmapSamples());
						ImGui::Text("renderToBitmap avg ns: %.0f", avgNs);
					}
					if (ImGui::Button("Reset SVG metrics"))
						pStorage->DebugResetSvgMetrics();
					if (ImGui::BeginTable("svg_cache", 4, ImGuiTableFlags_Borders))
					{
						ImGui::TableSetupColumn("key");
						ImGui::TableSetupColumn("variants");
						ImGui::TableSetupColumn("pixels");
						ImGui::TableSetupColumn("last access");
						ImGui::TableHeadersRow();
						for (const auto& r : rows)
						{
							ImGui::TableNextRow();
							ImGui::TableNextColumn();
							ImGui::TextUnformatted(r.tableKey.c_str());
							ImGui::TableNextColumn();
							ImGui::Text("%u", r.variantCount);
							ImGui::TableNextColumn();
							ImGui::Text("%u", r.totalRasterPixels);
							ImGui::TableNextColumn();
							ImGui::Text("%llu", static_cast<unsigned long long>(r.lastAccessSeq));
						}
						ImGui::EndTable();
					}
#endif
				}
			}
		}
	}

	ImGui::End();
}
