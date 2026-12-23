#pragma once

#include "../../xrEngine/Render.h"
#include "../../xrCore/Collision/ISpatial.h"
#include "r__dsgraph_types.h"
#include "r__sector.h"
#include "HOM.h"

namespace R_dsgraph
{
#if RENDER == R_R4
	struct CameraStaticDraws;
#endif
	struct StaticGraphCapture : StaticGraphQueues
	{
		struct VisibilityResult
		{
			u32 TestedFrame;
			u32 NextFrame;
			bool Visible;
		};

		StaticGraphOptions Options{};
		CHOM::StaticView Occlusion;
		xr_hash_set<dxRender_Visual*> Seen;
		xr_hash_map<vis_data*, VisibilityResult> Visibility;
		const StaticGraphCapture* Previous = nullptr;
#if RENDER == R_R1 || RENDER == R_R2
		CRandom VisibilityRandom;
#endif
		const xr_atomic_u32* Revision = nullptr;
		u32 ExpectedRevision = 0;
		u32 Frame = 0;
		u32 StaticCount = 0;

		bool Cancelled() const
		{
			return Revision && Revision->load(std::memory_order_relaxed) != ExpectedRevision;
		}

		bool Visible(vis_data& Visual)
		{
			if (!Occlusion.Enabled)
			{
				return true;
			}
#if RENDER == R_R1 || RENDER == R_R2
			// Only level geometry is visited here. Keep the worker off the gameplay RNG.
			if (Frame < Visual.hom_frame)
			{
				return true;
			}
			const bool Result = Occlusion.Visible(Visual.box);
			Visual.hom_frame = Frame + (Result ? VisibilityRandom.randI(10, 25) : 1);
			Visual.hom_tested = Frame;
			return Result;
#else
			const auto [Entry, Inserted] = Visibility.try_emplace(&Visual);
			if (Inserted)
			{
				if (Previous)
				{
					const auto Cached = Previous->Visibility.find(&Visual);
					if (Cached != Previous->Visibility.end() && Cached->second.Visible && Frame < Cached->second.NextFrame)
					{
						Entry->second = Cached->second;
						return true;
					}
				}

				const bool IsVisible = Occlusion.Visible(Visual.box);
				Entry->second = {Frame, Frame + (IsVisible ? 10u : 1u), IsVisible};
			}
			return Entry->second.Visible;
#endif
		}
	};
}

//////////////////////////////////////////////////////////////////////////
// feedback	for receiving visuals										//
//////////////////////////////////////////////////////////////////////////
class	R_feedback
{
public:
	virtual		void	rfeedback_static	(dxRender_Visual*	V)		= 0;
};

//////////////////////////////////////////////////////////////////////////
// common part of interface implementation for all D3D renderers		//
//////////////////////////////////////////////////////////////////////////
class DynamicSurfacePicker;

class	R_dsgraph_structure										: public IRender_interface, public pureFrame, public R_dsgraph::StaticGraphQueues
{
public:
	xr_unique_ptr<ILevelSurfacePicker> CreateLevelSurfacePicker() override;
	DynamicSurfacePicker* SurfaceCapture = nullptr;

	IRenderable*												val_pObject;
	Fmatrix*													val_pTransform;
	Fmatrix*													val_pLocalTransform;
	bool														val_bHUD;
	bool														val_bUI;
	bool														val_bInvisible;
	bool														val_bRecordMP;		// record nearest for multi-pass

	R_feedback*													val_feedback;		// feedback for geometry being rendered
	u32															val_feedback_breakp;// breakpoint


	u32															marker;
	bool														pmask[3];
public:
	// Dynamic scene graph
	//R_dsgraph::mapNormal_T										mapNormal	[2]		;	// 2==(priority/2)
	//R_dsgraph::mapMatrix_T										mapMatrix	[2]		;
	R_dsgraph::mapMatrixPasses_T								mapMatrixPasses	[2]	;
	R_dsgraph::mapHUD_T											mapHUD;
	R_dsgraph::mapHUD_T											mapHUDSorted;

	R_dsgraph::mapHUD_T											mapUI;
	R_dsgraph::mapHUD_T											mapUISorted;
#if RENDER!=R_R1
	R_dsgraph::mapSorted_T										mapUIEmissive;
	R_dsgraph::mapSorted_T										mapHUDEmissive;
#endif
	R_dsgraph::mapHUD_T											mapHUDScopeMask;
#ifndef USE_DX11
	bool ScopeSceneRequired = false;
#endif
	R_dsgraph::mapSorted_T										mapHUDDistort;

	xr_vector<R_dsgraph::_LodItem,render_alloc<R_dsgraph::_LodItem> >	lstLODs		;
	xr_vector<int,render_alloc<int> >									lstLODgroups;
	xr_vector<ISpatialShared>				lstRenderables;
	xr_vector<ISpatialShared>				lstRenderablesMain;
	xr_vector<ISpatialShared>				lstSpatial	;
	xr_vector<dxRender_Visual*,render_alloc<dxRender_Visual*> >			lstVisuals	;

	xr_vector<dxRender_Visual*,render_alloc<dxRender_Visual*> >			lstRecorded	;

	u32															counter_S	;
	u32															counter_D	;
	bool														b_loaded	;
public:
	virtual		void					set_Transform			(Fmatrix*	M	)				{ VERIFY(M);	val_pTransform = M;	}
	virtual		void					set_LocalTransform		(Fmatrix*	M	)				{ VERIFY(M);	val_pLocalTransform = M;	}
	virtual		void					set_UI					(bool 		V	)				{ val_bUI		= V;				}
	virtual		void					set_HUD					(bool 		V	)				{ val_bHUD		= V;				}
	virtual		bool					get_HUD					()								{ return		val_bHUD;			}
	virtual		void					set_Invisible			(bool 		V	)				{ val_bInvisible= V;				}
				void					set_Feedback			(R_feedback*V, u32	id)			{ val_feedback_breakp = id; val_feedback = V;		}
				void					get_Counters			(u32&	s,	u32& d)				{ s=counter_S; d=counter_D;			}
				void					clear_Counters			()								{ counter_S=counter_D=0; 			}

				virtual CDB::MODEL* GetHOMModel();
				virtual xr_vector<u32>* GetHOMInvaltids();
public:
	R_dsgraph_structure	()
	{
		val_pObject			= NULL	;
		val_pTransform		= NULL	;
		val_bHUD			= false	;
		val_bUI				= false	;
		val_bInvisible		= false	;
		val_bRecordMP		= false	;
		val_feedback		= 0;
		val_feedback_breakp	= 0;
		marker				= 0;
		r_pmask				(true,true);
		b_loaded			= false	;
	};

	void		r_dsgraph_destroy()
	{
		lstLODs.clear			();
		lstLODgroups.clear		();
		lstRenderables.clear	();
		lstSpatial.clear		();
		lstVisuals.clear		();

		lstRecorded.clear		();

		//mapNormal[0].destroy	();
		//mapNormal[1].destroy	();
		//mapMatrix[0].destroy	();
		//mapMatrix[1].destroy	();
		for (int i=0; i<SHADER_PASSES_MAX; ++i)
		{
			mapNormalPasses[0][i].destroy	();
			mapNormalPasses[1][i].destroy	();
			mapMatrixPasses[0][i].destroy	();
			mapMatrixPasses[1][i].destroy	();
		}
		mapSorted.destroy		();
		mapHUD.destroy			();
		mapUI.destroy			();
		mapLOD.destroy			();
		mapDistort.destroy		();
		mapHUDSorted.destroy();
		mapHUDDistort.destroy();
		mapUISorted.destroy		();

#if RENDER!=R_R1
		mapWmark.destroy		();
		mapEmissive.destroy		();
		mapHUDEmissive.destroy	();
		mapUIEmissive.destroy	();
#endif
	}

	void		add_Static(dxRender_Visual* pVisual, u32 planes);
	static void CaptureStaticRoot(dxRender_Visual* Visual, const CFrustum& Frustum, R_dsgraph::StaticGraphCapture& Capture, R_dsgraph::StaticGraphCapture* Forward = nullptr);
#if RENDER == R_R1 || RENDER == R_R2
	R_dsgraph::StaticGraphCapture CameraGraph;
	void PrepareCameraGraph();
#endif
#if RENDER == R_R4
	bool CollectingHud = false;
	static thread_local const R_dsgraph::StaticGraphOptions* SubspaceOptions;
	R_dsgraph::StaticGraphOptions GetStaticGraphOptions() const;
	R_dsgraph::StaticGraphOptions GetSubspaceOptions() const;
	R_dsgraph::StaticGraphOptions GetShadowSubspaceOptions(bool Translucent) const;
	bool CanAdoptStaticGraph();
	void AdoptStaticGraph(R_dsgraph::StaticGraphCapture& Capture);
	void DrawCameraOpaque();
	void DrawCameraOpaqueStatic();
	void SetCameraStaticDraws(const R_dsgraph::CameraStaticDraws& Draws) { CameraDraws = &Draws; }
	void DiscardCameraStaticDraws() { CameraDraws = nullptr; }

private:
	const R_dsgraph::CameraStaticDraws* CameraDraws = nullptr;

public:
#endif
	const R_dsgraph::StaticGraphOptions* GetSubspaceCaptureOptions() const
	{
#if RENDER == R_R4
		return SubspaceOptions;
#else
		return nullptr;
#endif
	}
	u32 GetCollectionPhase() const
	{
		const auto* Options = GetSubspaceCaptureOptions();
		return Options ? Options->Phase : phase;
	}
	void		add_leafs_Dynamic(dxRender_Visual* pVisual, bool IgnoreObject = false); // if detected node's full visibility

	void		r_pmask											(bool deffered = false, bool forward = false, bool wallmarks = false) { pmask[0] = deffered; pmask[1] = forward; pmask[2] = wallmarks; }

	void		r_dsgraph_insert_dynamic						(dxRender_Visual	*pVisual, Fvector& Center);
	void		r_dsgraph_insert_static							(dxRender_Visual	*pVisual);

	void		r_dsgraph_render_graph							(u32 _priority, bool _clear = true,
		const R_dsgraph::RecordedDrawGroups* Recorded = nullptr, bool ProfileSpotOpaque = false);
	enum class StaticPassFilter { All, ExcludeWind, OnlyWind };
	void DrawStaticPasses(R_dsgraph::mapNormalPasses_T& Passes, bool Clear,
		const xr_hash_set<const R_dsgraph::mapNormalItems*>* Recorded = nullptr, bool ProfileSpotOpaque = false,
		StaticPassFilter Filter = StaticPassFilter::All);
	void DrawMatrixPasses(u32 Priority, bool Clear, const xr_hash_set<const R_dsgraph::mapMatrixItems*>* Recorded,
		bool ProfileSpotOpaque);
	void		r_dsgraph_render_ui								();
	void		r_dsgraph_render_sorted_ui						();
	void		r_dsgraph_render_hud							();
	void		r_dsgraph_render_hud_ui							();
	void		r_dsgraph_render_lods							(bool	_setup_zb,	bool _clear);
	void r_dsgraph_render_sorted();
	void		r_dsgraph_render_sorted_hud						();
	void		r_dsgraph_render_emissive						();
	void		r_dsgraph_render_scope							();
	void		r_dsgraph_render_wmarks							();
	void		r_dsgraph_render_distort						();
	void		r_dsgraph_render_subspace						(IRender_Sector* _sector, CFrustum* _frustum, Fmatrix& mCombined, Fvector& _cop, bool _dynamic, bool _precise_portals=false, CObject*O=nullptr );
	void		r_dsgraph_render_subspace						(IRender_Sector* _sector, Fmatrix& mCombined, Fvector& _cop, bool _dynamic, bool _precise_portals=false, CObject*O=nullptr );
	void		r_dsgraph_render_R1_box							(IRender_Sector* _sector, Fbox& _bb, int _element);
	void renderImGuiDebugWindow_SVGStorage() override;

	void detectSectors_sphere(CSector* sector, xr_vector<IRender_Sector*>& m_sectors, const Fsphere& sphere);
	void detectSectors_frustum(CSector* sector, xr_vector<IRender_Sector*>& m_sectors, CFrustum* _frustum);

public:
	virtual		u32						memory_usage			()
	{
		return	(0);
	}
};
