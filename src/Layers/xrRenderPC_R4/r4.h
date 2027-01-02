#pragma once

#include "r__dsgraph_structure.h"
#include "r__occlusion.h"

#include "PSLibrary.h"
#include "FBasicVisual.h"

#include "r__types.h"
#include "r4_rendertarget.h"

#include "HOM.h"
#include "DetailManager.h"
#include "ModelPool.h"
#include "WallmarksEngine.h"

#include "SMAP_Allocator.h"
#include "Light_DB.h"
#include "LightTrack.h"
#include "r1_LightProjector.h"
#include "r1_LightShadows.h"
class CGlowManager;
#include "r_sun_cascades.h"

#include "../../xrEngine/IRenderable.h"
#include "../../xrEngine/Fmesh.h"
#include "r4_editor_hiz.h"
#include "RainPuddleWaterMap.h"
#include "ScopeView.h"
#include "ViewPolicy.h"

class dxRender_Visual;
class CLightR_Manager;
class Fvisual;
class CRender;
extern thread_local CRender* g_R4SceneContext;

class RENDER_API CRenderSceneScope
{
public:
	explicit CRenderSceneScope(CRender* Scene);
	~CRenderSceneScope();
	CRenderSceneScope(const CRenderSceneScope&) = delete;
	CRenderSceneScope& operator=(const CRenderSceneScope&) = delete;

private:
	CRender* Previous;
	IRender_interface* PreviousRender;
};

#if defined(IXRAY_UNIT_TEST)
bool ValidateParticleStorageForTest();
bool ValidateStaticLightDeactivationForTest();
#endif

// definition
class RENDER_API CRender	:	public R_dsgraph_structure
{
public:
	enum { PHASE_POINT = 3, PHASE_SPOT = 4, PHASE_LMODELS = 5 };
	bool vis_intersect = false;
	RainPuddleWaterMap RainPuddleWater;
	void UpdateRainPuddleMode();
	CLightR_Manager* L_Dynamic = nullptr;
	CLightProjector* L_Projector = nullptr;
	CLightShadows* L_Shadows = nullptr;
	CGlowManager* L_Glows = nullptr;

	enum
	{
		MMSM_OFF = 0,
		MMSM_ON,
		MMSM_AUTO,
		MMSM_AUTODETECT
	};

public:
	struct _options	
	{
		u32 HW_smap_FORMAT		: 32;
		u32 smapsize			: 16;
		    
		u32 nvstencil			: 1;
		u32 nvdbt				: 1;
		    
		u32 nullrt				: 1;
		    
		u32 distortion			: 1;
		u32 distortion_enabled	: 1;
		    
		u32 sunstatic			: 1;
		u32 noshadows			: 1;
		u32 disasm				: 1;
		u32 volumetricfog		: 1;
		u32 offscreen_reflecitons	: 1;
		u32 deffered_reflecitons	: 1;

		u32 dx11_use_legacy_light : 1;
		u32 RainPuddles : 1;
		u32 ProceduralRainPuddles : 1;
		u32 HasRainPuddleMask : 1;
		u32 dx11_enable_tessellation : 1;
		u32 dx11_disable_motion_vectors : 1;
		u32 dx11_allow_wboit_transparency : 1;
	} o;

	struct _stats
	{
		u32		l_total,	l_visible;
		u32		l_shadowed,	l_unshadowed;
		s32		s_used,		s_merged,	s_finalclip;
		u32		o_queries,	o_culled;
		u32		ic_total,	ic_culled;
	}			stats;
public:
	// Sector detection and visibility
	CSector*													pLastSector = nullptr;
	CSector*													pOutdoorSector = nullptr;
	Fvector														vLastCameraPos;
	u32															uLastLTRACK = 0;
	xr_vector<IRender_Portal*>									Portals;
	xr_vector<IRender_Sector*>									Sectors;
	CDB::COLLIDER												Sectors_xrc;
	CDB::MODEL*													rmPortals = nullptr;
	CHOM														HOM;
	R_occlusion													HWOCC;

	// Global vertex-buffer container
	xr_vector<FSlideWindowItem>									SWIs;
	xr_vector<ref_shader> ShadersLevel;
	xr_hash_map<shared_str, ref_shader> ShadersShared;	
	using VertexDeclarator = FixedVector<RHIInputElementDesc, 65>;
	xr_vector<VertexDeclarator>									nDC,xDC;
	xr_vector<IRHIBuffer*>							nVB,xVB;
	xr_vector<IRHIBuffer*>							nIB,xIB;
	xr_vector<u32>									nVBBase,xVBBase,nIBBase,xIBBase;
	xr_vector<dxRender_Visual*>									Visuals;
	CPSLibrary													PSLibrary;

	CDetailManager*												Details = nullptr;
	CDetailManager*												GetDetails() const;
	CModelPool*													Models = nullptr;
	CWallmarksEngine*											Wallmarks = nullptr;

	CRenderTarget*												Target = nullptr;			// Render-target

	CLight_DB													Lights;
	xr_vector<light*>											Lights_LastFrame;
	SMAP_Allocator												LP_smap_pool;
	light_Package												LP_normal;
	light_Package												LP_pending;


	shared_str													c_sbase			;
	shared_str													c_lmaterial		;
	float														o_hemi			;
	float														o_hemi_cube[CROS_impl::NUM_FACES]	;
	float														o_sun			;


	bool														m_bMakeAsyncSS;
	bool														m_bFirstFrameAfterReset;	// Determines weather the frame is the first after resetting device.
	xr_vector<sun::cascade>										m_sun_cascades;

	xr_list<light*>												v_all_lights_dque;

private:
	sun::CascadePreparation PreparedSunCascades[3];
	STextureList SunShadowEmptyTextures;
	u32 NextSunCascade = 0;
	u32 LastSunUpdateFrame = u32(-1);
	// Editor viewports render one after another within a frame: each camera needs its own cascades
	Fvector LastSunCameraPosition = {};
	Fvector LastSunCameraDirection = {};
	u32 SunUpdateCount = 0;
	u32 SunUpdatedMask = 0;
	int LastSunCacheMode = 0;
	bool IsSunCacheInitialized = false;

	void PrepareSunCascade(u32 Index);
	u32 GetSunCascadePlacement(u32 Index) const;
	void ResetSunShadowCache();
	void BeginSunShadowFrame();
	bool HasSunLighting() const;
	void CaptureSunShadows();

	bool SunShadowsShared = false;

	friend class CScopeView;

	CScopeView ScopeView;
	CFrustum ScopeFrustum;
	bool ScopeHOMReady = false;
	std::atomic_bool ScopeStatsRequested = false;
	bool CaptureScopeStats = false;

	void RenderScene(bool FirstView);

	// Loading / Unloading
	void							LoadVisuals					(IReader	*fs);
	void							LoadLights					(IReader	*fs);
	void							LoadPortals					(IReader	*fs);
	void							LoadSectors					(IReader	*fs);
	void							LoadVertexBuffers			(IReaderBase& fs, bool _alternative);
	void							LoadIndexBuffers			(IReaderBase& fs, bool _alternative);
	void							LoadSWIs					(IReaderBase& fs);
	void							Load3DFluid					();

	// Dynamic part of render_main, in traversal order: a light to add, or a renderable to submit
	struct MainDynamicItem
	{
		IRenderable*	Renderable;
		light*			Light;
		CKinematics*	Skeleton;		// wallmarks are updated before submission
	};
	xr_vector<MainDynamicItem>		MainDynamic;

	void							CollectMainDynamic			(bool deffered, bool dont_test_sectors);
	void							CollectMainRenderable		(ISpatial* spatial, bool deffered);
	void							RenderMainDynamic			();
	void							RenderSceneGraphWireframe	();
	void RenderSceneLodsAndDetails(bool UpdateVisibility);
	u32								WireframeMode = 0;
	u16								WireframeObjectId = u16(-1);
	void							set_wireframe_mode(u32 mode, u16 objectId) override
	{
		WireframeMode = mode <= 2 ? mode : 0;
		WireframeObjectId = objectId;
	}

public:	
	void							render_main					(bool deffered, bool zfill = false);
	void render_static();
	void EnsureStaticLightingResources();
	void ResetLightSelection();
	void							render_forward				();
	void							render_lights				(light_Package& LP	);
	void							render_menu					();
	void							render_rain					();

	void							render_sun_cascade			(u32 cascade_ind);
	void							init_cacades				();
	void							render_sun_cascades			();
	int GetSunShadowCacheMode() const;
	void GetSunShadowConstants(u32 Index, Fmatrix& Transform, Fvector4& Capture, Fvector4& Warp) const;
	void DumpSunShadowCache() const;
	void							render_reflections			();

	static void UpdateSsaThresholds(float FOV);

	void RequestScopeStats() { ScopeStatsRequested = true; }
	bool IsCapturingScopeStats() const { return CaptureScopeStats; }
	const CFrustum& GetScopeFrustum() const { return ScopeFrustum; }
	bool IsStaticVisible(vis_data& Vis)
	{
		if (IsScopeViewPass())
		{
			return !ScopeHOMReady || HOM.visible(Vis.box, CHOM::ScopeMargin);
		}
		return !GetViewPolicy().UsesOcclusionCulling || HOM.visible(Vis);
	}
	const CScopeView& GetScopeView() const { return ScopeView; }
	bool IsScopeViewPass() const { return ScopeView.IsRendering(); }
	const SViewPolicy& GetViewPolicy() const { return IsScopeViewPass() ? ViewPolicies::Lens : ViewPolicies::Main; }
	float GetViewFOV() const { return IsScopeViewPass() ? ScopeView.GetCamera().GetFOV() : Device.fFOV; }
	const Fmatrix& GetViewProject() const { return IsScopeViewPass() ? ScopeView.GetCamera().GetProject() : Device.mProject; }
	const Fmatrix& GetViewProjection() const { return IsScopeViewPass() ? ScopeView.GetCamera().GetViewProjection() : Device.mFullTransform; }
	const Fmatrix& GetViewCullTransform() const { return IsScopeViewPass() ? ScopeView.GetCamera().GetCullTransform() : Device.mFullTransform; }
	bool UsesLightOcclusion(const light* L) const;

	bool is_render_cubemap = false;

public:
	ShaderElement*					rimp_select_sh_static		(dxRender_Visual	*pVisual, float cdist_sq);
	ShaderElement*					rimp_select_sh_dynamic		(dxRender_Visual	*pVisual, float cdist_sq, bool is_hud = false);
	RHIInputElementDesc*			getVB_Format				(int id, size_t* Count, bool	_alt=false);
	IRHIBuffer*			getVB						(int id, bool	_alt=false);
	IRHIBuffer*			getIB						(int id, bool	_alt=false);
	u32					getVB_Base					(int id, bool	_alt=false)	{ const auto& base = _alt ? xVBBase : nVBBase; return id >= 0 && id < int(base.size()) ? base[id] : 0; }
	u32					getIB_Base					(int id, bool	_alt=false)	{ const auto& base = _alt ? xIBBase : nIBBase; return id >= 0 && id < int(base.size()) ? base[id] : 0; }
	void ResolveMeshBufferBases(u32 VertexBufferID, u32 IndexBufferID, u32& VertexBase, u32& IndexBase, bool Alternative = false)
	{
		VertexBase += getVB_Base(VertexBufferID, Alternative);
		IndexBase += getIB_Base(IndexBufferID, Alternative);
	}
#if defined(IXRAY_UNIT_TEST)
	bool ValidateMeshBufferBasesForTest() override;
#endif
	FSlideWindowItem*				getSWI						(int id);
	IRender_Portal*					getPortal					(int id);
	IRender_Sector*					getSectorActive				();
	IRenderVisual*					model_CreatePE				(const char* name);
	IRender_Sector*					detectSector				(const Fvector& P, Fvector& D);
	IRender_Sector*					detectLastSector			(const Fvector& P);
	int								translateSector				(IRender_Sector* pSector);

	virtual SurfaceParams getSurface(const char* nameTexture) override;

	// HW-occlusion culling
	IC u32							occq_begin					(u32&	ID		)	{ return HWOCC.occq_begin	(ID);	}
	IC void							occq_end					(u32&	ID		)	{ HWOCC.occq_end	(ID);			}
	IC R_occlusion::occq_result		occq_get					(u32&	ID		)	{ return HWOCC.occq_get		(ID);	}

	Fvector avg_lit_color, avg_lit_dir;

	ICF void						apply_object				(IRenderable*	O)
	{
		// Editors do not track lighting per object (no CROS_impl): one hemi for the whole scene
		if (Device.IsEditorMode())
		{
			EditorApplyHemi			();
			return;
		}

		if (LightingModeIsStaticRender())
		{
			RCache.set_c("L_dynamic_props", 0, 0, 0, 0);
			RCache.set_ca("m_plmap_clamp", 0, 0, 0, 0, 1);
			if (!O || !O->renderable_ROS())
				return;
			CROS_impl& light_state = *static_cast<CROS_impl*>(O->renderable_ROS());
			light_state.update_smooth(O);
			const float sun = 0.5f * light_state.get_sun();
			RCache.set_c("L_dynamic_props", sun, sun, sun, 0.5f * light_state.get_hemi());
			if (L_Projector && light_state.shadow_recv_frame == Device.dwFrame && O->renderable_ShadowReceive())
				L_Projector->setup(light_state.shadow_recv_slot);
			return;
		}
		if (O == nullptr || O->renderable_ROS() == nullptr)
			return;
		CROS_impl& LT				= *((CROS_impl*)O->renderable_ROS());
		LT.update_smooth			(O)								;
		o_hemi						= 0.75f*LT.get_hemi			()	;
		//o_hemi						= 0.5f*LT.get_hemi			()	;
		o_sun						= 0.75f*LT.get_sun			()	;
		CopyMemory(o_hemi_cube, LT.get_hemi_cube(), CROS_impl::NUM_FACES*sizeof(float));

		avg_lit_color = LT.get_avg_color();
		avg_lit_dir = LT.get_avg_dir();
	}
	IC void							EditorApplyHemi				()
	{
		o_hemi						= 0.75f*EditorHemi;
		o_sun						= 0.75f;
		for (float& Face : o_hemi_cube)
		{
			Face					= EditorHemi;
		}

		avg_lit_color = avg_lit_dir = { 0,0,0 };
	}
	IC void							apply_lmaterial				()
	{
		ref_constant constant = RCache.get_c(c_sbase);
		RCache.hemi.set_lit_color(avg_lit_color, avg_lit_dir);
		avg_lit_color = avg_lit_dir = { 0,0,0 };

		RHIShaderConstant* C = constant ? &*constant : nullptr;		// get sampler
		if (0 == C) return;
		VERIFY(RC_dest_sampler == C->destination);
		VERIFY(RC_dx10texture == C->type);
		CTexture* T = RCache.get_ActiveTexture(u32(C->samp.index));

		// Some material passes can leave an optional sampler unbound while a
		// camera transition is rebuilding render state. A missing texture
		// must not crash the whole renderer; use a neutral material instead.
		float mtl = T ? T->m_material : 0.5f;

#ifdef	DEBUG_DRAW
		if (ps_r2_ls_flags.test(R2FLAG_GLOBALMATERIAL))	
		{
			mtl = ps_r2_gmaterial;
		}
#endif

		mtl += 0.50f;
		mtl *= 0.25f;

		if (!o.dx11_use_legacy_light)
		{
			mtl = mtl - std::floor(mtl);

			//mtl = (((17.77777778f * mtl - 32.0f) * mtl + 20.22222222f) * mtl - 6.0f) * mtl + 1.0f;
			mtl = std::max(1.0f - 4.0f * mtl, (mtl - 0.25f) / 0.75f);

			mtl = mtl * mtl * (3.0f - 2.0f * mtl);
		}

		RCache.hemi.set_material (o_hemi,o_sun,0, mtl);
		RCache.hemi.set_pos_faces(o_hemi_cube[CROS_impl::CUBE_FACE_POS_X],
			o_hemi_cube[CROS_impl::CUBE_FACE_POS_Y],
			o_hemi_cube[CROS_impl::CUBE_FACE_POS_Z]);
		RCache.hemi.set_neg_faces	(o_hemi_cube[CROS_impl::CUBE_FACE_NEG_X],
			o_hemi_cube[CROS_impl::CUBE_FACE_NEG_Y],
			o_hemi_cube[CROS_impl::CUBE_FACE_NEG_Z]);
	}

public:
	// feature level
	virtual GenerationLevel			get_generation			() override;

	virtual bool					is_sun_static			() override { return o.sunstatic;}
	virtual DWORD					get_dx_level			() override { return 0x000A0001; }

	virtual void					detail_trample_mark(float x, float y, float z, float radius, float weight, bool isActor = false) override
	{
		if (Details)
			Details->TrampleMark(x, y, z, radius, weight, isActor);
	}

	virtual void					detail_trample_mark_box(float x, float y, float z, float forward_x, float forward_z,
		float half_x, float half_z, float weight, float instant = 0.f) override
	{
		if (Details)
			Details->TrampleMarkBox(x, y, z, forward_x, forward_z, half_x, half_z, weight, instant);
	}

	virtual bool					detail_trample_enabled() const override
	{
		extern int ps_trample_enabled;
		return ps_trample_enabled != 0;
	}

	virtual float					detail_trample_draw_radius() const override
	{
		extern float ps_trample_draw_radius;
		return ps_trample_draw_radius;
	}

	// Detail Layers Editor tool (brush overlay + ImGui window)
	virtual void renderImGuiDebugWindow_DetailLayersEditor() override;
	void DetailLayers_RenderBrush3D();
	// Releases the lazily created brush render objects while the RHI/device is still
	// alive (called from destroy()). Never leave these statics to DLL detach - the
	// device is gone by then and their destructors crash on the imported DevicePtr.
	void DetailLayers_EditorDestroy();

	// Loading / Unloading
	virtual void create() override;
	virtual void destroy() override;
	virtual void reset_begin() override;
	virtual void reset_end() override;

	virtual void level_Load(IReader*) override;
	virtual void level_Unload() override;
	bool HasLevelScene() const override { return b_loaded; }

	IRender_interface* create_scene() override;
	bool resize_scene(u32 width, u32 height) override;
	void destroy_scene() override;
	void update_scene() override { OnFrame(); }
	IRHIShaderResourceView* get_scene_color() const override;
	IRHIShaderResourceView* get_scene_ui_color() const override;
	void set_scene_render_target() override;
	void set_scene_overlay_target() override;
	bool begin_scene_render() override;
	void end_scene_render() override;
	IRHIShaderResourceView* get_scene_texture(const char* name) const override;
	CRHIOutputState PreviousSceneOutput;
	Ivector2 PreviousSceneCoreSize = { 0, 0 };
	bool SceneRenderActive = false;
	shared_str scene_resource_name(const char* name) const override;
	STextureList* resolve_scene_textures(STextureList* textures);
	const char* scene_resource_prefix() const override { return SceneResourcePrefix.c_str(); }
	void set_fallback_sky(CEnvironment& env) override;
	bool IsSecondaryScene = false;
	xr_string SceneResourcePrefix;
	struct SSceneTextureList
	{
		ref_texture_list Source;
		ref_texture_list Resolved;
	};
	xr_hash_map<STextureList*, SSceneTextureList> SceneTextureLists;
	u32 SceneResizeRevision = 0;
	static CRender& Current();

	IRHISurface* load_texture(const char*	fname, u32& msize, bool bStaging = false) override;
	bool get_texture_metadata(const char* absolute_path, RHITextureMetadata* p_data) override;

	IRHISurface* texture_load(const char*	fname, u32& msize, bool bStaging = false);
	ERHI_FORMAT PeekTextureFormat(const char* Name);

	virtual HRESULT					shader_compile			(
		const char*							name,
		DWORD const*					pSrcData,
		UINT                            SrcDataLen,
		const char*                          pFunctionName,
		const char*                          pTarget,
		DWORD                           Flags,
		void*&							result) override;

	struct PuddleBase 
	{
		Fmatrix m_world = Fidentity;

		float m_height = EPS;
		float m_radius = EPS;
	};

	xr_vector<PuddleBase> m_levels_puddles;
	Frect m_puddles_level_bound;

	void							LoadPuddles();

	struct PlanarBase
	{
		Fmatrix m_world = Fidentity;

		float m_influence = EPS;
		float m_stiffness = 1.f;
		float m_radius = EPS;
	};

	xr_vector<PlanarBase> m_levels_planars;

	void							LoadPlanars();

	// Information
	virtual void Statistics(CGameFont* F) override;
	virtual const char* getShaderPath() override { return "d3d11\\";	}
	virtual ref_shader getShader(int id);
	virtual ref_shader getShaderShared(shared_str id);
	virtual IRender_Sector* getSector(int id) override;
	virtual IRenderVisual* getVisual(int id) override;
	virtual IRender_Sector* detectSector(const Fvector& P) override;
	virtual IRender_Target* getTarget() override;

	// Main 
	virtual void					flush						() override;
	virtual void					set_Object					(IRenderable*		O	) override;
	virtual void					add_Occluder				(Fbox2&	bb_screenspace	) override;			// mask screen region as oclluded
	virtual void					add_Visual					(IRenderVisual*	V, bool Ignore, bool Force = false) override;			// add visual leaf	(no culling performed at all)
	virtual void					add_Geometry				(IRenderVisual*	V	) override;			// add visual(s)	(all culling performed)

	// wallmarks
	virtual void					add_StaticWallmark			(ref_shader& S, const Fvector& P, float s, const CDB::TRI& T, Fvector* V, bool UseCameraDirection = false, float Simil = 0.02f, bool ReplaceSimilar = true);
	virtual void					add_StaticWallmark			(IWallMarkArray *pArray, const Fvector& P, float s, const CDB::TRI& T, Fvector* V, bool UseCameraDirection = false, float Simil = 0.02f, bool ReplaceSimilar = true) override;
	virtual void					add_OrientedStaticWallmark	(IWallMarkArray *pArray, const Fvector& P, float halfWidth, float halfLength, const Fvector& direction, const CDB::TRI& T, Fvector* V, float Simil = 0.02f, bool ReplaceSimilar = true, float LifeTime = 0.0f) override;
	virtual void					add_StaticWallmark			(const wm_shader& S, const Fvector& P, float s, const CDB::TRI& T, Fvector* V) override;
	virtual void					clear_static_wallmarks		() override;
	virtual StaticWallmarkHandle::WallmarkHandlePtr add_DynamicWallmark(const wm_shader& S, const Fvector& P, float w, float h, float r, const CDB::TRI& T, Fvector* V) override;
	virtual void					add_SkeletonWallmark		(intrusive_ptr<CSkeletonWallmark> wm);
	virtual void					add_SkeletonWallmark		(const Fmatrix* xf, CKinematics* obj, ref_shader& sh, const Fvector& start, const Fvector& dir, float size);
	virtual void					add_SkeletonWallmark		(const Fmatrix* xf, IKinematics* obj, IWallMarkArray *pArray, const Fvector& start, const Fvector& dir, float size) override;

	//
	virtual IBlender*				blender_create				(CLASS_ID cls);

	//
	virtual IRender_ObjectSpecific*	ros_create					(IRenderable*		parent) override;
	virtual void					ros_destroy					(IRender_ObjectSpecific* &) override;

	// Lighting
	virtual IRender_Light*			light_create				() override;
	virtual IRender_Glow*			glow_create					() override;

	// Models
	virtual IRenderVisual*			model_CreateParticles		(const char* name) override;
	particles_systems::library_interface* particle_library() override { return &PSLibrary; }
	void get_blender_names(xr_vector<shared_str>& names) override;
	bool GetShaderMetadata(const char* name, const char* baseTexture, SShaderMetadata& metadata) override;
	IParticleDefinition* find_particle_definition(const char* name) override;
	IParticleDefinition* create_particle_definition(IReader& reader) override;
	bool validate_particle_definition(IReader& reader) override;
	void destroy_particle_definition(IParticleDefinition*& definition) override;
	IRenderVisual* model_CreateParticleDefinition(IParticleDefinition* definition) override;
	float particle_source_rate(IRenderVisual* visual) const override;
	bool set_particle_source_rate(IRenderVisual* visual, float rate) override;
	virtual IRender_DetailModel*	model_CreateDM				(IReader* F);
	virtual IRenderVisual*			model_Create				(const char* name, IReader* data=0) override;
	virtual IRenderVisual*			model_CreateChild			(const char* name, IReader* data) override;
	virtual IRenderVisual*			model_Duplicate				(IRenderVisual*	V) override;
	virtual void					model_Delete				(IRenderVisual* &	V, bool bDiscard) override;
	virtual void					model_Delete_Deffered		(IRenderVisual* &	V) override;
	virtual void 					model_Delete				(IRender_DetailModel* & F);
	virtual void					models_Prefetch				() override;
	virtual void					models_Clear				(bool b_complete) override;
	void							model_Request				(const char* name, EModelRequestPriority Priority) override;
	EModelLoadState					model_GetState				(const char* name) override;
	void							models_WaitRequests			() override;
	void							models_GetLoaded			(xr_vector<shared_str>& Names) override;

	// Runtime terrain scene: one synthetic outdoor sector whose root is a
	// runtime-built terrain visual, for levels without compiled geometry.
	// Owned by CRender members (never registered in Visuals/ModelPool).
	virtual IRenderVisual*			CreateRuntimeTerrainScene	(const Fvector* positions, u32 vertCount, const u32* indices, u32 indexCount, float uvWorldScale, const char* textureName, IRenderRuntimeBufferAllocator* bufferAllocator = nullptr) override;
	virtual IRenderVisual*			CreateUvPreviewQuad		(IRenderRuntimeBufferAllocator* bufferAllocator, SRuntimeBufferSlice& vertexSlice, SRuntimeBufferSlice& indexSlice) override;
	virtual void					DestroyRuntimeTerrainScene	() override;
	virtual bool					HasRuntimeTerrainScene		() const override	{ return RuntimeTerrainVisual != nullptr; }
	virtual void					SetRuntimeTerrainBufferAllocator(IRenderRuntimeBufferAllocator* bufferAllocator) override { RuntimeTerrainBufferAllocator = bufferAllocator; }

	CSector*						RuntimeTerrainSector = nullptr;
	ISpatial_DB*					RuntimeTerrainSpatial = nullptr;
	Fvisual*						RuntimeTerrainVisual = nullptr;
	IRenderRuntimeBufferAllocator*	RuntimeTerrainBufferAllocator = nullptr;
	SRuntimeBufferSlice				RuntimeTerrainVertexSlice;
	SRuntimeBufferSlice				RuntimeTerrainIndexSlice;
	u32								RuntimeTerrainDrawCalls = 0;

	// Occlusion culling
	virtual bool					occ_visible					(vis_data&	V) override;
	virtual bool					occ_visible					(Fbox&		B) override;
	virtual bool					occ_visible					(sPoly&		P) override;

	// Main
	virtual void					Calculate					() override;
	virtual void					Render						() override;
	virtual void					RenderUI					(Fcolor* = nullptr) override;

	virtual void					Screenshot					(ScreenshotMode mode=SM_NORMAL, const char* name = 0) override;
	virtual void					Screenshot					(ScreenshotMode mode, CMemoryWriter& memory_writer) override;
	virtual void					ScreenshotAsyncBegin		() override;
	virtual void					ScreenshotAsyncEnd			(CMemoryWriter& memory_writer) override;
	virtual void		_BCL		OnFrame						() override;

	// Render mode
	virtual void					rmNear						() override;
	virtual void					rmFar						() override;
	virtual void					rmNormal					() override;

	// Constructor/destructor/loader
	CRender														();
	virtual ~CRender											() override;

	xr_string						getShaderParams				();
	xr_string						getShaderParamsDebug		();

	void							addShaderOption				(const char* name, const char* value = "");
	void							clearAllShaderOptions		();
	void							UpdateDefaultShaderOptions	();

	bool							NeedMotionVectors			() const;
	bool							MotionVectorsDisabled		() const;
	void							SyncMotionVectors			();
	void							SyncReflections				();

	size_t							ShaderOptionsCount			();

	virtual bool					InIndoor					() override { return pLastSector!=pOutdoorSector; };
	virtual size_t					SectorsCount				() override { return Sectors.size(); }

public:
	// Shaders created by this thread get the editor instancing variant. Per thread: objects load
	// on worker threads while the main thread creates instanced shaders, and a shared flag
	// compiled their regular shaders as instanced.
	void							SetEditorInstancing			(bool Value);
	bool							IsEditorInstancing			() const;

	void							Initialize					();
	void							ShutDown					();
	void							OnDeviceCreate				();
	void							OnDeviceDestroy				();

	void							model_Render				(IRenderVisual* V, const Fmatrix& Transform, int Priority, bool StrictB2F, float LOD);
	void							model_RenderSingle			(IRenderVisual* V, const Fmatrix& Transform, float LOD);

	void							EditorBeginOverlay			();
	void							EditorPresent				(IRHIRenderTargetView* Destination);
	Fcolor							EditorClearColor			= { 0.f, 0.f, 0.f, 1.f };
	bool							EditorIsLit					() const;

	CEditorHiZ						EditorHiZ;
	bool							EditorOcclusionCulling		= true;

	// Lighting window of the editors. The compilers bake hemi for the game; the editors use one value.
	float							EditorHemi					= 0.5f;
	bool							EditorDynamicLights			= true;
	bool							EditorLightShadows			= true;
	// render_forward is collecting; the deferred collection of this view is still current
	bool							EditorForwardPass			= false;
	bool							EditorDeferredCollected		= false;

	void							EditorRenderMain			(bool Deferred);
	void							EditorRenderSubspace		(CFrustum& Frustum);
	void							EditorCollect				(bool Deferred, bool Shadows);
	void							EditorSyncLights			();
	xr_vector<light*>				EditorLights;

private:
	void							EditorCreate				();
	void							EditorDestroy				();
	void							EditorRenderUnlit			();
	// Depth for the helpers drawn at the viewport size over the (possibly upscaled) scene
	IRHIDepthStencilView*			EditorOverlayDepth			();

	IBlender*						EditorUnlitBlender			= nullptr;
	ref_shader						EditorUnlitShader;
	IBlender*						EditorDepthUpscaleBlender	= nullptr;
	ref_shader						EditorDepthUpscaleShader;
	IBlender*						EditorZoneBlender			= nullptr;

private:
	ShaderExternalMap&				CurrentShaderOptions		();

protected:
	virtual void					ScreenshotImpl				(ScreenshotMode mode, const char* name, CMemoryWriter* memory_writer) override;

#if defined(IXRAY_UNIT_TEST)
	bool GetRuntimeGeometryLayoutForTest(IRenderVisual* visual, SRuntimeGeometryLayout& layout) override;
	bool ValidateMotionPoolLifetimeForTest() override { return ::ValidateMotionPoolLifetimeForTest(); }
	bool ValidateParticleStorageForTest() override { return ::ValidateParticleStorageForTest(); }
	bool ValidateShaderFallbackForTest() override;
	bool ValidateStaticLightSourceInvalidationForTest() override { return ::ValidateStaticLightSourceInvalidationForTest(); }
	bool ValidateStaticLightDeactivationForTest() override { return ::ValidateStaticLightDeactivationForTest(); }
	bool ValidateSamplerStatesForTest() override;
	bool ValidateStaticLightingForTest() override;
	bool ValidateSceneLightingForTest() override;
	bool GetDryGlassForTest(Fbox& box) const override;
	u32 StaticLightingFrameCount = 0;
#endif

private:
	FS_FileSet						m_file_set;
	void ReadVBChunk(xr_vector<IRHIBuffer*>& OutBuffer, xr_vector<VertexDeclarator>& DeclBuffer, u32 Count, IReaderBase& fs, xr_vector<u32>* OutBase = nullptr);
};

extern RENDER_API CRender PrimaryRender;
inline CRender& CRender::Current()
{
	CRender& scene = g_R4SceneContext != nullptr ? *g_R4SceneContext : ::Render != nullptr ? *static_cast<CRender*>(::Render) : PrimaryRender;
	if (scene.Models != nullptr)
		scene.Models->ActivateMotions();
	return scene;
}
// Legacy R4 call sites resolve the scene activated by their owning session.
#define RImplementation (CRender::Current())
