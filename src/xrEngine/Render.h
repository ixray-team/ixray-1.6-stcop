#pragma once

#include "../xrCore/Collision/Frustum.h"
#include "../xrCore/Collision/ISpatial.h"
#include "vis_common.h"

#include "WallmarkHandle.h"
#include "../Include/xrRender/ParticleDefinition.h"
#include "../Include/xrRender/particles_systems_library_interface.hpp"
#include "../xrCore/Kernel/xrAPI.h"
#include "../Include/xrRender/FactoryPtr.h"
#include "../xrRHI/RHI.h"
#include "FmeshRender.h"

class IUIShader;
typedef FactoryPtr<IUIShader> wm_shader;

// refs
class ENGINE_API	IRenderable;
//struct ENGINE_API	FSlideWindowItem;
//struct ENGINE_API GeomData;

//	Igor
class IRenderVisual;
class IKinematics;
class CGameFont;
class IRHIBuffer;
class IRHISurface;
class IRHIShaderResourceView;

struct SRuntimeBufferSlice
{
	IRHIBuffer* Buffer = nullptr;
	u32 Offset = u32(-1);
	bool IsIndex = false;
};

class IRenderRuntimeBufferAllocator
{
public:
	virtual SRuntimeBufferSlice Allocate(const void* data, u32 bytes, bool isIndex) = 0;
	virtual void Release(const SRuntimeBufferSlice& slice) = 0;
};
class CEnvironment;
struct RHITextureMetadata;

struct SShaderTextureMetadata
{
	xr_string ResourceName;
	xr_string TextureName;
	u32 SourceIndex = u32(-1);
};

struct SShaderMetadata
{
	xr_string Name;
	xr_string Description;
	xr_vector<SShaderTextureMetadata> Textures;
	xr_vector<shared_str> InputTextures;
	xr_vector<xr_string> Constants;
	xr_vector<xr_string> Matrices;
	u32 PassCount = 0;
	bool XmlBased = false;
	bool SupportsLightmaps = false;
	bool SupportsDetail = false;
	bool SupportsSteepParallax = false;
};

enum class EModelLoadState : u8
{
	NotRequested,
	Loading,
	Ready,
	Failed
};

enum class EModelRequestPriority : u8
{
	High,	 
	Normal,	 
	Low		 
};

#ifndef _EDITOR
extern const float fLightSmoothFactor;
#else
const float fLightSmoothFactor = 4.f;
#endif
struct LightBeamParams
{
	bool Enabled = false;
	float CoreSize = 0.2f;
	float BeamSize = 0.6f;
	float EdgeSoftness = 0.5f;
	float SpillLevel = 0.1f;
	float CoreGain = 1.5f;
	float RingLevel = 0.08f;
	float Intensity = 3.0f;
	float EdgeWarmth = 0.3f;
	float ReferenceDistance = 6.0f;
	float NearBoostMax = 2.5f;
};

//////////////////////////////////////////////////////////////////////////
// definition (Dynamic Light)
class ENGINE_API IRender_Light:
	public xr_resource,
	public ISpatialOwner
{
public:
	enum LT
	{
		DIRECT		= 0,
		POINT		= 1,
		SPOT		= 2,
		OMNIPART	= 3,
		REFLECTED	= 4,
	};
public:
	virtual void					set_type			(LT type)							= 0;
	virtual void					set_active			(bool)								= 0;
	virtual bool					get_active			()									= 0;
	virtual void					set_shadow			(bool)								= 0;
	virtual void					set_volumetric		(bool)								= 0;
	virtual void					set_volumetric_quality(float)							= 0;
	virtual void					set_volumetric_intensity(float)							= 0;
	virtual void					set_volumetric_distance(float)							= 0;
	virtual void					set_indirect		(bool)								{};
	virtual void					set_position		(const Fvector& P)					= 0;
	virtual void					set_rotation		(const Fvector& D, const Fvector& R)= 0;
	virtual void					set_cone			(float angle)						= 0;
	virtual void					set_range			(float R)							= 0;
	virtual void					set_virtual_size	(float R)							= 0;
	virtual void					set_texture			(const char* name)						= 0;
	virtual void					SetBeam				(const LightBeamParams& Params)		{}
	virtual void					set_color			(const Fcolor& C)					= 0;
	virtual void					set_color			(float r, float g, float b)			= 0;
	virtual void					set_hud_mode		(bool b)							= 0;
	virtual bool					get_hud_mode		()									= 0;
	virtual vis_data&				get_homdata			()									= 0;

	virtual void	set_occq_mode						(bool b)							= 0;
	virtual bool	get_occq_mode						()									= 0;

	virtual void	set_ignore_object					(CObject* O)						= 0;
	virtual CObject* get_ignore_object					()									= 0;

	virtual void	set_decor_object					(CObject* O, int index = 0)			= 0;
	virtual CObject* get_decor_object					(int index = 0)						= 0;

	virtual ~IRender_Light() override;
	virtual void					destroy(bool deffered = true)							= 0;
};

struct ENGINE_API resptrcode_light : public resptr_base<IRender_Light>
{
	void destroy()
	{ 
		if (p_) 
		{ 
			p_->destroy(); p_ = nullptr; 
		} 
	}
};
typedef	resptr_core<IRender_Light,resptrcode_light >	ref_light;

//////////////////////////////////////////////////////////////////////////
// definition (Dynamic Glow)
class	ENGINE_API		IRender_Glow	: public xr_resource									{
public:
	virtual void					set_active			(bool)								= 0;
	virtual bool					get_active			()									= 0;
	virtual void					set_position		(const Fvector& P)					= 0;
	virtual void					set_direction		(const Fvector& P)					= 0;
	virtual void					set_radius			(float R)							= 0;
	virtual void					set_texture			(const char* name)						= 0;
	virtual void					set_color			(const Fcolor& C)					= 0;
	virtual void					set_color			(float r, float g, float b)			= 0;
	virtual ~IRender_Glow() override;
};
struct ENGINE_API		resptrcode_glow	: public resptr_base<IRender_Glow>
{
	void				destroy			()					{ _set(nullptr);					}
};
typedef	resptr_core<IRender_Glow,resptrcode_glow >		ref_glow;

//////////////////////////////////////////////////////////////////////////
// definition (Per-object render-specific data)
class	ENGINE_API	IRender_ObjectSpecific		{
public:
	enum mode
	{
		TRACE_LIGHTS	= (1<<0),
		TRACE_SUN		= (1<<1),
		TRACE_HEMI		= (1<<2),
		TRACE_ALL		= (TRACE_LIGHTS|TRACE_SUN|TRACE_HEMI),
	};
public:
	virtual	void						force_mode			(u32 mode)							= 0;
	virtual float						get_luminocity		()									= 0;
	virtual float						get_luminocity_hemi	()									= 0;
	virtual float*						get_luminocity_hemi_cube		()									= 0;
	virtual void						update_smooth(IRenderable* O = 0) {};

	virtual ~IRender_ObjectSpecific()	{};
};

//////////////////////////////////////////////////////////////////////////
// definition (Portal)
class	ENGINE_API	IRender_Portal				{
public:
	virtual ~IRender_Portal()			{};
};

//////////////////////////////////////////////////////////////////////////
// definition (Sector)
class	ENGINE_API	IRender_Sector				{
public:
	virtual ~IRender_Sector()			{};
};

//////////////////////////////////////////////////////////////////////////
// definition (Target)
class	ENGINE_API	IRender_Target				{
public:
	virtual	void					set_blur			(float	f)							{};
	virtual	void					set_gray			(float	f)							{};
	virtual void					set_duality_h		(float	f)							{};
	virtual void					set_duality_v		(float	f)							{};
	virtual void					set_noise			(float	f)							{};
	virtual void					set_noise_scale		(float	f)							{};
	virtual void					set_noise_fps		(float	f)							{};
	virtual void					set_color_base		(u32	f)							{};
	virtual void					set_color_gray		(u32	f)							{};
	virtual void					set_color_add		(const Fvector	&f)					{};

	virtual u32						get_width			()									{ return 0;};
	virtual u32						get_height			()									{ return 0;};
	virtual u32						get_target_width	()									{ return 0;};
	virtual u32						get_target_height	()									{ return 0;};
	virtual u32						get_core_width		()									{ return 0;};
	virtual u32						get_core_height		()									{ return 0;};

	virtual void					set_cm_imfluence	(float	f)							{};
	virtual void					set_cm_interpolate	(float	f)							{};
	virtual void					set_cm_textures		(const shared_str &tex0, const shared_str &tex1) {};
	virtual ~IRender_Target()		{};
};

//////////////////////////////////////////////////////////////////////////
// definition (Renderer)
class	ENGINE_API	IRender_interface
{
public:
	enum GenerationLevel
	{
		GENERATION_R1				= 81,
		GENERATION_DX81				= 81,
		GENERATION_R2				= 90,
		GENERATION_DX90				= 90,
		GENERATION_forcedword		= u32(-1)
	};
	enum ScreenshotMode
	{
		SM_NORMAL					= 0,		// jpeg,	name ignored
		SM_FOR_CUBEMAP				= 1,		// tga,		name used as postfix
		SM_FOR_GAMESAVE				= 2,		// dds/dxt1,name used as full-path
		SM_FOR_LEVELMAP				= 3,		// tga,		name used as postfix (level_name)
		SM_FOR_MPSENDING			= 4,
		SM_forcedword				= u32(-1)
	};
	enum
	{
		PHASE_NORMAL = 0,	// E[0]
		PHASE_SMAP = 1,	// E[1]
		PHASE_REFLECT = 2,
	};
public:

	// data
	CFrustum						ViewBase;
	CFrustum*						View;
	u32								phase;
public:
	// feature level
	virtual	GenerationLevel			get_generation			()											= 0;

	virtual bool					is_sun_static			() { return false; };
	virtual DWORD					get_dx_level			() { return 0;};

	// Loading / Unloading
	virtual	void					create					()											{};
	virtual	void					destroy					()											{};
	virtual	void					reset_begin				()											{};
	virtual	void					reset_end				()											{};

	virtual	void					level_Load				(IReader*)									{};
	virtual void					level_Unload			()											{};
	virtual bool					HasLevelScene			() const									{ return true; }

	// Each scene owns its level hierarchy, frame targets and temporal history.
	// Sessions activate their scene around loading, simulation and rendering;
	// the device and immutable asset caches remain shared.
	virtual IRender_interface* create_scene() { return nullptr; }
	virtual bool resize_scene(u32 width, u32 height) { return false; }
	virtual void destroy_scene() {}
	virtual void update_scene() {}
	virtual IRHIShaderResourceView* get_scene_color() const { return nullptr; }
	virtual IRHIShaderResourceView* get_scene_ui_color() const { return nullptr; }
	virtual void set_scene_render_target() {}
	virtual void set_scene_overlay_target() {}
	virtual bool begin_scene_render() { return true; }
	virtual void end_scene_render() {}
	virtual IRHIShaderResourceView* get_scene_texture(const char* name) const { return nullptr; }
	virtual shared_str scene_resource_name(const char* name) const { return shared_str(name); }
	virtual const char* scene_resource_prefix() const { return ""; }
	virtual void set_fallback_sky(CEnvironment& env) { (void)env; }

	virtual bool					InIndoor				()											{ return false; }
	virtual size_t					SectorsCount			()											{ return size_t(0); }

	virtual HRESULT					shader_compile			(
		const char*							name,
		DWORD const*                    pSrcData,
		UINT                            SrcDataLen,
		const char*                          pFunctionName,
		const char*                          pTarget,
		DWORD                           Flags,
		void*&							result
	)																									{return S_OK;};

	// Information
	virtual	void					Statistics				(CGameFont* F	)							{};

	virtual const char*					getShaderPath			()											{return 0;};
	virtual IRender_Sector*			getSector				(int id)									{return 0;};
	virtual IRenderVisual*			getVisual				(int id)									{return 0;};
	virtual IRender_Sector*			detectSector			(const Fvector& P)							{return 0;};
	virtual IRender_Sector*			getSectorActive			()											{return 0;};
	virtual IRender_Target*			getTarget				()											{return 0;};

	struct SurfaceParams
	{
		float w = 0.0f;
		float h = 0.0f;
		void* Surface = nullptr;
	};

	virtual SurfaceParams			getSurface(const char* nameTexture) { R_ASSERT(!"Method is not overridden"); return SurfaceParams(); };

	// Main 
	IC		void					set_Frustum				(CFrustum*	O	)							{ VERIFY(O);	View = O;			}
	virtual void					set_Transform			(Fmatrix&	M	)							{};
	virtual void					set_LocalTransform		(Fmatrix&	M	)							{};
	virtual void					set_UI					(bool 		V	)							= 0;
	virtual void					set_HUD					(bool 		V	)							{};
	virtual bool					get_HUD					()											{ return false; }
	virtual void					set_Invisible			(bool 		V	)							{}
	virtual void					flush					()											{};
	virtual void					set_Object				(IRenderable*		O	)					{}
	virtual	void					add_Occluder			(Fbox2&	bb_screenspace	)					{}	// mask screen region as oclluded (-1..1, -1..1)
	virtual void					add_Visual				(IRenderVisual*	V, bool IgnoreOptimize = false, bool Force = false)	{}	// add visual leaf	(no culling performed at all)
	virtual void					add_Geometry			(IRenderVisual*	V	)					{}	// add visual(s)	(all culling performed)
	virtual void					add_StaticWallmark		(const wm_shader& S, const Fvector& P, float s, const CDB::TRI& T, Fvector* V) {}

	//	Prefer this function when possible
	virtual void					add_StaticWallmark		(IWallMarkArray *pArray, const Fvector& P, float s, const CDB::TRI& T, Fvector* V, bool UseCameraDirection = false, float Simil = 0.02f, bool ReplaceSimilar = true) {}
	// Rectangular mark: halfWidth across direction and halfLength along it. LifeTime in seconds, 0 is r__wallmark_ttl.
	virtual void					add_OrientedStaticWallmark	(IWallMarkArray *pArray, const Fvector& P, float halfWidth, float halfLength, const Fvector& direction, const CDB::TRI& T, Fvector* V, float Simil = 0.02f, bool ReplaceSimilar = true, float LifeTime = 0.0f) {}
	virtual void					clear_static_wallmarks	() {}

	virtual StaticWallmarkHandle::WallmarkHandlePtr add_DynamicWallmark		(const wm_shader& S, const Fvector& P, float w, float h, float r, const CDB::TRI& T, Fvector* V) = 0;

	//	Prefer this function when possible
	virtual void					add_SkeletonWallmark	(const Fmatrix* xf, IKinematics* obj, IWallMarkArray *pArray, const Fvector& start, const Fvector& dir, float size) {};

	virtual IRender_ObjectSpecific*	ros_create				(IRenderable* parent)						{ return 0; };
	virtual void					ros_destroy				(IRender_ObjectSpecific* &)					{};

	// Lighting/glowing
	virtual IRender_Light*			light_create			()											{ return 0; };
	virtual void					light_destroy			(IRender_Light* p_)							{ };
	virtual IRender_Glow*			glow_create				()											{ return 0; };
	virtual void					glow_destroy			(IRender_Glow* p_)							{ };

	// Models
	virtual IRenderVisual*			model_CreateParticles	(const char* name)								{return nullptr;}
	virtual particles_systems::library_interface* particle_library() { return nullptr; }
	virtual void get_blender_names(xr_vector<shared_str>& names) { (void)names; }
	virtual bool GetShaderMetadata(const char* name, const char* baseTexture, SShaderMetadata& metadata) { return false; }
	virtual IParticleDefinition* find_particle_definition(const char* name) { return nullptr; }
	virtual IParticleDefinition* create_particle_definition(IReader& reader) { return nullptr; }
	virtual bool validate_particle_definition(IReader& reader) { return false; }
	virtual void destroy_particle_definition(IParticleDefinition*& definition) { xr_delete(definition); }
	virtual IRenderVisual* model_CreateParticleDefinition(IParticleDefinition* definition) { return nullptr; }
	virtual float particle_source_rate(IRenderVisual* visual) const { return 1.f; }
	virtual bool set_particle_source_rate(IRenderVisual* visual, float rate) { return false; }
	virtual IRenderVisual*			model_Create			(const char* name, IReader*	data=nullptr)				{return nullptr;}
	virtual IRenderVisual*			model_CreateChild		(const char* name, IReader*	data)				{return nullptr;}
	virtual IRenderVisual*			model_Duplicate			(IRenderVisual*	V)							{return nullptr;}
	virtual void					model_Delete			(IRenderVisual* &	V, bool bDiscard=false)	{}
	virtual void					model_Delete_Deffered	(IRenderVisual* &	V)						{}
	virtual void					models_Prefetch			()											{}
	virtual void					models_Clear			(bool b_complete)							{}
	virtual void					model_Request			(const char* name, EModelRequestPriority Priority = EModelRequestPriority::Normal)	{}
	virtual EModelLoadState			model_GetState			(const char* name)							{return EModelLoadState::Ready;}
	virtual void					models_WaitRequests		()											{}
	virtual void					models_GetLoaded		(xr_vector<shared_str>& Names)				{}

	virtual IRenderVisual* CreateRuntimeTerrainScene(const Fvector* positions, u32 vertCount, const u32* indices, u32 indexCount, float uvWorldScale, const char* textureName, IRenderRuntimeBufferAllocator* bufferAllocator = nullptr) { return nullptr; }
	virtual IRenderVisual* CreateUvPreviewQuad(IRenderRuntimeBufferAllocator* bufferAllocator, SRuntimeBufferSlice& vertexSlice, SRuntimeBufferSlice& indexSlice) { return nullptr; }
	virtual void DestroyRuntimeTerrainScene() {}
	virtual bool HasRuntimeTerrainScene() const { return false; }
	virtual void SetRuntimeTerrainBufferAllocator(IRenderRuntimeBufferAllocator* bufferAllocator) { (void)bufferAllocator; }
	virtual void set_wireframe_mode(u32 mode, u16 objectId) { (void)mode; (void)objectId; }
	static constexpr u16 RenderWireframeAll = u16(-1);
	static constexpr u16 RenderWireframeTerrain = u16(-2);
	static constexpr u16 RenderWireframeStatic = u16(-3);

	// Occlusion culling
	virtual bool					occ_visible				(vis_data&	V)								{return false;};
	virtual bool					occ_visible				(Fbox&		B)								{return false;};
	virtual bool					occ_visible				(sPoly&		P)								{return false;};
	virtual CDB::MODEL* GetHOMModel() { return nullptr; }
	virtual xr_vector<u32>* GetHOMInvaltids() { return nullptr; }
	// Main
	virtual void					Calculate				()											= 0;
	virtual void					Render					()											= 0;
	virtual void					RenderUI				(Fcolor* = nullptr)							= 0;
	
	virtual void					Screenshot				(ScreenshotMode mode=SM_NORMAL, const char* name = 0) {};
	virtual	void					Screenshot				(ScreenshotMode mode, CMemoryWriter& memory_writer) {};
	virtual void					ScreenshotAsyncBegin	() {};
	virtual void					ScreenshotAsyncEnd		(CMemoryWriter& memory_writer) {};

	// Render mode
	virtual void					rmNear					()											{};
	virtual void					rmFar					()											{};
	virtual void					rmNormal				()											{};
	virtual u32						memory_usage			()											{ return 0;};

	virtual IRHISurface* load_texture(const char* fname, u32& msize, bool bStaging=false)=0;
	virtual bool get_texture_metadata(const char* fname, RHITextureMetadata* p_data) = 0;

	virtual void renderImGuiDebugWindow_SVGStorage() {}
	virtual void renderImGuiDebugWindow_DetailLayersEditor() {}
	
	// Grass trample: stamp a mark into the detail trample grid.
	// radius is the object's physical radius, weight is 0..1+ intensity multiplier.
	virtual void detail_trample_mark(float x, float y, float z, float radius, float weight, bool isActor = false)
	{
		(void)x; (void)y; (void)z; (void)radius; (void)weight; (void)isActor;
	}

	// Grass trample: stamp an oriented box footprint (XZ) into the detail trample
	// grid. forward_x/forward_z is the normalized heading; half_x is the extent
	// across it, half_z along it. weight is 0..1+ intensity multiplier.
	// instant blends the visible press immediately: 0 = normal animation,
	// 1 = the grass is already pressed in the frame the mark is applied.
	virtual void detail_trample_mark_box(float x, float y, float z, float forward_x, float forward_z,
		float half_x, float half_z, float weight, float instant = 0.f)
	{
		(void)x; (void)y; (void)z; (void)forward_x; (void)forward_z;
		(void)half_x; (void)half_z; (void)weight; (void)instant;
	}

	virtual bool detail_trample_enabled() const { return false; }

	virtual float detail_trample_draw_radius() const { return 60.f; }

#if defined(IXRAY_UNIT_TEST)
	struct SRuntimeGeometryLayout
	{
		u32 VertexBase = 0;
		u32 VertexCount = 0;
		u32 VertexStride = 0;
		u32 VertexOffset = 0;
		u32 IndexBase = 0;
		u32 IndexCount = 0;
		u32 IndexOffset = 0;
	};
	virtual bool GetRuntimeGeometryLayoutForTest(IRenderVisual* visual, SRuntimeGeometryLayout& layout) { return false; }
	virtual bool ValidateMotionPoolLifetimeForTest() { return false; }
	virtual bool ValidateParticleStorageForTest() { return false; }
	virtual bool ValidateShaderFallbackForTest() { return false; }
	virtual bool ValidateMeshBufferBasesForTest() { return false; }
	virtual bool ValidateStaticLightSourceInvalidationForTest() { return false; }
	virtual bool ValidateStaticLightDeactivationForTest() { return false; }
	virtual bool ValidateSamplerStatesForTest() { return false; }
	virtual bool ValidateStaticLightingForTest() { return true; }
	virtual bool ValidateSceneLightingForTest() { return true; }
	virtual bool GetDryGlassForTest(Fbox& box) const { return false; }
#endif

	// Constructor/destructor
	virtual ~IRender_interface() = default;
protected:
	virtual	void					ScreenshotImpl			(ScreenshotMode mode, const char* name, CMemoryWriter* memory_writer) {};
};

//extern ENGINE_API	IRender_interface*	Render;
