// DetailManager.h: interface for the CDetailManager class.
//
//////////////////////////////////////////////////////////////////////
#pragma once

#include "../../xrCore/xrPool.h"
#include "DetailFormat.h"
#include "DetailModel.h"

#ifdef _EDITOR
//.	#include	"ESceneClassList.h"
	constexpr int	dm_max_decompress	= 14;
	class CCustomObject;
	typedef u32	ObjClassID;

    typedef xr_list<CCustomObject*> 		ObjectList;
    typedef ObjectList::iterator 			ObjectIt;
    typedef xr_map<ObjClassID,ObjectList> 	ObjectMap;
    typedef ObjectMap::iterator 			ObjectPairIt;

#else
	constexpr int	dm_max_decompress	= 7;
#endif

constexpr int		dm_obj_in_slot = 4;
constexpr int		dm_slide_window_count = 4;
constexpr int		dm_cache_count = 16;
constexpr float		dm_slot_size = DETAIL_SLOT_SIZE;

extern u32		dm_size;
extern u32 		dm_slide_window_line;
extern u32		dm_cache_line;
extern u32		dm_cache_size;
extern float	dm_fade;
extern u32		dm_current_size;
extern u32 		dm_current_slide_window_line;
extern u32		dm_current_cache_line;
extern u32		dm_current_cache_size;
extern float	dm_current_fade;
extern float	ps_current_detail_density;

class light;

class CDetailManager
{
public:
#ifdef USE_DX11
	struct FogView
	{
		Fvector Camera{};
		float Distance = 0.f;

		bool Contains(const Fvector& Position) const { return Camera.distance_to_sqr(Position) < _sqr(Distance); }
		float FarthestDistanceSquared(const Fbox& Box) const;
		EFC_Visible Classify(const Fbox& Box) const;
	};
#endif

#if RENDER != R_R4 || defined(_EDITOR)
	poolSS<CDetail::SlotItem, 4096> items_pool;
#endif

	struct SlotPart
	{
		u32 id; // ID модельки
#if RENDER == R_R4 && !defined(_EDITOR)
		xr_vector<CDetail::SlotItem> items[3];
		CDetail::BatchBounds Bounds;
#else
		xr_vector<CDetail::SlotItem*> items[3]; // список кустиков
#endif

		ICF SlotPart() : id(DetailSlot::ID_Empty){}
	};
	enum SlotType
	{
		stReady = 0, // Ready to use
		stPending, // Pending for unpacking
		stFORCEDWORD = 0xffffffff
	};
	struct Slot
	{
		struct
		{
			u32 empty :1;
			u32 type :1;
		};
		DetailSlot* DS;
		vis_data vis;
		SlotPart G[dm_obj_in_slot];

		ICF Slot() : empty(1), type(stReady), DS(nullptr){ vis.clear(); }
	};
    struct SlideSlot
	{
		u32 empty;
    	vis_data vis;
        Slot** slots[dm_cache_count];
		ICF SlideSlot() : empty(1) { vis.clear(); }
    };
	// swing values
	struct SSwingValue
	{
		float rot1;
		float rot2;
		float amp1;
		float amp2;
		float speed;
		ICF void lerp(const SSwingValue& A, const SSwingValue& B, float f)
		{
			float fi = 1.f - f;
			amp1 = fi * A.amp1 + f * B.amp1;
			amp2 = fi * A.amp2 + f * B.amp2;
			rot1 = fi * A.rot1 + f * B.rot1;
			rot2 = fi * A.rot2 + f * B.rot2;
			speed = fi * A.speed + f * B.speed;
		}
	} swing_desc[2], swing_current;
	float m_time_rot_1 = 0.f;
	float m_time_rot_2 = 0.f;
	float m_time_pos = 0.f, m_time_pos_old = 0.f;
	float m_global_time_old;
	u32 m_frame_render;
	Fvector4 wave_dir1, wave_dir2, wave_dir1_old, wave_dir2_old;

	int dither[16][16];

	IReader* dtFS = nullptr;
	DetailHeader dtH;
	DetailSlot* dtSlots = nullptr;		// note: pointer into VFS
	DetailSlot DS_empty;

	xr_atomic_bool task_finished = true;
	int render_key = 1, calc_key = 0;
#ifndef _EDITOR    
	xr_vector<CDetail> objects;
	CDB::COLLIDER xrc;
#else
	using DetailIt = xr_vector<CDetail*>::iterator;
	xr_vector<CDetail*> objects;
#endif

    xr_vector<xr_vector<SlideSlot>> slide_window;
    xr_vector<xr_vector<Slot*>>		cache;
    xr_vector<Slot*>				unpacked_slots;
    xr_vector<Slot>					cache_pool;

	int								cache_cx;
	int								cache_cz;

#ifdef _EDITOR
	virtual ObjectList* 			GetSnapList		()=0;
#endif

	void							hw_Load			();
	void							hw_Unload		();
#ifdef USE_DX11
	void							hw_Render		(light* L = nullptr, const CFrustum* ShadowView = nullptr);
	xr_map<u32, std::pair<IRHIBuffer*, IRHIShaderResourceView*>> DetailInstanceBuffers;
	void							hw_Render_dump	(const Fvector4 &wave, const Fvector4 &wind, const Fvector4& wave_old, const Fvector4& wind_old, u32 var_id, u32 lod_id, light* L, const CFrustum* ShadowView, const FogView* Fog);
#else //USE_DX11
	void							hw_Render		(light* L = nullptr);
	ref_geom						hw_Geom;
	IRHIBuffer*						hw_VB;
	IRHIBuffer*						hw_IB;
	ref_constant					hwc_consts;
	ref_constant					hwc_wave;
	ref_constant					hwc_wind;
	ref_constant					hwc_array;
	ref_constant					hwc_s_consts;
	ref_constant					hwc_s_xform;
	ref_constant					hwc_s_array;
	u32								hw_BatchSize;
	template<typename T, bool light_phase = false>
	void							hw_Render_dump	(ref_constant array, u32 var_id, u32 lod_id, light*L=NULL);
#endif

	// get unpacked slot
	DetailSlot&						QueryDB			(int sx, int sz);
    
	void							cache_ReInitialize();
	void							cache_Update	(const Fvector& view, bool FastDetails);
	void							UnpackSlot		(int gx, int gz, Slot* D);
	void							UnpackSlotItems	(Slot* D);

    // cache grid to world
	ICF int							cg2w_X			(int x)			const { return cache_cx-dm_size+x;					}
	ICF int							cg2w_Z			(int z)			const { return cache_cz-dm_size+(dm_cache_line-1-z);	}
    // world to cache grid 
	ICF int							w2cg_X			(int x)			const { return x-cache_cx+dm_size;					}
	ICF int							w2cg_Z			(int z)			const { return cache_cz-dm_size+(dm_cache_line-1-z);	}

	void							Load			();
	void							Unload			();
	void							Render			();
	bool PrepareRender();
	void RenderPrepared();

	void							cache_Alloc();
	void							cache_Free();

	virtual ~CDetailManager();

#if RENDER == R_R4 && !defined(_EDITOR)
	CDetailManager();
	bool HasPreparedBuffers() const { return FastDetailsReady[render_key]; }
	FogView GetFogView() const;
	bool NeedsFogRecheck(const FogView& Fog) const;
#endif

private:
	void WaitForUpdate();
	void UpdateDetails(const Fvector& Camera, const CFrustum& View, bool FastDetails, float SsaDiscard);
#if RENDER == R_R4 && !defined(_EDITOR)
	class UpdateWorker;
	std::unique_ptr<UpdateWorker> Worker;
	bool FastDetailsReady[2]{};
	FogView PreparedFog[2];
	struct VisibleBatch
	{
		u32 Index;
		bool FilterFog;
	};
	xr_vector<VisibleBatch> VisibleBatches;
	float DetailScaleMin = 1.0f;
	float DetailScaleMax = 1.0f;
#endif
};
