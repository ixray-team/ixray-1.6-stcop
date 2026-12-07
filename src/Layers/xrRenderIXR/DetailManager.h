// DetailManager.h: interface for the CDetailManager class.
//
//////////////////////////////////////////////////////////////////////
#pragma once

#include <atomic>
#include "../../xrCore/xrPool.h"
#include "DetailFormat.h"
#include "DetailModel.h"
#include "GrassTables.h"
#include "GrassWind.h"
#include "RenderAPI.h"

class CCustomObject;
typedef u32	ObjClassID;

typedef xr_list<CCustomObject*> 		ObjectList;
typedef ObjectList::iterator 			ObjectIt;
typedef xr_map<ObjClassID,ObjectList> 	ObjectMap;
typedef ObjectMap::iterator 			ObjectPairIt;

constexpr int		dm_obj_in_slot = 4;
constexpr int		dm_slide_window_count = 4;
constexpr int		dm_cache_count = 16;
constexpr float		dm_slot_size = DETAIL_SLOT_SIZE;

extern RENDER_API u32		dm_size;
extern RENDER_API u32 		dm_slide_window_line;
extern RENDER_API u32		dm_cache_line;
extern RENDER_API u32		dm_cache_size;
extern RENDER_API float	dm_fade;
extern RENDER_API u32		dm_current_size;
extern RENDER_API u32 		dm_current_slide_window_line;
extern RENDER_API u32		dm_current_cache_line;
extern RENDER_API u32		dm_current_cache_size;
extern RENDER_API float	dm_current_fade;
extern RENDER_API float	ps_current_detail_density;

RENDER_API void bwdithermap(int levels, int magic[16][16]);
// The dm_current_* sizes of r_grass_distance
void SetDetailRadius(int Radius);

class CFrustum;

class RENDER_API CDetailManager
{
public:
	poolSS<CDetail::SlotItem, 4096> items_pool;

	struct SlotPart
	{
		u32 id; // ID модельки
		xr_vector<CDetail::SlotItem*> items[3]; // список кустиков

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
		vis_data vis;
		DetailSlot* DS;
		SlotPart G[dm_obj_in_slot];

		ICF Slot() : empty(1), type(stReady), DS(nullptr) { vis.clear(); }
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
	// The flutter's wave of each swaying variant, this frame's and the frame before's: xyz cycles a metre, w the phase in cycles
	Fvector4 SwayWaves[2] = {}, SwayWavesOld[2] = {};
	// How fast the global wind (Wind.Weather) moves towards the frame's target, m/s a second
	Fvector2 WindPace = {};
	bool IsWindFollowed = false;
	float m_global_time_old;
	u32 m_frame_render;
	Fvector4 wave_dir1, wave_dir2, wave_dir1_old, wave_dir2_old;

	int dither[16][16];

	IReader* dtFS = nullptr;
	DetailHeader dtH;
	DetailSlot* dtSlots = nullptr;		// note: pointer into VFS
	// The slots the level's nature field is written into: the file's own are mapped read-only
	xr_vector<DetailSlot> OwnSlots;
	bool TakeSlots();
	void LoadField();
	void Repaint(float MinX, float MinZ, float MaxX, float MaxZ);
	// The level's field as the GPU grows the grass from: the game's, once the sectors are loaded
	GrassTables Tables;
	GrassWind Wind; // with the tables, from the collision
	void LoadTables();
	DetailSlot DS_empty;

	// The editor's task lists the slots for the frames to come and hands its lists over to the next frame
	xr_atomic_bool ListsReady = false;
	int render_key = 1, calc_key = 0;
	using DetailIt = xr_vector<CDetail*>::iterator;
	xr_vector<CDetail*> objects;
	CDB::COLLIDER xrc;

    xr_vector<xr_vector<SlideSlot>> slide_window;
    xr_vector<xr_vector<Slot*>>		cache;
    xr_vector<Slot*>				unpacked_slots;
    xr_vector<Slot>					cache_pool;
	xr_vector<u32>					SlideOrder; // the slide window's cells, nearest to the eye first

	int								cache_cx;
	int								cache_cz;

	// Unpacks again the cache's slots within radius of center. Runs on the details task's thread only (cache_Update):
	// UnpackSlot and the items pool belong to it, and a rebuild from another thread corrupted the pool
	void							RebuildSlotsAround(const Fvector& center, float radius);
	// Asks the details task for RebuildSlotsAround on its next run
	void							RequestRebuildAround(const Fvector& center, float radius);

	// The request RequestRebuildAround publishes for the details task: the fields are written before the release-store of
	// the flag and read after its acquire-load, so the plain members never race
	std::atomic<bool>				m_brush_rebuild_around{ false };
	Fvector							m_brush_rebuild_center{ 0.f, 0.f, 0.f };
	float							m_brush_rebuild_radius = 0.f;
	// The request is a repaint: slots that held nothing are unpacked too
	bool							m_brush_rebuild_empty = false;

	// Recompute the slide window visibility on the next cache_Update even if the camera
	// stays in the same slot (editor edits that make slots empty or non-empty).
	std::atomic<bool>				m_slide_window_dirty{ false };
	void							RequestSlideWindowUpdate() { m_slide_window_dirty.store(true, std::memory_order_release); }

	// Editor snap geometry (Level Editor overrides these; the game has no snap objects).
	virtual ObjectList* 			GetSnapList		() { return nullptr; }
	// World-space triangles (three vertices each) of the snap objects intersecting Box.
	virtual void					PickSnapTriangles	(const Fbox& Box, xr_vector<Fvector>& Verts) {}

	// Deferred rebuild: setting changes set a flag; Prepare applies it once per frame
	// so a series of changes rebuilds all slots a single time.
	void RequestCacheRebuild();
	bool ConsumeCacheRebuildRequest();

	void							hw_Load			();
	void							hw_Unload		();
	// Batch: the depth target of a shadow view, for the scene to draw the grass culled on the GPU
	bool							Prepare			();
	u32								PreparedFrame = u32(-1);
	bool							IsPrepared = false;
	float							Reach = 0.0f; // where the frame's grass ends
	Fvector							ListEye = { 0.0f, 0.0f, 0.0f }; // the eye the last lists were made for
	Fvector							ListLook = { 0.0f, 0.0f, 1.0f };
	void							hw_Render		(GfxCmdList& Cmd, Fmatrix* CullXform = nullptr, const struct GpuDepthDraw* Batch = nullptr);

	xr_vector<u32>					StoreKeyBins; // the frame's draw of every key, GpuScene::GrassField::KeyBins
	// The keys the tables' cells within the frame's reach grow: every view of a frame draws the same bins. Made again when
	// the square of cells or the tables change; the frame's first view applies the field's edits
	xr_vector<u8>					FieldKeys;
	u32								FieldFrame = u32(-1);
	s32								FieldSquare[4] = {};
	u32								FieldEdits = 0;

	void							hw_Render_dump	(GfxCmdList& Cmd, const Fvector4 &wave, const Fvector4 &wind, const Fvector4& wave_old, const Fvector4& wind_old, u32 var_id, u32 lod_id, const CFrustum* CullFrustum = nullptr);
	bool							hw_Render_batch	(GfxCmdList& Cmd, u32 lod_id, const CFrustum& CullFrustum, const struct GpuDepthDraw& Batch, const Fvector4 (&Waves)[2][4]);

	// get unpacked slot
	DetailSlot&						QueryDB			(int sx, int sz);
	// Whether the level has grass within Radius of Centre, by its slots alone: nothing of the cache is read
	bool							HasGrassNear	(const Fvector& Centre, float Radius) const;
    
	void							cache_ReInitialize();
	void							cache_Update	(const Fvector& view);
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
	void							Render			(GfxCmdList& Cmd);

	void							cache_Alloc();
	void							cache_Free();

	virtual ~CDetailManager() {};
};