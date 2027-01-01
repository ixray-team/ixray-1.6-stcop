#pragma once

#include "IInputReceiver.h"
#include "GameFont.h"
#include "xr_object_list.h"
#include "../xrCore/Collision/xr_area.h"
#include "IGame_Patrol.h"
#include "LevelResources.h"
#include "LevelServices.h"
#include "../xrSound/Sound.h"

// refs
class ENGINE_API CCameraManager;
class ENGINE_API CCursor;
class ENGINE_API CCustomHUD;
class CParticlesObject;
class XRCORE_API ISpatial;
class ISpatial_DB;
class CUISequencer;
class CAI_Space;
class CEnvironment;
class CScriptEngine;
class IPHWorld;
class IGame_CustomUI;
namespace Feel { class ENGINE_API Sound; }

class ENGINE_API CServerInfo
{
private:
	struct SItem_ServerInfo
	{
		string128	name;
		u32			color;
	};
	enum { max_item = 15 };
	FixedVector<SItem_ServerInfo,max_item>	data;

public:
	u32		Size()			{ return data.size(); }
	void	ResetData()		{ data.clear(); }

	void	AddItem( const char* name_,		const char* value_, u32 color_ = RGB(255,255,255) );
	void	AddItem( shared_str& name_,	const char* value_, u32 color_ = RGB(255,255,255) );

	IC SItem_ServerInfo&	operator[] ( u32 id ) { VERIFY( id < max_item ); return data[id]; }

	CServerInfo() = default;
	~CServerInfo() = default;
};

//-----------------------------------------------------------------------------------------------------------
class ENGINE_API	IGame_Level	:
	public DLL_Pure,
	public IInputReceiver,
	public pureRender,
	public pureFrame,
	public IEventReceiver
{
	friend class CCameraManager;

private:
	bool FirstStreamingUpdate = true;
	bool StreamingStopped = false;
	bool StreamingTaskScheduled = false;
	xr_atomic_bool StreamingTaskRunning = false;
	xr_atomic_bool PausedByViewer = false;
	xr_unique_ptr<CObjectSpace::StreamingUpdate> PendingStreamingUpdate;
	void UpdateCollisionStreaming();
	void StopCollisionStreaming();

protected:
	// Network interface
	CObject*					pCurrentEntity;
	CObject*					pCurrentViewEntity;
   
	// Static sounds
	xr_vector<ref_sound>		Sounds_Random;
	u32							Sounds_Random_dwNextTime;
	bool						Sounds_Random_Enabled;
	CCameraManager*				m_pCameras;
	CObject*					pCurrentControlEntity;

	// temporary
	xr_vector<ISpatialShared>	snd_ER;

public:
	struct ScheduledCallbackItem
	{
		void* item_ptr;
		u32 execution_time;
		std::function<void()> task;
	};

	xr_vector<ScheduledCallbackItem> scheduled_tasks;
	xr_vector<ScheduledCallbackItem> PendingScheduledCallbacks;
	bool ProcessingScheduledCallbacks = false;

	u32 SessionTimeMs() const { return IsParallel() ? Device.TimerAsync_MMT() : Device.dwTimeGlobal; }

	ICF void schedule_callback(void* object_ptr, u32 cb_time, const std::function<void()>& func)
	{
		auto& Tasks = ProcessingScheduledCallbacks ? PendingScheduledCallbacks : scheduled_tasks;
		Tasks.emplace_back(object_ptr, SessionTimeMs() + cb_time, func);
	}
	void ProcessScheduledCallbacks();
	void ClearScheduledCallbacks()
	{
		scheduled_tasks.clear();
		PendingScheduledCallbacks.clear();
	}

	SLevelServices Services;

	CObjectList					Objects;
	CObjectSpace				ObjectSpace;
	float StreamingLoadRadius = 250.f;
	float StreamingUnloadRadius = 300.f;
	CCameraManager&				Cameras			()				{return *m_pCameras;};

	bool						bReady;
	bool						UseSnowmask = true;

	// Level descriptor: which resources this level instance loads (see LevelResources.h).
	// Default is "everything" which reproduces the legacy behavior exactly.
	SLevelDesc					LevelDesc;

	struct SLevelSoundGeometry
	{
		CDB::MODEL* Env = nullptr;
		CDB::MODEL* Som = nullptr;
		CObjectSpace* Occluder = nullptr;
		SoundZoneVector Zones;
	};
	SLevelSoundGeometry SoundGeometry;
	void ReleaseSoundGeometry();

	struct SAmbientWeather
	{
		xr_shared_ptr<CParticlesObject> Particles;
		xr_vector<u32> SoundNextTimes = xr_vector<u32>(32);
		u32 EffectNextTime = 0;
		u32 EffectStopTime = 0;
		float WindStart = 0.f;
		float WindInTime = 0.f;
		float WindEnd = 0.f;
		float WindOutTime = 0.f;
		bool WindOn = false;
	};
	SAmbientWeather AmbientWeather;

	struct SLevelFlow
	{
		CUISequencer* Intro = nullptr;
		CUISequencer* Tutorial = nullptr;
		CUISequencer* RetiringTutorial = nullptr;
		IInputReceiver* ActiveInput = nullptr;
		xr_delegate<void()> IntroEvent;
		bool GameLoadedPending = true;

		IInputReceiver* InputReceiver() const { return ActiveInput; }
	};
	SLevelFlow Flow;

	// Per-resource outcome of the last load attempt, indexed by ELevelResource bit number.
	static constexpr u32		ResourceStateCount = 16;
	EResourceState				ResourceStates[ResourceStateCount] = {};

	// False when the renderer scene graph was skipped or failed to load; OnRender
	// then avoids Render->Calculate/Render which require a loaded scene.
	bool						HasRenderScene = false;

	// Session-local parallel-job queue. Stock code pushes per-frame jobs to the
	// global Device.seqParallel, which is drained on the GameThread - a thread
	// where the g_pGameLevel slot is NOT lent to a parallel (sandbox) session.
	// SeqParallelPush() reroutes those jobs here for parallel sessions, and the
	// session's own pump drains them on the primary thread with the slot lent.
	xr_vector<xr_delegate<void()>>	ParallelJobs;
	xr_delegate<void(const xr_delegate<void()>&)> ContextDispatcher;
	void RunInContext(const xr_delegate<void()>& work) const
	{
		if (ContextDispatcher)
			ContextDispatcher(work);
		else
			work();
	}

	ICF bool					IsParallel					() const { return LevelDesc.Parallel; }
	bool IsPausedByViewer() const { return !IsParallel() && PausedByViewer.load(std::memory_order_relaxed); }
	void SetPausedByViewer(bool enabled) { if (!IsParallel()) PausedByViewer.store(enabled, std::memory_order_relaxed); }

	void						SetLevelDesc				(const SLevelDesc& desc) { LevelDesc = desc; LevelDesc.Resources = desc.Validate(); }
	ICF const SLevelDesc&		GetLevelDesc				() const { return LevelDesc; }
	ICF bool					HasLevelResource			(ELevelResource res) const { return LevelDesc.Has(res); }

	ICF EResourceState			GetResourceState			(ELevelResource res) const { return ResourceStates[ResourceStateIndex(res)]; }
	void						SetResourceState			(ELevelResource res, EResourceState state);

	static constexpr u32		ResourceStateIndex			(ELevelResource res)
	{
		u32 bit = u32(res);
		u32 index = 0;
		while (bit > 1u) { bit >>= 1; ++index; }
		return index;
	}

	CInifile*					pLevel;
public:	// deferred sound events
	struct	_esound_delegate	{
		Feel::Sound*			dest	;
		ref_sound_data_ptr		source	;
		float					power	;
		Fvector Position;
	};
	xr_vector<_esound_delegate>	snd_Events;
public:
	// Main, global functions
	IGame_Level					();
	virtual ~IGame_Level		() noexcept override;

	virtual shared_str			name					() const = 0;
	virtual void				GetLevelInfo			( CServerInfo* si ) = 0;

	virtual u64					GetGameTime				() { return 0; };
	virtual bool				net_Start				( const char* op_server, const char* op_client)	= 0;
	virtual void				net_Save				( const char* name )							= 0;
	virtual void				net_Stop				( );
	virtual void				net_Update				( )										= 0;

	virtual bool				Load					( u32 dwNum );
	virtual bool				Load_GameSpecific_Before( )										{ return true; };		// before object loading
	virtual bool				Load_GameSpecific_After	( )										{ return true; };		// after object loading
	void						Load_GameSpecific_CFORM	( CDB::TRI* T, size_t count );

	void	_BCL		OnFrame					( void ) override;
	void				OnRender				( void ) override;

	virtual	shared_str			OpenDemoFile			(const char* demo_file_name) = 0;
	virtual void				net_StartPlayDemo		() = 0;

	// Main interface
	CObject*					CurrentEntity			( void ) const							{ return pCurrentEntity;				}
	CObject*					CurrentViewEntity		( void ) const							{ return pCurrentViewEntity;			}
	void						SetEntity				( CObject* O  );//							{ pCurrentEntity=pCurrentViewEntity=O;	}
	void						SetViewEntity			( CObject* O  );//							{ pCurrentViewEntity=O;					}
	

	CObject*					CurrentControlEntity	( void ) const		{ return pCurrentControlEntity; }
	void						SetControlEntity		( CObject* O  )		{ pCurrentControlEntity=O; }

	void						SoundEvent_Register		( ref_sound_data_ptr S, float range );
	void						SoundEvent_Dispatch		( );
	void                        SoundEvent_OnDestDestroy (Feel::Sound*);
	void                        SoundEvent_net_Relcase	(CObject* obj);
	// Loader interface
    virtual float               GetEnvironmentGameDayTimeSec() const = 0;
    virtual void                SetEnvironmentGameTimeFactor(u64 const& GameTime, float const& fTimeFactor) = 0;
    virtual float               GetEnvironmentTimeFactor() const = 0;
    virtual void                SetEnvironmentTimeFactor(float fTimeFactor) = 0;
    virtual u64                 GetEnvironmentGameTime() const = 0;

	virtual	void				SpawnItem(const char* section, const Fvector& position, u32 level_vertex_id, ALife::_OBJECT_ID parent_id) = 0;
	virtual IGame_Patrol*		CreatePatrol(const char* patrol) = 0;
	virtual void				LoadEditor(shared_str LevelName) {};

	// Game-owned operations invoked by renderer console commands.
	virtual u32 ReloadMonsterLogicOptions() { return 0; }
	virtual void SetMonsterLogicDraw(bool Enabled) {}

	// World-space car UI (dashboard text/video). The renderer calls these while
	// the scene color and depth targets are bound so the UI can be occluded.
	virtual bool RenderCarUI3DQuery() { return false; }
	virtual void RenderCarUI3D() {}

	ICF void dbg_text_renderer(const Fvector& pos, u32 color = color_rgba(0, 255, 100, 255), shared_str str = "+")
	{
		Fvector4		v_res;
		Device.mFullTransform.transform(v_res, pos);

		float x = (1.f + v_res.x) / 2.f * (Device.Width);
		float y = (1.f - v_res.y) / 2.f * (Device.Height);

		if (v_res.z < 0 || v_res.w < 0)
			return;

		if (v_res.x < -1.f || v_res.x > 1.f || v_res.y < -1.f || v_res.y>1.f)
			return;

		g_FontManager->pFontSystem->SetAligment(CGameFont::alCenter);
		g_FontManager->pFontSystem->SetColor(color);
		g_FontManager->pFontSystem->Out(x, y, "%s", str.c_str());
	}
};

extern ENGINE_API IGame_Level* g_pGameLevel;

// Routes a per-frame parallel job: to the global Device.seqParallel for the
// primary session, or to the owning parallel session's local queue (drained by
// that session's pump on the primary thread, where its level slot is lent).
ENGINE_API void SeqParallelPush(const xr_delegate<void()>& job);
ENGINE_API void SeqParallelRemove(const xr_delegate<void()>& job);
