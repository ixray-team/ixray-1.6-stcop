#include "StdAfx.h"
#include "pch_script.h"
#include "FDemoRecord.h"
#include "FDemoPlay.h"
#include "../xrEngine/Environment.h"
#include "../xrCore/BackgroundLoad.h"
#include "../xrCore/IniReadAhead.h"
#include "../xrCore/ConnectionSecrets.h"
#include "../xrEngine/IGame_Persistent.h"
#include "ParticlesObject.h"
#include "Level.h"
#include "ScriptPlacement.h"
#include "ShellManager.h"
#include "../xrEngine/StatGraph.h"
#include "CActorAuraPostEffectsBalancer.h"
#include "UIGameTutorial.h"
#include "RemoteSmartZone.h"
#include "../xrEngine/MonsterLogicTelemetry.h"
#include "ai/monsters/basemonster/base_monster.h"
#include "MonsterEnemySharingDebug.h"
#include "ai/crow/ai_crow.h"
#include "ai/phantom/phantom.h"
#include "HUDManager.h"
#include "xrServer.h"
#include "NET_Queue.h"
#include "game_cl_base.h"
#include "entity_alive.h"
#include "ai_space.h"
#include "ai_debug.h"
//#include "PHdynamicdata.h"
//#include "Physics.h"
#include "ShootingObject.h"
#include "GametaskManager.h"
#include "Level_Bullet_Manager.h"
#include "../xrScripts/script_process.h"
#include "../xrScripts/script_engine.h"
#include "../xrScripts/script_engine_space.h"
#include "team_base_zone.h"
#include "InfoPortion.h"
#include "ImUtils/Viewer/ViewerSession.h"
#include "patrol_path_storage.h"
#include "../xrEngine/date_time.h"
#include "space_restriction_manager.h"
#include "seniority_hierarchy_holder.h"
#include "space_restrictor.h"
#include "client_spawn_manager.h"
#include "autosave_manager.h"
#include "DynamicAnomalies/DynamicAnomalyManager.h"
#include "ClimableObject.h"
#include "level_graph.h"
#include "PHCommander.h"
#include "map_manager.h"
#include "../xrEngine/CameraManager.h"
#include "level_sounds.h"
#include "Vehicles/Car/Car.h"
#include "Vehicles/Car/CarUI3DManager.h"
#include "trade_parameters.h"
#include "game_cl_base_weapon_usage_statistic.h"
#include "MainMenu.h"
#include "../xrEngine/XR_IOConsole.h"
#include "Actor.h"
#include "player_hud.h"
#include "ui/UIGameTutorial.h"
#include "file_transfer.h"
#include "Message_Filter.h"
#include "DemoPlay_Control.h"
#include "DemoInfo.h"
#include "CustomDetector.h"
#include "../xrSound/New/SoundMixerInternal.h"
#include "../xrEngine/xr_ioc_cmd.h"

#include "../xrPhysics/IPHWorld.h"
#include "../xrPhysics/console_vars.h"

#include "level_changer.h"

#ifdef DEBUG_DRAW
#	include "level_debug.h"
#	include "ai/stalker/ai_stalker.h"
#	include "debug_renderer.h"
#	include "PhysicObject.h"
#	include "PHDebug.h"

// Lain:added
#	include "debug_text_tree.h"
#include "level_changer.h"
#endif

#include "inventory_upgrade_manager.h"
#include "ElectronicsProblemsManager.h"

#include "UIWorldSpace.h"

int psLUA_GCSTEP = 10;


//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////

CLevel::CLevel() :
	IPureClient(Device.GetTimerGlobal()), NetworkProcessor(this)
{
	PROF_EVENT("CLevel::CLevel");
	GameHotkeyLayer.SetContext("game");
	GameHotkeyLayer.SetActive(!LevelDesc.Parallel);

	LoadCallbackGlobals(m_isStartAttack, m_onStartAttack, "OnStartAttack");
	LoadCallbackGlobals(m_isKeyPress, m_onKeyPress, "OnKeyPress");

	DebugEvents				= Core.ParamsData.test(ECoreParams::debug_ge);

	Server						= nullptr;

	game						= nullptr;
	game_events					= new NET_Queue_Event();

	if (pGameGlobals->section_exist("sound_events") && pGameGlobals->line_exist("sound_events","screenshot"))
	{
		const char* soundScreenshot = pGameGlobals->r_string("sound_events", "screenshot");
		::Sound->create(m_screenshot_sound_event, soundScreenshot, st_Effect, sg_SourceType);
	}

	game_configured				= false;
	m_bGameConfigStarted		= false;
	m_connect_server_err		= xrServer::ErrNoError;

	eChangeRP					= g_pEventManager->Event.Handler_Attach	("LEVEL:ChangeRP",this);
	eDemoPlay					= g_pEventManager->Event.Handler_Attach	("LEVEL:PlayDEMO",this);
	eChangeTrack				= g_pEventManager->Event.Handler_Attach	("LEVEL:PlayMusic",this);
	eEnvironment				= g_pEventManager->Event.Handler_Attach	("LEVEL:Environment",this);

	eEntitySpawn				= g_pEventManager->Event.Handler_Attach	("LEVEL:spawn",this);

	m_pBulletManager			= new CBulletManager();
	shell_manager				= new SShellManager();

	m_map_manager				= new CMapManager(this);
	m_game_task_manager			= new CGameTaskManager(this);

//----------------------------------------------------
	m_bNeed_CrPr				= false;
	m_bIn_CrPr					= false;
	m_dwNumSteps				= 0;
	m_dwDeltaUpdate				= u32(fixed_step*1000);
	m_dwLastNetUpdateTime		= 0;

	m_seniority_hierarchy_holder= new CSeniorityHierarchyHolder();

	m_level_sound_manager		= new CLevelSoundManager();
	m_space_restriction_manager = new CSpaceRestrictionManager();
	m_client_spawn_manager		= new CClientSpawnManager();
	m_autosave_manager			= new CAutosaveManager();
	m_dynamic_anomaly_manager	= new CDynamicAnomalyManager(this);

#ifdef DEBUG_DRAW
	if (!g_dedicated_server)
	{
		m_debug_renderer = new CDebugRenderer();
#ifdef DEBUG
		m_level_debug = new CLevelDebug();
		m_bEnvPaused = false;
#endif
	}
	else
	{
		m_debug_renderer = nullptr;
#ifdef DEBUG
		m_level_debug = nullptr;
#endif
	}
#endif
	m_ph_commander						= new CPHCommander();
	m_ph_commander_scripts				= new CPHCommander();
		
#ifdef DEBUG
	m_bSynchronization			= false;
#endif	
	//---------------------------------------------------------
	pStatGraphR = nullptr;
	pStatGraphS = nullptr;
	//---------------------------------------------------------
	pObjects4CrPr.clear();
	pActors4CrPr.clear();

	//---------------------------------------------------------
	m_dwCL_PingLastSendTime = 0;
	m_dwCL_PingDeltaSend = 1000;
	m_dwRealPing = 0;

	//---------------------------------------------------------	
	m_writer = nullptr;
	m_reader = nullptr;
	m_DemoPlay = false;
	m_DemoPlayStarted	= false;
	m_DemoPlayStoped	= false;
	m_DemoSave = false;
	m_DemoSaveStarted = false;
	m_current_spectator = nullptr;
	m_msg_filter = nullptr;
	m_demoplay_control = nullptr;
	m_demo_info	= nullptr;

	if (!LevelDesc.Parallel)
	{
		extern shared_str g_StartedLevelName;
		g_StartedLevelName = nullptr;
		R_ASSERT(nullptr == g_player_hud);
		g_player_hud = new player_hud();
		g_player_hud->RequestDefault();
		player_hud::RequestAllHands();
	}
	
	hud_zones_list = nullptr;

	Msg("%s", HideConnectionSecrets(Core.Params).c_str());
	//---------------------------------------------------------	
	m_file_transfer					= nullptr;
	m_trained_stream				= nullptr;
	m_lzo_working_memory			= nullptr;
	m_lzo_working_buffer			= nullptr;

	m_game_graph = 0;
	m_chunk = 0;
	spawn = 0;

	WorldSpaceUIManager = new CUIWorldSpaceManager();
	CarUI3DManager = new CCarUI3DManager();


	if (!LevelDesc.Parallel)
	{
		// Global device hook: parallel (viewer) sessions leave it alone.
		Device.LuaGC = xr_make_delegate(+[]()->void
		{
			try
			{
				lua_gc(ai().script_engine().lua(), LUA_GCSTEP, psLUA_GCSTEP);
			}
			catch (...)
			{
			}
		});
	}
}

extern CAI_Space *g_ai_space;
extern void WaitLevelLoad();

CActorAuraPostEffectsBalancer& CLevel::AuraEffects()
{
	if (Aura == nullptr)
		Aura = xr_make_unique<CActorAuraPostEffectsBalancer>();
	return *Aura;
}

CLevel::~CLevel()
{
	PROF_EVENT("CLevel::~CLevel");

	ImUtils::Viewer::NotifyPrimaryLevelDestroyed(this);

	CUISequencer* intro = Flow.Intro;
	CUISequencer* tutorial = Flow.Tutorial;
	CUISequencer* retiringTutorial = Flow.RetiringTutorial;
	Flow.IntroEvent = nullptr;
	if (intro != nullptr)
	{
		intro->m_on_destroy_event.clear();
		intro->Destroy();
	}
	if (tutorial != nullptr && tutorial != intro)
	{
		tutorial->m_on_destroy_event.clear();
		tutorial->Destroy();
	}
	if (retiringTutorial != nullptr && retiringTutorial != intro && retiringTutorial != tutorial)
	{
		retiringTutorial->m_on_destroy_event.clear();
		retiringTutorial->Destroy();
	}
	Flow.ActiveInput = nullptr;
	
	WaitLevelLoad();
	if (!LevelDesc.Parallel)
		ai().DropLevelPreload();
	if (!LevelDesc.Parallel)
		Device.LuaGC.clear();

	if (!LevelDesc.Parallel)
		xr_delete					(g_player_hud);
	delete_data						(hud_zones_list);
	hud_zones_list				= nullptr;

	Msg							("- Destroying level");

	g_pEventManager->Event.Handler_Detach	(eEntitySpawn,	this);

	g_pEventManager->Event.Handler_Detach	(eEnvironment,	this);
	g_pEventManager->Event.Handler_Detach	(eChangeTrack,	this);
	g_pEventManager->Event.Handler_Detach	(eDemoPlay,		this);
	g_pEventManager->Event.Handler_Detach	(eChangeRP,		this);

	if (demo_record)
	{
		demo_record->ReleaseGrab();
	}

	if (Services.Physics != nullptr || !LevelDesc.Parallel)
	{
		if (physics_world() != nullptr)
			destroy_physics_world();
	}
	xr_delete(m_ph_commander_physics_worldstep);

	// destroy PSs
	for (POIt p_it=m_StaticParticles.begin(); m_StaticParticles.end()!=p_it; ++p_it)
		Particles::Details::Destroy(*p_it);
	m_StaticParticles.clear		();

	// Unload sounds
	// unload prefetched sounds
	sound_registry.clear		();

	// unload static sounds
	for (u32 i=0; i<static_Sounds.size(); ++i){
		static_Sounds[i]->destroy();
		xr_delete				(static_Sounds[i]);
	}
	static_Sounds.clear			();

	xr_delete					(m_level_sound_manager);

	xr_delete					(m_space_restriction_manager);

	xr_delete					(m_seniority_hierarchy_holder);
	
	xr_delete					(m_client_spawn_manager);

	xr_delete					(m_autosave_manager);
	xr_delete					(m_dynamic_anomaly_manager);
	
#ifdef DEBUG_DRAW
	xr_delete					(m_debug_renderer);
#endif

	if (RemoteServer == nullptr)
		ai().script_engine().remove_script_process(ScriptEngine::eScriptProcessorLevel);
	FrameworkOnFrame.reset();

	xr_delete					(game);
	xr_delete					(game_events);
	xr_delete					(Server);

	//by Dandy
	//destroy fog of war
//	xr_delete					(m_pFogOfWar);
	//destroy bullet manager
	xr_delete					(m_pBulletManager);
	xr_delete					(shell_manager);
	//-----------------------------------------------------------
	xr_delete					(pStatGraphR);
	xr_delete					(pStatGraphS);

	//-----------------------------------------------------------
	xr_delete					(m_ph_commander);
	xr_delete					(m_ph_commander_scripts);
	//-----------------------------------------------------------
	pObjects4CrPr.clear();
	pActors4CrPr.clear();

	ai().unload					();

	//-----------------------------------------------------------
	if (!IsGameTypeSingle())
	{
		Msg("game graph destroyed");
		ai().destroy_game_graph();
	}
	//-----------------------------------------------------------	
#ifdef DEBUG	
	xr_delete					(m_level_debug);
#endif
	//-----------------------------------------------------------
	xr_delete(m_map_manager);
	delete_data(m_game_task_manager);

	xr_delete(m_upgrade_manager);
	xr_delete(m_electronics_problems_manager);
//	xr_delete					(m_pFogOfWarMngr);
	
	// here we clean default trade params
	// because they should be new for each saved/loaded game
	// and I didn't find better place to put this code in
	CTradeParameters::clean		();

	Flow.IntroEvent.clear();
	if (Flow.Intro != nullptr)
	{
		Flow.Intro->m_on_destroy_event.clear();
		Flow.Intro->Destroy();
		xr_delete(Flow.Intro);
	}
	if (Flow.Tutorial != nullptr)
	{
		Flow.Tutorial->Destroy();
		xr_delete(Flow.Tutorial);
	}
	if (Flow.RetiringTutorial != nullptr)
	{
		Flow.RetiringTutorial->Destroy();
		xr_delete(Flow.RetiringTutorial);
	}

	
	if (IsDemoPlay())
	{
		StopPlayDemo();
		if (m_reader)
		{
			FS.r_close			(m_reader);
			m_reader			= nullptr;
		}
	}
	xr_delete(m_msg_filter);
	xr_delete(m_demoplay_control);
	xr_delete(m_demo_info);
	if (IsDemoSave())
	{
		StopSaveDemo();
	}
	deinit_compression();

	xr_delete(m_game_graph);
	if (m_chunk)
		m_chunk->close();
	FS.r_close(spawn);

	xr_delete(CarUI3DManager);
	xr_delete(WorldSpaceUIManager);
}


shared_str	CLevel::name		() const
{
	return						(map_data.m_name);
}

void CLevel::GetLevelInfo( CServerInfo* si )
{
	if ( Server && game )
	{
		Server->GetServerInfo( si );
	}
}


void CLevel::PrefetchSound		(const char* name)
{
	// preprocess sound name
	string_path					tmp;
	xr_strcpy					(tmp,name);
	xr_strlwr					(tmp);
	if (strext(tmp))			*strext(tmp)=0;
	shared_str	snd_name		= tmp;
	// find in registry
	SoundRegistryMapIt it		= sound_registry.find(snd_name);
	// if find failed - preload sound
	if (it==sound_registry.end())
		sound_registry[snd_name].create(snd_name.c_str(),st_Effect,sg_SourceType);
}

// Game interface ////////////////////////////////////////////////////
int	CLevel::get_RPID(const char* /**name/**/)
{
	/*
	// Gain access to string
	const char*	params = pLevel->r_string("respawn_point",name);
	if (0==params)	return -1;

	// Read data
	Fvector4	pos;
	int			team;
	sscanf		(params,"%f,%f,%f,%d,%f",&pos.x,&pos.y,&pos.z,&team,&pos.w); pos.y += 0.1f;

	// Search respawn point
	FixedVector<Fvector4,maxRP>	&rp = Level().get_team(team).RespawnPoints;
	for (int i=0; i<(int)(rp.size()); ++i)
		if (pos.similar(rp[i],EPS_L))	return i;
	*/
	return -1;
}


void CLevel::cl_Process_Event				(ALife::_OBJECT_ID dest, u16 type, NET_Packet& P)
{
	//			Msg				("--- event[%d] for [%d]",type,dest);
	CObject*	 O	= Objects.net_Find	(dest);
	if (0==O)		{
#ifdef DEBUG
		Msg("* WARNING: c_EVENT[%d] to [%d]: unknown dest",type,dest);
#endif // DEBUG
		return;
	}
	CGameObject* GO = O->cast_game_object();
	if (!GO)		{
#ifndef MASTER_GOLD
		Msg("! ERROR: c_EVENT[%d] : non-game-object",dest);
#endif // #ifndef MASTER_GOLD
		return;
	}
	if (type != GE_DESTROY_REJECT)
	{
		if (type == GE_DESTROY)
		{
			Game().OnDestroy(GO);
//			if ( GO->H_Parent() )
//			{
// = GameObject.cpp (210)
//				Msg( "! ERROR (Level): GE_DESTROY arrived to object[%d][%s], that has parent[%d][%s], frame[%d]",
//					GO->ID(), GO->cNameSect().c_str(),
//					GO->H_Parent()->ID(), GO->H_Parent()->cName().c_str(), Device.dwFrame );
//			}
		}
		GO->OnEvent		(P,type);
	}
	else { // handle GE_DESTROY_REJECT here
		u32				pos = P.r_tell();
		ALife::_OBJECT_ID id;
		P >> id;
		P.r_seek		(pos);

		bool			ok = true;

		CObject			*D	= Objects.net_Find	(id);
		if (!D)		{
#ifndef MASTER_GOLD
			Msg			("! ERROR: c_EVENT[%d] : unknown dest",id);
#endif // #ifndef MASTER_GOLD
			ok			= false;
		}

		CGameObject* GD = D ? D->cast_game_object() : nullptr;
		if (!GD)		{
#ifndef MASTER_GOLD
			Msg			("! ERROR: c_EVENT[%d] : non-game-object",id);
#endif // #ifndef MASTER_GOLD
			ok			= false;
		}

		if (!ok)
			return;

		GO->OnEvent		(P,GE_OWNERSHIP_REJECT);
		Game().OnDestroy(GD);
		GD->OnEvent	(P,GE_DESTROY);
	}
};

int ps_events_time_budget_ms = 12;

void CLevel::ProcessPacket(u16 ID, NET_Packet& P, ALife::_OBJECT_ID dest, u16 type)
{
	switch (ID)
	{
	case M_SPAWN:
		{
			PROF_EVENT("M_SPAWN");
			u16 dummy16;
			P.r_begin(dummy16);
			cl_Process_Spawn(P);
		}break;
	case M_SPAWN_LOCAL:
		{
			PROF_EVENT("M_SPAWN_LOCAL");
			u16 dummy16;
			P.r_begin(dummy16);
			local_Process_Spawn(P);
		}break;
	case M_EVENT:
		{
			PROF_EVENT("M_EVENT");
			cl_Process_Event(dest, type, P);
		}break;
	case M_MOVE_PLAYERS:
		{
			PROF_EVENT("M_MOVE_PLAYERS");
			u8 Count = P.r_u8();
			for (u8 i = 0; i < Count; i++)
			{
				ALife::_OBJECT_ID ID_;
				P >> ID_;					
				Fvector NewPos, NewDir;
				P.r_vec3(NewPos);
				P.r_vec3(NewDir);

				CObject* finded_player = Objects.net_Find(ID_);
				CActor*	OActor = finded_player != nullptr ? finded_player->cast_actor() : nullptr;
				if (OActor == nullptr)
				{
					break;
				}

				OActor->MoveActor(NewPos, NewDir);
			};

			NET_Packet PRespond;
			PRespond.w_begin(M_MOVE_PLAYERS_RESPOND);
			Send(PRespond, net_flags(true, true));
		}break;
	case M_STATISTIC_UPDATE:
		{
			PROF_EVENT("M_STATISTIC_UPDATE");
			if (!IsGameTypeSingle())
				Game().m_WeaponUsageStatistic->OnUpdateRequest(&P);
		}break;
	case M_FILE_TRANSFER:
		{
			PROF_EVENT("M_FILE_TRANSFER");
			if (m_file_transfer)			//in case of net_Stop
				m_file_transfer->on_message(&P);
		}break;
	case M_GAMEMESSAGE:
		{
			PROF_EVENT("M_GAMEMESSAGE");
			Game().OnGameMessage(P);
		}break;
	default:
		{
			VERIFY(0);
		}break;
	}
}

int ps_precache_events_budget_ms = 8;

int CLevel::GameEventsBudget() const
{
	extern ENGINE_API bool g_appLoaded;
	const bool IsGameplay = g_appLoaded && (Device.dwPrecacheFrame == 0);
	return IsGameplay ? ps_events_time_budget_ms : 0;
}

bool CLevel::HasPendingGameEvents()
{
	return !m_postponedPackets.empty() || game_events->available(timeServer() - NET_Latency);
}

void CLevel::ProcessPostponed(bool timeLimit)
{
	PROF_EVENT("CLevel::ProcessPostponed");
	const int Budget = timeLimit ? GameEventsBudget() : 0;
	while (!m_postponedPackets.empty())
	{
		if (Budget > 0)
		{
			if (m_eventsTimer.GetElapsed_ms() >= (u32)Budget)
			{
				break;
			}
		}

		const auto SpawnID = m_postponedPackets.front().SpawnID;
		if (const CObject* ExistingObject = Objects.net_Find(SpawnID); ExistingObject && ExistingObject->getDestroy())
		{
			break;
		}

		PacketData pd = std::move(m_postponedPackets.front());
		m_postponedPackets.pop_front();
		ProcessPacket(pd.ID, pd.Packet, pd.dest, pd.type);
	}
}

void CLevel::ProcessGameEvents		()
{
	PROF_EVENT("CLevel::ProcessGameEvents");
	// Game events
	{
		NET_Packet			P;
		u32 svT				= timeServer() - NET_Latency;

		m_eventsTimer.Start();
		ProcessPostponed(true);

		while	(game_events->available(svT))
		{
			if (!IsSpawnReady(game_events->front()))
				break;
			m_PendingSpawnEvent = nullptr;

			u16 ID,type;
			ALife::_OBJECT_ID dest;
			game_events->get	(ID,dest,type,P);

			const int Budget = GameEventsBudget();
			if (m_postponedPackets.empty() && ((Budget <= 0) || (m_eventsTimer.GetElapsed_ms() < (u32)Budget)))
			{
				ProcessPacket(ID, P, dest, type);
			}
			else
			{
				PacketData pd;
				pd.Packet = P;
				pd.ID = ID;
				pd.dest = dest;
				pd.type = type;
				pd.SpawnID = PendingSpawnID;
				m_postponedPackets.push_back(std::move(pd));
			}			
		}
	}
	if (OnServer() && game != nullptr && GameID()!= eGameIDSingle)
		Game().m_WeaponUsageStatistic->Send_Check_Respond();
}

void CLevel::MakeReconnect()
{
	if (IsParallel())
	{
		connected_to_server = false;
		net_start_result_total = false;
		net_Disconnected = true;
		return;
	}
	if (!g_pEventManager->Event.Peek("KERNEL:disconnect"))
	{
		g_pEventManager->Event.Defer	("KERNEL:disconnect");
		char const * server_options = nullptr;
		char const * client_options = nullptr;
		if (m_caServerOptions.c_str())
		{
			server_options = xr_strdup(*m_caServerOptions);
		} else
		{
			server_options = xr_strdup("");
		}
		if (m_caClientOptions.c_str())
		{
			client_options = xr_strdup(*m_caClientOptions);
		} else
		{
			client_options = xr_strdup("");
		}
		g_pEventManager->Event.Defer	("KERNEL:start", size_t(server_options), size_t(client_options));
	}
}

void CLevel::OnFrame()
{
	if (IsPausedByViewer())
		return;
	if (!LevelDesc.Parallel && Device.dwPrecacheFrame == 0 && BackgroundLoad::GetStage() == EBackgroundLoadStage::FinishLoading)
	{
		BackgroundLoad::SetStage(EBackgroundLoadStage::Gameplay);
		m_IniReadAheadStopTime = Device.dwTimeContinual + 10000;
	}

	if (!LevelDesc.Parallel && m_IniReadAheadStopTime != 0 && Device.dwTimeContinual >= m_IniReadAheadStopTime)
	{
		m_IniReadAheadStopTime = 0;
		g_IniReadAhead->Stop();
		g_pGamePersistent->SaveLearnedModels(name().c_str());
	}

	if (g_MonsterLogicTelemetry.Enabled.load(std::memory_order_relaxed))
	{
		const u32 Generation = g_MonsterLogicTelemetry.Generation.load(std::memory_order_relaxed);
		if (Generation != MonsterCountGeneration || s32(Device.dwTimeGlobal - NextMonsterCountUpdate) >= 0)
		{
			MonsterCountGeneration = Generation;
			NextMonsterCountUpdate = Device.dwTimeGlobal + 1000;
			u32 Alive = 0, Combat = 0, Peaceful = 0, Crows = 0, Phantoms = 0;
			u32 PlayerKnown = 0, PlayerFirstShared = 0, PlayerShared = 0, PlayerVisible = 0;
			for (u32 Index = 0; Index < Objects.o_count(); ++Index)
			{
				CObject* Object = Objects.o_get_by_iterator(Index);
				CEntity* Entity = Object && !Object->getDestroy() ? Object->cast_entity() : nullptr;
				if (!Entity || !Entity->g_Alive())
				{
					continue;
				}
				if (CBaseMonster* Monster = Object->cast_base_monster())
				{
					++Alive;
					if (!Monster->MonsterPeaceful && Monster->EnemyMemory.KnowsPlayer(g_actor))
					{
						++PlayerKnown;
						PlayerFirstShared += Monster->EnemyMemory.PlayerWasFirstShared(g_actor) ? 1 : 0;
						PlayerShared += Monster->EnemyMemory.PlayerWasShared(g_actor) ? 1 : 0;
					}
					PlayerVisible += !Monster->MonsterPeaceful && g_actor && Monster->EnemyMan.see_enemy_now(g_actor) ? 1 : 0;
					Peaceful += Monster->MonsterPeaceful ? 1 : 0;
					const CEntityAlive* Enemy = Monster->EnemyMan.get_enemy();
					Combat += Enemy && Enemy->g_Alive() && !Enemy->getDestroy() ? 1 : 0;
				}
				else if (smart_cast<CAI_Crow*>(Object))
				{
					++Alive;
					++Crows;
				}
				else if (smart_cast<CPhantom*>(Object))
				{
					++Alive;
					++Phantoms;
				}
			}
			g_MonsterLogicTelemetry.PlayerKnownMonsters.store(PlayerKnown, std::memory_order_relaxed);
			g_MonsterLogicTelemetry.PlayerFirstSharedMonsters.store(PlayerFirstShared, std::memory_order_relaxed);
			g_MonsterLogicTelemetry.PlayerSharedMonsters.store(PlayerShared, std::memory_order_relaxed);
			g_MonsterLogicTelemetry.PlayerVisibleMonsters.store(PlayerVisible, std::memory_order_relaxed);
			g_MonsterLogicTelemetry.AliveMonsters.store(Alive, std::memory_order_relaxed);
			g_MonsterLogicTelemetry.CombatMonsters.store(Combat, std::memory_order_relaxed);
			g_MonsterLogicTelemetry.PeacefulMonsters.store(Peaceful, std::memory_order_relaxed);
			g_MonsterLogicTelemetry.VanillaCrows.store(Crows, std::memory_order_relaxed);
			g_MonsterLogicTelemetry.StandalonePhantoms.store(Phantoms, std::memory_order_relaxed);
		}
	}

#ifdef DEBUG
	DBG_RenderUpdate();
#endif // #ifdef DEBUG

	while (!m_deffered_scripts_callbacks.empty())
	{
		auto elem = m_deffered_scripts_callbacks.front();
		m_deffered_scripts_callbacks.pop_front();
		elem();
	}
	VERIFY(m_deffered_scripts_callbacks.empty());

	Fvector	temp_vector;
	m_feel_deny.feel_touch_update(temp_vector, 0.f);

	if (GameID() != eGameIDSingle)		psDeviceFlags.set(rsDisableObjectsAsCrows, true);
	else								psDeviceFlags.set(rsDisableObjectsAsCrows, false);

	BulletManager().Update(Device.fTimeDelta);

	// Client receive
	if (net_isDisconnected())
	{
		if (OnClient() && !IsGameTypeSingle())
		{
			ClearAllObjects();
		}

		if (IsParallel())
		{
			connected_to_server = false;
			net_start_result_total = false;
			return;
		}
		g_pEventManager->Event.Defer("kernel:disconnect");
		return;
	}
	else {

		Device.Statistic->netClient1.Begin();

		ClientReceive();

		Device.Statistic->netClient1.End();
	}

	ProcessGameEvents();

	bool IsPrecacheSpawning = false;
	if (Device.dwPrecacheFrame != 0 && HasPendingGameEvents())
	{
		if (m_PrecacheHoldStart == 0)
			m_PrecacheHoldStart = Device.dwTimeContinual;
		IsPrecacheSpawning = Device.dwTimeContinual - m_PrecacheHoldStart < 3000;
		if (IsPrecacheSpawning && Device.dwPrecacheFrame == 1)
			Device.dwPrecacheFrame = 2;
	}
	else if (Device.dwPrecacheFrame == 0)
	{
		m_PrecacheHoldStart = 0;
	}
	Device.IsPrecacheSpawning = IsPrecacheSpawning;

	if (m_bNeed_CrPr)
	{
		make_NetCorrectionPrediction();
	}

	if (!g_dedicated_server)
	{
		if (LevelDesc.Parallel)
		{
			if (g_ai_space != nullptr && ai().get_alife() != nullptr)
				m_map_manager->Update();
		}
		else
			Device.seqParallel.push_back(xr_make_delegate(m_map_manager, &CMapManager::Update));
	}
	// Inherited update
	inherited::OnFrame();
#ifdef IXRAY_TRACE
	CarTrace.Publish(*this);
#endif

	// Grass trample: stamp marks for dynamic objects near the actor
	if (!g_dedicated_server && ::Render->detail_trample_enabled() && g_pGameLevel && g_pGameLevel->CurrentViewEntity())
	{
		CObject* actor = g_pGameLevel->CurrentViewEntity();
		const Fvector& apos = actor->Position();

		float actorR = 0.5f;
		if (actor->Visual())
		{
			const Fbox& bb = actor->BoundingBox();
			float hx = (bb.max.x - bb.min.x) * 0.5f;
			float hz = (bb.max.z - bb.min.z) * 0.5f;
			actorR = std::max(hx, hz);
		}
		::Render->detail_trample_mark(apos.x, apos.y, apos.z, actorR, 1.0f, true);

		static xr_vector<ISpatialShared> trample_q;
		trample_q.clear();
		g_SpatialSpace->q_sphere(trample_q, 0,
			ESPATIAL_TYPE::COLLIDEABLE | ESPATIAL_TYPE::ACTOR | ESPATIAL_TYPE::AI | ESPATIAL_TYPE::ITEM | ESPATIAL_TYPE::PHYSIC_SHELL_HOLDER,
			apos, ::Render->detail_trample_draw_radius());

		for (ISpatialShared& SS : trample_q)
		{
			ISpatial* S = SS.get();
			if (!S) continue;
			CObject* O = S->dcast_CObject();
			if (!O || O == actor || O->getDestroy()) continue;

			// Cars press grass with their collision footprint, not with the
			// bounding sphere used for other dynamic objects.
			if (CCar* Car = smart_cast<CCar*>(O))
			{
				Car->StampGrassTrample();
				continue;
			}

			const Fvector& p = O->Position();
			float r = 0.5f;
			if (O->Visual())
			{
				const Fbox& bb = O->BoundingBox();
				float hx = (bb.max.x - bb.min.x) * 0.5f;
				float hz = (bb.max.z - bb.min.z) * 0.5f;
				r = std::max(hx, hz);
			}

			::Render->detail_trample_mark(p.x, p.y, p.z, r, 1.0f);
		}
	}

	// Draw client/server stats
	if (!g_dedicated_server && psDeviceFlags.test(rsStatistic))
	{
		CGameFont* F = UI().Font().pFontDI;
		if (!UseDirectConnection())
		{
			if (IsServer())
			{
				const IServerStatistic* S = Server->GetStatistic();
				F->SetHeight	(0.015f);
				F->OutSetI	(0.0f,0.5f);
				F->SetColor(color_xrgb(0, 255, 0));
				F->OutNext("IN:  %4d/%4d (%2.1f%%)", S->bytes_in_real, S->bytes_in, 100.f * float(S->bytes_in_real) / float(S->bytes_in));
				F->OutNext("OUT: %4d/%4d (%2.1f%%)", S->bytes_out_real, S->bytes_out, 100.f * float(S->bytes_out_real) / float(S->bytes_out));
				F->OutNext("client_2_sever ping: %d", net_Statistic.getPing());
				F->OutNext("SPS/Sended : %4d/%4d", S->dwBytesPerSec, S->dwBytesSended);
				F->OutNext("sv_urate/cl_urate : %4d/%4d", psNET_ServerUpdate, psNET_ClientUpdate);

				F->SetColor(color_xrgb(255, 255, 255));

				struct net_stats_functor
				{
					xrServer* m_server;
					CGameFont* F;
					void operator()(IClient* C)
					{
						m_server->UpdateClientStatistic(C);
						F->OutNext("0x%08x: P(%d), BPS(%2.1fK), MRR(%2d), MSR(%2d), Retried(%2d), Blocked(%2d)",
							//Server->game->get_option_s(*C->Name,"name",*C->Name),
							C->ID.value(),
							C->stats.getPing(),
							float(C->stats.getBPS()),// /1024,
							C->stats.getMPS_Receive(),
							C->stats.getMPS_Send(),
							C->stats.getRetriedCount(),
							C->stats.dwTimesBlocked
						);
					}
				};
				net_stats_functor tmp_functor;
				tmp_functor.m_server = Server;
				tmp_functor.F = F;
				Server->ForEachClientDo(tmp_functor);
			}
			if (IsClient())
			{
				IPureClient::UpdateStatistic();
				
				F->SetHeight(0.015f);
				F->OutSetI	(0.0f,0.5f);
				F->SetColor(color_xrgb(0, 255, 0));
				F->OutNext("client_2_sever ping: %d", net_Statistic.getPing());
				F->OutNext("sv_urate/cl_urate : %4d/%4d", psNET_ServerUpdate, psNET_ClientUpdate);

				F->SetColor(color_xrgb(255, 255, 255));
				F->OutNext("BReceivedPs(%2d), BSendedPs(%2d), Retried(%2d), Blocked(%2d)",
					net_Statistic.getReceivedPerSec(),
					net_Statistic.getSendedPerSec(),
					net_Statistic.getRetriedCount(),
					net_Statistic.dwTimesBlocked);
#ifdef DEBUG
				if (!pStatGraphR)
				{
					pStatGraphR = new CStatGraph();
					pStatGraphR->SetRect(50, 700, 300, 68, 0xff000000, 0xff000000);
					//m_stat_graph->SetGrid(0, 0.0f, 10, 1.0f, 0xff808080, 0xffffffff);
					pStatGraphR->SetMinMax(0.0f, 65536.0f, 1000);
					pStatGraphR->SetStyle(CStatGraph::stBarLine);
					pStatGraphR->AppendSubGraph(CStatGraph::stBarLine);
				}
				pStatGraphR->AppendItem(float(net_Statistic.getBPS()), 0xff00ff00, 0);
				F->OutSet(20.f, 700.f);
				F->OutNext("64 KBS");

#endif
			}
		}
	}
	else
	{
#ifdef DEBUG
		if (pStatGraphR)
			xr_delete(pStatGraphR);
#endif
	}
#ifdef DEBUG
	g_pGamePersistent->Environment().m_paused = m_bEnvPaused;
#endif
	if (game)
	{
		g_pGamePersistent->Environment().SetGameTime(GetEnvironmentGameDayTimeSec(), game->GetEnvironmentGameTimeFactor());
	}

	// update static sounds & gc
	// Parallel (viewer) sessions run the inline path: seqParallel jobs execute on
	// the GameThread where the Level() slot is not lent to this session.
	if (LevelDesc.Parallel)
	{
		m_level_sound_manager->Update();
		// Scriptless sandbox levels have no level script process to GC.
		if (HasLevelResource(ELevelResource::LevelScripts))
			script_gc();
	}
	else
	{
		Device.seqParallel.push_back(xr_make_delegate(m_level_sound_manager, &CLevelSoundManager::Update));
		Device.seqParallel.push_back(xr_make_delegate(this, &CLevel::script_gc));
	}

	//-----------------------------------------------------
	if (pStatGraphR)
	{
		static	float fRPC_Mult = 10.0f;
		static	float fRPS_Mult = 1.0f;

		pStatGraphR->AppendItem(float(m_dwRPC) * fRPC_Mult, 0xffff0000, 1);
		pStatGraphR->AppendItem(float(m_dwRPS) * fRPS_Mult, 0xff00ff00, 0);
	}

	if (m_electronics_problems_manager != nullptr)
	{
		m_electronics_problems_manager->UpdateCL();
	}

	// Parallel (viewer) sessions: drain the session-local parallel-job queue
	// (rerouted from Device.seqParallel by SeqParallelPush) here, on the primary
	// thread, where this session's level slot is lent by its ticker.
	if (LevelDesc.Parallel && !ParallelJobs.empty())
	{
		xr_vector<xr_delegate<void()>> jobs;
		jobs.swap(ParallelJobs);
		for (const xr_delegate<void()>& job : jobs)
		{
			if (job)
				job();
		}
	}
}

void CLevel::script_gc()
{
	PROF_EVENT("m_ph_commander");
	try
	{
		// A degraded level may have no level script process at all.
		if (RemoteServer == nullptr)
		{
			if (CScriptProcess* process = ai().script_engine().script_process(ScriptEngine::eScriptProcessorLevel))
				process->update();
		}

		m_ph_commander->update();
		m_ph_commander_scripts->update();
	}
	catch (...)
	{
	}
}

#ifdef DEBUG_PRECISE_PATH
void test_precise_path	();
#endif

#ifdef DEBUG
extern	Flags32	dbg_net_Draw_Flags;
#endif

extern UI_API void draw_wnds_rects();

bool CLevel::RenderCarUI3DQuery()
{
	return CarUI3DManager != nullptr && !CarUI3DManager->Empty();
}

void CLevel::RenderCarUI3D()
{
	if (CarUI3DManager)
	{
		CarUI3DManager->OnRender();
	}
}

void CLevel::OnRender()
{
	// A parallel (viewer) session renders through the viewer's pass: its own
	// context lent, its own render target - never the primary session's frame.
	if (LevelDesc.Parallel)
	{
		ImUtils::Viewer::RenderParallelPass(this);
		return;
	}

	inherited::OnRender();

	if (!game)
		return;

#ifdef DEBUG_DRAW
	// The debug overlay changes the global stat font height. Save it here so
	// pFontStat users such as rs_car_info keep their normal size when debug
	// is toggled off.
	float SavedFontStatHeight = 0.f;
	bool RestoreFontStatHeight = false;
#endif

	Game().OnRender();
	ScriptPlacement::Draw(*this);
	//  
	//Device.Statistic->TEST1.Begin();
	//Device.Statistic->TEST1.End();
	// c 

	if (g_actor && g_actor->g_Alive() && WorldSpaceUIManager)
	{
		WorldSpaceUIManager->OnRender();
	}

	if (g_hud)
		HUD().RenderUI();

#ifdef DEBUG
	draw_wnds_rects();
	if (physics_world())
		physics_world()->OnRender();

	if (ai().get_level_graph() && ai().level_graph().has_nodes() && dynamic_cast<CLevelGraph*>(&ai().level_graph()))
		dynamic_cast<CLevelGraph*>(&ai().level_graph())->render();

#endif // DEBUG

#ifdef DEBUG_DRAW
	CDB::MODEL* env_model = Sound->get_geometry_env();
	if (bDebug && env_model) {
		for (const auto& zone : XRay::Sound::Mixer::GetZones()) {
			m_debug_renderer->draw_aabb(zone.min, zone.max, 0xFF00FFFF);
		}
	}

	if (bDebug) {
		for (const auto& slot : XRay::Sound::Mixer::GetSlots()) {
			if ((slot.flags & (u16)XRay::Sound::Mixer::Flags::Spatial) == 0) {
				continue;
			}

			const Fvector& pos = slot.parameters[(u32)XRay::Sound::Mixer::ParameterId::Position];
			const Fvector& distances = slot.parameters[(u32)XRay::Sound::Mixer::ParameterId::DistanceRange];

			u32 color = 0;
			float dist = Device.vCameraPosition.distance_to(pos);
			if (dist > distances.y) {
				if (slot.state == XRay::Sound::Mixer::State::Playing) {
					color = 0x752DA6FF;
				} else {
					color = 0xFC9D03FF;
				}
			} else {
				color = 0x45A62DFF;
			}

			Fmatrix mtx; mtx.translate(pos);
			m_debug_renderer->draw_ellipse(mtx, color);
		}
	}

#ifdef DEBUG_PRECISE_PATH
	test_precise_path		();
#endif

	CObject* current_entity = CurrentEntity();

	if (CAI_Stalker* stalker = current_entity != nullptr ? current_entity->cast_stalker() : nullptr)
	{
		stalker->OnRender();
	}

	if (bDebug)
	{
		for (u32 I = 0; I < Level().Objects.o_count(); I++)
		{
			CObject* _O = Level().Objects.o_get_by_iterator(I);

			if (CAI_Stalker* stalker = _O != nullptr ? _O->cast_stalker() : nullptr)
			{
				stalker->OnRender();
			}

			if (CCreature* monster = _O != nullptr ? _O->cast_creature() : nullptr)
			{
				monster->OnRender();
			}

			if (CPhysicObject* physic_object = _O != nullptr ? _O->cast_physics_object() : nullptr)
			{
				physic_object->OnRender();
			}

			if (CSpaceRestrictor* space_restrictor = _O != nullptr ? _O->cast_restrictor() : nullptr)
			{
				space_restrictor->OnRender();
			}

			if (CLevelChanger* lchanger = _O != nullptr ? _O->cast_level_changer() : nullptr)
			{
				lchanger->OnRender();
			}

			if (CClimableObject* climable = _O != nullptr ? _O->cast_climable_object() : nullptr)
			{
				climable->OnRender();
			}

			if (CTeamBaseZone* team_base_zone = _O != nullptr ? _O->cast_team_base_zone() : nullptr)
			{
				team_base_zone->OnRender();
			}

			if (!IsGameTypeSingle())
			{
				if (PIItem pIItem = _O != nullptr ? _O->cast_inventory_item() : nullptr)
				{
					pIItem->OnRender();
				}
			}

#ifdef DEBUG
			if (dbg_net_Draw_Flags.test(dbg_draw_skeleton)) //draw skeleton
			{
				CGameObject* pGO = _O != nullptr ? _O->cast_game_object() : nullptr;
				if (pGO != nullptr && pGO != Level().CurrentViewEntity() && !pGO->H_Parent())
				{
					if (pGO->Position().distance_to_sqr(Device.vCameraPosition) < 400.0f)
					{
						pGO->dbg_DrawSkeleton();
					}
				}
			};
#endif
		}
		//  [7/5/2005]
		if (Server && Server->game) 
			Server->game->OnRender();

		//  [7/5/2005]
#ifdef DEBUG
		ObjectSpace.dbgRender	();
#endif

		//---------------------------------------------------------------------
		SavedFontStatHeight = UI().Font().pFontStat->GetHeight();
		RestoreFontStatHeight = true;

		UI().Font().pFontStat->OutSet		(170,630);
		UI().Font().pFontStat->SetHeight	(16.0f);
		UI().Font().pFontStat->SetColor	(0xffff0000);

		if(Server)UI().Font().pFontStat->OutNext	("Client Objects:      [%d]",Server->GetEntitiesNum());
		UI().Font().pFontStat->OutNext		("Server Objects:      [%d]",Objects.o_count());
		UI().Font().pFontStat->OutNext		("Interpolation Steps: [%d]", Level().GetInterpolationSteps());
		if (Server)
		{
			UI().Font().pFontStat->OutNext	("Server updates size: [%d]", Server->GetLastUpdatesSize());
		}
		UI().Font().pFontStat->SetHeight	(8.0f);
		//---------------------------------------------------------------------
	}
#endif

#ifdef DEBUG
	if (bDebug) {
		DBG().draw_object_info();
		DBG().draw_text();
		DBG().draw_level_info();
	}

	debug_renderer().render();
	
	DBG().draw_debug_text();

	if (psAI_Flags.is(aiVision))
	{
		for (u32 I=0; I < Level().Objects.o_count(); I++)
		{
			CObject* object = Objects.o_get_by_iterator(I);
			CAI_Stalker* stalker_ = object != nullptr ? object->cast_stalker() : nullptr;
			if (stalker_ == nullptr)
			{
				continue;
			}

			stalker_->dbg_draw_vision();
		}
	}


	if (psAI_Flags.test(aiDrawVisibilityRays))
	{
		for (u32 I=0; I < Level().Objects.o_count(); I++)
		{
			CObject* object = Objects.o_get_by_iterator(I);
			CAI_Stalker* stalker_ = object != nullptr ? object->cast_stalker() : nullptr;
			if (stalker_ == nullptr)
			{
				continue;
			}

			stalker_->dbg_draw_visibility_rays();
		}
	}
#elif defined(DEBUG_DRAW)
	debug_renderer().render();
#endif

#ifdef DEBUG_DRAW
	if (RestoreFontStatHeight)
		UI().Font().pFontStat->SetHeight(SavedFontStatHeight);
	UI().RenderFont();
#endif
}

void CLevel::OnEvent(EVENT E, u64 P1, u64 /**P2/**/)
{
	if (E == eEntitySpawn)
	{
		char	Name[128];	Name[0] = 0;
		sscanf((const char*)P1, "%127s", Name);
		Level().g_cl_Spawn(Name, 0xff, M_SPAWN_OBJECT_LOCAL, Fvector().set(0, 0, 0));
	}
	else if (E == eChangeRP && P1) 
	{
	}
	else if (E == eDemoPlay && P1) 
	{
		char* name = (char*)P1;
		string_path RealName;
		xr_strcpy(RealName, name);
		xr_strcat(RealName, ".xrdemo");
		Cameras().AddCamEffector(new CDemoPlay(RealName, 1.3f, 0));
	}
	else if (E == eChangeTrack && P1)
	{
		// int id = atoi((char*)P1);
		// Environment->Music_Play(id);
	}
	else if (E == eEnvironment)
	{
		// int id=0; float s=1;
		// sscanf((char*)P1,"%d,%f",&id,&s);
		// Environment->set_EnvMode(id,s);
	}
}

void CLevel::AddObject_To_Objects4CrPr(CGameObject* pObj)
{
	if (pObj == nullptr)
	{
		return;
	}

	for (OBJECTS_LIST_it OIt = pObjects4CrPr.begin(); OIt != pObjects4CrPr.end(); OIt++)
	{
		if (*OIt == pObj)
		{
			return;
		}
	}

	pObjects4CrPr.push_back(pObj);

}

void CLevel::AddActor_To_Actors4CrPr(CGameObject* pActor)
{
	if (pActor == nullptr)
	{
		return;
	}

	if (pActor->cast_actor() == nullptr)
	{
		return;
	}

	for (OBJECTS_LIST_it AIt = pActors4CrPr.begin(); AIt != pActors4CrPr.end(); AIt++)
	{
		if (*AIt == pActor)
		{
			return;
		}
	}

	pActors4CrPr.push_back(pActor);
}

void	CLevel::RemoveObject_From_4CrPr		(CGameObject* pObj)
{
	if (!pObj) return;
	
	OBJECTS_LIST_it OIt = std::find(pObjects4CrPr.begin(), pObjects4CrPr.end(), pObj);
	if (OIt != pObjects4CrPr.end())
	{
		pObjects4CrPr.erase(OIt);
	}

	OBJECTS_LIST_it AIt = std::find(pActors4CrPr.begin(), pActors4CrPr.end(), pObj);
	if (AIt != pActors4CrPr.end())
	{
		pActors4CrPr.erase(AIt);
	}
}

void CLevel::make_NetCorrectionPrediction	()
{
	m_bNeed_CrPr	= false;
	m_bIn_CrPr		= true;
	u64 NumPhSteps = physics_world()->StepsNum();
	physics_world()->StepsNum() -= m_dwNumSteps;
	if(ph_console::g_bDebugDumpPhysicsStep&&m_dwNumSteps>10)
	{
		Msg("!!!TOO MANY PHYSICS STEPS FOR CORRECTION PREDICTION = %d !!!",m_dwNumSteps);
		m_dwNumSteps = 10;
	};
//////////////////////////////////////////////////////////////////////////////////
	physics_world()->Freeze();

	//setting UpdateData and determining number of PH steps from last received update
	for	(OBJECTS_LIST_it OIt = pObjects4CrPr.begin(); OIt != pObjects4CrPr.end(); OIt++)
	{
		CGameObject* pObj = *OIt;
		if (!pObj) continue;
		pObj->PH_B_CrPr();
	};
//////////////////////////////////////////////////////////////////////////////////
	//first prediction from "delivered" to "real current" position
	//making enought PH steps to calculate current objects position based on their updated state	
	
	for (u32 i =0; i<m_dwNumSteps; i++)	
	{
		physics_world()->Step();

		for	(OBJECTS_LIST_it AIt = pActors4CrPr.begin(); AIt != pActors4CrPr.end(); AIt++)
		{
			CGameObject* pActor = *AIt;
			if (!pActor || pActor->CrPr_IsActivated()) continue;
			pActor->PH_B_CrPr();
		};
	};
//////////////////////////////////////////////////////////////////////////////////
	for	(OBJECTS_LIST_it OIt = pObjects4CrPr.begin(); OIt != pObjects4CrPr.end(); OIt++)
	{
		CGameObject* pObj = *OIt;
		if (!pObj) continue;
		pObj->PH_I_CrPr();
	};
//////////////////////////////////////////////////////////////////////////////////
	if (!InterpolationDisabled())
	{
		for (u32 i =0; i<InterpSteps; i++)	//second prediction "real current" to "future" position
		{
			physics_world()->Step();
#ifdef DEBUG
/*
			for	(OBJECTS_LIST_it OIt = pObjects4CrPr.begin(); OIt != pObjects4CrPr.end(); OIt++)
			{
				CGameObject* pObj = *OIt;
				if (!pObj) continue;
				pObj->PH_Ch_CrPr();
			};
*/
#endif
		}
		//////////////////////////////////////////////////////////////////////////////////
		for	(OBJECTS_LIST_it OIt = pObjects4CrPr.begin(); OIt != pObjects4CrPr.end(); OIt++)
		{
			CGameObject* pObj = *OIt;
			if (!pObj) continue;
			pObj->PH_A_CrPr();
		};
	};
	physics_world()->UnFreeze();

	physics_world()->StepsNum() = NumPhSteps;
	m_dwNumSteps = 0;
	m_bIn_CrPr = false;

	pObjects4CrPr.clear();
	pActors4CrPr.clear();
};

u32			CLevel::GetInterpolationSteps	()
{
	return InterpSteps;
};

void		CLevel::UpdateDeltaUpd	( u32 LastTime )
{
	u32 CurrentDelta = LastTime - m_dwLastNetUpdateTime;
	if (CurrentDelta < m_dwDeltaUpdate) 
		CurrentDelta = iFloor(float(m_dwDeltaUpdate * 10 + CurrentDelta) / 11);

	m_dwLastNetUpdateTime = LastTime;
	m_dwDeltaUpdate = CurrentDelta;

	if (0 == Interpolation) ReculcInterpolationSteps();
	else 
		if (Interpolation>0)
		{
			InterpSteps = iCeil(Interpolation / fixed_step);
		}
};

void CLevel::ReculcInterpolationSteps ()
{
	InterpSteps			= iFloor(float(m_dwDeltaUpdate) / (fixed_step*1000));
	if (InterpSteps > 60) InterpSteps = 60;
	if (InterpSteps < 3)	InterpSteps = 3;
};

bool CLevel::InterpolationDisabled	()
{
	return Interpolation < 0;
}

void CLevel::SetNumCrSteps(u32 NumSteps)
{
	m_bNeed_CrPr = true;
	if (m_dwNumSteps > NumSteps) return;
	m_dwNumSteps = NumSteps;
	if (m_dwNumSteps > 1000000)
	{
		VERIFY(0);
	}
};

ALife::_TIME_ID CLevel::GetStartGameTime()
{
	return			(game->GetStartGameTime());
}

ALife::_TIME_ID CLevel::GetGameTime()
{
	// the level exists before the game state does, and the renderer polls this every frame
	if (!game)
		return 0;

	return			(game->GetGameTime());
}

ALife::_TIME_ID CLevel::GetEnvironmentGameTime() const
{
    return (game->GetEnvironmentGameTime());
}

u8 CLevel::GetDayTime() 
{ 
	u32 dummy32, hours;
	GetGameDateTime(dummy32, dummy32, dummy32, hours, dummy32, dummy32, dummy32);
	VERIFY	(hours<256);
	return	u8(hours); 
}

float CLevel::GetGameDayTimeSec()
{
	return	(float(s64(GetGameTime() % (24*60*60*1000)))/1000.f);
}

u32 CLevel::GetGameDayTimeMS()
{
	return	(u32(s64(GetGameTime() % (24*60*60*1000))));
}

float CLevel::GetEnvironmentTimeFactor() const
{
    if (!game)
        return 0.0f;
    return game->GetEnvironmentGameTimeFactor();
}

void CLevel::SetEnvironmentTimeFactor(const float fTimeFactor)
{
    if (!game)
        return;
    game->SetEnvironmentGameTimeFactor(fTimeFactor);
}

float CLevel::GetEnvironmentGameDayTimeSec() const
{
	return	(float(s64(GetEnvironmentGameTime() % (24*60*60*1000)))/1000.f);
}

void CLevel::GetGameDateTime	(u32& year, u32& month, u32& day, u32& hours, u32& mins, u32& secs, u32& milisecs)
{
	split_time(GetGameTime(), year, month, day, hours, mins, secs, milisecs);
}

float CLevel::GetGameTimeFactor()
{
    return game->GetGameTimeFactor();
}

void CLevel::SetGameTimeFactor(const float fTimeFactor)
{
	game->SetGameTimeFactor(fTimeFactor);
}

void CLevel::SetGameTimeFactor(ALife::_TIME_ID GameTime, const float fTimeFactor)
{
	game->SetGameTimeFactor(GameTime, fTimeFactor);
}

void CLevel::SetEnvironmentGameTimeFactor(u64 const& GameTime, float const& fTimeFactor)
{
	if (!game)
		return;

	game->SetEnvironmentGameTimeFactor(GameTime, fTimeFactor);
}

void CLevel::OnFrameworkFrame()
{
	if (!FrameworkOnFrame.is_valid())
		return;
	CScriptEngine* engine = Services.ScriptEngine != nullptr ? Services.ScriptEngine : g_pScriptEngine;
	if (engine == nullptr)
		return;
	FrameworkOnFrame();
}

bool CLevel::IsServer ()
{
	return Server != nullptr && !IsDemoPlayStarted();
}

bool CLevel::IsClient ()
{
	if (IsDemoPlayStarted())
		return true;
	
	if (Server)
		return false;
	
	//return (Server->GetClientsCount() == 0);
	return true;
}

void CLevel::ReleaseAlifeScriptBindings()
{
	xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
	for (u32 Index = 0; Index < Objects.o_count(); ++Index)
	{
		CObject* Item = Objects.o_get_by_iterator(Index);
		CGameObject* Object = Item != nullptr ? Item->cast_game_object() : nullptr;
		if (Object != nullptr)
		{
			Object->clear();
		}
	}
	xr_delete(m_upgrade_manager);
	xr_delete(m_electronics_problems_manager);
}

void CLevel::OnAlifeSimulatorUnLoaded()
{
	xrCriticalSectionGuard guard(MapManager().UpdateCS);
	MapManager().ReleaseStorage();
	GameTaskManager()->ReleaseStorage();
}

void CLevel::OnAlifeSimulatorLoaded()
{
	PROF_EVENT(__FUNCTION__);
	{
		xrCriticalSectionGuard guard(MapManager().UpdateCS);
		ResetWorldTeardown();
		MapManager().ResetStorage();
		MapManager().BindStorageContext();
		GameTaskManager()->ResetStorage();
	}

	if ((IsGameTypeSingle() || IsServer()) && m_upgrade_manager == nullptr)
		m_upgrade_manager = new inventory::upgrade::Manager();
	if ((IsGameTypeSingle() || IsServer()) && m_electronics_problems_manager == nullptr)
		m_electronics_problems_manager = new CElectronicsProblemsManager();
}

void CLevel::OnSessionTerminate(const char* reason)
{
	if (!IsParallel())
	{
		MainMenu()->OnSessionTerminate(reason);
		return;
	}
	Msg("* Level client: server session ended (%s)", reason != nullptr ? reason : "unknown");
	if (Services.AI != nullptr)
		Services.AI->SetAlifeBorrowed(nullptr);
	if (RemoteServer != nullptr)
		RemoteServer->DisconnectLocalClient(RemoteClientID);
	RemoteServer = nullptr;
	RemoteClientID.set(0);
	connected_to_server = false;
	net_start_result_total = false;
	net_Disconnected = true;
	net_Syncronised = false;
}

u32	GameID()
{
	return Game().Type();
}

#include "CustomDetectorZones.h"
CZoneList* CLevel::create_hud_zones_list()
{
	hud_zones_list = new CZoneList();
	hud_zones_list->clear();
	return hud_zones_list;
}
u32 CLevel::ReloadMonsterLogicOptions()
{
	u32 Count = 0;
	for (u32 Index = 0; Index < Objects.o_count(); ++Index)
	{
		CObject* Object = Objects.o_get_by_iterator(Index);
		CBaseMonster* Monster = Object ? Object->cast_base_monster() : nullptr;
		if (Monster && !Monster->getDestroy())
		{
			Monster->ReloadMonsterLogicOptions();
			++Count;
		}
	}
	return Count;
}

void CLevel::SetMonsterLogicDraw(bool Enabled)
{
	MonsterEnemySharingDebug().SetEnabled(Enabled);
}

#if defined(IXRAY_UNIT_TEST)
void CLevel::SetScriptEngineForTest(CScriptEngine* Engine)
{
	if (g_ai_space != nullptr)
	{
		g_ai_space->m_script_engine = Engine;
	}
	g_pScriptEngine = Engine;
}
#endif
