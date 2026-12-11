#include "StdAfx.h"
#include "pch_script.h"
#include "xrServer_Objects_ALife_All.h"
#include "Level.h"
#include "game_cl_base.h"
#include "NET_Queue.h"
#include "ai_space.h"
#include "alife_simulator.h"
#include "game_level_cross_table.h"
#include "level_graph.h"
#include "client_spawn_manager.h"
#include "../xrEngine/xr_object.h"
#include "../xrEngine/IGame_Persistent.h"
#include "patrol_path_params.h"

struct CLevel::LocalSquadSpawnContext
{
	u64 ParentToken;
	xr_vector<NET_Event> Children;
};

bool CLevel::QueueClientGeneratedSquadChild(const CSE_Abstract& Child, NET_Packet& Packet)
{
	if (!ActiveLocalSquadSpawn || Child.ID_Parent == ALife::INVALID_OBJECT_ID)
	{
		return false;
	}
	auto* Alife = ai().get_alife();
	const auto Token = Alife ? Alife->RecordSquadClientSpawnChild(ActiveLocalSquadSpawn->ParentToken, Child) : 0;
	if (!Token)
	{
		return false;
	}

	PROF_EVENT("Spawn: Queue local squad child");
#ifdef IXRAY_PROFILER_TRACY
	ZoneValue((u64(Child.ID_Parent) << 16) | Child.ID);
#endif
	NET_Event Event{};
	Event.import(Packet);
	Event.SquadSpawnToken = Token;
	ActiveLocalSquadSpawn->Children.push_back(std::move(Event));
	return true;
}

void CLevel::cl_Process_Spawn(NET_Packet& P, u64 Token)
{
	// Begin analysis
	shared_str			s_name;
	P.r_stringZ			(s_name);
	PROF_EVENT("cl_Process_Spawn")
	// Create DC (xrSE)
	CSE_Abstract*	E	= F_entity_Create	(*s_name);
	R_ASSERT2(E, *s_name);


	E->Spawn_Read		(P);
	if (E->s_flags.is(M_SPAWN_UPDATE))
		E->UPDATE_Read	(P);

#ifdef IXRAY_PROFILER_TRACY
	if (s_name.size() != 0)
	{
		ZoneText(*s_name, s_name.size());
	}
	ZoneValue(E->ID);
#endif

	auto* Alife = Token ? ai().get_alife() : nullptr;
	auto Result = ESquadClientSpawnResult::ConfigurationRejected;
	const xr_scope_exit AckSquadPacket([&]
	{
		if (Alife && ai().get_alife() == Alife)
		{
			Alife->OnSquadClientSpawnPacket(Token, Result);
		}
	});

	if (!E->match_configuration())
	{
		F_entity_Destroy(E);
		return;
	}
//-------------------------------------------------
//.	Msg ("M_SPAWN - %s[%d][%x] - %d %d", *s_name,  E->ID, E,E->ID_Parent, Device.dwFrame);
//-------------------------------------------------
	//force object to be local for server client
	if (OnServer())		{
		E->s_flags.set(M_SPAWN_OBJECT_LOCAL, true);
	};

	/*
	game_spawn_queue.push_back(E);
	if (g_bDebugEvents)		ProcessGameSpawns();
	/*/
	const bool TrackAttachment = Alife && E->ID_Parent != ALife::INVALID_OBJECT_ID;
	bool Attached = false;
	const bool Spawned = g_sv_Spawn(E, TrackAttachment ? &Attached : nullptr, Alife ? Token : 0);
	Result = !Spawned ? ESquadClientSpawnResult::SpawnFailed :
		(TrackAttachment && !Attached ? ESquadClientSpawnResult::AttachmentRejected : ESquadClientSpawnResult::Success);
	F_entity_Destroy			(E);
	//*/
};

void CLevel::g_cl_Spawn		(const char* name, u8 rp, u16 flags, Fvector pos)
{
	// Create
	CSE_Abstract*		E	= F_entity_Create(name);
	VERIFY				(E);

	// Fill
	E->s_name			= name;
	E->set_name_replace	("");
//.	E->s_gameid			=	u8(GameID());
	E->s_RP				=	rp;
	E->ID				=	0xffff;
	E->ID_Parent		=	0xffff;
	E->ID_Phantom		=	0xffff;
	E->s_flags.assign	(flags);
	E->RespawnTime		=	0;
	E->o_Position		= pos;

	// Send
	NET_Packet			P;
	E->Spawn_Write		(P,true);
	Send				(P,net_flags(true));

	// Destroy
	F_entity_Destroy	(E);
}

#ifdef DEBUG
	extern Flags64				psAI_Flags;
	extern float				debug_on_frame_gather_stats_frequency;
#	include "ai_debug.h"
#endif // DEBUG

bool CLevel::g_sv_Spawn		(CSE_Abstract* E, bool* Attached, u64 SquadSpawnToken)
{
	PROF_EVENT("CLevel::g_sv_Spawn");
	//-----------------------------------------------------------------
//	CTimer		T(false);

#ifdef DEBUG
//	Msg					("* CLIENT: Spawn: %s, ID=%d", *E->s_name, E->ID);
#endif

	// Optimization for single-player only	- minimize traffic between client and server
	if	(GameID()	== eGameIDSingle)		psNET_Flags.set	(NETFLAG_MINIMIZEUPDATES,true);
	else								psNET_Flags.set	(NETFLAG_MINIMIZEUPDATES,false);

	// Client spawn
//	T.Start		();
	CObject* O;
	{
		PROF_EVENT("Spawn: Create client object");
		O = Objects.Create(*E->s_name);
	}

	LocalSquadSpawnContext LocalSpawn{SquadSpawnToken, {}};
	const xr_scope_exit QueueChildren([&]
	{
		if (LocalSpawn.Children.empty())
		{
			return;
		}
		// Hand the children back to the existing drain after the owner has finished.
		// A synchronous world reset invalidates the receipt, even on ID/address reuse.
		auto* Alife = ai().get_alife();
		if (!Alife)
			return;
		const bool Current = Alife->IsCurrentSquadClientSpawnPacket(SquadSpawnToken);
		for (auto& Event : LocalSpawn.Children)
		{
			if (Current)
				game_events->queue.push_back(std::move(Event));
			else
				Alife->OnSquadClientSpawnPacket(Event.SquadSpawnToken, ESquadClientSpawnResult::Discarded);
		}
	});

	bool Spawned;
	{
		auto* Previous = ActiveLocalSquadSpawn;
		ActiveLocalSquadSpawn = SquadSpawnToken && psNET_direct_connect && !IsDemoPlay() && !IsDemoSaveStarted() ?
			&LocalSpawn : nullptr;
		const xr_scope_exit RestoreParent([&] { ActiveLocalSquadSpawn = Previous; });
		Spawned = O && O->net_Spawn(E);
	}
	if (!Spawned)
	{
		if (O)
		{
			O->net_Destroy();
			if (!g_dedicated_server)
			{
				client_spawn_manager().clear(O->ID());
			}
			Objects.Destroy(O);
		}
		Msg("! Failed to spawn entity '%s'", *E->s_name);
		return false;
	} else {
		if(!g_dedicated_server)
			client_spawn_manager().callback(O);
		//Msg			("--spawn--SPAWN: %f ms",1000.f*T.GetAsync());
		
		if ((E->s_flags.is(M_SPAWN_OBJECT_LOCAL)) && 
			(E->s_flags.is(M_SPAWN_OBJECT_ASPLAYER)) )	
		{
			if (IsDemoPlayStarted())
			{
				if (E->s_flags.is(M_SPAWN_OBJECT_PHANTOM))
				{
					SetControlEntity	(O);
					SetEntity			(O);	//do not switch !!!
					SetDemoSpectator	(O);
				}
			} else
			{
				if (CurrentEntity() != nullptr) 
				{
					CGameObject* pGO = CurrentEntity()->cast_game_object();
					if (pGO)
					{
						pGO->On_B_NotCurrentEntity();
					}
				}
				SetControlEntity	(O);
				SetEntity			(O);	//do not switch !!!
			}
		}

		if (0xffff != E->ID_Parent)	
		{
			PROF_EVENT("Spawn: Attach to parent");
			/*
			// Generate ownership-event
			NET_Packet			GEN;
			GEN.w_begin			(M_EVENT);
			GEN.w_u32			(E->m_dwSpawnTime);//-NET_Latency);
			GEN.w_u16			(GE_OWNERSHIP_TAKE);
			GEN.w_u16			(E->ID_Parent);
			GEN.w_u16			(u16(O->ID()));
			game_events->insert	(GEN);
			/*/
			NET_Packet	GEN;
			GEN.write_start();
			GEN.read_start();
			GEN.w_u16			(u16(O->ID()));
			cl_Process_Event(E->ID_Parent, GE_OWNERSHIP_TAKE, GEN);
			if (Attached)
			{
				const auto* Child = Objects.net_Find(E->ID);
				const auto* Parent = Objects.net_Find(E->ID_Parent);
				*Attached = Child && Parent && !Child->getDestroy() && !Parent->getDestroy() && Child->H_Parent() == Parent;
			}
			//*/
		}
	}

	/*if (E->s_flags.is(M_SPAWN_UPDATE)) {
		NET_Packet				temp;
		temp.B.count			= 0;
		E->UPDATE_Write			(temp);
		if (temp.B.count > 0)
		{
			temp.r_seek				(0);
			O->net_Import			(temp);
		}
		}*/ //:(

	//---------------------------------------------------------
	Game().OnSpawn(O);
	return true;
}

CSE_Abstract *CLevel::spawn_item		(const char* section, const Fvector &position, u32 level_vertex_id, u16 parent_id, bool return_item)
{
	CSE_Abstract			*abstract = F_entity_Create(section);
	R_ASSERT3				(abstract,"Cannot find item with section",section);
	CSE_ALifeDynamicObject	*dynamic_object = smart_cast<CSE_ALifeDynamicObject*>(abstract);
	if (dynamic_object && ai().get_level_graph()) {
		dynamic_object->m_tNodeID	= level_vertex_id;
		if (ai().level_graph().valid_vertex_id(level_vertex_id) && ai().get_game_graph() && ai().get_cross_table())
			dynamic_object->m_tGraphID	= ai().cross_table().vertex(level_vertex_id).game_vertex_id();
	}

	//оружие спавним с полным магазинои
	CSE_ALifeItemWeapon* weapon = abstract->cast_item_weapon();
	if(weapon)
		weapon->a_elapsed.MagazineElapsed	= weapon->get_ammo_magsize();
	
	// Fill
	abstract->s_name._set(section);
	abstract->set_name_replace	(section);
//.	abstract->s_gameid		= u8(GameID());
	abstract->o_Position	= position;
	abstract->s_RP			= 0xff;
	abstract->ID			= 0xffff;
	abstract->ID_Parent		= parent_id;
	abstract->ID_Phantom	= 0xffff;
	abstract->s_flags.assign(M_SPAWN_OBJECT_LOCAL);
	abstract->RespawnTime	= 0;

	if (!return_item) {
		NET_Packet				P;
		abstract->Spawn_Write	(P,true);
		Send					(P,net_flags(true));
		F_entity_Destroy		(abstract);
		return					(0);
	}
	else
		return				(abstract);
}

void CLevel::SpawnItem(const char* section, const Fvector& position, u32 level_vertex_id, u16 parent_id) {
	spawn_item(section, position, level_vertex_id, parent_id, false);
}

IGame_Patrol* CLevel::CreatePatrol(const char* patrol) {
	return new CPatrolPathParams(patrol);
}

void	CLevel::ProcessGameSpawns	()
{
	while (!game_spawn_queue.empty())
	{
		CSE_Abstract*	E			= game_spawn_queue.front();

		g_sv_Spawn					(E);

		F_entity_Destroy			(E);

		game_spawn_queue.pop_front	();
	}
}
