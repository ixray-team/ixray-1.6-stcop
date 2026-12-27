////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_update_manager.h
//	Created 	: 25.12.2002
//  Modified 	: 12.05.2004
//	Author		: Dmitriy Iassenev
//	Description : ALife Simulator update manager
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "alife_update_manager.h"
#include "alife_simulator_header.h"
#include "alife_time_manager.h"
#include "alife_graph_registry.h"
#include "alife_schedule_registry.h"
#include "alife_spawn_registry.h"
#include "alife_object_registry.h"
#include "ef_storage.h"
#include "xrServer.h"
#include "Level.h"
#include "graph_engine.h"
#include "../xrEngine/x_ray.h"
#include "restriction_space.h"
#include "../xrEngine/string_table.h"

using namespace ALife;
using namespace luabind; //Alundaio

extern string_path g_last_saved_game;

class CSwitchPredicate 
{
private:
	CALifeSwitchManager *m_switch_manager;

public:
	IC			CSwitchPredicate(CALifeSwitchManager *switch_manager)
	{
		m_switch_manager			= switch_manager;
	}

	IC	bool	operator()		(CALifeLevelRegistry::_iterator &i, u64 cycle_count, bool) const
	{
		if ((*i).second->m_switch_counter	== cycle_count)
			return					(false);

		(*i).second->m_switch_counter	= cycle_count;
		return						(true);
	}

	IC	void	operator()		(CALifeLevelRegistry::_iterator &i, u64 cycle_count) const
	{
#if defined(IXRAY_UNIT_TEST)
		m_switch_manager->SwitchStats.Candidates.fetch_add(1, std::memory_order_relaxed);
#endif
		m_switch_manager->switch_object((*i).second);
	}
};

CALifeUpdateManager::CALifeUpdateManager	(xrServer *server, const char* section) :
	CALifeSwitchManager		(server,section),
	CALifeSurgeManager		(server,section),
	CALifeStorageManager	(server,section),
	CALifeSimulatorBase		(server,section)
{
	shedule.t_min			= pSettings->r_s32	(section,"schedule_min");
	shedule.t_max			= pSettings->r_s32	(section,"schedule_max");
	shedule_register		();

	m_max_process_time		= pSettings->r_s32	(section,"process_time");
	m_update_monster_factor	= pSettings->r_float(section,"update_monster_factor");
	m_objects_per_update	= pSettings->r_u32	(section,"objects_per_update");
	m_changing_level		= false;
	m_first_time			= true;

	LoadCallbackGlobals(m_isOnBeforeChangeLevel, m_onBeforeChangeLevelName, "OnBeforeChangeLevel");
}

CALifeUpdateManager::~CALifeUpdateManager	()
{
	shedule_unregister		();
	SeqParallelRemove	(
		xr_delegate<void()>(
			this,
			&CALifeUpdateManager::update
		)
	);
}

float CALifeUpdateManager::shedule_Scale	()
{
	return (.5f); // (schedule_min + schedule_max)*0.5f
}

void CALifeUpdateManager::update_switch()
{
	init_ef_storage();
#if defined(IXRAY_UNIT_TEST)
	UpdateStats.SwitchPasses.fetch_add(1, std::memory_order_relaxed);
#endif

	PROF_EVENT("ALife/switch");
	graph().level().update(CSwitchPredicate(this), Device.dwPrecacheFrame > 0);
}

void CALifeUpdateManager::update_scheduled(bool init_ef)
{
	if (init_ef)
		init_ef_storage();
#if defined(IXRAY_UNIT_TEST)
	UpdateStats.ScheduledPasses.fetch_add(1, std::memory_order_relaxed);
#endif

	PROF_EVENT("ALife/scheduled");
	scheduled().update();
}

void CALifeUpdateManager::update()
{
	PROF_EVENT("AI: A-Life Update");
#if defined(IXRAY_UNIT_TEST)
	UpdateStats.UpdateCalls.fetch_add(1, std::memory_order_relaxed);
#endif
	update_switch();
	update_scheduled(false);
}

void CALifeUpdateManager::new_game_for_editor()
{
	Msg("* Creating new game...");
	unload();
	reload(m_section);
	spawns().load_from_editor();
	graph().on_load();
	server().PerformIDgen(0x0000);
	time_manager().init(m_section);
	VERIFY(can_register_objects());

	can_register_objects(false);
	spawn_new_objects();
	can_register_objects(true);

	CALifeObjectRegistry::OBJECT_REGISTRY::iterator	I = objects().objects().begin();
	CALifeObjectRegistry::OBJECT_REGISTRY::iterator	E = objects().objects().end();
	for (; I != E; ++I)
		(*I).second->on_register();

	Msg("* New game is successfully created!");
}

void CALifeUpdateManager::shedule_Update(u32 dt)
{
	if (ai().get_game_graph() == nullptr || !Level().HasLevelResource(ELevelResource::Spawn))
		return;
	ISheduled::shedule_Update(dt);

	if (!initialized())
		return;

	if (!m_first_time)
	{
		SeqParallelPush(xr_delegate<void()>(this, &CALifeUpdateManager::update));
		return;
	}

	m_first_time = false;

	PROF_EVENT("ALife/update");
	update();
}

void CALifeUpdateManager::set_process_time	(int microseconds)
{
	const float SwitchBudgetSeconds = float(microseconds) * (1.f - update_monster_factor()) / 1000000.f;
	graph().set_process_time(SwitchBudgetSeconds);
}

void CALifeUpdateManager::objects_per_update(const u32 &objects_per_update)
{
	scheduled().objects_per_update	(objects_per_update);
}

void CALifeUpdateManager::init_ef_storage() const
{
	ai().ef_storage().alife_evaluation(true);
}

bool CALifeUpdateManager::change_level	(NET_Packet &net_packet)
{
	if (m_changing_level)
		return						(false);

	if (m_isOnBeforeChangeLevel)
	{
	luabind::functor<void>	funct;
		R_ASSERT2(ai().script_engine().functor(m_onBeforeChangeLevelName, funct), "failed to get OnBeforeChangeLevel callback");
		funct(&net_packet);
	}

	//	prepare_objects_for_save		();
	// we couldn't use prepare_objects_for_save since we need 
	// get updates from client 
	// then change actor server entity 
	// then call client net_Save 
	// then restore actor server entity 
	Level().ClientSend				();

	m_changing_level				= true;
	
	GameGraph::_GRAPH_ID			safe_graph_vertex_id	= graph().actor()->m_tGraphID;
	u32								safe_level_vertex_id	= graph().actor()->m_tNodeID;
	Fvector							safe_position			= graph().actor()->o_Position;
	Fvector							safe_angles				= graph().actor()->o_Angle;
	SRotation						safe_torso				= graph().actor()->o_torso;
	
	GameGraph::_GRAPH_ID			holder_safe_graph_vertex_id = GameGraph::_GRAPH_ID(-1);
	u32								holder_safe_level_vertex_id = u32(-1);
	Fvector							holder_safe_position = Fvector().set(flt_max,flt_max,flt_max);
	Fvector							holder_safe_angles = Fvector().set(flt_max,flt_max,flt_max);
	CSE_ALifeObject					*holder = 0;

	net_packet.r					(&graph().actor()->m_tGraphID,sizeof(graph().actor()->m_tGraphID));
	net_packet.r					(&graph().actor()->m_tNodeID,sizeof(graph().actor()->m_tNodeID));
	net_packet.r_vec3				(graph().actor()->o_Position);
	net_packet.r_vec3				(graph().actor()->o_Angle);

	if (!EngineExternal()[EEngineExternalSystem::AdvancedSerialization])
	{
		Level().ClientSave				();
	}

	graph().actor()->o_torso.yaw	= graph().actor()->o_Angle.y;
	graph().actor()->o_torso.pitch	= graph().actor()->o_Angle.x;
	graph().actor()->o_torso.roll	= 0.f;

	if (graph().actor()->m_holderID != ALife::INVALID_OBJECT_ID) {
		holder						= objects().object(graph().actor()->m_holderID);

		holder_safe_graph_vertex_id	= holder->m_tGraphID;
		holder_safe_level_vertex_id	= holder->m_tNodeID;
		holder_safe_position		= holder->o_Position;
		holder_safe_angles			= holder->o_Angle;

		holder->m_tGraphID			= graph().actor()->m_tGraphID;
		holder->m_tNodeID			= graph().actor()->m_tNodeID;
		holder->o_Position			= graph().actor()->o_Position;
		holder->o_Angle				= graph().actor()->o_Angle;
	}

	string256						autosave_name;
	xr_strconcat(autosave_name,Core.UserName," - ", g_pStringTable->translate("autosave").c_str());
	const char*							temp0 = strstr(**m_server_command_line,"/");
	VERIFY							(temp0);
	string256						temp;
	*m_server_command_line			= xr_strconcat(temp,autosave_name,temp0);
	
	save							(autosave_name, true, true);

	graph().actor()->m_tGraphID		= safe_graph_vertex_id;
	graph().actor()->m_tNodeID		= safe_level_vertex_id;
	graph().actor()->o_Position		= safe_position;
	graph().actor()->o_Angle		= safe_angles;
	graph().actor()->o_torso		= safe_torso;

	if (graph().actor()->m_holderID != ALife::INVALID_OBJECT_ID) {
		VERIFY						(holder);
		holder->m_tGraphID			= holder_safe_graph_vertex_id;
		holder->m_tNodeID			= holder_safe_level_vertex_id;
		holder->o_Position			= holder_safe_position;
		holder->o_Angle				= holder_safe_angles;
	}

	return							(true);
}

#include "../xrEngine/IGame_Persistent.h"
#include "GamePersistent.h"
#include "Actor.h"
#include "GamedataReloader.h"

void CALifeUpdateManager::new_game			(const char* save_name)
{
	PROF_EVENT(__FUNCTION__);
	CActor::ResetDeathStatCarryOver();
	CGamedataReloader::Instance().Reset();
	g_pGamePersistent->SetLoadStageTitle("st_creating_new_game");
	g_pGamePersistent->LoadTitle		();
	Msg									("* Creating new game...");

	{
		PROF_EVENT("new_game: unload");
		unload								();
	}
	{
		PROF_EVENT("new_game: reload");
		reload								(m_section);
	}
	{
		PROF_EVENT("new_game: spawns");
		spawns().load						(save_name);
	}
	{
		PROF_EVENT("new_game: graph on_load");
		graph().on_load						();
	}
	server().PerformIDgen				(0x0000);
	time_manager().init					(m_section);
	VERIFY								(can_register_objects());
	
	can_register_objects				(false);
	{
		PROF_EVENT("new_game: spawn_new_objects");
		spawn_new_objects					();
	}
	can_register_objects				(true);

	{
		PROF_EVENT("new_game: register objects");
		objects().PrepareSpawnIni			();
		CALifeObjectRegistry::OBJECT_REGISTRY::iterator	I = objects().objects().begin();
		CALifeObjectRegistry::OBJECT_REGISTRY::iterator	E = objects().objects().end();
		for ( ; I != E; ++I)
		{
			(*I).second->on_register		();
			pApp->LoadPulse					();
		}
	}

	Msg									("* New game is successfully created!");

	luabind::functor<void> funct;
	if (ai().script_engine().functor("alife_storage_manager.CALifeStorageManager_new_game", funct))
	{
		PROF_EVENT("new_game: script callback");
		funct((const char*)save_name);
	}

	static bool saveOnNewGame = EngineExternal()[EEngineExternalGame::EnableSaveOnNewGame];
	if (saveOnNewGame)
	{
		PROF_EVENT("new_game: save");
		save(save_name);
	}
}

void CALifeUpdateManager::load			(const char* game_name, bool no_assert, bool new_only)
{
	PROF_EVENT("Load Alife Simulator");
	g_pGamePersistent->SetLoadStageTitle("st_loading_alife_simulator");
	g_pGamePersistent->LoadTitle		();

#ifdef DEBUG
	Memory.mem_compact					();
	//u32									memory_usage = Memory.mem_usage();
#endif

	xr_strcpy								(g_last_saved_game,game_name);

	if (new_only || !CALifeStorageManager::load(game_name)) {
		R_ASSERT3						(new_only || no_assert && xr_strlen(game_name),"Cannot find the specified saved game ",game_name);
		new_game						(game_name);
	}

	if (CLevel* owner = server().GetOwnerLevel(); owner != nullptr)
		owner->OnAlifeSimulatorLoaded();
	else if (g_pGameLevel != nullptr)
		Level().OnAlifeSimulatorLoaded();

#ifdef DEBUG
	// Msg									("* Loading alife simulator is successfully completed (%7.3f Mb)",float(Memory.mem_usage() - memory_usage)/1048576.0);
#endif
	g_pGamePersistent->SetLoadStageTitle("st_server_connecting");
	g_pGamePersistent->LoadTitle		(!GamePersistent().IsLoadTipShown, g_pGameLevel->name());
	extern void WaitLevelLoad();
	{
		PROF_EVENT("Load Alife Simulator: wait level_load");
		WaitLevelLoad();
	}
}

void CALifeUpdateManager::reload		(const char* section)
{
	CALifeSimulatorBase::reload			(section);
	set_process_time					((int)m_max_process_time);
	objects_per_update					(m_objects_per_update);
}

bool CALifeUpdateManager::load_game		(const char* game_name, bool no_assert)
{
	{
		string_path				temp,file_name;
		xr_strconcat(temp,game_name, IXRAY_DEF_SAVE_EXTENSION);
		FS.update_path			(file_name,"$game_saves$",temp);
		if (!FS.exist(file_name)) 
		{
			R_ASSERT3(no_assert, "There is no saved game ", file_name);
			return				(false);
		}
	}
	string512					S,S1;
	xr_strcpy						(S,**m_server_command_line);
	LPSTR						temp = strchr(S,'/');
	R_ASSERT2					(temp,"Invalid server options!");
	xr_strconcat(S1,game_name,temp);
	*m_server_command_line		= S1;
	return						(true);
}

void CALifeUpdateManager::load_from_editor()
{
	xr_strcpy(g_last_saved_game, "editor");
	new_game_for_editor();

	if (g_pGameLevel)
		Level().OnAlifeSimulatorLoaded();
}

void CALifeUpdateManager::set_switch_online		(ALife::_OBJECT_ID id, bool value)
{
	if (CSE_ALifeDynamicObject* object = objects().object(id))
	{
		object->can_switch_online(value);
	}
}

void CALifeUpdateManager::set_switch_offline	(ALife::_OBJECT_ID id, bool value)
{
	if (CSE_ALifeDynamicObject* object = objects().object(id))
	{
		object->can_switch_offline(value);
	}
}

void CALifeUpdateManager::set_interactive		(ALife::_OBJECT_ID id, bool value)
{
	if (CSE_ALifeDynamicObject* object = objects().object(id))
	{
		object->interactive(value);
	}
}

void CALifeUpdateManager::jump_to_level			(const char* level_name) const
{
	const IGameGraph::SLevel			&level = ai().game_graph().header().level(level_name);
	u32 dest = u32(-1);
	bool								failed = !ai().game_graph().SearchNearestVertex(graph().actor()->m_tGraphID,level.id(),dest);
	if (failed) {
#ifndef MASTER_GOLD
		Msg								("! Cannot build path via game graph from the current level to the level %s!",level_name);
#endif // #ifndef MASTER_GOLD
		float							min_dist = flt_max;
		Fvector							current = ai().game_graph().vertex(graph().actor()->m_tGraphID)->game_point();
		GameGraph::_GRAPH_ID			n = ai().game_graph().header().vertex_count();
		for (GameGraph::_GRAPH_ID i=0; i<n; ++i)
			if (ai().game_graph().vertex(i)->level_id() == level.id()) {
				float					distance = ai().game_graph().vertex(i)->game_point().distance_to_sqr(current);
				if (distance < min_dist) {
					min_dist			= distance;
					dest				= i;
				}
			}
		if (!ai().game_graph().vertex(dest)) {
			Msg							("! There is no game vertices on the level %s, cannot jump to the specified level",level_name);
			return;
		}
	}

	NET_Packet							net_packet;
	net_packet.w_begin					(M_CHANGE_LEVEL);
	net_packet.w_u16					(dest);
	
	u32									vertex_id = ai().game_graph().vertex(dest)->level_vertex_id();
	net_packet.w						(&vertex_id,sizeof(vertex_id));
	
	Fvector								level_point = ai().game_graph().vertex(dest)->level_point();
	net_packet.w						(&level_point,sizeof(level_point));
	net_packet.w_vec3					(Fvector().set(0.f,0.f,0.f));
	Level().Send						(net_packet,net_flags(true));
}

void CALifeUpdateManager::teleport_object	(ALife::_OBJECT_ID id, GameGraph::_GRAPH_ID game_vertex_id, u32 level_vertex_id, const Fvector &position)
{
	CSE_ALifeDynamicObject					*object = objects().object(id,true);
	if (!object) {
		Msg									("! cannot teleport entity with id %d",id);
		return;
	}

#ifdef DEBUG
	if (psAI_Flags.test(aiALife)) {
		Msg									("[LSS] teleporting object [%s][%s][%d] from level [%s], position [%f][%f][%f] to level [%s], position [%f][%f][%f]",
			object->name_replace(),
			*object->s_name,
			object->ID,
			*(ai().game_graph().header().level(ai().game_graph().vertex(object->m_tGraphID)->level_id()).name()),
			VPUSH(ai().game_graph().vertex(object->m_tGraphID)->level_point()),
			*(ai().game_graph().header().level(ai().game_graph().vertex(game_vertex_id)->level_id()).name()),
			VPUSH(ai().game_graph().vertex(game_vertex_id)->level_point())
		);
	}
#endif

	CSE_ALifeMonsterAbstract				*monster_abstract = smart_cast<CSE_ALifeMonsterAbstract*>(object);
	if (object->m_bOnline && monster_abstract && monster_abstract->m_group_id != ALife::INVALID_OBJECT_ID)
	{
		CSE_ALifeOnlineOfflineGroup			*group = smart_cast<CSE_ALifeOnlineOfflineGroup*>(objects().object(monster_abstract->m_group_id, true));
		if (group && group->m_bOnline)
		{
			xr_vector<ALife::_OBJECT_ID>	members;
			for (const auto& it : group->squad_members())
				members.push_back			(it.first);

			teleport_object					(group->ID, game_vertex_id, level_vertex_id, position);
			for (ALife::_OBJECT_ID member_id : members)
				teleport_object				(member_id, game_vertex_id, level_vertex_id, position);
			return;
		}
	}

	if (object->m_bOnline)
		switch_offline						(object);
	if (monster_abstract && monster_abstract->m_group_id != ALife::INVALID_OBJECT_ID)
		object->m_tGraphID					= game_vertex_id;
	else
		graph().change						(object,object->m_tGraphID,game_vertex_id);
	object->m_tNodeID						= level_vertex_id;
	object->o_Position						= position;
	if (monster_abstract)
		monster_abstract->m_tNextGraphID	= object->m_tGraphID;
}

void CALifeUpdateManager::add_restriction	(ALife::_OBJECT_ID id, ALife::_OBJECT_ID restriction_id, const RestrictionSpace::ERestrictorTypes &restriction_type)
{
	CSE_ALifeDynamicObject					*object = objects().object(id,true);
	if (!object) {
		Msg									("! cannot add restriction with id %d to the entity with id %d, because there is no creature with the specified id",restriction_id,id);
		return;
	}
	
	CSE_ALifeDynamicObject					*object_restrictor = objects().object(restriction_id,true);
	if (!object_restrictor) {
		Msg									("! cannot add restriction with id %d to the entity with id %d, because there is no space restrictor with the specified id",restriction_id,id);
		return;
	}

	CSE_ALifeCreatureAbstract				*creature = smart_cast<CSE_ALifeCreatureAbstract*>(object);
	if (!creature) {
		Msg									("! cannot add restriction with id %d to the entity with id %d, because there is an object with the specified id, but it is not a creature",restriction_id,id);
		return;
	}
	
	CSE_ALifeSpaceRestrictor				*restrictor = smart_cast<CSE_ALifeSpaceRestrictor*>(object_restrictor);
	if (!restrictor) {
		Msg									("! cannot add restriction with id %d to the entity with id %d, because there is an object with the specified id, but it is not a space restrictor",restriction_id,id);
		return;
	}

	switch (restriction_type) {
		case RestrictionSpace::eRestrictorTypeOut : {
#ifdef DEBUG
			if (std::find(creature->m_dynamic_out_restrictions.begin(),creature->m_dynamic_out_restrictions.end(),restriction_id) != creature->m_dynamic_out_restrictions.end()) {
				Msg							("! cannot add out-restriction with id %d, name %s to the entity with id %d, name %s, because it is already added",restriction_id,restrictor->name_replace(),id,creature->name_replace());
				return;
			}
#endif

			creature->m_dynamic_out_restrictions.push_back(restriction_id);

			break;
		}
		case RestrictionSpace::eRestrictorTypeIn : {
#ifdef DEBUG
			if (std::find(creature->m_dynamic_in_restrictions.begin(),creature->m_dynamic_in_restrictions.end(),restriction_id) != creature->m_dynamic_in_restrictions.end()) {
				Msg							("! cannot add in-restriction with id %d, name %s to the entity with id %d, name %s, because it is already added",restriction_id,restrictor->name_replace(),id,creature->name_replace());
				Msg							("! Please report this log file to Lain");
				return;
			}
#endif

			creature->m_dynamic_in_restrictions.push_back(restriction_id);

			break;
		}
		default :  {
			Msg								("! Invalid restriction type!");
			return;
		}
	}
}

void CALifeUpdateManager::remove_restriction(ALife::_OBJECT_ID id, ALife::_OBJECT_ID restriction_id, const RestrictionSpace::ERestrictorTypes &restriction_type)
{
	CSE_ALifeDynamicObject					*object = objects().object(id,true);
	if (!object) {
		Msg									("! cannot remove restriction with id %d to the entity with id %d, because there is no creature with the specified id",restriction_id,id);
		return;
	}
	
	CSE_ALifeDynamicObject					*object_restrictor = objects().object(restriction_id,true);
	if (!object_restrictor) {
		Msg									("! cannot remove restriction with id %d to the entity with id %d, because there is no space restrictor with the specified id",restriction_id,id);
		return;
	}

	CSE_ALifeCreatureAbstract				*creature = smart_cast<CSE_ALifeCreatureAbstract*>(object);
	if (!creature) {
		Msg									("! cannot remove restriction with id %d to the entity with id %d, because there is an object with the specified id, but it is not a creature",restriction_id,id);
		return;
	}
	
	CSE_ALifeSpaceRestrictor				*restrictor = smart_cast<CSE_ALifeSpaceRestrictor*>(object_restrictor);
	if (!restrictor) {
		Msg									("! cannot remove restriction with id %d to the entity with id %d, because there is an object with the specified id, but it is not a space restrictor",restriction_id,id);
		return;
	}

	switch (restriction_type) {
		case RestrictionSpace::eRestrictorTypeOut : {
			xr_vector<ALife::_OBJECT_ID>::iterator	I = std::find(creature->m_dynamic_out_restrictions.begin(),creature->m_dynamic_out_restrictions.end(),restriction_id);
			if (I == creature->m_dynamic_out_restrictions.end()) {
				Msg							("~ cannot remove restriction with id [%d][%s] to the entity with id [%d][%s], because it is not added",restriction_id,object_restrictor->name_replace(),id,object->name_replace());
				return;
			}

			creature->m_dynamic_out_restrictions.erase(I);

			break;
		}
		case RestrictionSpace::eRestrictorTypeIn : {
			xr_vector<ALife::_OBJECT_ID>::iterator	I = std::find(creature->m_dynamic_in_restrictions.begin(),creature->m_dynamic_in_restrictions.end(),restriction_id);
			if (I == creature->m_dynamic_in_restrictions.end()) {
				Msg							("~ cannot remove restriction with id [%d][%s] to the entity with id [%d][%s], because it is not added",restriction_id,object_restrictor->name_replace(),id,object->name_replace());
				return;
			}

			creature->m_dynamic_in_restrictions.erase(I);

			break;
		}
		default :  {
			Msg								("! Invalid restriction type!");
			return;
		}
	}
}

void CALifeUpdateManager::remove_all_restrictions	(ALife::_OBJECT_ID id, const RestrictionSpace::ERestrictorTypes &restriction_type)
{
	CSE_ALifeDynamicObject					*object = objects().object(id,true);
	if (!object) {
		Msg									("! cannot remove restrictions to the entity with id %d, because there is no creature with the specified id",id);
		return;
	}

	CSE_ALifeCreatureAbstract				*creature = smart_cast<CSE_ALifeCreatureAbstract*>(object);
	if (!creature) {
		Msg									("! cannot remove restriction to the entity with id %d, because there is an object with the specified id, but it is not a creature",id);
		return;
	}

	switch (restriction_type) {
		case RestrictionSpace::eRestrictorTypeOut : {
			creature->m_dynamic_out_restrictions.clear();
			break;
		}
		case RestrictionSpace::eRestrictorTypeIn : {
			creature->m_dynamic_in_restrictions.clear();
			break;
		}
		default : NODEFAULT;
	}
}
