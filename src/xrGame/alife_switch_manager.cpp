////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_switch_manager.cpp
//	Created 	: 25.12.2002
//  Modified 	: 12.05.2004
//	Author		: Dmitriy Iassenev
//	Description : ALife Simulator switch manager
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "alife_switch_manager.h"
#include "xrServer_Objects_ALife.h"
#include "alife_graph_registry.h"
#include "alife_object_registry.h"
#include "alife_schedule_registry.h"
#include "alife_simulator.h"
#include "../game_level_cross_table.h"
#include "xrServer.h"
#include "ai_space.h"
#include "level_graph.h"
#include "../xrScripts/script_engine.h"
#include "Level.h"

using namespace ALife;

struct remove_non_savable_predicate {
	xrServer			*m_server;

	IC		 remove_non_savable_predicate(xrServer *server)
	{
		VERIFY			(server);
		m_server		= server;
	}

	IC	bool operator()	(const ALife::_OBJECT_ID &id) const
	{
		CSE_Abstract	*object = m_server->game->get_entity_from_eid(id);
		VERIFY			(object);
		CSE_ALifeObject	*alife_object = object->cast_alife_object();
		VERIFY			(alife_object);
		return			(!alife_object->can_save());
	}
};

CALifeSwitchManager::~CALifeSwitchManager	()
{
}

void CALifeSwitchManager::add_online(CSE_ALifeDynamicObject *object, bool update_registries)
{
	PROF_EVENT("ALife/add_online")
	VERIFY							((ai().game_graph().vertex(object->m_tGraphID)->level_id() == graph().level().level_id()));

	object->m_bOnline				= true;

	NET_Packet						tNetPacket;
	CSE_Abstract					*l_tpAbstract = smart_cast<CSE_Abstract*>(object);
	server().entity_Destroy			(l_tpAbstract);
	object->s_flags.bor				(M_SPAWN_UPDATE);
	ClientID						clientID;
	clientID.set					(server().GetServerClient() ? server().GetServerClient()->ID.value() : 0);
	server().Process_spawn			(tNetPacket,clientID,false,l_tpAbstract);
	object->s_flags.band				(u16(-1) ^ M_SPAWN_UPDATE);
	//R_ASSERT3						(!object->used_ai_locations() || ai().level_graph().valid_vertex_id(object->m_tNodeID),"Invalid vertex for object ",object->name_replace());

#ifdef DEBUG
	if (psAI_Flags.test(aiALife))
		Msg							("[LSS] Spawning object [%s][%s][%d]",object->name_replace(),*object->s_name,object->ID);
#endif

	object->add_online				(update_registries);
}

void CALifeSwitchManager::CollectChildrenTree(CSE_ALifeDynamicObject* Object)
{
	auto& children = SavedChildrenTreeData[Object->ID];
	children.clear();
	children.reserve(Object->children.size());
	for (const ALife::_OBJECT_ID ChildID : Object->children)
	{
		CSE_ALifeDynamicObject* child = ai().get_alife()->objects().object(ChildID, true);
		if (child == nullptr)
		{
			CSE_Abstract* ServerChild = server().ID_to_entity(ChildID);

			if (ServerChild && smart_cast<CSE_Temporary*>(ServerChild))
			{
				continue;
			}
			if (CSE_ALifeDynamicObject* DynamicChild = ServerChild ? ServerChild->cast_alife_dynamic_object() : nullptr; DynamicChild && !DynamicChild->can_save())
			{
				continue;
			}
			string512 Info;
			xr_sprintf(Info, "child [%u][%s][%s] (on server: %s), parent [%u][%s][%s]", ChildID, ServerChild ? ServerChild->name_replace() : "-", ServerChild ? ServerChild->s_name.c_str() : "-", ServerChild ? "yes" : "no", Object->ID, Object->name_replace(), Object->s_name.c_str());
			R_ASSERT3(false, "ALife: missing child while taking object offline", Info);
		}
		children.push_back(ChildID);
		CollectChildrenTree(child);
	}
}

const ALife::OBJECT_VECTOR* CALifeSwitchManager::SavedChildren(const ALife::_OBJECT_ID Id) const
{
	const auto It = SavedChildrenTreeData.find(Id);
	return It != SavedChildrenTreeData.end() ? &It->second : nullptr;
}

void CALifeSwitchManager::remove_online(CSE_ALifeDynamicObject *object, bool update_registries)
{
	PROF_EVENT("ALife/remove_online");
	object->m_bOnline			= false;
	
	SavedChildrenTreeData.clear();
	CollectChildrenTree			(object);
	m_saved_chidren = SavedChildrenTreeData.at(object->ID); 
	CSE_ALifeTraderAbstract		*inventory_owner = object->cast_trader_abstract();
	if (inventory_owner) {
		m_saved_chidren.erase	(
			std::remove_if(
				m_saved_chidren.begin(),
				m_saved_chidren.end(),
				remove_non_savable_predicate(&server())
			),
			m_saved_chidren.end()
		);
	}

	server().Perform_destroy	(object,net_flags(true,true));
	VERIFY						(object->children.empty());

	_OBJECT_ID					object_id = object->ID;
	object->ID					= server().PerformIDgen(object_id);

#ifdef DEBUG
	if (psAI_Flags.test(aiALife))
		Msg						("[LSS] Destroying object [%s][%s][%d]",object->name_replace(),*object->s_name,object->ID);
#endif

	object->add_offline			(m_saved_chidren,update_registries);
	SavedChildrenTreeData.clear();
}

void CALifeSwitchManager::switch_online(CSE_ALifeDynamicObject *object)
{
	PROF_EVENT("ALife/switch_online");
#if defined(IXRAY_UNIT_TEST)
	SwitchStats.Online.fetch_add(1, std::memory_order_relaxed);
#endif
#ifdef DEBUG
	Msg("[LSS][%d] Going online [%d][%s][%d] ([%f][%f][%f] : [%f][%f][%f]), on '%s'",Device.dwFrame,Device.dwTimeGlobal,object->name_replace(), object->ID,VPUSH(graph().actor()->o_Position),VPUSH(object->o_Position), "*SERVER*");
#endif
	object->switch_online		();
}

void CALifeSwitchManager::switch_offline(CSE_ALifeDynamicObject *object)
{
	PROF_EVENT("ALife/switch_offline");
#if defined(IXRAY_UNIT_TEST)
	SwitchStats.Offline.fetch_add(1, std::memory_order_relaxed);
#endif
#ifdef DEBUG
		Msg("[LSS][%d] Going offline [%d][%s][%d] ([%f][%f][%f] : [%f][%f][%f]), on '%s'",Device.dwFrame,Device.dwTimeGlobal,object->name_replace(), object->ID,VPUSH(graph().actor()->o_Position),VPUSH(object->o_Position), "*SERVER*");
#endif
	CSE_ALifeMonsterAbstract* monster = smart_cast<CSE_ALifeMonsterAbstract*>(object);
	if (monster && monster->m_group_id != ALife::INVALID_OBJECT_ID)
	{
		g_pScriptEngine->print_stack();
		VERIFY2(false, make_string<const char*>("[%s][%u] switches offline separately from group [%u]", object->name_replace(), object->ID, monster->m_group_id));
	}
	object->switch_offline			();
}

bool CALifeSwitchManager::synchronize_location(CSE_ALifeDynamicObject *I)
{
	PROF_EVENT("ALife/synchronize_location");

	// check if we do not use ai locations
	if (!I->used_ai_locations())
		return				(true);

	// check if we are not attached
	if (ALife::INVALID_OBJECT_ID != I->ID_Parent)
		return				(true);

	// An explicitly unloaded navigation resource suspends switching, rather than
	// making the empty fallback graph look like a loaded graph for another level.
	if (ai().get_level_graph() == nullptr || !ai().level_graph().has_nodes() || ai().get_cross_table() == nullptr)
		return				(false);

#ifdef DEBUG
	VERIFY3					(ai().level_graph().level_id() == ai().game_graph().vertex(I->m_tGraphID)->level_id(),*I->s_name,I->name_replace());
	if (!I->children.empty()) {
		u32					size = (u32)I->children.size();
		ALife::_OBJECT_ID	*test = (ALife::_OBJECT_ID*)_alloca(size*sizeof(ALife::_OBJECT_ID));
		Memory.mem_copy		(test,&*I->children.begin(),size*sizeof(ALife::_OBJECT_ID));
		std::sort			(test,test + size);
		for (u32 i=1; i<size; ++i) {
			VERIFY3			(test[i - 1] != test[i],"Child is registered twice in the child list",(*I).name_replace());
		}
	}
#endif // DEBUG

	// check if we are not online and have an invalid level vertex id
	if	(!I->m_bOnline && !ai().level_graph().valid_vertex_id(I->m_tNodeID))
		return				(true);

	return					((*I).synchronize_location());
}

void CALifeSwitchManager::try_switch_online	(CSE_ALifeDynamicObject	*I)
{
	// so, the object is offline
	// checking if the object is not attached
	if (ALife::INVALID_OBJECT_ID != I->ID_Parent) {
		// so, object is attached
		// checking if parent is offline too
		return;
	}
	PROF_EVENT("ALife/try_switch_online");

	CObject* client = g_pGameLevel != nullptr ? g_pGameLevel->Objects.net_Find(I->ID) : nullptr;
	if (client != nullptr && !client->getDestroy() && I->can_switch_online() &&
		(!I->can_switch_offline() || I->o_Position.distance_to(ai().alife().switch_centre()) <= ai().alife().online_distance()))
	{
#ifdef DEBUG
		Msg("! ALife: existing client object '%s' (%u) was offline; registering it without another spawn", I->s_name.c_str(), I->ID);
#endif
		if (!I->m_bOnline)
		{
			I->m_bOnline = true;
			if (ai().get_alife()->graph().level().object(I->ID, true) == nullptr)
				ai().get_alife()->graph().add(I, I->m_tGraphID, false);
#if defined(IXRAY_UNIT_TEST)
			SwitchStats.Online.fetch_add(1, std::memory_order_relaxed);
#endif
		}
		return;
	}

	I->try_switch_online		();

	if (!I->m_bOnline && !I->keep_saved_data_anyway())
		I->clear_client_data();
}

void CALifeSwitchManager::try_switch_offline(CSE_ALifeDynamicObject* I)
{
	PROF_EVENT("ALife/try_switch_offline");
	// checking if the object is not attached
	if (ALife::INVALID_OBJECT_ID != I->ID_Parent)
	{
		return;
	}

	I->try_switch_offline();
}

void CALifeSwitchManager::switch_object	(CSE_ALifeDynamicObject	*I)
{
	if (I->redundant())
	{
		release				(I);
		return;
	}

	if (!synchronize_location(I))
		return;

	if (I->m_bOnline)
		try_switch_offline	(I);
	else
		try_switch_online	(I);

	if (I->redundant())
		release				(I);
}

void CALifeSwitchManager::set_switch_centre(const Fvector& centre) const
{
	xrSRWLockGuard Guard(SwitchCentreLock);
	SwitchCentre = centre;
	SwitchCentreFrame = Device.dwFrame;
}

Fvector CALifeSwitchManager::switch_centre() const
{
	xrSRWLockGuard Guard(SwitchCentreLock, true);
	return Device.dwFrame - SwitchCentreFrame <= 2 ? SwitchCentre : graph().actor()->o_Position;
}
