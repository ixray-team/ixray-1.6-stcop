////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_simulator_script.cpp
//	Created 	: 25.12.2002
//  Modified 	: 13.05.2004
//	Author		: Dmitriy Iassenev
//	Description : ALife Simulator script export
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "pch_script.h"
#include "alife_simulator.h"
#include "ai_space.h"
#include "alife_object_registry.h"
#include "alife_story_registry.h"
#include "../xrScripts/script_engine.h"
#include "xrServer_Objects_ALife_Monsters.h"
#include "restriction_space.h"
#include "alife_graph_registry.h"
#include "alife_spawn_registry.h"
#include "alife_registry_container.h"
#include "xrServer.h"
#include "Level.h"

#include <luabind/iterator_policy.hpp>
#include <luabind/iterator_pair_policy.hpp>
#include <Actor.h>

using namespace luabind;

typedef xr_vector<std::pair<shared_str,int> >	STORY_PAIRS;
typedef STORY_PAIRS								SPAWN_STORY_PAIRS;
const char*											_INVALID_STORY_ID		= "INVALID_STORY_ID";
const char*											_INVALID_SPAWN_STORY_ID	= "INVALID_SPAWN_STORY_ID";
STORY_PAIRS										story_ids;
SPAWN_STORY_PAIRS								spawn_story_ids;

CALifeSimulator *alife				()
{
	return			(const_cast<CALifeSimulator*>(ai().get_alife()));
}

CSE_ALifeDynamicObject *alife_object		(const CALifeSimulator *self_, ALife::_OBJECT_ID object_id)
{
	VERIFY			(self_);
	return			(self_->objects().object(object_id,true));
}

const CALifeObjectRegistry::OBJECT_REGISTRY& alife_objects(const CALifeSimulator* self)
{
	VERIFY(self);
	return self->objects().objects();
}

bool valid_object_id						(const CALifeSimulator *self_, ALife::_OBJECT_ID object_id)
{
	VERIFY			(self_);
	return			(object_id != 0xffff);
}

CSE_ALifeDynamicObject *alife_object		(const CALifeSimulator *self_, const char* name)
{
	VERIFY			(self_);
	
	for (CALifeObjectRegistry::OBJECT_REGISTRY::const_iterator it = self_->objects().objects().begin(); it != self_->objects().objects().end(); it++) {
		CSE_ALifeDynamicObject	*obj = it->second;
		if (xr_strcmp(obj->name_replace(),name) == 0)
			return	(it->second);
	}
	
	return			(0);
}

CSE_ALifeDynamicObject *alife_object		(const CALifeSimulator *self_, ALife::_OBJECT_ID id, bool no_assert)
{
	VERIFY			(self_);
	return			(self_->objects().object(id,no_assert));
}

CSE_ALifeDynamicObject *alife_story_object	(const CALifeSimulator *self_, ALife::_STORY_ID id)
{
	return			(self_->story_objects().object(id,true));
}

template <typename _id_type>
void generate_story_ids
(
	STORY_PAIRS& result,
	_id_type	INVALID_ID,
	const char* section_name,
	const char* INVALID_ID_STRING,
	const char* invalid_id_description,
	const char* invalid_id_redefinition,
	const char* duplicated_id_description
)
{
	result.clear();

	CInifile* Ini = pGameIni;

	const char* N, * V;
	u32 k;
	shared_str temp;
	const char* section = section_name;
	R_ASSERT(Ini->section_exist(section));

	for (k = 0; Ini->r_line(section, k, &N, &V); ++k)
	{
		temp = Ini->r_string_wb(section, N);

		R_ASSERT3(!strchr(*temp, ' '), invalid_id_description, *temp);
		R_ASSERT2(xr_strcmp(*temp, INVALID_ID_STRING), invalid_id_redefinition);

		STORY_PAIRS::const_iterator	I = result.begin();
		STORY_PAIRS::const_iterator	E = result.end();
		for (; I != E; ++I)
			R_ASSERT3((*I).first != temp, duplicated_id_description, *temp);

		result.push_back(std::make_pair(*temp, atoi(N)));
	}

	result.push_back(std::make_pair(INVALID_ID_STRING, INVALID_ID));
}

void kill_entity0			(CALifeSimulator *alife, CSE_ALifeMonsterAbstract *monster, const GameGraph::_GRAPH_ID &game_vertex_id)
{
	alife->kill_entity		(monster,game_vertex_id,0);
}

void kill_entity1			(CALifeSimulator *alife, CSE_ALifeMonsterAbstract *monster)
{
	alife->kill_entity		(monster,monster->m_tGraphID,0);
}

void add_in_restriction		(CALifeSimulator *alife, CSE_ALifeMonsterAbstract *monster, ALife::_OBJECT_ID id)
{
	alife->add_restriction	(monster->ID,id,RestrictionSpace::eRestrictorTypeIn);
}

void add_out_restriction	(CALifeSimulator *alife, CSE_ALifeMonsterAbstract *monster, ALife::_OBJECT_ID id)
{
	alife->add_restriction	(monster->ID,id,RestrictionSpace::eRestrictorTypeOut);
}

void remove_in_restriction	(CALifeSimulator *alife, CSE_ALifeMonsterAbstract *monster, ALife::_OBJECT_ID id)
{
	alife->remove_restriction	(monster->ID,id,RestrictionSpace::eRestrictorTypeIn);
}

void remove_out_restriction	(CALifeSimulator *alife, CSE_ALifeMonsterAbstract *monster, ALife::_OBJECT_ID id)
{
	alife->remove_restriction	(monster->ID,id,RestrictionSpace::eRestrictorTypeOut);
}

u32 get_level_id(CALifeSimulator *self_)
{
	return						(self_->graph().level().level_id());
}

CSE_ALifeDynamicObject *CALifeSimulator__create	(CALifeSimulator *self_, ALife::_SPAWN_ID spawn_id)
{
	const CALifeSpawnRegistry::SPAWN_GRAPH::CVertex* vertex = ai().alife().spawns().spawns().vertex(spawn_id);
	if (!vertex)
	{
		Msg("! Spawn id[%i] not found in spawns list!", spawn_id);
		g_pScriptEngine->print_stack();
		return nullptr;
	}

	CSE_ALifeDynamicObject* spawn = vertex->data()->object().cast_alife_dynamic_object();
	THROW								(spawn);

	CSE_ALifeDynamicObject				*object;
	self_->create						(object,spawn,spawn_id);

	return								(object);
}

CSE_Abstract *CALifeSimulator__spawn_item		(CALifeSimulator *self_, const char* section, const Fvector &position, u32 level_vertex_id, GameGraph::_GRAPH_ID game_vertex_id)
{
	THROW								(self_);
	if (!pSettings->section_exist(section))
	{
		Msg("! Section [%s] not found in game configs!", section);
		g_pScriptEngine->print_stack();
	}

	return								(self_->spawn_item(section,position,level_vertex_id,game_vertex_id,ALife::_OBJECT_ID(-1)));
}

CSE_Abstract *CALifeSimulator__spawn_item2		(CALifeSimulator *self_, const char* section, const Fvector &position, u32 level_vertex_id, GameGraph::_GRAPH_ID game_vertex_id, ALife::_OBJECT_ID id_parent)
{
	if (!pSettings->section_exist(section))
	{
		Msg("! Section [%s] not found in game configs!", section);
		g_pScriptEngine->print_stack();
	}

	if (id_parent == ALife::_OBJECT_ID(-1))
		return							(self_->spawn_item(section,position,level_vertex_id,game_vertex_id,id_parent));

	CSE_ALifeDynamicObject				*object = ai().alife().objects().object(id_parent,true);
	if (!object) {
		Msg								("! invalid parent id [%d] specified",id_parent);
		return							(0);
	}

	if (!object->m_bOnline)
		return							(self_->spawn_item(section,position,level_vertex_id,game_vertex_id,id_parent));

	NET_Packet							packet;
	packet.w_begin						(M_SPAWN);
	packet.w_stringZ					(section);
	
	CSE_Abstract						*item = self_->spawn_item(section,position,level_vertex_id,game_vertex_id,id_parent,false);
	item->Spawn_Write					(packet,false);
	self_->server().FreeID				(item->ID,0);
	F_entity_Destroy					(item);

	ClientID							clientID;
	clientID.set						(0xffff);

	u16									dummy;
	packet.r_begin						(dummy);
	VERIFY								(dummy == M_SPAWN);
	return								(self_->server().Process_spawn(packet,clientID));
}

// Allows to call alife():register(se_obj) manually afterward so that packet editing can be done safely when spawning object with a parent
CSE_Abstract *CALifeSimulator__spawn_item3(CALifeSimulator *self, const char* section, const Fvector &position, u32 level_vertex_id, GameGraph::_GRAPH_ID game_vertex_id, ALife::_OBJECT_ID id_parent, bool reg = true)
{
	if (reg == true)
		return CALifeSimulator__spawn_item2(self, section, position, level_vertex_id, game_vertex_id, id_parent);
	
	if (!pSettings->section_exist(section))
	{
		Msg("! Section [%s] not found in game configs!", section);
		g_pScriptEngine->print_stack();
	}

	if (id_parent == ALife::_OBJECT_ID(-1))
		return							(self->spawn_item(section, position, level_vertex_id, game_vertex_id, id_parent));

	CSE_ALifeDynamicObject				*object = ai().alife().objects().object(id_parent, true);
	if (!object) {
		Msg("! invalid parent id [%d] specified", id_parent);
		return							(0);
	}

	if (!object->m_bOnline)
		return							(self->spawn_item(section, position, level_vertex_id, game_vertex_id, id_parent));

	CSE_Abstract						*item = self->spawn_item(section, position, level_vertex_id, game_vertex_id, id_parent, false);

	return								(item);
}

CSE_Abstract *CALifeSimulator__spawn_ammo		(CALifeSimulator *self_, const char* section, const Fvector &position, u32 level_vertex_id, GameGraph::_GRAPH_ID game_vertex_id, ALife::_OBJECT_ID id_parent, int ammo_to_spawn)
{
//	if (id_parent == ALife::_OBJECT_ID(-1))
//		return							(self->spawn_item(section,position,level_vertex_id,game_vertex_id,id_parent));
	CSE_ALifeDynamicObject				*object = 0;
	if (id_parent != ALife::_OBJECT_ID(-1)) {
		object							= ai().alife().objects().object(id_parent,true);
		if (!object) {
			Msg							("! invalid parent id [%d] specified",id_parent);
			return						(0);
		}
	}

	if (!object || !object->m_bOnline) {
		CSE_Abstract					*item = self_->spawn_item(section,position,level_vertex_id,game_vertex_id,id_parent);

		CSE_ALifeItemAmmo				*ammo = item->cast_item_ammo();
		THROW							(ammo);
		THROW							(ammo->m_boxSize >= ammo_to_spawn);
		ammo->a_elapsed					= (u16)ammo_to_spawn;

		return							(item);
	}

	NET_Packet							packet;
	packet.w_begin						(M_SPAWN);
	packet.w_stringZ					(section);
	
	CSE_Abstract						*item = self_->spawn_item(section,position,level_vertex_id,game_vertex_id,id_parent,false);

	CSE_ALifeItemAmmo					*ammo = item->cast_item_ammo();
	THROW								(ammo);
	THROW								(ammo->m_boxSize >= ammo_to_spawn);
	ammo->a_elapsed						= (u16)ammo_to_spawn;

	item->Spawn_Write					(packet,false);
	self_->server().FreeID				(item->ID,0);
	F_entity_Destroy					(item);

	ClientID							clientID;
	clientID.set						(0xffff);

	u16									dummy;
	packet.r_begin						(dummy);
	VERIFY								(dummy == M_SPAWN);
	return								(self_->server().Process_spawn(packet,clientID));
}

ALife::_SPAWN_ID CALifeSimulator__spawn_id		(CALifeSimulator *self_, ALife::_SPAWN_STORY_ID spawn_story_id)
{
	return								(((const CALifeSimulator *)self_)->spawns().spawn_id(spawn_story_id));
}

void CALifeSimulator__release(CALifeSimulator* self_, CSE_Abstract* object, bool)
{
	VERIFY(self_);

	if (object == nullptr)
	{
		return;
	}

	CSE_ALifeObject* alife_object = object->cast_alife_object();

	if (alife_object != nullptr && !alife_object->m_bOnline)
	{
		self_->release(object, true);
		return;
	}

	// awful hack, for stohe only
	NET_Packet							packet;
	packet.w_begin(M_EVENT);
	packet.w_u32(Level().timeServer());
	packet.w_u16(GE_DESTROY);
	packet.w_u16(object->ID);
	Level().Send(packet, net_flags(true, true));
}

void CALifeSimulator__release2(CALifeSimulator *self, CSE_Abstract *object)
{
	CALifeSimulator__release(self, object, false);
						 
}

const char* get_level_name							(const CALifeSimulator *self_, int level_id)
{
	const char*								result_ = *ai().game_graph().header().level((GameGraph::_LEVEL_ID)level_id).name();
	return								(result_);
}

CSE_ALifeCreatureActor *get_actor				(const CALifeSimulator *self_)
{
	THROW								(self_);
	return								(self_->graph().actor());
}

KNOWN_INFO_VECTOR* registry(const CALifeSimulator* self_, const ALife::_OBJECT_ID& id)
{
	THROW(self_);
	return (self_->registry().get<CInfoPortionRegistry>().object(id, true));
}

bool has_info									(const CALifeSimulator *self_, const ALife::_OBJECT_ID &id, const char* info_id)
{
	const KNOWN_INFO_VECTOR				*known_info = registry(self_,id);
	if (!known_info)
		return							(false);

	if (std::find_if(known_info->begin(), known_info->end(), CFindByIDPred(info_id)) == known_info->end())
		return							(false);

	return								(true);
}

bool dont_has_info								(const CALifeSimulator *self_, const ALife::_OBJECT_ID &id, const char* info_id)
{
	THROW								(self_);
	// absurdly, but only because of scriptwriters needs
	return								(!has_info(self_,id,info_id));
}

void set_objects_per_update(CALifeSimulator* self, u32 count)
{
	self->objects_per_update(count);
}

void AlifeGiveInfo(const CALifeSimulator *alife, const ALife::_OBJECT_ID &id, const char* info_id)
{
	KNOWN_INFO_VECTOR *known_info = alife->registry().get<CInfoPortionRegistry>().object(id, true);
	if (!known_info)
		return;

	if (std::find_if(known_info->begin(), known_info->end(), CFindByIDPred(info_id)) == known_info->end())
	{
		known_info->push_back(INFO_DATA(info_id, Level().GetGameTime()));
	}

	return;
}

void AlifeRemoveInfo(const CALifeSimulator *alife, const ALife::_OBJECT_ID &id, const char* info_id)
{
	KNOWN_INFO_VECTOR	*known_info = alife->registry().get<CInfoPortionRegistry>().object(id, true);
	if (!known_info)
		return;
	auto it = std::find_if(known_info->begin(), known_info->end(), CFindByIDPred(info_id));
	if (it != known_info->end())
		known_info->erase(it);
}

void teleport_object(CALifeSimulator* alife, ALife::_OBJECT_ID id, GameGraph::_GRAPH_ID game_vertex_id, u32 level_vertex_id, const Fvector& position)
{
	alife->teleport_object(id, game_vertex_id, level_vertex_id, position);
}

void IterateInfo(const CALifeSimulator* alife, const ALife::_OBJECT_ID& id, const luabind::functor<bool>& functor)
{
	const auto known_info = registry(alife, id);
	if (!known_info)
		return;

	for (const auto& it : *known_info)
	{
		if (functor(id, (const char*)(it).info_id.c_str()))
			return;
	}
}

CSE_Abstract* reprocess_spawn(CALifeSimulator* self, CSE_Abstract* object)
{
	NET_Packet	packet;
	packet.w_begin(M_SPAWN);
	packet.w_stringZ(object->s_name);

	object->Spawn_Write(packet, false);
	self->server().FreeID(object->ID, 0);
	F_entity_Destroy(object);

	ClientID							clientID;
	clientID.set(0xffff);

	u16									dummy;
	packet.r_begin(dummy);

	return	(self->server().Process_spawn(packet, clientID));
}

CSE_Abstract* try_to_clone_object(CALifeSimulator* self, CSE_Abstract* object, const char* section, const Fvector& position, u32 level_vertex_id, GameGraph::_GRAPH_ID game_vertex_id, ALife::_OBJECT_ID id_parent, bool bRegister = true)
{
	CSE_ALifeItemWeaponMagazined* wpnmag = smart_cast<CSE_ALifeItemWeaponMagazined*>(object);
	if (wpnmag)
	{
		CSE_Abstract* absClone = self->spawn_item(section, position, level_vertex_id, game_vertex_id, id_parent, false);
		if (!absClone)
			return (0);

		CSE_ALifeItemWeaponMagazined* clone = smart_cast<CSE_ALifeItemWeaponMagazined*>(absClone);
		if (!clone)
			return (0);

		clone->wpn_flags = wpnmag->wpn_flags;
		clone->m_addon_flags = wpnmag->m_addon_flags;
		clone->m_fCondition = wpnmag->m_fCondition;
		clone->a_ammo_type = wpnmag->a_ammo_type;
		clone->m_upgrades = wpnmag->m_upgrades;
		clone->a_elapsed = wpnmag->a_elapsed;

		return	bRegister ? reprocess_spawn(self, absClone) : absClone;
	}

	return (0);
}

xr_vector<u16>& get_children(const CALifeSimulator* self, CSE_Abstract* object)
{
	VERIFY(self);
	return object->children;
}

void set_start_position_from_smart(const char* smartName)
{
    string64 tmp;
    xr_sprintf(tmp, "%s", smartName);
    g_start_position_smart = tmp;
}
void set_start_position(Fvector& pos)
{
    g_start_position = pos;
}
void set_start_game_vertex_id(int id)
{
    g_start_game_vertex_id = id;
}

int get_marshalized_data(lua_State* L)
{
	auto& buf = ai().alife().marshal_save_data;
    lua_pushlstring(L, (const char*)buf.data(), buf.size());
	return 1;
}

void set_marshalized_data(lua_State* L)
{
	size_t len;
	const char *data = lua_tolstring(L, 1, &len);
	if (!data)
	{
		return;
	}
	auto& buf = const_cast<CALifeSimulator&>(ai().alife()).marshal_save_data;
	buf.resize(len);
	std::memcpy(buf.data(), data, len);
}

namespace
{
const char* SquadClientStateName(ESquadClientState State)
{
	switch (State)
	{
	case ESquadClientState::Pending:
		return "pending";
	case ESquadClientState::Ready:
		return "ready";
	case ESquadClientState::Offline:
		return "offline";
	default:
		return "missing";
	}
}

const char* GetSquadClientStateForScript(const CALifeSimulator* Simulator, ALife::_OBJECT_ID SquadId)
{
	return SquadClientStateName(Simulator->GetSquadClientState(SquadId));
}

const char* GetSquadClientMemberStateForScript(const CALifeSimulator* Simulator, ALife::_OBJECT_ID SquadId, ALife::_OBJECT_ID MemberId)
{
	return SquadClientStateName(Simulator->GetSquadClientMemberState(SquadId, MemberId));
}

bool SetQuestSquadStagingForScript(CALifeSimulator* Simulator, bool Enabled)
{
	return Simulator->SetQuestSquadStagingEnabled(Enabled);
}

bool SetQuestSquadOfflineStagingForScript(CALifeSimulator* Simulator, bool Enabled)
{
	return Simulator->SetQuestSquadOfflineStagingEnabled(Enabled);
}
}

#pragma optimize("s",on)
void CALifeSimulator::script_register			(lua_State *L)
{
	module(L)
	[
		class_<CALifeSimulator>("alife_simulator")
			.def("valid_object_id",			&valid_object_id)
			.def("level_id",				&get_level_id)
			.def("level_name",				&get_level_name)
			.def("object", (CSE_ALifeDynamicObject * (*) (const CALifeSimulator*, ALife::_OBJECT_ID))(alife_object))
			.def("object", (CSE_ALifeDynamicObject * (*) (const CALifeSimulator*, const char*))(alife_object))
			.def("object", (CSE_ALifeDynamicObject * (*) (const CALifeSimulator*, ALife::_OBJECT_ID, bool))(alife_object))
			.def("story_object",			(CSE_ALifeDynamicObject *(*) (const CALifeSimulator *,ALife::_STORY_ID))(alife_story_object))
			.def("set_switch_online",		(void (CALifeSimulator::*) (ALife::_OBJECT_ID,bool))(&CALifeSimulator::set_switch_online))
			.def("set_switch_offline",		(void (CALifeSimulator::*) (ALife::_OBJECT_ID,bool))(&CALifeSimulator::set_switch_offline))
			.def("set_interactive",			(void (CALifeSimulator::*) (ALife::_OBJECT_ID,bool))(&CALifeSimulator::set_interactive))
			.def("kill_entity",				&CALifeSimulator::kill_entity)
			.def("kill_entity",				&kill_entity0)
			.def("kill_entity",				&kill_entity1)
			.def("add_in_restriction",		&add_in_restriction)
			.def("add_out_restriction",		&add_out_restriction)
			.def("remove_in_restriction",	&remove_in_restriction)
			.def("remove_out_restriction",	&remove_out_restriction)
			.def("remove_all_restrictions",	&CALifeSimulator::remove_all_restrictions)
			.def("create",					&CALifeSimulator__create)
			.def("create",					&CALifeSimulator__spawn_item2)
			.def("create",					&CALifeSimulator__spawn_item)
			.def("create",					&CALifeSimulator__spawn_item3)												
			.def("create_ammo",				&CALifeSimulator__spawn_ammo)
			.def("release",					&CALifeSimulator__release)
			.def("release",					&CALifeSimulator__release2)												  
			.def("spawn_id",				&CALifeSimulator__spawn_id)
			.def("actor",					&get_actor)
			.def("has_info",				&has_info)
			.def("dont_has_info",			&dont_has_info)
			.def("give_info",				&AlifeGiveInfo)
			.def("disable_info",			&AlifeRemoveInfo)										   
			.def("switch_distance",			&CALifeSimulator::switch_distance)
			.def("set_switch_distance",		&CALifeSimulator::set_switch_distance)
			.def("objects",					&alife_objects, return_stl_pair_iterator)
			.def("jump_to_level",			(void (CALifeSimulator::*) (const char*))(&CALifeSimulator::jump_to_level))

			.def("teleport_object", &::teleport_object)
			.def("iterate_info", &IterateInfo)
			.def("clone_weapon", &try_to_clone_object)
			.def("register", &reprocess_spawn)
			.def("set_objects_per_update", &set_objects_per_update)
			.def("set_process_time", &CALifeSimulator::set_process_time)
			.def("get_children", &get_children, return_stl_iterator)
			.def("begin_smart_squad", &CALifeSimulatorBase::BeginSmartSquad)
			.def("smart_squad_draft", &CALifeSimulatorBase::SmartSquadDraftGroup)
			.def("smart_squad_member_id", &CALifeSimulatorBase::SmartSquadMemberId)
			.def("prepare_smart_member", &CALifeSimulatorBase::PrepareSmartMember)
			.def("publish_smart_squad", &CALifeSimulatorBase::PublishSmartSquad)
			.def("cancel_smart_squad", &CALifeSimulatorBase::CancelSmartSquad)
			.def("reading_smart_squad", &CALifeSimulatorBase::IsReadingSmartSquad)
			.def("squad_client_state", &GetSquadClientStateForScript)
			.def("squad_client_member_state", &GetSquadClientMemberStateForScript)
			.def("set_quest_squad_staging_enabled", &SetQuestSquadStagingForScript)
			.def("set_quest_squad_offline_staging_enabled", &SetQuestSquadOfflineStagingForScript),

        def("alife", &alife),
        def("set_start_position_from_smart", &set_start_position_from_smart),
        def("set_start_position", &set_start_position),
        def("set_start_game_vertex_id", &set_start_game_vertex_id),
        def("get_marshalized_data", &get_marshalized_data, raw<1>()),
        def("set_marshalized_data", &set_marshalized_data, raw<1>())
	];
	
	module(L, "alife_const")[
		def("dummy_alife", &alife)
	];
	object alife_consts = get_globals(L)["alife_const"];
	alife_consts["invalid_object_id"] = ALife::_OBJECT_ID(-1);

	{
		if (story_ids.empty())
			generate_story_ids	(
				story_ids,
				INVALID_STORY_ID,
				"story_ids",
				"INVALID_STORY_ID",
				"Invalid story id description (contains spaces)!",
				"INVALID_STORY_ID redifinition!",
				"Duplicated story id description!"
			);

		luabind::class_<class_exporter<CALifeSimulator> >	instance("story_ids");

		for (const auto& pair : story_ids)
			instance = std::move(instance).enum_("_story_ids")[luabind::value(*pair.first, pair.second)];

		luabind::module(L)[std::move(instance)];
	}

	{
		if (spawn_story_ids.empty())
			generate_story_ids	(
				spawn_story_ids,
				INVALID_SPAWN_STORY_ID,
				"spawn_story_ids",
				"INVALID_SPAWN_STORY_ID",
				"Invalid spawn story id description (contains spaces)!",
				"INVALID_SPAWN_STORY_ID redifinition!",
				"Duplicated spawn story id description!"
			);

		luabind::class_<class_exporter<class_exporter<CALifeSimulator> > >	instance("spawn_story_ids");

		for (const auto& pair : spawn_story_ids)
			instance = std::move(instance).enum_("_spawn_story_ids")[luabind::value(*pair.first, pair.second)];

		luabind::module(L)[std::move(instance)];
	}
}

#if 0//def DEBUG
struct dummy {
    int count;
    lua_State* state;
    int ref;
};

void CALifeSimulator::validate			()
{
	typedef CALifeSpawnRegistry::SPAWN_GRAPH::const_vertex_iterator	const_vertex_iterator;
	const_vertex_iterator		I = spawns().spawns().vertices().begin();
	const_vertex_iterator		E = spawns().spawns().vertices().end();
	for ( ; I != E; ++I) {
		luabind::wrap_base		*base = smart_cast<luabind::wrap_base*>(&(*I).second->data()->object());
		if (!base)
			continue;

		if (!base->m_self.m_impl)
			continue;

		dummy					*_dummy = (dummy*)((void*)base->m_self.m_impl);
		lua_State				**_state = &_dummy->state;
		VERIFY2					(
			base->m_self.state(),
			make_string(
				"0x%08x name[%s] name_replace[%s]",
				*(int*)&_state,
				(*I).second->data()->object().name(),
				(*I).second->data()->object().name_replace()
			)
		);
	}
}
#endif //DEBUG