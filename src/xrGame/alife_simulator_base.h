////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_simulator_base.h
//	Created 	: 25.12.2002
//  Modified 	: 12.05.2004
//	Author		: Dmitriy Iassenev
//	Description : ALife Simulator base class
////////////////////////////////////////////////////////////////////////////

#pragma once

#include "random32.h"
#include "alife_space.h"
#include "game_graph_space.h"
#include "../xrServerEntities/object_interfaces.h"

#include <optional>

class xrServer;
class CALifeSimulatorHeader;
class CALifeTimeManager;
class CALifeSpawnRegistry;
class CALifeObjectRegistry;
class CALifeGraphRegistry;
class CALifeScheduleRegistry;
class CALifeStoryRegistry;
class CALifeSmartTerrainRegistry;
class CALifeGroupRegistry;
class CALifeRegistryContainer;

class CSE_Abstract;
class CSE_ALifeObject;
class CSE_ALifeDynamicObject;
class CSE_ALifeGroupAbstract;
class CSE_ALifeCreatureAbstract;
class CSE_ALifeOnlineOfflineGroup;
namespace luabind { template<class T> class functor; }

struct WeaponSpawnOptions
{
	u8 Flags = 0;
	u8 ScopeIndex = 0;
	std::optional<u8> MagazineAmmoType;
};

class CALifeSimulatorBase : 
	public IPureDestroyableObject
{
private:
	struct SmartSquadDraft
	{
		// Objects are in parent-before-child order. A slot is committed after supplies finish.
		xr_vector<CSE_ALifeDynamicObject*> objects;
		xr_vector<u16> members;
		bool interrupted = false;
	};
	xr_map<u16, SmartSquadDraft> smartSquads;
	SmartSquadDraft* preparingSquad = nullptr;
	CSE_ALifeDynamicObject* preparingOwner = nullptr;
	CSE_ALifeDynamicObject* notifyingPreparedObject = nullptr;
	bool readingSmartSquad = false;
	bool publishingSmartSquad = false;
	CSE_Abstract* SpawnItemInternal(const char* section, const Fvector& position, u32 levelVertex,
		GameGraph::_GRAPH_ID gameVertex, u16 parent, bool registration, SmartSquadDraft* draft, WeaponSpawnOptions Options = {});
public:
	bool IsPublishingSmartSquad() const { return publishingSmartSquad || preparingSquad; }
	bool IsReadingSmartSquad() const { return readingSmartSquad; }
	bool HasPreparedSupplies(const CSE_ALifeDynamicObject* object) const { return notifyingPreparedObject == object; }
	CSE_ALifeOnlineOfflineGroup* SmartSquadDraftGroup(u16 smart) const;
	u16 SmartSquadMemberId(u16 smart, u32 slot) const;
	CSE_ALifeOnlineOfflineGroup* BeginSmartSquad(u16 smart, const char* section);
	u16 PrepareSmartMember(u16 smart, u32 slot, const char* section, const Fvector& position,
		u32 levelVertex, GameGraph::_GRAPH_ID gameVertex);
	bool PublishSmartSquad(u16 smart, u32 expected, const luabind::functor<void>& complete);
	void CancelSmartSquad(u16 smart);
	void SaveSmartSquads(IWriter& stream) const;
	void LoadSmartSquads(IReader& stream);

protected:
	xrServer									*m_server;
	CALifeSimulatorHeader						*m_header;
	CALifeTimeManager							*m_time_manager;
	CALifeSpawnRegistry							*m_spawns;
	CALifeObjectRegistry						*m_objects;
	CALifeGraphRegistry							*m_graph_objects;
	CALifeScheduleRegistry						*m_scheduled;
	CALifeStoryRegistry							*m_story_objects;
	CALifeSmartTerrainRegistry					*m_smart_terrains;
	CALifeGroupRegistry							*m_groups;
	CALifeRegistryContainer						*m_registry_container;
	CRandom32									m_random;
	bool										m_initialized;
	shared_str									*m_server_command_line;
	bool										m_can_register_objects;
	// temp
	ALife::SCHEDULE_P_VECTOR					m_tpaCombatGroups[2];

public:
	IC		CALifeSimulatorHeader				&header						();
	IC		CALifeTimeManager					&time						();
	IC		CALifeSpawnRegistry					&spawns						();
	IC		CALifeObjectRegistry				&objects					();
	IC		CALifeStoryRegistry					&story_objects				();
	IC		CALifeSmartTerrainRegistry			&smart_terrains				();
	IC		CALifeGroupRegistry					&groups						();
	IC		void								can_register_objects		(const bool &value);
	IC		const bool							&can_register_objects		() const;


	IC		CALifeGraphRegistry					&graph						();
	IC		CALifeScheduleRegistry				&scheduled					();
	IC		CALifeTimeManager					&time_manager				();
	IC		CALifeRegistryContainer				&registry					() const;

public:
												CALifeSimulatorBase			(xrServer *server, const char* section);
	virtual										~CALifeSimulatorBase		();
	virtual	void								destroy						();
	IC		bool								initialized					() const;
	IC		const CALifeSimulatorHeader			&header						() const;
	IC		const CALifeTimeManager				&time						() const;
	IC		const CALifeSpawnRegistry			&spawns						() const;
	IC		const CALifeObjectRegistry			&objects					() const;
	IC		const CALifeGraphRegistry			&graph						() const;
	IC		const CALifeScheduleRegistry		&scheduled					() const;
	IC		const CALifeStoryRegistry			&story_objects				() const;
	IC		const CALifeSmartTerrainRegistry	&smart_terrains				() const;
	IC		const CALifeGroupRegistry			&groups						() const;
	IC		CRandom32							&random						();
	IC		xrServer							&server						() const;
	IC		const CALifeTimeManager				&time_manager				() const;
	IC		shared_str							*server_command_line		() const;
	template <typename T>
	IC		T									&registry					(T *t) const;

protected:
			void								unload						();
	virtual	void								reload						(const char* section);
	IC		void								setup_command_line			(shared_str *command_line);
			void								assign_death_position		(CSE_ALifeCreatureAbstract *tpALifeCreatureAbstract, GameGraph::_GRAPH_ID tGraphID,	CSE_ALifeSchedulable *tpALifeSchedulable = 0);
	virtual void								setup_simulator				(CSE_ALifeObject *object) = 0;

public:
			void								register_object				(CSE_ALifeDynamicObject	*object, bool add_object = false, bool notify = true);
			void								unregister_object			(CSE_ALifeDynamicObject *object, bool alife_query = true);
			void								release						(CSE_Abstract			*object, bool alife_query = true);
			void								create						(CSE_ALifeDynamicObject	*&object, CSE_ALifeDynamicObject *spawn_object,	const ALife::_SPAWN_ID &spawn_id);
			void								create						(CSE_ALifeObject		*object);
			CSE_Abstract						*create						(CSE_ALifeGroupAbstract	*object, CSE_ALifeDynamicObject	*j);
			CSE_Abstract						*spawn_item					(const char* section,		const Fvector &position, u32 level_vertex_id, GameGraph::_GRAPH_ID game_vertex_id, u16 parent_id, bool registration = true, WeaponSpawnOptions Options = {});
			void								append_item_vector			(ALife::OBJECT_VECTOR	&tObjectVector,	ALife::ITEM_P_VECTOR &tItemList);
			shared_str							level_name					() const;
			void								on_death					(CSE_Abstract *killed, CSE_Abstract *killer);

public:
	ALife::ITEM_P_VECTOR						m_temp_item_vector;
};

#include "alife_simulator_base_inline.h"
