////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_update_manager.h
//	Created 	: 25.12.2002
//  Modified 	: 12.05.2004
//	Author		: Dmitriy Iassenev
//	Description : ALife Simulator update manager
////////////////////////////////////////////////////////////////////////////

#pragma once

#include "alife_switch_manager.h"
#include "alife_surge_manager.h"
#include "alife_storage_manager.h"
#include "../xrEngine/AI/restrictor_types.h"

class CALifeUpdateManager :
	public CALifeSwitchManager,
	public CALifeSurgeManager,
	public CALifeStorageManager,
	public ISheduled
{
private:
	bool				m_first_time;
	bool				m_isOnBeforeChangeLevel = false;
	const char*			m_onBeforeChangeLevelName = {};
protected:
	u64					m_max_process_time;
	float				m_update_monster_factor;
	u32					m_objects_per_update;
	bool				m_changing_level;

public:
#if defined(IXRAY_UNIT_TEST)
	struct SUpdateStats
	{
		struct SSnapshot
		{
			u64 UpdateCalls;
			u64 SwitchPasses;
			u64 ScheduledPasses;
		};
		std::atomic<u64> UpdateCalls{ 0 };
		std::atomic<u64> SwitchPasses{ 0 };
		std::atomic<u64> ScheduledPasses{ 0 };

		SSnapshot Snapshot() const
		{
			return { UpdateCalls.load(std::memory_order_relaxed), SwitchPasses.load(std::memory_order_relaxed), ScheduledPasses.load(std::memory_order_relaxed) };
		}
	};
	SUpdateStats UpdateStats;
#endif

public:
			void 	update				();

protected:
			void		new_game_for_editor		();
			void		new_game				(const char*	save_name);
			void		init_ef_storage			() const;
	virtual void		reload					(const char* section) override;

public:
						CALifeUpdateManager		(xrServer *server, const char* section);
	virtual ~CALifeUpdateManager	() override;
	virtual shared_str	shedule_Name			() const override { return shared_str("alife_simulator"); };
	virtual float		shedule_Scale			() override;
	virtual void		shedule_Update			(u32 dt) override;
	virtual bool		shedule_Needed			() override {return true;};
			void		update_switch			();
			void		update_scheduled		(bool init_ef = true);
			void		load					(const char* game_name = 0, bool no_assert = false, bool new_only = false);
			bool		load_game				(const char* game_name, bool no_assert = false);
			void		load_from_editor		();
	IC		float		update_monster_factor	() const { return m_update_monster_factor; }
			bool		change_level			(NET_Packet	&net_packet);
			void		set_process_time		(int microseconds);
			void		objects_per_update		(const u32 &objects_per_update);
			void		set_switch_online		(ALife::_OBJECT_ID id, bool value);
			void		set_switch_offline		(ALife::_OBJECT_ID id, bool value);
			void		set_interactive			(ALife::_OBJECT_ID id, bool value);
			void		jump_to_level			(const char* level_name) const;
			void		teleport_object			(ALife::_OBJECT_ID id, GameGraph::_GRAPH_ID game_vertex_id, u32 level_vertex_id, const Fvector &position);
			void		add_restriction			(ALife::_OBJECT_ID id, ALife::_OBJECT_ID restriction_id, const RestrictionSpace::ERestrictorTypes &restriction_type);
			void		remove_restriction		(ALife::_OBJECT_ID id, ALife::_OBJECT_ID restriction_id, const RestrictionSpace::ERestrictorTypes &restriction_type);
			void		remove_all_restrictions	(ALife::_OBJECT_ID id, const RestrictionSpace::ERestrictorTypes &restriction_type);
};