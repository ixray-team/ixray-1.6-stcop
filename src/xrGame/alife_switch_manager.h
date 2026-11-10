////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_switch_manager.h
//	Created 	: 25.12.2002
//  Modified 	: 12.05.2004
//	Author		: Dmitriy Iassenev
//	Description : ALife Simulator switch manager
////////////////////////////////////////////////////////////////////////////

#pragma once

#include "alife_simulator_base.h"

class CALifeSwitchManager : public virtual CALifeSimulatorBase, CRandom {
protected:
	typedef CALifeSimulatorBase				inherited;
	typedef ALife::OBJECT_VECTOR			OBJECT_VECTOR;

protected:
	float			m_switch_distance;
	float			m_switch_factor;
	float			m_online_distance;
	float			m_offline_distance;
	mutable xrSRWLock SwitchCentreLock;
	mutable Fvector SwitchCentre;
	mutable u32 SwitchCentreFrame = u32(-8);

private:
	OBJECT_VECTOR	m_saved_chidren;
	using SavedChildrenTree = xr_hash_map<ALife::_OBJECT_ID, OBJECT_VECTOR>;
	SavedChildrenTree SavedChildrenTreeData;
	void CollectChildrenTree(CSE_ALifeDynamicObject* Object);

protected:
			bool	synchronize_location	(CSE_ALifeDynamicObject	*object);

public:
#if defined(IXRAY_UNIT_TEST)
	struct SSwitchStats
	{
		struct SSnapshot
		{
			u64 Online;
			u64 Offline;
			u64 Candidates;
		};
		std::atomic<u64> Online{ 0 };
		std::atomic<u64> Offline{ 0 };
		std::atomic<u64> Candidates{ 0 };

		SSnapshot Snapshot() const
		{
			return { Online.load(std::memory_order_relaxed), Offline.load(std::memory_order_relaxed), Candidates.load(std::memory_order_relaxed) };
		}
	};
	SSwitchStats SwitchStats;
#endif

public:
			void	try_switch_online		(CSE_ALifeDynamicObject	*object);
			void	try_switch_offline		(CSE_ALifeDynamicObject	*object);
			void	switch_online			(CSE_ALifeDynamicObject	*object);
			void	switch_offline			(CSE_ALifeDynamicObject	*object);
			void	remove_online			(CSE_ALifeDynamicObject	*object, bool update_registries = true);
			void	add_online				(CSE_ALifeDynamicObject	*object, bool update_registries = true);
			const ALife::OBJECT_VECTOR* SavedChildren(ALife::_OBJECT_ID Id) const;

public:
	IC				CALifeSwitchManager		(xrServer *server, const char* section);
	virtual ~CALifeSwitchManager	() override;
			void	switch_object			(CSE_ALifeDynamicObject	*object);
	IC		float	online_distance			() const;
	IC		float	offline_distance		() const;
	IC		float	switch_distance			() const;
	IC		void	set_switch_distance		(float switch_distance);
	IC		void	set_switch_factor		(float switch_factor);
			void	set_switch_centre		(const Fvector& centre) const;
			Fvector switch_centre	() const;
};

#include "alife_switch_manager_inline.h"