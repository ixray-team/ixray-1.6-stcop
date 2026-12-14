#include "alife_object_registry.h"
////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_object_registry_רעהרעף.h
//	Created 	: 15.01.2003
//  Modified 	: 12.05.2004
//	Author		: Dmitriy Iassenev
//	Description : ALife object registry inline functions
////////////////////////////////////////////////////////////////////////////

#pragma once



IC void CALifeObjectRegistry::add(CSE_ALifeDynamicObject* object)
{
	if (objects().find(object->ID) != objects().end()) {
		THROW2((*(objects().find(object->ID))).second == object, "The specified object is already presented in the Object Registry!");
		THROW2((*(objects().find(object->ID))).second != object, "Object with the specified ID is already presented in the Object Registry!");
	}

	m_objects.insert(std::make_pair(object->ID, object));

	m_objects_as_vec.push_back(object);
}

IC void CALifeObjectRegistry::remove(const ALife::_OBJECT_ID& id, bool no_assert)
{
	OBJECT_REGISTRY::iterator	I = m_objects.find(id);
	if (I == m_objects.end()) {
		THROW2(no_assert, "The specified object hasn't been found in the Object Registry!");
		return;
	}

	if (const auto Entry = DeferredOnlineById.find(id); Entry != DeferredOnlineById.end())
	{
		EraseDeferredOnline(Entry->second);
	}
	if (I->second->cast_online_offline_group() || I->second->cast_group_abstract())
	{
		CancelDeferredGroupMembers(id);
	}
	m_objects.erase(I);
	auto to_delete = std::find_if(m_objects_as_vec.begin(), m_objects_as_vec.end(), [id](const CSE_ALifeDynamicObject* pObject) {
		return pObject->ID == id;
		});

	m_objects_as_vec.erase(to_delete);
}

inline CALifeObjectRegistry::DeferredOnlineQueue::iterator CALifeObjectRegistry::EraseDeferredOnline(
	DeferredOnlineQueue::iterator Entry)
{
	DeferredOnlineById.erase(Entry->ObjectId);
	return DeferredOnline.erase(Entry);
}

inline void CALifeObjectRegistry::QueueDeferredOnline(ALife::_OBJECT_ID Id, ALife::_OBJECT_ID GroupId)
{
	if (const auto Entry = DeferredOnlineById.find(Id); Entry != DeferredOnlineById.end())
	{
		Entry->second->GroupId = GroupId;
		return;
	}

	const auto Entry = DeferredOnline.insert(DeferredOnline.end(), {Id, GroupId});
	DeferredOnlineById.emplace(Id, Entry);
}

inline bool CALifeObjectRegistry::HasDeferredOnline(ALife::_OBJECT_ID Id) const
{
	return DeferredOnlineById.contains(Id);
}

template <typename IsBlocked>
inline DeferredOnlineTransition CALifeObjectRegistry::TakeDeferredOnline(IsBlocked Blocked)
{
	const auto Position = std::find_if(DeferredOnline.begin(), DeferredOnline.end(),
		[&](const DeferredOnlineTransition& Entry) { return !Blocked(Entry); });
	if (Position == DeferredOnline.end())
	{
		return {};
	}

	const auto Transition = *Position;
	EraseDeferredOnline(Position);
	return Transition;
}

inline DeferredOnlineTransition CALifeObjectRegistry::TakeDeferredGroupMember(ALife::_OBJECT_ID GroupId)
{
	const auto Entry = std::find_if(DeferredOnline.begin(), DeferredOnline.end(),
		[GroupId](const DeferredOnlineTransition& Pending) { return Pending.GroupId == GroupId; });
	if (Entry == DeferredOnline.end())
	{
		return {};
	}

	const auto Transition = *Entry;
	EraseDeferredOnline(Entry);
	return Transition;
}

inline void CALifeObjectRegistry::CancelDeferredGroupMembers(ALife::_OBJECT_ID GroupId)
{
	for (auto Entry = DeferredOnline.begin(); Entry != DeferredOnline.end();)
	{
		if (Entry->GroupId == GroupId)
		{
			Entry = EraseDeferredOnline(Entry);
		}
		else
		{
			++Entry;
		}
	}
}

inline void CALifeObjectRegistry::CancelDeferredGroupMember(ALife::_OBJECT_ID GroupId, ALife::_OBJECT_ID Id)
{
	const auto Entry = DeferredOnlineById.find(Id);
	if (Entry != DeferredOnlineById.end() && Entry->second->GroupId == GroupId)
	{
		EraseDeferredOnline(Entry->second);
	}
}

inline void CALifeObjectRegistry::PrioritizeDeferredGroupMember(ALife::_OBJECT_ID GroupId)
{
	const auto Entry = std::find_if(DeferredOnline.begin(), DeferredOnline.end(),
		[GroupId](const DeferredOnlineTransition& Pending) { return Pending.GroupId == GroupId; });
	if (Entry != DeferredOnline.end())
	{
		DeferredOnline.splice(DeferredOnline.begin(), DeferredOnline, Entry);
	}
}

IC	CSE_ALifeDynamicObject *CALifeObjectRegistry::object	(const ALife::_OBJECT_ID &id, bool no_assert) const
{
	PROF_EVENT("ALife/objects::object")
	OBJECT_REGISTRY::const_iterator	I = objects().find(id);

	if (objects().end() == I)
	{
#ifdef DEBUG
		if (!no_assert)
			Msg					("There is no object with id %d!",id);
#endif
		THROW2					(no_assert,"Specified object hasn't been found in the object registry!");
		return					(0);
	}

	return						((*I).second);
}

IC	const CALifeObjectRegistry::OBJECT_REGISTRY &CALifeObjectRegistry::objects	() const
{
	return						(m_objects);
}

IC	CALifeObjectRegistry::OBJECT_REGISTRY &CALifeObjectRegistry::objects		()
{
	return						(m_objects);
}

inline const xr_vector<CSE_ALifeDynamicObject*> CALifeObjectRegistry::objects_vec() const
{
	return m_objects_as_vec;
}
