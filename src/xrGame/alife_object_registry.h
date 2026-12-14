////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_object_registry.h
//	Created 	: 15.01.2003
//  Modified 	: 12.05.2004
//	Author		: Dmitriy Iassenev
//	Description : ALife object registry
////////////////////////////////////////////////////////////////////////////

#pragma once

#include "xrServer_Objects_ALife.h"

struct DeferredOnlineTransition
{
	ALife::_OBJECT_ID ObjectId = ALife::INVALID_OBJECT_ID;
	ALife::_OBJECT_ID GroupId = ALife::INVALID_OBJECT_ID;
};

class CALifeObjectRegistry
{
public:
	typedef xr_map<ALife::_OBJECT_ID, CSE_ALifeDynamicObject*>	OBJECT_REGISTRY;

protected:
	OBJECT_REGISTRY					m_objects;

	// todo: see search manager, random access iterator must be for using clipper, sadly maps are not usable for this due to linear complexity (and so clipper is useless in such containers)
	// todo: needed to be refactored because Level contains objects as vector so it is better to have vector and some unordered_set for searching id if we want to make searching faster than std::find of vector?
	xr_vector<CSE_ALifeDynamicObject*> m_objects_as_vec;
private:
	using DeferredOnlineQueue = xr_list<DeferredOnlineTransition>;
	DeferredOnlineQueue DeferredOnline;
	xr_hash_map<ALife::_OBJECT_ID, DeferredOnlineQueue::iterator> DeferredOnlineById;
	DeferredOnlineQueue::iterator EraseDeferredOnline(DeferredOnlineQueue::iterator Entry);

			void					save					(IWriter &memory_stream, CSE_ALifeDynamicObject *object, u32 &object_count);

public:
	static void WriteObjectRecord(IWriter& stream, CSE_ALifeDynamicObject* object);
	static	CSE_ALifeDynamicObject	*get_object				(IReader &file_stream);

public:
									CALifeObjectRegistry	(const char* section);
	virtual							~CALifeObjectRegistry	();
	virtual	void					save					(IWriter &memory_stream);
			void					load					(IReader &file_stream);
	IC		void					add						(CSE_ALifeDynamicObject *object);
	IC		void					remove					(const ALife::_OBJECT_ID &id, bool no_assert = false);
	IC		CSE_ALifeDynamicObject	*object					(const ALife::_OBJECT_ID &id, bool no_assert = false) const;
	IC		const OBJECT_REGISTRY	&objects				() const;
	IC		OBJECT_REGISTRY			&objects				();
	const xr_vector<CSE_ALifeDynamicObject*> objects_vec() const;

	void QueueDeferredOnline(ALife::_OBJECT_ID Id, ALife::_OBJECT_ID GroupId = ALife::INVALID_OBJECT_ID);
	bool HasDeferredOnline(ALife::_OBJECT_ID Id) const;
	template <typename IsBlocked>
	DeferredOnlineTransition TakeDeferredOnline(IsBlocked Blocked);
	DeferredOnlineTransition TakeDeferredGroupMember(ALife::_OBJECT_ID GroupId);
	void CancelDeferredGroupMembers(ALife::_OBJECT_ID GroupId);
	void CancelDeferredGroupMember(ALife::_OBJECT_ID GroupId, ALife::_OBJECT_ID Id);
	void PrioritizeDeferredGroupMember(ALife::_OBJECT_ID GroupId);
};

#include "alife_object_registry_inline.h"