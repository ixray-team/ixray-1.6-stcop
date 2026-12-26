////////////////////////////////////////////////////////////////////////////
//	Module 		: stalker_animation_data_storage.cpp
//	Created 	: 13.10.2005
//  Modified 	: 13.10.2005
//	Author		: Dmitriy Iassenev
//	Description : Stalker animation data storage
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "stalker_animation_data_storage.h"
#include "stalker_animation_data.h"
#include "object_broker.h"
#include "../Include/xrRender/Kinematics.h"

class data_predicate {
private:
	IKinematicsAnimated			*m_object;

public:
	IC			data_predicate	(IKinematicsAnimated *skeleton_animated)
	{
		VERIFY				(skeleton_animated);
		m_object			= skeleton_animated;
	}

	IC	bool	operator()		(const CStalkerAnimationDataStorage::OBJECT &object) const
	{
		if (m_object->LL_MotionsSlotCount() != object->MotionSlots.size())
			return			(false);

		for (u16 i=0, n=m_object->LL_MotionsSlotCount(); i<n; ++i)
			if (!(m_object->LL_MotionsSlot(i) == object->MotionSlots[i]))
				return		(false);

		return				(true);
	}
};

CStalkerAnimationDataStorage::~CStalkerAnimationDataStorage	()
{
	clear					();
}

void CStalkerAnimationDataStorage::clear()
{
	m_objects.clear();
}

xr_shared_ptr<const CStalkerAnimationData> CStalkerAnimationDataStorage::object(IKinematicsAnimated* skeleton_animated)
{
	if (skeleton_animated == nullptr)
		return {};
	OBJECTS::const_iterator I = std::find_if(m_objects.begin(), m_objects.end(), data_predicate(skeleton_animated));
	if (I != m_objects.end())
		return *I;

	m_objects.emplace_back(xr_make_shared<CStalkerAnimationData>(skeleton_animated));
	return m_objects.back();
}
