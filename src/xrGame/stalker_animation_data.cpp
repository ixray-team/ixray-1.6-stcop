////////////////////////////////////////////////////////////////////////////
//	Module 		: stalker_animation_data.cpp
//	Created 	: 13.10.2005
//  Modified 	: 13.10.2005
//	Author		: Dmitriy Iassenev
//	Description : Stalker animation data
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "stalker_animation_data.h"
#include "AnimationNames.h"

CStalkerAnimationData::CStalkerAnimationData(IKinematicsAnimated* skeleton_animated)
{
	m_part_animations.Load(skeleton_animated, "");
	m_head_animations.Load(skeleton_animated, "");
	m_global_animations.Load(skeleton_animated, "item_");
	
	// TODO: Implement full animset loading for burning
	TempBurningAnimation = skeleton_animated->ID_Cycle_Safe("ragdoll_anomaly_jarka_0"); // just placeholder

	MotionSlots.reserve(skeleton_animated->LL_MotionsSlotCount());
	for (u16 i = 0; i < skeleton_animated->LL_MotionsSlotCount(); ++i)
		MotionSlots.emplace_back(skeleton_animated->LL_MotionsSlot(i));
}