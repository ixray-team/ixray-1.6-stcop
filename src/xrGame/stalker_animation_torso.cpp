////////////////////////////////////////////////////////////////////////////
//	Module 		: stalker_torso_animation.cpp
//	Created 	: 19.11.2004
//  Modified 	: 19.11.2004
//	Author		: Dmitriy Iassenev
//	Description : Torso animations for monster "Stalker"
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "stalker_animation_manager.h"
#include "ai/stalker/ai_stalker.h"
#include "Inventory.h"
#include "Weapon.h"
#include "Missile.h"
#include "ObjectHandlerSpace.h"
#include "stalker_movement_manager_smart_cover.h"
#include "EntityCondition.h"
#include "RbmkObjectHandlerPlanner.h"
#include "stalker_animation_data.h"
#include "stalker_animation_manager_impl.h"

#if USE_OLD_OBJECT_PLANNER
#	include "Legacy/object_handler_planner.h"
#endif

static shared_str NAME_Fire1 = "Fire1";
static shared_str NAME_Fire2 = "Fire2";
static shared_str NAME_Aim1 = "Aim1";
static shared_str NAME_Aim2 = "Aim2";
static shared_str NAME_AimingReady1 = "AimingReady1";
static shared_str NAME_AimingReady2 = "AimingReady2";
static shared_str NAME_AimQueue1 = "AimQueue1";
static shared_str NAME_AimQueue2 = "AimQueue2";
static shared_str NAME_Strapping2Idle = "StrappingToIdle";
static shared_str NAME_Strapping = "Strapping";
static shared_str NAME_Unstrapping2Idle = "UnstrappingToIdle";
static shared_str NAME_Unstrapping = "Unstrapping";

const u32 need_look_back_time_interval = 2000;

MotionID CStalkerAnimationManager::aim_animation(const u32& slot, const xr_vector<CAniVector>& animation, const u32& index) const
{
	if (!m_special_danger_move || slot != 2 || body_state() != eBodyStateStand)
	{
		return (animation[6].A[index]);
	}

	if (animation[6].A.size() < 7)
	{
		Msg("! cannot find special danger animations for object with visual %s", object().cNameVisual().c_str());
		return animation[6].A[index];
	}

	switch (index)
	{
		case 0: return (animation[6].A[4]);
		case 2: return (animation[6].A[5]);
		case 3: return (animation[6].A[6]);
		default: NODEFAULT;
	}

	return MotionID();
}

void CStalkerAnimationManager::torso_play_callback(CBlend* blend)
{
	CAI_Stalker* object = (CAI_Stalker*)blend->CallbackParam;
	VERIFY(object);

	CStalkerAnimationManager& animation = object->animation();
	CStalkerAnimationPair& pair = animation.torso();
	pair.on_animation_end();

	if (animation.m_looking_back) 
	{
		animation.m_change_direction_time = Device.dwTimeGlobal + need_look_back_time_interval;
		animation.m_looking_back = 0;
	}
}

MotionID CStalkerAnimationManager::no_object_animation(const EBodyState& body_state) const
{
	const CAI_Stalker& stalker = object();
	const stalker_movement_manager_smart_cover& movement = stalker.movement();
	const xr_vector<CAniVector>& animation = m_data_storage->m_part_animations.A[body_state].m_torso.A[0].A;

	if (eMentalStateFree == movement.mental_state())
	{
		VERIFY3(eBodyStateStand == movement.body_state(), "Cannot run FREE animations, when body state is not stand!", *stalker.cName());

		if (standing())
		{
			return animation[9].A[1];
		}

		return animation[7 + movement.movement_type()].A[1];
	}

	if (standing())
	{
		return (aim_animation(0, animation, 0));
	}

	if (eMovementTypeWalk == movement.movement_type())
	{
		return (aim_animation(0, animation, 2));
	}

	VERIFY(eMovementTypeRun == movement.movement_type());
	return (aim_animation(0, animation, 3));
}

MotionID CStalkerAnimationManager::unknown_object_animation(u32 slot, const EBodyState& body_state) const
{
	// animation shortcuts
	typedef CStalkerAnimationState	STATE;
	const xr_vector<STATE>& part_animations = m_data_storage->m_part_animations.A;
	const xr_vector<CAniVector>& animation = part_animations[body_state].m_torso.A[slot].A;
	const xr_vector<CAniVector>& animation_stand = part_animations[eBodyStateStand].m_torso.A[slot].A;

	// stalker shortcuts
	const CAI_Stalker& stalker = object();
	const stalker_movement_manager_smart_cover& movement = stalker.movement();
#if USE_OLD_OBJECT_PLANNER
	u32								id = stalker.CObjectHandler::planner().current_action_state_id();

	switch (id) {
	case ObjectHandlerSpace::eWorldOperatorFire1:
	case ObjectHandlerSpace::eWorldOperatorFire2:
	case ObjectHandlerSpace::eWorldOperatorAim1:
	case ObjectHandlerSpace::eWorldOperatorAim2:
	case ObjectHandlerSpace::eWorldOperatorAimingReady1:
	case ObjectHandlerSpace::eWorldOperatorAimingReady2:
	case ObjectHandlerSpace::eWorldOperatorQueueWait1:
	case ObjectHandlerSpace::eWorldOperatorQueueWait2: {
		if (standing())
			return				(aim_animation(slot, animation, 0));

		if (eMovementTypeWalk == movement.movement_type()) {
			if ((body_state == eBodyStateStand) && (slot == 2) && need_look_back())
				return			(animation[13 + m_looking_back - 1].A[1]);
			else
				return			(aim_animation(slot, animation, 0));
		}

		if ((body_state == eBodyStateStand) && (slot == 2) && need_look_back())
			return				(animation[13 + m_looking_back - 1].A[0]);

		VERIFY(eMovementTypeRun == movement.movement_type());
		return					(aim_animation(slot, animation, 3));
	}

	case ObjectHandlerSpace::eWorldOperatorStrapping:
		return					(animation_stand[11].A[0]);
	case ObjectHandlerSpace::eWorldOperatorUnstrapping:
		return					(animation_stand[12].A[0]);
	case ObjectHandlerSpace::eWorldOperatorStrapping2Idle:
		return					(animation_stand[11].A[1]);
	case ObjectHandlerSpace::eWorldOperatorUnstrapping2Idle:
		return					(animation_stand[12].A[1]);
	}
#else
	shared_str CurrentStateName = stalker.m_planner->CurrentActionStateName();

	if (CurrentStateName == NAME_Fire1 || CurrentStateName == NAME_Fire2 ||
		CurrentStateName == NAME_Aim1 || CurrentStateName == NAME_Aim2 ||
		CurrentStateName == NAME_AimingReady1 || CurrentStateName == NAME_AimingReady2 ||
		CurrentStateName == NAME_AimQueue1 || CurrentStateName == NAME_AimQueue2)
	{
		if (standing())
		{
			return aim_animation(slot, animation, 0);
		}

		if (eMovementTypeWalk == movement.movement_type())
		{
			if ((body_state == eBodyStateStand) && (slot == 2) && need_look_back())
			{
				return (animation[13 + m_looking_back - 1].A[1]);
			}

			return aim_animation(slot, animation, 0);
		}

		if ((body_state == eBodyStateStand) && (slot == 2) && need_look_back())
		{
			return animation[13 + m_looking_back - 1].A[0];
		}

		VERIFY(eMovementTypeRun == movement.movement_type());
		return aim_animation(slot, animation, 3);
	}

	else if (CurrentStateName == NAME_Strapping)
	{
		return animation_stand[11].A[0];
	}
	else if (CurrentStateName == NAME_Unstrapping)
	{
		return animation_stand[12].A[0];
	}
	else if (CurrentStateName == NAME_Strapping2Idle)
	{
		return animation_stand[11].A[1];
	}
	else if (CurrentStateName == NAME_Unstrapping2Idle)
	{
		return animation_stand[12].A[1];
	}

#endif

	if (eMentalStateFree == movement.mental_state())
	{
		VERIFY3(eBodyStateStand == movement.body_state(), "Cannot run FREE animation when body state is not stand!", *object().cName());

		if (standing())
		{
			return animation[9].A[1];
		}

		return animation[7 + movement.movement_type()].A[1];
	}

	if (standing())
	{
		return aim_animation(slot, animation, 0);
	}

	if (eMovementTypeWalk == movement.movement_type())
	{
		return aim_animation(slot, animation, 2);
	}

	VERIFY(eMovementTypeRun == movement.movement_type());

	if (eBodyStateStand == movement.body_state())
	{
		return aim_animation(slot, animation, 3);
	}

	return aim_animation(slot, animation, 3);
}

MotionID CStalkerAnimationManager::weapon_animation	(u32 slot, const EBodyState &body_state)
{
	const xr_vector<CAniVector> &animation = m_data_storage->m_part_animations.A[body_state].m_torso.A[slot].A;

	if (eMentalStatePanic == object().movement().mental_state() && eMovementTypeRun == object().movement().movement_type() && body_state == eBodyStateStand &&
		!fis_zero(object().movement().speed(object().character_physics_support()->movement()))) 
	{
		return (animation[15].A[0]);
	}

	switch (m_weapon->GetState()) 
	{
		case CWeapon::eReload :
		{
			switch (m_weapon->GetReloadState())
			{
				case CWeapon::eSubstateReloadBegin:		return (animation[4].A[0]);
				case CWeapon::eSubstateReloadInProcess: return (animation[4].A[1]);
				case CWeapon::eSubstateReloadEnd:		return (animation[4].A[2]);

				default: NODEFAULT;
			}

			return (animation[4].A[0]);
		}

		case CWeapon::eShowing : return (torso().select(animation[0].A));
		case CWeapon::eHiding :  return (torso().select(animation[3].A));
		case CWeapon::eHidden :  return (no_object_animation(body_state));
		case CWeapon::eFire:
		case CWeapon::eFire2 : 
		{
			CAI_Stalker &stalker = object();
			stalker_movement_manager_smart_cover &movement = stalker.movement();
			if (standing())
			{
				return (animation[1].A[0]);
			}

			if (eMovementTypeWalk == movement.movement_type())
			{
				if ((body_state == eBodyStateStand) && (slot == 2) && need_look_back())
					return (animation[13 + m_looking_back - 1].A[1]);

				return (animation[1].A[0]);
			}

			if ((body_state == eBodyStateStand) && (slot == 2) && need_look_back())
				return (animation[13 + m_looking_back - 1].A[0]);

			VERIFY (eMovementTypeRun == movement.movement_type());
			return (animation[1].A[3]);
		}
	}

	return (unknown_object_animation(slot,body_state));
}

MotionID CStalkerAnimationManager::missile_animation(u32 slot, const EBodyState& body_state)
{
	VERIFY(m_missile);

	const xr_vector<CAniVector>& animation = m_data_storage->m_part_animations.A[body_state].m_torso.A[slot].A;

	switch (m_missile->GetState())
	{
		case CMissile::eShowing:	return (torso().select(animation[0].A));
		case CMissile::eHiding:		return (torso().select(animation[3].A));
		case CMissile::eThrowStart: return (animation[1].A[0]);
		case CMissile::eReady:		return (animation[1].A[1]);
		case CMissile::eThrow:		return (animation[1].A[2]);
		case CMissile::eThrowEnd:	return (animation[6].A[0]);
		case CMissile::eBore:		return (animation[1].A[1]);
		case CMissile::eHidden:		return (animation[6].A[0]);
		case CMissile::eIdle:
		default:
		{
			CAI_Stalker& stalker = object();
			stalker_movement_manager_smart_cover& movement = stalker.movement();
			if (standing())
			{
				return (animation[6].A[0]);
			}

			if (eMovementTypeWalk == movement.movement_type())
			{
				return (animation[6].A[2]);
			}

			return (animation[6].A[3]);
		}
	}
}

MotionID CStalkerAnimationManager::assign_torso_animation()
{
	EBodyState body_state = this->body_state();

	if (!object().inventory().ActiveItem())
	{
		return (no_object_animation(body_state));
	}

	fill_object_info();

	if (m_weapon) 
	{
		if (!strapped())
		{
			const MotionID Base = weapon_animation(object_slot(), body_state);
			if (!m_weapon->IsHidden() && (body_state == eBodyStateStand || body_state == eBodyStateCrouch))
			{
				const auto& World = m_data_storage->World;
				const MotionID Selected = World.SelectWeapon(Base, *m_weapon, body_state == eBodyStateCrouch);
				if (Selected != torso().animation())
				{
					World.TraceMotion(*object().cName(), Selected);
				}
				return Selected;
			}
			return Base;
		}

		return (no_object_animation(body_state));
	}

	if (m_missile)
	{
		return (missile_animation(object_slot(), body_state));
	}

	return (unknown_object_animation(object_slot(), body_state));
}
