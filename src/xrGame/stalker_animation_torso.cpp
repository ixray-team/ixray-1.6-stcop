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

namespace
{
	using TorsoAction = CStalkerAnimationNames::WeaponAction;
	using TorsoActions = xr_vector<CAniVector>;

	const TorsoActions& GetTorsoActions(const CStalkerAnimationData& Data, u32 State, u32 Slot)
	{
		const auto& States = Data.m_part_animations.A;
		if (State < States.size())
		{
			const auto& Slots = States[State].m_torso.A;
			if (Slot < Slots.size())
			{
				return Slots[Slot].A;
			}
		}
		static const TorsoActions Empty;
		return Empty;
	}

	MotionID TorsoClip(const TorsoActions& Actions, TorsoAction Action, u32 Phase = 0, bool Exact = false)
	{
		const u32 Index = static_cast<u32>(Action);
		if (Index >= Actions.size())
		{
			return {};
		}

		const auto& Clips = Actions[Index].A;
		if (Phase < Clips.size() && Clips[Phase])
		{
			return Clips[Phase];
		}
		if (Exact)
		{
			return {};
		}

		// Older banks commonly share reload_0 across all three stages.
		for (const auto& Clip : Clips)
		{
			if (Clip)
			{
				return Clip;
			}
		}
		return {};
	}

	MotionID SelectTorsoVariant(CStalkerAnimationPair& Pair, const TorsoActions& Actions, TorsoAction Action)
	{
		const u32 Index = static_cast<u32>(Action);
		if (Index >= Actions.size() || Actions[Index].A.empty())
		{
			return {};
		}
		return Pair.select(Actions[Index].A);
	}
}

MotionID CStalkerAnimationManager::aim_animation(u32 Slot, const TorsoActions& Actions, u32 Index) const
{
	if (m_special_danger_move && Slot == 2 && body_state() == eBodyStateStand)
	{
		const u32 Special = Index == 0 ? 4 : Index + 3;
		if (const auto Clip = TorsoClip(Actions, TorsoAction::Aim, Special, true))
		{
			return Clip;
		}
	}
	return TorsoClip(Actions, TorsoAction::Aim, Index);
}

MotionID CStalkerAnimationManager::LookBackAnimation(u32 Slot, const TorsoActions& Actions) const
{
	if (body_state() != eBodyStateStand || Slot != 2 || standing() || !need_look_back())
	{
		return {};
	}

	const auto Action = m_looking_back == 1 ? TorsoAction::LookLeft : TorsoAction::LookRight;
	const auto Clip = TorsoClip(Actions, Action, object().movement().movement_type() == eMovementTypeWalk ? 1 : 0);
	if (!Clip)
	{
		m_looking_back = 0;
	}
	return Clip;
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

MotionID CStalkerAnimationManager::DefaultTorsoAnimation(u32 Slot, EBodyState State) const
{
	const auto& Actions = GetTorsoActions(*m_data_storage, State, Slot);
	const auto& Movement = object().movement();
	const bool Walking = Movement.movement_type() == eMovementTypeWalk;
	if (Movement.mental_state() == eMentalStateFree)
	{
		const auto Action = standing() ? TorsoAction::Idle : (Walking ? TorsoAction::Walk : TorsoAction::Run);
		if (const auto Clip = TorsoClip(Actions, Action, 1))
		{
			return Clip;
		}
	}
	const auto Aim = aim_animation(Slot, Actions, standing() ? 0 : (Walking ? 2 : 3));
	return Aim ? Aim : TorsoClip(Actions, TorsoAction::Idle, 1);
}

MotionID CStalkerAnimationManager::unknown_object_animation(u32 Slot, const EBodyState& State) const
{
	const auto& Stalker = object();
#if USE_OLD_OBJECT_PLANNER
	const u32 Id = Stalker.CObjectHandler::planner().current_action_state_id();
	const bool Aiming = Id == ObjectHandlerSpace::eWorldOperatorFire1 || Id == ObjectHandlerSpace::eWorldOperatorFire2 ||
		Id == ObjectHandlerSpace::eWorldOperatorAim1 || Id == ObjectHandlerSpace::eWorldOperatorAim2 ||
		Id == ObjectHandlerSpace::eWorldOperatorAimingReady1 || Id == ObjectHandlerSpace::eWorldOperatorAimingReady2 ||
		Id == ObjectHandlerSpace::eWorldOperatorQueueWait1 || Id == ObjectHandlerSpace::eWorldOperatorQueueWait2;
	const bool Strap = Id == ObjectHandlerSpace::eWorldOperatorStrapping;
	const bool Unstrap = Id == ObjectHandlerSpace::eWorldOperatorUnstrapping;
	const bool StrapIdle = Id == ObjectHandlerSpace::eWorldOperatorStrapping2Idle;
	const bool UnstrapIdle = Id == ObjectHandlerSpace::eWorldOperatorUnstrapping2Idle;
#else
	const shared_str Id = Stalker.m_planner->CurrentActionStateName();
	const bool Aiming = Id == NAME_Fire1 || Id == NAME_Fire2 || Id == NAME_Aim1 || Id == NAME_Aim2 ||
		Id == NAME_AimingReady1 || Id == NAME_AimingReady2 || Id == NAME_AimQueue1 || Id == NAME_AimQueue2;
	const bool Strap = Id == NAME_Strapping;
	const bool Unstrap = Id == NAME_Unstrapping;
	const bool StrapIdle = Id == NAME_Strapping2Idle;
	const bool UnstrapIdle = Id == NAME_Unstrapping2Idle;
#endif
	if (Aiming)
	{
		const auto& Actions = GetTorsoActions(*m_data_storage, State, Slot);
		if (const auto Clip = LookBackAnimation(Slot, Actions))
		{
			return Clip;
		}
		return aim_animation(Slot, Actions, !standing() && Stalker.movement().movement_type() == eMovementTypeRun ? 3 : 0);
	}
	if (Strap || Unstrap || StrapIdle || UnstrapIdle)
	{
		const auto& Actions = GetTorsoActions(*m_data_storage, eBodyStateStand, Slot);
		return TorsoClip(Actions, Strap || StrapIdle ? TorsoAction::Strap : TorsoAction::Unstrap, StrapIdle || UnstrapIdle ? 1 : 0, true);
	}
	return DefaultTorsoAnimation(Slot, State);
}

MotionID CStalkerAnimationManager::weapon_animation(u32 Slot, const EBodyState& State)
{
	const auto& Actions = GetTorsoActions(*m_data_storage, State, Slot);
	auto& Movement = object().movement();
	if (Movement.mental_state() == eMentalStatePanic && Movement.movement_type() == eMovementTypeRun && State == eBodyStateStand &&
		!fis_zero(Movement.speed(object().character_physics_support()->movement())))
	{
		if (const auto Clip = TorsoClip(Actions, TorsoAction::Escape))
		{
			return Clip;
		}
	}

	MotionID Clip;
	switch (m_weapon->GetState())
	{
	case CWeapon::eReload:
		// Let a world profile supply the reload even if the legacy slot has none.
		return TorsoClip(Actions, TorsoAction::Reload, m_weapon->GetReloadState());
	case CWeapon::eShowing:
		Clip = SelectTorsoVariant(torso(), Actions, TorsoAction::Draw);
		break;
	case CWeapon::eHiding:
		Clip = SelectTorsoVariant(torso(), Actions, TorsoAction::Holster);
		break;
	case CWeapon::eHidden:
		return DefaultTorsoAnimation(0, State);
	case CWeapon::eFire:
	case CWeapon::eFire2:
		Clip = LookBackAnimation(Slot, Actions);
		if (!Clip)
		{
			Clip = TorsoClip(Actions, TorsoAction::Attack, !standing() && Movement.movement_type() == eMovementTypeRun ? 3 : 0);
		}
		break;
	}

	return Clip ? Clip : unknown_object_animation(Slot, State);
}

MotionID CStalkerAnimationManager::missile_animation(u32 Slot, const EBodyState& State)
{
	VERIFY(m_missile);
	const auto& Actions = GetTorsoActions(*m_data_storage, State, Slot);
	MotionID Clip;
	switch (m_missile->GetState())
	{
	case CMissile::eShowing:
		Clip = SelectTorsoVariant(torso(), Actions, TorsoAction::Draw);
		break;
	case CMissile::eHiding:
		Clip = SelectTorsoVariant(torso(), Actions, TorsoAction::Holster);
		break;
	case CMissile::eThrowStart:
		Clip = TorsoClip(Actions, TorsoAction::Attack);
		break;
	case CMissile::eReady:
	case CMissile::eBore:
		Clip = TorsoClip(Actions, TorsoAction::Attack, 1);
		break;
	case CMissile::eThrow:
		Clip = TorsoClip(Actions, TorsoAction::Attack, 2);
		break;
	case CMissile::eThrowEnd:
	case CMissile::eHidden:
		break;
	default:
		Clip = TorsoClip(Actions, TorsoAction::Aim, standing() ? 0 : (object().movement().movement_type() == eMovementTypeWalk ? 2 : 3));
		break;
	}
	return Clip ? Clip : TorsoClip(Actions, TorsoAction::Aim);
}

MotionID CStalkerAnimationManager::assign_torso_animation()
{
	const auto State = body_state();
	if (!object().inventory().ActiveItem())
	{
		return DefaultTorsoAnimation(0, State);
	}

	fill_object_info();
	const u32 Slot = object_slot();
	if (!m_weapon)
	{
		return m_missile ? missile_animation(Slot, State) : unknown_object_animation(Slot, State);
	}
	if (strapped())
	{
		return DefaultTorsoAnimation(0, State);
	}

	const MotionID Base = weapon_animation(Slot, State);
	if (m_weapon->IsHidden() || (State != eBodyStateStand && State != eBodyStateCrouch))
	{
		return Base;
	}

	const auto& World = m_data_storage->World;
	const MotionID Selected = World.SelectWeapon(Base, *m_weapon, State == eBodyStateCrouch);
	if (!Selected && m_weapon->GetState() == CWeapon::eReload)
	{
		return unknown_object_animation(Slot, State);
	}
	if (Selected && Selected != Base)
	{
		torso().RemapSelection(Base, Selected);
	}
	if (Selected && Selected != torso().animation())
	{
		World.TraceMotion(*object().cName(), Selected);
	}
	return Selected;
}
