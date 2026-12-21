#include "StdAfx.h"
#include "karlik.h"
#include "karlik_state_manager.h"

#include "BurningComponent.h"
#include "../control_animation_base.h"
#include "../control_direction_base.h"
#include "../control_movement_base.h"
#include "../control_path_builder_base.h"

#include "../states/monster_state_rest.h"
#include "../states/monster_state_eat.h"
#include "../states/monster_state_attack.h"
#include "../states/monster_state_panic.h"
#include "../states/monster_state_hear_danger_sound.h"
#include "../states/monster_state_hitted.h"
#include "../states/monster_state_hear_int_sound.h"
#include "../states/monster_state_controlled.h"

#include "../../../EntityCondition.h"

CStateManagerKarlik::CStateManagerKarlik(CKarlik* obj) : inherited(obj)
{
	add_state(eStateRest, new CStateMonsterRest<CKarlik>(obj));
	add_state(eStateAttack, new CStateMonsterAttack<CKarlik>(obj));
	add_state(eStateEat, new CStateMonsterEat<CKarlik>(obj));
	add_state(eStateHearDangerousSound, new CStateMonsterHearDangerousSound<CKarlik>(obj));
	add_state(eStatePanic, new CStateMonsterPanic<CKarlik>(obj));
	add_state(eStateHitted, new CStateMonsterHitted<CKarlik>(obj));
	add_state(eStateHearInterestingSound, new CStateMonsterHearInterestingSound<CKarlik>(obj));
	add_state(eStateControlled, new CStateMonsterControlled<CKarlik>(obj));
}

CStateManagerKarlik::~CStateManagerKarlik()
{
}

void CStateManagerKarlik::execute()
{
	u32 StateId = u32(-1);

	if (!object->is_under_control())
	{
		const CEntityAlive* Enemy = object->EnemyMan.get_enemy();

		if (auto BurningComp = object->GetComponent<TBurningComponent>(); BurningComp && BurningComp->IsBurning())
		{
			StateId = eStatePanic;
		}
		else if (Enemy)
		{
			switch (object->EnemyMan.get_danger_type())
			{
			case eStrong:
				StateId = eStatePanic;
				break;
			case eWeak:
				StateId = eStateAttack;
				break;
			}
		}
		else if (object->HitMemory.is_hit())
		{
			StateId = eStateHitted;
		}
		else if (object->hear_interesting_sound)
		{
			StateId = eStateHearInterestingSound;
		}
		else if (object->hear_dangerous_sound)
		{
			StateId = eStateHearDangerousSound;
		}
		else
		{
			StateId = can_eat() ? eStateEat : eStateRest;
		}
	}
	else
	{
		StateId = eStateControlled;
	}

	select_state(StateId);

	get_state_current()->execute();

	prev_substate = current_substate;
}
