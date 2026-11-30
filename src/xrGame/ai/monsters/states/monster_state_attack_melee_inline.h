#pragma once

#define TEMPLATE_SPECIALIZATION template <\
	typename _Object\
>

#define CStateMonsterAttackMeleeAbstract CStateMonsterAttackMelee<_Object>

TEMPLATE_SPECIALIZATION
CStateMonsterAttackMeleeAbstract::CStateMonsterAttackMelee(_Object *obj) : inherited(obj)
{
}

TEMPLATE_SPECIALIZATION
CStateMonsterAttackMeleeAbstract::~CStateMonsterAttackMelee()
{
}


TEMPLATE_SPECIALIZATION
void CStateMonsterAttackMeleeAbstract::execute()
{
	this->object->set_action			(ACT_ATTACK);

	Fvector target;
	if (this->object->IsEnemyInCar())
	{
		// Face the nearest point of the car body, not the hidden actor. The
		// same point is used for the approach, melee range and hit check.
		target = this->object->GetEnemyAttackPosition();
		if (target.distance_to(this->object->Position()) <= EPS_L)
		{
			CObject* Car = this->object->GetEnemyCarObject();
			if (Car != nullptr)
				target = Car->Position();
		}
		if (target.distance_to(this->object->Position()) <= EPS_L)
			target.mad(this->object->Position(), this->object->Direction(), 1.f);
	}
	else
	{
		target = this->object->EnemyMan.get_enemy()->Position();
	}

	if (this->object->control().direction().is_face_target(target, PI_DIV_3))
		this->object->dir().face_target	(target, 800);
	else 
		this->object->dir().face_target	(target, 0, deg(15));

	this->object->set_state_sound		(MonsterSound::eMonsterSoundAggressive);
}

TEMPLATE_SPECIALIZATION
bool CStateMonsterAttackMeleeAbstract::check_start_conditions()
{
	return (
		this->object->MeleeChecker.can_start_melee(this->object->EnemyMan.get_enemy()) &&
		(this->object->EnemyMan.see_enemy_now() || this->object->IsEnemyInCar())
	);
}

TEMPLATE_SPECIALIZATION
bool CStateMonsterAttackMeleeAbstract::check_completion()
{
	return (this->object->MeleeChecker.should_stop_melee(this->object->EnemyMan.get_enemy()));
}