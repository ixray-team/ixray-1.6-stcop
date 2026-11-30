#pragma once

#include "../ai_monster_squad.h"
#include "../ai_monster_squad_manager.h"

#define TEMPLATE_SPECIALIZATION template <\
	typename _Object\
>

#define CStateMonsterAttackRunAbstract CStateMonsterAttackRun<_Object>

TEMPLATE_SPECIALIZATION
void CStateMonsterAttackRunAbstract::initialize()
{
	inherited::initialize();
	this->object->path().prepare_builder	();	
}

TEMPLATE_SPECIALIZATION
void CStateMonsterAttackRunAbstract::execute()
{
	// установка параметров функциональных блоков
	this->object->anim().accel_activate			(eAT_Aggressive);
	this->object->anim().accel_set_braking		(false);
	
	const bool enemy_in_car				=	this->object->IsEnemyInCar();
	u32 level_vertex					=	this->object->EnemyMan.GetTrackingVertex();

	if (enemy_in_car)
	{
		// The graph vertex can be under the car, so targeting its position
		// makes the monster run into the collision. Aim one metre outside the
		// car surface instead and let check_completion() hand over to melee.
		const Fvector car_point = this->object->EnemyMan.GetTrackingPosition();
		if (!ai().level_graph().valid_vertex_id(level_vertex))
			level_vertex = this->object->ai_location().level_vertex_id();

		Fvector target = car_point;
		if (CObject* car = this->object->GetEnemyCarObject())
		{
			Fvector outward;
			outward.sub(car_point, car->Position());
			outward.y = 0.f;

			const float length = outward.magnitude();
			if (length > EPS_L)
			{
				outward.div(length);
				target.mad(outward, 1.f);
			}
		}

		// If the car-aware vertex is already under the monster but melee is
		// still out of reach, aim at the car surface instead of idling.
		if (level_vertex == this->object->ai_location().level_vertex_id() &&
			!this->object->MeleeChecker.can_start_melee(this->object->EnemyMan.get_enemy()))
		{
			target = car_point;
		}

		this->object->path().set_target_point(target, level_vertex);
		// The default 1 m arrival radius would stop the monster one metre
		// short of the already-offset car approach point.
		this->object->path().set_distance_to_end(0.f);
		this->object->set_action(ACT_RUN);
	}
	else
	{
		Fvector const level_pos = ai().level_graph().vertex_position(level_vertex);
		this->object->path().set_target_point(level_pos, level_vertex);

		if (level_vertex == this->object->ai_location().level_vertex_id())
			this->object->set_action(ACT_STAND_IDLE);
		else
			this->object->set_action(ACT_RUN);
	}

	this->object->path().set_rebuild_time			(this->object->get_attack_rebuild_time());
	this->object->path().set_use_covers			(!enemy_in_car);
	this->object->path().set_cover_params			(0.1f, 30.f, 1.f, 30.f);
	this->object->path().set_try_min_time			(false);
	this->object->set_state_sound					(MonsterSound::eMonsterSoundAggressive);
	this->object->path().extrapolate_path			(true);
	
	// обработать squad инфо	
	this->object->path().set_use_dest_orient		(false);

	CMonsterSquad *squad	= monster_squad().get_squad(this->object);
	if (squad && squad->SquadActive()) {
		// Получить команду
		SSquadCommand command;
		squad->GetCommand(this->object, command);
		
		if (command.type == SC_ATTACK) {
			this->object->path().set_use_dest_orient	(true);
			this->object->path().set_dest_direction	(command.direction);
		} 
	}
}

TEMPLATE_SPECIALIZATION
void CStateMonsterAttackRunAbstract::finalize()
{
	inherited::finalize					();
	this->object->path().extrapolate_path	(false);
}

TEMPLATE_SPECIALIZATION
void CStateMonsterAttackRunAbstract::critical_finalize()
{
	inherited::critical_finalize		();
	this->object->path().extrapolate_path	(false);
}

TEMPLATE_SPECIALIZATION
bool CStateMonsterAttackRunAbstract::check_completion()
{
	// The distance to the car body, not the car-aware graph vertex, decides
	// when the run can hand over to melee.
	if (this->object->IsEnemyInCar())
		return this->object->MeleeChecker.can_start_melee(this->object->EnemyMan.get_enemy());

	float m_fDistMin	= this->object->MeleeChecker.get_min_distance		();
	float dist			= this->object->MeleeChecker.distance_to_enemy	(this->object->EnemyMan.get_enemy());

	if (dist < m_fDistMin)	
		return true;

	return false;
}

TEMPLATE_SPECIALIZATION
bool CStateMonsterAttackRunAbstract::check_start_conditions()
{
	float m_fDistMax	= this->object->MeleeChecker.get_max_distance		();
	float dist			= this->object->MeleeChecker.distance_to_enemy	(this->object->EnemyMan.get_enemy());

	if (dist > m_fDistMax)	return true;

	return false;
}

