#pragma once

#include "../ai_monster_squad.h"
#include "../ai_monster_squad_manager.h"

#define TEMPLATE_SPECIALIZATION template <\
	typename _Object\
>

#define CStateGroupAttackRunAbstract CStateGroupAttackRun<_Object>

TEMPLATE_SPECIALIZATION
CStateGroupAttackRunAbstract::CStateGroupAttackRun	(_Object *obj) : inherited(obj)
{
	m_next_encircle_tick = 0;
}

TEMPLATE_SPECIALIZATION
void CStateGroupAttackRunAbstract::initialize()
{
	inherited::initialize();
	this->object->path().prepare_builder	();

	// interception
	m_intercept_tick = Device.dwTimeGlobal;
	m_intercept.setHP(::Random.randF(M_PI*2.f), 0);
	m_intercept.normalize_safe();
	if ( !m_intercept.magnitude() )
	{
		m_intercept.set(0.f, 0.f, 1.f);
	}

	m_intercept_length = 3000 + rand()%4000;

	// prediction
	m_memorized_tick = Device.dwTimeGlobal;
	m_memorized_pos  = this->object->EnemyMan.GetTrackingPosition();
	m_predicted_vel  = cr_fvector3(0.f);

	// encirclement
	if ( Device.dwTimeGlobal > m_next_encircle_tick )
	{
		m_encircle_time = 2000 + rand()%4000;
		m_next_encircle_tick = Device.dwTimeGlobal + 8000 + rand()%8000;
	}
	else
	{
		m_encircle_time = 0;
	}

	m_encircle_dir  = m_intercept;
	CMonsterSquad *squad = monster_squad().get_squad(this->object);
	if ( squad && squad->SquadActive() )
	{
		SSquadCommand command;
		squad->GetCommand(this->object, command);
		if ( command.type == SC_ATTACK )
		{
			m_encircle_dir = command.direction;
		}
	}
	m_encircle_dir.normalize_safe();
	if ( !m_encircle_dir.magnitude() )
	{
		m_encircle_dir.set(0.f, 0.f, 1.f);
	}
}

TEMPLATE_SPECIALIZATION
void CStateGroupAttackRunAbstract::execute()
{
	if (this->object->IsEnemyInCar())
	{
		// The group run state is built around prediction and encirclement of a
		// moving humanoid. For a car the nearest surface point shifts as the
		// monster moves, so that logic makes dog circle the vehicle. Approach
		// a point just outside the car collision and let melee take over.
		const CEntityAlive* enemy = this->object->EnemyMan.get_enemy();
		const Fvector car_point = this->object->EnemyMan.GetTrackingPosition();
		u32 vertex = this->object->EnemyMan.GetTrackingVertex();
		if (!ai().level_graph().valid_vertex_id(vertex))
			vertex = this->object->ai_location().level_vertex_id();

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
		if (vertex == this->object->ai_location().level_vertex_id() &&
			!this->object->MeleeChecker.can_start_melee(enemy))
		{
			target = car_point;
		}

		this->object->set_action(ACT_RUN);
		this->object->anim().accel_activate(eAT_Aggressive);
		this->object->anim().accel_set_braking(false);
		this->object->path().set_target_point(target, vertex);
		// The default 1 m arrival radius would stop the monster one metre
		// short of the already-offset car approach point.
		this->object->path().set_distance_to_end(0.f);
		this->object->path().set_rebuild_time(this->object->get_attack_rebuild_time());
		this->object->path().set_use_covers(false);
		this->object->set_state_sound(MonsterSound::eMonsterSoundAggressive);
		this->object->path().extrapolate_path(true);
		this->object->path().set_try_min_time(false);
		this->object->path().set_use_dest_orient(false);
		return;
	}

	if ( Device.dwTimeGlobal > m_intercept_tick + m_intercept_length )
	{
		m_intercept_tick   = Device.dwTimeGlobal;
		m_intercept_length = 2000 + (rand()%4000);
		m_intercept.setHP(::Random.randF(M_PI*2.f), 0);
		m_intercept.normalize_safe();
		if ( !magnitude(m_intercept) )
		{
			m_intercept.set(0.f, 0.f, 1.f);
		}
	}

	const Fvector enemy_pos = this->object->EnemyMan.GetTrackingPosition();
	const int     memory_update_ms = 250;

	if ( Device.dwTimeGlobal > m_memorized_tick + memory_update_ms )
	{
		m_predicted_vel  = (enemy_pos-m_memorized_pos) * (1000.f / (Device.dwTimeGlobal-m_memorized_tick));
		m_predicted_vel.clamp( Fvector().set(10,10,10) );

		m_memorized_tick = Device.dwTimeGlobal;
		m_memorized_pos  = enemy_pos;
	}

	const SVelocityParam  velocity_run = this->object->move().get_velocity
		                                 (MonsterMovement::eVelocityParameterRunNormal);

	const float   self_vel  = velocity_run.velocity.linear;
	const Fvector self_pos  = this->object->Position();

	const Fvector self2enemy = enemy_pos - self_pos;
	const float   self2enemy_dist = magnitude(self2enemy);

	const float   epsilon = 0.001f;

	float prediction_time = 0;
	if ( self_vel > epsilon )
	{
		prediction_time = self2enemy_dist / self_vel;
		const int max_prediction_time = 5000;
		if ( prediction_time > max_prediction_time )
		{
			prediction_time = max_prediction_time;
		}
	}

	// classify if predicted enemy going to the left or right (viewed from our eyes)
	const Fvector linear_prediction = enemy_pos + m_predicted_vel*prediction_time;
	const Fvector self2linear       = linear_prediction - self_pos;
	const bool    predicted_left    = crossproduct(self2linear, self2enemy).z > 0;

	float h_angle, p_angle;
	self2enemy.getHP(h_angle, p_angle);

	const float angle = self2enemy_dist > epsilon ?
						0.5f*prediction_time*magnitude(m_predicted_vel) / self2enemy_dist : 0;

	h_angle = angle_normalize( h_angle + (predicted_left ? +1 : -1)*angle );

	const Fvector radial_prediction = self_pos +
		                              Fvector().setHP(h_angle, p_angle).normalize_safe()*self2enemy_dist;

	Fvector   target	 = radial_prediction + m_intercept*self2enemy_dist*0.5f;

	const u32 old_vertex = this->object->ai_location().level_vertex_id();

	u32       vertex	 = ai().level_graph().check_position_in_direction(old_vertex, self_pos, target);

	if ( !ai().level_graph().valid_vertex_id(vertex) )
	{
		target = enemy_pos;
		vertex = this->object->EnemyMan.GetTrackingVertex();
	}

	// установка параметров функциональных блоков
	this->object->set_action (ACT_RUN);

	this->object->anim().accel_activate			(eAT_Aggressive);
	this->object->anim().accel_set_braking		(false);
	this->object->path().set_target_point			(target, vertex);
	this->object->path().set_rebuild_time			(this->object->get_attack_rebuild_time());
	this->object->path().set_use_covers			(false);
	//this->object->path().set_cover_params			(0.1f, 30.f, 1.f, 30.f);
	this->object->set_state_sound					(MonsterSound::eMonsterSoundAggressive);

	this->object->path().extrapolate_path			(true);

	this->object->path().set_try_min_time         (self2enemy_dist >= 5.f);

	const bool enemy_at_home = this->object->Home->at_home(enemy_pos);

	if ( !enemy_at_home || Device.dwTimeGlobal < this->time_state_started + m_encircle_time )
	{
		this->object->path().set_use_dest_orient	(true);
  		this->object->path().set_dest_direction	(m_encircle_dir);
		this->object->path().set_try_min_time		(false);
	}
	else
	{
		this->object->path().set_use_dest_orient  (false);
	}
}

TEMPLATE_SPECIALIZATION
void CStateGroupAttackRunAbstract::finalize()
{
	inherited::finalize					();
	this->object->path().extrapolate_path	(false);
}

TEMPLATE_SPECIALIZATION
void CStateGroupAttackRunAbstract::critical_finalize()
{
	inherited::critical_finalize		();
	this->object->path().extrapolate_path	(false);
}


TEMPLATE_SPECIALIZATION
bool CStateGroupAttackRunAbstract::check_completion()
{
	// The distance to the car body, not the car-aware graph vertex, decides
	// when the group run can hand over to melee.
	if (this->object->IsEnemyInCar())
		return this->object->MeleeChecker.can_start_melee(this->object->EnemyMan.get_enemy());

	float m_fDistMin = this->object->MeleeChecker.get_min_distance();
	float dist		 = this->object->MeleeChecker.distance_to_enemy(this->object->EnemyMan.get_enemy());

	if ( dist < m_fDistMin )
	{
		return true;
	}

	return false;
}

TEMPLATE_SPECIALIZATION
bool CStateGroupAttackRunAbstract::check_start_conditions()
{
	float m_fDistMax = this->object->MeleeChecker.get_max_distance();
	float dist		 = this->object->MeleeChecker.distance_to_enemy(this->object->EnemyMan.get_enemy());

	if ( dist > m_fDistMax )
	{
		return true;
	}

	return false;
}
