#include "StdAfx.h"
#include "melee_checker.h"
#include "basemonster/base_monster.h"
#include "../../ai_space.h"
#include "../../level_graph.h"
#include "../../../Include/xrRender/KinematicsAnimated.h"
#include "../../../xrEngine/xr_collide_form.h"

#define MAX_TRACE_ENEMY_RANGE	6.f

float CMeleeChecker::distance_to_enemy(const CEntityAlive *enemy)
{
	// The actor is inside the car, so the monster must stop at the car body,
	// not at the actor's hidden position. The nearest point of the car's
	// oriented bounding box is stable for a moving vehicle; a ray to the car
	// root overestimates the distance when the closest body side is oblique.
	if (m_object->IsEnemyInCar())
		return m_object->GetEnemyAttackPosition().distance_to(m_object->Position());

	float dist = enemy->Position().distance_to	(m_object->Position());
	if (dist > MAX_TRACE_ENEMY_RANGE)			return dist;

	Fvector					enemy_center;
	enemy->Center			(enemy_center);

	Fvector					my_head_pos = get_head_position(m_object);
	
	Fvector					dir; 
	dir.sub					(enemy_center, my_head_pos);
	dir.normalize_safe		();

	collide::ray_defs		r_query	(my_head_pos, dir, MAX_TRACE_ENEMY_RANGE, CDB::OPT_CULL | CDB::OPT_ONLYNEAREST, collide::rqtObject);
	r_res.r_clear			();

	if (m_object->CFORM()->_RayQuery(r_query, r_res)) {
		if (!r_res.r_any().IsStatic() && r_res.r_any().GetDynamic() == enemy)
		{
			dist			= r_res.r_any().range;
		}
	}

	return					(dist);
}

void CMeleeChecker::on_hit_attempt(bool hit_success) 
{
	// добавить новый элемент в стек
	for (u32 i=HIT_STACK_SIZE-1; i > 0; i--) m_hit_stack[i] = m_hit_stack[i-1];
	m_hit_stack[0] = hit_success;

	// проверить однородность стека
	bool stack_similar = true;	
	for (u32 i=1; i < HIT_STACK_SIZE; i++) if (m_hit_stack[i] != hit_success) {stack_similar = false; break;}

	if (!stack_similar) return;

	// обновить m_current_min_distance
	if (hit_success) {
		if (m_current_min_distance + m_as_step < m_min_attack_distance)	m_current_min_distance += m_as_step;
		else m_current_min_distance = m_min_attack_distance;
	} else {
		if (m_current_min_distance > m_as_min_dist + m_as_step) m_current_min_distance -= m_as_step;
		else m_current_min_distance = m_as_min_dist;
	}
}

bool	CMeleeChecker::can_start_melee (const CEntityAlive *enemy)
{
	// A car body hides the actor from the visual check. The car-surface
	// distance is authoritative while the enemy is inside a vehicle.
	if (m_object->IsEnemyInCar())
	{
		// The car-aware graph vertex is the actual approach point. Once the
		// monster reaches it, the path builder has nowhere closer to go, so
		// hand over to melee even if MinAttackDist is still slightly larger.
		const u32 ApproachVertex = m_object->EnemyMan.GetTrackingVertex();
		if (ai().level_graph().valid_vertex_id(ApproachVertex))
		{
			const Fvector Approach = ai().level_graph().vertex_position(ApproachVertex);
			if (m_object->Position().distance_to(Approach) <= 1.f)
				return true;
		}

		// Stop a little inside the configured melee radius: the attack
		// animation reach is shorter than MinAttackDist, so handing over to
		// melee exactly at MinAttackDist makes the monster attack from just
		// outside its own hit range.
		const float StartDistance = std::max(0.5f, get_min_distance() - 0.5f);
		return distance_to_enemy(enemy) < StartDistance;
	}

	if (!m_object->EnemyMan.see_enemy_now(enemy))
	{
		return false;
	}

	return distance_to_enemy(enemy) < get_min_distance();
}

bool	CMeleeChecker::should_stop_melee (const CEntityAlive *enemy)
{
	return distance_to_enemy(enemy) > get_max_distance();
}

