////////////////////////////////////////////////////////////////////////////
//	Module 		: stalker_movement_manager_obstacles.cpp
//	Created 	: 27.03.2007
//  Modified 	: 27.03.2007
//	Author		: Dmitriy Iassenev
//	Description : Stalker movement manager: dynamic obstacles avoidance
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "stalker_movement_manager_obstacles.h"
#include "stalker_movement_manager_space.h"
#include "ai_space.h"
#include "ai/stalker/ai_stalker.h"
#include "restricted_object_obstacle.h"
#include "level_path_manager.h"
#include "ai_object_location.h"
#include "detail_path_manager.h"
#include "stalker_animation_manager.h"
#include "doors_actor.h"
#include "doors_manager.h"
#include "level_path_builder.h"
#include "Level.h"
#include "PHMovementControl.h"
#include "CharacterPhysicsSupport.h"
#include "stalker_movement_manager_smart_cover.h"
#include "../xrPhysics/PHCharacterAvoidance.h"

#ifndef MASTER_GOLD
#	include "ai_debug.h"
#endif // MASTER_GOLD

static const u32 fail_check_time	= 1000;
static constexpr u32 ObstacleRetryDelay = 1000;

stalker_movement_manager_obstacles::stalker_movement_manager_obstacles	(CAI_Stalker *object) :
	inherited						(object),
	m_last_dest_vertex_id			(u32(-1)),
	m_last_fail_time				(0),
	m_failed_to_build_path			(false)
{
	m_doors_actor					= new doors::actor(*object);
	m_static_obstacles.construct	(this, m_failed_to_build_path);
	m_dynamic_obstacles.construct	(this, m_failed_to_build_path);
}

stalker_movement_manager_obstacles::~stalker_movement_manager_obstacles	()
{
	xr_delete						(m_doors_actor);
}

void stalker_movement_manager_obstacles::Load	( const char* section )
{
	inherited::Load					( section );

	level_path_builder().use_delay_after_fail	( false );
}

CRestrictedObject *stalker_movement_manager_obstacles::create_restricted_object	()
{
	m_restricted_object				= 
		new CRestrictedObjectObstacle(
			&object(),
			m_static_obstacles.active_query(),
			m_dynamic_obstacles.active_query()
		);

	return							(m_restricted_object);
}

void stalker_movement_manager_obstacles::rebuild_path				()
{
	level_path().invalidate_failed_info();
	level_path().make_inactual		();
	
	// building level path
	set_build_path_at_once			();
	update_path						();
	
	// building detail path
	set_build_path_at_once			();
	update_path						();
}

bool stalker_movement_manager_obstacles::PrepareLevelPathRetry()
{
	if (BuildingDetour ||
		(m_static_obstacles.active_query().area().empty() && m_dynamic_obstacles.active_query().area().empty()))
	{
		return false;
	}

	// An occupied passage can disconnect the route in the obstacle mask. Preserve
	// level restrictions and let local avoidance handle the passage on approach.
	ObstacleFallbackDestination = level_path_builder().dest_vertex_id();
	ObstacleFallbackTime = Device.dwTimeGlobal;
	m_static_obstacles.clear();
	m_dynamic_obstacles.clear();
	level_path().invalidate_failed_info();
	return true;
}

bool stalker_movement_manager_obstacles::apply_border				(const obstacles_query &query)
{
	u32								start_vertex_id = object().ai_location().level_vertex_id();
	// Game paths supply their local goal directly to the builder.
	const u32 dest_vertex_id = level_path_builder().dest_vertex_id();
	ILevelGraph						&graph = ai().level_graph();

	restricted_object().CRestrictedObject::add_border(start_vertex_id,dest_vertex_id);

	AREA::const_iterator			B = query.area().begin(), I = B;
	AREA::const_iterator			E = query.area().end();
	for ( ; I != E; ++I) {
		if ((*I == dest_vertex_id))
			continue;

		if (*I == start_vertex_id)
			continue;
		
		graph.set_mask_no_check		(*I);
	}

	return							(true);
}

void stalker_movement_manager_obstacles::remove_border				(const obstacles_query &query)
{
	restricted_object().CRestrictedObject::remove_border();
	ILevelGraph						&graph = ai().level_graph();
	AREA::const_iterator			I = query.area().begin();
	AREA::const_iterator			E = query.area().end();
	for ( ; I != E; ++I)
		graph.clear_mask_no_check	(*I);
}

bool stalker_movement_manager_obstacles::can_build_restricted_path	(const obstacles_query &query)
{
	if (!apply_border(query)) {
		VERIFY						(!restricted_object().applied());
		return						(false);
	}


	const u32 Limit = CRestrictedObjectObstacle::ObstacleSearchLimit;
	m_failed_to_build_path = !ai().level_graph().Search(object().ai_location().level_vertex_id(), level_path_builder().dest_vertex_id(),
		m_temp_path, type_max(float), Limit, Limit);


	remove_border					(query);

	VERIFY							(!restricted_object().applied());

	return							(!m_failed_to_build_path);
}

void stalker_movement_manager_obstacles::move_along_path_impl				(CPHMovementControl *movement_control, Fvector &dest_position, float time_delta)
{
#ifndef MASTER_GOLD
	if (psAI_Flags.test(aiObstaclesAvoidingStatic))
#endif // MASTER_GOLD
	{
		m_dynamic_obstacles.update		();
		if (!m_dynamic_obstacles.movement_enabled()) {
			ProgressCheckTime = 0;
			float						desirable_speed = old_desirable_speed();
			set_desirable_speed			(0.f);

			inherited::move_along_path	(movement_control, dest_position, time_delta);

			set_desirable_speed			(desirable_speed);
			return;
		}
	}

	m_static_obstacles.update		();

	// Rebuilding for the same obstacles on consecutive frames repeats the
	// failed masked search even though the fallback route is still usable.
	const bool WaitingToRetryObstacles = ObstacleFallbackDestination == level_path_builder().dest_vertex_id() &&
		Device.dwTimeGlobal - ObstacleFallbackTime < ObstacleRetryDelay &&
		level_path().actual() && detail().actual();
	if (!WaitingToRetryObstacles && (
#ifndef MASTER_GOLD
		(!psAI_Flags.test(aiObstaclesAvoidingStatic) &&
			m_dynamic_obstacles.need_path_to_rebuild()
		) ||
#endif // MASTER_GOLD
		m_static_obstacles.need_path_to_rebuild()))
	{
		if (!g_AsyncLevelPaths)
		{
			rebuild_path();
		}
		else if (!wait_for_distributed_computation() && !level_path_builder().HasAsyncSearch())
		{
			level_path().invalidate_failed_info();
			level_path().make_inactual();
			detail().make_inactual();
			update_path();
		}
	}

	if (!wait_for_distributed_computation() && move_along_path())
	{
		RecoverBlockedPath(*movement_control);
	}

	inherited::move_along_path		(movement_control, dest_position, time_delta);
}

void stalker_movement_manager_obstacles::move_along_path					(CPHMovementControl *movement_control, Fvector &dest_position, float time_delta)
{
	VERIFY							( m_doors_actor );

	if ( !ai().doors().actualize_doors_state(*m_doors_actor,old_desirable_speed()) ) {
		ProgressCheckTime = 0;
//		Msg							( "%6d stalker %s waits for the some door to be open/closed", Device.dwTimeGlobal, object().cName().c_str() );
		float						desirable_speed = old_desirable_speed();
		set_desirable_speed			(0.f);

		inherited::move_along_path	(movement_control, dest_position, time_delta);

		set_desirable_speed			(desirable_speed);
		return;
	}

//	Msg								( "%6d stalker %s is going", Device.dwTimeGlobal, object().cName().c_str() );

#ifndef MASTER_GOLD
	if (!psAI_Flags.test(aiObstaclesAvoiding)) {
		ProgressCheckTime = 0;
		inherited::move_along_path	( movement_control, dest_position, time_delta);
		return;
	}
#endif // MASTER_GOLD

	if (Device.dwTimeGlobal < (m_last_fail_time + fail_check_time)) {
		ProgressCheckTime = 0;
		inherited::move_along_path	( movement_control, dest_position, time_delta);
		return;
	}

	if (!move_along_path()) {
		ProgressCheckTime = 0;
		inherited::move_along_path	( movement_control, dest_position, time_delta);
		return;
	}

	move_along_path_impl			( movement_control, dest_position, time_delta);
}

float stalker_movement_manager_obstacles::LimitTravelSpeed(CPHMovementControl& Control, const Fvector& Direction, float Speed) const
{
#ifndef MASTER_GOLD
	if (!psAI_Flags.test(aiObstaclesAvoiding))
	{
		return Speed;
	}
#endif
	// Use the physics neighbours to match pace before contact. Moving stalkers
	// must not become stationary obstacles in the level graph.
	constexpr float FollowTime = 0.5f;
	constexpr float Clearance = 0.2f;
	constexpr float MinAlignment = 0.8f;
	Fvector Forward = Direction;
	Forward.y = 0.f;
	Forward.normalize_safe();
	for (const auto& Spatial : m_nearest_objects)
	{
		auto* Candidate = Spatial ? Spatial->dcast_CObject() : nullptr;
		auto* Other = Candidate ? Candidate->cast_stalker() : nullptr;
		if (!Other || Other == &object() || Other->getDestroy() || !Other->g_Alive() || Other->animation_movement_controlled())
		{
			continue;
		}

		const Fvector Offset = Fvector().sub(Other->Position(), object().Position());
		const float Ahead = Offset.dotproduct(Forward);
		if (Ahead <= 0.f || std::abs(Offset.y) > 1.f)
		{
			continue;
		}

		const auto& Leader = Other->movement();
		Fvector Heading;
		if (!Leader.enabled() || Leader.path_completed() || !Leader.detail().try_get_direction(Heading))
		{
			continue;
		}
		Heading.y = 0.f;
		Heading.normalize_safe();
		const float Alignment = Heading.dotproduct(Forward);
		if (Alignment < MinAlignment || Heading.dotproduct(Offset) <= 0.f)
		{
			continue;
		}

		auto* Support = Other->character_physics_support();
		auto* Physics = Support ? Support->movement() : nullptr;
		if (!Physics)
		{
			continue;
		}

		const float LeaderSpeed = Leader.speed(Physics);
		if (LeaderSpeed < EPS_L)
		{
			continue;
		}

		const float Width = Control.FootRadius() + Physics->FootRadius();
		const float Lateral = std::abs(Forward.x * Offset.z - Forward.z * Offset.x);
		if (Lateral >= Width)
		{
			continue;
		}

		const float Gap = Ahead - _sqrt(_sqr(Width) - _sqr(Lateral)) - Clearance;
		const float Pace = LeaderSpeed * Alignment;
		Speed = std::min(Speed, std::max(Pace * 0.5f, Pace + Gap / FollowTime));
	}
	return Speed;
}

bool stalker_movement_manager_obstacles::TryBuildDetour(const CAI_Stalker& Blocker)
{
	auto& DynamicQuery = m_dynamic_obstacles.active_query();
	obstacles_query DetourQuery;
	DetourQuery.copy(DynamicQuery);
	DetourQuery.add(&Blocker);
	DetourQuery.merge(m_static_obstacles.active_query());

	const bool FailedBefore = m_failed_to_build_path;
	const bool HasDetour = can_build_restricted_path(DetourQuery);
	m_failed_to_build_path = FailedBefore;
	if (!HasDetour)
	{
		return false;
	}

	// Keep this moving NPC in the obstacle mask only for the synchronous rebuild.
	{
		DetourQuery.swap(DynamicQuery);
		BuildingDetour = true;
		const xr_scope_exit RestoreQuery([&]
		{
			BuildingDetour = false;
			DetourQuery.swap(DynamicQuery);
		});
		rebuild_path();
	}
	if (!level_path().failed() && !detail().failed() && detail().actual())
	{
		return true;
	}

	rebuild_path();
	return false;
}

void stalker_movement_manager_obstacles::RecoverBlockedPath(CPHMovementControl& MovementControl)
{
	constexpr u32 StallDuration = 750;
	constexpr u32 PassageCooldown = 1750;
	constexpr float MinProgress = 0.2f;
	const u32 Now = Device.dwTimeGlobal;
	const Fvector& Position = object().Position();
	if (!ProgressCheckTime || Position.distance_to_xz_sqr(ProgressPosition) >= _sqr(MinProgress))
	{
		ProgressPosition = Position;
		ProgressCheckTime = Now;
		LastDetourBlockerId = u16(-1);
		return;
	}

	if (Now - ProgressCheckTime < StallDuration)
	{
		return;
	}
	ProgressCheckTime = Now;

	const u16 BlockerId = RecentAICharacterContact(MovementControl.character());
	auto* Candidate = BlockerId != u16(-1) ? Level().Objects.net_Find(BlockerId) : nullptr;
	auto* Blocker = Candidate ? Candidate->cast_stalker() : nullptr;
	if (!Blocker || Blocker == &object() || Blocker->getDestroy() || !Blocker->g_Alive())
	{
		return;
	}

	// Contacts behind the stalker do not obstruct its current route.
	const Fvector Direction = Fvector().sub(path_position(0.5f), Position);
	const Fvector Offset = Fvector().sub(Blocker->Position(), Position);
	if (Direction.x * Offset.x + Direction.z * Offset.z <= 0.f)
	{
		return;
	}

	if (LastDetourBlockerId != BlockerId && !level_path_builder().HasAsyncSearch())
	{
		LastDetourBlockerId = BlockerId;
		if (TryBuildDetour(*Blocker))
		{
			return;
		}
	}

	if (!LastPassageTime || Now - LastPassageTime >= PassageCooldown)
	{
		AllowAICharacterPassage(MovementControl.character(), BlockerId);
		LastPassageTime = Now;
	}
}

const float &stalker_movement_manager_obstacles::prediction_speed	() const
{
	return		(object().animation().target_speed());
}

void stalker_movement_manager_obstacles::remove_links				(CObject *object)
{
	inherited::remove_links			(object);
	m_static_obstacles.remove_links	(object);
	m_dynamic_obstacles.remove_links(object);
}

static float get_distance											(
		Fvector const& a_first,
		Fvector const& a_second,
		Fvector const& b_first,
		Fvector const& b_second,
		float const safe_distance
	)
{
	Fvector2					intersection;
	switch (
			ai().level_graph().intersect(
					a_first.x,  a_first.z,
					a_second.x, a_second.z,
					b_first.x,  b_first.z,
					b_second.x, b_second.z,
					&intersection.x, &intersection.y
			)
		)
	{
		case LevelGraph::eLineIntersectionEqual :
			return						0.f;

		case LevelGraph::eLineIntersectionCollinear : {
			Fvector2 const as_af		= Fvector2().sub( Fvector2().set(a_second.x, a_second.z), Fvector2().set(a_first.x, a_first.z) );
			Fvector2 const bf_af		= Fvector2().sub( Fvector2().set(b_first.x, b_first.z), Fvector2().set(a_first.x, a_first.z) );
			float const as_af_magnitude	= as_af.magnitude();
			float const bf_af_magnitude	= bf_af.magnitude();
			Fvector2 const as_af_dir	= Fvector2( as_af ).div( as_af_magnitude );
			float const signed_distance	= as_af_dir.dotproduct(bf_af);
			float const distance		= _sqrt( _sqr(bf_af_magnitude) + _sqr(signed_distance) );
			if ( distance >= safe_distance )
				return					-1.f;

			return						0.f;
		}

		case LevelGraph::eLineIntersectionIntersect :
		{
			const Fvector2 PathOffset{intersection.x - a_first.x, intersection.y - a_first.z};
			const Fvector2 PathDirection{a_second.x - a_first.x, a_second.z - a_first.z};
			const Fvector2 DoorOffset{intersection.x - b_first.x, intersection.y - b_first.z};
			const Fvector2 DoorDirection{b_second.x - b_first.x, b_second.z - b_first.z};
			const float PathProgress = std::clamp(PathOffset.dot(PathDirection) / PathDirection.square_magnitude(), 0.f, 1.f);
			const float DoorProgress = std::clamp(DoorOffset.dot(DoorDirection) / DoorDirection.square_magnitude(), 0.f, 1.f);
			const float PathHeight = std::lerp(a_first.y, a_second.y, PathProgress);
			const float DoorHeight = std::lerp(b_first.y, b_second.y, DoorProgress);
			if (std::abs(PathHeight - DoorHeight) > 1.f)
			{
				return -1.f;
			}
			return PathOffset.magnitude();
		}

		default :						NODEFAULT;
	}

#ifdef DEBUG
	return								-1.f;
#endif // #ifdef DEBUG
}

float stalker_movement_manager_obstacles::is_going_through			( Fmatrix const& matrix, Fvector const& vector, float const max_distance ) const
{
	if (!actual())
		return							-1.f;

	if (path().empty())
		return							-1.f;

	if (detail().curr_travel_point_index() >= detail().path().size() - 1)
		return							-1.f;

	Fvector start_position				= matrix.c;
	Fvector stop_position;
	matrix.transform_tiny				( stop_position, vector );

	float current_distance				= 0.f;
	float min_distance					= flt_max;
	typedef xr_vector<STravelPathPoint>	detail_path_type;
	detail_path_type::const_iterator	i = detail().path().begin() + detail().curr_travel_point_index() + 1;
	detail_path_type::const_iterator	e = detail().path().end();
	for ( ; i != e; ++i) {
		float const distance			= get_distance((*(i - 1)).position,(*i).position,start_position,stop_position, .35f);
		min_distance					= distance > -1.f ? std::min( min_distance, distance ) : min_distance;

		current_distance				+= (*(i - 1)).position.distance_to((*i).position);
		if ( current_distance > max_distance )
			return						min_distance == flt_max ? -1.f : min_distance;
	}

	return								min_distance == flt_max ? -1.f : min_distance;
}

void stalker_movement_manager_obstacles::on_death	( )
{
	VERIFY								( m_doors_actor );
	xr_delete							( m_doors_actor );
}

