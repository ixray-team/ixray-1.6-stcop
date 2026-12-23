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

namespace DoorPath
{
static Dvector2 HorizontalOffset(const Fvector& From, const Fvector& To)
{
	return {static_cast<double>(To.x) - From.x, static_cast<double>(To.z) - From.z};
}

static double CrossXZ(const Dvector2& A, const Dvector2& B)
{
	return A.x * B.y - A.y * B.x;
}

// Clip the path parameter to the part where the interpolated value lies in [Min, Max].
static bool ClipInterval(double Start, double End, double Min, double Max, double& Enter, double& Leave)
{
	if (Start == End)
	{
		return Start >= Min && Start <= Max;
	}

	const double AtMin = (Min - Start) / (End - Start);
	const double AtMax = (Max - Start) / (End - Start);
	Enter = std::max(Enter, std::min(AtMin, AtMax));
	Leave = std::min(Leave, std::max(AtMin, AtMax));
	return Enter <= Leave;
}

// The caller has already established that the path meets the infinite line through the door.
static float CrossingDistance(const Fvector& PathStart, const Fvector& PathEnd, const Fvector& DoorStart,
	const Dvector2& DoorDirection, double DoorRise, double StartSide, double EndSide)
{
	constexpr double HeightTolerance = 1.0;
	const Dvector2 ToDoor = HorizontalOffset(PathStart, DoorStart);
	double PathProgress = 0.0;

	if (StartSide != EndSide)
	{
		const double Determinant = StartSide - EndSide;
		const double AlongDoor = CrossXZ(ToDoor, HorizontalOffset(PathStart, PathEnd));
		if (AlongDoor < std::min(0.0, Determinant) || AlongDoor > std::max(0.0, Determinant))
		{
			return -1.f;
		}

		PathProgress = StartSide / Determinant;
		const double DoorProgress = AlongDoor / Determinant;
		const double PathRise = static_cast<double>(PathEnd.y) - PathStart.y;
		const double HeightGap = (static_cast<double>(PathStart.y) - DoorStart.y) + PathProgress * PathRise - DoorProgress * DoorRise;
		if (std::abs(HeightGap) > HeightTolerance)
		{
			return -1.f;
		}
	}
	else
	{
		// Collinear: find the first point shared by both segments at a reachable height.
		const double DoorLengthSquared = DoorDirection.square_magnitude();
		const double StartOnDoor = -ToDoor.dot(DoorDirection) / DoorLengthSquared;
		const double EndOnDoor = HorizontalOffset(DoorStart, PathEnd).dot(DoorDirection) / DoorLengthSquared;
		double Leave = 1.0;
		if (!ClipInterval(StartOnDoor, EndOnDoor, 0.0, 1.0, PathProgress, Leave))
		{
			return -1.f;
		}

		const double StartHeight = static_cast<double>(PathStart.y) - DoorStart.y - StartOnDoor * DoorRise;
		const double EndHeight = static_cast<double>(PathEnd.y) - DoorStart.y - EndOnDoor * DoorRise;
		if (!ClipInterval(StartHeight, EndHeight, -HeightTolerance, HeightTolerance, PathProgress, Leave))
		{
			return -1.f;
		}
	}

	return static_cast<float>(PathProgress) * PathStart.distance_to_xz(PathEnd);
}
}

float stalker_movement_manager_obstacles::is_going_through(const Fmatrix& Matrix, const Fvector& Vector, const float MaxDistance) const
{
	if (!actual())
	{
		return -1.f;
	}

	const auto& TravelPath = detail().path();
	if (TravelPath.size() < 2)
	{
		return -1.f;
	}
	const size_t First = detail().curr_travel_point_index();
	if (First >= TravelPath.size() - 1)
	{
		return -1.f;
	}

	const Fvector& DoorStart = Matrix.c;
	Fvector DoorEnd;
	Matrix.transform_tiny(DoorEnd, Vector);
	const Dvector2 DoorDirection = DoorPath::HorizontalOffset(DoorStart, DoorEnd);
	if (DoorDirection.x == 0.0 && DoorDirection.y == 0.0)
	{
		return -1.f;
	}
	const double DoorRise = static_cast<double>(DoorEnd.y) - DoorStart.y;
	const auto DoorSide = [&](const Fvector& Point)
	{
		return DoorPath::CrossXZ(DoorDirection, DoorPath::HorizontalOffset(DoorStart, Point));
	};

	float CurrentDistance = 0.f;
	float MinDistance = flt_max;
	// Adjacent segments share a vertex, so classify each path point only once.
	double StartSide = DoorSide(TravelPath[First].position);
	for (size_t Index = First + 1; Index < TravelPath.size(); ++Index)
	{
		const Fvector& PathStart = TravelPath[Index - 1].position;
		const Fvector& PathEnd = TravelPath[Index].position;
		const double EndSide = DoorSide(PathEnd);
		if (StartSide * EndSide <= 0.0)
		{
			const float Distance = DoorPath::CrossingDistance(PathStart, PathEnd, DoorStart, DoorDirection, DoorRise, StartSide, EndSide);
			if (Distance >= 0.f)
			{
				MinDistance = std::min(MinDistance, Distance);
			}
		}
		StartSide = EndSide;

		CurrentDistance += PathStart.distance_to(PathEnd);
		if (CurrentDistance > MaxDistance)
		{
			break;
		}
	}

	return MinDistance == flt_max ? -1.f : MinDistance;
}

void stalker_movement_manager_obstacles::on_death	( )
{
	VERIFY								( m_doors_actor );
	xr_delete							( m_doors_actor );
}

