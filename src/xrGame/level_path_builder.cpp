#include "StdAfx.h"
#include "level_path_builder.h"
#include "ai_object_location.h"
#include "Creature.h"
#include "detail_path_manager.h"
#include "game_path_manager.h"
#include "level_path_manager.h"
#include "patrol_path_manager.h"

CLevelPathBuilder::CLevelPathBuilder(CMovementManager* Object) : CDetailPathBuilder(Object)
{
}

CLevelPathBuilder::~CLevelPathBuilder()
{
	CancelSearch();
}

void CLevelPathBuilder::setup(const u32& Start, const u32& Destination, bool Extrapolate, const Fvector* PrecisePosition)
{
	VERIFY(ai().level_graph().valid_vertex_id(Start));
	VERIFY(ai().level_graph().valid_vertex_id(Destination));
	StartVertex = Start;
	DestinationVertex = Destination;
	ExtrapolatePath = Extrapolate;
	HasPreciseDestination = PrecisePosition != nullptr;
	if (HasPreciseDestination)
	{
		PreciseDestination = *PrecisePosition;
	}
}

void CLevelPathBuilder::register_to_process()
{
	if (Device.dwTimeGlobal < LastFailureTime + RetryDelay)
	{
		return;
	}

	if (g_AsyncLevelPaths && StartVertex != DestinationVertex && !HasCachedFailure())
	{
		RequestedPathType = m_object->path_type();
		RequestedGameDestination = m_object->game_dest_vertex_id();
		RequestedGraph = ai().get_level_graph();
		if (IsRequestCurrent())
		{
			AsyncPending = true;
			RetriedWithoutObstacles = false;
			TrySubmitSearch();
		}
		else
		{
			m_object->m_path_actuality = false;
		}
		return;
	}

	m_object->m_wait_for_distributed_computation = true;
	Device.seqParallel.push_back(xr_make_delegate(this, &CLevelPathBuilder::Process));
}

bool CLevelPathBuilder::HasCachedFailure() const
{
	const auto& Path = m_object->level_path();
	return Path.m_failed_start_vertex_id == StartVertex && Path.m_failed_dest_vertex_id == DestinationVertex;
}

void CLevelPathBuilder::Process()
{
	PROF_EVENT("CLevelPathBuilder::Process");
	m_object->build_level_path();
}

void CLevelPathBuilder::TrySubmitSearch()
{
	auto& Service = ai().GetLevelPathSearch();
	if (!Service.CanSubmit())
	{
		return;
	}

	StartVertex = m_object->object().ai_location().level_vertex_id();
	auto& Path = m_object->level_path();
	const auto& Limits = *Path.evaluator();
	auto Request = xr_make_shared<CLevelPathSearch::Request>();
	Request->StartVertex = StartVertex;
	Request->DestinationVertex = DestinationVertex;
	Request->MaxRange = Limits.max_range;
	Request->MaxVisitedNodes = Limits.max_visited_node_count;
	Request->OnReady = xr_make_delegate(this, &CLevelPathBuilder::PollSearch);
	// Capture the same restrictions used by the synchronous search on the simulation thread.
	{
		Path.before_search(StartVertex, DestinationVertex);
		const xr_scope_exit RestoreBorder([&Path] { Path.after_search(); });
		Request->MaxIterations = m_object->restrictions().LevelPathIterationLimit(Limits.max_iteration_count);
		Request->AccessMask = RequestedGraph->SnapshotAccessMask();
	}
	if (Service.Submit(Request))
	{
		Search = std::move(Request);
	}
}

void CLevelPathBuilder::CancelSearch()
{
	if (Search)
	{
		Search->OnReady.clear();
		Search.reset();
	}
	AsyncPending = false;
}

bool CLevelPathBuilder::IsRequestCurrent() const
{
	if (m_object->object().getDestroy() || !m_object->enabled() || m_object->m_build_at_once ||
		m_object->m_path_state != CMovementManager::ePathStateBuildLevelPath ||
		m_object->path_type() != RequestedPathType || ai().get_level_graph() != RequestedGraph || !RequestedGraph ||
		!RequestedGraph->valid_vertex_id(m_object->object().ai_location().level_vertex_id()) ||
		!RequestedGraph->valid_vertex_id(DestinationVertex) ||
		!m_object->restrictions().actual())
	{
		return false;
	}

	switch (RequestedPathType)
	{
	case MovementManager::ePathTypeGamePath:
		return m_object->game_dest_vertex_id() == RequestedGameDestination && m_object->game_path().actual();
	case MovementManager::ePathTypePatrolPath:
		return m_object->level_dest_vertex_id() == DestinationVertex && m_object->patrol().actual();
	case MovementManager::ePathTypeLevelPath:
		return m_object->level_dest_vertex_id() == DestinationVertex && m_object->extrapolate_path() == ExtrapolatePath;
	default:
		return false;
	}
}

bool CLevelPathBuilder::CanFollowPreviousPath() const
{
	return m_object->detail().actual() && IsRequestCurrent();
}

bool CLevelPathBuilder::PollSearch()
{
	if (!AsyncPending)
	{
		return false;
	}

	if (IsRequestCurrent())
	{
		if (!Search)
		{
			TrySubmitSearch();
			return true;
		}
		// Skip another route build while the current request is running. Movement uses its own path check.
		if (!Search->Ready.load(std::memory_order_acquire))
		{
			return true;
		}

		const u32 CurrentVertex = m_object->object().ai_location().level_vertex_id();
		if (CurrentVertex == Search->StartVertex)
		{
			ApplyResult(std::move(Search));
			return true;
		}
		if (Search->Found)
		{
			const auto Current = std::find(Search->Path.begin(), Search->Path.end(), CurrentVertex);
			if (Current != Search->Path.end())
			{
				Search->Path.erase(Search->Path.begin(), Current);
				ApplyResult(std::move(Search));
				return true;
			}
		}
	}

	// A new destination, restriction, or starting vertex needs a fresh request.
	CancelSearch();
	m_object->m_path_actuality = false;
	return false;
}

void CLevelPathBuilder::ApplyResult(xr_shared_ptr<CLevelPathSearch::Request> Completed)
{
	auto& Result = *Completed;
	Result.OnReady.clear();
	auto& Path = m_object->level_path();
	Path.m_failed = !Result.Found;
	Path.m_actuality = Result.Found;
	Path.m_current_index = u32(-1);
	Path.m_intermediate_index = u32(-1);
	Path.m_path = std::move(Result.Path);
	if (!Result.Found)
	{
		Path.m_failed_start_vertex_id = Result.StartVertex;
		Path.m_failed_dest_vertex_id = Result.DestinationVertex;
	}

	if (g_LogStalkerBehavior.load(std::memory_order_relaxed))
	{
		Msg("[ai_path] async npc=%s frame=%u start=%u dest=%u result=%s queue_ms=%.3f search_ms=%.3f latency_ms=%.3f iteration_limit=%u",
			*m_object->object().cName(), Device.dwFrame, Result.StartVertex, Result.DestinationVertex,
			Result.Found ? "ok" : "failed", Result.QueueMilliseconds, Result.SearchMilliseconds, Result.Submitted.GetElapsed_ms_f(), Result.MaxIterations);
	}

	if (Path.failed() && !RetriedWithoutObstacles && m_object->PrepareLevelPathRetry())
	{
		RetriedWithoutObstacles = true;
		TrySubmitSearch();
		return;
	}

	AsyncPending = false;
	FinishPath();
}

void CLevelPathBuilder::process_impl()
{
	m_object->level_path().build_path(StartVertex, DestinationVertex);
	if (m_object->level_path().failed() && m_object->PrepareLevelPathRetry())
	{
		m_object->level_path().build_path(StartVertex, DestinationVertex);
	}
	FinishPath();
}

void CLevelPathBuilder::FinishPath()
{
	m_object->m_wait_for_distributed_computation = false;

	if (m_object->level_path().failed())
	{
		if (UseDelayAfterFailure)
		{
			LastFailureTime = Device.dwTimeGlobal;
		}
		m_object->m_path_state = CMovementManager::ePathStateBuildLevelPath;
		return;
	}

	m_object->level_path().select_intermediate_vertex();
	m_object->m_path_state = CMovementManager::ePathStateBuildDetailPath;

	m_object->detail().set_state_patrol_path(ExtrapolatePath);
	m_object->detail().set_start_position(m_object->object().Position());
	m_object->detail().set_start_direction(Fvector().setHP(-m_object->m_body.current.yaw, 0));

	if (HasPreciseDestination)
	{
		m_object->detail().set_dest_position(PreciseDestination);
	}

	CDetailPathBuilder::setup(m_object->level_path().path(), m_object->level_path().intermediate_index());
	CDetailPathBuilder::process_impl(false);
}

void CLevelPathBuilder::remove()
{
	CancelSearch();
	m_object->m_wait_for_distributed_computation = false;
	Device.remove_from_seq_parallel(xr_make_delegate(this, &CLevelPathBuilder::Process));
}

