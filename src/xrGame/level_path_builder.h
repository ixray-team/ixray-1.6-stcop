////////////////////////////////////////////////////////////////////////////
//	Module 		: level_path_builder.h
//  Modified 	: 21.02.2005
//  Modified 	: 21.02.2005
//	Author		: Dmitriy Iassenev
//	Description : Level path builder
////////////////////////////////////////////////////////////////////////////

#pragma once

#include "movement_manager.h"
#include "level_path_manager.h"
#include "detail_path_builder.h"
#include "LevelPathSearch.h"

class CLevelPathBuilder : public CDetailPathBuilder
{
public:
	explicit CLevelPathBuilder(CMovementManager* Object);
	~CLevelPathBuilder();

	const u32& dest_vertex_id() const { return DestinationVertex; }
	void use_delay_after_fail(bool Value) { UseDelayAfterFailure = Value; }
	void setup(const u32& Start, const u32& Destination, bool Extrapolate, const Fvector* PrecisePosition);
	void register_to_process();
	void process_impl();
	void remove();

	bool HasAsyncSearch() const { return AsyncPending; }
	bool CanFollowPreviousPath() const;
	bool PollSearch();

private:
	static constexpr u32 RetryDelay = 2000;

	void Process();
	void TrySubmitSearch();
	void CancelSearch();
	bool IsRequestCurrent() const;
	bool HasCachedFailure() const;
	void ApplyResult(xr_shared_ptr<CLevelPathSearch::Request> Result);
	void FinishPath();

	u32 StartVertex = 0;
	u32 DestinationVertex = 0;
	u32 LastFailureTime = 0;
	Fvector PreciseDestination{};
	bool HasPreciseDestination = false;
	bool ExtrapolatePath = false;
	bool UseDelayAfterFailure = true;

	bool AsyncPending = false;
	bool RetriedWithoutObstacles = false;
	CMovementManager::EPathType RequestedPathType{};
	u32 RequestedGameDestination = 0;
	const ILevelGraph* RequestedGraph = nullptr;
	xr_shared_ptr<CLevelPathSearch::Request> Search;
};

