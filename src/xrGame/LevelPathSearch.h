#pragma once

#include "../xrEngine/pure.h"
#include <array>
#include <semaphore>
#include <thread>

class ILevelGraph;

class CLevelPathSearch : public pureFrame
{
public:
	struct Request
	{
		u32 StartVertex;
		u32 DestinationVertex;
		float MaxRange;
		u32 MaxIterations;
		u32 MaxVisitedNodes;
		xr_vector<bool> AccessMask;
		xr_vector<u32> Path;
		CTimer Submitted;
		float QueueMilliseconds = 0.f;
		float SearchMilliseconds = 0.f;
		bool Found = false;
		xr_atomic_bool Ready{false};
		// Only the simulation reads or clears the callback.
		xr_delegate<bool()> OnReady;
	};

	explicit CLevelPathSearch(const ILevelGraph& Graph);
	virtual ~CLevelPathSearch();

	// Requests and their owners are managed by the simulation.
	bool CanSubmit() const;
	bool Submit(const xr_shared_ptr<Request>& Search);

private:
	static constexpr u32 QueueCapacity = 64;

	void OnFrame() override;
	void Run(std::stop_token Stop);

	const ILevelGraph& Graph;
	xr_vector<xr_weak_ptr<Request>> Completions;
	// The simulation publishes requests and the worker is the only consumer.
	std::array<xr_weak_ptr<Request>, QueueCapacity> Queue;
	xr_atomic_u32 ReadIndex{0};
	xr_atomic_u32 WriteIndex{0};
	std::counting_semaphore<> Available{0};
	std::jthread Worker;
};

extern int g_AsyncLevelPaths;

