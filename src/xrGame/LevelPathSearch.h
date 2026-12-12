#pragma once

#include <array>
#include <semaphore>
#include <thread>

class ILevelGraph;

class CLevelPathSearch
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
	};

	explicit CLevelPathSearch(const ILevelGraph& Graph);
	~CLevelPathSearch();

	// Requests and their owners are managed by the simulation.
	bool CanSubmit() const;
	bool Submit(const xr_shared_ptr<Request>& Search);

private:
	static constexpr u32 QueueCapacity = 64;

	void Run(std::stop_token Stop);

	const ILevelGraph& Graph;
	// The simulation publishes requests and the worker is the only consumer.
	std::array<xr_weak_ptr<Request>, QueueCapacity> Queue;
	xr_atomic_u32 ReadIndex{0};
	xr_atomic_u32 WriteIndex{0};
	std::counting_semaphore<> Available{0};
	std::jthread Worker;
};

extern int g_AsyncLevelPaths;

