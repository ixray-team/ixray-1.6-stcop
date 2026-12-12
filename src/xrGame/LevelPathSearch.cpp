#include "StdAfx.h"
#include "LevelPathSearch.h"
#include "level_graph.h"
#include "../xrCore/Platform/FloatingPointMode.h"

int g_AsyncLevelPaths = 1;

CLevelPathSearch::CLevelPathSearch(const ILevelGraph& Graph)
	: Graph(Graph), Worker([this](std::stop_token Stop) { Run(Stop); })
{
	Device.seqFrameMT.Add(this);
}

CLevelPathSearch::~CLevelPathSearch()
{
	Device.seqFrameMT.Remove(this);
	Worker.request_stop();
	Available.release();
	Worker.join();
}

bool CLevelPathSearch::CanSubmit() const
{
	const u32 Write = WriteIndex.load(std::memory_order_relaxed);
	return Write - ReadIndex.load(std::memory_order_acquire) < QueueCapacity;
}

bool CLevelPathSearch::Submit(const xr_shared_ptr<Request>& Search)
{
	if (!CanSubmit())
	{
		return false;
	}

	const u32 Write = WriteIndex.load(std::memory_order_relaxed);
	Completions.emplace_back(Search);
	Search->Submitted.Start();
	Queue[Write % QueueCapacity] = Search;
	WriteIndex.store(Write + 1, std::memory_order_release);
	Available.release();
	return true;
}

void CLevelPathSearch::OnFrame()
{
	// Distant NPCs can go several hundred milliseconds between updates.
	for (size_t Index = Completions.size(); Index != 0;)
	{
		--Index;
		const auto Search = Completions[Index].lock();
		const auto OnReady = Search ? Search->OnReady : xr_delegate<bool()>{};
		if (OnReady && !Search->Ready.load(std::memory_order_acquire))
		{
			continue;
		}

		// A callback may submit a retry. Remove this entry before invoking it.
		if (Index + 1 != Completions.size())
		{
			Completions[Index] = std::move(Completions.back());
		}
		Completions.pop_back();
		if (OnReady)
		{
			OnReady();
		}
	}
}

void CLevelPathSearch::Run(std::stop_token Stop)
{
	Platform::SetThreadName("X-Ray Level Paths");
	const Platform::ScopedEngineFloatingPointMode FloatingPointMode;
	PROF_START_THREAD("X-Ray Level Paths");

	for (;;)
	{
		Available.acquire();
		if (Stop.stop_requested())
		{
			break;
		}

		const u32 Read = ReadIndex.load(std::memory_order_relaxed);
		// A semaphore permit publishes a slot before the consumer reads it.
		auto Queued = std::move(Queue[Read % QueueCapacity]);
		ReadIndex.store(Read + 1, std::memory_order_release);
		auto Search = Queued.lock();
		if (!Search)
		{
			continue;
		}

		Search->QueueMilliseconds = Search->Submitted.GetElapsed_ms_f();
		CTimer Timer;
		Timer.Start();
		Search->Found = Graph.SearchWithMask(Search->StartVertex, Search->DestinationVertex, Search->Path,
			Search->MaxRange, Search->MaxIterations, Search->MaxVisitedNodes, Search->AccessMask);
		Search->SearchMilliseconds = Timer.GetElapsed_ms_f();
		Search->Ready.store(true, std::memory_order_release);
	}

	PROF_STOP_THREAD();
}

