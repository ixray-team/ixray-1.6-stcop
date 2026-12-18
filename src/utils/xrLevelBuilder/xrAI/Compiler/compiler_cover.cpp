#include "StdAfx.h"
#include "compiler.h"
#include "../../UI/CompilersUI.h"
#include "compiler_cover_helper.h"
#include "compiler_embree.h"

namespace CoverBuilder
{
static u32 Sector(const Fvector& Direction)
{
	if (std::abs(Direction.x) > std::abs(Direction.z))
	{
		if (Direction.x < 0.f)
		{
			return Direction.z > 0.f ? 3 : 4;
		}
		return Direction.z > 0.f ? 0 : 7;
	}
	if (Direction.x < 0.f)
	{
		return Direction.z > 0.f ? 2 : 5;
	}
	return Direction.z > 0.f ? 1 : 6;
}

static void CalculateCover(const float (&Total)[8], const float (&Passed)[8], Cover& Result)
{
	float Value[8];
	for (u32 I = 0; I < 8; ++I)
	{
		Value[I] = Total[I] > 0.f ? Passed[I] / Total[I] : 0.f;
		clamp(Value[I], 0.f, 1.f);
	}

	Result[0] = (Value[2] + Value[3] + Value[4] + Value[5]) / 4.f;
	Result[1] = (Value[0] + Value[1] + Value[2] + Value[3]) / 4.f;
	Result[2] = (Value[6] + Value[7] + Value[0] + Value[1]) / 4.f;
	Result[3] = (Value[4] + Value[5] + Value[6] + Value[7]) / 4.f;
}

class Query
{
	xr_vector<u8> Visited;
	xr_vector<u32> Pending;
	xr_vector<u32> Neighbors;

	void FindNeighbors(u32 BaseID)
	{
		const Fvector& Origin = g_nodes[BaseID].Pos;
		Neighbors.clear();
		Pending.push_back(BaseID);
		while (!Pending.empty())
		{
			const u32 ID = Pending.back();
			Pending.pop_back();
			if (Visited[ID])
			{
				continue;
			}

			const vertex& Node = g_nodes[ID];
			if (Origin.distance_to_sqr(Node.Pos) > cover_sqr_dist)
			{
				continue;
			}

			Visited[ID] = 1;
			Neighbors.push_back(ID);
			// Reverse the pushes to preserve the recursive traversal's summation order.
			for (int I = 3; I >= 0; --I)
			{
				const u32 Link = Node.n[I];
				if (Link < Visited.size() && !Visited[Link])
				{
					Pending.push_back(Link);
				}
			}
		}
	}

public:
	Query()
		: Visited(g_nodes.size(), 0)
	{
		Pending.reserve(8192);
		Neighbors.reserve(8192);
	}

	u64 Compute(u32 BaseID)
	{
		vertex& Base = g_nodes[BaseID];
		Fvector High = Base.Pos;
		Fvector Low = Base.Pos;
		High.y += high_cover_height;
		Low.y += low_cover_height;
		float Total[8]{};
		float PassedHigh[8]{};
		float PassedLow[8]{};

		FindNeighbors(BaseID);
		Visited[BaseID] = 0;
		constexpr u32 Width = CEmbreeRayTracer::PacketSize;
		CoverRay Rays[Width];
		u32 Sectors[Width];
		float HighEnergy[Width];
		float LowEnergy[Width];
		u64 RayCount = 0;
		// The first entry is always the origin. Both heights use the same targets.
		for (size_t Next = 1; Next < Neighbors.size();)
		{
			u32 Count = 0;
			while (Count < Width && Next < Neighbors.size())
			{
				const u32 ID = Neighbors[Next++];
				Visited[ID] = 0;
				CoverRay& Ray = Rays[Count];
				Ray.Direction.sub(g_nodes[ID].Pos, Base.Pos);
				Ray.Range = Ray.Direction.magnitude();
				if (Ray.Range == 0.f)
				{
					continue;
				}
				Ray.Direction.div(Ray.Range);
				Sectors[Count++] = Sector(Ray.Direction);
			}
			if (Count == 0)
			{
				break;
			}

			CAIRayTrace.Trace(High, Rays, Count, HighEnergy);
			CAIRayTrace.Trace(Low, Rays, Count, LowEnergy);
			RayCount += 2 * Count;
			for (u32 I = 0; I < Count; ++I)
			{
				const u32 Index = Sectors[I];
				Total[Index] += 1.f;
				PassedHigh[Index] += HighEnergy[I];
				PassedLow[Index] += LowEnergy[I];
			}
		}

		CalculateCover(Total, PassedHigh, Base.high_cover);
		CalculateCover(Total, PassedLow, Base.low_cover);
		return RayCount;
	}
};

static void Smooth(size_t Workers)
{
	struct Coverage
	{
		Cover High;
		Cover Low;
	};

	// Keep the source immutable until all weighted neighbor sums are complete.
	xr_vector<Coverage> Smoothed(g_nodes.size());
	NodeScheduler Scheduler("Smoothing");
	auto SmoothNode = [&](u32 ID)
	{
		const vertex& Base = g_nodes[ID];
		Coverage& Dest = Smoothed[ID];
		for (u32 Dir = 0; Dir < 4; ++Dir)
		{
			float High = 2.f * Base.high_cover[Dir];
			float Low = 2.f * Base.low_cover[Dir];
			float Weight = 2.f;
			for (const u32 Link : Base.n)
			{
				if (Link < g_nodes.size())
				{
					High += g_nodes[Link].high_cover[Dir];
					Low += g_nodes[Link].low_cover[Dir];
					Weight += 1.f;
				}
			}
			Dest.High[Dir] = High / Weight;
			Dest.Low[Dir] = Low / Weight;
		}
	};
	auto SmoothBlock = [&](size_t)
	{
		Scheduler.Process(SmoothNode);
	};
	xr_parallel_for(size_t(0), Workers, SmoothBlock);

	for (size_t ID = 0; ID < g_nodes.size(); ++ID)
	{
		std::copy_n(Smoothed[ID].High, 4, g_nodes[ID].high_cover);
		std::copy_n(Smoothed[ID].Low, 4, g_nodes[ID].low_cover);
	}
}
} // namespace CoverBuilder

void xrCover(bool PureCovers)
{
	const size_t Requested = std::max(1, gCompilerMode.ThreadsPerWork);
	const size_t Workers = std::max<size_t>(1, std::min(Requested, xr_max_concurrency()));
	Status("Calculating %s covers with %zu workers...", PureCovers ? "pure" : "interpolated", Workers);
	CTimer Timer;
	Timer.Start();
	xr_vector<u8> CoverNodes;
	if (!PureCovers)
	{
		CoverNodes.resize(g_nodes.size());
	}

	CoverBuilder::NodeScheduler Scheduler("Tracing");
	xr_vector<u64> WorkerRays(Workers);
	auto TraceBlock = [&](size_t Worker)
	{
		CoverBuilder::Query Query;
		u64 Rays = 0;
		auto TraceNode = [&](u32 ID)
		{
			if (!PureCovers)
			{
				CoverNodes[ID] = CoverBuilder::is_cover(g_nodes[ID]);
				if (!CoverNodes[ID])
				{
					return;
				}
			}
			Rays += Query.Compute(ID);
		};
		Scheduler.Process(TraceNode);
		WorkerRays[Worker] = Rays;
	};
	xr_parallel_for(size_t(0), Workers, TraceBlock);

	u64 RayCount = 0;
	for (u64 Rays : WorkerRays)
	{
		RayCount += Rays;
	}
	Msg("* AI cover tracing: %llu rays in %u ms", RayCount, Timer.GetElapsed_ms());

	Timer.Start();
	if (PureCovers)
	{
		Status("Smoothing coverage mask...");
		CoverBuilder::Smooth(Workers);
		Msg("* AI cover smoothing: %u ms", Timer.GetElapsed_ms());
	}
	else
	{
		Status("Interpolating coverage...");
		CoverBuilder::Interpolate(CoverNodes, Workers);
		Msg("* AI cover interpolation: %u ms", Timer.GetElapsed_ms());
	}
}
