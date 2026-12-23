#include "StdAfx.h"
#include "compiler_cover_helper.h"
#include "../../../../xrGame/quadtree.h"
#include "cover_point.h"

extern float CalculateHeight(Fbox& BB);

namespace CoverBuilder
{
static bool FullyExposed(const Cover& Values)
{
	return Values[0] + Values[1] + Values[2] + Values[3] >= 4.f * .999f;
}

void Interpolate(const xr_vector<u8>& CoverNodes, size_t Workers)
{
	xr_vector<CCoverPoint> Points;
	for (u32 ID = 0; ID < g_nodes.size(); ++ID)
	{
		const vertex& Node = g_nodes[ID];
		if (CoverNodes[ID] && !(FullyExposed(Node.high_cover) && FullyExposed(Node.low_cover)))
		{
			Points.emplace_back(Node.Pos, ID);
		}
	}

	// Only insert after collecting all points so their addresses stay stable.
	Fbox Bounds;
	CalculateHeight(Bounds);
	CQuadTree<CCoverPoint> Tree(Bounds, g_params.fPatchSize * .5f, 8 * 65536, 4 * 65536);
	for (auto& Point : Points)
	{
		Tree.insert(&Point);
	}

	struct WeightedCover
	{
		float Weight;
		u32 ID;
	};

	NodeScheduler Scheduler("Interpolating");
	auto InterpolateBlock = [&](size_t)
	{
		xr_vector<CCoverPoint*> Nearest;
		xr_vector<WeightedCover> Covers;
		auto InterpolateNode = [&](u32 ID)
		{
			// The tree references only traced nodes. Workers write only untraced nodes.
			if (CoverNodes[ID])
			{
				return;
			}

			vertex& Node = g_nodes[ID];
			Tree.nearest(Node.Pos, cover_distance, Nearest);
			Covers.clear();
			float TotalWeight = 0.f;
			for (const auto* Point : Nearest)
			{
				const u32 Target = Point->level_vertex_id();
				if (!vertex_in_direction(ID, Target))
				{
					continue;
				}

				const float Distance = Point->position().distance_to(Node.Pos);
				if (Distance == 0.f)
				{
					Covers.clear();
					Covers.push_back({1.f, Target});
					TotalWeight = 1.f;
					break;
				}

				const float Weight = 1.f / Distance;
				TotalWeight += Weight;
				Covers.push_back({Weight, Target});
			}

			const float Initial = Covers.empty() ? 1.f : 0.f;
			std::fill_n(Node.high_cover, 4, Initial);
			std::fill_n(Node.low_cover, 4, Initial);
			for (const auto& Source : Covers)
			{
				const vertex& Current = g_nodes[Source.ID];
				const float Factor = Source.Weight / TotalWeight;
				for (u32 Dir = 0; Dir < 4; ++Dir)
				{
					Node.high_cover[Dir] += Factor * Current.high_cover[Dir];
					Node.low_cover[Dir] += Factor * Current.low_cover[Dir];
				}
			}

			for (u32 Dir = 0; Dir < 4; ++Dir)
			{
				clamp(Node.high_cover[Dir], 0.f, 1.f);
				clamp(Node.low_cover[Dir], 0.f, 1.f);
			}
		};
		Scheduler.Process(InterpolateNode);
	};
	xr_parallel_for(size_t(0), Workers, InterpolateBlock);
}
} // namespace CoverBuilder
