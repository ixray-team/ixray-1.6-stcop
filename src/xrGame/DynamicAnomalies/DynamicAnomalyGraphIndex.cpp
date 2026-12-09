#include "StdAfx.h"
#include "DynamicAnomalyGraphIndex.h"

bool DynScopeMatchesVertex(const SDynRuleScope& Scope, const IGameGraph& Graph, u32 VertexId, const Fvector* Position, float Margin)
{
	if (!Graph.valid_vertex_id(VertexId))
	{
		return false;
	}
	const GameGraph::CVertex* Vertex = Graph.vertex(VertexId);

	if (Scope.LevelName.size() != 0)
	{
		if (Scope.LevelId == DynUnresolvedLevel || Scope.LevelId != Vertex->level_id())
		{
			return false;
		}
	}

	if (!Scope.Vertices.empty())
	{
		bool Inside = false;
		for (const SDynVertexRange& Range : Scope.Vertices)
		{
			if (VertexId >= Range.First && VertexId <= Range.Last)
			{
				Inside = true;
				break;
			}
		}
		if (!Inside)
		{
			return false;
		}
	}

	if (!Scope.LocationTypes.empty())
	{
		bool Found = false;
		const u8* Types = Vertex->vertex_type();
		for (u8 Wanted : Scope.LocationTypes)
		{
			for (u32 i = 0; i < GameGraph::LOCATION_TYPE_COUNT && !Found; ++i)
			{
				Found = Types[i] == Wanted;
			}
			if (Found)
			{
				break;
			}
		}
		if (!Found)
		{
			return false;
		}
	}

	if (Scope.HasArea)
	{
		const Fvector& Point = Position != nullptr ? *Position : Vertex->level_point();
		const float Reach = Scope.AreaRadius + Margin;
		if (Scope.AreaCenter.distance_to_sqr(Point) > Reach * Reach)
		{
			return false;
		}
	}

	return true;
}

u64 CDynGraphIndex::CellKey(s32 X, s32 Z)
{
	return (static_cast<u64>(static_cast<u32>(X)) << 32) | static_cast<u64>(static_cast<u32>(Z));
}

void CDynGraphIndex::Reset()
{
	Cells.clear();
	TotalVertices = 0;
	LevelId = DynAnyLevel;
	Built = false;
}

void CDynGraphIndex::Build(const IGameGraph& Graph, u8 Level)
{
	Reset();
	LevelId = Level;
	const u32 Count = Graph.header().vertex_count();
	for (u32 i = 0; i < Count; ++i)
	{
		const GameGraph::CVertex* Vertex = Graph.vertex(i);
		if (Vertex->level_id() != Level)
		{
			continue;
		}
		const Fvector& Point = Vertex->level_point();
		const s32 X = static_cast<s32>(floorf(Point.x / CellSize));
		const s32 Z = static_cast<s32>(floorf(Point.z / CellSize));
		Cells[CellKey(X, Z)].push_back(static_cast<u16>(i));
		++TotalVertices;
	}
	Built = true;
}

void CDynGraphIndex::Collect(const Fvector& Position, float Radius, xr_vector<u16>& Out) const
{
	Out.clear();
	if (!Built)
	{
		return;
	}
	const s32 MinX = static_cast<s32>(floorf((Position.x - Radius) / CellSize));
	const s32 MaxX = static_cast<s32>(floorf((Position.x + Radius) / CellSize));
	const s32 MinZ = static_cast<s32>(floorf((Position.z - Radius) / CellSize));
	const s32 MaxZ = static_cast<s32>(floorf((Position.z + Radius) / CellSize));
	for (s32 X = MinX; X <= MaxX; ++X)
	{
		for (s32 Z = MinZ; Z <= MaxZ; ++Z)
		{
			auto It = Cells.find(CellKey(X, Z));
			if (It != Cells.end())
			{
				Out.insert(Out.end(), It->second.begin(), It->second.end());
			}
		}
	}
}

void CDynGraphIndex::CollectAll(xr_vector<u16>& Out) const
{
	Out.clear();
	for (const auto& Cell : Cells)
	{
		Out.insert(Out.end(), Cell.second.begin(), Cell.second.end());
	}
}

void CDynContextCache::Reset(u32 VertexCount)
{
	Masks.assign(VertexCount, 0);
	Ready.assign(VertexCount, 0);
	Cached = 0;
}

DynTagMask CDynContextCache::Get(const CDynAnomalyConfig& Config, const IGameGraph& Graph, u32 VertexId)
{
	if (VertexId >= Masks.size())
	{
		return 0;
	}
	if (Ready[VertexId] != 0)
	{
		return Masks[VertexId];
	}
	DynTagMask Mask = 0;
	for (const SDynContextRule& Rule : Config.ContextRules())
	{
		if (DynScopeMatchesVertex(Rule.Scope, Graph, VertexId, nullptr, 0.f))
		{
			Mask |= Rule.Tags;
		}
	}
	Masks[VertexId] = Mask;
	Ready[VertexId] = 1;
	++Cached;
	return Mask;
}
