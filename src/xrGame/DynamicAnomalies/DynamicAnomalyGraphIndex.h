#pragma once

#include "DynamicAnomalyConfig.h"
#include "../../xrEngine/AI/game_graph.h"

bool DynScopeMatchesVertex(const SDynRuleScope& Scope, const IGameGraph& Graph, u32 VertexId, const Fvector* Position, float Margin);

class CDynGraphIndex
{
public:
	void Reset();
	void Build(const IGameGraph& Graph, u8 Level);
	bool IsBuilt(u8 Level) const { return Built && LevelId == Level; }
	u8 Level() const { return LevelId; }
	u32 VertexCount() const { return TotalVertices; }
	void Collect(const Fvector& Position, float Radius, xr_vector<u16>& Out) const;
	void CollectAll(xr_vector<u16>& Out) const;

private:
	static constexpr float CellSize = 128.f;
	static u64 CellKey(s32 X, s32 Z);

	xr_hash_map<u64, xr_vector<u16>> Cells;
	u32 TotalVertices = 0;
	u8 LevelId = DynAnyLevel;
	bool Built = false;
};

class CDynContextCache
{
public:
	void Reset(u32 VertexCount);
	DynTagMask Get(const CDynAnomalyConfig& Config, const IGameGraph& Graph, u32 VertexId);
	u32 CachedCount() const { return Cached; }

private:
	xr_vector<DynTagMask> Masks;
	xr_vector<u8> Ready;
	u32 Cached = 0;
};
