#pragma once

#include "DynamicAnomalyConfig.h"
#include "../../xrEngine/AI/game_graph.h"

struct SDynGridPoint
{
	Fvector Position = {};
	float Radius = 0.f;
	u32 Owner = 0;
};

class CDynPointGrid
{
public:
	void Clear();
	void Add(const SDynGridPoint& Point);
	u32 Size() const { return static_cast<u32>(Points.size()); }

	template <typename TVisitor>
	bool AnyNear(const Fvector& Position, float Reach, TVisitor&& Visitor) const
	{
		const float Span = Reach + MaxRadius;
		const s32 MinX = static_cast<s32>(floorf((Position.x - Span) / CellSize));
		const s32 MaxX = static_cast<s32>(floorf((Position.x + Span) / CellSize));
		const s32 MinZ = static_cast<s32>(floorf((Position.z - Span) / CellSize));
		const s32 MaxZ = static_cast<s32>(floorf((Position.z + Span) / CellSize));
		for (s32 X = MinX; X <= MaxX; ++X)
		{
			for (s32 Z = MinZ; Z <= MaxZ; ++Z)
			{
				auto It = Cells.find(Key(X, Z));
				if (It == Cells.end())
				{
					continue;
				}
				for (u32 Index : It->second)
				{
					if (Visitor(Points[Index]))
					{
						return true;
					}
				}
			}
		}
		return false;
	}

private:
	static constexpr float CellSize = 48.f;
	static u64 Key(s32 X, s32 Z)
	{
		return (static_cast<u64>(static_cast<u32>(X)) << 32) | static_cast<u64>(static_cast<u32>(Z));
	}

	xr_vector<SDynGridPoint> Points;
	xr_hash_map<u64, xr_vector<u32>> Cells;
	float MaxRadius = 0.f;
};

class CDynExclusionIndex
{
public:
	void Reset();
	void Refresh(const CDynAnomalyConfig& Config, const IGameGraph& Graph, u8 Level, u32 NowMs, bool Force);
	bool IsBlocked(const CDynAnomalyConfig& Config, const IGameGraph& Graph, const Fvector& Position, u32 VertexId, float Margin, shared_str* Reason) const;
	bool NearStaticAnomaly(const Fvector& Position, float Clearance) const;
	u32 AnchorCount() const { return Anchors.Size(); }
	u32 StaticCount() const { return Statics.Size(); }
	u32 ActiveRuleCount() const;

private:
	CDynPointGrid Anchors;
	CDynPointGrid Statics;
	xr_vector<u8> RuleActive;
	u32 BuiltAtMs = 0;
	u32 ConfigVersion = 0;
	u8 BuiltLevel = DynAnyLevel;
	bool Valid = false;
};
