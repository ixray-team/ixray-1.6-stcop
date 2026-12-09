#include "StdAfx.h"
#include "DynamicAnomalyExclusions.h"
#include "DynamicAnomalyGraphIndex.h"
#include "ai_space.h"
#include "alife_simulator.h"
#include "alife_object_registry.h"
#include "xrServer_Objects_ALife.h"
#include "xrServer_Objects_ALife_Monsters.h"
#include "Actor.h"

void CDynPointGrid::Clear()
{
	Points.clear();
	Cells.clear();
	MaxRadius = 0.f;
}

void CDynPointGrid::Add(const SDynGridPoint& Point)
{
	const u32 Index = static_cast<u32>(Points.size());
	Points.push_back(Point);
	MaxRadius = std::max(MaxRadius, Point.Radius);
	const s32 X = static_cast<s32>(floorf(Point.Position.x / CellSize));
	const s32 Z = static_cast<s32>(floorf(Point.Position.z / CellSize));
	Cells[Key(X, Z)].push_back(Index);
}

void CDynExclusionIndex::Reset()
{
	Anchors.Clear();
	Statics.Clear();
	RuleActive.clear();
	BuiltAtMs = 0;
	ConfigVersion = 0;
	BuiltLevel = DynAnyLevel;
	Valid = false;
}

u32 CDynExclusionIndex::ActiveRuleCount() const
{
	u32 Count = 0;
	for (u8 Flag : RuleActive)
	{
		Count += Flag != 0 ? 1 : 0;
	}
	return Count;
}

static bool RuleInfoSatisfied(const SDynExclusionRule& Rule)
{
	if (Rule.RequireInfo.empty() && Rule.ForbidInfo.empty())
	{
		return true;
	}
	CActor* Player = Actor();
	if (Player == nullptr)
	{
		return Rule.RequireInfo.empty();
	}
	for (const shared_str& Info : Rule.RequireInfo)
	{
		if (!Player->HasInfo(Info))
		{
			return false;
		}
	}
	for (const shared_str& Info : Rule.ForbidInfo)
	{
		if (Player->HasInfo(Info))
		{
			return false;
		}
	}
	return true;
}

void CDynExclusionIndex::Refresh(const CDynAnomalyConfig& Config, const IGameGraph& Graph, u8 Level, u32 NowMs, bool Force)
{
	const xr_vector<SDynExclusionRule>& Rules = Config.ExclusionRules();

	RuleActive.resize(Rules.size());
	bool InfoChanged = !Valid;
	for (size_t i = 0; i < Rules.size(); ++i)
	{
		const u8 Active = RuleInfoSatisfied(Rules[i]) ? 1 : 0;
		InfoChanged = InfoChanged || RuleActive[i] != Active;
		RuleActive[i] = Active;
	}

	const bool Stale = !Valid || BuiltLevel != Level || ConfigVersion != Config.Version() ||
		NowMs - BuiltAtMs >= Config.Settings().AnchorCacheMs;
	if (!Force && !Stale && !InfoChanged)
	{
		return;
	}

	Anchors.Clear();
	Statics.Clear();
	BuiltAtMs = NowMs;
	BuiltLevel = Level;
	ConfigVersion = Config.Version();
	Valid = true;

	CALifeSimulator* Alife = ai().get_alife();
	if (Alife == nullptr)
	{
		return;
	}

	bool AnyAnchorRule = false;
	for (size_t i = 0; i < Rules.size(); ++i)
	{
		AnyAnchorRule = AnyAnchorRule || (RuleActive[i] != 0 && Rules[i].HasAnchors());
	}

	const char* Marker = Config.Settings().ClusterMarker.c_str();
	for (const auto& Entry : Alife->objects().objects())
	{
		CSE_ALifeDynamicObject* Object = Entry.second;
		if (Object == nullptr || !Graph.valid_vertex_id(Object->m_tGraphID))
		{
			continue;
		}
		if (Graph.vertex(Object->m_tGraphID)->level_id() != Level)
		{
			continue;
		}

		if (Object->cast_anomalous_zone() != nullptr)
		{
			const char* Custom = Object->m_ini_string.c_str();
			if (Custom == nullptr || strstr(Custom, Marker) == nullptr)
			{
				SDynGridPoint Point;
				Point.Position = Object->o_Position;
				Statics.Add(Point);
			}
		}

		if (!AnyAnchorRule)
		{
			continue;
		}

		const char* Section = Object->s_name.c_str();
		for (size_t i = 0; i < Rules.size(); ++i)
		{
			const SDynExclusionRule& Rule = Rules[i];
			if (RuleActive[i] == 0 || !Rule.HasAnchors())
			{
				continue;
			}

			bool Matches = false;
			for (const xr_string& Pattern : Rule.AnchorSections)
			{
				if (DynMatchWildcard(Pattern.c_str(), Section))
				{
					Matches = true;
					break;
				}
			}
			if (!Matches && !Rule.AnchorNames.empty())
			{
				const char* ObjectName = Object->name_replace();
				for (const xr_string& Pattern : Rule.AnchorNames)
				{
					if (ObjectName != nullptr && DynMatchWildcard(Pattern.c_str(), ObjectName))
					{
						Matches = true;
						break;
					}
				}
			}
			if (!Matches && Object->m_story_id != INVALID_STORY_ID)
			{
				Matches = Rule.AnchorAnyStory;
				for (u32 Story : Rule.AnchorStoryIds)
				{
					Matches = Matches || Story == Object->m_story_id;
				}
			}
			if (Matches)
			{
				SDynGridPoint Point;
				Point.Position = Object->o_Position;
				Point.Radius = Rule.AnchorRadius + Rule.Margin;
				Point.Owner = static_cast<u32>(i);
				Anchors.Add(Point);
			}
		}
	}
}

bool CDynExclusionIndex::IsBlocked(const CDynAnomalyConfig& Config, const IGameGraph& Graph, const Fvector& Position, u32 VertexId, float Margin, shared_str* Reason) const
{
	const xr_vector<SDynExclusionRule>& Rules = Config.ExclusionRules();
	for (size_t i = 0; i < Rules.size() && i < RuleActive.size(); ++i)
	{
		const SDynExclusionRule& Rule = Rules[i];
		if (RuleActive[i] == 0 || Rule.Scope.IsEmpty())
		{
			continue;
		}
		if (DynScopeMatchesVertex(Rule.Scope, Graph, VertexId, &Position, Rule.Margin + Margin))
		{
			if (Reason != nullptr)
			{
				*Reason = Rule.Id;
			}
			return true;
		}
	}

	const bool Blocked = Anchors.AnyNear(Position, Margin, [&](const SDynGridPoint& Point)
	{
		const float Dx = Point.Position.x - Position.x;
		const float Dz = Point.Position.z - Position.z;
		const float Reach = Point.Radius + Margin;
		if (Dx * Dx + Dz * Dz > Reach * Reach)
		{
			return false;
		}
		if (Reason != nullptr)
		{
			*Reason = Rules[Point.Owner].Id;
		}
		return true;
	});
	return Blocked;
}

bool CDynExclusionIndex::NearStaticAnomaly(const Fvector& Position, float Clearance) const
{
	return Statics.AnyNear(Position, Clearance, [&](const SDynGridPoint& Point)
	{
		const float Dx = Point.Position.x - Position.x;
		const float Dz = Point.Position.z - Position.z;
		return Dx * Dx + Dz * Dz <= Clearance * Clearance;
	});
}
