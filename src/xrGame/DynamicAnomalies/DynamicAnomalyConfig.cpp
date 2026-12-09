#include "StdAfx.h"
#include "DynamicAnomalyConfig.h"
#include "../../xrEngine/AI/game_graph.h"

static const char* const DynConfigSection = "dynamic_anomalies";

u64 DynMixHash(u64 Value)
{
	Value += 0x9E3779B97F4A7C15ull;
	Value = (Value ^ (Value >> 30)) * 0xBF58476D1CE4E5B9ull;
	Value = (Value ^ (Value >> 27)) * 0x94D049BB133111EBull;
	return Value ^ (Value >> 31);
}

void DynSplitList(const char* Text, char Separator, xr_vector<xr_string>& Out)
{
	Out.clear();
	if (Text == nullptr)
	{
		return;
	}

	const char* Begin = Text;
	for (const char* It = Text;; ++It)
	{
		if (*It == Separator || *It == '\0')
		{
			const char* First = Begin;
			const char* Last = It;
			while (First < Last && (*First == ' ' || *First == '\t' || *First == '"'))
			{
				++First;
			}
			while (Last > First && (Last[-1] == ' ' || Last[-1] == '\t' || Last[-1] == '"' || Last[-1] == '\r' || Last[-1] == '\n'))
			{
				--Last;
			}
			if (Last > First)
			{
				Out.push_back(xr_string(First, static_cast<size_t>(Last - First)));
			}
			if (*It == '\0')
			{
				break;
			}
			Begin = It + 1;
		}
	}
}

bool DynMatchWildcard(const char* Pattern, const char* Text)
{
	const char* StarPattern = nullptr;
	const char* StarText = nullptr;
	while (*Text != '\0')
	{
		if (*Pattern == '*')
		{
			StarPattern = ++Pattern;
			StarText = Text;
		}
		else if (*Pattern == '?' || *Pattern == *Text)
		{
			++Pattern;
			++Text;
		}
		else if (StarPattern != nullptr)
		{
			Pattern = StarPattern;
			Text = ++StarText;
		}
		else
		{
			return false;
		}
	}
	while (*Pattern == '*')
	{
		++Pattern;
	}
	return *Pattern == '\0';
}

static void SplitPair(const xr_string& Item, xr_string& Name, float& Weight)
{
	const size_t Colon = Item.find(':');
	if (Colon == xr_string::npos)
	{
		Name = Item;
		Weight = 1.f;
		return;
	}
	Name = Item.substr(0, Colon);
	Weight = static_cast<float>(atof(Item.c_str() + Colon + 1));
}

void CDynAnomalyConfig::Reset()
{
	Config = SDynSettings();
	ClusterTypes.clear();
	Contexts.clear();
	Exclusions.clear();
	TagNames.clear();
	Loaded = false;
}

DynTagMask CDynAnomalyConfig::InternTag(const xr_string& Name)
{
	for (size_t i = 0; i < TagNames.size(); ++i)
	{
		if (TagNames[i] == Name)
		{
			return DynTagMask(1) << i;
		}
	}
	if (TagNames.size() >= DynMaxTags)
	{
		Msg("! [DynamicAnomalies] too many context tags, '%s' ignored", Name.c_str());
		return 0;
	}
	TagNames.push_back(Name);
	return DynTagMask(1) << (TagNames.size() - 1);
}

DynTagMask CDynAnomalyConfig::TagByName(const char* Name)
{
	for (size_t i = 0; i < TagNames.size(); ++i)
	{
		if (TagNames[i] == Name)
		{
			return DynTagMask(1) << i;
		}
	}
	return 0;
}

DynTagMask CDynAnomalyConfig::ParseTagList(const char* Section, const char* Key)
{
	const char* Value = pSettings->r_string_nullable(Section, Key);
	xr_vector<xr_string> Items;
	DynSplitList(Value, ',', Items);
	DynTagMask Mask = 0;
	for (const xr_string& Item : Items)
	{
		Mask |= InternTag(Item);
	}
	return Mask;
}

bool CDynAnomalyConfig::FindStoryId(const xr_string& NameOrNumber, u32& OutId)
{
	if (!NameOrNumber.empty() && NameOrNumber[0] >= '0' && NameOrNumber[0] <= '9')
	{
		OutId = static_cast<u32>(atoi(NameOrNumber.c_str()));
		return true;
	}
	if (!pSettings->section_exist("story_ids"))
	{
		return false;
	}
	const u32 Count = pSettings->line_count("story_ids");
	for (u32 i = 0; i < Count; ++i)
	{
		const char* Key = nullptr;
		const char* Value = nullptr;
		if (!pSettings->r_line("story_ids", static_cast<int>(i), &Key, &Value) || Value == nullptr)
		{
			continue;
		}
		xr_vector<xr_string> Trimmed;
		DynSplitList(Value, ',', Trimmed);
		if (!Trimmed.empty() && Trimmed[0] == NameOrNumber)
		{
			OutId = static_cast<u32>(atoi(Key));
			return true;
		}
	}
	return false;
}

void CDynAnomalyConfig::ParseScope(const char* Section, SDynRuleScope& Scope)
{
	if (const char* Level = pSettings->r_string_nullable(Section, "level"))
	{
		xr_vector<xr_string> Items;
		DynSplitList(Level, ',', Items);
		if (!Items.empty())
		{
			Scope.LevelName = Items[0].c_str();
		}
	}

	xr_vector<xr_string> Items;
	DynSplitList(pSettings->r_string_nullable(Section, "vertices"), ',', Items);
	for (const xr_string& Item : Items)
	{
		SDynVertexRange Range;
		const size_t Dash = Item.find('-', 1);
		if (Dash == xr_string::npos)
		{
			Range.First = Range.Last = static_cast<u32>(atoi(Item.c_str()));
		}
		else
		{
			Range.First = static_cast<u32>(atoi(Item.c_str()));
			Range.Last = static_cast<u32>(atoi(Item.c_str() + Dash + 1));
			if (Range.Last < Range.First)
			{
				std::swap(Range.First, Range.Last);
			}
		}
		Scope.Vertices.push_back(Range);
	}

	DynSplitList(pSettings->r_string_nullable(Section, "location_types"), ',', Items);
	for (const xr_string& Item : Items)
	{
		Scope.LocationTypes.push_back(static_cast<u8>(atoi(Item.c_str())));
	}

	Fvector Center = {};
	if (pSettings->r_fvector3_nullable(Section, "center", Center))
	{
		Scope.HasArea = true;
		Scope.AreaCenter = Center;
		Scope.AreaRadius = pSettings->read_if_exists<float>(Section, "radius", 0.f);
	}
}

void CDynAnomalyConfig::ParseWeightedSections(const char* Section, const char* Key, xr_vector<SDynWeightedSection>& Out)
{
	xr_vector<xr_string> Items;
	DynSplitList(pSettings->r_string_nullable(Section, Key), ',', Items);
	for (const xr_string& Item : Items)
	{
		xr_string Name;
		SDynWeightedSection Entry;
		SplitPair(Item, Name, Entry.Weight);
		if (Entry.Weight <= 0.f)
		{
			continue;
		}
		Entry.Section = Name.c_str();
		if (!pSettings->section_exist(Entry.Section))
		{
			Msg("! [DynamicAnomalies] [%s] %s: section '%s' does not exist", Section, Key, Name.c_str());
			continue;
		}
		Out.push_back(Entry);
	}
}

void CDynAnomalyConfig::ParseCluster(const char* Section)
{
	SDynClusterType Type;
	Type.Id = Section;
	Type.Weight = pSettings->read_if_exists<float>(Section, "weight", 1.f);
	Type.RequireTags = ParseTagList(Section, "require_tags");
	Type.ForbidTags = ParseTagList(Section, "forbid_tags");

	xr_vector<xr_string> Items;
	DynSplitList(pSettings->r_string_nullable(Section, "tag_weights"), ',', Items);
	for (const xr_string& Item : Items)
	{
		xr_string Name;
		SDynTagWeight Entry;
		SplitPair(Item, Name, Entry.Multiplier);
		Entry.Tag = InternTag(Name);
		if (Entry.Tag != 0)
		{
			Type.TagWeights.push_back(Entry);
		}
	}

	ParseWeightedSections(Section, "zones", Type.Zones);
	ParseWeightedSections(Section, "artefacts", Type.Artefacts);
	if (Type.Zones.empty())
	{
		Msg("! [DynamicAnomalies] cluster type [%s] has no valid zones and is skipped", Section);
		return;
	}

	Type.MinCount = pSettings->read_if_exists<u32>(Section, "min_count", Type.MinCount);
	Type.MaxCount = std::max(Type.MinCount, pSettings->read_if_exists<u32>(Section, "max_count", Type.MaxCount));
	Type.ClusterRadiusMin = pSettings->read_if_exists<float>(Section, "cluster_radius_min", Type.ClusterRadiusMin);
	Type.ClusterRadiusMax = std::max(Type.ClusterRadiusMin, pSettings->read_if_exists<float>(Section, "cluster_radius_max", Type.ClusterRadiusMax));
	Type.Spacing = pSettings->read_if_exists<float>(Section, "spacing", Type.Spacing);
	Type.ZoneRadiusMin = pSettings->read_if_exists<float>(Section, "zone_radius_min", Type.ZoneRadiusMin);
	Type.ZoneRadiusMax = std::max(Type.ZoneRadiusMin, pSettings->read_if_exists<float>(Section, "zone_radius_max", Type.ZoneRadiusMax));
	Type.AirChance = std::clamp(pSettings->read_if_exists<float>(Section, "air_chance", 0.f), 0.f, 1.f);
	Type.AirHeightMin = pSettings->read_if_exists<float>(Section, "air_height_min", Type.AirHeightMin);
	Type.AirHeightMax = std::max(Type.AirHeightMin, pSettings->read_if_exists<float>(Section, "air_height_max", Type.AirHeightMax));
	Type.ArtefactChance = std::clamp(pSettings->read_if_exists<float>(Section, "artefact_chance", 0.f), 0.f, 1.f);
	Type.ArtefactMax = pSettings->read_if_exists<u32>(Section, "artefact_max", Type.ArtefactMax);
	Type.ArtefactAnomalyValue = pSettings->read_if_exists<float>(Section, "artefact_anomaly_value", Type.ArtefactAnomalyValue);
	Type.SeparationOtherType = pSettings->read_if_exists<float>(Section, "separation_other_type", Type.SeparationOtherType);
	Type.SeparationSameType = pSettings->read_if_exists<float>(Section, "separation_same_type", Type.SeparationSameType);
	Type.MaxClusters = pSettings->read_if_exists<u32>(Section, "max_clusters", Type.MaxClusters);
	ClusterTypes.push_back(std::move(Type));
}

void CDynAnomalyConfig::ParseContext(const char* Section)
{
	SDynContextRule Rule;
	Rule.Id = Section;
	ParseScope(Section, Rule.Scope);
	Rule.Tags = ParseTagList(Section, "tags");
	if (Rule.Tags == 0)
	{
		Msg("! [DynamicAnomalies] context rule [%s] has no tags and is skipped", Section);
		return;
	}
	Contexts.push_back(std::move(Rule));
}

void CDynAnomalyConfig::ParseExclusion(const char* Section)
{
	SDynExclusionRule Rule;
	Rule.Id = Section;
	ParseScope(Section, Rule.Scope);
	Rule.Margin = pSettings->read_if_exists<float>(Section, "margin", 0.f);
	Rule.AnchorRadius = pSettings->read_if_exists<float>(Section, "anchor_radius", 30.f);
	Rule.AnchorAnyStory = pSettings->read_if_exists<bool>(Section, "anchor_any_story", false);

	xr_vector<xr_string> Items;
	DynSplitList(pSettings->r_string_nullable(Section, "anchor_sections"), ',', Rule.AnchorSections);
	DynSplitList(pSettings->r_string_nullable(Section, "anchor_names"), ',', Rule.AnchorNames);
	DynSplitList(pSettings->r_string_nullable(Section, "anchor_story_ids"), ',', Items);
	for (const xr_string& Item : Items)
	{
		u32 Id = 0;
		if (FindStoryId(Item, Id))
		{
			Rule.AnchorStoryIds.push_back(Id);
		}
		else
		{
			Msg("! [DynamicAnomalies] exclusion [%s]: unknown story id '%s'", Section, Item.c_str());
		}
	}

	DynSplitList(pSettings->r_string_nullable(Section, "require_info"), ',', Items);
	for (const xr_string& Item : Items)
	{
		Rule.RequireInfo.push_back(Item.c_str());
	}
	DynSplitList(pSettings->r_string_nullable(Section, "forbid_info"), ',', Items);
	for (const xr_string& Item : Items)
	{
		Rule.ForbidInfo.push_back(Item.c_str());
	}

	if (Rule.Scope.IsEmpty() && !Rule.HasAnchors())
	{
		Msg("! [DynamicAnomalies] exclusion rule [%s] has neither scope nor anchors and is skipped", Section);
		return;
	}
	Exclusions.push_back(std::move(Rule));
}

bool CDynAnomalyConfig::Load()
{
	Reset();
	++VersionCounter;
	if (pSettings == nullptr || !pSettings->section_exist(DynConfigSection))
	{
		return false;
	}

	Config.UpdatePeriodMs = std::max<u32>(250, pSettings->read_if_exists<u32>(DynConfigSection, "update_period_ms", Config.UpdatePeriodMs));
	Config.ActivationRadius = pSettings->read_if_exists<float>(DynConfigSection, "activation_radius", Config.ActivationRadius);
	Config.FullLevelGeneration = pSettings->read_if_exists<bool>(DynConfigSection, "full_level_generation", Config.FullLevelGeneration);
	Config.InitialSweepClusters = std::max<u32>(1, pSettings->read_if_exists<u32>(DynConfigSection, "initial_sweep_clusters", Config.InitialSweepClusters));
	Config.SweepClusters = std::max<u32>(1, pSettings->read_if_exists<u32>(DynConfigSection, "sweep_clusters", Config.SweepClusters));
	Config.VertexClusterChance = std::clamp(pSettings->read_if_exists<float>(DynConfigSection, "vertex_cluster_chance", Config.VertexClusterChance), 0.f, 1.f);
	Config.RelocateHours = pSettings->read_if_exists<u32>(DynConfigSection, "relocate_hours", Config.RelocateHours);
	Config.RelocateMinDistance = pSettings->read_if_exists<float>(DynConfigSection, "relocate_min_distance", Config.RelocateMinDistance);
	Config.ReleaseDistance = pSettings->read_if_exists<float>(DynConfigSection, "release_distance", Config.ReleaseDistance);
	Config.MaxClusters = pSettings->read_if_exists<u32>(DynConfigSection, "max_clusters", Config.MaxClusters);
	Config.MaxObjects = pSettings->read_if_exists<u32>(DynConfigSection, "max_objects", Config.MaxObjects);
	Config.MinActorDistance = pSettings->read_if_exists<float>(DynConfigSection, "min_actor_distance", Config.MinActorDistance);
	Config.StaticAnomalyClearance = pSettings->read_if_exists<float>(DynConfigSection, "static_anomaly_clearance", Config.StaticAnomalyClearance);
	Config.VertexBudget = std::max<u32>(1, pSettings->read_if_exists<u32>(DynConfigSection, "vertex_budget", Config.VertexBudget));
	Config.AnchorCacheMs = pSettings->read_if_exists<u32>(DynConfigSection, "anchor_cache_ms", Config.AnchorCacheMs);
	Config.RetryMs = pSettings->read_if_exists<u32>(DynConfigSection, "retry_ms", Config.RetryMs);
	Config.Seed = pSettings->read_if_exists<u32>(DynConfigSection, "seed", 0);
	if (const char* Veto = pSettings->r_string_nullable(DynConfigSection, "veto_function"))
	{
		Config.VetoFunction = Veto;
	}
	if (const char* Epoch = pSettings->r_string_nullable(DynConfigSection, "epoch_function"))
	{
		Config.EpochFunction = Epoch;
	}
	if (const char* Marker = pSettings->r_string_nullable(DynConfigSection, "cluster_marker"))
	{
		Config.ClusterMarker = Marker;
	}

	xr_vector<xr_string> Items;
	DynSplitList(pSettings->r_string_nullable(DynConfigSection, "allowed_levels"), ',', Items);
	for (const xr_string& Item : Items)
	{
		Config.AllowedLevels.push_back(Item.c_str());
	}

	DynSplitList(pSettings->r_string_nullable(DynConfigSection, "context_rules"), ',', Items);
	for (const xr_string& Item : Items)
	{
		if (pSettings->section_exist(Item.c_str()))
		{
			ParseContext(Item.c_str());
		}
		else
		{
			Msg("! [DynamicAnomalies] context rule section [%s] does not exist", Item.c_str());
		}
	}

	DynSplitList(pSettings->r_string_nullable(DynConfigSection, "exclusion_rules"), ',', Items);
	for (const xr_string& Item : Items)
	{
		if (pSettings->section_exist(Item.c_str()))
		{
			ParseExclusion(Item.c_str());
		}
		else
		{
			Msg("! [DynamicAnomalies] exclusion rule section [%s] does not exist", Item.c_str());
		}
	}

	DynSplitList(pSettings->r_string_nullable(DynConfigSection, "cluster_types"), ',', Items);
	for (const xr_string& Item : Items)
	{
		if (pSettings->section_exist(Item.c_str()))
		{
			ParseCluster(Item.c_str());
		}
		else
		{
			Msg("! [DynamicAnomalies] cluster type section [%s] does not exist", Item.c_str());
		}
	}

	Loaded = !ClusterTypes.empty();
	Msg("* [DynamicAnomalies] config: %u cluster types, %u context rules, %u exclusion rules, %u tags",
		static_cast<u32>(ClusterTypes.size()), static_cast<u32>(Contexts.size()), static_cast<u32>(Exclusions.size()), static_cast<u32>(TagNames.size()));
	return Loaded;
}

void CDynAnomalyConfig::ResolveScope(SDynRuleScope& Scope, const IGameGraph& Graph, const char* RuleId)
{
	if (Scope.LevelName.size() == 0)
	{
		Scope.LevelId = DynAnyLevel;
		return;
	}
	const GameGraph::SLevel* Level = Graph.header().level(Scope.LevelName.c_str(), true);
	if (Level == nullptr)
	{
		Scope.LevelId = DynUnresolvedLevel;
		return;
	}
	Scope.LevelId = Level->id();
}

void CDynAnomalyConfig::Bind(const IGameGraph& Graph)
{
	for (SDynContextRule& Rule : Contexts)
	{
		ResolveScope(Rule.Scope, Graph, Rule.Id.c_str());
	}
	for (SDynExclusionRule& Rule : Exclusions)
	{
		ResolveScope(Rule.Scope, Graph, Rule.Id.c_str());
	}
	++VersionCounter;
}

bool CDynAnomalyConfig::IsLevelAllowed(const char* LevelName) const
{
	if (Config.AllowedLevels.empty())
	{
		return true;
	}
	for (const shared_str& Allowed : Config.AllowedLevels)
	{
		if (xr_strcmp(Allowed.c_str(), LevelName) == 0)
		{
			return true;
		}
	}
	return false;
}
