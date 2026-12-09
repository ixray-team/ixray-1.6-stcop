#pragma once

class IGameGraph;

using DynTagMask = u64;

constexpr u32 DynMaxTags = 64;
constexpr u8 DynAnyLevel = 0xFF;
constexpr u8 DynUnresolvedLevel = 0xFE;

struct SDynWeightedSection
{
	shared_str Section;
	float Weight = 1.f;
};

struct SDynTagWeight
{
	DynTagMask Tag = 0;
	float Multiplier = 1.f;
};

struct SDynVertexRange
{
	u32 First = 0;
	u32 Last = 0;
};

struct SDynRuleScope
{
	shared_str LevelName;
	u8 LevelId = DynAnyLevel;
	xr_vector<SDynVertexRange> Vertices;
	xr_vector<u8> LocationTypes;
	bool HasArea = false;
	Fvector AreaCenter = {};
	float AreaRadius = 0.f;

	bool IsEmpty() const
	{
		return LevelName.size() == 0 && Vertices.empty() && LocationTypes.empty() && !HasArea;
	}
};

struct SDynClusterType
{
	shared_str Id;
	float Weight = 1.f;
	DynTagMask RequireTags = 0;
	DynTagMask ForbidTags = 0;
	xr_vector<SDynTagWeight> TagWeights;
	xr_vector<SDynWeightedSection> Zones;
	u32 MinCount = 3;
	u32 MaxCount = 6;
	float ClusterRadiusMin = 8.f;
	float ClusterRadiusMax = 20.f;
	float Spacing = 4.f;
	float ZoneRadiusMin = 2.f;
	float ZoneRadiusMax = 3.5f;
	float AirChance = 0.f;
	float AirHeightMin = 2.f;
	float AirHeightMax = 8.f;
	float ArtefactChance = 0.f;
	u32 ArtefactMax = 1;
	float ArtefactAnomalyValue = 1.f;
	xr_vector<SDynWeightedSection> Artefacts;
	float SeparationOtherType = 60.f;
	float SeparationSameType = 0.f;
	u32 MaxClusters = 8;
};

struct SDynContextRule
{
	shared_str Id;
	SDynRuleScope Scope;
	DynTagMask Tags = 0;
};

struct SDynExclusionRule
{
	shared_str Id;
	SDynRuleScope Scope;
	float Margin = 0.f;
	xr_vector<xr_string> AnchorSections;
	xr_vector<xr_string> AnchorNames;
	xr_vector<u32> AnchorStoryIds;
	bool AnchorAnyStory = false;
	float AnchorRadius = 0.f;
	xr_vector<shared_str> RequireInfo;
	xr_vector<shared_str> ForbidInfo;

	bool HasAnchors() const
	{
		return !AnchorSections.empty() || !AnchorNames.empty() || !AnchorStoryIds.empty() || AnchorAnyStory;
	}
};

struct SDynSettings
{
	xr_vector<shared_str> AllowedLevels;
	u32 UpdatePeriodMs = 1500;
	float ActivationRadius = 180.f;
	bool FullLevelGeneration = true;
	u32 InitialSweepClusters = 40;
	u32 SweepClusters = 4;
	u32 SweepBudget = 64;
	float VertexClusterChance = 0.1f;
	u32 RelocateHours = 24;
	float RelocateMinDistance = 250.f;
	float ReleaseDistance = 120.f;
	u32 MaxClusters = 60;
	u32 MaxObjects = 400;
	float MinActorDistance = 45.f;
	float StaticAnomalyClearance = 25.f;
	u32 VertexBudget = 16;
	u32 AnchorCacheMs = 20000;
	u32 RetryMs = 45000;
	u64 Seed = 0;
	shared_str VetoFunction;
	shared_str EpochFunction;
	shared_str ClusterMarker = "dyn_anomaly";
};

class CDynAnomalyConfig
{
public:
	bool Load();
	void Bind(const IGameGraph& Graph);
	bool IsLoaded() const { return Loaded; }
	u32 Version() const { return VersionCounter; }

	const SDynSettings& Settings() const { return Config; }
	const xr_vector<SDynClusterType>& Clusters() const { return ClusterTypes; }
	const xr_vector<SDynContextRule>& ContextRules() const { return Contexts; }
	const xr_vector<SDynExclusionRule>& ExclusionRules() const { return Exclusions; }

	DynTagMask TagByName(const char* Name);
	bool IsLevelAllowed(const char* LevelName) const;

private:
	void Reset();
	DynTagMask InternTag(const xr_string& Name);
	DynTagMask ParseTagList(const char* Section, const char* Key);
	void ParseScope(const char* Section, SDynRuleScope& Scope);
	void ParseWeightedSections(const char* Section, const char* Key, xr_vector<SDynWeightedSection>& Out);
	void ParseCluster(const char* Section);
	void ParseContext(const char* Section);
	void ParseExclusion(const char* Section);
	void ResolveScope(SDynRuleScope& Scope, const IGameGraph& Graph, const char* RuleId);
	static bool FindStoryId(const xr_string& NameOrNumber, u32& OutId);

	SDynSettings Config;
	xr_vector<SDynClusterType> ClusterTypes;
	xr_vector<SDynContextRule> Contexts;
	xr_vector<SDynExclusionRule> Exclusions;
	xr_vector<xr_string> TagNames;
	bool Loaded = false;
	u32 VersionCounter = 0;
};

void DynSplitList(const char* Text, char Separator, xr_vector<xr_string>& Out);
bool DynMatchWildcard(const char* Pattern, const char* Text);
u64 DynMixHash(u64 Value);
