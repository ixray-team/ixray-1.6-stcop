#pragma once

#include "DynamicAnomalyConfig.h"
#include "DynamicAnomalyGraphIndex.h"
#include "DynamicAnomalyExclusions.h"

class CLevel;
class CALifeSimulator;
class CSE_Abstract;

extern bool g_dynamic_anomalies;
extern bool g_dynamic_anomalies_air;
extern bool g_dynamic_anomalies_artefacts;
extern float g_dynamic_anomalies_density;

enum class EDynVertexStatus : u8
{
	Unknown,
	Empty,
	Realized,
	Retry
};

enum class EDynRealizeResult : u8
{
	Created,
	Empty,
	Retry
};

struct SDynVertexState
{
	u32 Epoch = u32(-1);
	EDynVertexStatus Status = EDynVertexStatus::Unknown;
	u32 RetryAtMs = 0;
};

struct SDynCluster
{
	u32 Vertex = 0;
	u32 Epoch = 0;
	u32 Type = 0;
	u8 LevelId = DynAnyLevel;
	Fvector Center = {};
	float Radius = 0.f;
	xr_vector<u16> Zones;
	xr_vector<u16> Artefacts;
};

struct SDynStats
{
	u32 Realized = 0;
	u32 Released = 0;
	u32 Rejected = 0;
	u32 Vetoed = 0;
	u32 Ticks = 0;
};

class CDynamicAnomalyManager : public ISheduled
{
public:
	explicit CDynamicAnomalyManager(CLevel* OwnerLevel);
	virtual ~CDynamicAnomalyManager() override;

	virtual shared_str shedule_Name() const override { return shared_str("dynamic_anomaly_manager"); }
	virtual float shedule_Scale() override { return 0.5f; }
	virtual bool shedule_Needed() override { return true; }
	virtual void shedule_Update(u32 dt) override;

	void ReloadConfig();
	void ReleaseAll(bool HoldUntilNextEpoch);
	void ForceReroll();
	void OnGameLoaded();
	void LogStatus() const;
	void LogClusters() const;

private:
	struct SMarker
	{
		u32 Vertex = 0;
		u32 Epoch = 0;
		char Type[96] = {};
		char Role = 'z';
		Fvector Center = {};
		float Radius = 0.f;
	};

	void Tick();
	bool BindWorld(CALifeSimulator& Alife, const IGameGraph& Graph);
	void ScanWorldForClusters(CALifeSimulator& Alife, const IGameGraph& Graph);
	void RefreshNearVertices(const Fvector& ActorPosition);
	void MaintainClusters(CALifeSimulator& Alife, const Fvector& ActorPosition, u8 LevelId, bool Draining);
	void ReleaseCluster(CALifeSimulator& Alife, SDynCluster& Cluster);
	EDynRealizeResult Realize(CALifeSimulator& Alife, const IGameGraph& Graph, u32 Vertex, u32 Epoch, const Fvector& ActorPosition, u8 LevelId);
	bool PassesVeto(const IGameGraph& Graph, u32 Vertex, const SDynClusterType& Type, const Fvector& Center);
	void UpdateEpochBase(CALifeSimulator& Alife);
	u32 EpochFor(u32 Vertex) const;
	u32 GlobalEpoch() const { return EpochBase + EpochSalt; }
	u64 WorldSeed(CALifeSimulator& Alife) const;
	u32 TotalObjects() const;
	u32 ClustersOfType(u32 Type) const;
	void WriteMarker(CSE_Abstract& Object, const SMarker& Marker, const char* TypeId) const;
	bool ReadMarker(const char* Text, SMarker& Out) const;

	CLevel* Owner = nullptr;
	CDynAnomalyConfig Config;
	CDynGraphIndex Index;
	CDynContextCache Context;
	CDynExclusionIndex Exclusions;
	xr_vector<SDynVertexState> States;
	xr_hash_map<u32, SDynCluster> Clusters;
	xr_vector<u16> NearVertices;
	Fvector LastNearCenter = {};
	u32 LastNearBuildMs = 0;
	u32 AccumulatedMs = 1u << 30;
	const IGameGraph* BoundGraph = nullptr;
	u32 EpochBase = 0;
	u32 EpochSalt = 0;
	u64 CachedSeed = 0;
	u32 SuppressedEpoch = u32(-1);
	u32 SweepEpoch = u32(-1);
	bool FreshLevel = false;
	bool EpochFromScript = false;
	bool ConfigTried = false;
	bool WasEnabled = false;
	bool MissingConfigReported = false;
	bool VetoAvailable = true;
	bool EpochFunctionAvailable = true;
	SDynStats Stats;
};
