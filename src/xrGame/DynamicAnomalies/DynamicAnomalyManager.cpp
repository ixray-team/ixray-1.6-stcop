#include "StdAfx.h"
#include "DynamicAnomalyManager.h"
#include "ai_space.h"
#include "alife_simulator.h"
#include "alife_object_registry.h"
#include "alife_time_manager.h"
#include "Level.h"
#include "Actor.h"
#include "ai_object_location.h"
#include "restriction_space.h"
#include "xrServer_Objects_ALife.h"
#include "xrServer_Objects_ALife_Monsters.h"
#include "xrServer_Objects_ALife_Items.h"

bool g_dynamic_anomalies = false;
bool g_dynamic_anomalies_air = true;
bool g_dynamic_anomalies_artefacts = true;
float g_dynamic_anomalies_density = 1.f;

struct SDynRng
{
	u64 State = 0;

	explicit SDynRng(u64 Seed) : State(DynMixHash(Seed)) {}

	u64 Next()
	{
		State = DynMixHash(State);
		return State;
	}

	float Float()
	{
		return static_cast<float>(Next() >> 40) * (1.f / 16777216.f);
	}

	float Range(float Min, float Max)
	{
		return Min + (Max - Min) * Float();
	}

	u32 Index(u32 Count)
	{
		return Count == 0 ? 0 : static_cast<u32>(Next() % Count);
	}
};

static const SDynWeightedSection* DynPickWeighted(const xr_vector<SDynWeightedSection>& Items, SDynRng& Rng)
{
	float Total = 0.f;
	for (const SDynWeightedSection& Item : Items)
	{
		Total += Item.Weight;
	}
	if (Total <= 0.f)
	{
		return nullptr;
	}
	float Roll = Rng.Float() * Total;
	for (const SDynWeightedSection& Item : Items)
	{
		Roll -= Item.Weight;
		if (Roll <= 0.f)
		{
			return &Item;
		}
	}
	return &Items.back();
}

CDynamicAnomalyManager::CDynamicAnomalyManager(CLevel* OwnerLevel) : Owner(OwnerLevel)
{
	shedule.t_min = 1000;
	shedule.t_max = 1000;
	shedule_register();
}

CDynamicAnomalyManager::~CDynamicAnomalyManager()
{
	shedule_unregister();
}

void CDynamicAnomalyManager::shedule_Update(u32 dt)
{
	ISheduled::shedule_Update(dt);
	if (g_pGameLevel != static_cast<IGame_Level*>(Owner))
	{
		return;
	}

	AccumulatedMs += dt;
	if (AccumulatedMs < Config.Settings().UpdatePeriodMs)
	{
		return;
	}
	AccumulatedMs = 0;

	PROF_EVENT("DynamicAnomalies/Tick");
	Tick();
}

void CDynamicAnomalyManager::OnGameLoaded()
{
	BoundGraph = nullptr;
	SuppressedEpoch = u32(-1);
	EpochSalt = 0;
	SweepEpoch = u32(-1);
	AccumulatedMs = 1u << 30;
}

void CDynamicAnomalyManager::ReloadConfig()
{
	ConfigTried = true;
	MissingConfigReported = false;
	VetoAvailable = true;
	EpochFunctionAvailable = true;
	Config.Load();
	BoundGraph = nullptr;
}

void CDynamicAnomalyManager::UpdateEpochBase(CALifeSimulator& Alife)
{
	CachedSeed = DynMixHash(Config.Settings().Seed ^ static_cast<u64>(Alife.time_manager().start_game_time()));

	const shared_str& Function = Config.Settings().EpochFunction;
	if (Function.size() != 0 && EpochFunctionAvailable)
	{
		luabind::functor<int> Functor;
		if (ai().script_engine().functor(Function.c_str(), Functor))
		{
			EpochBase = static_cast<u32>(Functor());
			EpochFromScript = true;
			return;
		}
		Msg("! [DynamicAnomalies] epoch_function '%s' not found, falling back to game time", Function.c_str());
		EpochFunctionAvailable = false;
	}

	EpochFromScript = false;
	EpochBase = static_cast<u32>(Alife.time_manager().game_time() / 3600000ull);
}

u32 CDynamicAnomalyManager::EpochFor(u32 Vertex) const
{
	if (EpochFromScript)
	{
		return EpochBase + EpochSalt;
	}
	const u32 Hours = Config.Settings().RelocateHours;
	if (Hours == 0)
	{
		return EpochSalt;
	}
	const u64 Phase = DynMixHash(CachedSeed ^ Vertex) % Hours;
	return static_cast<u32>((EpochBase + Phase) / Hours) + EpochSalt;
}

u64 CDynamicAnomalyManager::WorldSeed(CALifeSimulator& Alife) const
{
	return CachedSeed;
}

u32 CDynamicAnomalyManager::TotalObjects() const
{
	u32 Total = 0;
	for (const auto& Pair : Clusters)
	{
		Total += static_cast<u32>(Pair.second.Zones.size() + Pair.second.Artefacts.size());
	}
	return Total;
}

u32 CDynamicAnomalyManager::ClustersOfType(u32 Type) const
{
	u32 Count = 0;
	for (const auto& Pair : Clusters)
	{
		Count += Pair.second.Type == Type ? 1 : 0;
	}
	return Count;
}

void CDynamicAnomalyManager::WriteMarker(CSE_Abstract& Object, const SMarker& Marker, const char* TypeId) const
{
	string1024 Buffer;
	xr_sprintf(Buffer, "[%s]\nvertex=%u\nepoch=%u\ntype=%s\nrole=%c\ncenter=%.2f,%.2f,%.2f\nradius=%.2f\n",
		Config.Settings().ClusterMarker.c_str(), Marker.Vertex, Marker.Epoch, TypeId, Marker.Role,
		Marker.Center.x, Marker.Center.y, Marker.Center.z, Marker.Radius);
	Object.m_ini_string = Buffer;
}

bool CDynamicAnomalyManager::ReadMarker(const char* Text, SMarker& Out) const
{
	const char* Start = strstr(Text, "vertex=");
	if (Start == nullptr)
	{
		return false;
	}
	char Role = 'z';
	const int Parsed = sscanf(Start, "vertex=%u epoch=%u type=%95s role=%c center=%f,%f,%f radius=%f",
		&Out.Vertex, &Out.Epoch, Out.Type, &Role, &Out.Center.x, &Out.Center.y, &Out.Center.z, &Out.Radius);
	Out.Role = Role;
	return Parsed == 8;
}

bool CDynamicAnomalyManager::BindWorld(CALifeSimulator& Alife, const IGameGraph& Graph)
{
	const u32 VertexCount = Graph.header().vertex_count();
	if (BoundGraph == &Graph && States.size() == VertexCount)
	{
		return true;
	}

	Config.Bind(Graph);
	States.assign(VertexCount, SDynVertexState());
	Context.Reset(VertexCount);
	Index.Reset();
	Exclusions.Reset();
	NearVertices.clear();
	Clusters.clear();
	BoundGraph = &Graph;
	UpdateEpochBase(Alife);
	ScanWorldForClusters(Alife, Graph);
	return true;
}

void CDynamicAnomalyManager::ScanWorldForClusters(CALifeSimulator& Alife, const IGameGraph& Graph)
{
	const char* MarkerName = Config.Settings().ClusterMarker.c_str();
	const xr_vector<SDynClusterType>& Types = Config.Clusters();
	xr_vector<CSE_ALifeDynamicObject*> Orphans;

	for (const auto& Entry : Alife.objects().objects())
	{
		CSE_ALifeDynamicObject* Object = Entry.second;
		const char* Custom = Object != nullptr ? Object->m_ini_string.c_str() : nullptr;
		if (Custom == nullptr || strstr(Custom, MarkerName) == nullptr)
		{
			continue;
		}

		SMarker Data;
		if (!ReadMarker(Custom, Data) || !Graph.valid_vertex_id(Data.Vertex))
		{
			continue;
		}

		u32 TypeIndex = u32(-1);
		for (u32 i = 0; i < Types.size(); ++i)
		{
			if (xr_strcmp(Types[i].Id.c_str(), Data.Type) == 0)
			{
				TypeIndex = i;
				break;
			}
		}
		if (TypeIndex == u32(-1))
		{
			Orphans.push_back(Object);
			continue;
		}

		SDynCluster& Cluster = Clusters[Data.Vertex];
		Cluster.Vertex = Data.Vertex;
		Cluster.Epoch = Data.Epoch;
		Cluster.Type = TypeIndex;
		Cluster.LevelId = Graph.vertex(Data.Vertex)->level_id();
		Cluster.Center = Data.Center;
		Cluster.Radius = Data.Radius;
		(Data.Role == 'a' ? Cluster.Artefacts : Cluster.Zones).push_back(Object->ID);

		SDynVertexState& State = States[Data.Vertex];
		State.Epoch = Data.Epoch;
		State.Status = EDynVertexStatus::Realized;
	}

	for (CSE_ALifeDynamicObject* Object : Orphans)
	{
		Alife.release(Object, true);
	}
	if (!Clusters.empty())
	{
		Msg("* [DynamicAnomalies] restored %u clusters from the world", static_cast<u32>(Clusters.size()));
	}
}

void CDynamicAnomalyManager::RefreshNearVertices(const Fvector& ActorPosition)
{
	const u32 Now = Device.dwTimeGlobal;
	const bool Full = Config.Settings().FullLevelGeneration;
	if (!NearVertices.empty() && (Full || (Now - LastNearBuildMs < 5000 && LastNearCenter.distance_to(ActorPosition) < 25.f)))
	{
		return;
	}
	LastNearCenter = ActorPosition;
	LastNearBuildMs = Now;

	const IGameGraph& Graph = ai().game_graph();
	const float Radius = Config.Settings().ActivationRadius;
	if (Full)
	{
		Index.CollectAll(NearVertices);
	}
	else
	{
		Index.Collect(ActorPosition, Radius, NearVertices);
	}

	xr_vector<std::pair<float, u16>> Sorted;
	Sorted.reserve(NearVertices.size());
	for (u16 Vertex : NearVertices)
	{
		const float Distance = Graph.vertex(Vertex)->level_point().distance_to(ActorPosition);
		if (Full || Distance <= Radius)
		{
			Sorted.push_back(std::make_pair(Distance, Vertex));
		}
	}
	std::sort(Sorted.begin(), Sorted.end());
	NearVertices.clear();
	for (const auto& Item : Sorted)
	{
		NearVertices.push_back(Item.second);
	}
}

void CDynamicAnomalyManager::ReleaseCluster(CALifeSimulator& Alife, SDynCluster& Cluster)
{
	auto ReleaseIds = [&](const xr_vector<u16>& Ids)
	{
		for (u16 Id : Ids)
		{
			CSE_ALifeDynamicObject* Object = Alife.objects().object(Id, true);
			if (Object == nullptr || Object->ID_Parent != ALife::INVALID_OBJECT_ID)
			{
				continue;
			}
			Alife.release(Object, true);
		}
	};
	ReleaseIds(Cluster.Artefacts);
	ReleaseIds(Cluster.Zones);
	++Stats.Released;
}

void CDynamicAnomalyManager::MaintainClusters(CALifeSimulator& Alife, const Fvector& ActorPosition, u8 LevelId, bool Draining)
{
	const SDynSettings& Settings = Config.Settings();
	xr_vector<std::pair<u32, bool>> ToRelease;

	for (auto& Pair : Clusters)
	{
		SDynCluster& Cluster = Pair.second;
		bool AnyZone = false;
		for (u16 Id : Cluster.Zones)
		{
			if (Alife.objects().object(Id, true) != nullptr)
			{
				AnyZone = true;
				break;
			}
		}
		if (!AnyZone)
		{
			ToRelease.push_back(std::make_pair(Pair.first, true));
			continue;
		}

		const bool SameLevel = Cluster.LevelId == LevelId;
		const float Distance = SameLevel ? ActorPosition.distance_to(Cluster.Center) : type_max(float);
		if (Draining)
		{
			if (!SameLevel || Distance >= Settings.ReleaseDistance)
			{
				ToRelease.push_back(std::make_pair(Pair.first, false));
			}
			continue;
		}
		if (EpochFor(Cluster.Vertex) != Cluster.Epoch && (!SameLevel || Distance >= Settings.RelocateMinDistance))
		{
			ToRelease.push_back(std::make_pair(Pair.first, false));
		}
	}

	for (const auto& Item : ToRelease)
	{
		auto It = Clusters.find(Item.first);
		if (It == Clusters.end())
		{
			continue;
		}
		ReleaseCluster(Alife, It->second);
		SDynVertexState& State = States[Item.first];
		if (Item.second)
		{
			State.Epoch = It->second.Epoch;
			State.Status = EDynVertexStatus::Empty;
		}
		else
		{
			State = SDynVertexState();
		}
		Clusters.erase(It);
	}
}

void CDynamicAnomalyManager::ReleaseAll(bool HoldUntilNextEpoch)
{
	CALifeSimulator* Alife = ai().get_alife();
	if (Alife == nullptr)
	{
		return;
	}
	for (auto& Pair : Clusters)
	{
		ReleaseCluster(*Alife, Pair.second);
	}
	Clusters.clear();
	States.assign(States.size(), SDynVertexState());
	SuppressedEpoch = HoldUntilNextEpoch ? GlobalEpoch() : u32(-1);
}

void CDynamicAnomalyManager::ForceReroll()
{
	ReleaseAll(false);
	++EpochSalt;
}

bool CDynamicAnomalyManager::PassesVeto(const IGameGraph& Graph, u32 Vertex, const SDynClusterType& Type, const Fvector& Center)
{
	const shared_str& Function = Config.Settings().VetoFunction;
	if (Function.size() == 0 || !VetoAvailable)
	{
		return true;
	}
	luabind::functor<bool> Functor;
	if (!ai().script_engine().functor(Function.c_str(), Functor))
	{
		Msg("! [DynamicAnomalies] veto_function '%s' not found, veto disabled", Function.c_str());
		VetoAvailable = false;
		return true;
	}
	const char* LevelName = Graph.header().level(Graph.vertex(Vertex)->level_id()).name().c_str();
	return Functor(LevelName, Vertex, Center.x, Center.y, Center.z, Type.Id.c_str());
}

void CDynamicAnomalyManager::Tick()
{
	const bool Enabled = g_dynamic_anomalies;
	if (!Enabled && !WasEnabled && Clusters.empty())
	{
		return;
	}

	CALifeSimulator* Alife = ai().get_alife();
	if (Alife == nullptr || !Alife->initialized() || ai().get_game_graph() == nullptr)
	{
		return;
	}
	if (!IsGameTypeSingle() || g_actor == nullptr || Device.dwPrecacheFrame != 0)
	{
		return;
	}
	CActor* Player = Actor();
	if (Player == nullptr || !Player->g_Alive())
	{
		return;
	}

	if (!ConfigTried)
	{
		ConfigTried = true;
		Config.Load();
	}
	if (!Config.IsLoaded())
	{
		if (Enabled && !MissingConfigReported)
		{
			MissingConfigReported = true;
			Msg("! [DynamicAnomalies] section [dynamic_anomalies] with cluster types is missing, system is idle");
		}
		return;
	}

	const IGameGraph& Graph = ai().game_graph();
	const u32 ActorVertex = Player->ai_location().game_vertex_id();
	if (!Graph.valid_vertex_id(ActorVertex))
	{
		return;
	}
	const u8 LevelId = Graph.vertex(ActorVertex)->level_id();
	const Fvector ActorPosition = Player->Position();

	UpdateEpochBase(*Alife);
	BindWorld(*Alife, Graph);
	if (!Index.IsBuilt(LevelId))
	{
		Index.Build(Graph, LevelId);
		NearVertices.clear();
		FreshLevel = true;
		Exclusions.Reset();
	}
	++Stats.Ticks;

	if (!Enabled)
	{
		if (!Clusters.empty())
		{
			MaintainClusters(*Alife, ActorPosition, LevelId, true);
		}
		WasEnabled = false;
		return;
	}
	WasEnabled = true;

	const u32 Now = Device.dwTimeGlobal;
	Exclusions.Refresh(Config, Graph, LevelId, Now, false);
	MaintainClusters(*Alife, ActorPosition, LevelId, false);

	if (!Config.IsLevelAllowed(Graph.header().level(LevelId).name().c_str()) || SuppressedEpoch == GlobalEpoch())
	{
		return;
	}

	RefreshNearVertices(ActorPosition);
	const SDynSettings& Sweep = Config.Settings();
	const bool Fresh = FreshLevel || SweepEpoch != GlobalEpoch();
	u32 Budget = Sweep.FullLevelGeneration ? (Fresh ? u32(-1) : Sweep.SweepBudget) : Sweep.VertexBudget;
	u32 CreateLeft = Sweep.FullLevelGeneration ? (Fresh ? Sweep.InitialSweepClusters : Sweep.SweepClusters) : 1;
	for (u16 Vertex : NearVertices)
	{
		SDynVertexState& State = States[Vertex];
		const u32 Epoch = EpochFor(Vertex);
		if (State.Status == EDynVertexStatus::Realized)
		{
			continue;
		}
		if (State.Epoch == Epoch && State.Status == EDynVertexStatus::Empty)
		{
			continue;
		}
		if (State.Epoch == Epoch && State.Status == EDynVertexStatus::Retry && Now < State.RetryAtMs)
		{
			continue;
		}
		if (Budget == 0)
		{
			break;
		}
		--Budget;

		const EDynRealizeResult Result = Realize(*Alife, Graph, Vertex, Epoch, ActorPosition, LevelId);
		State.Epoch = Epoch;
		if (Result == EDynRealizeResult::Created)
		{
			State.Status = EDynVertexStatus::Realized;
			if (--CreateLeft == 0)
			{
				break;
			}
			continue;
		}
		State.Status = Result == EDynRealizeResult::Empty ? EDynVertexStatus::Empty : EDynVertexStatus::Retry;
		State.RetryAtMs = Now + Config.Settings().RetryMs;
	}
	SweepEpoch = GlobalEpoch();
	FreshLevel = false;
}

EDynRealizeResult CDynamicAnomalyManager::Realize(CALifeSimulator& Alife, const IGameGraph& Graph, u32 Vertex, u32 Epoch, const Fvector& ActorPosition, u8 LevelId)
{
	const SDynSettings& Settings = Config.Settings();
	if (Clusters.size() >= Settings.MaxClusters || TotalObjects() >= Settings.MaxObjects)
	{
		return EDynRealizeResult::Retry;
	}

	SDynRng Rng(WorldSeed(Alife) ^ DynMixHash((static_cast<u64>(Vertex) << 32) | Epoch));
	const float Chance = std::clamp(Settings.VertexClusterChance * g_dynamic_anomalies_density, 0.f, 1.f);
	if (Rng.Float() >= Chance)
	{
		return EDynRealizeResult::Empty;
	}

	const DynTagMask Tags = Context.Get(Config, Graph, Vertex);
	const xr_vector<SDynClusterType>& Types = Config.Clusters();
	xr_vector<float> Weights;
	Weights.reserve(Types.size());
	float TotalWeight = 0.f;
	for (u32 i = 0; i < Types.size(); ++i)
	{
		const SDynClusterType& Candidate = Types[i];
		float Weight = 0.f;
		if ((Tags & Candidate.RequireTags) == Candidate.RequireTags && (Tags & Candidate.ForbidTags) == 0)
		{
			Weight = Candidate.Weight;
			for (const SDynTagWeight& Tag : Candidate.TagWeights)
			{
				if ((Tags & Tag.Tag) != 0)
				{
					Weight *= Tag.Multiplier;
				}
			}
			if (ClustersOfType(i) >= Candidate.MaxClusters)
			{
				Weight = 0.f;
			}
		}
		Weights.push_back(Weight);
		TotalWeight += Weight;
	}
	if (TotalWeight <= 0.f)
	{
		return EDynRealizeResult::Empty;
	}
	float Roll = Rng.Float() * TotalWeight;
	u32 TypeIndex = 0;
	for (u32 i = 0; i < Weights.size(); ++i)
	{
		if (Weights[i] <= 0.f)
		{
			continue;
		}
		TypeIndex = i;
		Roll -= Weights[i];
		if (Roll <= 0.f)
		{
			break;
		}
	}
	const SDynClusterType& Type = Types[TypeIndex];

	const GameGraph::CVertex* HostVertex = Graph.vertex(Vertex);
	Fvector Center = HostVertex->level_point();
	u32 CenterLevelVertex = HostVertex->level_vertex_id();
	IGameGraph::const_spawn_iterator PointBegin, PointEnd;
	Graph.begin_spawn(Vertex, PointBegin, PointEnd);
	const u32 PointCount = static_cast<u32>(PointEnd - PointBegin);
	if (PointCount > 0)
	{
		const GameGraph::CLevelPoint& Point = PointBegin[Rng.Index(PointCount)];
		Center = Point.level_point();
		CenterLevelVertex = Point.level_vertex_id();
	}
	const float ClusterRadius = Rng.Range(Type.ClusterRadiusMin, Type.ClusterRadiusMax);

	if (ActorPosition.distance_to(Center) < Settings.MinActorDistance + ClusterRadius)
	{
		return EDynRealizeResult::Retry;
	}
	if (Exclusions.IsBlocked(Config, Graph, Center, Vertex, ClusterRadius, nullptr))
	{
		++Stats.Rejected;
		return EDynRealizeResult::Retry;
	}
	if (Exclusions.NearStaticAnomaly(Center, Settings.StaticAnomalyClearance + ClusterRadius * 0.5f))
	{
		++Stats.Rejected;
		return EDynRealizeResult::Empty;
	}
	for (const auto& Pair : Clusters)
	{
		const SDynCluster& Other = Pair.second;
		if (Other.LevelId != LevelId)
		{
			continue;
		}
		const float Gap = Center.distance_to(Other.Center) - ClusterRadius - Other.Radius;
		const float Needed = Other.Type == TypeIndex ? Type.SeparationSameType : std::max(Type.SeparationOtherType, Types[Other.Type].SeparationOtherType);
		if (Gap < Needed)
		{
			++Stats.Rejected;
			return EDynRealizeResult::Empty;
		}
	}
	if (!PassesVeto(Graph, Vertex, Type, Center))
	{
		++Stats.Vetoed;
		return EDynRealizeResult::Retry;
	}

	struct SPlaced
	{
		Fvector Ground = {};
		Fvector Position = {};
		u32 LevelVertex = 0;
		u32 GameVertex = 0;
		float Radius = 0.f;
	};
	xr_vector<SPlaced> Placed;
	const ILevelGraph& LevelGraph = ai().level_graph();
	const IGameLevelCrossTable& CrossTable = ai().cross_table();
	const u32 WantedCount = Type.MinCount + (Type.MaxCount > Type.MinCount ? Rng.Index(Type.MaxCount - Type.MinCount + 1) : 0);

	for (u32 Attempt = 0; Attempt < WantedCount * 6 && Placed.size() < WantedCount; ++Attempt)
	{
		const float Angle = Rng.Range(0.f, PI * 2.f);
		const float Distance = ClusterRadius * sqrtf(Rng.Float());
		Fvector Ground = Center;
		Ground.x += cosf(Angle) * Distance;
		Ground.z += sinf(Angle) * Distance;
		const float ZoneRadius = Rng.Range(Type.ZoneRadiusMin, Type.ZoneRadiusMax);
		const bool WantAir = Type.AirChance > 0.f && Rng.Float() < Type.AirChance;
		const float AirHeight = Rng.Range(Type.AirHeightMin, Type.AirHeightMax);

		if (!LevelGraph.valid_vertex_position(Ground))
		{
			continue;
		}
		const u32 LevelVertex = LevelGraph.vertex_id(Ground);
		if (!LevelGraph.valid_vertex_id(LevelVertex))
		{
			continue;
		}
		Ground.y = LevelGraph.vertex_plane_y(LevelVertex, Ground.x, Ground.z);

		bool Free = true;
		for (const SPlaced& Other : Placed)
		{
			Free = Free && Ground.distance_to(Other.Ground) >= Type.Spacing + ZoneRadius + Other.Radius;
		}
		if (!Free)
		{
			continue;
		}
		const u32 GameVertex = CrossTable.vertex(LevelVertex).game_vertex_id();
		if (Exclusions.IsBlocked(Config, Graph, Ground, GameVertex, ZoneRadius, nullptr) || Exclusions.NearStaticAnomaly(Ground, ZoneRadius + 2.f))
		{
			continue;
		}

		SPlaced Item;
		Item.Ground = Ground;
		Item.Position = Ground;
		Item.LevelVertex = LevelVertex;
		Item.GameVertex = GameVertex;
		Item.Radius = ZoneRadius;
		if (WantAir && g_dynamic_anomalies_air)
		{
			float Height = AirHeight;
			Fvector Start = Ground;
			Start.y += 0.5f;
			collide::rq_result Hit;
			if (Level().ObjectSpace.RayPick(Start, Fvector().set(0.f, 1.f, 0.f), Height + 1.f, collide::rqtStatic, Hit, nullptr))
			{
				Height = std::min(Height, std::max(0.f, Hit.range - 1.5f));
			}
			Item.Position.y = Ground.y + Height;
		}
		Placed.push_back(Item);
	}

	if (Placed.size() < std::max<u32>(1, Type.MinCount / 2))
	{
		++Stats.Rejected;
		return EDynRealizeResult::Empty;
	}

	SDynCluster Cluster;
	Cluster.Vertex = Vertex;
	Cluster.Epoch = Epoch;
	Cluster.Type = TypeIndex;
	Cluster.LevelId = LevelId;
	Cluster.Center = Center;
	Cluster.Radius = ClusterRadius;

	SMarker Marker;
	Marker.Vertex = Vertex;
	Marker.Epoch = Epoch;
	Marker.Center = Center;
	Marker.Radius = ClusterRadius;

	xr_vector<u32> SpawnedIndices;
	for (u32 i = 0; i < Placed.size(); ++i)
	{
		const SPlaced& Item = Placed[i];
		const SDynWeightedSection* Pick = DynPickWeighted(Type.Zones, Rng);
		if (Pick == nullptr)
		{
			break;
		}
		CSE_Abstract* Object = Alife.spawn_item(Pick->Section.c_str(), Item.Position, Item.LevelVertex, static_cast<GameGraph::_GRAPH_ID>(Item.GameVertex), ALife::INVALID_OBJECT_ID);
		if (Object == nullptr)
		{
			continue;
		}
		CSE_ALifeAnomalousZone* Zone = Object->cast_anomalous_zone();
		if (Zone == nullptr)
		{
			Msg("! [DynamicAnomalies] section '%s' of cluster type [%s] is not an anomalous zone", Pick->Section.c_str(), Type.Id.c_str());
			Alife.release(Object, true);
			continue;
		}
		if (CSE_ALifeObject* AlifeObject = Object->cast_alife_object())
		{
			AlifeObject->use_ai_locations(false);
		}
		CShapeData::shape_def Shape{};
		Shape.data.sphere.P.set(0.f, 0.f, 0.f);
		Shape.data.sphere.R = Item.Radius;
		Shape.type = CShapeData::cfSphere;
		Zone->assign_shapes(&Shape, 1);
		Zone->m_owner_id = u32(-1);
		Zone->m_space_restrictor_type = RestrictionSpace::eRestrictorTypeNone;

		Marker.Role = 'z';
		WriteMarker(*Object, Marker, Type.Id.c_str());
		Cluster.Zones.push_back(Object->ID);
		SpawnedIndices.push_back(i);
	}

	if (Cluster.Zones.empty())
	{
		return EDynRealizeResult::Empty;
	}

	if (g_dynamic_anomalies_artefacts && Type.ArtefactChance > 0.f && Type.ArtefactMax > 0 && !Type.Artefacts.empty())
	{
		for (u32 Index : SpawnedIndices)
		{
			if (Cluster.Artefacts.size() >= Type.ArtefactMax)
			{
				break;
			}
			if (Rng.Float() >= Type.ArtefactChance)
			{
				continue;
			}
			const SDynWeightedSection* Pick = DynPickWeighted(Type.Artefacts, Rng);
			if (Pick == nullptr)
			{
				break;
			}
			const SPlaced& Item = Placed[Index];
			CSE_Abstract* Artefact = Alife.spawn_item(Pick->Section.c_str(), Item.Ground, Item.LevelVertex, static_cast<GameGraph::_GRAPH_ID>(Item.GameVertex), ALife::INVALID_OBJECT_ID);
			if (Artefact == nullptr)
			{
				continue;
			}
			if (CSE_ALifeItemArtefact* ArtefactItem = smart_cast<CSE_ALifeItemArtefact*>(Artefact))
			{
				ArtefactItem->m_fAnomalyValue = Type.ArtefactAnomalyValue;
			}
			Marker.Role = 'a';
			WriteMarker(*Artefact, Marker, Type.Id.c_str());
			Cluster.Artefacts.push_back(Artefact->ID);
		}
	}

	Msg("* [DynamicAnomalies] cluster [%s] at game vertex %u: %u anomalies, %u artefacts, radius %.1f",
		Type.Id.c_str(), Vertex, static_cast<u32>(Cluster.Zones.size()), static_cast<u32>(Cluster.Artefacts.size()), ClusterRadius);
	Clusters[Vertex] = std::move(Cluster);
	++Stats.Realized;
	return EDynRealizeResult::Created;
}

void CDynamicAnomalyManager::LogStatus() const
{
	Msg("* [DynamicAnomalies] enabled=%d air=%d artefacts=%d density=%.2f config=%d", g_dynamic_anomalies, g_dynamic_anomalies_air, g_dynamic_anomalies_artefacts, g_dynamic_anomalies_density, Config.IsLoaded());
	Msg("* [DynamicAnomalies] epoch=%u (%s) salt=%u suppressed=%d", GlobalEpoch(), EpochFromScript ? "script/surge" : "game time", EpochSalt, SuppressedEpoch == GlobalEpoch());
	Msg("* [DynamicAnomalies] clusters=%u objects=%u  realized=%u released=%u rejected=%u vetoed=%u ticks=%u",
		static_cast<u32>(Clusters.size()), TotalObjects(), Stats.Realized, Stats.Released, Stats.Rejected, Stats.Vetoed, Stats.Ticks);
	Msg("* [DynamicAnomalies] graph vertices on level=%u context cached=%u anchors=%u static anomalies=%u active exclusion rules=%u",
		Index.VertexCount(), Context.CachedCount(), Exclusions.AnchorCount(), Exclusions.StaticCount(), Exclusions.ActiveRuleCount());
}

void CDynamicAnomalyManager::LogClusters() const
{
	const xr_vector<SDynClusterType>& Types = Config.Clusters();
	for (const auto& Pair : Clusters)
	{
		const SDynCluster& Cluster = Pair.second;
		Msg("* [DynamicAnomalies] vertex %u type [%s] epoch %u at (%.1f, %.1f, %.1f) radius %.1f anomalies %u artefacts %u",
			Cluster.Vertex, Cluster.Type < Types.size() ? Types[Cluster.Type].Id.c_str() : "?", Cluster.Epoch,
			Cluster.Center.x, Cluster.Center.y, Cluster.Center.z, Cluster.Radius,
			static_cast<u32>(Cluster.Zones.size()), static_cast<u32>(Cluster.Artefacts.size()));
	}
}
