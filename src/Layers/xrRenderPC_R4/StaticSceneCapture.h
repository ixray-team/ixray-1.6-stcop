#pragma once

#include "../xrRender/r__dsgraph_structure.h"
#include "../xrRender/SkeletonCustom.h"
#include "../../xrCore/_thread_types.h"
#include "../../xrEngine/Fmesh.h"
#include <thread>

class CRender;
class CSkeletonX;
class light;
class FTreeVisual;
class FTreeVisual_PM;

namespace R_dsgraph
{
	struct CameraStaticDraws
	{
		enum Binding : u8
		{
			BindVertexShader = 1 << 0,
			BindGeometryShader = 1 << 1,
			BindPixelShaders = 1 << 2,
			BindConstants = 1 << 3,
			BindState = 1 << 4,
		};

		struct Group
		{
			SVS* VertexShader;
			gs_type GeometryShader;
			ps_type PixelShader;
			hs_type HullShader;
			ds_type DomainShader;
			R_constant_table* Constants;
			ID3DState* State;
			STextureList* Textures;
			const mapNormalItems* Items;
			u32 FirstLod;
			u8 Bindings;
			int TreeSlot;
			int BaseTextureStage;
			bool PackedMeshes = true;
			u32 FirstTreeBatch = 0;
			u32 TreeBatchCount = 0;
			u32 TreeInstanceCount = 0;
			u32 FirstTreeLod = 0;
			u32 TreeLodCount = 0;
		};

		struct TreeBatch
		{
			FTreeVisual* Tree;
			u32 FirstIndex;
			u32 PrimitiveCount;
			u32 VertexCount;
			u32 FirstInstance;
			u32 InstanceCount;
		};

		struct TreeLod
		{
			FTreeVisual_PM* Tree;
			u32 Index;
		};

		void Build(StaticGraphCapture& Graph, float Start, float End);
		void BuildTreeBatches(Group& DrawGroup);
		void Draw(bool UsePreparedLod) const;
		template<bool ProfileDraws> void DrawGroups(bool UsePreparedLod) const;

		StaticGraphCapture* Source = nullptr;
		float LodStart = 0.f;
		float LodEnd = 0.f;
		xr_vector<Group> Groups;
		xr_vector<float> Lods;
		xr_vector<TreeBatch> TreeBatches;
		xr_vector<TreeLod> TreeLods;
		xr_vector<u32> InstanceIndices;
	};
}

class SubspaceCapture
{
public:
	enum class ViewType
	{
		Sun,
		Rain,
		Reflection,
		Spot
	};

	struct ShadowMeshSnapshot
	{
		ref_geom Geometry;
		u32 BaseVertex = 0;
		u32 VertexCount = 0;
		u32 FirstIndex = 0;
		u32 PrimitiveCount = 0;
		u16 BoneCount = 0;
		xr_shared_ptr<const xr_vector<FSlideWindow>> LodWindows;
	};

	struct ShadowGroupMaterial
	{
		const SVS* VertexShader;
		ID3DPixelShader* PixelShader;
		const dx10State* State;
		STextureList* Textures;
		bool AdditionalStages;
	};

	struct ShadowDraw
	{
		u32 Binding;
		u32 BaseVertex;
		u32 FirstIndex;
		u32 PrimitiveCount;
	};

	struct StaticShadowDrawList
	{
		struct Group
		{
			ShadowGroupMaterial Material;
			const R_dsgraph::mapNormalItems* Items;
			u32 FirstDraw = 0;
			u32 DrawCount = 0;
			u32 FirstBinding = 0;
			u32 BindingCount = 0;
			u32 Vertices = 0;
			u32 Primitives = 0;
			u32 FirstTree = u32(-1);
			bool HasProgressive = false;
		};

		xr_vector<Group> Groups;
		xr_vector<ShadowDraw> Draws;
		xr_vector<const SGeometry*> Geometry;
		xr_vector<Fmatrix> TreeTransforms;
		bool HasProgressive = false;
	};

	struct MatrixShadowDrawList
	{
		struct Group
		{
			ShadowGroupMaterial Material;
			const R_dsgraph::mapMatrixItems* Items;
			u32 FirstDraw = 0;
			u32 DrawCount = 0;
			u32 FirstBinding = 0;
			u32 BindingCount = 0;
			u32 Vertices = 0;
			u32 Primitives = 0;
			u32 ProgressiveDraws = 0;
			bool InvalidRange = false;
		};

		struct Pose
		{
			Fmatrix World;
			xr_shared_ptr<const xr_vector<Fmatrix>> Bones;
			u16 BoneCount;
			const CSkeletonX* Mesh;
		};

		struct Lifetime
		{
			xr_weak_ptr<u8> Visual;
			xr_weak_ptr<u8> Root;
		};

		xr_vector<Group> Groups;
		xr_vector<ShadowDraw> Draws;
		xr_vector<Pose> Poses;
		xr_vector<Lifetime> Visuals;
		xr_vector<const SGeometry*> Geometry;
		bool HasProgressive = false;
	};

	struct Graph : R_dsgraph::StaticGraphCapture
	{
		struct VisualLifetime
		{
			xr_weak_ptr<u8> Visual;
			xr_weak_ptr<u8> Root;
			ref_shader Shader;
			xr_shared_ptr<const xr_vector<Fmatrix>> Pose;
			float Radius;
			ShadowMeshSnapshot ShadowMesh;
		};

		R_dsgraph::mapMatrixPasses_T MatrixPasses[2];
		R_dsgraph::mapHUD_T ScopeMask;
		xr_vector<CPortalTraverser::StaticRoot> Roots;
		xr_vector<CPortal*> DebugPortals;
		R_dsgraph::mapSorted_T StaticSorted;
		R_dsgraph::mapSorted_T StaticEmissive;
		R_dsgraph::mapSorted_T StaticWmark;
		xr_hash_map<IRender_Sector*, xr_vector<CFrustum*>> CasterFrustums;
		xr_hash_map<const dxRender_Visual*, VisualLifetime> Visuals;
		xr_shared_ptr<StaticShadowDrawList> SpotStaticDraws;
		xr_shared_ptr<MatrixShadowDrawList> SpotMatrixDraws;
		float SpotLodStart = 0.0f;
		float SpotLodEnd = 0.0f;
		bool BuildSpotDraws = false;
		bool BuildStaticShadowDraws = false;
		ISpatialShared Spot;
		CSector* Sector = nullptr;
		CFrustum Frustum;
		Fmatrix Transform;
		Fmatrix View;
		Fmatrix Projection;
		Fvector Origin;
		Fvector Direction;
		ViewType Type;
		u32 Index;
		u32 TileSize = 0;
		float NearPlane;
		float DepthRange = 0.f;
		float CoverageSize = 0.f;
		Fvector SunViewDirection;
		float SunViewAspect = 0.f;
		u32 SunPlacement = 0;
		u32 SunCaptureTime = 0;
		bool SeparateTreeShadows = false;
		bool DrawPortals;
		bool DrawStatic;
		bool DrawDynamic;
		bool Decorative = false;
	};

	class GraphScope
	{
	public:
		GraphScope(R_dsgraph_structure& Renderer, Graph* Input);
		~GraphScope();
		GraphScope(const GraphScope&) = delete;
		GraphScope& operator=(const GraphScope&) = delete;

	private:
		R_dsgraph_structure& Renderer;
		Graph* Input;
		Graph* Previous = nullptr;
	};

	Graph* QueueView(ViewType Type, u32 Index, IRender_Sector* Sector, const Fmatrix& Transform, const Fvector& Origin,
		const R_dsgraph::StaticGraphOptions& Options, ISpatialShared Spot = {});
	Graph* GetView(ViewType Type, u32 Index = 0);
	Graph* GetSpot(const ISpatial* Spatial);
	bool HasQueuedViews() const { return WriteBatch.Count != 0; }
	bool CanQueueViews() const { return !Sealed; }
	void ReuseSunViews() { KeepSun = true; }
	void Seal() { Sealed = true; }
	void BuildStatic(Graph& Input);
	static void BuildStatic(Graph& Input, CPortalTraverser& Traverser);
	void QueuePose(IRenderVisual* Visual);
	void CalculatePoses();
	void CommitPoses();
	void StageViews();
	void SubmitCasters(Fvector Camera, float Fov);
	void PrepareDynamics(const xr_vector<ISpatialShared>& Scene, const xr_vector<ISpatialShared>& Camera, bool ActorShadow);
	void CaptureDynamics(bool Enabled);
	void CaptureSunActor(bool Enabled);
	bool HasSunActor(const Graph& View) const;
	bool DrawSunActor(R_dsgraph_structure& Renderer, const Graph& View);
	void DrawSunActorSorted(R_dsgraph_structure& Renderer);
	void Publish();
	void Reset();
	static void ApplyPortals(Graph* Input);
	static bool HasLiveVisual(const dxRender_Visual* Visual);
	static const xr_vector<Fmatrix>* GetDrawPose(const dxRender_Visual* Visual);
	static float GetDrawRadius(const dxRender_Visual& Visual);
	static bool IsDrawing();
	static void InvalidateDrawnSpotList();
	static void InvalidateDrawnSpotMatrixList();

private:
	struct VisualSnapshot
	{
		dxRender_Visual* Visual;
		xr_weak_ptr<u8> Lifetime;
		Fsphere Sphere;
		ref_shader Shader;
		xr_shared_ptr<const xr_vector<Fmatrix>> Pose;
		xr_vector<xr_shared_ptr<const VisualSnapshot>> Children;
		xr_shared_ptr<const VisualSnapshot> Lod;
		ShadowMeshSnapshot ShadowMesh;
		bool Particle = false;
		bool HudParticle = false;
	};

	struct CasterSnapshot
	{
		struct Draw
		{
			xr_shared_ptr<const VisualSnapshot> Visual;
			Fmatrix Transform;
		};

		Fsphere Sphere;
		xr_vector<Draw> Draws;
	};
	using VisualCache = xr_hash_map<dxRender_Visual*, xr_shared_ptr<const VisualSnapshot>>;

	struct Batch
	{
		xr_unique_ptr<Graph>& Append()
		{
			if (Count == Graphs.size())
			{
				Graphs.push_back(xr_make_unique<Graph>());
			}
			return Graphs[Count++];
		}

		xr_vector<xr_unique_ptr<Graph>> Graphs;
		xr_hash_map<const ISpatial*, Graph*> SpotGraphs;
		u32 Count = 0;
	};

	static void BuildSpotStaticDraws(Graph& Input);
	static void BuildSpotMatrixDraws(Graph& Input);
	static void FinishDynamicView(Graph& Input);
	void ClearSunActorGraph();
	void CaptureCaster(IRenderable& Renderable, CasterSnapshot& Caster, VisualCache& Visuals);
	xr_shared_ptr<const VisualSnapshot> SnapshotVisual(VisualCache& Write, dxRender_Visual& Visual);
	static void CollectVisual(Graph& Graph, const VisualSnapshot& Visual, const CasterSnapshot::Draw& Draw,
		const R_dsgraph::StaticGraphOptions& Options, const xr_shared_ptr<const xr_vector<Fmatrix>>& Pose);
	CPortalTraverser Traverser;
	// Static traversal can fill WriteBatch while the game task prepares the
	// sealed views and the renderer consumes the previous complete batch.
	Batch ReadBatch;
	Batch WriteBatch;
	Batch StagedBatch;
	bool Staged = false;
	bool StagedKeepSun = false;
	void PublishBatch(Batch& Next, bool ReuseSun);
	void FreezeCasters(const xr_vector<ISpatialShared>& Scene, const xr_vector<ISpatialShared>& Camera, bool ActorShadow);
	xr_vector<Graph*> Targets;
	xr_vector<xr_unique_ptr<Graph>> DynamicBack;
	CasterSnapshot SunActor{};
	CasterSnapshot NextActor{};
	xr_hash_map<IRenderable*, CasterSnapshot> FrozenCasters;
	xr_vector<xr_vector<const CasterSnapshot*>> ViewCasters;
	struct ShadowPose
	{
		CKinematics* Bones;
		xr_weak_ptr<u8> Lifetime;
		bool Matrices = false;
		bool Published = false;
		xr_shared_ptr<CKinematics::RenderPose> Pose;
	};
	xr_vector<ShadowPose> ShadowPoses;
	VisualCache SunActorVisuals;
	Graph SunActorGraph;
	bool Sealed = false;
	bool KeepSun = false;
};

class StaticSceneCapture
{
public:
	explicit StaticSceneCapture(CRender& Renderer);
	~StaticSceneCapture();
	void Queue(CRender& Renderer);
	void QueueSubspace(SubspaceCapture::Graph* Graph);
	bool StaticJobsReady() const { return PendingStaticJobs.load(std::memory_order_acquire) == 0; }
	const CHOM::StaticView* GetReadyOcclusion();
	bool Adopt(CRender& Renderer, bool Deferred, bool SingleSector);
	void TryPublish();

private:
	struct CameraInput
	{
		R_dsgraph::StaticGraphOptions Options;
		Fmatrix Transform;
		Fvector Direction;
		Fvector Up;
		float Aspect;
		float NearPlane;
		float LodStart;
		float LodEnd;
		u32 Frame;
		CSector* Sector;
		CDB::MODEL* StaticModel;
		bool DetectSector;
		bool SingleSector;
		bool DrawPortals;
		bool Distortion;
		bool PrepareDraws;

		bool Matches(const CameraInput& Other) const;
	};

	struct Pass
	{
		R_dsgraph::StaticGraphCapture Graph;
		const CSector* Sector = nullptr;
		xr_vector<const CPortal*> PortalPath;
		bool Ready = false;
		bool Consumed = false;
	};

	void Build(CRender& Renderer, CameraInput Input, u32 Version);
	void Run(CRender& Renderer);
	void WakeWorker();

	enum class WorkState : u32
	{
		Idle,
		Pending,
		Stopped
	};

	enum PassIndex : u32
	{
		DeferredPass,
		ForwardPass,
		PassCount
	};

	Pass Frames[2][PassCount];
	R_dsgraph::CameraStaticDraws OpaqueDraws[2];
	CPortalTraverser Traverser;
	u32 ReadIndex = 0;
	CameraInput PendingInput{};
	CameraInput ActiveInput{};
	CameraInput PublishedInput{};
	xrCriticalSection InputLock;
	xr_atomic_u32 Revision{0};
	xr_atomic_u32 OcclusionRevision{0};
	bool CameraQueued = false;
	bool WorldReady = false;
	xr_atomic_u32 PendingStaticJobs{0};
	xr_vector<SubspaceCapture::Graph*> StaticJobs;
	std::atomic<WorkState> State{WorkState::Idle};
	std::jthread Worker;
};
