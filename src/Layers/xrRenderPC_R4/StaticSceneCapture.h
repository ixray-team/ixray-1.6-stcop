#pragma once

#include "../xrRender/r__dsgraph_structure.h"
#include "../../xrCore/_thread_types.h"
#include <exception>
#include <thread>

class CRender;
class light;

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

	struct Graph : R_dsgraph::StaticGraphCapture
	{
		struct VisualLifetime
		{
			xr_weak_ptr<u8> Visual;
			xr_weak_ptr<u8> Root;
			ref_shader Shader;
		};

		R_dsgraph::mapMatrixPasses_T MatrixPasses[2];
		R_dsgraph::mapHUD_T ScopeMask;
		xr_vector<CPortalTraverser::StaticRoot> Roots;
		xr_vector<CPortal*> DebugPortals;
		xr_vector<ISpatialShared> Casters;
		xr_hash_map<const dxRender_Visual*, VisualLifetime> Visuals;
		ISpatialShared Spot;
		CSector* Sector = nullptr;
		CFrustum Frustum;
		CFrustum CameraFrustum;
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
	};

	Graph* QueueView(ViewType Type, u32 Index, IRender_Sector* Sector, const Fmatrix& Transform, const Fvector& Origin,
		const R_dsgraph::StaticGraphOptions& Options, ISpatialShared Spot = {});
	Graph* GetView(ViewType Type, u32 Index = 0);
	Graph* GetSpot(const ISpatial* Spatial);
	bool HasQueuedViews() const { return Batches[1 - ReadIndex].Count != 0; }
	void BuildStatic(Graph& Input);
	void FinishDynamic(CRender& Render);
	void Publish();
	void Reset();
	static void ApplyPortals(Graph* Input);
	static bool HasLiveVisual(const dxRender_Visual* Visual);
	static void TrackVisual(dxRender_Visual* Visual);
	static void SetVisualRoot(dxRender_Visual* Root);
	static bool RecordVisual(dxRender_Visual* Visual, const Fmatrix* Transform, bool Ignore);

private:
	struct Batch
	{
		xr_vector<xr_unique_ptr<Graph>> Graphs;
		xr_hash_map<const ISpatial*, Graph*> SpotGraphs;
		u32 Count = 0;
	};

	struct DynamicSubmission
	{
		dxRender_Visual* Visual;
		xr_weak_ptr<u8> Lifetime;
		Fmatrix Transform;
		bool Ignore;
	};
	using Submissions = xr_vector<DynamicSubmission>;
	using CasterCache = xr_hash_map<IRenderable*, Submissions>;
	static thread_local Submissions* Recording;
	static void SubmitCaster(CRender& Render, IRenderable* Renderable, CasterCache& Cache);
	void BuildDynamic(CRender& Render, Graph& Input, CasterCache& Cache);
	CPortalTraverser Traverser;
	Batch Batches[2];
	u32 ReadIndex = 0;
};

class StaticSceneCapture
{
public:
	explicit StaticSceneCapture(CRender& Renderer);
	~StaticSceneCapture();
	void Queue(CRender& Renderer);
	void QueueSubspace(SubspaceCapture::Graph* Graph);
	void FinishSubspaces();
	const CHOM::StaticView* GetReadyOcclusion() const;
	bool Adopt(CRender& Renderer, bool Deferred, bool ZFill, bool SingleSector);
	void FinishFrame(u32 Frame);

private:
	struct CameraInput
	{
		R_dsgraph::StaticGraphOptions Options;
		Fmatrix Transform;
		Fmatrix ZFillTransform;
		float NearPlane;
		u32 Frame;
		CSector* Sector;
		CDB::MODEL* StaticModel;
		bool DetectSector;
		bool SingleSector;
		bool DrawPortals;
		bool ZFill;
		bool Distortion;

		bool Matches(const CameraInput& Other) const;
	};

	struct Pass
	{
		R_dsgraph::StaticGraphCapture Graph;
		const CSector* Sector = nullptr;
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

	Pass Frames[2][3];
	CPortalTraverser Traverser;
	u32 ReadIndex = 0;
	CameraInput PendingInput{};
	xrCriticalSection InputLock;
	xr_atomic_u32 Revision{0};
	xr_atomic_u32 OcclusionRevision{0};
	bool HasInput = false;
	bool CameraQueued = false;
	bool FinalizeSubspaces = false;
	xr_vector<SubspaceCapture::Graph*> StaticJobs;
	std::exception_ptr SubspaceError;
	std::atomic<WorkState> State{WorkState::Idle};
	std::jthread Worker;
};
