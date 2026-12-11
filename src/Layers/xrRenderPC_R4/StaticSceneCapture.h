#pragma once

#include "../xrRender/r__dsgraph_structure.h"
#include "../../xrCore/_thread_types.h"
#include <exception>
#include <thread>
#include <semaphore>

class CRender;
class light;

class SubspaceCapture
{
public:
	struct Graph : R_dsgraph::StaticGraphQueues
	{
		R_dsgraph::mapMatrixPasses_T MatrixPasses[2];
		R_dsgraph::mapHUD_T ScopeMask;
		xr_vector<CPortalTraverser::StaticRoot> Roots;
		xr_vector<CPortal*> DebugPortals;
		R_dsgraph::StaticGraphOptions Options;
		CSector* Sector = nullptr;
		CFrustum Frustum;
		Fmatrix Transform;
		Fvector Origin;
		CObject* Ignore = nullptr;
		const light* DecorativeLight = nullptr;
		bool Dynamic = false;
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

	~SubspaceCapture();
	Graph* QueueView(IRender_Sector* Sector, const Fmatrix& Transform, const Fvector& Origin,
		const R_dsgraph::StaticGraphOptions& Options, bool Dynamic = false, CObject* Ignore = nullptr,
		const light* DecorativeLight = nullptr);
	bool Start(CRender& Renderer);
	void Wait();
	void FinishFrame();
	void Reset();
	static void ApplyPortals(Graph* Input);

private:
	void Run();
	void CollectQueued();
	void Build(Graph& Input);
	CPortalTraverser Traverser;
	R_dsgraph::StaticGraphCapture PortalCapture;
	xr_vector<xr_unique_ptr<Graph>> Graphs;
	u32 Count = 0;
	u32 Collected = 0;
	CFrustum CameraFrustum;
	CRender* Renderer = nullptr;
	bool Pending = false;
	std::exception_ptr BuildError;
	std::binary_semaphore Begin{0};
	std::binary_semaphore Done{0};
	std::jthread Worker;
};

class StaticSceneCapture
{
public:
	explicit StaticSceneCapture(CRender& Renderer);
	~StaticSceneCapture();
	void Queue(CRender& Renderer);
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
	std::atomic<WorkState> State{WorkState::Idle};
	std::jthread Worker;
};
