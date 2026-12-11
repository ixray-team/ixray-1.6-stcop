#pragma once

#include "../xrRender/r__dsgraph_structure.h"
#include "../../xrCore/_thread_types.h"
#include <thread>
#include <semaphore>

class CRender;

class ShadowSubspaceCapture
{
public:
	~ShadowSubspaceCapture();
	bool BeginCamera();
	void FinishFrame();
	void Add(CRender& Renderer, IRender_Sector* Sector, const Fmatrix& Transform, const Fvector& Origin, bool Translucent, bool BeforeCalculate = false);
	void Dispatch();
	bool TryAdopt(CRender& Renderer, IRender_Sector* Sector, const Fmatrix& Transform, const Fvector& Origin, bool FinalAttempt);
	void Reset();

private:
	struct Pass
	{
		R_dsgraph::StaticGraphCapture Graph;
		CSector* Sector;
		Fmatrix Transform;
		Fvector Origin;
		float NearPlane;
		bool DrawPortals;
		bool Consumed;
		bool FromCamera;
		xr_atomic_bool Ready{false};
		xr_atomic_u32 Revision{0};
		bool Matches(IRender_Sector* Start, const Fmatrix& Matrix, const Fvector& Position,
			const R_dsgraph::StaticGraphOptions& Options) const;
	};

	void Run();
	Pass* Find(IRender_Sector* Sector, const Fmatrix& Transform, const Fvector& Origin,
		const R_dsgraph::StaticGraphOptions& Options) const;
	xr_vector<xr_unique_ptr<Pass>> Passes;
	xr_multimap<u32, Pass*> ByProjection;
	u32 Count = 0;
	u32 Dispatched = 0;
	u32 CameraFrame = u32(-1);
	Fmatrix CameraTransform{};
	xrCriticalSection QueueLock;
	xr_deque<Pass*> Queue;
	std::counting_semaphore<> Signal{0};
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
