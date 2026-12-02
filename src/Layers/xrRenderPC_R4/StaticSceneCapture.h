#pragma once

#include "../xrRender/r__dsgraph_structure.h"
#include "StaticGBufferRecorder.h"
#include "../../xrCore/_thread_types.h"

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

	static void Build(Pass& View);
	Pass* Find(IRender_Sector* Sector, const Fmatrix& Transform, const Fvector& Origin,
		const R_dsgraph::StaticGraphOptions& Options) const;
	xr_vector<xr_unique_ptr<Pass>> Passes;
	xr_multimap<u32, Pass*> ByProjection;
	u32 Count = 0;
	u32 Dispatched = 0;
	u32 CameraFrame = u32(-1);
	Fmatrix CameraTransform{};
	xr_task_group ShadowTasks;
};

class StaticSceneCapture
{
public:
	~StaticSceneCapture();
	void Queue(CRender& Renderer);
	void QueueDraw(CRender& Renderer);
	void DiscardDraw() { Recorder.Discard(); }
	bool SubmitDraw(CRender& Renderer, const char*& FallbackReason);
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
		bool RecordGBuffer;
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

	Pass Frames[2][3];
	StaticGBufferRecorder Recorder;
	CPortalTraverser Traverser;
	u32 ReadIndex = 0;
	u64 AdoptedOpaqueRevision = 0;
	CameraInput PendingInput{};
	xrCriticalSection InputLock;
	xr_atomic_u32 Revision{0};
	xr_atomic_u32 OcclusionRevision{0};
	bool HasInput = false;
	bool Building = false;
	bool Stopping = false;
	xr_task_group GraphTasks;
};
