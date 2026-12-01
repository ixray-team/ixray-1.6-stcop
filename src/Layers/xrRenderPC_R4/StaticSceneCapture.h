#pragma once

#include "../xrRender/r__dsgraph_structure.h"
#include "../../xrCore/_thread_types.h"
#include <thread>

class CRender;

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
		bool ForwardHom;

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
