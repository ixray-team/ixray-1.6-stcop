#include "stdafx.h"
#include "StaticSceneCapture.h"
#include "../../xrEngine/Environment.h"
#include "../xrRender/FBasicVisual.h"
#include <algorithm>
#include <cstring>
#include <tuple>

using namespace R_dsgraph;

template <class Queue>
static void ClearStaticQueue(Queue& Value)
{
	if constexpr (requires { Value.mapCS; })
	{
		ClearStaticQueue(Value.mapCS);
	}
	else
	{
		if constexpr (requires { typename Queue::TNode; })
		{
			for (auto& Node : Value)
			{
				ClearStaticQueue(Node.val);
			}
		}
		Value.clear();
	}
}

static void ClearStaticGraph(StaticGraphCapture& Graph)
{
	for (auto& Priority : Graph.mapNormalPasses)
	{
		for (auto& PassGraph : Priority)
		{
			ClearStaticQueue(PassGraph);
		}
	}
	Graph.mapSorted.clear();
	Graph.mapLOD.clear();
	Graph.mapDistort.clear();
	Graph.mapWmark.clear();
	Graph.mapEmissive.clear();
	Graph.Seen.clear();
	Graph.Visibility.clear();
	Graph.StaticCount = 0;
}

template <class Queue>
static void AdoptSortedStaticQueue(Queue& Destination, Queue& Source)
{
	for (const auto& Node : Source)
	{
		auto Item = Node.val;
		const float Distance = Device.vCameraPosition.distance_to_sqr(Item.pVisual->vis.sphere.P) + EPS;
		Item.ssa *= Node.key / Distance;
		Destination.insertInAnyWay(Distance, Item);
	}
	Source.clear();
}

bool R_dsgraph_structure::CanAdoptStaticGraph()
{
	for (u32 Priority = 0; Priority < 2; ++Priority)
	{
		if (pmask[Priority])
		{
			for (auto& Pass : mapNormalPasses[Priority])
			{
				if (Pass.size() != 0)
				{
					return false;
				}
			}
		}
	}
	return true;
}

void R_dsgraph_structure::AdoptStaticGraph(StaticGraphCapture& Capture)
{
	VERIFY(CanAdoptStaticGraph());
	for (u32 Priority = 0; Priority < 2; ++Priority)
	{
		for (u32 Pass = 0; Pass < SHADER_PASSES_MAX; ++Pass)
		{
			if (Capture.mapNormalPasses[Priority][Pass].size() != 0)
			{
				mapNormalPasses[Priority][Pass].swap(Capture.mapNormalPasses[Priority][Pass]);
			}
		}
	}

	AdoptSortedStaticQueue(mapSorted, Capture.mapSorted);
	AdoptSortedStaticQueue(mapLOD, Capture.mapLOD);
	AdoptSortedStaticQueue(mapDistort, Capture.mapDistort);
	AdoptSortedStaticQueue(mapWmark, Capture.mapWmark);
	AdoptSortedStaticQueue(mapEmissive, Capture.mapEmissive);
	for (auto* Visual : Capture.Seen)
	{
		Visual->vis.marker = marker;
	}
	counter_S += Capture.StaticCount;
}

ShadowSubspaceCapture::~ShadowSubspaceCapture()
{
	Reset();
}

bool ShadowSubspaceCapture::BeginCamera()
{
	if (CameraFrame == Device.dwFrame && std::memcmp(&CameraTransform, &Device.mFullTransform, sizeof(Fmatrix)) == 0)
	{
		return false;
	}
	CameraFrame = Device.dwFrame;
	CameraTransform = Device.mFullTransform;
	return true;
}

void ShadowSubspaceCapture::FinishFrame()
{
	for (u32 Index = 0; Index < Dispatched; ++Index)
	{
		Passes[Index]->Revision.fetch_add(1, std::memory_order_relaxed);
	}
	if (Dispatched)
	{
		ShadowTasks.wait();
	}
	Count = 0;
	Dispatched = 0;
	ByProjection.clear();
	CameraFrame = u32(-1);
}

void ShadowSubspaceCapture::Reset()
{
	FinishFrame();
	Passes.clear();
}

bool ShadowSubspaceCapture::Pass::Matches(IRender_Sector* Start, const Fmatrix& Matrix, const Fvector& Position,
	const StaticGraphOptions& Options) const
{
	const auto& Saved = Graph.Options;
	return !Consumed && Sector == Start && Graph.Frame == Device.dwFrame &&
		std::memcmp(&Transform, &Matrix, sizeof(Matrix)) == 0 && std::memcmp(&Origin, &Position, sizeof(Position)) == 0 &&
		NearPlane == Device.fViewportNear && DrawPortals == bool(psGameFlags.test(rsDrawPortals)) &&
		std::memcmp(&Saved.Camera, &Options.Camera, sizeof(Fvector)) == 0 &&
		Saved.Fov == Options.Fov && Saved.FogDistance == Options.FogDistance &&
		Saved.Discard == Options.Discard && Saved.LodA == Options.LodA && Saved.LodB == Options.LodB &&
		Saved.OptimizationLevel == Options.OptimizationLevel && Saved.OptimizeShadows == Options.OptimizeShadows &&
		Saved.Distortion == Options.Distortion && Saved.ClearBB == Options.ClearBB &&
		std::ranges::equal(Saved.PassMask, Options.PassMask);
}

ShadowSubspaceCapture::Pass* ShadowSubspaceCapture::Find(IRender_Sector* Sector, const Fmatrix& Transform,
	const Fvector& Origin, const StaticGraphOptions& Options) const
{
	const auto [Begin, End] = ByProjection.equal_range(crc32(&Transform, sizeof(Transform)));
	for (auto It = Begin; It != End; ++It)
	{
		if (It->second->Matches(Sector, Transform, Origin, Options))
		{
			return It->second;
		}
	}
	return nullptr;
}

void ShadowSubspaceCapture::Add(CRender& Renderer, IRender_Sector* Sector, const Fmatrix& Transform, const Fvector& Origin, bool Translucent, bool BeforeCalculate)
{
	if (!Sector || !psDeviceFlags.test(rsDrawStatic))
	{
		return;
	}
	const auto Options = Renderer.GetShadowSubspaceOptions(Translucent, BeforeCalculate);
	if (Find(Sector, Transform, Origin, Options))
	{
		return;
	}
	if (Count == Passes.size())
	{
		Passes.push_back(xr_make_unique<Pass>());
	}
	auto& View = *Passes[Count++];
	View.Sector = static_cast<CSector*>(Sector);
	View.Transform = Transform;
	View.Origin = Origin;
	View.NearPlane = Device.fViewportNear;
	View.DrawPortals = psGameFlags.test(rsDrawPortals);
	View.Graph.Frame = Device.dwFrame;
	View.Graph.Revision = &View.Revision;
	View.Graph.ExpectedRevision = View.Revision.load(std::memory_order_relaxed);
	View.Graph.Options = Options;
	View.Consumed = false;
	View.FromCamera = BeforeCalculate;
	View.Ready.store(false, std::memory_order_relaxed);
	ByProjection.emplace(crc32(&Transform, sizeof(Transform)), &View);
	if (BeforeCalculate && Dispatched == 0)
	{
		Dispatch();
	}
}

void ShadowSubspaceCapture::Dispatch()
{
	while (Dispatched < Count)
	{
		Pass* Item = Passes[Dispatched++].get();
		ShadowTasks.run([Item] { Build(*Item); });
	}
}

void ShadowSubspaceCapture::Build(Pass& View)
{
	if (View.Graph.Cancelled() || g_AppInfo.IsPrimaryThread())
	{
		return;
	}
	PROF_START_THREAD("X-Ray Shadow Geometry");
	{
		PROF_EVENT("Render.ShadowSubspace.add_static");
#ifdef IXRAY_PROFILER
		OPTICK_TAG("Device frame", View.Graph.Frame);
		OPTICK_TAG("Camera dispatch", u32(View.FromCamera));
#endif
		ClearStaticGraph(View.Graph);
		CPortalTraverser Traverser;
		CFrustum Frustum;
		Frustum.CreateFromMatrix(View.Transform, FRUSTUM_P_ALL & ~FRUSTUM_P_NEAR);
		Traverser.TraverseStatic(View.Sector, Frustum, View.Transform, View.NearPlane, View.DrawPortals, View.Graph, View.Origin, 0);
		for (const auto& Root : Traverser.StaticRoots)
		{
			if (View.Graph.Cancelled())
			{
				break;
			}
			R_dsgraph_structure::CaptureStaticRoot(Root.Visual, Root.Frustum, View.Graph);
		}
	}
	PROF_STOP_THREAD();
	View.Ready.store(true, std::memory_order_release);
}

bool ShadowSubspaceCapture::TryAdopt(CRender& Renderer, IRender_Sector* Sector, const Fmatrix& Transform, const Fvector& Origin, bool FinalAttempt)
{
	const auto Options = Renderer.GetShadowSubspaceOptions(Renderer.pmask[1]);
	Pass* Found = Find(Sector, Transform, Origin, Options);
	if (!Found)
	{
		return false;
	}
	auto& View = *Found;
	if (!View.Ready.load(std::memory_order_acquire))
	{
		if (FinalAttempt)
		{
			View.Consumed = true;
			View.Revision.fetch_add(1, std::memory_order_relaxed);
		}
		return false;
	}
	View.Consumed = true;
	if (Renderer.val_feedback || !Renderer.CanAdoptStaticGraph() ||
		View.Graph.Options.Distortion != bool(Renderer.o.distortion) ||
		!std::ranges::equal(View.Graph.Options.PassMask, Renderer.pmask))
	{
		return false;
	}
	// A light visibility query can premark static casters for this pass.
	if (std::ranges::any_of(View.Graph.Seen, [&](const auto* Visual) { return Visual->vis.marker == Renderer.marker; }))
	{
		return false;
	}
	Renderer.AdoptStaticGraph(View.Graph);
	return true;
}

StaticSceneCapture::~StaticSceneCapture()
{
	{
		xrCriticalSectionGuard Guard(&InputLock);
		Revision.fetch_add(1, std::memory_order_relaxed);
		Stopping = true;
	}
	GraphTasks.wait();
}

bool StaticSceneCapture::CameraInput::Matches(const CameraInput& Other) const
{
	const auto Settings = [](const CameraInput& Input)
	{
		const auto& Options = Input.Options;
		return std::tie(Input.Frame, Input.Sector, Input.StaticModel, Input.DetectSector, Input.SingleSector, Input.DrawPortals,
			Input.NearPlane, Input.ZFill, Input.RecordGBuffer, Input.Distortion, Options.Fov, Options.FarPlane,
			Options.FogDistance, Options.FullDetailScale, Options.OptimizationLevel, Options.OptimizeShadows,
			Options.Discard, Options.LodA, Options.LodB, Options.DetailRange);
	};
	return Settings(*this) == Settings(Other) &&
		Options.Camera.similar(Other.Options.Camera, EPS_S) &&
		std::memcmp(&Transform, &Other.Transform, sizeof(Transform)) == 0 &&
		(!ZFill || std::memcmp(&ZFillTransform, &Other.ZFillTransform, sizeof(ZFillTransform)) == 0);
}

void StaticSceneCapture::Queue(CRender& Renderer)
{
	PROF_EVENT("Render.StaticScene.Queue");
	CameraInput Input{};
	Input.Options = Renderer.GetStaticGraphOptions();
	Input.Transform = Device.mFullTransform;
	Input.NearPlane = Device.fViewportNear;
	Input.Frame = Device.dwFrame;
	Input.Sector = Renderer.pLastSector;
	Input.StaticModel = g_pGameLevel->ObjectSpace.GetStaticModel();
	Input.DetectSector = !Input.Sector || !Renderer.vLastCameraPos.similar(Input.Options.Camera, EPS_S);
	Input.SingleSector = Renderer.Sectors.size() == 1;
	Input.DrawPortals = psGameFlags.test(rsDrawPortals);
	Input.ZFill = ps_r2_ls_flags.test(R2FLAG_ZFILL);
	Input.RecordGBuffer = ps_r2_ls_flags.test(R2FLAG_EXP_SPLIT_SCENE);
	Input.Distortion = Renderer.o.distortion_enabled;
	if (Input.ZFill)
	{
		Fmatrix Projection;
		Projection.build_projection(deg2rad(Input.Options.Fov), Device.fASPECT, Input.NearPlane,
			ps_r2_zfill * Input.Options.FarPlane);
		Input.ZFillTransform.mul(Projection, Device.mView);
	}

	xrCriticalSectionGuard Guard(&InputLock);
	if (HasInput && PendingInput.Matches(Input))
	{
		return;
	}
	PendingInput = Input;
	HasInput = true;
	Revision.fetch_add(1, std::memory_order_relaxed);
	if (!Building)
	{
		Building = true;
		GraphTasks.run([this, &Renderer]
		{
			// A task-group join after Present can help finish a pending graph on the caller.
			if (g_AppInfo.IsPrimaryThread())
			{
				Run(Renderer);
				return;
			}
			PROF_START_THREAD("X-Ray Static Geometry");
			{
				PROF_EVENT("Render.StaticScene.BuildGraph.Worker");
				Run(Renderer);
			}
			PROF_STOP_THREAD();
		});
	}
}

void StaticSceneCapture::Run(CRender& Renderer)
{
	for (;;)
	{
		CameraInput Input;
		u32 Version;
		{
			xrCriticalSectionGuard Guard(&InputLock);
			if (Stopping)
			{
				return;
			}
			Input = PendingInput;
			Version = Revision.load(std::memory_order_relaxed);
		}
		Build(Renderer, Input, Version);
		xrCriticalSectionGuard Guard(&InputLock);
		if (Stopping)
		{
			return;
		}
		if (Version == Revision.load(std::memory_order_relaxed))
		{
			Building = false;
			return;
		}
	}
}

void StaticSceneCapture::Build(CRender& Renderer, CameraInput Input, u32 Version)
{
	PROF_EVENT("Render.StaticScene.BuildGraph");
#ifdef IXRAY_PROFILER
	OPTICK_TAG("Device frame", Input.Frame);
#endif
	auto& Output = Frames[1 - ReadIndex];
	for (auto& Pass : Output)
	{
		Pass.Ready = false;
		Pass.Consumed = false;
	}

	if (Input.DetectSector && Input.StaticModel)
	{
		if (auto* Sector = static_cast<CSector*>(Renderer.detectLastSector(Input.Options.Camera, Input.StaticModel)))
		{
			Input.Sector = Sector;
		}
	}
	if (!Input.Sector || Version != Revision.load(std::memory_order_relaxed))
	{
		return;
	}

	CFrustum Frustum;
	Frustum.CreateFromMatrix(Input.Transform, FRUSTUM_P_LRTB | FRUSTUM_P_FAR);
	auto& Occlusion = Output[1].Graph.Occlusion;
	{
		PROF_EVENT("Render.StaticScene.HOM");
		Renderer.HOM.CaptureStaticView(Occlusion, Frustum, Input.Transform, Input.Options.Camera, Input.Frame);
	}
	OcclusionRevision.store(Version, std::memory_order_release);
	for (u32 Index = Input.ZFill ? 0u : 1u; Index < 3; ++Index)
	{
		auto& Pass = Output[Index];
		auto& Graph = Pass.Graph;
		Graph.Revision = &Revision;
		Graph.ExpectedRevision = Version;
		if (Graph.Cancelled())
		{
			return;
		}

		PROF_EVENT("Render.StaticScene.CollectStatic");
#ifdef IXRAY_PROFILER
		OPTICK_TAG("Target frame", Input.Frame + 1);
		OPTICK_TAG("Graph pass", Index);
#endif
		Graph.Frame = Input.Frame;
		Graph.Options = Input.Options;
		Graph.Options.Phase = Index == 0 ? CRender::PHASE_SMAP : CRender::PHASE_NORMAL;
		Graph.Options.PassMask[0] = Index != 2;
		Graph.Options.PassMask[1] = Index == 2;
		Graph.Options.PassMask[2] = Index == 1;
		Graph.Options.Distortion = Index == 2 && Input.Distortion;
		if (Index != 1)
		{
			if (Occlusion.Enabled)
			{
				Graph.Occlusion = Occlusion;
			}
			else
			{
				Graph.Occlusion.Enabled = false;
			}
		}

		Pass.Sector = Input.Sector;
		const auto& Previous = Frames[ReadIndex][Index];
		Graph.Previous = Previous.Ready && Previous.Graph.Frame == Input.Frame - 1 &&
			Previous.Sector == Pass.Sector ? &Previous.Graph : nullptr;
		VERIFY(Graph.Previous != &Graph);
		ClearStaticGraph(Graph);

		if (Input.SingleSector)
		{
			R_dsgraph_structure::CaptureStaticRoot(Input.Sector->root(), Frustum, Graph);
		}
		else
		{
			if (Index != 2)
			{
				auto& Transform = Index == 0 ? Input.ZFillTransform : Input.Transform;
				Traverser.TraverseStatic(Input.Sector, Frustum, Transform, Input.NearPlane, Input.DrawPortals, Graph,
					Input.Options.Camera, CPortalTraverser::VQ_SSA | CPortalTraverser::VQ_FADE | CPortalTraverser::VQ_HOM);
			}
			for (const auto& Root : Traverser.StaticRoots)
			{
				if (Graph.Cancelled())
				{
					return;
				}
				R_dsgraph_structure::CaptureStaticRoot(Root.Visual, Root.Frustum, Graph);
			}
		}
		Pass.Ready = !Graph.Cancelled();
		if (Index == 1 && Pass.Ready && Input.RecordGBuffer)
		{
			Recorder.CaptureGraph(Graph);
		}
	}
}

const CHOM::StaticView* StaticSceneCapture::GetReadyOcclusion() const
{
	VERIFY(g_AppInfo.IsPrimaryThread());
	if (!HasInput || PendingInput.Frame != Device.dwFrame ||
		std::memcmp(&PendingInput.Transform, &Device.mFullTransform, sizeof(Fmatrix)) != 0 ||
		!PendingInput.Options.Camera.similar(Device.vCameraPosition, EPS_S) ||
		OcclusionRevision.load(std::memory_order_acquire) != Revision.load(std::memory_order_relaxed))
	{
		return nullptr;
	}
	// The primary thread has queued the final camera for this frame. Its revision pins the completed HOM view.
	return &Frames[1 - ReadIndex][1].Graph.Occlusion;
}

bool StaticSceneCapture::Adopt(CRender& Renderer, bool Deferred, bool ZFill, bool SingleSector)
{
	PROF_EVENT("Render.StaticScene.Adopt");
	auto& Input = Frames[ReadIndex][ZFill ? 0 : Deferred ? 1 : 2];
	const auto& Options = Input.Graph.Options;
	if (!Input.Ready || Input.Consumed || Input.Graph.Frame != Device.dwFrame - 1 ||
		Input.Sector != Renderer.pLastSector || Options.Phase != Renderer.phase ||
		Options.Distortion != bool(Renderer.o.distortion) || Input.Graph.Occlusion.Enabled != Renderer.HOM.IsEnabled() ||
		Options.OptimizationLevel != opt_static || Options.OptimizeShadows != bool(ps_r__common_flags.test(RFLAG_OPT_SHAD_GEOM)) ||
		Options.FullDetailScale != ps_r1_full_detail_distance_scale ||
		!std::ranges::equal(Options.PassMask, Renderer.pmask) || !Renderer.CanAdoptStaticGraph())
	{
		return false;
	}
#ifdef IXRAY_PROFILER
	OPTICK_TAG("Graph frame", Input.Graph.Frame);
#endif

	if (SingleSector)
	{
		Renderer.set_Frustum(&Renderer.ViewBase);
	}
	else if (!PortalTraverser.r_sectors.empty())
	{
		auto& Frustums = static_cast<CSector*>(PortalTraverser.r_sectors.back())->r_frustums;
		Renderer.set_Frustum(&Frustums.back());
	}
	Renderer.AdoptStaticGraph(Input.Graph);
	Input.Consumed = true;
	if (Deferred && !ZFill)
	{
		AdoptedOpaqueRevision = Renderer.OpaqueRevision;
	}
	return true;
}

void StaticSceneCapture::QueueDraw(CRender& Renderer)
{
	auto& Pass = Frames[ReadIndex][1];
	if (ps_r2_ls_flags.test(R2FLAG_EXP_SPLIT_SCENE) && Pass.Ready && !Pass.Consumed &&
		Pass.Graph.Frame == Device.dwFrame - 1 && !Renderer.m_bFirstFrameAfterReset)
	{
		Recorder.Queue(*Renderer.Target);
	}
}

bool StaticSceneCapture::SubmitDraw(CRender& Renderer, const char*& FallbackReason)
{
	auto& Pass = Frames[ReadIndex][1];
	if (!Pass.Consumed || Pass.Graph.Frame != Device.dwFrame - 1)
	{
		FallbackReason = "Previous opaque graph not adopted";
		return false;
	}
	if (Renderer.OpaqueRevision != AdoptedOpaqueRevision)
	{
		FallbackReason = "Opaque geometry added after adoption";
		return false;
	}
	if (!Recorder.Submit(*Renderer.Target, FallbackReason))
	{
		return false;
	}
	// The graph builder clears these queues when it reuses this slot.
	for (u32 Index = 0; Index < SHADER_PASSES_MAX; ++Index)
	{
		Renderer.mapNormalPasses[0][Index].swap(Pass.Graph.mapNormalPasses[0][Index]);
	}
	return true;
}

void StaticSceneCapture::FinishFrame(u32 Frame)
{
	Recorder.FinishFrame();
	if (!HasInput)
	{
		return;
	}

	PROF_EVENT("Render.StaticScene.Publish");
	{
		PROF_EVENT("Render.StaticScene.Wait");
		GraphTasks.wait();
	}
	for (auto& Pass : Frames[1 - ReadIndex])
	{
		Pass.Graph.Previous = nullptr;
		if (Pass.Ready && Pass.Graph.Frame == Frame)
		{
			for (const auto& [Visual, Result] : Pass.Graph.Visibility)
			{
				if (Result.TestedFrame == Frame && Visual->hom_tested < Frame)
				{
					Visual->hom_tested = Result.TestedFrame;
					Visual->hom_frame = Result.NextFrame;
				}
			}
		}
	}
	ReadIndex = 1 - ReadIndex;
	if (Frames[ReadIndex][1].Ready && PendingInput.RecordGBuffer)
	{
		Recorder.PublishGraph(Frame);
	}
	HasInput = false;
}

void CRender::OnCameraUpdated(bool FinalView)
{
	if (!Device.b_is_Active || Device.dwPrecacheFrame || !b_loaded || Sectors.empty() ||
		!g_pGameLevel || !g_pGameLevel->bReady || !g_pGamePersistent || !g_pGamePersistent->Environment().CurrentEnv ||
		!psDeviceFlags.test(rsDrawStatic) || psDeviceFlags.test(rsClearBB) || val_feedback ||
		(g_pGamePersistent->m_pMainMenu && g_pGamePersistent->m_pMainMenu->CanSkipSceneRendering()))
	{
		return;
	}
	if (!StaticCapture)
	{
		StaticCapture = xr_make_unique<StaticSceneCapture>();
	}
	StaticCapture->Queue(*this);
	if (FinalView)
	{
		StaticCapture->QueueDraw(*this);
	}
	if (ShadowSubspaces.BeginCamera())
	{
		PROF_EVENT("Render.ShadowSubspace.QueueCamera");
		QueueCameraSunShadows();
		ShadowSubspaces.Dispatch();
		QueueCameraLightShadows();
		ShadowSubspaces.Dispatch();
	}
}

bool CRender::AdoptStaticScene(bool Deferred, bool ZFill, bool SingleSector)
{
	return StaticCapture && !Device.dwPrecacheFrame && !val_feedback && !psDeviceFlags.test(rsClearBB) &&
		StaticCapture->Adopt(*this, Deferred, ZFill, SingleSector);
}


void CRender::FinishStaticSceneFrame()
{
	ShadowSubspaces.FinishFrame();
	if (StaticCapture)
	{
		StaticCapture->FinishFrame(Device.dwFrame);
	}
}
