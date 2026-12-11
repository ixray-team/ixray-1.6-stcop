#include "stdafx.h"
#include "StaticSceneCapture.h"
#include "../../Include/xrRender/Kinematics.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/xr_object.h"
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
	else if constexpr (requires { Value.visuals; Value.particles; })
	{
		Value.visuals.clear();
		Value.particles.clear();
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

static void ClearStaticQueues(StaticGraphQueues& Graph)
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
}

static void ClearStaticGraph(StaticGraphCapture& Graph)
{
	ClearStaticQueues(Graph);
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


static void SwapSubspaceQueues(R_dsgraph_structure& Renderer, SubspaceCapture::Graph& Graph)
{
	for (u32 Priority = 0; Priority < 2; ++Priority)
	{
		for (u32 Pass = 0; Pass < SHADER_PASSES_MAX; ++Pass)
		{
			Renderer.mapNormalPasses[Priority][Pass].swap(Graph.mapNormalPasses[Priority][Pass]);
			Renderer.mapMatrixPasses[Priority][Pass].swap(Graph.MatrixPasses[Priority][Pass]);
		}
	}
	Renderer.mapSorted.swap(Graph.mapSorted);
	Renderer.mapLOD.swap(Graph.mapLOD);
	Renderer.mapDistort.swap(Graph.mapDistort);
	Renderer.mapWmark.swap(Graph.mapWmark);
	Renderer.mapEmissive.swap(Graph.mapEmissive);
	Renderer.mapHUDScopeMask.swap(Graph.ScopeMask);
}

SubspaceCapture::GraphScope::GraphScope(R_dsgraph_structure& Renderer, Graph* Input) : Renderer(Renderer), Input(Input)
{
	if (Input)
	{
		SwapSubspaceQueues(Renderer, *Input);
	}
}

SubspaceCapture::GraphScope::~GraphScope()
{
	if (Input)
	{
		SwapSubspaceQueues(Renderer, *Input);
	}
}

SubspaceCapture::~SubspaceCapture()
{
	Reset();
}

SubspaceCapture::Graph* SubspaceCapture::QueueView(IRender_Sector* Sector, const Fmatrix& Transform,
	const Fvector& Origin, const StaticGraphOptions& Options, bool Dynamic, CObject* Ignore, const light* DecorativeLight)
{
	if (Count == Graphs.size())
	{
		Graphs.push_back(xr_make_unique<Graph>());
	}

	auto& Input = *Graphs[Count++];
	Input.Options = Options;
	Input.Sector = static_cast<CSector*>(Sector);
	Input.Transform = Transform;
	Input.Origin = Origin;
	Input.Dynamic = Dynamic;
	Input.Ignore = Ignore;
	Input.DecorativeLight = DecorativeLight;
	return &Input;
}

bool SubspaceCapture::Start(CRender& Render)
{
	VERIFY(!Pending);
	if (Collected == Count)
	{
		return false;
	}
	Renderer = &Render;
	CameraFrustum = Render.ViewBase;
	BuildError = nullptr;
	if (!Worker.joinable())
	{
		Worker = std::jthread([this] { Run(); });
	}
	Pending = true;
	Begin.release();
	return true;
}

void SubspaceCapture::Wait()
{
	if (!Pending)
	{
		return;
	}
	PROF_EVENT("Render.Subspace.WaitForBatch");
	Done.acquire();
	Pending = false;
	Device.FlushRenderPreparationCallbacks();
	if (BuildError)
	{
		std::rethrow_exception(BuildError);
	}
}

void SubspaceCapture::FinishFrame()
{
	VERIFY(!Pending);
	Count = 0;
	Collected = 0;
}

void SubspaceCapture::Reset()
{
	if (Pending)
	{
		Done.acquire();
		Pending = false;
		Device.FlushRenderPreparationCallbacks();
	}
	if (Worker.joinable())
	{
		Renderer = nullptr;
		Begin.release();
		Worker.join();
	}
	FinishFrame();
	Graphs.clear();
}

void SubspaceCapture::Run()
{
	Platform::SetThreadName("X-Ray Pre-Render Graphs");
	PROF_THREAD("X-Ray Pre-Render Graphs");
	for (;;)
	{
		Begin.acquire();
		if (!Renderer)
		{
			return;
		}
		try
		{
			Device.RunRenderPreparation(xr_make_delegate(this, &SubspaceCapture::CollectQueued));
		}
		catch (...)
		{
			BuildError = std::current_exception();
		}
		Done.release();
	}
}

void SubspaceCapture::CollectQueued()
{
	PROF_EVENT("Render.Subspace.CollectBatch");
	auto& Render = *Renderer;
	const bool OriginalMask[] = {Render.pmask[0], Render.pmask[1], Render.pmask[2]};
	auto* OriginalFrustum = Render.View;
	auto* OriginalObject = Render.val_pObject;
	auto* OriginalTransform = Render.val_pTransform;
	auto* OriginalLocalTransform = Render.val_pLocalTransform;
	const bool OriginalHUD = Render.val_bHUD;
	const bool OriginalUI = Render.val_bUI;
	const bool OriginalInvisible = Render.val_bInvisible;
	xr_scope_exit Restore([&]
	{
		R_dsgraph_structure::SubspaceOptions = nullptr;
		Render.r_pmask(OriginalMask[0], OriginalMask[1], OriginalMask[2]);
		Render.View = OriginalFrustum;
		Render.val_pObject = OriginalObject;
		Render.val_pTransform = OriginalTransform;
		Render.val_pLocalTransform = OriginalLocalTransform;
		Render.val_bHUD = OriginalHUD;
		Render.val_bUI = OriginalUI;
		Render.val_bInvisible = OriginalInvisible;
	});

	while (Collected < Count)
	{
		auto& Input = *Graphs[Collected++];
		ClearStaticQueues(Input);
		for (auto& Priority : Input.MatrixPasses)
		{
			for (auto& Pass : Priority)
			{
				ClearStaticQueue(Pass);
			}
		}
		Input.ScopeMask.clear();
		Input.Roots.clear();
		Input.DebugPortals.clear();
		Input.Frustum.CreateFromMatrix(Input.Transform, FRUSTUM_P_ALL & ~FRUSTUM_P_NEAR);
		R_dsgraph_structure::SubspaceOptions = &Input.Options;
		Render.r_pmask(Input.Options.PassMask[0], Input.Options.PassMask[1], Input.Options.PassMask[2]);
		Render.View = &Input.Frustum;
		Render.set_Object(nullptr);
		Render.set_Transform(&Fidentity);
		Render.set_HUD(false);
		Render.set_UI(false);
		Render.set_Invisible(false);
		++Render.marker;
		GraphScope Scope(Render, &Input);
		Build(Input);
	}
}

void SubspaceCapture::Build(Graph& Input)
{
	PROF_EVENT("Render.Subspace.Collect");
	auto& Render = *Renderer;
	if (Input.DecorativeLight)
	{
		for (auto* Object : Input.DecorativeLight->decor_object)
		{
			if (Object && !Object->getDestroy())
			{
				Object->renderable_Render();
			}
		}
		return;
	}
	if (!Input.Sector)
	{
		return;
	}

	Traverser.TraverseStatic(Input.Sector, Input.Frustum, Input.Transform, Device.fViewportNear,
		psGameFlags.test(rsDrawPortals), PortalCapture, Input.Origin, 0);
	Input.Roots.swap(Traverser.StaticRoots);
	Input.DebugPortals.swap(Traverser.DebugPortals);
	if (psDeviceFlags.test(rsDrawStatic))
	{
		PROF_EVENT("Render.Subspace.CollectStatic");
		for (auto& Root : Input.Roots)
		{
			Render.set_Frustum(&Root.Frustum);
			Render.add_Geometry(Root.Sector->root());
		}
	}

	if (!Input.Dynamic || !psDeviceFlags.test(rsDrawDynamic))
	{
		return;
	}

	PROF_EVENT("Render.Subspace.CollectDynamic");
	xr_hash_map<IRender_Sector*, xr_vector<CFrustum*>> SectorFrustums;
	for (auto& Root : Input.Roots)
	{
		SectorFrustums[Root.Sector].push_back(&Root.Frustum);
	}
	g_SpatialSpace->q_frustum(Render.lstRenderables, ISpatial_DB::O_ORDERED,
		ESPATIAL_TYPE::RENDERABLE | ESPATIAL_TYPE::RENDERABLESHADOW, Input.Frustum);
	auto* IgnoredRenderable = Input.Ignore ? Input.Ignore->dcast_Renderable() : nullptr;
	for (const auto& Spatial : Render.lstRenderables)
	{
		auto* Renderable = Spatial->dcast_Renderable();
		if (!Renderable || Renderable == IgnoredRenderable)
		{
			continue;
		}
		const auto Sector = SectorFrustums.find(Spatial->sector);
		if (Sector == SectorFrustums.end())
		{
			continue;
		}
		for (auto* Frustum : Sector->second)
		{
			if (!Frustum->testSphere_dirty(Spatial->sphere.P, Spatial->sphere.R))
			{
				continue;
			}

			Render.set_Frustum(Frustum);
			if (Device.vCameraPosition.distance_to_sqr(Renderable->renderable.xform.c) <= 10000.f)
			{
				if (auto* Kinematics = PKinematics(Renderable->renderable.visual))
				{
					const bool ShadowCaster = (Spatial->type & ESPATIAL_TYPE::RENDERABLESHADOW) != ESPATIAL_TYPE::NONE;
					const bool OutsideMainView = (Spatial->type & ESPATIAL_TYPE::RENDERABLE) != ESPATIAL_TYPE::NONE &&
						!CameraFrustum.testSphere_dirty(Spatial->sphere.P, Spatial->sphere.R);
					if (ShadowCaster || OutsideMainView)
					{
						Kinematics->CalculateBones(true);
					}
				}
			}
			Renderable->renderable_Render();
		}
	}
	Render.lstRenderables.clear();
}

void SubspaceCapture::ApplyPortals(Graph* Input)
{
	if (!Input || !Input->Sector)
	{
		return;
	}
	PortalTraverser.AdoptSubspace(Input->Sector, Input->Transform, Input->Origin, Input->Roots);
	for (auto* Portal : Input->DebugPortals)
	{
		PortalTraverser.fade_portal(Portal, 1.f);
	}
}

StaticSceneCapture::StaticSceneCapture(CRender& Renderer) : Worker([this, &Renderer] { Run(Renderer); })
{
}

StaticSceneCapture::~StaticSceneCapture()
{
	{
		xrCriticalSectionGuard Guard(&InputLock);
		Revision.fetch_add(1, std::memory_order_relaxed);
		State.store(WorkState::Stopped, std::memory_order_release);
	}
	State.notify_one();
	Worker.join();
}

bool StaticSceneCapture::CameraInput::Matches(const CameraInput& Other) const
{
	const auto Settings = [](const CameraInput& Input)
	{
		const auto& Options = Input.Options;
		return std::tie(Input.Frame, Input.Sector, Input.StaticModel, Input.DetectSector, Input.SingleSector, Input.DrawPortals,
			Input.NearPlane, Input.ZFill, Input.Distortion, Options.Fov, Options.FarPlane,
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
	if (State.load(std::memory_order_relaxed) == WorkState::Idle)
	{
		State.store(WorkState::Pending, std::memory_order_release);
		State.notify_one();
	}
}

void StaticSceneCapture::Run(CRender& Renderer)
{
	Platform::SetThreadName("X-Ray Static Geometry");
	PROF_THREAD("X-Ray Static Geometry");
	for (;;)
	{
		State.wait(WorkState::Idle, std::memory_order_acquire);
		CameraInput Input;
		u32 Version;
		{
			xrCriticalSectionGuard Guard(&InputLock);
			if (State.load(std::memory_order_relaxed) == WorkState::Stopped)
			{
				return;
			}
			Input = PendingInput;
			Version = Revision.load(std::memory_order_relaxed);
		}
		Build(Renderer, Input, Version);
		xrCriticalSectionGuard Guard(&InputLock);
		if (State.load(std::memory_order_relaxed) == WorkState::Stopped)
		{
			return;
		}
		if (Version == Revision.load(std::memory_order_relaxed))
		{
			State.store(WorkState::Idle, std::memory_order_release);
			State.notify_one();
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
				R_dsgraph_structure::CaptureStaticRoot(Root.Sector->root(), Root.Frustum, Graph);
			}
		}
		Pass.Ready = !Graph.Cancelled();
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
	return true;
}

void StaticSceneCapture::FinishFrame(u32 Frame)
{
	if (!HasInput)
	{
		return;
	}

	PROF_EVENT("Render.StaticScene.Publish");
	{
		PROF_EVENT("Render.StaticScene.Wait");
		State.wait(WorkState::Pending, std::memory_order_acquire);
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
	HasInput = false;
}

void CRender::OnCameraUpdated()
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
		StaticCapture = xr_make_unique<StaticSceneCapture>(*this);
	}
	StaticCapture->Queue(*this);
}

bool CRender::AdoptStaticScene(bool Deferred, bool ZFill, bool SingleSector)
{
	return StaticCapture && !Device.dwPrecacheFrame && !val_feedback && !psDeviceFlags.test(rsClearBB) &&
		StaticCapture->Adopt(*this, Deferred, ZFill, SingleSector);
}


void CRender::FinishStaticSceneFrame()
{
	SpotShadowGraphs.clear();
	Subspaces.FinishFrame();
	if (StaticCapture)
	{
		StaticCapture->FinishFrame(Device.dwFrame);
	}
}
