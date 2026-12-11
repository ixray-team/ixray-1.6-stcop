#include "stdafx.h"
#include "StaticSceneCapture.h"
#include "../../Include/xrRender/Kinematics.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/xr_object.h"
#include "../xrRender/FBasicVisual.h"
#include "../../Include/xrRender/ParticleCustom.h"
#include <algorithm>
#include <cstring>
#include <tuple>
#include <utility>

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

static thread_local SubspaceCapture::Graph* g_DrawingSubspace = nullptr;
static thread_local SubspaceCapture::Graph* g_CapturingSubspace = nullptr;
static thread_local dxRender_Visual* g_SubspaceVisualRoot = nullptr;
thread_local SubspaceCapture::Submissions* SubspaceCapture::Recording = nullptr;
thread_local bool SubspaceCapture::RecordingOnly = false;

SubspaceCapture::GraphScope::GraphScope(R_dsgraph_structure& Renderer, Graph* Input) : Renderer(Renderer), Input(Input)
{
	if (Input)
	{
		SwapSubspaceQueues(Renderer, *Input);
		g_DrawingSubspace = Input;
	}
}

SubspaceCapture::GraphScope::~GraphScope()
{
	if (Input)
	{
		SwapSubspaceQueues(Renderer, *Input);
		g_DrawingSubspace = nullptr;
	}
}

bool SubspaceCapture::HasLiveVisual(const dxRender_Visual* Visual)
{
	if (!g_DrawingSubspace)
	{
		return true;
	}
	const auto Entry = g_DrawingSubspace->Visuals.find(Visual);
	return Entry == g_DrawingSubspace->Visuals.end() || (!Entry->second.Visual.expired() && !Entry->second.Root.expired());
}

bool SubspaceCapture::IsDrawing()
{
	return g_DrawingSubspace != nullptr;
}

void SubspaceCapture::CaptureDynamic(dxRender_Visual* Visual, const Fmatrix& Transform, const Fvector& Center, bool Hidden)
{
	auto& Graph = *g_CapturingSubspace;
	if (Graph.Visuals.contains(Visual) || !Visual->shader._get())
	{
		return;
	}
	const float Distance = Graph.Options.Camera.distance_to_sqr(Center) + EPS;
	const float SSA = Visual->vis.sphere.R / Distance;
	if (SSA <= Graph.Options.Discard)
	{
		return;
	}

	auto* Particle = Visual->dcast_ParticleCustom();
	if (Particle && Particle->GetHudMode())
	{
		return;
	}

	auto* Element = Hidden ? nullptr : Visual->shader->E[SE_R2_SHADOW]._get();
	auto* Special = Visual->shader->E[4]._get();
	if (!Element && (!Special || !Special->flags.bScopeMask))
	{
		return;
	}
	auto* Root = g_SubspaceVisualRoot ? g_SubspaceVisualRoot : Visual;
	auto Lifetime = Visual->GetShadowLifetime();
	auto RootLifetime = Root->GetShadowLifetime();
	if (!Lifetime || !RootLifetime)
	{
		return;
	}
	Graph.Visuals.try_emplace(Visual, Graph::VisualLifetime{
		Lifetime, RootLifetime, Visual->shader});
	Graph.DynamicItems.push_back({{{SSA, nullptr, Visual, Transform}, Element}, Special, Distance, Particle != nullptr});
}

void SubspaceCapture::SetVisualRoot(dxRender_Visual* Root)
{
	if (g_CapturingSubspace)
	{
		g_SubspaceVisualRoot = Root;
	}
}

bool SubspaceCapture::RecordVisual(dxRender_Visual* Visual, const Fmatrix* Transform, bool Ignore)
{
	if (!Recording)
	{
		return false;
	}
	if (Visual)
	{
		Recording->push_back({Visual, Visual->GetShadowLifetime(), *Transform, Ignore});
	}
	return RecordingOnly;
}

void SubspaceCapture::RecordCaster(IRenderable& Renderable)
{
	auto [It, Inserted] = RecordedCasters.try_emplace(Renderable.SpatialComponent);
	if (!Inserted)
	{
		Renderable.renderable_Render();
		return;
	}
	auto* Previous = std::exchange(Recording, &It->second);
	xr_scope_exit EndRecording([Previous] { Recording = Previous; });
	Renderable.renderable_Render();
}

SubspaceCapture::Graph* SubspaceCapture::QueueView(ViewType Type, u32 Index, IRender_Sector* Sector,
	const Fmatrix& Transform, const Fvector& Origin, const StaticGraphOptions& Options, ISpatialShared Spot)
{
	VERIFY(!Sealed);
	auto& Write = Batches[1 - ReadIndex];
	if (Write.Count == Write.Graphs.size())
	{
		Write.Graphs.push_back(xr_make_unique<Graph>());
	}

	auto& Input = *Write.Graphs[Write.Count++];
	Input.Type = Type;
	Input.Index = Index;
	Input.Frame = Device.dwFrame;
	Input.Options = Options;
	Input.Sector = static_cast<CSector*>(Sector);
	Input.Transform = Transform;
	Input.Origin = Origin;
	Input.Spot = std::move(Spot);
	Input.NearPlane = Device.fViewportNear;
	Input.DrawPortals = psGameFlags.test(rsDrawPortals);
	Input.DrawStatic = psDeviceFlags.test(rsDrawStatic);
	Input.DrawDynamic = Type == ViewType::Sun || Type == ViewType::Spot;
	Input.DrawDynamic &= psDeviceFlags.test(rsDrawDynamic);
	Input.CameraFrustum.CreateFromMatrix(Device.mFullTransform, FRUSTUM_P_LRTB | FRUSTUM_P_FAR);
	if (Input.Spot)
	{
		Write.SpotGraphs.emplace(Input.Spot.get(), &Input);
	}
	return &Input;
}

SubspaceCapture::Graph* SubspaceCapture::GetView(ViewType Type, u32 Index)
{
	const auto& Read = Batches[ReadIndex];
	for (u32 Pass = 0; Pass < Read.Count; ++Pass)
	{
		auto* Input = Read.Graphs[Pass].get();
		if (Input->Type == Type && Input->Index == Index)
		{
			return Input;
		}
	}
	return nullptr;
}

SubspaceCapture::Graph* SubspaceCapture::GetSpot(const ISpatial* Spatial)
{
	const auto& Read = Batches[ReadIndex];
	const auto It = Read.SpotGraphs.find(Spatial);
	return It == Read.SpotGraphs.end() ? nullptr : It->second;
}

void SubspaceCapture::BuildStatic(Graph& Input)
{
	PROF_EVENT("Render.Subspace.CollectStatic");
	ClearStaticGraph(Input);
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
	Input.Casters.clear();
	Input.CasterFrustums.clear();
	Input.Visuals.clear();
	Input.DynamicItems.clear();
	Input.Frustum.CreateFromMatrix(Input.Transform, FRUSTUM_P_ALL & ~FRUSTUM_P_NEAR);
	if (!Input.Sector || Input.Decorative)
	{
		return;
	}

	Traverser.TraverseStatic(Input.Sector, Input.Frustum, Input.Transform, Input.NearPlane,
		Input.DrawPortals, Input, Input.Origin, 0);
	Input.Roots.swap(Traverser.StaticRoots);
	Input.DebugPortals.swap(Traverser.DebugPortals);
	if (Input.DrawStatic)
	{
		for (auto& Root : Input.Roots)
		{
			R_dsgraph_structure::CaptureStaticRoot(Root.Sector->root(), Root.Frustum, Input);
		}
	}
	if (Input.DrawDynamic)
	{
		for (auto& Root : Input.Roots)
		{
			Input.CasterFrustums[Root.Sector].push_back(&Root.Frustum);
		}
		g_SpatialSpace->q_frustum(Input.Casters, ISpatial_DB::O_ORDERED,
			ESPATIAL_TYPE::RENDERABLE | ESPATIAL_TYPE::RENDERABLESHADOW, Input.Frustum);
	}
}

void SubspaceCapture::CaptureDynamics(CRender& Render)
{
	auto& Write = Batches[1 - ReadIndex];
	if (!Write.Count)
	{
		return;
	}

	PROF_EVENT("Render.Subspace.SnapshotDynamics");
	const bool OriginalMask[] = {Render.pmask[0], Render.pmask[1], Render.pmask[2]};
	auto* OriginalFrustum = Render.View;
	auto* OriginalObject = Render.val_pObject;
	auto* OriginalTransform = Render.val_pTransform;
	auto* OriginalLocalTransform = Render.val_pLocalTransform;
	const bool OriginalHUD = Render.val_bHUD;
	const bool OriginalUI = Render.val_bUI;
	const bool OriginalInvisible = Render.val_bInvisible;
	const bool OriginalDistortion = Render.o.distortion;
	xr_scope_exit Restore([&]
	{
		g_SubspaceVisualRoot = nullptr;
		g_CapturingSubspace = nullptr;
		R_dsgraph_structure::SubspaceOptions = nullptr;
		Render.r_pmask(OriginalMask[0], OriginalMask[1], OriginalMask[2]);
		Render.View = OriginalFrustum;
		Render.val_pObject = OriginalObject;
		Render.val_pTransform = OriginalTransform;
		Render.val_pLocalTransform = OriginalLocalTransform;
		Render.val_bHUD = OriginalHUD;
		Render.val_bUI = OriginalUI;
		Render.val_bInvisible = OriginalInvisible;
		Render.o.distortion = OriginalDistortion;
	});

	Render.o.distortion = false;
	for (u32 Pass = 0; Pass < Write.Count; ++Pass)
	{
		auto& Input = *Write.Graphs[Pass];
		if (!Input.DrawDynamic && !Input.Decorative)
		{
			continue;
		}

		g_CapturingSubspace = &Input;
		R_dsgraph_structure::SubspaceOptions = &Input.Options;
		Render.r_pmask(Input.Options.PassMask[0], Input.Options.PassMask[1], Input.Options.PassMask[2]);
		Render.View = &Input.Frustum;
		Render.set_Object(nullptr);
		Render.set_Transform(&Fidentity);
		Render.set_HUD(false);
		Render.set_UI(false);
		Render.set_Invisible(false);
		CaptureViewDynamics(Render, Input, RecordedCasters);
	}
}

void SubspaceCapture::SubmitCaster(CRender& Render, IRenderable* Renderable, CasterCache& Cache)
{
	auto [It, Inserted] = Cache.try_emplace(Renderable->SpatialComponent);
	if (Inserted)
	{
		Recording = &It->second;
		RecordingOnly = true;
		xr_scope_exit EndRecording([]
		{
			Recording = nullptr;
			RecordingOnly = false;
		});
		Render.set_Transform(&Fidentity);
		Renderable->renderable_Render();
	}
	for (auto& Submission : It->second)
	{
		if (Submission.Lifetime.expired())
		{
			continue;
		}
		Render.set_Transform(&Submission.Transform);
		Render.add_Visual(Submission.Visual, Submission.Ignore);
	}
}

void SubspaceCapture::CaptureViewDynamics(CRender& Render, Graph& Input, CasterCache& Cache)
{
	auto* Light = Input.Spot ? static_cast<light*>(Input.Spot->dcast_Light()) : nullptr;
	if (Input.Decorative)
	{
		if (Light)
		{
			for (auto* Object : Light->decor_object)
			{
				if (Object && !Object->getDestroy())
				{
					SubmitCaster(Render, Object, Cache);
				}
			}
		}
		return;
	}
	if (!Input.Sector)
	{
		return;
	}

	auto* IgnoredRenderable = Light && Light->ignore_object ? Light->ignore_object->dcast_Renderable() : nullptr;
	for (const auto& Spatial : Input.Casters)
	{
		auto* Renderable = Spatial->dcast_Renderable();
		if (!Renderable || Renderable == IgnoredRenderable)
		{
			continue;
		}
		const auto Sector = Input.CasterFrustums.find(Spatial->sector);
		if (Sector == Input.CasterFrustums.end())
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
			if (!Cache.contains(Spatial) && Input.Options.Camera.distance_to_sqr(Renderable->renderable.xform.c) <= 10000.f)
			{
				if (auto* Kinematics = PKinematics(Renderable->renderable.visual))
				{
					const bool ShadowCaster = (Spatial->type & ESPATIAL_TYPE::RENDERABLESHADOW) != ESPATIAL_TYPE::NONE;
					const bool OutsideMainView = (Spatial->type & ESPATIAL_TYPE::RENDERABLE) != ESPATIAL_TYPE::NONE &&
						!Input.CameraFrustum.testSphere_dirty(Spatial->sphere.P, Spatial->sphere.R);
					if (ShadowCaster || OutsideMainView)
					{
						Kinematics->CalculateBones(true);
					}
				}
			}
			SubmitCaster(Render, Renderable, Cache);
			break;
		}
	}
}

void SubspaceCapture::BuildDynamic()
{
	PROF_EVENT("Render.Subspace.BuildDynamics");
	auto& Write = Batches[1 - ReadIndex];
	for (u32 Index = 0; Index < Write.Count; ++Index)
	{
		auto& Graph = *Write.Graphs[Index];
		const auto& Mask = Graph.Options.PassMask;
		for (const auto& Draw : Graph.DynamicItems)
		{
			const auto& Item = Draw.Item;
			auto* Element = Item.se;
			if (Draw.Special && Draw.Special->flags.bScopeMask && Mask[0])
			{
				auto ScopeItem = Item;
				ScopeItem.se = Draw.Special;
				Graph.ScopeMask.insertInAnyWay(Draw.Distance, ScopeItem);
			}
			if (!Element)
			{
				continue;
			}
			if (Mask[Element->flags.iPriority / 2])
			{
				if (Draw.Sorted || Element->flags.bStrictB2F)
				{
					Graph.mapSorted.insertInAnyWay(Draw.Distance, Item);
					continue;
				}
				if (Element->flags.bEmissive)
				{
					auto Emissive = Item;
					Emissive.se = Draw.Special;
					Graph.mapEmissive.insertInAnyWay(Draw.Distance, Emissive);
				}
				if (Element->flags.bWmark && Mask[2])
				{
					Graph.mapWmark.insertInAnyWay(Draw.Distance, Item);
					continue;
				}
			}
			InsertMatrixPasses(Graph.MatrixPasses, *Element, Mask, Item);
		}
		Graph.DynamicItems.clear();
		Graph.Casters.clear();
		Graph.CasterFrustums.clear();
	}
}

void SubspaceCapture::Publish()
{
	auto& Retired = Batches[ReadIndex];
	for (u32 Pass = 0; Pass < Retired.Count; ++Pass)
	{
		Retired.Graphs[Pass]->Spot.reset();
		Retired.Graphs[Pass]->Visuals.clear();
	}
	Retired.Count = 0;
	Retired.SpotGraphs.clear();
	ReadIndex = 1 - ReadIndex;
	Sealed = false;
}

void SubspaceCapture::Reset()
{
	for (auto& Batch : Batches)
	{
		Batch.Graphs.clear();
		Batch.SpotGraphs.clear();
		Batch.Count = 0;
	}
	ReadIndex = 0;
	Sealed = false;
	RecordedCasters.clear();
}

void SubspaceCapture::ApplyPortals(Graph* Input)
{
	if (!Input || !Input->Sector || Input->Decorative)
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
	if ((CameraQueued && PendingInput.Matches(Input)) || ActiveInput.Matches(Input))
	{
		return;
	}
	PendingInput = Input;
	CameraQueued = true;
	WakeWorker();
}

void StaticSceneCapture::QueueSubspace(SubspaceCapture::Graph* Graph)
{
	xrCriticalSectionGuard Guard(&InputLock);
	StaticJobs.push_back(Graph);
	PendingStaticJobs.fetch_add(1, std::memory_order_relaxed);
	WakeWorker();
}

void StaticSceneCapture::FinishSubspaces()
{
	xrCriticalSectionGuard Guard(&InputLock);
	SubspacesSubmitted = true;
	FinalizeSubspaces = true;
	WakeWorker();
}

bool StaticSceneCapture::TakeReadySubspaces()
{
	if (!SubspacesReady.exchange(false, std::memory_order_acq_rel))
	{
		return false;
	}
	SubspacesSubmitted = false;
	return true;
}

void StaticSceneCapture::WakeWorker()
{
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
	xr_vector<SubspaceCapture::Graph*> Jobs;
	for (;;)
	{
		State.wait(WorkState::Idle, std::memory_order_acquire);
		CameraInput Input;
		u32 Version = 0;
		bool BuildCamera = false;
		bool Finalize = false;
		{
			xrCriticalSectionGuard Guard(&InputLock);
			if (State.load(std::memory_order_relaxed) == WorkState::Stopped)
			{
				return;
			}
			if (FinalizeSubspaces)
			{
				Finalize = true;
				FinalizeSubspaces = false;
			}
			else if (CameraQueued && !WorldReady)
			{
				// A completed world bank stays pinned until the primary thread publishes it.
				BuildCamera = true;
				CameraQueued = false;
				Input = ActiveInput = PendingInput;
				Version = Revision.fetch_add(1, std::memory_order_relaxed) + 1;
			}
			else if (!StaticJobs.empty())
			{
				Jobs.swap(StaticJobs);
			}
			else
			{
				State.store(WorkState::Idle, std::memory_order_release);
				continue;
			}
		}

		if (BuildCamera)
		{
			Build(Renderer, Input, Version);
			xrCriticalSectionGuard Guard(&InputLock);
			WorldReady = true;
		}
		for (auto* Graph : Jobs)
		{
			Renderer.Subspaces.BuildStatic(*Graph);
		}
		if (!Jobs.empty())
		{
			PendingStaticJobs.fetch_sub(static_cast<u32>(Jobs.size()), std::memory_order_release);
			Jobs.clear();
		}
		if (Finalize)
		{
			Renderer.Subspaces.BuildDynamic();
			SubspacesReady.store(true, std::memory_order_release);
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

const CHOM::StaticView* StaticSceneCapture::GetReadyOcclusion()
{
	VERIFY(g_AppInfo.IsPrimaryThread());
	if (!InputLock.TryEnter())
	{
		return nullptr;
	}
	xr_scope_exit Unlock([this] { InputLock.Leave(); });
	if (ActiveInput.Frame != Device.dwFrame ||
		std::memcmp(&ActiveInput.Transform, &Device.mFullTransform, sizeof(Fmatrix)) != 0 ||
		!ActiveInput.Options.Camera.similar(Device.vCameraPosition, EPS_S) ||
		OcclusionRevision.load(std::memory_order_acquire) != Revision.load(std::memory_order_relaxed))
	{
		return nullptr;
	}
	// The worker cannot reuse this bank before publication at the end of the frame.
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

void StaticSceneCapture::TryPublish()
{
	PROF_EVENT("Render.StaticScene.Publish");
	if (!InputLock.TryEnter())
	{
		return;
	}
	xr_scope_exit Unlock([this] { InputLock.Leave(); });
	if (!WorldReady)
	{
		return;
	}

	const u32 Frame = ActiveInput.Frame;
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
	WorldReady = false;
	if (CameraQueued)
	{
		WakeWorker();
	}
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


SubspaceCapture::Graph* CRender::QueueSubspace(SubspaceCapture::ViewType Type, u32 Index, IRender_Sector* Sector,
	const Fmatrix& Transform, const Fvector& Origin, const StaticGraphOptions& Options, ISpatialShared Spot)
{
	if (!StaticCapture)
	{
		StaticCapture = xr_make_unique<StaticSceneCapture>(*this);
	}
	return Subspaces.QueueView(Type, Index, Sector, Transform, Origin, Options, std::move(Spot));
}

void CRender::SealSubspace(SubspaceCapture::Graph* Graph)
{
	StaticCapture->QueueSubspace(Graph);
}

void CRender::CaptureSubspaceDynamics()
{
	Subspaces.CaptureDynamics(*this);
}

void CRender::OnRenderTasksFinished()
{
	if (StaticCapture && Subspaces.HasQueuedViews())
	{
		Subspaces.Seal();
		if (StaticCapture->CanCaptureSubspaces())
		{
			// Model poses and renderable callbacks belong to the frame owner.
			Device.RunRenderPreparation(xr_make_delegate(this, &CRender::CaptureSubspaceDynamics));
			StaticCapture->FinishSubspaces();
		}
	}
	Subspaces.ClearRecordedCasters();
}

void CRender::FinishStaticSceneFrame()
{
	if (StaticCapture)
	{
		StaticCapture->TryPublish();
		Device.FlushRenderPreparationCallbacks();
	}
}
