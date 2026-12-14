#include "stdafx.h"
#include "StaticSceneCapture.h"
#include "../../xrCore/Platform/FloatingPointMode.h"
#include "../../Include/xrRender/Kinematics.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/IGame_Actor.h"
#include "../../xrEngine/xr_object.h"
#include "../xrRender/FBasicVisual.h"
#include "../xrRender/FHierrarhyVisual.h"
#include "../xrRender/FVisual.h"
#include "../xrRender/ParticleEffect.h"
#include "../xrRender/ParticleGroup.h"
#include "../xrRender/SkeletonCustom.h"
#include "../xrRender/SkeletonX.h"
#include "../../Include/xrRender/ParticleCustom.h"
#include <algorithm>
#include <cstring>
#include <tuple>
#include <utility>

using namespace R_dsgraph;

extern float r_ssaGLOD_start, r_ssaGLOD_end;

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

SubspaceCapture::GraphScope::GraphScope(R_dsgraph_structure& Renderer, Graph* Input) : Renderer(Renderer), Input(Input)
{
	if (Input)
	{
		SwapSubspaceQueues(Renderer, *Input);
		Previous = std::exchange(g_DrawingSubspace, Input);
	}
}

SubspaceCapture::GraphScope::~GraphScope()
{
	if (Input)
	{
		SwapSubspaceQueues(Renderer, *Input);
		g_DrawingSubspace = Previous;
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

const xr_vector<Fmatrix>* SubspaceCapture::GetDrawPose(const dxRender_Visual* Visual)
{
	if (g_DrawingSubspace)
	{
		const auto Entry = g_DrawingSubspace->Visuals.find(Visual);
		if (Entry != g_DrawingSubspace->Visuals.end())
		{
			return Entry->second.Pose.get();
		}
	}
	return nullptr;
}

float SubspaceCapture::GetDrawRadius(const dxRender_Visual& Visual)
{
	if (g_DrawingSubspace)
	{
		const auto Entry = g_DrawingSubspace->Visuals.find(&Visual);
		if (Entry != g_DrawingSubspace->Visuals.end())
		{
			return Entry->second.Radius;
		}
	}
	return Visual.vis.sphere.R;
}

bool SubspaceCapture::IsDrawing()
{
	return g_DrawingSubspace != nullptr;
}

void SubspaceCapture::InvalidateDrawnSpotList()
{
	if (g_DrawingSubspace && g_DrawingSubspace->Type == ViewType::Spot)
	{
		g_DrawingSubspace->SpotStaticDraws.reset();
	}
}

void SubspaceCapture::InvalidateDrawnSpotMatrixList()
{
	if (g_DrawingSubspace && g_DrawingSubspace->Type == ViewType::Spot)
	{
		g_DrawingSubspace->SpotMatrixDraws.reset();
	}
}

SubspaceCapture::Graph* SubspaceCapture::QueueView(ViewType Type, u32 Index, IRender_Sector* Sector,
	const Fmatrix& Transform, const Fvector& Origin, const StaticGraphOptions& Options, ISpatialShared Spot)
{
	VERIFY(!Sealed);
	if (Type == ViewType::Sun)
	{
		KeepSun = false;
	}
	auto& Write = Batches[1 - ReadIndex];
	auto& Input = *Write.Append();
	Input.Type = Type;
	Input.Index = Index;
	Input.Frame = Device.dwFrame;
	Input.Options = Options;
	Input.Sector = static_cast<CSector*>(Sector);
	Input.Transform = Transform;
	Input.Origin = Origin;
	Input.Spot = std::move(Spot);
	Input.Decorative = false;
	Input.NearPlane = Device.fViewportNear;
	Input.DrawPortals = psGameFlags.test(rsDrawPortals);
	Input.DrawStatic = psDeviceFlags.test(rsDrawStatic);
	Input.BuildSpotDraws = Type == ViewType::Spot && g_SpotShadowRecordingMode != 0;
	Input.BuildStaticShadowDraws = Input.BuildSpotDraws || (Type == ViewType::Sun && g_SunShadowRecording &&
		!ps_r2_ls_flags_ext.test(RFLAG_SUN_HOM)) || (Type == ViewType::Rain && g_RainShadowRecording);
	if (Input.BuildStaticShadowDraws)
	{
		Input.SpotLodStart = r_ssaGLOD_start;
		Input.SpotLodEnd = r_ssaGLOD_end;
	}
	Input.DrawDynamic = Type == ViewType::Sun || Type == ViewType::Spot;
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

static void ClearDynamicQueues(SubspaceCapture::Graph& Input)
{
	for (auto& Priority : Input.MatrixPasses)
	{
		for (auto& Pass : Priority)
		{
			ClearStaticQueue(Pass);
		}
	}
	Input.ScopeMask.clear();
	Input.Visuals.clear();
}

void SubspaceCapture::BuildStatic(Graph& Input)
{
	BuildStatic(Input, Traverser);
	if (Input.DrawDynamic || Input.Decorative)
	{
		// These queues contain both static and dynamic entries during playback.
		Input.StaticSorted.swap(Input.mapSorted);
		Input.StaticEmissive.swap(Input.mapEmissive);
		Input.StaticWmark.swap(Input.mapWmark);
	}
}

void SubspaceCapture::BuildStatic(Graph& Input, CPortalTraverser& Traverser)
{
	PROF_EVENT("Render.Subspace.CollectStatic");
	ClearStaticGraph(Input);
	ClearDynamicQueues(Input);
	Input.SpotMatrixDraws.reset();
	Input.Roots.clear();
	Input.DebugPortals.clear();
	Input.CasterFrustums.clear();
	if (!Input.BuildStaticShadowDraws || !Input.DrawStatic || !Input.Sector || Input.Decorative)
	{
		Input.SpotStaticDraws.reset();
	}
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
		if (Input.BuildStaticShadowDraws)
		{
			BuildSpotStaticDraws(Input);
		}
	}
	if (Input.DrawDynamic)
	{
		for (auto& Root : Input.Roots)
		{
			Input.CasterFrustums[Root.Sector].push_back(&Root.Frustum);
		}
	}
}

static void RestoreStaticItems(mapSorted_T& Queue, mapSorted_T& StaticItems)
{
	Queue.clear();
	for (const auto& Node : StaticItems)
	{
		Queue.insertInAnyWay(Node.key, Node.val);
	}
}

static void ResetDynamicView(SubspaceCapture::Graph& Input)
{
	ClearDynamicQueues(Input);
	RestoreStaticItems(Input.mapSorted, Input.StaticSorted);
	RestoreStaticItems(Input.mapEmissive, Input.StaticEmissive);
	RestoreStaticItems(Input.mapWmark, Input.StaticWmark);
}

void SubspaceCapture::FinishDynamicView(Graph& Input)
{
	if (Input.BuildSpotDraws && g_SpotShadowRecordingMode && !Input.Visuals.empty())
	{
		BuildSpotMatrixDraws(Input);
	}
	else
	{
		Input.SpotMatrixDraws.reset();
	}
}

void SubspaceCapture::CaptureDynamics(bool Enabled)
{
	PROF_EVENT("Render.Subspace.CurrentDynamics");
	auto& Read = Batches[ReadIndex];
	xr_hash_map<const ISpatial*, CasterSnapshot> Casters;
	VisualCache Visuals;
	xr_vector<ISpatialShared> Candidates;
	const auto* Player = Enabled ? dynamic_cast<CObject*>(GActorInterface) : nullptr;
	StaticGraphOptions CaptureOptions{};
	CaptureOptions.Phase = CRender::PHASE_SMAP;
	const auto* Previous = std::exchange(R_dsgraph_structure::SubspaceOptions, &CaptureOptions);
	xr_scope_exit Restore([Previous] { R_dsgraph_structure::SubspaceOptions = Previous; });

	for (u32 Pass = 0; Pass < Read.Count; ++Pass)
	{
		auto& Input = *Read.Graphs[Pass];
		if (!Input.DrawDynamic && !Input.Decorative)
		{
			continue;
		}

		// Keep static passes and portal frustums intact even when this view is reused.
		ResetDynamicView(Input);
		if (!Enabled)
		{
			Input.SpotMatrixDraws.reset();
			continue;
		}

		// Keep the capture camera unchanged for static cascade reuse checks.
		CaptureOptions = Input.Options;
		CaptureOptions.Camera = Device.vCameraPosition;
		CaptureOptions.Fov = Device.fFOV;
		auto* Light = Input.Spot ? static_cast<light*>(Input.Spot->dcast_Light()) : nullptr;
		const auto* Ignored = Light && Light->ignore_object ? Light->ignore_object->SpatialComponent.get() : nullptr;
		const auto Collect = [&](const ISpatialShared& Spatial)
		{
			if (!Spatial || (!Input.Decorative && Spatial.get() == Ignored))
			{
				return;
			}
			auto* Renderable = Spatial->dcast_Renderable();
			const auto* Object = Spatial->dcast_CObject();
			if (!Renderable || (Object && Object->getDestroy()))
			{
				return;
			}
			if (!Input.Decorative)
			{
				if (Input.Type == ViewType::Sun && Player && Object && (Object == Player || Object->H_Root() == Player))
				{
					return;
				}
				Spatial->spatial_updatesector();
				const auto Sector = Input.CasterFrustums.find(Spatial->sector);
				if (Sector == Input.CasterFrustums.end() || std::ranges::none_of(Sector->second, [&](const CFrustum* Frustum)
				{
					return Frustum->testSphere_dirty(Spatial->sphere.P, Spatial->sphere.R);
				}))
				{
					return;
				}
			}

			// Collect attachments and freeze the camera pose just once for all shadow views.
			auto [It, Inserted] = Casters.try_emplace(Spatial.get());
			if (Inserted)
			{
				CaptureCaster(*Renderable, It->second, Visuals);
			}
			for (const auto& Draw : It->second.Draws)
			{
				CollectVisual(Input, *Draw.Visual, Draw, CaptureOptions, {});
			}
		};

		if (Input.Decorative)
		{
			if (Light)
			{
				for (auto* Object : Light->decor_object)
				{
					if (Object && !Object->getDestroy())
					{
						Collect(Object->SpatialComponent);
					}
				}
			}
		}
		else
		{
			Candidates.clear();
			g_SpatialSpace->q_frustum(Candidates, ISpatial_DB::O_ORDERED,
				ESPATIAL_TYPE::RENDERABLE | ESPATIAL_TYPE::RENDERABLESHADOW, Input.Frustum);
			for (const auto& Spatial : Candidates)
			{
				Collect(Spatial);
			}
		}

		FinishDynamicView(Input);
	}
}

xr_shared_ptr<const SubspaceCapture::VisualSnapshot> SubspaceCapture::SnapshotVisual(VisualCache& Write, dxRender_Visual& Visual)
{
	if (const auto It = Write.find(&Visual); It != Write.end())
	{
		return It->second;
	}
	auto* Kinematics = (Visual.Type == MT_SKELETON_ANIM || Visual.Type == MT_SKELETON_RIGID)
		? static_cast<CKinematics*>(&Visual) : nullptr;
	const auto* RenderPose = Kinematics ? Kinematics->GetWorldRenderPose() : nullptr;
	if (Kinematics && !RenderPose)
	{
		// Capture runs on the primary thread before game tasks start.
		Kinematics->UCalc_Mutex.Enter();
	}
	xr_scope_exit Unlock([Kinematics, RenderPose]
	{
		if (Kinematics && !RenderPose)
		{
			Kinematics->UCalc_Mutex.Leave();
		}
	});

	auto Result = xr_make_shared<VisualSnapshot>();
	auto& Snapshot = *Result;
	Snapshot.Visual = &Visual;
	Snapshot.Lifetime = Visual.GetShadowLifetime();
	Snapshot.Sphere = RenderPose ? RenderPose->Bounds.sphere : Visual.vis.sphere;
	auto AddChild = [&](dxRender_Visual* Child)
	{
		if (Child)
		{
			if (auto ChildSnapshot = SnapshotVisual(Write, *Child))
			{
				Snapshot.Children.push_back(std::move(ChildSnapshot));
			}
		}
	};

	switch (Visual.Type)
	{
	case MT_PARTICLE_GROUP:
		{
			auto& Group = static_cast<PS::CParticleGroup&>(Visual);
			xrCriticalSectionGuard Guard(Group.onframe_lock);
			for (const auto& Item : Group.items)
			{
				AddChild(Item.root_effect);
				for (auto* Child : Item.children_related)
				{
					AddChild(Child);
				}
				for (auto* Child : Item.children_free)
				{
					AddChild(Child);
				}
			}
		}
		break;
	case MT_SKELETON_ANIM:
	case MT_SKELETON_RIGID:
		{
			if (RenderPose)
			{
				Snapshot.Pose = Kinematics->ShareWorldRenderPalette();
			}
			else
			{
				auto Pose = xr_make_shared<xr_vector<Fmatrix>>();
				Pose->reserve(Kinematics->LL_BoneCount());
				for (u16 Bone = 0; Bone < Kinematics->LL_BoneCount(); ++Bone)
				{
					Pose->push_back(Kinematics->bone_instances[Bone].mRenderTransform);
				}
				Snapshot.Pose = std::move(Pose);
			}
			auto* Lod = Kinematics->m_lod;
			if (Lod)
			{
				Snapshot.Lod = SnapshotVisual(Write, *Lod);
			}
			if (RenderPose)
			{
				for (auto* Child : RenderPose->Children)
				{
					AddChild(Child);
				}
				break;
			}
		}
		[[fallthrough]];
	case MT_HIERRARHY:
		for (auto* Child : static_cast<FHierrarhyVisual&>(Visual).children)
		{
			AddChild(Child);
		}
		break;
	default:
		const bool Skinned = Visual.Type == MT_SKELETON_GEOMDEF_PM || Visual.Type == MT_SKELETON_GEOMDEF_ST;
		auto* Mesh = Skinned ? static_cast<CSkeletonX*>(&Visual) : nullptr;
		const auto* Skeleton = Mesh ? Mesh->GetSkeleton() : nullptr;
		const auto* ParentPose = Skeleton ? Skeleton->GetWorldRenderPose() : nullptr;
		if (!Mesh || (ParentPose ? Mesh->IsVisibleInWorldPose(*ParentPose) : Mesh->get_simple_visible()))
		{
			Snapshot.Shader = Visual.shader;
		}
		if (g_SpotShadowRecordingMode && Snapshot.Shader)
		{
			if (Visual.Type == MT_NORMAL)
			{
				const auto& MeshVisual = static_cast<const Fvisual&>(Visual);
				const IRender_Mesh* Mesh = MeshVisual.m_fast ? MeshVisual.m_fast : static_cast<const IRender_Mesh*>(&MeshVisual);
				Snapshot.ShadowMesh = {Mesh->rm_geom, Mesh->vBase, Mesh->vCount, Mesh->iBase, Mesh->dwPrimitives};
			}
			else if (Visual.Type == MT_SKELETON_GEOMDEF_ST || Visual.Type == MT_SKELETON_GEOMDEF_PM)
			{
				const auto& Mesh = static_cast<const CSkeletonX&>(Visual);
				const auto& Windows = Mesh.GetShadowLodWindows();
				const auto BoneCount = Mesh.GetHardwareShadowBoneCount();
				if (BoneCount && (Visual.Type == MT_SKELETON_GEOMDEF_ST || Windows))
				{
					Snapshot.ShadowMesh = {Mesh.rm_geom, 0, Mesh.vCount, 0, Mesh.dwPrimitives, BoneCount, Windows};
				}
			}
		}
		if (auto* Particle = Visual.dcast_ParticleCustom())
		{
			Snapshot.Particle = true;
			Snapshot.HudParticle = Particle->GetHudMode();
		}
		break;
	}
	Write.emplace(&Visual, Result);
	return Result;
}

void SubspaceCapture::CollectVisual(Graph& Graph, const VisualSnapshot& Visual, const CasterSnapshot::Draw& Draw,
	const StaticGraphOptions& Options, const xr_shared_ptr<const xr_vector<Fmatrix>>& Pose)
{
	if (Visual.Lifetime.expired())
	{
		return;
	}
	Fvector Center;
	Draw.Transform.transform_tiny(Center, Visual.Sphere.P);
	if (!IsDynamicShadowVisualValuable(Visual.Sphere, Center, Options, opt_dynamic, false))
	{
		return;
	}

	const float Distance = Options.Camera.distance_to_sqr(Center) + EPS;
	const float SSA = Visual.Sphere.R / Distance;
	if (Visual.Lod && SSA * 0.5f < Options.LodA)
	{
		CollectVisual(Graph, *Visual.Lod, Draw, Options, Pose);
		return;
	}
	if (!Visual.Children.empty())
	{
		for (const auto& Child : Visual.Children)
		{
			CollectVisual(Graph, *Child, Draw, Options,
				Visual.Pose ? Visual.Pose : Pose);
		}
		return;
	}
	if (SSA <= Options.Discard || !Visual.Shader._get() || Visual.HudParticle)
	{
		return;
	}

	auto* Element = Visual.Shader->E[SE_R2_SHADOW]._get();
	auto* Special = Visual.Shader->E[4]._get();
	const auto& Mask = Options.PassMask;
	const bool HasScope = Special && Special->flags.bScopeMask && Mask[0];
	if ((!Element && !HasScope) || !Graph.Visuals.try_emplace(Visual.Visual, Graph::VisualLifetime{
		Visual.Lifetime, Draw.Visual->Lifetime, Visual.Shader, Pose, Visual.Sphere.R,
		Graph.Type == ViewType::Spot ? Visual.ShadowMesh : ShadowMeshSnapshot{}}).second)
	{
		return;
	}
	const _MatrixItem Item{SSA, nullptr, Visual.Visual, Draw.Transform};
	if (HasScope)
	{
		Graph.ScopeMask.insertInAnyWay(Distance, {Item, Special});
	}
	if (!Element)
	{
		return;
	}
	if (Mask[Element->flags.iPriority / 2])
	{
		if (Visual.Particle || Element->flags.bStrictB2F)
		{
			Graph.mapSorted.insertInAnyWay(Distance, {Item, Element});
			return;
		}
		if (Element->flags.bEmissive && Special)
		{
			Graph.mapEmissive.insertInAnyWay(Distance, {Item, Special});
		}
		if (Element->flags.bWmark && Mask[2])
		{
			Graph.mapWmark.insertInAnyWay(Distance, {Item, Element});
			return;
		}
	}
	InsertMatrixPasses(Graph.MatrixPasses, *Element, Mask, Item);
}

void SubspaceCapture::ClearSunActorGraph()
{
	ClearStaticGraph(SunActorGraph);
	ClearDynamicQueues(SunActorGraph);
}

void SubspaceCapture::CaptureSunActor(bool Enabled)
{
	ClearSunActorGraph();
	SunActor.Draws.clear();
	SunActorVisuals.clear();
	auto* Actor = Enabled ? dynamic_cast<CObject*>(GActorInterface) : nullptr;
	if (!Actor || Actor->getDestroy())
	{
		return;
	}
	const auto& Spatial = Actor->SpatialComponent;
	constexpr auto RenderableFlags = ESPATIAL_TYPE::RENDERABLE | ESPATIAL_TYPE::RENDERABLESHADOW;
	if (!Spatial || (Spatial->type & RenderableFlags) == ESPATIAL_TYPE::NONE)
	{
		return;
	}
	PROF_EVENT("Render.SunShadow.CaptureActor");
	SunActor.Sphere = Spatial->sphere;
	CaptureCaster(*Actor, SunActor, SunActorVisuals);
}

SubspaceCapture::~SubspaceCapture()
{
	StopPoses();
}

void SubspaceCapture::StopPoses()
{
	if (PoseWorker.joinable())
	{
		PoseWorker.request_stop();
		PoseWork.release();
		PoseWorker.join();
	}
	ShadowPoses.clear();
}

void SubspaceCapture::QueuePose(IRenderVisual* Visual)
{
	auto* Bones = static_cast<CKinematics*>(PKinematics(Visual));
	if (Bones && Bones->CanPublishWorldRenderPose() && Bones->QueueWorldRenderPose())
	{
		ShadowPoses.push_back({Bones, Bones->GetShadowLifetime()});
	}
}

// Avoid waking the whole scheduler for dozens of very small view or bone jobs.
// Striding also spreads the large sun views across different tasks.
template <typename Work>
static void ForDynamicInputs(size_t Count, const Work& Process)
{
	const size_t Tasks = std::min<size_t>(4, Count);
	if (Tasks == 0)
	{
		return;
	}
	xr_parallel_for(size_t(0), Tasks, [&](size_t First)
	{
		for (size_t Index = First; Index < Count; Index += Tasks)
		{
			Process(Index);
		}
	});
}

struct SubspaceCapture::PoseBatch
{
	CKinematics::PaletteBatch Palettes;
};

void SubspaceCapture::CalculatePoses(PoseBatch& Batch)
{
	PROF_EVENT("Render.WorldBones.Prepare");
	if (ShadowPoses.size() >= 4)
	{
		for (auto& Input : ShadowPoses)
		{
			Input.Matrices = !Input.Lifetime.expired() && Input.Bones->BeginPoseMatrices();
		}
		ForDynamicInputs(ShadowPoses.size(), [&](size_t Index)
		{
			const auto& Input = ShadowPoses[Index];
			if (Input.Matrices && !Input.Lifetime.expired())
			{
				Input.Bones->CalculatePoseMatrices();
			}
		});
	}
	for (const auto& Input : ShadowPoses)
	{
		if (!Input.Lifetime.expired())
		{
			Input.Bones->PublishWorldRenderPose(Input.Matrices, &Batch.Palettes);
		}
	}
	for (const auto& Input : ShadowPoses)
	{
		if (!Input.Lifetime.expired())
		{
			Input.Bones->FinishWorldRenderPose();
		}
	}
	ShadowPoses.clear();
}

void SubspaceCapture::StartFrame(xr_delegate<void()> Work)
{
	// One producer owns the live animation callbacks and the published view
	// batch. The task scheduler may only distribute independent computations.
	if (!PoseWorker.joinable())
	{
		PoseWorker = std::jthread([this, Work](std::stop_token Stop)
		{
			const Platform::ScopedEngineFloatingPointMode FloatingPointMode;
			Platform::SetThreadName("X-Ray World Dynamics");
			PROF_THREAD("X-Ray World Dynamics");
			for (;;)
			{
				PoseWork.acquire();
				if (Stop.stop_requested())
				{
					return;
				}
				Device.RunRenderPreparation(Work);
			}
		});
	}
	PoseWork.release();
}

void SubspaceCapture::CaptureCurrentDynamics(bool SunEnabled, const xr_vector<ISpatialShared>* Scene, xr_atomic_bool& GameInputsReady, xr_delegate<void()> PublishCamera)
{
	PROF_EVENT("Render.Subspace.CurrentDynamics");
	auto& Read = Batches[ReadIndex];
	const u32 Count = Scene ? Read.Count : 0;
	auto* Player = dynamic_cast<CObject*>(GActorInterface);
	constexpr auto Flags = ESPATIAL_TYPE::RENDERABLE | ESPATIAL_TYPE::RENDERABLESHADOW;
	const bool DrawActor = SunEnabled && !SunActor.Draws.empty();

	struct Candidate
	{
		Fsphere Sphere;
		IRender_Sector* Sector;
		IRenderable* Renderable;
		const ISpatial* Spatial;
		bool PlayerOwned;
	};
	struct View
	{
		xr_vector<u32> Visible;
		xr_vector<const CasterSnapshot*> Casters;
		const ISpatial* Ignored = nullptr;
	};
	xr_vector<View> Views(Count);
	xr_vector<Candidate> Candidates;
	if (Scene)
	{
		PROF_EVENT("Render.Subspace.SnapshotBounds");
		Candidates.reserve(Scene->size());
		for (const auto& Spatial : *Scene)
		{
			if ((Spatial->type & Flags) == ESPATIAL_TYPE::NONE)
			{
				continue;
			}
			auto* Renderable = Spatial->dcast_Renderable();
			const auto* Object = Spatial->dcast_CObject();
			if (!Renderable || (Object && Object->getDestroy()))
			{
				continue;
			}
			Spatial->spatial_updatesector();
			Candidates.push_back({Spatial->sphere, Spatial->sector, Renderable, Spatial.get(),
				Player && Object && (Object == Player || Object->H_Root() == Player)});
		}
		for (u32 Pass = 0; Pass < Count; ++Pass)
		{
			const auto& Input = *Read.Graphs[Pass];
			auto* Light = Input.Spot ? static_cast<light*>(Input.Spot->dcast_Light()) : nullptr;
			Views[Pass].Ignored = Light && Light->ignore_object ? Light->ignore_object->SpatialComponent.get() : nullptr;
		}
	}

	// Only the actor has been published. Finish sector updates before starting
	// world animation and use immutable bounds for parallel culling.
	xr_task_group Culling;
	Culling.run([&]
	{
		ForDynamicInputs(Count, [&](size_t Pass)
		{
			PROF_EVENT("Render.Subspace.CullView");
			const auto& Input = *Read.Graphs[Pass];
			if (!Input.DrawDynamic || Input.Decorative || Input.CasterFrustums.empty())
			{
				return;
			}
			auto& View = Views[Pass];
			for (u32 Index = 0; Index < Candidates.size(); ++Index)
			{
				const auto& Item = Candidates[Index];
				if (Item.Spatial == View.Ignored || (Input.Type == ViewType::Sun && Item.PlayerOwned) ||
					!Input.Frustum.testSphere_dirty(Item.Sphere.P, Item.Sphere.R))
				{
					continue;
				}
				const auto Sector = Input.CasterFrustums.find(Item.Sector);
				if (Sector != Input.CasterFrustums.end() && std::ranges::any_of(Sector->second, [&](const CFrustum* Frustum)
				{
					return Frustum->testSphere_dirty(Item.Sphere.P, Item.Sphere.R);
				}))
				{
					View.Visible.push_back(Index);
				}
			}
		});
	});
	PoseBatch Batch;
	CalculatePoses(Batch);
	Culling.wait();

	xr_hash_map<IRenderable*, CasterSnapshot> Casters;
	xr_vector<IRenderable*> Order;
	for (u32 Pass = 0; Pass < Count; ++Pass)
	{
		auto& Input = *Read.Graphs[Pass];
		auto& View = Views[Pass];
		const auto Add = [&](IRenderable* Renderable)
		{
			if (!Renderable)
			{
				return;
			}
			if (DrawActor && Renderable == Player)
			{
				View.Casters.push_back(&SunActor);
				return;
			}
			auto [It, Inserted] = Casters.try_emplace(Renderable);
			if (Inserted)
			{
				Order.push_back(Renderable);
				QueuePose(Renderable->renderable.visual);
			}
			View.Casters.push_back(&It->second);
		};
		if (Input.Decorative)
		{
			if (auto* Light = Input.Spot ? static_cast<light*>(Input.Spot->dcast_Light()) : nullptr)
			{
				for (auto* Object : Light->decor_object)
				{
					if (Object && !Object->getDestroy() && Object->SpatialComponent)
					{
						Add(Object->SpatialComponent->dcast_Renderable());
					}
				}
			}
		}
		for (u32 Index : View.Visible)
		{
			Add(Candidates[Index].Renderable);
		}
	}
	CalculatePoses(Batch);

	// Body callbacks update attached transforms. Gather the resulting submissions
	// once, including skeletons that are only visible in a light's shadow map.
	struct Gather
	{
		struct Draw
		{
			IRenderVisual* Visual;
			Fmatrix Transform;
			CasterSnapshot* Caster;
		};
		SubspaceCapture& Owner;
		xr_vector<Draw> Draws;
		CasterSnapshot* Target = nullptr;

		void Submit(IRenderVisual* Visual, const Fmatrix& Transform)
		{
			if (Visual)
			{
				Owner.QueuePose(Visual);
				Draws.push_back({Visual, Transform, Target});
			}
		}
		void Collect(IRenderable& Renderable, CasterSnapshot& Caster)
		{
			if (auto* Bones = static_cast<CKinematics*>(PKinematics(Renderable.renderable.visual)))
			{
				Bones->PrepareWorldRenderPose();
			}
			Target = &Caster;
			Renderable.CollectShadowVisuals(xr_make_delegate(this, &Gather::Submit));
		}
	} Writer{*this, {}};
	for (auto* Renderable : Order)
	{
		Writer.Collect(*Renderable, Casters.at(Renderable));
	}
	VisualCache Visuals;
	Visuals.reserve(Writer.Draws.size());
	CalculatePoses(Batch);
	for (const auto& Draw : Writer.Draws)
	{
		if (auto* Bones = static_cast<CKinematics*>(PKinematics(Draw.Visual)))
		{
			Bones->PrepareWorldRenderPose();
		}
		if (auto Snapshot = SnapshotVisual(Visuals, *static_cast<dxRender_Visual*>(Draw.Visual)))
		{
			Draw.Caster->Draws.push_back({std::move(Snapshot), Draw.Transform});
		}
	}

	const auto Camera = Device.vCameraPosition;
	const auto Fov = Device.fFOV;
	// All game callbacks and live reads have finished. The batch owns the
	// captured instances even if the game replaces a visual during submission.
	GameInputsReady.store(true, std::memory_order_release);
	GameInputsReady.notify_one();
	{
		PROF_EVENT("Render.WorldBones.BuildPalettes");
		for (const auto& Pose : Batch.Palettes)
		{
			Pose->BuildPalette();
		}
	}
	PublishCamera();
	ForDynamicInputs(Count, [&](size_t Pass)
	{
		PROF_EVENT("Render.Subspace.BuildDynamicView");
		auto& Input = *Read.Graphs[Pass];
		if (!Input.DrawDynamic && !Input.Decorative)
		{
			return;
		}
		ResetDynamicView(Input);
		auto Options = Input.Options;
		Options.Camera = Camera;
		Options.Fov = Fov;
		const auto* Previous = std::exchange(R_dsgraph_structure::SubspaceOptions, &Options);
		xr_scope_exit Restore([Previous] { R_dsgraph_structure::SubspaceOptions = Previous; });
		for (const auto* Caster : Views[Pass].Casters)
		{
			for (const auto& Draw : Caster->Draws)
			{
				CollectVisual(Input, *Draw.Visual, Draw, Options, {});
			}
		}
		FinishDynamicView(Input);
	});
}

void SubspaceCapture::CaptureCaster(IRenderable& Renderable, CasterSnapshot& Caster, VisualCache& Visuals)
{
	struct SubmissionWriter
	{
		SubspaceCapture& Owner;
		CasterSnapshot& Caster;
		VisualCache& Visuals;
		IRenderVisual* Body;

		void Prepare(IRenderVisual* Visual)
		{
			if (auto* Bones = static_cast<CKinematics*>(PKinematics(Visual)))
			{
				if (CKinematics::ReadWorldRenderPose)
				{
					Bones->PrepareWorldRenderPose();
				}
				else
				{
					Bones->CalculateBones(true);
				}
			}
		}

		void Submit(IRenderVisual* Visual, const Fmatrix& Transform)
		{
			if (!Visual)
			{
				return;
			}
			if (Visual != Body)
			{
				Prepare(Visual);
			}
			if (auto Snapshot = Owner.SnapshotVisual(Visuals, *static_cast<dxRender_Visual*>(Visual)))
			{
				Caster.Draws.push_back({std::move(Snapshot), Transform});
			}
		}
	} Writer{*this, Caster, Visuals, Renderable.renderable.visual};
	Writer.Prepare(Writer.Body);
	Renderable.CollectShadowVisuals(xr_make_delegate(&Writer, &SubmissionWriter::Submit));
}

bool SubspaceCapture::HasSunActor(const Graph& View) const
{
	if (!View.DrawDynamic || SunActor.Draws.empty())
	{
		return false;
	}

	// The published portal list belongs to an older camera. Cull the actor against the shadow map itself.
	CFrustum ShadowView;
	Fmatrix Transform = View.Transform;
	ShadowView.CreateFromMatrix(Transform, FRUSTUM_P_LRTB);
	return ShadowView.testSphere_dirty(SunActor.Sphere.P, SunActor.Sphere.R);
}

bool SubspaceCapture::DrawSunActor(R_dsgraph_structure& Renderer, const Graph& View)
{
	PROF_EVENT("Render.SunShadow.DrawActor");
	ClearSunActorGraph();
	SunActorGraph.Type = ViewType::Sun;
	SunActorGraph.Options = View.Options;
	SunActorGraph.Options.Camera = Device.vCameraPosition;
	SunActorGraph.Options.Fov = Device.fFOV;
	for (const auto& Draw : SunActor.Draws)
	{
		CollectVisual(SunActorGraph, *Draw.Visual, Draw, SunActorGraph.Options, {});
	}
	const bool HasSorted = SunActorGraph.mapSorted.size() != 0;
	GraphScope Scope(Renderer, &SunActorGraph);
	Renderer.DrawMatrixPasses(0, false, nullptr, false);
	return HasSorted;
}

void SubspaceCapture::DrawSunActorSorted(R_dsgraph_structure& Renderer)
{
	GraphScope Scope(Renderer, &SunActorGraph);
	Renderer.r_dsgraph_render_sorted();
}

void SubspaceCapture::Publish()
{
	auto& Retired = Batches[ReadIndex];
	auto& Next = Batches[1 - ReadIndex];
	// A stable sun can skip capture while other views still publish a new batch.
	for (u32 Pass = 0; Pass < Retired.Count; ++Pass)
	{
		auto& Slot = Retired.Graphs[Pass];
		if (KeepSun && Slot->Type == ViewType::Sun)
		{
			Next.Append().swap(Slot);
			continue;
		}
		Slot->Spot.reset();
		Slot->Visuals.clear();
	}
	Retired.Count = 0;
	Retired.SpotGraphs.clear();
	ReadIndex = 1 - ReadIndex;
	KeepSun = false;
	Sealed = false;
}

void SubspaceCapture::Reset()
{
	StopPoses();
	CaptureSunActor(false);
	for (auto& Batch : Batches)
	{
		Batch.Graphs.clear();
		Batch.SpotGraphs.clear();
		Batch.Count = 0;
	}
	ReadIndex = 0;
	KeepSun = false;
	Sealed = false;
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
			Input.NearPlane, Input.LodStart, Input.LodEnd, Input.Distortion, Input.PrepareDraws, Options.Fov, Options.FarPlane,
			Options.FogDistance, Options.FullDetailScale, Options.OptimizationLevel, Options.OptimizeShadows,
			Options.Discard, Options.LodA, Options.LodB, Options.DetailRange);
	};
	return Settings(*this) == Settings(Other) &&
		Options.Camera.similar(Other.Options.Camera, EPS_S) &&
		std::memcmp(&Transform, &Other.Transform, sizeof(Transform)) == 0;
}

void StaticSceneCapture::Queue(CRender& Renderer)
{
	PROF_EVENT("Render.StaticScene.Queue");
	CameraInput Input{};
	Input.Options = Renderer.GetStaticGraphOptions();
	Input.Transform = Device.mFullTransform;
	Input.Direction = Device.vCameraDirection;
	Input.Up = Device.vCameraTop;
	Input.Aspect = Device.fASPECT;
	Input.NearPlane = Device.fViewportNear;
	// The captured graph can be drawn the following frame. Use the last live LOD values and verify them at draw time.
	Input.LodStart = r_ssaGLOD_start;
	Input.LodEnd = r_ssaGLOD_end;
	Input.Frame = Device.dwFrame;
	Input.Sector = Renderer.pLastSector;
	Input.StaticModel = g_pGameLevel->ObjectSpace.GetStaticModel();
	Input.DetectSector = !Input.Sector || !Renderer.vLastCameraPos.similar(Input.Options.Camera, EPS_S);
	Input.SingleSector = Renderer.Sectors.size() == 1;
	Input.DrawPortals = psGameFlags.test(rsDrawPortals);
	Input.Distortion = Renderer.o.distortion_enabled;
	Input.PrepareDraws = g_CameraStaticDrawPrepare != 0;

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
		{
			xrCriticalSectionGuard Guard(&InputLock);
			if (State.load(std::memory_order_relaxed) == WorkState::Stopped)
			{
				return;
			}
			if (CameraQueued && !WorldReady)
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
	}
}

void StaticSceneCapture::Build(CRender& Renderer, CameraInput Input, u32 Version)
{
	PROF_EVENT("Render.StaticScene.BuildGraph");
#ifdef IXRAY_PROFILER
	OPTICK_TAG("Device frame", Input.Frame);
#endif
	auto& Output = Frames[1 - ReadIndex];
	OpaqueDraws[1 - ReadIndex].Source = nullptr;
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
	auto& Occlusion = Output[DeferredPass].Graph.Occlusion;
	{
		PROF_EVENT("Render.StaticScene.HOM");
		Renderer.HOM.CaptureStaticView(Occlusion, Frustum, Input.Transform, Input.Options.Camera, Input.Frame);
	}
	OcclusionRevision.store(Version, std::memory_order_release);
	for (u32 Index = DeferredPass; Index < PassCount; ++Index)
	{
		const bool Deferred = Index == DeferredPass;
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
		Graph.Options.Phase = CRender::PHASE_NORMAL;
		Graph.Options.PassMask[0] = Deferred;
		Graph.Options.PassMask[1] = !Deferred;
		Graph.Options.PassMask[2] = Deferred;
		Graph.Options.Distortion = !Deferred && Input.Distortion;
		if (!Deferred)
		{
			Graph.Occlusion.Enabled = Occlusion.Enabled;
		}
		Pass.Sector = Input.Sector;
		ClearStaticGraph(Graph);
	}

	// Both camera passes see the same roots, LOD thresholds and HOM. Only material routing differs.
	auto& Main = Output[DeferredPass];
	auto& Forward = Output[ForwardPass];
	auto& Graph = Main.Graph;
	const auto& Previous = Frames[ReadIndex][DeferredPass];
	Graph.Previous = Previous.Ready && Previous.Graph.Frame == Input.Frame - 1 &&
		Previous.Sector == Main.Sector ? &Previous.Graph : nullptr;
	if (Input.SingleSector)
	{
		Main.PortalPath.clear();
		R_dsgraph_structure::CaptureStaticRoot(Input.Sector->root(), Frustum, Graph, &Forward.Graph);
	}
	else
	{
		Traverser.TraverseStatic(Input.Sector, Frustum, Input.Transform, Input.NearPlane, Input.DrawPortals, Graph,
			Input.Options.Camera, CPortalTraverser::VQ_SSA | CPortalTraverser::VQ_FADE | CPortalTraverser::VQ_HOM, true);
		Main.PortalPath = Traverser.CrossedPortals;
		for (const auto& Root : Traverser.StaticRoots)
		{
			if (Graph.Cancelled())
			{
				return;
			}
			R_dsgraph_structure::CaptureStaticRoot(Root.Sector->root(), Root.Frustum, Graph, &Forward.Graph);
		}
	}
	Forward.PortalPath = Main.PortalPath;
	if (Input.PrepareDraws && !Graph.Cancelled())
	{
		OpaqueDraws[1 - ReadIndex].Build(Graph, Input.LodStart, Input.LodEnd);
	}
	Main.Ready = Forward.Ready = !Graph.Cancelled();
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
	return &Frames[1 - ReadIndex][DeferredPass].Graph.Occlusion;
}

bool StaticSceneCapture::Adopt(CRender& Renderer, bool Deferred, bool SingleSector)
{
	PROF_EVENT("Render.StaticScene.Adopt");
	auto& Input = Frames[ReadIndex][Deferred ? DeferredPass : ForwardPass];
	const auto& Options = Input.Graph.Options;
	if (!Input.Ready || Input.Consumed || Input.Graph.Frame != Device.dwFrame - 1 ||
		Input.Sector != Renderer.pLastSector || PublishedInput.SingleSector != SingleSector || Options.Phase != Renderer.phase ||
		Options.Distortion != bool(Renderer.o.distortion) || Input.Graph.Occlusion.Enabled != Renderer.HOM.IsEnabled() ||
		Options.OptimizationLevel != opt_static || Options.OptimizeShadows != bool(ps_r__common_flags.test(RFLAG_OPT_SHAD_GEOM)) ||
		Options.FullDetailScale != ps_r1_full_detail_distance_scale ||
		!std::ranges::equal(Options.PassMask, Renderer.pmask) || !Renderer.CanAdoptStaticGraph())
	{
		return false;
	}
	// A sector can stay visible while the opening through which it was captured changes.
	if (!SingleSector && !std::ranges::equal(Input.PortalPath, PortalTraverser.CrossedPortals))
	{
		PROF_EVENT("Render.StaticScene.PortalFallback");
		return false;
	}

	constexpr float MinCameraAlignment = 0.9961947f; // cos(5 degrees)
	constexpr float MaxCameraDisplacementSquared = .25f * .25f;
	if (PublishedInput.Direction.dotproduct(Device.vCameraDirection) < MinCameraAlignment ||
		 PublishedInput.Up.dotproduct(Device.vCameraTop) < MinCameraAlignment ||
		 Options.Camera.distance_to_sqr(Device.vCameraPosition) > MaxCameraDisplacementSquared ||
		 std::abs(Options.Fov - Device.fFOV) > 1.f ||
		 !fsimilar(PublishedInput.Aspect, Device.fASPECT, EPS_S))
	{
		PROF_EVENT("Render.StaticScene.ViewFallback");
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
	// Both passes share the same set of visible level meshes.
	for (auto* Visual : Frames[ReadIndex][DeferredPass].Graph.Seen)
	{
		Visual->vis.marker = Renderer.marker;
	}
	if (Deferred && g_CameraStaticDrawPrepare && OpaqueDraws[ReadIndex].Source)
	{
		Renderer.SetCameraStaticDraws(OpaqueDraws[ReadIndex]);
	}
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
	PublishedInput = ActiveInput;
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

bool CRender::AdoptStaticScene(bool Deferred, bool SingleSector)
{
	return StaticCapture && !Device.dwPrecacheFrame && !val_feedback && !psDeviceFlags.test(rsClearBB) &&
		StaticCapture->Adopt(*this, Deferred, SingleSector);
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

void CRender::ResetSceneCapture()
{
	if (PublishWorldPoses)
	{
		WaitForDynamics();
	}
	xrCriticalSectionGuard Guard(GamePreparationLock);
	GamePreparationFrame = u32(-1);
	WorldBoneFrame = u32(-1);
	WorldBones.store(WorldBoneState::Idle, std::memory_order_relaxed);
	WorldRenderables.clear();
	WorldLights.clear();
	WorldBoneInputs.clear();
	DiscardCameraStaticDraws();
	SpotShadowRecorder.reset();
	SunShadowRecorder.reset();
	RainShadowRecorder.reset();
	for (auto& Graph : ReflectionGraphs)
	{
		Graph.reset();
	}
	StaticCapture.reset();
	Subspaces.Reset();
}

xr_delegate<void()> CRender::GetGameRenderPreparation()
{
	WorldBoneFrame = u32(-1);
	WorldBones.store(WorldBoneState::Idle, std::memory_order_relaxed);
	WorldBoneInputs.clear();
	CKinematics::ReadWorldRenderPose = false;
	const bool LevelReady = !Device.dwPrecacheFrame && g_pGameLevel && g_pGameLevel->bReady;
	const bool PrepareDynamic = LevelReady && !m_bFirstFrameAfterReset && !Sectors.empty() && psDeviceFlags.test(rsDrawDynamic) &&
		g_pGamePersistent && g_pGamePersistent->Environment().CurrentEnv &&
		(!g_pGamePersistent->m_pMainMenu || !g_pGamePersistent->m_pMainMenu->CanSkipSceneRendering());
	if (StaticCapture && !Subspaces.CanQueueViews() && StaticCapture->StaticJobsReady())
	{
		Subspaces.Publish();
	}
	PublishWorldPoses = g_PrepareWorldBones == 2 && PrepareDynamic;
	if (g_PrepareWorldBones && PrepareDynamic)
	{
		WorldBoneFrame = Device.dwFrame;
		WorldBoneView = Device.mFullTransform;
	}
	if (PublishWorldPoses)
	{
		// Freeze inputs before the render thread starts queuing next frame's views.
		CaptureShadowViews = StaticCapture && Subspaces.HasPublishedViews();
		CaptureActorShadow = !o.sunstatic && Lights.sun_adapted._get();
		GameInputsReady.store(false, std::memory_order_relaxed);
		ActorPoseReady.store(false, std::memory_order_relaxed);
		WorldBones.store(WorldBoneState::Running, std::memory_order_release);
		Subspaces.StartFrame(xr_make_delegate(this, &CRender::PrepareCurrentDynamics));
		return xr_make_delegate(this, &CRender::WaitForGameInputs);
	}
	Subspaces.CaptureSunActor(PrepareDynamic && !o.sunstatic && Lights.sun_adapted._get());
	if (g_PrepareWorldBones && PrepareDynamic)
	{
		QueueWorldBones();
	}
	if (StaticCapture)
	{
		Subspaces.CaptureDynamics(PrepareDynamic);
	}
	if (WorldBoneInputs.empty())
	{
		return {};
	}
	GamePreparationFrame = Device.dwFrame;
	WorldBones.store(WorldBoneState::Pending, std::memory_order_release);
	return xr_make_delegate(this, &CRender::PrepareGameRendering);
}

void CRender::PrepareCurrentDynamics()
{
	PROF_EVENT("Render.Subspace.PrepareFrame");
	const bool Previous = std::exchange(CKinematics::ReadWorldRenderPose, true);
	xr_scope_exit Restore([Previous] { CKinematics::ReadWorldRenderPose = Previous; });
	// First-person legs copy the actor's pose. Publish that dependency before
	// querying the world so HUD submission can overlap the remaining casters.
	Subspaces.CaptureSunActor(CaptureActorShadow);
	ActorPoseReady.store(true, std::memory_order_release);
	ActorPoseReady.notify_one();
	xr_vector<ISpatialShared> Objects;
	auto* Scene = CaptureShadowViews ? &Objects : nullptr;
	QueueWorldBones(Scene);
	Subspaces.CaptureCurrentDynamics(CaptureActorShadow, Scene, GameInputsReady, xr_make_delegate(this, &CRender::PublishCameraPoses));
	WorldBones.store(WorldBoneState::Ready, std::memory_order_release);
	WorldBones.notify_all();
}

void CRender::PublishCameraPoses()
{
	WorldBones.store(WorldBoneState::Captured, std::memory_order_release);
	WorldBones.notify_all();
}

void CRender::WaitForGameInputs()
{
	PROF_EVENT("Render.Subspace.WaitForGameInputs");
	GameInputsReady.wait(false, std::memory_order_acquire);
}

void CRender::WaitForDynamics()
{
	auto State = WorldBones.load(std::memory_order_acquire);
	while (State == WorldBoneState::Running || State == WorldBoneState::Captured)
	{
		PROF_EVENT("Render.Subspace.WaitForDynamics");
		WorldBones.wait(State, std::memory_order_acquire);
		State = WorldBones.load(std::memory_order_acquire);
	}
}

void CRender::PrepareGameRendering()
{
	if (g_AppInfo.IsPrimaryThread())
	{
		// The task scheduler can run pending work on the thread joining the game tasks.
		return;
	}
	xrCriticalSectionGuard Guard(GamePreparationLock);
	if (GamePreparationFrame != Device.dwFrame)
	{
		return;
	}
	auto State = WorldBoneState::Pending;
	if (WorldBones.compare_exchange_strong(State, WorldBoneState::Running, std::memory_order_acq_rel))
	{
		xr_scope_exit Ready([this]
		{
			WorldBones.store(WorldBoneState::Ready, std::memory_order_release);
			WorldBones.notify_one();
		});
		Device.RunRenderPreparation(xr_make_delegate(this, &CRender::CalculateWorldBones));
	}
}

void CRender::OnRenderTasksFinished()
{
	// A skipped render may never have consumed the published shadow queues.
	if (PublishWorldPoses)
	{
		WaitForDynamics();
	}
	CKinematics::ReadWorldRenderPose = false;
	if (StaticCapture && Subspaces.HasQueuedViews())
	{
		Subspaces.Seal();
	}
}

void CRender::FinishStaticSceneFrame()
{
	if (StaticCapture)
	{
		StaticCapture->TryPublish();
	}
	Device.FlushRenderPreparationCallbacks();
}
