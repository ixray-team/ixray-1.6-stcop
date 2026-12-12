#include "stdafx.h"
#include "StaticSceneCapture.h"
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
thread_local SubspaceCapture::Submissions* SubspaceCapture::Recording = nullptr;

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

void SubspaceCapture::RecordVisual(dxRender_Visual* Visual, const Fmatrix* Transform, bool Ignore)
{
	if (Recording && Visual)
	{
		Recording->push_back({Visual, Visual->GetShadowLifetime(), *Transform, Ignore});
	}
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
	BuildStatic(Input, Traverser);
}

void SubspaceCapture::BuildStatic(Graph& Input, CPortalTraverser& Traverser)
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
	Input.DynamicCasters.clear();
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
		g_SpatialSpace->q_frustum(Input.Casters, ISpatial_DB::O_ORDERED,
			ESPATIAL_TYPE::RENDERABLE | ESPATIAL_TYPE::RENDERABLESHADOW, Input.Frustum);
	}
}

void SubspaceCapture::Seal()
{
	if (!Sealed)
	{
		Batches[1 - ReadIndex].RecordedCasters.swap(RecordedCasters);
		Sealed = true;
	}
}

bool SubspaceCapture::PrepareDynamicInputs()
{
	PROF_EVENT("Render.Subspace.SealInputs");
	auto& Write = Batches[1 - ReadIndex];
	Write.CasterSnapshots.clear();
	Write.DynamicOptimization = opt_dynamic;
	CFrustum MainView;
	MainView.CreateFromMatrix(Device.mFullTransform, FRUSTUM_P_LRTB | FRUSTUM_P_FAR);
	auto* ViewObject = g_pGameLevel ? g_pGameLevel->CurrentViewEntity() : nullptr;
	const auto* ViewRoot = ViewObject ? ViewObject->H_Root() : nullptr;
	const auto* ActorObject = g_pGameLevel ? g_pGameLevel->CurrentEntity() : nullptr;
	const auto* ActorRoot = ActorObject ? ActorObject->H_Root() : nullptr;
	const auto* Player = dynamic_cast<CObject*>(GActorInterface);
	const auto Queue = [&](const ISpatialShared& Spatial, bool Decorative)
	{
		auto [It, Inserted] = Write.CasterSnapshots.try_emplace(Spatial);
		auto& Caster = It->second;
		if (Inserted)
		{
			Caster.Sector = Spatial->sector;
			Caster.Sphere = Spatial->sphere;
			const auto* Object = Spatial->dcast_CObject();
			const auto* Root = Object ? Object->H_Root() : nullptr;
			const bool ViewOwned = Root && (Root == ViewRoot || Root == ActorRoot);
			// The primary renderer can still reference the view entity and its attachments outside the frustum.
			Caster.GameOwned = !ViewOwned && !MainView.testSphere_dirty(Caster.Sphere.P, Caster.Sphere.R);
			constexpr auto RenderableFlags = ESPATIAL_TYPE::RENDERABLE | ESPATIAL_TYPE::RENDERABLESHADOW;
			if (ViewOwned && !Object->getDestroy() &&
				(Spatial->type & RenderableFlags) == ESPATIAL_TYPE::RENDERABLESHADOW)
			{
				// Shadow-only view models skip the camera pass. Update them before the game thread starts the capture.
				auto* Renderable = Spatial->dcast_Renderable();
				if (auto* Bones = Renderable ? static_cast<CKinematics*>(PKinematics(Renderable->renderable.visual)) : nullptr)
				{
					PROF_EVENT("Render.Subspace.ViewShadowPose");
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
			if (!Caster.GameOwned && !Write.RecordedCasters.contains(Spatial))
			{
				if (auto* Renderable = Spatial->dcast_Renderable())
				{
					if (auto* Visual = static_cast<dxRender_Visual*>(Renderable->renderable.visual))
					{
						Caster.Fallback = {Visual, Visual->GetShadowLifetime(), Renderable->renderable.xform, false};
					}
				}
			}
		}
		Caster.RefreshPose |= !Decorative && Caster.GameOwned && Spatial->dcast_CObject() &&
			Device.vCameraPosition.distance_to_sqr(Caster.Sphere.P) <= 10000.f;
		return &Caster;
	};

	for (u32 Pass = 0; Pass < Write.Count; ++Pass)
	{
		auto& Input = *Write.Graphs[Pass];
		Input.DynamicCasters.clear();
		if (!Input.DrawDynamic && !Input.Decorative)
		{
			continue;
		}
		auto* Light = Input.Spot ? static_cast<light*>(Input.Spot->dcast_Light()) : nullptr;
		if (Input.Decorative)
		{
			if (Light)
			{
				for (auto* Object : Light->decor_object)
				{
					if (Object && !Object->getDestroy())
					{
						Input.DynamicCasters.push_back(Queue(Object->SpatialComponent, true));
					}
				}
			}
			continue;
		}

		const auto* Ignored = Light && Light->ignore_object ? Light->ignore_object->SpatialComponent.get() : nullptr;
		for (const auto& Spatial : Input.Casters)
		{
			if (Spatial.get() == Ignored || !Spatial->dcast_Renderable() || !Input.CasterFrustums.contains(Spatial->sector))
			{
				continue;
			}
			if (Input.Type == ViewType::Sun && Player)
			{
				const auto* Object = Spatial->dcast_CObject();
				if (Object && (Object == Player || Object->H_Root() == Player))
				{
					continue;
				}
			}
			Input.DynamicCasters.push_back(Queue(Spatial, false));
		}
	}
	return !Write.CasterSnapshots.empty();
}

void SubspaceCapture::CaptureDynamics()
{
	PROF_EVENT("Render.Subspace.SnapshotModels");
	StaticGraphOptions CaptureOptions{};
	CaptureOptions.Phase = CRender::PHASE_SMAP;
	R_dsgraph_structure::SubspaceOptions = &CaptureOptions;
	xr_scope_exit Restore([] { R_dsgraph_structure::SubspaceOptions = nullptr; });

	auto& Write = Batches[1 - ReadIndex];
	for (u32 Pass = 0; Pass < Write.Count; ++Pass)
	{
		auto& Graph = *Write.Graphs[Pass];
		std::erase_if(Graph.DynamicCasters, [&](CasterSnapshot* Caster)
		{
			if (!Graph.Decorative)
			{
				const auto Sector = Graph.CasterFrustums.find(Caster->Sector);
				if (Sector == Graph.CasterFrustums.end() ||
					std::ranges::none_of(Sector->second, [&](const CFrustum* Frustum)
					{
						return Frustum->testSphere_dirty(Caster->Sphere.P, Caster->Sphere.R);
					}))
				{
					return true;
				}
			}
			Caster->Used = true;
			return false;
		});
	}
	for (auto& [Spatial, Caster] : Write.CasterSnapshots)
	{
		if (!Caster.Used)
		{
			continue;
		}
		auto* Renderable = Spatial->dcast_Renderable();
		const auto* Object = Spatial->dcast_CObject();
		if (!Renderable || (Object && Object->getDestroy()))
		{
			continue;
		}

		// Only the game-owned, offscreen model may advance a live pose here.
		if (Caster.RefreshPose)
		{
			if (auto* Kinematics = PKinematics(Renderable->renderable.visual))
			{
				Kinematics->CalculateBones(true);
			}
		}

		struct SubmissionWriter
		{
			SubspaceCapture& Owner;
			Batch& Write;
			CasterSnapshot& Caster;

			void Append(dxRender_Visual* Visual, const Fmatrix& Transform, bool Ignore)
			{
				if (Visual)
				{
					if (auto Snapshot = Owner.SnapshotVisual(Write.VisualSnapshots, *Visual))
					{
						Caster.Draws.push_back({std::move(Snapshot), Transform, Ignore});
					}
				}
			}

			void Submit(IRenderVisual* Visual, const Fmatrix& Transform)
			{
				Append(static_cast<dxRender_Visual*>(Visual), Transform, false);
			}
		} Writer{*this, Write, Caster};

		const auto Recorded = Write.RecordedCasters.find(Spatial);
		if (!Caster.GameOwned)
		{
			if (Recorded == Write.RecordedCasters.end())
			{
				if (!Caster.Fallback.Lifetime.expired())
				{
					Writer.Append(Caster.Fallback.Visual, Caster.Fallback.Transform, false);
				}
				continue;
			}
			Caster.Draws.reserve(Recorded->second.size());
			for (const auto& Submission : Recorded->second)
			{
				if (!Submission.Lifetime.expired())
				{
					Writer.Append(Submission.Visual, Submission.Transform, Submission.IgnoreOptimization);
				}
			}
		}
		else
		{
			Renderable->CollectShadowVisuals(xr_make_delegate(&Writer, &SubmissionWriter::Submit));
		}
	}
}

xr_shared_ptr<const SubspaceCapture::VisualSnapshot> SubspaceCapture::SnapshotVisual(VisualCache& Write, dxRender_Visual& Visual, bool UseFramePose)
{
	if (const auto It = Write.find(&Visual); It != Write.end())
	{
		return It->second;
	}
	auto* Kinematics = (Visual.Type == MT_SKELETON_ANIM || Visual.Type == MT_SKELETON_RIGID)
		? static_cast<CKinematics*>(&Visual) : nullptr;
	const auto* RenderPose = Kinematics && UseFramePose ? Kinematics->GetWorldRenderPose() : nullptr;
	if (Kinematics && !RenderPose)
	{
		if (UseFramePose)
		{
			// The actor snapshot is taken before starting the frame's game tasks.
			Kinematics->UCalc_Mutex.Enter();
		}
		else if (!Kinematics->UCalc_Mutex.TryEnter())
		{
			const auto& Previous = Batches[ReadIndex].VisualSnapshots;
			const auto It = Previous.find(&Visual);
			if (It != Previous.end() && !It->second->Lifetime.expired())
			{
				Write.emplace(&Visual, It->second);
				return It->second;
			}
			return {};
		}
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
			if (auto ChildSnapshot = SnapshotVisual(Write, *Child, UseFramePose))
			{
				Snapshot.Children.push_back(std::move(ChildSnapshot));
			}
		}
	};

	switch (Visual.Type)
	{
	case MT_PARTICLE_GROUP:
		{
			Snapshot.ParticleGroup = true;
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
				Snapshot.Lod = SnapshotVisual(Write, *Lod, UseFramePose);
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
		const auto* Skeleton = Mesh && UseFramePose ? Mesh->GetSkeleton() : nullptr;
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
	int DynamicOptimization, bool IgnoreOptimization, const xr_shared_ptr<const xr_vector<Fmatrix>>& Pose)
{
	if (Visual.Lifetime.expired())
	{
		return;
	}
	Fvector Center;
	Draw.Transform.transform_tiny(Center, Visual.Sphere.P);
	if (!IsDynamicShadowVisualValuable(Visual.Sphere, Center, Graph.Options, DynamicOptimization, IgnoreOptimization))
	{
		return;
	}

	const float Distance = Graph.Options.Camera.distance_to_sqr(Center) + EPS;
	const float SSA = Visual.Sphere.R / Distance;
	if (Visual.Lod && SSA * 0.5f < Graph.Options.LodA)
	{
		CollectVisual(Graph, *Visual.Lod, Draw, DynamicOptimization, IgnoreOptimization, Pose);
		return;
	}
	if (!Visual.Children.empty())
	{
		for (const auto& Child : Visual.Children)
		{
			CollectVisual(Graph, *Child, Draw, DynamicOptimization, IgnoreOptimization && !Visual.ParticleGroup,
				Visual.Pose ? Visual.Pose : Pose);
		}
		return;
	}
	if (SSA <= Graph.Options.Discard || !Visual.Shader._get() || Visual.HudParticle)
	{
		return;
	}

	auto* Element = Visual.Shader->E[SE_R2_SHADOW]._get();
	auto* Special = Visual.Shader->E[4]._get();
	const auto& Mask = Graph.Options.PassMask;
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

void SubspaceCapture::BuildDynamic()
{
	PROF_EVENT("Render.Subspace.BuildDynamics");
	// The worker only traverses model data copied by the frame owner.
	auto& Write = Batches[1 - ReadIndex];
	for (u32 Index = 0; Index < Write.Count; ++Index)
	{
		auto& Graph = *Write.Graphs[Index];
		for (const auto* Caster : Graph.DynamicCasters)
		{
			for (const auto& Draw : Caster->Draws)
			{
				CollectVisual(Graph, *Draw.Visual, Draw, Write.DynamicOptimization, Draw.IgnoreOptimization, {});
			}
		}
		if (Graph.BuildSpotDraws && Graph.DrawDynamic)
		{
			BuildSpotMatrixDraws(Graph);
		}
		else
		{
			Graph.SpotMatrixDraws.reset();
		}
		Graph.DynamicCasters.clear();
		Graph.Casters.clear();
		Graph.CasterFrustums.clear();
	}
}

void SubspaceCapture::ClearSunActorGraph()
{
	ClearStaticGraph(SunActorGraph);
	for (auto& Priority : SunActorGraph.MatrixPasses)
	{
		for (auto& Pass : Priority)
		{
			ClearStaticQueue(Pass);
		}
	}
	SunActorGraph.ScopeMask.clear();
	SunActorGraph.Visuals.clear();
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
	struct SubmissionWriter
	{
		SubspaceCapture& Owner;
		IRenderVisual* Body;

		static void Prepare(IRenderVisual* Visual)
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
			if (auto Snapshot = Owner.SnapshotVisual(Owner.SunActorVisuals, *static_cast<dxRender_Visual*>(Visual), true))
			{
				Owner.SunActor.Draws.push_back({std::move(Snapshot), Transform, false});
			}
		}
	} Writer{*this, Actor->renderable.visual};
	Writer.Prepare(Writer.Body);
	Actor->CollectShadowVisuals(xr_make_delegate(&Writer, &SubmissionWriter::Submit));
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
	for (const auto& Draw : SunActor.Draws)
	{
		CollectVisual(SunActorGraph, *Draw.Visual, Draw, opt_dynamic, Draw.IgnoreOptimization, {});
	}
	const bool HasSorted = SunActorGraph.mapSorted.size() != 0;
	GraphScope Scope(Renderer, &SunActorGraph);
	Renderer.DrawMatrixPasses(0, false, nullptr, false);
	return HasSorted;
}

void SubspaceCapture::DrawSunActorSorted(R_dsgraph_structure& Renderer)
{
	GraphScope Scope(Renderer, &SunActorGraph);
	Renderer.r_dsgraph_render_sorted(false);
}

void SubspaceCapture::Publish()
{
	auto& Retired = Batches[ReadIndex];
	for (u32 Pass = 0; Pass < Retired.Count; ++Pass)
	{
		Retired.Graphs[Pass]->Spot.reset();
		Retired.Graphs[Pass]->Visuals.clear();
	}
	Retired.RecordedCasters.clear();
	Retired.CasterSnapshots.clear();
	Retired.VisualSnapshots.clear();
	Retired.Count = 0;
	Retired.SpotGraphs.clear();
	ReadIndex = 1 - ReadIndex;
	Sealed = false;
}

void SubspaceCapture::Reset()
{
	CaptureSunActor(false);
	for (auto& Batch : Batches)
	{
		Batch.Graphs.clear();
		Batch.SpotGraphs.clear();
		Batch.RecordedCasters.clear();
		Batch.CasterSnapshots.clear();
		Batch.VisualSnapshots.clear();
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
	PrepareGameSubspaces = false;
	PublishWorldPoses = g_PrepareWorldBones == 2;
	CKinematics::ReadWorldRenderPose = false;
	CKinematics::WorldPoseUsage = {};
	const bool LevelReady = !Device.dwPrecacheFrame && g_pGameLevel && g_pGameLevel->bReady;
	const bool PrepareDynamic = LevelReady && !m_bFirstFrameAfterReset && !Sectors.empty() && psDeviceFlags.test(rsDrawDynamic) &&
		g_pGamePersistent && g_pGamePersistent->Environment().CurrentEnv &&
		(!g_pGamePersistent->m_pMainMenu || !g_pGamePersistent->m_pMainMenu->CanSkipSceneRendering());
	CKinematics::ReadWorldRenderPose = PublishWorldPoses && PrepareDynamic;
	Subspaces.CaptureSunActor(PrepareDynamic && !o.sunstatic && Lights.sun_adapted._get());
	if (!LevelReady)
	{
		return {};
	}
	if (g_PrepareWorldBones && PrepareDynamic)
	{
		QueueWorldBones();
		if (!WorldBoneInputs.empty())
		{
			WorldBones.store(WorldBoneState::Pending, std::memory_order_release);
		}
	}
	if (StaticCapture && !Subspaces.CanQueueViews() && StaticCapture->CanCaptureSubspaces())
	{
		PrepareGameSubspaces = Subspaces.PrepareDynamicInputs();
		if (!PrepareGameSubspaces)
		{
			StaticCapture->FinishSubspaces();
		}
	}
	if (WorldBoneInputs.empty() && !PrepareGameSubspaces)
	{
		return {};
	}
	GamePreparationFrame = Device.dwFrame;
	return xr_make_delegate(this, &CRender::PrepareGameRendering);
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
	if (PrepareGameSubspaces && StaticCapture)
	{
		Device.RunRenderPreparation(xr_make_delegate(&Subspaces, &SubspaceCapture::CaptureDynamics));
		StaticCapture->FinishSubspaces();
	}
}

void CRender::OnRenderTasksFinished()
{
#if defined(IXRAY_PROFILER)
	OPTICK_TAG("World render poses from previous frame", CKinematics::WorldPoseUsage.PreviousFrame);
	OPTICK_TAG("World render poses reused", CKinematics::WorldPoseUsage.Reused);
#endif
	CKinematics::ReadWorldRenderPose = false;
	if (StaticCapture && Subspaces.HasQueuedViews())
	{
		Subspaces.Seal();
	}
	Subspaces.ClearRecordedCasters();
}

void CRender::FinishStaticSceneFrame()
{
	if (StaticCapture)
	{
		StaticCapture->TryPublish();
	}
	Device.FlushRenderPreparationCallbacks();
}
