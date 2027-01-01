#include "stdafx.h"

#include "../../xrEngine/Render.h"
#include "../../xrEngine/IRenderable.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/CustomHUD.h"
#include "../../xrEngine/xr_object.h"

#include "FBasicVisual.h"
#include "CHudInitializer.h"
#include "DynamicSurfacePicker.h"
#include "SkeletonCustom.h"
#include "dxRenderDeviceRender.h"
#include "SVGStorage.h"

#include "FTreeVisual.h"
#include <tuple>
extern int g_MuInstancing;

#if defined(USE_DX11) && RENDER == R_R4
#include "ParticleEffect.h"
#include "../xrRenderPC_R4/StaticSceneCapture.h"
#include <span>
#include <utility>
#if defined(IXRAY_PROFILER)
#include <optional>
extern int g_CameraStaticDrawProfile;
#endif
#endif

using namespace		R_dsgraph;

extern float		r_ssaDISCARD;
extern float		r_ssaDONTSORT;
extern float		r_ssaHZBvsTEX;
extern float		r_ssaGLOD_start,	r_ssaGLOD_end;

static ICF float CalcGeometryLod(float Ssa, float Start, float End)
{
	return _sqrt(clampr((Ssa - End) / (Start - End), 0.f, 1.f));
}

#ifdef XRRENDER_R4_EXPORTS
namespace
{
	void ObserveStaticTextures(STextureList* Textures, const mapNormalItems& Items)
	{
		if (!RImplementation.Streamer || RImplementation.phase != CRender::PHASE_NORMAL || SubspaceCapture::IsDrawing())
		{
			return;
		}
		// X-Ray stores R / distance^2, so sqrt(SSA * R) gives R / distance.
		float Maximum = 0.f;
		float Density = 0.f;
		bool Known = true;
		for (const auto& Item : Items)
		{
			Maximum = std::max(Maximum, Item.ssa * Item.R);
			const float Units = Item.pVisual ? Item.pVisual->UnitsPerUV : 0.f;
			if (Units > 0.f && Item.ssa > 0.f)
			{
				const float NearDistance = std::max(0.05f, std::sqrt(Item.R / Item.ssa) - Item.R);
				Density = std::max(Density, Units / NearDistance);
			}
			else
			{
				Known = false;
			}
		}
		RImplementation.Streamer->Observe(Textures, std::sqrt(Maximum), false, Known ? Density : 0.f);
	}
}
#endif

ICF float calcLOD	(float ssa/*fDistSq*/, float R)
{
	return CalcGeometryLod(ssa, r_ssaGLOD_start, r_ssaGLOD_end);
}

namespace
{
	void InspectSurfaceItem(DynamicSurfacePicker& Picker, const _MatrixItem& Item, bool Hud)
	{
#if RENDER == R_R4
		if (!SubspaceCapture::HasLiveVisual(Item.pVisual))
		{
			return;
		}
#endif
		if (Item.pVisual)
		{
			Picker.Inspect(*Item.pVisual, Item.Matrix, calcLOD(Item.ssa, Item.pVisual->vis.sphere.R), Hud);
		}
	}

	// Walk only the first pass, before the renderer consumes the queues.
	template <typename Group>
	void InspectSurfaceGroup(DynamicSurfacePicker& Picker, Group& Items)
	{
		if constexpr (std::is_same_v<Group, mapMatrixItems>)
		{
			for (const auto& Item : Items.visuals)
			{
				InspectSurfaceItem(Picker, Item, false);
			}
		}
		else if constexpr (requires { Items.mapCS; })
		{
			InspectSurfaceGroup(Picker, Items.mapCS);
		}
		else
		{
			for (auto& Node : Items)
			{
				InspectSurfaceGroup(Picker, Node.val);
			}
		}
	}
}

static void DrawStaticItem(const _NormalItem& Item, float Lod)
{
#ifdef USE_DX11
	RCache.LOD.set_LOD(Lod);
#endif
	if (Item.geom)
	{
		RCache.set_Geometry(Item.geom);
		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, Item.vBase, 0, Item.vCount, Item.iBase, Item.pCount);
		RCache.stat.r.s_static.add(Item.vCount);
	}
	else
	{
		Item.pVisual->Render(Lod);
	}
}

#if defined(USE_DX11) && RENDER == R_R4
namespace
{
	class SpotShadowVertexProfile;

#if defined(IXRAY_PROFILER)
	enum : u32
	{
		TreeBatchSetup = MT_MESH_LODS + 1,
		TreeInstances,
		UnknownGeometry,
		GeometryProfileCount
	};

	class SpotShadowVertexProfile
	{
	public:
		SpotShadowVertexProfile(const SVS& Shader, bool MatrixPass)
		{
			const char* Name = Shader.cName ? *Shader.cName : "<unnamed VS>";
			Event = Optick::Event::Start(*Optick::EventDescription::CreateShared(Name, __FILE__, __LINE__));
			if (Event)
			{
				OPTICK_TAG("Spot opaque matrix pass", u32(MatrixPass));
			}
		}

		SpotShadowVertexProfile(const SpotShadowVertexProfile&) = delete;
		SpotShadowVertexProfile& operator=(const SpotShadowVertexProfile&) = delete;

		~SpotShadowVertexProfile()
		{
			if (!Event)
			{
				return;
			}

			static const double MicrosecondsPerTick = 1'000'000.0 / double(Optick::GetHighPrecisionFrequency());
			const auto Elapsed = Optick::GetHighPrecisionTime() - Event->start;
			OPTICK_TAG("Spot opaque VS us", float(Elapsed * MicrosecondsPerTick));
			for (u32 Type = 0; Type < GeometryProfileCount; ++Type)
			{
				const auto& Entry = Geometry[Type];
				if (Entry.Ticks)
				{
					OPTICK_TAG("Spot opaque geometry (type, us, draws)", float(Type),
						float(Entry.Ticks * MicrosecondsPerTick), float(Entry.DrawCalls));
				}
			}
			Optick::Event::Stop(*Event);
		}

		void Add(u32 Type, u64 Ticks, u32 Calls)
		{
			auto& Entry = Geometry[Type < GeometryProfileCount ? Type : UnknownGeometry];
			Entry.Ticks += Ticks;
			Entry.DrawCalls += Calls;
		}

	private:
		struct GeometrySample
		{
			u64 Ticks = 0;
			u32 DrawCalls = 0;
		};

		xr_array<GeometrySample, GeometryProfileCount> Geometry{};
		Optick::EventData* Event = nullptr;
	};

	class SpotShadowGeometryProfile
	{
	public:
		SpotShadowGeometryProfile(SpotShadowVertexProfile* Owner, u32 Type) : Owner(Owner), Type(Type)
		{
			if (Owner)
			{
				CallsBefore = RCache.stat.calls;
				Start = Optick::GetHighPrecisionTime();
			}
		}

		~SpotShadowGeometryProfile()
		{
			if (Owner)
			{
				const auto End = Optick::GetHighPrecisionTime();
				Owner->Add(Type, u64(End - Start), RCache.stat.calls - CallsBefore);
			}
		}

	private:
		SpotShadowVertexProfile* Owner;
		u32 Type;
		u32 CallsBefore = 0;
		int64_t Start = 0;
	};
#endif
}

static void RenderTreeBatches(const mapNormalItems& Items, u32 Slot, [[maybe_unused]] SpotShadowVertexProfile* Profile)
{
	using Key = std::tuple<const SGeometry*, u32, u32, u32, u32, const IRHIShaderResourceView*>;
	xr_map<Key, xr_vector<FTreeVisual*>> Batches;
	{
#if defined(IXRAY_PROFILER)
		const SpotShadowGeometryProfile GeometryProfile(Profile, TreeBatchSetup);
#endif
		for (const auto& Item : Items)
		{
			auto* Tree = static_cast<FTreeVisual*>(Item.pVisual);
			const auto Range = Tree->GetDrawRange(calcLOD(Item.ssa, Item.R));
			Batches[{Tree->rm_geom._get(), Tree->vBase, Range.FirstIndex, Range.PrimitiveCount,
				Range.VertexCount, Tree->GetInstanceData()}].push_back(Tree);
		}
	}

	for (const auto& [BatchKey, Trees] : Batches)
	{
#if defined(IXRAY_PROFILER)
		const SpotShadowGeometryProfile GeometryProfile(Profile, TreeInstances);
#endif
		const auto& [Geometry, BaseVertex, FirstIndex, PrimitiveCount, VertexCount, Data] = BatchKey;
		Trees.front()->RenderInstances(Trees.data(), u32(Trees.size()), {FirstIndex, PrimitiveCount, VertexCount}, Slot);
	}
}

static bool IsTreeItem(const _NormalItem& Item)
{
	return !Item.geom && (Item.pVisual->Type == MT_TREE_ST || Item.pVisual->Type == MT_TREE_PM);
}

void CameraStaticDraws::BuildTreeBatches(Group& DrawGroup)
{
	const auto& Items = *DrawGroup.Items;
	if (Items.empty() || !std::ranges::all_of(Items, IsTreeItem))
	{
		return;
	}

	using Key = std::tuple<const SGeometry*, u32, u32, u32, u32, const IRHIShaderResourceView*>;
	xr_map<Key, xr_vector<FTreeVisual*>> Batches;
	DrawGroup.FirstTreeLod = u32(TreeLods.size());
	u32 Lod = DrawGroup.FirstLod;
	for (const auto& Item : Items)
	{
		auto* Tree = static_cast<FTreeVisual*>(Item.pVisual);
		const auto Range = Tree->GetDrawRangeForLod(Lods[Lod++]);
		if (!Range.VertexCount || !Tree->GetInstanceData())
		{
			TreeLods.resize(DrawGroup.FirstTreeLod);
			return;
		}
		if (Tree->Type == MT_TREE_PM)
		{
			TreeLods.push_back({static_cast<FTreeVisual_PM*>(Tree), Range.LodIndex});
		}
		Batches[{Tree->rm_geom._get(), Tree->vBase, Range.FirstIndex, Range.PrimitiveCount,
			Range.VertexCount, Tree->GetInstanceData()}].push_back(Tree);
	}
	DrawGroup.TreeLodCount = u32(TreeLods.size()) - DrawGroup.FirstTreeLod;
	DrawGroup.FirstTreeBatch = u32(TreeBatches.size());
	for (const auto& [BatchKey, Trees] : Batches)
	{
		const auto& [Geometry, BaseVertex, FirstIndex, PrimitiveCount, VertexCount, Data] = BatchKey;
		TreeBatches.push_back({Trees.front(), FirstIndex, PrimitiveCount, VertexCount, u32(InstanceIndices.size()), u32(Trees.size())});
		for (const auto* Tree : Trees)
		{
			InstanceIndices.push_back(Tree->GetInstanceIndex());
		}
	}
	DrawGroup.TreeBatchCount = u32(TreeBatches.size()) - DrawGroup.FirstTreeBatch;
	DrawGroup.TreeInstanceCount = u32(Items.size());
}

void CameraStaticDraws::Build(StaticGraphCapture& Graph, float Start, float End)
{
	PROF_EVENT("Render.StaticScene.PrepareDraws");
	Source = &Graph;
	LodStart = Start;
	LodEnd = End;
	Groups.clear();
	Lods.clear();
	TreeBatches.clear();
	TreeLods.clear();
	InstanceIndices.clear();

	for (auto& Pass : Graph.mapNormalPasses[0])
	{
		for (auto& Vs : Pass)
		{
			u8 Bindings = BindVertexShader;
			for (auto& Gs : Vs.val)
			{
				Bindings |= BindGeometryShader;
				for (auto& Ps : Gs.val)
				{
					Bindings |= BindPixelShaders;
					for (auto& Cs : Ps.val.mapCS)
					{
						const int TreeSlot = Cs.key ? FTreeVisual::GetInstanceSlot(Cs.key) : -1;
						const auto Base = Cs.key ? Cs.key->get(RImplementation.c_sbase) : ref_constant{};
						VERIFY(!Base || (RC_dest_sampler == Base->destination && RC_dx10texture == Base->type));
						const int BaseTextureStage = Base ? int(Base->samp.index) : -1;
						Bindings |= BindConstants;
						for (auto& State : Cs.val)
						{
							Bindings |= BindState;
							for (auto& Textures : State.val)
							{
								const auto& Items = Textures.val;
								auto& DrawGroup = Groups.emplace_back(Vs.key, Gs.key, Ps.key, Ps.val.hs, Ps.val.ds, Cs.key,
									State.key, Textures.key, &Items, u32(Lods.size()), Bindings, TreeSlot, BaseTextureStage);
								Bindings = 0;
								for (const auto& Item : Items)
								{
									Lods.push_back(CalcGeometryLod(Item.ssa, Start, End));
									DrawGroup.PackedMeshes &= Item.geom != nullptr;
								}
								if (TreeSlot >= 0)
								{
									BuildTreeBatches(DrawGroup);
								}
							}
						}
					}
				}
			}
		}
	}
#ifdef IXRAY_PROFILER
	OPTICK_TAG("Groups", u32(Groups.size()));
	OPTICK_TAG("Visuals", u32(Lods.size()));
	OPTICK_TAG("Tree batches", u32(TreeBatches.size()));
#endif
}

static bool CanBatchTrees(int Slot)
{
	// A later shader stage can still consume per-object constants.
	return g_MuInstancing && Slot >= 0 && !RCache.LOD.c_LOD &&
		!RCache.tree.c_m_xform && !RCache.tree.c_m_xform_v &&
		!RCache.tree.c_c_scale && !RCache.tree.c_c_bias && !RCache.tree.c_c_sun;
}

void CBackend::RenderStaticMeshes(const _NormalItem* Items, size_t Count)
{
	// All draws share a material and have no per-item constants.
	bool StateApplied = false;
	bool LayoutReady = false;
	const SGeometry* BoundGeometry = nullptr;
	for (const auto& Item : std::span(Items, Count))
	{
		stat.r.s_static.add(Item.vCount);
		if (!Item.pCount)
		{
			continue;
		}
		if (BoundGeometry != Item.geom)
		{
			const auto* PreviousDeclaration = decl;
			const u32 PreviousStride = vb_stride;
			set_Geometry(Item.geom);
			if (!LayoutReady || decl != PreviousDeclaration || vb_stride != PreviousStride)
			{
				LayoutReady = ApplyVertexLayout();
			}
			BoundGeometry = Item.geom;
		}
		if (!LayoutReady)
		{
			continue;
		}
		if (!StateApplied)
		{
			ApplyIndexedDrawState(GRHI->IsTessPass() ? ERHI_PRIMITIVE_TOPOLOGY::CONTROL_POINT_3_PATCH :
				ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST);
			StateApplied = true;
		}
		++stat.calls;
		stat.verts += Item.vCount;
		stat.polys += Item.pCount;
		GRHI->DrawIndexed(Item.vBase, 0, Item.vCount, Item.iBase, Item.pCount);
	}
}

namespace
{
	enum class PreparedStage : u32
	{
		VS, GS, PS, Constants, State, Textures, Material, Packed, TreeUpload, TreeDraw, TreeFallback,
		Normal, Progressive, TreeItem, Other, Count
	};

	template<bool Enabled>
	class PreparedDrawProfile
	{
	public:
		auto Measure([[maybe_unused]] PreparedStage Stage)
		{
#ifdef IXRAY_PROFILER
			if constexpr (Enabled)
			{
				auto& Entry = Samples[u32(Stage)];
				auto* Event = Timeline ? Optick::Event::Start(*Descriptions()[u32(Stage)]) : nullptr;
				const u32 Calls = RCache.stat.calls;
				const u32 Polys = RCache.stat.polys;
				const auto Start = Optick::GetHighPrecisionTime();
				return xr_scope_exit([&Entry, Event, Calls, Polys, Start]
				{
					Entry.Ticks += Optick::GetHighPrecisionTime() - Start;
					Entry.Draws += RCache.stat.calls - Calls;
					Entry.Polys += RCache.stat.polys - Polys;
					++Entry.Count;
					if (Event)
					{
						Optick::Event::Stop(*Event);
					}
				});
			}
			else
#endif
			{
				return xr_scope_exit([] {});
			}
		}

		auto MeasureItem(const _NormalItem& Item)
		{
			if constexpr (Enabled)
			{
				return Measure(Item.geom ? PreparedStage::Normal :
					Item.pVisual->Type == MT_PROGRESSIVE ? PreparedStage::Progressive :
					IsTreeItem(Item) ? PreparedStage::TreeItem : PreparedStage::Other);
			}
			else
			{
				return Measure(PreparedStage::Other);
			}
		}

#ifdef IXRAY_PROFILER
		void Report() const
		{
			OPTICK_TAG("DrawPrepared binds (VS, GS, PS)", float(Samples[u32(PreparedStage::VS)].Count),
				float(Samples[u32(PreparedStage::GS)].Count), float(Samples[u32(PreparedStage::PS)].Count));
			OPTICK_TAG("DrawPrepared groups (constants, state, packed)", float(Samples[u32(PreparedStage::Constants)].Count),
				float(Samples[u32(PreparedStage::State)].Count), float(Samples[u32(PreparedStage::Packed)].Count));
			static const double UsPerTick = 1'000'000.0 / double(Optick::GetHighPrecisionFrequency());
			for (u32 Index = 0; Index < u32(PreparedStage::Count); ++Index)
			{
				const auto& Entry = Samples[Index];
				if (Entry.Count)
				{
					// Per-stage tag components are CPU microseconds, submitted draws and triangles.
					Optick::Tag::Attach(*Descriptions()[Index], float(Entry.Ticks * UsPerTick),
						float(Entry.Draws), float(Entry.Polys));
				}
			}
		}

	private:
		static const auto& Descriptions()
		{
			static const auto Events = []
			{
				constexpr const char* Names[] = {
					"DrawPrepared.VS", "DrawPrepared.GS", "DrawPrepared.PS",
					"DrawPrepared.Constants", "DrawPrepared.State",
					"DrawPrepared.Textures", "DrawPrepared.Material",
					"DrawPrepared.Packed", "DrawPrepared.TreeUpload", "DrawPrepared.TreeDraw",
					"DrawPrepared.TreeFallback", "DrawPrepared.Normal", "DrawPrepared.Progressive",
					"DrawPrepared.TreeItem", "DrawPrepared.Other"
				};
				static_assert(std::size(Names) == u32(PreparedStage::Count));
				xr_array<Optick::EventDescription*, u32(PreparedStage::Count)> Result{};
				for (u32 Index = 0; Index < Result.size(); ++Index)
				{
					Result[Index] = Optick::EventDescription::Create(Names[Index], __FILE__, __LINE__);
				}
				return Result;
			}();
			return Events;
		}

		struct Sample
		{
			u64 Ticks = 0;
			u32 Draws = 0;
			u32 Polys = 0;
			u32 Count = 0;
		};

		xr_array<Sample, u32(PreparedStage::Count)> Samples{};
		const bool Timeline = Enabled && g_CameraStaticDrawProfile == 2;
#endif
	};
}

void CameraStaticDraws::Draw(bool UsePreparedLod) const
{
	PROF_EVENT("Render.StaticScene.DrawPrepared");
#ifdef IXRAY_PROFILER
	OPTICK_TAG("Prepared geometry LOD", int(UsePreparedLod));
	if (g_CameraStaticDrawProfile && Optick::IsActive(Optick::Mode::TAGS))
	{
		OPTICK_TAG("DrawPrepared mode", g_CameraStaticDrawProfile);
		OPTICK_TAG("DrawPrepared groups", u32(Groups.size()));
		OPTICK_TAG("DrawPrepared visuals", u32(Lods.size()));
		DrawGroups<true>(UsePreparedLod);
		return;
	}
#endif
	DrawGroups<false>(UsePreparedLod);
}

template<bool ProfileDraws>
void CameraStaticDraws::DrawGroups(bool UsePreparedLod) const
{
	PreparedDrawProfile<ProfileDraws> Profile;
	RCache.set_xform_world(Fidentity);
	for (const auto& Group : Groups)
	{
		if (Group.Bindings & BindVertexShader)
		{
			const auto Timer = Profile.Measure(PreparedStage::VS);
			RCache.set_VS(Group.VertexShader);
		}
		if (Group.Bindings & BindGeometryShader)
		{
			const auto Timer = Profile.Measure(PreparedStage::GS);
			GRHI->SetShader(Group.GeometryShader, ERHI_SHADER_TYPE::GS);
		}
		if (Group.Bindings & BindPixelShaders)
		{
			const auto Timer = Profile.Measure(PreparedStage::PS);
			GRHI->SetShader(Group.PixelShader, ERHI_SHADER_TYPE::PS);
			GRHI->SetShader(Group.HullShader, ERHI_SHADER_TYPE::HS);
			GRHI->SetShader(Group.DomainShader, ERHI_SHADER_TYPE::DS);
		}
		if (Group.Bindings & BindConstants)
		{
			const auto Timer = Profile.Measure(PreparedStage::Constants);
			RCache.set_Constants(Group.Constants);
		}
		if (Group.Bindings & BindState)
		{
			const auto Timer = Profile.Measure(PreparedStage::State);
			RCache.set_States(Group.State);
		}
		{
			const auto Timer = Profile.Measure(PreparedStage::Textures);
			RCache.set_Textures(Group.Textures);
		}
		{
			const auto Timer = Profile.Measure(PreparedStage::Material);
			RImplementation.apply_lmaterial(Group.BaseTextureStage);
		}
		const auto& Items = *Group.Items;
#ifdef XRRENDER_R4_EXPORTS
		ObserveStaticTextures(Group.Textures, Items);
#endif
		if (Group.PackedMeshes && Items.size() > 1 && !RCache.LOD.c_LOD)
		{
			const auto Timer = Profile.Measure(PreparedStage::Packed);
			RCache.RenderStaticMeshes(Items.data(), Items.size());
			continue;
		}
		if (CanBatchTrees(Group.TreeSlot))
		{
			constexpr u32 Stride = sizeof(u32);
			if (UsePreparedLod && Group.TreeBatchCount && Group.TreeInstanceCount <= RCache.Vertex.GetSize() / Stride)
			{
				const auto Batches = std::span{TreeBatches}.subspan(Group.FirstTreeBatch, Group.TreeBatchCount);
				const u32 FirstInstance = Batches.front().FirstInstance;
				u32 Offset;
				{
					const auto Timer = Profile.Measure(PreparedStage::TreeUpload);
					for (const auto& Lod : std::span{TreeLods}.subspan(Group.FirstTreeLod, Group.TreeLodCount))
					{
						Lod.Tree->SetLastLod(Lod.Index);
					}
					auto* Data = static_cast<u32*>(RCache.Vertex.Lock(Group.TreeInstanceCount, Stride, Offset));
					std::copy_n(InstanceIndices.data() + FirstInstance, Group.TreeInstanceCount, Data);
					RCache.Vertex.Unlock(Group.TreeInstanceCount, Stride);
				}
				const auto Timer = Profile.Measure(PreparedStage::TreeDraw);
				for (const auto& Batch : Batches)
				{
					Batch.Tree->RenderPreparedInstances({Batch.FirstIndex, Batch.PrimitiveCount, Batch.VertexCount},
						Group.TreeSlot, Batch.InstanceCount, Offset + (Batch.FirstInstance - FirstInstance));
				}
				continue;
			}
			if (std::ranges::all_of(Items, IsTreeItem))
			{
				const auto Timer = Profile.Measure(PreparedStage::TreeFallback);
				RenderTreeBatches(Items, Group.TreeSlot, nullptr);
				continue;
			}
		}
		u32 Lod = Group.FirstLod;
		for (const auto& Item : Items)
		{
			const auto Timer = Profile.MeasureItem(Item);
			const float ItemLod = UsePreparedLod ? Lods[Lod++] : calcLOD(Item.ssa, Item.R);
			if (IsTreeItem(Item))
			{
				RCache.LOD.set_LOD(ItemLod);
				static_cast<FTreeVisual*>(Item.pVisual)->RenderWithInstanceSlot(ItemLod, Group.TreeSlot);
			}
			else
			{
				DrawStaticItem(Item, ItemLod);
			}
		}
	}
#ifdef IXRAY_PROFILER
	if constexpr (ProfileDraws)
	{
		Profile.Report();
	}
#endif
}

void R_dsgraph_structure::DrawCameraOpaque()
{
	PROF_EVENT("r_dsgraph_render_graph");
	CScopeTimer Timer(Device.Statistic->RenderDUMP);
	DrawCameraOpaqueStatic();
	DrawMatrixPasses(0, true, nullptr, false);
}

void R_dsgraph_structure::DrawCameraOpaqueStatic()
{
	const auto* Draws = std::exchange(CameraDraws, nullptr);
#ifdef IXRAY_PROFILER
	OPTICK_TAG("Static draw preparation mode", g_CameraStaticDrawPrepare);
#endif
	if (!Draws || Draws->Groups.empty())
	{
		DrawStaticPasses(mapNormalPasses[0], true);
		return;
	}

	{
		PROF_EVENT("Render.StaticScene.Draw");
		Draws->Draw(Draws->LodStart == r_ssaGLOD_start && Draws->LodEnd == r_ssaGLOD_end);
	}

	// Return the populated queues to the capture bank for recycling by the static worker.
	for (u32 Pass = 0; Pass < SHADER_PASSES_MAX; ++Pass)
	{
		auto& Queue = mapNormalPasses[0][Pass];
		if (Queue.size() != 0)
		{
			Queue.swap(Draws->Source->mapNormalPasses[0][Pass]);
		}
	}
}
#endif

void R_dsgraph_structure::r_dsgraph_render_graph(u32 _priority, bool _clear,
	const RecordedDrawGroups* Recorded, bool ProfileSpotOpaque)
{
	PROF_EVENT("r_dsgraph_render_graph");
	//GPU_EVENT(r_dsgraph_render_graph);
	CScopeTimer Timer(Device.Statistic->RenderDUMP);
#if RENDER == R_R4
	// Subspace queues stay valid across frames while a replacement is in flight.
	_clear = _clear && !SubspaceCapture::IsDrawing();
	if (_priority == 0 && _clear)
	{
		DiscardCameraStaticDraws();
	}
#endif
	if (!Recorded || !Recorded->StaticComplete)
	{
		DrawStaticPasses(mapNormalPasses[_priority], _clear, Recorded ? &Recorded->Static : nullptr, ProfileSpotOpaque);
	}
	if (!Recorded || !Recorded->MatrixComplete)
	{
		DrawMatrixPasses(_priority, _clear, Recorded ? &Recorded->Matrix : nullptr, ProfileSpotOpaque);
	}
}

#if RENDER == R_R1 || RENDER == R_R2
static bool PrepareMuGroup(mapNormalItems& Items, float Start, float End)
{
	if (Items.size() < 2 || !std::ranges::all_of(Items, [](const auto& Item)
	{
		return !Item.geom && (Item.pVisual->Type == MT_TREE_ST || Item.pVisual->Type == MT_TREE_PM);
	}))
	{
		return false;
	}
	auto& Draws = Items.MuDraws;
	Draws.clear();
	Draws.reserve(Items.size());
	for (const auto& Item : Items)
	{
		auto* Tree = static_cast<FTreeVisual*>(Item.pVisual);
		const auto Range = Tree->GetDrawRangeForLod(CalcGeometryLod(Item.ssa, Start, End));
		if (!Range.VertexCount)
		{
			Draws.clear();
			return false;
		}
		Draws.push_back({Tree, Range});
	}
	FTreeVisual::SortMu(Draws.data(), u32(Draws.size()));
	return true;
}

void StaticGraphQueues::PrepareMuBatches(float Start, float End)
{
	PROF_EVENT("Render.MU.Prepare");
	for (auto& Priority : mapNormalPasses)
	{
		for (auto& Pass : Priority)
		{
			for (auto& Vs : Pass)
			{
				for (auto& Ps : Vs.val)
				{
					for (auto& Constants : Ps.val)
					{
						for (auto& State : Constants.val)
						{
							for (auto& Textures : State.val)
							{
								PrepareMuGroup(Textures.val, Start, End);
							}
						}
					}
				}
			}
		}
	}
}

static bool DrawMuBatches(mapNormalItems& Items)
{
	if (!RCache.get_c(FTreeVisual::MuConstant))
	{
		return false;
	}
	PROF_EVENT("Render.MU.Batches");
	auto& Draws = Items.MuDraws;
	if (Draws.size() != Items.size() && !PrepareMuGroup(Items, r_ssaGLOD_start, r_ssaGLOD_end))
	{
		return false;
	}
	FTreeVisual::RenderMu(Draws.data(), u32(Draws.size()));
	return true;
}
#endif

void R_dsgraph_structure::DrawStaticPasses(mapNormalPasses_T& Passes, bool Clear,
	const xr_hash_set<const mapNormalItems*>* Recorded, [[maybe_unused]] bool ProfileSpotOpaque, [[maybe_unused]] StaticPassFilter Filter)
{
#if RENDER == R_R2
	const bool BatchMu = g_MuInstancing && RImplementation.phase == CRender::PHASE_SMAP;
#elif RENDER == R_R1
	const bool BatchMu = g_MuInstancing != 0;
#endif
	// **************************************************** NORMAL
	// Perform sorting based on ScreenSpaceArea
	// Sorting by SSA and changes minimizations
	{
		RCache.set_xform_world			(Fidentity);
		{
			// Render several passes
			PROF_EVENT("Render.StaticScene.Draw");
			for ( u32 iPass = 0; iPass<SHADER_PASSES_MAX; ++iPass)
			{
				mapNormalVS&	vs				= Passes[iPass];
				for (mapNormalVS::TNode& Nvs : vs)
				{
	#ifdef USE_DX11
#if RENDER == R_R4
					if (Filter != StaticPassFilter::All && Nvs.key->UsesTreeWind != (Filter == StaticPassFilter::OnlyWind))
					{
						continue;
					}
					SpotShadowVertexProfile* Profile = nullptr;
#if defined(IXRAY_PROFILER)
					std::optional<SpotShadowVertexProfile> VertexProfile;
					if (ProfileSpotOpaque)
					{
						Profile = &VertexProfile.emplace(*Nvs.key, false);
					}
#endif
					const int TreeSlot = FTreeVisual::GetInstanceSlot(&Nvs.key->constants);
#endif
					RCache.set_VS					(Nvs.key);
	
					//	GS setup
					mapNormalGS&		gs			= Nvs.val;
					for (mapNormalGS::TNode& Ngs : gs)
					{
						GRHI->SetShader(Ngs.key, ERHI_SHADER_TYPE::GS);
						mapNormalPS&		ps			= Ngs.val;
	#else //USE_DX11
						GRHI->SetShader(Nvs.key, ERHI_SHADER_TYPE::VS);
						mapNormalPS&		ps			= Nvs.val;
	#endif
						for (mapNormalPS::TNode& Nps : ps)
						{
							GRHI->SetShader(Nps.key, ERHI_SHADER_TYPE::PS);	
	#ifdef USE_DX11
							mapNormalCS&		cs			= Nps.val.mapCS;
							GRHI->SetShader(Nps.val.hs, ERHI_SHADER_TYPE::HS);
							GRHI->SetShader(Nps.val.ds, ERHI_SHADER_TYPE::DS);
	#else //USE_DX11
							mapNormalCS&		cs			= Nps.val;
	#endif
							for (mapNormalCS::TNode& Ncs : cs)
							{
								RCache.set_Constants			(Ncs.key);
	
								mapNormalStates&	states		= Ncs.val;
								for (mapNormalStates::TNode& Nstate : states)
								{
									RCache.set_States					(Nstate.key);
	
									mapNormalTextures&		tex			= Nstate.val;
									for (mapNormalTextures::TNode& Ntex : tex)
									{
										if (Recorded && Recorded->contains(&Ntex.val))
										{
											continue;
										}
										RCache.set_Textures					(Ntex.key);
										RImplementation.apply_lmaterial		();
	
										mapNormalItems&				items	= Ntex.val;
#ifdef XRRENDER_R4_EXPORTS
										ObserveStaticTextures(Ntex.key, items);
#endif
#if RENDER == R_R1 || RENDER == R_R2
										if (BatchMu && items.size() > 1 && DrawMuBatches(items))
										{
											if (Clear)
											{
												items.clear();
											}
											continue;
										}
#elif defined(USE_DX11) && RENDER == R_R4
										if (CanBatchTrees(TreeSlot) && std::ranges::all_of(items, IsTreeItem))
										{
											RenderTreeBatches(items, TreeSlot, Profile);
											if (Clear)
											{
												items.clear();
											}
											continue;
										}
#endif
										for (_NormalItem& Ni : items)
										{
#if defined(USE_DX11) && RENDER == R_R4 && defined(IXRAY_PROFILER)
											const u32 Type = Profile && !Ni.geom ? Ni.pVisual->Type : MT_NORMAL;
											const SpotShadowGeometryProfile GeometryProfile(Profile, Type);
#endif
											DrawStaticItem(Ni, calcLOD(Ni.ssa, Ni.R));
										}
										if(Clear)items.clear();
									}if(Clear) tex.clear();
								}if(Clear) states.clear();
							}if(Clear) cs.clear();
	
						}if(Clear) ps.clear();
	#ifdef USE_DX11
					}if(Clear) gs.clear();
	#endif //USE_DX11
				}if(Clear) vs.clear();
			}
		}
	}
}

void R_dsgraph_structure::DrawMatrixPasses(u32 Priority, bool Clear, const xr_hash_set<const mapMatrixItems*>* Recorded,
	[[maybe_unused]] bool ProfileSpotOpaque)
{
	{
		// **************************************************** MATRIX
		// Perform sorting based on ScreenSpaceArea
		// Sorting by SSA and changes minimizations
		// Render several passes
		PROF_EVENT("MATRIX_SHADER_PASSES");
		if (SurfaceCapture && SurfaceCapture->BeginPass(false))
		{
			InspectSurfaceGroup(*SurfaceCapture, mapMatrixPasses[Priority][0]);
		}
		for ( u32 iPass = 0; iPass<SHADER_PASSES_MAX; ++iPass)
		{
			//mapMatrixVS&	vs				= mapMatrix	[Priority];
			mapMatrixVS&	vs				= mapMatrixPasses[Priority][iPass];
			for (mapMatrixVS::TNode& Nvs : vs)
			{
#if defined(USE_DX11) && RENDER == R_R4 && defined(IXRAY_PROFILER)
				std::optional<SpotShadowVertexProfile> VertexProfile;
				SpotShadowVertexProfile* Profile = nullptr;
				if (ProfileSpotOpaque)
				{
					Profile = &VertexProfile.emplace(*Nvs.key, true);
				}
#endif
	#ifdef USE_DX11
				RCache.set_VS					(Nvs.key);	
				mapMatrixGS&		gs			= Nvs.val;
				for (mapMatrixGS::TNode& Ngs : gs)
				{
					GRHI->SetShader(Ngs.key, ERHI_SHADER_TYPE::GS);
	
					mapMatrixPS&		ps			= Ngs.val;
	#else //USE_DX11
					GRHI->SetShader(Nvs.key, ERHI_SHADER_TYPE::VS);
					mapMatrixPS&		ps			= Nvs.val;
	#endif
					for (mapMatrixPS::TNode& Nps : ps)
					{
						GRHI->SetShader(Nps.key, ERHI_SHADER_TYPE::PS);
	#ifdef USE_DX11
						mapMatrixCS&		cs			= Nps.val.mapCS;
						GRHI->SetShader(Nps.val.hs, ERHI_SHADER_TYPE::HS);
						GRHI->SetShader(Nps.val.ds, ERHI_SHADER_TYPE::DS);
	#else
						mapMatrixCS&		cs			= Nps.val;
	#endif
						for (mapMatrixCS::TNode& Ncs : cs)
						{
							RCache.set_Constants			(Ncs.key);
	
							mapMatrixStates&	states		= Ncs.val;
							for (mapMatrixStates::TNode& Nstate : states)
							{
								RCache.set_States					(Nstate.key);
	
								mapMatrixTextures&		tex			= Nstate.val;
								for (mapMatrixTextures::TNode& Ntex : tex)
								{
									if (Recorded && Recorded->contains(&Ntex.val))
									{
										continue;
									}
									RCache.set_Textures					(Ntex.key);
	
									mapMatrixItems& items = Ntex.val;
									auto& visuals = items.visuals;
									if(!visuals.empty())
									{
#ifdef XRRENDER_R4_EXPORTS
										float Maximum = 0.f;
#endif
										for (_MatrixItem& Ni : visuals)
										{
#if RENDER == R_R4
											if (!SubspaceCapture::HasLiveVisual(Ni.pVisual))
											{
												continue;
											}
											if (!SubspaceCapture::IsDrawing() && Ni.pVisual->shader == nullptr)
#else
											if (Ni.pVisual->shader == nullptr)
#endif
											{
												continue;
											}
#if defined(USE_DX11) && RENDER == R_R4 && defined(IXRAY_PROFILER)
											const SpotShadowGeometryProfile GeometryProfile(Profile, Profile ? Ni.pVisual->Type : UnknownGeometry);
#endif
											RCache.set_xform_world(Ni.Matrix);
											RImplementation.apply_object(Ni.pObject);
											RImplementation.apply_lmaterial();
	
#if RENDER == R_R4
											const float Radius = SubspaceCapture::GetDrawRadius(*Ni.pVisual);
#ifdef XRRENDER_R4_EXPORTS
											Maximum = std::max(Maximum, Ni.ssa * Radius);
#endif
											float LOD = calcLOD(Ni.ssa, Radius);
#else
											float LOD = calcLOD(Ni.ssa, Ni.pVisual->vis.sphere.R);
#endif
	#ifdef USE_DX11
											RCache.LOD.set_LOD(LOD);
	#endif
#if defined(USE_DX11) && RENDER == R_R4
											const auto* PreviousLayoutDraw = RCache.SetInputLayoutDraw(
												!SubspaceCapture::IsDrawing() ? &Ni : nullptr);
											xr_scope_exit RestoreLayoutDraw([&] { RCache.SetInputLayoutDraw(PreviousLayoutDraw); });
#endif
											Ni.pVisual->Render(LOD);
										}
#ifdef XRRENDER_R4_EXPORTS
										if (RImplementation.Streamer && !SubspaceCapture::IsDrawing())
										{
											RImplementation.Streamer->Observe(Ntex.key, std::sqrt(Maximum));
										}
#endif
										if (Clear)
										{
											items.visuals.clear();
										}
										continue;
									}
	
									auto& particles = items.particles;
									for (dxRender_Visual* pVisual : particles)
									{
#if RENDER == R_R4
										if (!SubspaceCapture::HasLiveVisual(pVisual))
										{
											continue;
										}
#endif
#if defined(USE_DX11) && RENDER == R_R4 && defined(IXRAY_PROFILER)
										const SpotShadowGeometryProfile GeometryProfile(Profile, Profile ? pVisual->Type : UnknownGeometry);
#endif
										pVisual->Render(0);
									}
									if (Clear)items.particles.clear();
	
								}if(Clear) tex.clear();
							}if(Clear) states.clear();
						}if(Clear) cs.clear();
					}if(Clear) ps.clear();
	#ifdef USE_DX11
				}if(Clear) gs.clear();
	#endif //USE_DX11
			}if(Clear) vs.clear();
		}
	}
}

ICF dxRender_Visual* BindSortedNode(mapSorted_Node& N, bool emissive)
{
	dxRender_Visual* V = N.val.pVisual;

#if RENDER == R_R4
	if (!SubspaceCapture::HasLiveVisual(V))
	{
		return nullptr;
	}
	VERIFY(V && (SubspaceCapture::IsDrawing() || V->shader._get()));
#else
	VERIFY(V && V->shader._get());
#endif
	RCache.set_Element(N.val.se);

	if (auto* Constant = RCache.get_c("ui_emissive_tint")._get())
	{
		const auto* Settings = RImplementation.val_bUI ? Device.m_pRender->GetUIIconLighting() : nullptr;
		if (Settings)
		{
			RCache.set_c(Constant, Settings->Color.x * Settings->Intensity, Settings->Color.y * Settings->Intensity, Settings->Color.z * Settings->Intensity, 1.0f);
		}
		else
		{
			RCache.set_c(Constant, 1.0f, 1.0f, 1.0f, 1.0f);
		}
	}

	if (auto* Constant = RCache.get_c("ui_static_color")._get())
	{
		const Fcolor& Tint = dxRenderDeviceRender::Instance().UIIconTint;
		RCache.set_c(Constant, Tint.r, Tint.g, Tint.b, Tint.a);
	}

#ifdef USE_DX11
	if (emissive)
	{
		GRHI->StateManager->SetRenderState(D3DRS_ALPHABLENDENABLE, TRUE);
		GRHI->StateManager->SetRenderState(D3DRS_SRCBLEND, D3DBLEND_ONE);
		GRHI->StateManager->SetRenderState(D3DRS_DESTBLEND, D3DBLEND_ONE);
		RCache.set_ColorWriteEnable(D3DCOLORWRITEENABLE_RED | D3DCOLORWRITEENABLE_GREEN | D3DCOLORWRITEENABLE_BLUE);
	}
	else if (RImplementation.val_bUI && N.val.se->flags.bEmissive)
	{
		RCache.set_ColorWriteEnable();
		GRHI->StateManager->SetRenderState(D3DRS_ZWRITEENABLE, TRUE);
	}
#endif

	return V;
}

ICF void RenderNode(mapSorted_Node& N, bool emissive = false, [[maybe_unused]] bool Hud = false)
{
	dxRender_Visual* V = BindSortedNode(N, emissive);
	if (!V)
	{
		return;
	}
	if (V->dcast_ParticleCustom())
	{
		V->Render(0);
		return;
	}

	RCache.set_xform_world(N.val.Matrix);

	RImplementation.apply_object(N.val.pObject);
	RImplementation.apply_lmaterial();

	// Icons are close-ups: always draw progressive meshes at full detail.
#if RENDER == R_R4
	const float Radius = SubspaceCapture::GetDrawRadius(*V);
#ifdef XRRENDER_R4_EXPORTS
	if (RImplementation.Streamer && !SubspaceCapture::IsDrawing() && !N.val.se->passes.empty() && N.val.se->passes[0])
	{
		RImplementation.Streamer->Observe(N.val.se->passes[0]->T._get(), std::sqrt(std::max(0.f, N.val.ssa * Radius)), Hud);
	}
#endif
#else
	const float Radius = V->vis.sphere.R;
#endif
	V->Render(RImplementation.val_bUI ? 1.0f : calcLOD(N.val.ssa, Radius));
}

#if RENDER == R_R4 && !defined(_EDITOR)
namespace
{
	class SortedParticleBatch
	{
		static constexpr u32 SpriteCapacity = 512;
		static_assert(sizeof(PAPI::Particle::LITBUFF) == 4 * sizeof(FVF::LIT));

		struct Draw
		{
			mapSorted_Node* Node;
			u32 FirstSprite;
			u32 SpriteCount;
			ERHI_CULLMODE CullMode;
		};

		xr_array<Draw, 64> Draws;
		ref_geom Geometry;
		PAPI::Particle::LITBUFF* MappedSprites = nullptr;
		u32 DrawCount = 0;
		u32 SpriteCount = 0;
		u32 VertexOffset = 0;

		bool Append(mapSorted_Node& Node, PS::CParticleEffect& Effect)
		{
			xrCriticalSectionGuard Guard(Effect.onframe_lock);
			PAPI::Particle* Particles = nullptr;
			u32 Count = 0;
			if (!Effect.GetVisibleSprites(Particles, Count))
			{
				Count = 0;
			}

			const auto& EffectGeometry = Effect.geom;
			if (Count && (Count > SpriteCapacity || !EffectGeometry ||
				EffectGeometry->vb != RCache.Vertex.Buffer() || EffectGeometry->vb_stride != sizeof(FVF::LIT)))
			{
				return false;
			}

			if (DrawCount == Draws.size() || Count > SpriteCapacity - SpriteCount ||
				(Count && MappedSprites && Geometry._get() != EffectGeometry._get()))
			{
				Flush();
			}

			if (Count && !MappedSprites)
			{
				Geometry = EffectGeometry;
				MappedSprites = static_cast<PAPI::Particle::LITBUFF*>(
					RCache.Vertex.Lock(SpriteCapacity * 4, sizeof(FVF::LIT), VertexOffset));
			}

			Draws[DrawCount++] = { &Node, SpriteCount, Count, Count ? Effect.GetSpriteCullMode() : ERHI_CULLMODE::BACK };
			for (u32 Index = 0; Index < Count; ++Index)
			{
				MappedSprites[SpriteCount + Index] = Particles[Index].buff;
			}
			SpriteCount += Count;
			return true;
		}

	public:
		SortedParticleBatch() = default;
		SortedParticleBatch(const SortedParticleBatch&) = delete;
		SortedParticleBatch& operator=(const SortedParticleBatch&) = delete;

		~SortedParticleBatch()
		{
			Flush();
		}

		void Render(mapSorted_Node& Node)
		{
			dxRender_Visual* Visual = Node.val.pVisual;
			if (!SubspaceCapture::HasLiveVisual(Visual))
			{
				return;
			}

			if (Visual->Type == MT_PARTICLE_EFFECT && Append(Node, static_cast<PS::CParticleEffect&>(*Visual)))
			{
				return;
			}

			Flush();
			RenderNode(Node);
		}

	private:
		void Flush()
		{
			// Submit the whole range before another visual can discard the shared stream.
			if (MappedSprites)
			{
				RCache.Vertex.Unlock(SpriteCount * 4, sizeof(FVF::LIT));
				MappedSprites = nullptr;
			}

			for (u32 Index = 0; Index < DrawCount; ++Index)
			{
				const auto& DrawRange = Draws[Index];
				if (!BindSortedNode(*DrawRange.Node, false) || !DrawRange.SpriteCount)
				{
					continue;
				}

				RCache.set_xform_world(Fidentity);
				RCache.set_Geometry(Geometry);
				GRHI->StateManager->SetCullMode(DrawRange.CullMode);
				const u32 VertexCount = DrawRange.SpriteCount * 4;
				RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, VertexOffset + DrawRange.FirstSprite * 4, 0, VertexCount, 0, VertexCount / 2);
				GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
			}
			DrawCount = 0;
			SpriteCount = 0;
			Geometry = nullptr;
		}
	};
}
#endif

ICF void sorted_L1(mapSorted_Node* N)
{
	RenderNode(*N);
}

ICF void RenderHudNode(mapSorted_Node* Node)
{
	RenderNode(*Node, false, true);
}

ICF void RenderMap(mapSorted_T& Map, bool emissive = false, bool Hud = false)
{
	for (auto& Node : Map)
	{
		RenderNode(Node, emissive, Hud);
	}

	Map.clear();
}

void R_dsgraph_structure::r_dsgraph_render_ui()
{
	RenderMap(mapUI);
}

void R_dsgraph_structure::r_dsgraph_render_sorted_ui()
{
#ifdef USE_DX11
	RenderMap(mapUIEmissive);
#endif

	mapUISorted.traverseRL(sorted_L1);
	mapUISorted.clear();
}

void R_dsgraph_structure::r_dsgraph_render_hud()
{
	PROF_EVENT("r_dsgraph_render_hud");
	CHudInitializer initalizer(true, true);

	if (SurfaceCapture && SurfaceCapture->BeginPass(true))
	{
		for (auto& Node : mapHUD)
		{
			InspectSurfaceItem(*SurfaceCapture, Node.val, true);
		}
		for (auto& Node : mapHUDSorted)
		{
			InspectSurfaceItem(*SurfaceCapture, Node.val, true);
		}
	}
	RenderMap(mapHUD, false, true);

#if	RENDER==R_R1
	if (g_hud && g_hud->RenderActiveItemUIQuery())
	{
		r_dsgraph_render_hud_ui();
	}
#endif
}

void R_dsgraph_structure::r_dsgraph_render_hud_ui()
{
	PROF_EVENT("r_dsgraph_render_hud_ui");
	VERIFY(g_hud && g_hud->RenderActiveItemUIQuery());

	CHudInitializer initalizer(true, true);

	g_hud->RenderActiveItemUI();
}

void R_dsgraph_structure::r_dsgraph_render_sorted()
{
	PROF_EVENT("r_dsgraph_render_sorted");
	if (SurfaceCapture && SurfaceCapture->BeginPass(false))
	{
		for (auto& Node : mapSorted)
		{
			if (Node.val.pObject)
			{
				InspectSurfaceItem(*SurfaceCapture, Node.val, false);
			}
		}
	}

#if RENDER == R_R4 && !defined(_EDITOR)
	if (!SubspaceCapture::IsDrawing() && !RImplementation.val_bUI)
	{
		xr_vector<mapSorted_Node*, render_allocator::helper<mapSorted_Node*>::result> Sorted;
		Sorted.reserve(mapSorted.size());
		mapSorted.getRL_P(Sorted);
		SortedParticleBatch Particles;
		for (auto* Node : Sorted)
		{
			Particles.Render(*Node);
		}
	}
	else
#endif
	{
		mapSorted.traverseRL(sorted_L1);
	}
#if RENDER == R_R4
	if (!SubspaceCapture::IsDrawing())
#endif
	{
		mapSorted.clear();
	}
}

void R_dsgraph_structure::r_dsgraph_render_sorted_hud()
{
	PROF_EVENT("r_dsgraph_render_sorted_hud");

	CHudInitializer initalizer(true, true);
#ifdef USE_DX11
	auto velocity_target = RCache.get_RT(1);
	RCache.set_RT(nullptr, 1);
	RenderMap(mapHUDEmissive, true, true);
	RCache.set_RT(velocity_target, 1);

	if (g_hud && g_hud->RenderActiveItemUIQuery())
	{
		r_dsgraph_render_hud_ui();
	}
#endif

	mapHUDSorted.traverseRL(RenderHudNode);
	mapHUDSorted.clear();
}

void R_dsgraph_structure::r_dsgraph_render_emissive()
{
	PROF_EVENT("r_dsgraph_render_emissive");

#if	RENDER!=R_R1
	RenderMap(mapEmissive);
#ifndef USE_DX11
	CHudInitializer initalizer(true, true);
	RenderMap(mapHUDEmissive);
#endif // !USE_DX11
#endif
}

void R_dsgraph_structure::r_dsgraph_render_scope()
{
#if	RENDER==R_R4
	GPU_EVENT(SCOPE_BUFFER_RENDER);
	RImplementation.Target->copy_position();

	RImplementation.Target->u_setrt(NULL, NULL, RDepth);

	CHudInitializer initalizer(true, SceneDepth::Reversed());
	RenderMap(mapHUDScopeMask);
#else
	ScopeSceneRequired = mapHUDScopeMask.size() > 0;
	if (!ScopeSceneRequired)
	{
		return;
	}

	{
		CHudInitializer initalizer(true, true);
		RCache.set_ColorWriteEnable(false);
		RCache.set_Stencil(TRUE, D3DCMP_ALWAYS, 0x80, 0x80, 0x80, D3DSTENCILOP_KEEP, D3DSTENCILOP_REPLACE, D3DSTENCILOP_KEEP);
		RenderMap(mapHUDScopeMask);
	}

	RCache.set_Stencil(TRUE, D3DCMP_EQUAL, 0x80, 0x80, 0xff, D3DSTENCILOP_KEEP, D3DSTENCILOP_ZERO, D3DSTENCILOP_KEEP);
	RImplementation.Target->RenderScopeDepthReset();
	RCache.set_Stencil(FALSE);
	RCache.set_ColorWriteEnable();
#endif
}

void R_dsgraph_structure::r_dsgraph_render_wmarks()
{
	PROF_EVENT("r_dsgraph_render_wmarks");

#if	RENDER!=R_R1
	RenderMap(mapWmark);
#endif
}

void R_dsgraph_structure::r_dsgraph_render_distort()
{
	PROF_EVENT("r_dsgraph_render_distort");
	RenderMap(mapDistort);

	CHudInitializer initalizer(true, true);
	RenderMap(mapHUDDistort);
}

//////////////////////////////////////////////////////////////////////////
// sub-space rendering - shortcut to render with frustum extracted from matrix
void	R_dsgraph_structure::r_dsgraph_render_subspace	(IRender_Sector* _sector, Fmatrix& mCombined, Fvector& _cop, bool _dynamic, bool _precise_portals, CObject* O)
{
	if(!_sector) return;
	CFrustum	temp;
	temp.CreateFromMatrix			(mCombined,	FRUSTUM_P_ALL &(~FRUSTUM_P_NEAR));
	r_dsgraph_render_subspace		(_sector,&temp,mCombined,_cop,_dynamic,_precise_portals, O);
}

// sub-space rendering - main procedure
void	R_dsgraph_structure::r_dsgraph_render_subspace	(IRender_Sector* _sector, CFrustum* _frustum, Fmatrix& mCombined, Fvector& _cop, bool _dynamic, bool _precise_portals, CObject* O)
{
	PROF_EVENT("r_dsgraph_render_subspace")
	if (!_sector)
	{
		return;
	}
	RImplementation.marker			++;			// !!! critical here

	// Save and build new frustum, disable HOM
	CFrustum	ViewSave			= ViewBase;
	ViewBase						= *_frustum;
	View							= &ViewBase;

	PortalTraverser.traverse(_sector, ViewBase, _cop, mCombined, 0);
	if (psDeviceFlags.test(rsDrawStatic))
	{
		PROF_EVENT("add_static");
		for (auto* VisibleSector : PortalTraverser.r_sectors)
		{
			auto* Sector = static_cast<CSector*>(VisibleSector);
			for (auto& Frustum : Sector->r_frustums)
			{
				set_Frustum(&Frustum);
				add_Geometry(Sector->root());
			}
		}
	}

#if RENDER == R_R2
	extern int g_Dx9ParallelGraph;
	xr_task_group MuTasks;
	const bool PrepareMu = g_Dx9ParallelGraph && g_MuInstancing && phase == CRender::PHASE_SMAP && mapNormalPasses[0][0].size();
	if (PrepareMu)
	{
		// Dynamic submissions populate matrix queues. Only read immutable static LOD data here.
		MuTasks.run([this, Start = r_ssaGLOD_start, End = r_ssaGLOD_end]
		{
			PrepareMuBatches(Start, End);
		});
	}
#endif
	if (_dynamic && psDeviceFlags.test(rsDrawDynamic))
	{
		PROF_EVENT("add_dynamic")
		set_Object(0);

		g_SpatialSpace->q_frustum(lstRenderables, ISpatial_DB::O_ORDERED,
			ESPATIAL_TYPE::RENDERABLE | ESPATIAL_TYPE::RENDERABLESHADOW, ViewBase);

		// Determine visibility for dynamic part of scene
		for (u32 o_it=0; o_it<lstRenderables.size(); o_it++)
		{
			ISpatial*	spatial		= lstRenderables[o_it].get();
			CSector*	sector		= (CSector*)spatial->sector;
			if	(0==sector)										continue;	// disassociated from S/P structure
			if	(PortalTraverser.i_marker != sector->r_marker)	continue;	// inactive (untouched) sector
			for (u32 v_it=0; v_it<sector->r_frustums.size(); v_it++)
			{
				set_Frustum			(&(sector->r_frustums[v_it]));
				if (!View->testSphere_dirty(spatial->sphere.P,spatial->sphere.R))	continue;

				// renderable
				IRenderable* renderable = spatial->dcast_Renderable();
				if (0 == renderable)				continue;					// unknown, but renderable object (r1_glow???)
#if RENDER!=R_R1
				if(Device.vCameraPosition.distance_to_sqr(renderable->renderable.xform.c)<=10000.f)
				{
					if (auto* Kinematics = PKinematics(renderable->renderable.visual))
					{
						const bool ShadowCaster = (spatial->type & ESPATIAL_TYPE::RENDERABLESHADOW) != ESPATIAL_TYPE::NONE;
						if (ShadowCaster || ((spatial->type & ESPATIAL_TYPE::RENDERABLE) != ESPATIAL_TYPE::NONE &&
							!ViewSave.testSphere_dirty(spatial->sphere.P, spatial->sphere.R)))
						{
							Kinematics->CalculateBones(true);
						}
					}
				}
#endif
				if(O && O->dcast_Renderable()==renderable) continue;

				if (phase != CRender::PHASE_SMAP)
				{
					set_Object(renderable);
				}

				renderable->renderable_Render();
			}
		}

		set_Object(0);
	}

#if RENDER == R_R2
	if (PrepareMu)
	{
		PROF_EVENT("Render.MU.Join");
		MuTasks.wait();
	}
#endif
	// Restore
	ViewBase = ViewSave;
	View = 0;
}

#include "FHierrarhyVisual.h"
#include "SkeletonCustom.h"
#include "../../xrEngine/Fmesh.h"
#include "FLOD.h"

void	R_dsgraph_structure::r_dsgraph_render_R1_box	(IRender_Sector* _S, Fbox& BB, int sh)
{
	CSector*	S			= (CSector*)_S;
	lstVisuals.clear		();
	lstVisuals.push_back	(S->root());
	
	for (u32 test=0; test<lstVisuals.size(); test++)
	{
		dxRender_Visual*	V		= 	lstVisuals[test];
		
		// Visual is 100% visible - simply add it
		xr_vector<dxRender_Visual*>::iterator I,E;	// it may be usefull for 'hierrarhy' visuals
		
		switch (V->Type) {
		case MT_HIERRARHY:
			{
				// Add all children
				FHierrarhyVisual* pV = (FHierrarhyVisual*)V;
				I = pV->children.begin	();
				E = pV->children.end		();
				for (; I!=E; I++)		{
					dxRender_Visual* T			= *I;
					if (BB.intersect(T->vis.box))	lstVisuals.push_back(T);
				}
			}
			break;
		case MT_SKELETON_ANIM:
		case MT_SKELETON_RIGID:
			{
				// Add all children	(s)
				CKinematics * pV		= (CKinematics*)V;
				pV->CalculateBones		(true);
				I = pV->children.begin	();
				E = pV->children.end		();
				for (; I!=E; I++)		{
					dxRender_Visual* T				= *I;
					if (BB.intersect(T->vis.box))	lstVisuals.push_back(T);
				}
			}
			break;
		case MT_LOD:
			{
				FLOD		* pV		=	(FLOD*) V;
				I = pV->children.begin		();
				E = pV->children.end		();
				for (; I!=E; I++)		{
					dxRender_Visual* T				= *I;
					if (BB.intersect(T->vis.box))	lstVisuals.push_back(T);
				}
			}
			break;
		default:
			{
				// Renderable visual
				ShaderElement* E_	= V->shader->E[sh]._get();
				if (E_ && !(E_->flags.bDistort))
				{
					for (u32 pass=0; pass<E_->passes.size(); pass++)
					{
						RCache.set_Element			(E_,pass);
						V->Render					(-1.f);
					}
				}
			}
			break;
		}
	}
}

#include "dxRenderDeviceRender.h"

void R_dsgraph_structure::renderImGuiDebugWindow_SVGStorage()
{
	if (ImGui::Begin("Render Debug - SVG Storage"), &Engine.External.EditorStates[static_cast<u8>(EditorUI::Tools_RenderDebug_SVGStorageViewer)])
	{
		if (DEV)
		{
			CSVGStorage* pStorage = DEV->GetSVGStorage();

			if (pStorage)
			{
				xrCriticalSectionGuard Guard(pStorage->GetAtlasLock());
#ifdef USE_DX11
				pStorage->FlushAtlasUploads();
#endif
				if (ImGui::CollapsingHeader("Runtime"))
				{
					CTextureAtlas* pDefault = pStorage->get_atlas(_kSVGStorage_DefaultAtlasID);

					auto p_atlas_draw = [](const CTextureAtlas* pAtlas)->void {
						ImGui::PushID(static_cast<int>(pAtlas->getID()));

						static bool _ViewerState_EnableDeleting = false;
						static xr_stack_string<256> _ViewerState_QueryResult;
						static float _ViewerState_QueryWidth = 0.0f;
						static float _ViewerState_QueryHeight = 0.0f;

						char name[32];
						xr_sprintf(name, sizeof(name), "[%d] %s", pAtlas->getID(), _kSVGStorage_DefaultAtlasName);

						if (ImGui::CollapsingHeader(name))
						{
							const auto& elements = pAtlas->getElements();

							ImGui::SeparatorText("Atlas Info");

							ImGui::Text("width: %.2f", float(pAtlas->getWidth()));
							ImGui::Text("height: %.2f", float(pAtlas->getHeight()));

							ImGui::Checkbox("Deleting", &_ViewerState_EnableDeleting);

							ImGui::DragFloat("w", &_ViewerState_QueryWidth);
							ImGui::DragFloat("h", &_ViewerState_QueryHeight);

							if (ImGui::Button("find nearest"))
							{
								const auto* pElement = pAtlas->findNearest(_ViewerState_QueryWidth, _ViewerState_QueryHeight);

								if (pElement)
								{
									xr_sprintf(_ViewerState_QueryResult.data(), _ViewerState_QueryResult.max_size(), "w: %.2f h: %.2f\nx: %.2f y: %.2f\nu0: %.2f v0: %.2f u1: %.2f v1: %.2f", pElement->w(), pElement->h(), pElement->x(), pElement->y(), pElement->u0(pAtlas->getWidth()), pElement->v0(pAtlas->getHeight()), pElement->u1(pAtlas->getWidth()), pElement->v1(pAtlas->getHeight()));
								}
								else
								{
									_ViewerState_QueryResult.clear();
									xr_sprintf(_ViewerState_QueryResult.data(), _ViewerState_QueryResult.max_size(), "failed to obtain element!");
								}
							}

							if (_ViewerState_QueryResult.empty() == false)
							{
								ImGui::SameLine();
								if (ImGui::Button("Reset"))
								{
									_ViewerState_QueryResult.clear();
								}

								ImGui::Text("Nearest Query:");
								ImGui::Text("%s", _ViewerState_QueryResult.c_str());
							}


							ImGui::SeparatorText("Elements");
							ImGui::Text("amount: %zu", elements.size());

							ImGui::SeparatorText("Atlas");

							float atlasPixelW = pAtlas->getWidth();
							float atlasPixelH = pAtlas->getHeight();

							ImVec2 atlasDisplaySize = ImVec2((float)atlasPixelW, (float)atlasPixelH);

							ImGui::Image(pAtlas->getResource(), atlasDisplaySize, ImVec2(0, 0), ImVec2(1, 1), ImVec4(1, 1, 1, 1), ImVec4(1, 1, 1, 1));

							ImVec2 atlasMin = ImGui::GetItemRectMin();
							ImVec2 atlasMax = ImGui::GetItemRectMax();
							ImVec2 atlasOnScreenSize = ImVec2(atlasMax.x - atlasMin.x,
								atlasMax.y - atlasMin.y);

							float scaleX = atlasOnScreenSize.x / (float)atlasPixelW;
							float scaleY = atlasOnScreenSize.y / (float)atlasPixelH;

							ImVec2 parentCursorBackup = ImGui::GetCursorPos();

							int hoveredIndex = -1;
							ImVec2   hoveredSubMin, hoveredSubSize;

							ImVec2 mousePos = ImGui::GetMousePos();

							bool break_called = false;
							u32 hovered_icon_w;
							u32 hovered_icon_h;
							float hovered_icon_x;
							float hovered_icon_y;

							float hovered_icon_u0;
							float hovered_icon_v0;
							float hovered_icon_u1;
							float hovered_icon_v1;

							int i = 0;
							for (const auto& element : elements)
							{

								ImVec2 subMin = ImVec2(
									atlasMin.x + 1 + element.x() * scaleX,
									atlasMin.y + 1 + element.y() * scaleY
								);

								ImVec2 subSize = ImVec2(
									element.w() * scaleX,
									element.h() * scaleY
								);
								ImVec2 subMax = ImVec2(subMin.x + subSize.x,
									subMin.y + subSize.y);


								if (mousePos.x >= subMin.x && mousePos.x <= subMax.x &&
									mousePos.y >= subMin.y && mousePos.y <= subMax.y)
								{
									hoveredIndex = i;

									hovered_icon_w = element.w();
									hovered_icon_h = element.h();
									hovered_icon_x = element.x();
									hovered_icon_y = element.y();

									hovered_icon_u0 = element.u0(pAtlas->getWidth());
									hovered_icon_v0 = element.v0(pAtlas->getHeight());

									hovered_icon_u1 = element.u1(pAtlas->getWidth());
									hovered_icon_v1 = element.v1(pAtlas->getHeight());

									hoveredSubMin = subMin;
									hoveredSubSize = subSize;
									break_called = true;
									break; // stop after first hit (assuming subregions donâ€™t overlap)
								}

								++i;
							}

							i = 0;

							bool hovered_icon_clicked = false;
							for (const auto& element : elements)
							{
								ImVec2 subMin = ImVec2(
									atlasMin.x + 1 + element.x() * scaleX,
									atlasMin.y + 1 + element.y() * scaleY
								);
								ImVec2 subSize = ImVec2(
									element.w() * scaleX,
									element.h() * scaleY
								);


								ImU32 borderColor = (i == hoveredIndex)
									? IM_COL32(255, 255, 0, 255) // yellow
									: IM_COL32(255, 0, 0, 255); // red


								ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(0, 0));
								ImGui::PushStyleColor(ImGuiCol_ChildBg, ImVec4(0, 0, 0, 0));

								ImGuiWindowFlags childFlags =
									ImGuiWindowFlags_NoTitleBar |
									ImGuiWindowFlags_NoResize |
									ImGuiWindowFlags_NoMove |
									ImGuiWindowFlags_NoScrollbar |
									ImGuiWindowFlags_NoScrollWithMouse |
									ImGuiWindowFlags_NoSavedSettings;

								ImGui::SetCursorScreenPos(subMin);
								char subRegionChildId[48];
								xr_sprintf(subRegionChildId, sizeof(subRegionChildId), "SubRegion##%d", i);
								ImGui::BeginChild(
									subRegionChildId,
									subSize,
									/*border=*/false,
									childFlags
								);


								ImDrawList* dl = ImGui::GetWindowDrawList();
								ImVec2 rectMin = ImVec2(subMin.x - 0.5f,
									subMin.y);
								ImVec2 rectMax = ImVec2(subMin.x + subSize.x + 0.5f,
									subMin.y + subSize.y);

								dl->AddRect(rectMin,
									rectMax,
									borderColor,
									0.0f,
									0,
									2.0f);


								ImGui::Dummy(subSize);

								if (i == hoveredIndex)
								{
									hovered_icon_clicked = ImGui::IsItemClicked();
								}

								ImGui::EndChild();
								ImGui::PopStyleColor();
								ImGui::PopStyleVar();


								ImGui::SetCursorPos(parentCursorBackup);

								++i;
							}


							if (hoveredIndex >= 0 && hovered_icon_w && hovered_icon_h)
							{
								bool clicked = ImGui::IsItemClicked();

								if (_ViewerState_EnableDeleting)
								{
									if (hovered_icon_clicked)
									{
										// yeah slow (prob dumb), but it is for debug purposes, so there's no need to point out on that thing, seriously :/
										// upd: we don't need to make removeElement as const since it is obvious write operation and must be accessible only when we have non const pointer (like we don't read, but this viewer is for reading mainly)
										const_cast<CTextureAtlas*>(pAtlas)->removeElement(hovered_icon_w, hovered_icon_h);
									}
								}

								ImGui::BeginTooltip();
								ImGui::Text("Lookup id: %d", hoveredIndex);
								ImGui::SeparatorText("Dimensions");
								ImGui::Text("w=%.2f h=%.2f", float(hovered_icon_w), float(hovered_icon_h), hovered_icon_x, hovered_icon_y);
								ImGui::SeparatorText("Offset");
								ImGui::Text("x=%.2f y=%.2f", hovered_icon_x, hovered_icon_y);
								ImGui::SeparatorText("UV");
								ImGui::Text("u0=%.2f v0=%.2f\nu1=%.2f v1=%.2f", hovered_icon_u0, hovered_icon_v0, hovered_icon_u1, hovered_icon_v1);


								ImGui::EndTooltip();
							}
						}
						ImGui::PopID();
						};

					p_atlas_draw(pDefault);
					const auto& atlases = pStorage->get_atlases();

					for (const auto& atlas : atlases)
					{
						p_atlas_draw(&atlas);
					}
				}

				if (ImGui::CollapsingHeader("Cache"))
				{
#ifdef DEBUG
					xr_vector<CSVGStorage::SvgDebugCacheTableRow> rows;
					pStorage->DebugCollectSvgCacheRows(rows);
					if (ImGui::Button("Invalidate document LRU"))
						pStorage->InvalidateAllSvgDocuments();
					ImGui::Text(
						"doc LRU hits: %llu misses: %llu",
						static_cast<unsigned long long>(pStorage->DebugGetSvgDocCacheHits()),
						static_cast<unsigned long long>(pStorage->DebugGetSvgDocCacheMisses()));
					ImGui::Text("new atlas allocations: %llu", static_cast<unsigned long long>(pStorage->DebugGetSvgNewAtlasAllocCount()));
					if (pStorage->DebugGetSvgRenderToBitmapSamples() > 0)
					{
						const double avgNs = static_cast<double>(pStorage->DebugGetSvgRenderToBitmapNsAccum()) /
							static_cast<double>(pStorage->DebugGetSvgRenderToBitmapSamples());
						ImGui::Text("renderToBitmap avg ns: %.0f", avgNs);
					}
					if (ImGui::Button("Reset SVG metrics"))
						pStorage->DebugResetSvgMetrics();
					if (ImGui::BeginTable("svg_cache", 4, ImGuiTableFlags_Borders))
					{
						ImGui::TableSetupColumn("key");
						ImGui::TableSetupColumn("variants");
						ImGui::TableSetupColumn("pixels");
						ImGui::TableSetupColumn("last access");
						ImGui::TableHeadersRow();
						for (const auto& r : rows)
						{
							ImGui::TableNextRow();
							ImGui::TableNextColumn();
							ImGui::TextUnformatted(r.tableKey.c_str());
							ImGui::TableNextColumn();
							ImGui::Text("%u", r.variantCount);
							ImGui::TableNextColumn();
							ImGui::Text("%u", r.totalRasterPixels);
							ImGui::TableNextColumn();
							ImGui::Text("%llu", static_cast<unsigned long long>(r.lastAccessSeq));
						}
						ImGui::EndTable();
					}
#endif
				}
			}
		}
	}

	ImGui::End();
}
