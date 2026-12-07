/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#include "stdafx.h"
#include "GpuSceneInternal.h"
#include "GrassTables.h"

namespace GpuSceneInternal
{
namespace
{
constexpr u32 GrassItemSize = sizeof(CDetail::SlotItem);
constexpr u64 GrassTileBytes = SCENE_GRASS_TILES * sizeof(u32);
constexpr u32 GrassTileSize = 32;
// Entries of the visible list per instance the buffers hold: a near instance takes one per cluster of its mesh
constexpr u32 GrassEntries = 2;
// Grown blades: the views of a frame a counter each, the places of the main view and of a shadow view, the work of a view
constexpr u32 GrassCounters = 64;
constexpr u32 GrassMainPlaces = 1u << 20;
constexpr u32 GrassShadowPlaces = 1u << 17;
constexpr u32 GrassWorkItems = 1u << 18;
xr_vector<u32> GrassWork;
// A cell ExpandWork takes: its squared distance's bits, which order as the distance does, then the cell, then the
// candidates it grows
xr_vector<u64> GrassNear;

void TellGrass(u32 Reason, const char* Line)
{
	static u32 Told = 0;
	if (!(Told & (1u << Reason)))
	{
		Told |= 1u << Reason;
		Msg("! [grass] %s", Line);
	}
}
} // namespace

nri::Descriptor* SliceView(IRHIDepthStencilView& Target, u32 Slice)
{
	return Target.GetSurface()->Owner->View(NriTarget::EView::Depth, 0, Slice);
}

void ReleaseGrass(GrassSet& Set)
{
	if (!Set.Items.Buffer)
	{
		return;
	}

	for (nri::Descriptor* View : Set.Views)
	{
		Api.DestroyDescriptor(View);
	}

	for (nri::Buffer* Buffer : { Set.Items.Buffer, Set.Args.Buffer, Set.Visible.Buffer, Set.Places.Buffer, Set.Counters.Buffer })
	{
		Api.DestroyBuffer(Buffer);
	}

	Set = {};
}

namespace
{
void ReserveGrass(GrassSet& Set, u32 Count)
{
	const u32 Capacity = std::max(Count, std::max(Set.Capacity * 2, 16384u));
	ReleaseGrass(Set);
	Set.Capacity = Capacity;
	Set.TileFrame = u32(-1);

	const nri::BufferUsageBits Storage = nri::BufferUsageBits::SHADER_RESOURCE_STORAGE;
	Set.Items.Buffer = CreateBuffer(u64(Capacity) * GrassItemSize, GrassItemSize, Storage | nri::BufferUsageBits::SHADER_RESOURCE, "Scene grass instances");
	Set.Args.Buffer = CreateBuffer(GrassDrawBytes + GrassTileBytes * 2, 0, Storage | nri::BufferUsageBits::ARGUMENT, "Scene grass arguments");
	Set.Visible.Buffer = CreateBuffer(u64(Capacity) * GrassEntries * 5 * sizeof(u32), 0, Storage | nri::BufferUsageBits::SHADER_RESOURCE, "Scene visible grass");
	Set.Places.Buffer = CreateBuffer(u64(Capacity) * sizeof(u32), 0, Storage | nri::BufferUsageBits::SHADER_RESOURCE, "Scene grass place words");
	Set.Counters.Buffer = CreateBuffer(GrassCounters * sizeof(u32), 0, Storage | nri::BufferUsageBits::SHADER_RESOURCE, "Scene grass counters");

	nri::BufferViewDesc View = {};
	View.buffer = Set.Items.Buffer;
	View.type = nri::BufferView::STRUCTURED_BUFFER;
	View.structureStride = GrassItemSize;
	Api.CreateBufferView(View, Set.Views[0]);
	View.type = nri::BufferView::STORAGE_STRUCTURED_BUFFER;
	Api.CreateBufferView(View, Set.Views[4]);
	View = {};
	View.format = nri::Format::R32_UINT;

	const nri::BufferView Write = nri::BufferView::STORAGE_BUFFER, Read = nri::BufferView::BUFFER;
	const std::pair<nri::Buffer*, nri::BufferView> Typed[8] = { { Set.Args.Buffer, Write }, { Set.Visible.Buffer, Write }, { Set.Visible.Buffer, Read }, { nullptr, Read },
		{ Set.Places.Buffer, Write }, { Set.Counters.Buffer, Write }, { Set.Places.Buffer, Read }, { Set.Counters.Buffer, Read } };

	for (u32 Index = 0; Index < 8; ++Index)
	{
		View.buffer = Typed[Index].first;
		View.type = Typed[Index].second;

		if (View.buffer)
		{
			Api.CreateBufferView(View, Set.Views[1 + Index]);
		}
	}

	Api.AllocateDescriptorSets(*GrassPool, *GrassLayout, 0, Set.Sets, FrameCount, 0);

	// scene_depth: the instances where the moving objects' vertices are, the grass list for the visible one;
	// the heap's index pages are not read
	nri::Descriptor* Tables[5 + PageSlots];
	nri::Descriptor* Lists[2 + PageSlots];
	std::copy(SceneTableViews, SceneTableViews + 4, Tables);
	std::copy(VertexPageViews, VertexPageViews + PageSlots, Tables + 4);
	Tables[4 + PageSlots] = Set.Views[0];
	std::fill(Lists, Lists + 2 + PageSlots, ClusterIndexView);
	Lists[1] = Set.Views[3];

	Api.AllocateDescriptorSets(*GrassDrawPool, *DrawLayout, 0, &Set.DrawSet, 1, 0);
	const nri::UpdateDescriptorRangeDesc Updates[5] = { { Set.DrawSet, 0, 0, Tables, 5 + PageSlots }, { Set.DrawSet, 1, 0, Lists, 2 + PageSlots }, { Set.DrawSet, 2, 0, &AlphaView, 1 }, { Set.DrawSet, 3, 0, &ModelView, 1 },
		{ Set.DrawSet, 4, 0, WindReads, 4 } };
	Api.UpdateDescriptorRanges(Updates, 5);

	for (nri::DescriptorSet* Cull : Set.Sets)
	{
		const nri::UpdateDescriptorRangeDesc CullUpdates[4] = { { Cull, 0, 0, &Set.Views[0], 1 }, { Cull, 1, 0, &Set.Views[1], 2 }, { Cull, 3, 0, &ClusterIndexView, 1 }, { Cull, 4, 0, &Set.Views[7], 2 } };
		Api.UpdateDescriptorRanges(CullUpdates, 4);
	}
}

// The expand's sets with the level's tables and the frame's instances, place words and counters: once a build of the
// tables, every frame slot's set at once, which is safe as a build after the load waits for the GPU (GrassTables::Apply)
void BindTables(GrassSet& Set, const GrassTables& Tables)
{
	if (!Set.ExpandSets[0])
	{
		Api.AllocateDescriptorSets(*GrassPool, *GrassExpandLayout, 0, Set.ExpandSets, FrameCount, 0);
	}

	Set.ExpandBuilt = Tables.Built;
	nri::Descriptor* Records[2] = { Tables.View(GrassTable::Species), Tables.View(GrassTable::Cells) };
	nri::Descriptor* Words[3] = { Tables.View(GrassTable::Kinds), Tables.View(GrassTable::Density), Tables.View(GrassTable::Ground) };
	nri::Descriptor* Sums = Tables.View(GrassTable::Sums);

	for (nri::DescriptorSet* Expand : Set.ExpandSets)
	{
		const nri::UpdateDescriptorRangeDesc Updates[5] = { { Expand, 0, 0, Records, 2 }, { Expand, 1, 0, Words, 3 }, { Expand, 4, 0, &Set.Views[4], 1 }, { Expand, 5, 0, &Set.Views[5], 2 }, { Expand, 6, 0, &Sums, 1 } };
		Api.UpdateDescriptorRanges(Updates, 5);
	}
}

// The view's work for scene_grass_expand in GrassWork: a word a cell of the tables with ground, within Reach of the main
// eye and inside the view's planes, and a candidate of its texels it grows (cell | candidate << 24), as many candidates as
// the thinning at its nearest point keeps, nearest cells first. returns their count
u32 ExpandWork(const GpuScene::GrassField& Field, const Hlsl::float4* Planes, u32 PlaneCount, float Reach, bool IsShadow)
{
	const GrassTables& Tables = *Field.Tables;
	const Fvector& Eye = RFrame.vCameraPosition;
	const float Side = float(GRASS_CELL_SIDE);
	GrassWork.clear();
	GrassNear.clear();

	if (u64(Tables.CellsWide) * Tables.CellsDeep > 1u << 24)
	{
		TellGrass(0, "the level has more grass cells than a work item names: no grass is drawn");
		return 0;
	}

	const s32 FirstX = std::max(iFloor((Eye.x - Reach - Tables.Corner.x) / Side), 0), LastX = std::min(iFloor((Eye.x + Reach - Tables.Corner.x) / Side), s32(Tables.CellsWide) - 1);
	const s32 FirstZ = std::max(iFloor((Eye.z - Reach - Tables.Corner.y) / Side), 0), LastZ = std::min(iFloor((Eye.z + Reach - Tables.Corner.y) / Side), s32(Tables.CellsDeep) - 1);
	GrassNear.reserve(size_t(std::max(LastX - FirstX + 1, 0)) * size_t(std::max(LastZ - FirstZ + 1, 0)));
	u32 Total = 0;

	for (s32 Z = FirstZ; Z <= LastZ; ++Z)
	{
		for (s32 X = FirstX; X <= LastX; ++X)
		{
			const u32 Index = u32(Z) * Tables.CellsWide + u32(X);
			const Hlsl::GrassCell& Cell = Tables.Cells[Index];
			if (!Cell.blocks || Cell.tile == GRASS_NO_TILE)
			{
				continue;
			}

			const Fvector Half = { Side * 0.5f, Cell.span * 0.5f + 1.5f, Side * 0.5f };
			const Fvector Middle = { Tables.Corner.x + float(X) * Side + Half.x, Cell.base + Half.y, Tables.Corner.y + float(Z) * Side + Half.z };
			const Fvector Nearest = { std::clamp(Eye.x, Middle.x - Half.x, Middle.x + Half.x), std::clamp(Eye.y, Middle.y - Half.y, Middle.y + Half.y), std::clamp(Eye.z, Middle.z - Half.z, Middle.z + Half.z) };
			const float Distance = Nearest.distance_to_sqr(Eye);
			const auto IsOut = [&](const Hlsl::float4& Plane) { return Plane.x * Middle.x + Plane.y * Middle.y + Plane.z * Middle.z + Plane.w > std::abs(Plane.x) * Half.x + std::abs(Plane.y) * Half.y + std::abs(Plane.z) * Half.z; };

			if (Distance > Reach * Reach || std::any_of(Planes, Planes + PlaneCount, IsOut))
			{
				continue;
			}

			// A shadow view keeps a blade the cull's share keeps (scene_grass_cull.cs.hlsl). At most 255 candidates
			float Kept = GrassKept(Distance);
			Kept = IsShadow ? std::min(Kept, 1.25f * std::clamp(64.0f / std::max(Distance, 1e-4f), 0.25f, 1.0f)) : Kept;
			const u32 Levels = std::max(u32(std::ceil(float(Field.Candidates) * std::min(1.5f * Kept, 1.0f))), 1u);
			GrassNear.push_back(u64(std::bit_cast<u32>(Distance)) << 32 | Index << 8 | Levels);
			Total += Levels;
		}
	}

	std::sort(GrassNear.begin(), GrassNear.end());
	GrassWork.reserve(std::min(Total, GrassWorkItems));

	for (const u64 Item : GrassNear)
	{
		for (u32 Level = 0; Level < (Item & 0xFF); ++Level)
		{
			if (GrassWork.size() == GrassWorkItems)
			{
				TellGrass(1, "a view has more grass work than it takes: its farthest cells draw no grass");
				return GrassWorkItems;
			}

			GrassWork.push_back(u32(Item) >> 8 | Level << 24);
		}
	}

	return u32(GrassWork.size());
}

// g_Runs of a frame slot holding at least Words: a larger one is made after the frame's passes are done
void ReserveRuns(u32 Words)
{
	if (Words <= GrassRunCapacity)
	{
		return;
	}

	GRHI->Flush();
	GrassRunCapacity = std::max(Words, std::max(GrassRunCapacity * 2, 65536u));
	GrassRunFrame = u32(-1);

	for (u32 Slot = 0; Slot < FrameCount; ++Slot)
	{
		if (GrassRunBuffers[Slot])
		{
			Api.DestroyDescriptor(GrassRunViews[Slot]);
			Api.DestroyBuffer(GrassRunBuffers[Slot]);
		}

		nri::BufferDesc Desc = {};
		Desc.size = u64(GrassRunCapacity) * sizeof(u32);
		Desc.usage = nri::BufferUsageBits::SHADER_RESOURCE;
		Api.CreateCommittedBuffer(*GRHI->Nri->Device, nri::MemoryLocation::HOST_UPLOAD, 0.0f, Desc, GrassRunBuffers[Slot]);
		nri::BufferViewDesc View = {};
		View.buffer = GrassRunBuffers[Slot];
		View.type = nri::BufferView::BUFFER;
		View.format = nri::Format::R32_UINT;
		Api.CreateBufferView(View, GrassRunViews[Slot]);
	}
}

nri::Pipeline* FindGrassPipeline(nri::Format Format, bool IsSpot)
{
	for (const GrassPipeline& Item : GrassPipelines)
	{
		if (Item.Format == Format && Item.IsSpot == IsSpot)
		{
			return Item.Pipeline;
		}
	}

	ShaderExternalMap Defines;
	Defines["USE_AREF"] = "1";
	Defines["USE_GRASS"] = "1";

	GrassVertex = DEV->_CreateVS("common\\scene_depth", Defines);
	GrassPixels = DEV->_CreatePS("common\\scene_depth", Defines);
	const nri::ShaderDesc Shaders[2] = { ShaderCode(GrassVertex->vs, nri::StageBits::VERTEX_SHADER), ShaderCode(GrassPixels->ps, nri::StageBits::FRAGMENT_SHADER) };
	const RHIRasterizerDesc& Raster = DepthState->state->Raster;

	nri::GraphicsPipelineDesc Desc = {};
	Desc.pipelineLayout = DrawLayout;
	Desc.inputAssembly.topology = nri::Topology::TRIANGLE_LIST;
	// Grass is drawn from both sides
	Desc.rasterization.cullMode = nri::CullMode::NONE;
	Desc.rasterization.depthBias = { float(Raster.DepthBias), Raster.DepthBiasClamp, Raster.SlopeScaledDepthBias };
	Desc.rasterization.depthClamp = !Raster.DepthClipEnable;
	Desc.outputMerger.depthStencilFormat = Format;
	Desc.outputMerger.depth.compareOp = IsSpot ? nri::CompareOp::LESS_EQUAL : Compare[u32(DepthState->state->Depth.DepthFunc)];
	Desc.outputMerger.depth.write = true;
	Desc.shaders = Shaders;
	Desc.shaderNum = 2;

	nri::Pipeline* Pipeline = nullptr;
	PROF_EVENT("ScenePipelineCreate");
	Api.CreateGraphicsPipeline(*GRHI->Nri->Device, Desc, Pipeline);
	GrassPipelines.push_back({ Format, IsSpot, Pipeline });
	return Pipeline;
}
} // namespace

// A caster outside a side of the main view shadows nothing the eye sees when the light carries its shadow
// further out: the sides the light leaves by, and the plane behind the eye, cull the casters as well.
// returns the count of the planes with these
u32 AddCasterPlanes(Hlsl::float4* Planes, u32 Count, const Fvector& Look)
{
	if (Look.square_magnitude() <= 0.0f)
	{
		return Count;
	}

	const CFrustum& Main = RImplementation.ViewBase;
	Fplane Behind;
	Behind.n.invert(RFrame.vCameraDirection);
	Behind.d = -Behind.n.dotproduct(RFrame.vCameraPosition);

	for (int Side = 0; Side <= Main.p_count && Count < SCENE_VIEW_PLANES; ++Side)
	{
		Fplane Source = Behind;

		if (Side < Main.p_count)
		{
			Source = Main.planes[Side];
		}

		if (Source.n.dotproduct(Look) >= 0.0f)
		{
			Planes[Count++].set(Source.n.x, Source.n.y, Source.n.z, Source.d);
		}
	}

	return Count;
}
} // namespace GpuSceneInternal

// The cull's pipeline and the pools its sets and the draws' sets come from, made once
void MakeGrassPipeline()
{
	if (GrassLayout)
	{
		return;
	}

	const nri::StageBits Compute = nri::StageBits::COMPUTE_SHADER;
	const nri::DescriptorRangeDesc Ranges[5] = { { 0, 1, nri::DescriptorType::STRUCTURED_BUFFER, Compute }, { 0, 2, nri::DescriptorType::STORAGE_BUFFER, Compute }, { 1, 1, nri::DescriptorType::TEXTURE, Compute, nri::DescriptorRangeBits::PARTIALLY_BOUND }, { 2, 1, nri::DescriptorType::BUFFER, Compute, nri::DescriptorRangeBits::ALLOW_UPDATE_AFTER_SET }, { 3, 2, nri::DescriptorType::BUFFER, Compute } };

	GrassLayout = CreateLayout(Compute, Ranges, 5);
	GrassCullShader = DEV->_CreateCS("common\\scene_grass_cull");
	nri::ComputePipelineDesc Desc = {};
	Desc.pipelineLayout = GrassLayout;
	Desc.shader = ShaderCode(GrassCullShader->sh, Compute);
	Api.CreateComputePipeline(*GRHI->Nri->Device, Desc, GrassCullPipeline);

	// The expand writes from u2: on D3D11 a buffer written at an output slot is unbound from it when a later pass reads it,
	// and the cull writes u0 and u1
	const nri::DescriptorRangeDesc ExpandRanges[7] = { { 0, 2, nri::DescriptorType::STRUCTURED_BUFFER, Compute }, { 2, 3, nri::DescriptorType::BUFFER, Compute }, { 5, 1, nri::DescriptorType::BUFFER, Compute, nri::DescriptorRangeBits::ALLOW_UPDATE_AFTER_SET },
		{ 6, 1, nri::DescriptorType::TEXTURE, Compute, nri::DescriptorRangeBits::PARTIALLY_BOUND }, { 2, 1, nri::DescriptorType::STORAGE_STRUCTURED_BUFFER, Compute }, { 3, 2, nri::DescriptorType::STORAGE_BUFFER, Compute },
		{ 7, 1, nri::DescriptorType::BUFFER, Compute } };

	GrassExpandLayout = CreateLayout(Compute, ExpandRanges, 7);
	GrassExpandShader = DEV->_CreateCS("common\\scene_grass_expand");
	Desc.pipelineLayout = GrassExpandLayout;
	Desc.shader = ShaderCode(GrassExpandShader->sh, Compute);
	Api.CreateComputePipeline(*GRHI->Nri->Device, Desc, GrassExpandPipeline);

	nri::BufferViewDesc View = {};
	View.buffer = StreamApi.GetStreamerConstantBuffer(*Streamer);
	View.type = nri::BufferView::CONSTANT_BUFFER;
	View.size = (sizeof(Hlsl::SceneGrassView) + 255) & ~255u;
	Api.CreateBufferView(View, GrassBlock);

	nri::DescriptorPoolDesc PoolDesc = {};
	PoolDesc.descriptorSetMaxNum = 64;
	PoolDesc.structuredBufferMaxNum = 96;
	PoolDesc.storageBufferMaxNum = 128;
	PoolDesc.storageStructuredBufferMaxNum = 32;
	PoolDesc.textureMaxNum = 64;
	PoolDesc.bufferMaxNum = 192;
	Api.CreateDescriptorPool(*GRHI->Nri->Device, PoolDesc, GrassPool);

	// The sets of the draw: the scene's own tables with the frame's instances and their visible list
	PoolDesc = {};
	PoolDesc.descriptorSetMaxNum = 32;
	PoolDesc.structuredBufferMaxNum = 32 * (6 + PageSlots);
	PoolDesc.bufferMaxNum = 32 * (2 + PageSlots);
	PoolDesc.textureMaxNum = 32 * 5;
	Api.CreateDescriptorPool(*GRHI->Nri->Device, PoolDesc, GrassDrawPool);
	MakeWind();
}

bool GpuScene::DrawGrass(GfxCmdList& Cmd, u32 Frame, const GrassBin* Bins, u32 BinCount, const CFrustum& Frustum, const DepthDraw& Draw, float Reach, const GrassField& Field)
{
	IRHISurface* Surface = Draw.IsForward ? nullptr : Draw.Target->GetSurface();
	const u32 Format = Surface ? NriDepthFormat(Surface->GetFormat()) : 0;
	if (!ClusterCount || !AlphaView || !DepthState || !BinCount || BinCount > SCENE_GRASS_BINS || (!Draw.IsForward && !Format))
	{
		return false;
	}

	Hlsl::SceneGrassView Block = {};
	u32 Total = 0;
	u32 Most = 0;

	for (u32 Bin = 0; Bin < BinCount; ++Bin)
	{
		const GrassBin& Item = Bins[Bin];
		if (Item.Cluster == u32(-1))
		{
			return false;
		}

		// An entry is as many corners as the largest mesh a view draws: every view draws the whole one of a near blade
		Most = std::max(Most, std::min(std::max(Item.Triangles, Item.FarTriangles), SCENE_CLUSTER_TRIANGLES));

		Block.bins[Bin] = { Total, Item.Count, Item.Radius, Item.Cluster, (Item.FarTriangles + SCENE_CLUSTER_TRIANGLES - 1) / SCENE_CLUSTER_TRIANGLES, (Item.Triangles + SCENE_CLUSTER_TRIANGLES - 1) / SCENE_CLUSTER_TRIANGLES, Item.Variant | (u32(std::clamp(Item.FarCover, 1.0f / 65535.0f, 1.0f) * 65535.0f) << 16), Item.FarTriangles | (Item.Triangles << 16) };
		Block.bins[Bin].own_radius = Item.OwnRadius;

		if (const auto Found = GrassDraws.find(Item.Cluster); Found != GrassDraws.end())
		{
			Block.bins[Bin].index_start = Found->second.IndexStart;
			Block.bins[Bin].vertices = Found->second.Vertices;
			Block.bins[Bin].material = Found->second.Material;
		}

		if (Item.Variant)
		{
			std::copy(Item.Wave, Item.Wave + 4, Block.waves + (Item.Variant - 1) * 4);
		}

		Total += Item.Count;
	}

	u32 Planes = std::min(u32(Frustum.p_count), SCENE_VIEW_PLANES);
	for (u32 Plane = 0; Plane < Planes; ++Plane)
	{
		const Fplane& Source = Frustum.planes[Plane];
		Block.planes[Plane].set(Source.n.x, Source.n.y, Source.n.z, Source.d);
	}

	Planes = AddCasterPlanes(Block.planes, Planes, Draw.Look);
	const u32 Work = ExpandWork(Field, Block.planes, Planes, Reach, !Draw.IsForward);

	if (!Work)
	{
		return true;
	}

	// A blade's model is a few triangles: an entry is not drawn with the corners no cluster of the frame has
	// The forward frame culls its grass after the depth pyramid of its first part is built: a blade is tested on it
	const bool IsHidden = Draw.IsForward && HizRead && IsForwardBinned();
	Block.limits = { Most * 3, 0u, Draw.IsForward ? 1u : 0u, IsHidden ? 1u : 0u };
	Block.budget.set(0.0f, 0.0f, 0.0f, 0.0f);

	if (IsHidden)
	{
		// r_culling_quality: the layers of grass a tile of the screen keeps
		static constexpr float Layers[] = { 4.0f, 8.0f, 0.0f };
		u32 Size = GrassTileSize;

		while (((HizWidth * 4 + Size - 1) / Size) * ((HizHeight * 4 + Size - 1) / Size) > SCENE_GRASS_TILES)
		{
			Size *= 2;
		}

		Block.budget.set(Layers[std::min<u32>(ps_r_culling_quality, 2)], float(Frame & 1), float((HizWidth * 4 + Size - 1) / Size), float((HizHeight * 4 + Size - 1) / Size));
	}


	GrassSet& Set = Grass;
	GPU_EVENT(SceneGrass);

	MakeGrassPipeline();
	ComposeWind(Field.Wind, Frame);
	WindFields(Block.wind_origin, Block.wind, Block.wind_grid);
	TrampleFields(Block.trample);

	if (SCENE_GRASS_ITEMS > Set.Capacity)
	{
		// Passes recorded before read the old buffers
		PROF_EVENT("GrassReserve");
		GRHI->Flush();
		ReserveGrass(Set, SCENE_GRASS_ITEMS);
	}

	const u32 Slot = Frame % FrameCount;

	if (Set.RegionFrame != Frame)
	{
		Set.RegionFrame = Frame;
		Set.RegionEnd = 0;
		Set.CounterEnd = 0;
		Set.WorkEnd = Field.KeyCount;
	}

	// A lane of the expand grows at most one blade: a view takes no more places than its work has lanes
	const u32 Places = std::min({ Work * 64, Draw.IsForward ? GrassMainPlaces : GrassShadowPlaces, SCENE_GRASS_ITEMS - Set.RegionEnd });

	if (!Places || Set.CounterEnd == GrassCounters)
	{
		TellGrass(2, "the frame's views take more grass places than the instances hold: a view draws no grass");
		return true;
	}

	if (Set.ExpandBuilt != Field.Tables->Built)
	{
		BindTables(Set, *Field.Tables);
	}

	// g_Runs: the key->bin table, then the work of every view of the frame after the views before it
	ReserveRuns(Set.WorkEnd + Work);
	nri::Buffer& Words = *GrassRunBuffers[Slot];

	if (GrassRunFrame != Frame)
	{
		GrassRunFrame = Frame;
		std::memcpy(Api.MapBuffer(Words, 0, u64(Field.KeyCount) * sizeof(u32)), Field.KeyBins, Field.KeyCount * sizeof(u32));
		Api.UnmapBuffer(Words);
	}

	std::memcpy(Api.MapBuffer(Words, u64(Set.WorkEnd) * sizeof(u32), u64(Work) * sizeof(u32)), GrassWork.data(), Work * sizeof(u32));
	Api.UnmapBuffer(Words);

	const Fvector2& Corner = Field.Tables->Corner;
	Block.groups = { Set.WorkEnd, Work, 0, 0 };
	Block.expand = { Set.RegionEnd, Places, Set.CounterEnd, Field.Candidates };
	Block.field = { std::bit_cast<u32>(Corner.x), std::bit_cast<u32>(Corner.y), Field.Tables->CellsWide, Field.KeyCount };
	// The frame's first view that grows blades clears the counters
	const bool IsFrameFirst = Set.CounterEnd == 0;
	Set.RegionEnd += Places;
	Set.WorkEnd += Work;
	++Set.CounterEnd;
	Total = Places;

	const nri::UpdateDescriptorRangeDesc Expand = { Set.ExpandSets[Slot], 2, 0, &GrassRunViews[Slot], 1 };
	Api.UpdateDescriptorRanges(&Expand, 1);

	Block.view_projection = Cmd.Constants.Read<CBView>().m_VP;
	Block.counts = { Total, BinCount, Planes, Set.Capacity * GrassEntries };
	// Every view thins by the main view's eye, so a shadow belongs to a blade that is drawn
	Block.thin.set(RFrame.vCameraPosition.x, RFrame.vCameraPosition.y, RFrame.vCameraPosition.z, GrassThinStart());
	// A shadow map reads a blade at a coarse mip, where a high reference leaves texels at the threshold that flip as it sways
	Block.lod.set(GrassFarStart(), (Draw.IsForward ? ps_r2_def_aref_quality : std::min(ps_r2_def_aref_quality, 115.0f)) / 255.0f, 0.0f, 0.0f);
	Block.reach.set(Reach, 1.0f / std::max(Reach * 0.15f, 1.0f), ps_r_grass_quality == 0 ? 1.0f : 0.0f, 0.0f);

	const nri::Format Typed = nri::nriConvertDXGIFormatToNRI(Format);

	// A thread group 64 instances; in rows, past the limit of a dispatch's width. The expand's groups, a work item each,
	// are as many as the cull's or more
	const u32 GroupCount = (Total + 63) / 64;
	const u32 Across = std::clamp(Work, 1u, 4096u);
	Block.groups.z = Across;
	const nri::DispatchDesc Groups = { Across, (GroupCount + Across - 1) / Across, 1 };

	nri::SetRootDescriptorDesc Root = {};
	Root.descriptor = GrassBlock;
	Root.offset = StreamApi.StreamConstantData(*Streamer, &Block, sizeof(Block));
	nri::SetRootDescriptorDesc Main = {};
	Main.rootDescriptorIndex = 1;
	Main.descriptor = ViewBlock;

	if (IsHidden)
	{
		// The pyramid is this frame's: tested with the view the frame before built it with, blades fell where that camera
		// saw them and patches went out while the camera turned or moved
		Hlsl::SceneView Seen = ForwardView;
		Fmatrix Built;
		HizBuilt(Built, Seen.hiz, Seen.hiz_depth, Seen.hiz_size);
		Seen.view = Built;
		Main.offset = StreamApi.StreamConstantData(*Streamer, &Seen, sizeof(Seen));
	}

	// One pass: the instances are culled into entries of a visible list, one per cluster, and one draw takes them
	nri::CommandBuffer& Commands = *BeginNriCommands(nullptr, 0, nullptr, 0, Draw.IsForward ? nullptr : Draw.Target);
	nri::SetDescriptorSetDesc SetDesc = {};

	// The view's work items grow blades into its region of the instances, then the cull takes them
	if (IsFrameFirst)
	{
		Move(Commands, Set.Counters, nri::AccessBits::COPY_DESTINATION, nri::StageBits::COPY);
		Api.CmdZeroBuffer(Commands, *Set.Counters.Buffer, 0, GrassCounters * sizeof(u32));
	}

	for (Tracked* Written : { &Set.Items, &Set.Places, &Set.Counters })
	{
		Move(Commands, *Written, nri::AccessBits::SHADER_RESOURCE_STORAGE, nri::StageBits::COMPUTE_SHADER);
	}

	Api.CmdSetDescriptorPool(Commands, *GrassPool);
	Api.CmdSetPipelineLayout(Commands, nri::BindPoint::COMPUTE, *GrassExpandLayout);
	Api.CmdSetPipeline(Commands, *GrassExpandPipeline);
	Api.CmdSetRootDescriptor(Commands, Root);

	if (IsHidden)
	{
		const nri::UpdateDescriptorRangeDesc Pyramid = { Set.ExpandSets[Slot], 3, 0, &HizRead, 1 };
		Api.UpdateDescriptorRanges(&Pyramid, 1);
		Api.CmdSetRootDescriptor(Commands, Main);
	}

	SetDesc.descriptorSet = Set.ExpandSets[Slot];
	Api.CmdSetDescriptorSet(Commands, SetDesc);
	Api.CmdDispatch(Commands, { Across, (Work + Across - 1) / Across, 1 });

	for (Tracked* Written : { &Set.Items, &Set.Places, &Set.Counters })
	{
		Move(Commands, *Written, nri::AccessBits::SHADER_RESOURCE, nri::StageBits::ALL);
	}

	Move(Commands, Set.Args, nri::AccessBits::COPY_DESTINATION, nri::StageBits::COPY);
	// The tiles this frame counts into; both halves when the other is not the frame before's
	const bool IsBudget = Block.budget.x != 0.0f;
	const bool IsTileKept = Set.TileFrame + 1 == Frame || Set.TileFrame == Frame;
	const u64 TileFirst = GrassDrawBytes + (IsTileKept ? (Frame & 1) * GrassTileBytes : 0);
	Api.CmdZeroBuffer(Commands, *Set.Args.Buffer, 0, GrassDrawBytes);

	if (IsBudget)
	{
		Set.TileFrame = Frame;
		Api.CmdZeroBuffer(Commands, *Set.Args.Buffer, TileFirst, IsTileKept ? GrassTileBytes : GrassTileBytes * 2);
	}

	Move(Commands, Set.Args, nri::AccessBits::SHADER_RESOURCE_STORAGE, nri::StageBits::COMPUTE_SHADER);
	Move(Commands, Set.Visible, nri::AccessBits::SHADER_RESOURCE_STORAGE, nri::StageBits::COMPUTE_SHADER);

	Api.CmdSetDescriptorPool(Commands, *GrassPool);
	Api.CmdSetPipelineLayout(Commands, nri::BindPoint::COMPUTE, *GrassLayout);
	Api.CmdSetPipeline(Commands, *GrassCullPipeline);
	Api.CmdSetRootDescriptor(Commands, Root);

	if (IsHidden)
	{
		const nri::UpdateDescriptorRangeDesc Pyramid = { Set.Sets[Slot], 2, 0, &HizRead, 1 };
		Api.UpdateDescriptorRanges(&Pyramid, 1);
		Api.CmdSetRootDescriptor(Commands, Main);
	}

	SetDesc.descriptorSet = Set.Sets[Slot];
	Api.CmdSetDescriptorSet(Commands, SetDesc);

	// The forward list is dense, for an id to name a blade by its place: the blades are culled and counted, the draws
	// given their places, and the blades the cull marked written
	for (u32 Pass = Draw.IsForward ? 1 : 3; Pass <= 3; ++Pass)
	{
		if (Draw.IsForward)
		{
			Hlsl::SceneGrassView Step = Block;
			Step.limits.z = Pass;
			nri::SetRootDescriptorDesc Each = Root;
			Each.offset = StreamApi.StreamConstantData(*Streamer, &Step, sizeof(Step));
			Api.CmdSetRootDescriptor(Commands, Each);
		}

		Api.CmdDispatch(Commands, Pass == 2 ? nri::DispatchDesc{ 1, 1, 1 } : Groups);

		if (Pass < 3)
		{
			Move(Commands, Set.Args, nri::AccessBits::SHADER_RESOURCE_STORAGE, nri::StageBits::COMPUTE_SHADER);
			Move(Commands, Set.Visible, nri::AccessBits::SHADER_RESOURCE_STORAGE, nri::StageBits::COMPUTE_SHADER);
		}
	}

	Move(Commands, Set.Args, nri::AccessBits::ARGUMENT_BUFFER, nri::StageBits::INDIRECT);
	Move(Commands, Set.Visible, nri::AccessBits::SHADER_RESOURCE, nri::StageBits::VERTEX_SHADER);

	// The forward frame draws the entries itself, with its own shaders
	if (Draw.IsForward)
	{
		GrassForwardBlock = Block;
		GrassForwardFrame = Frame;
		EndNriCommands(&Commands);
		return true;
	}

	Api.CmdSetDescriptorPool(Commands, *GrassDrawPool);
	Api.CmdSetPipelineLayout(Commands, nri::BindPoint::GRAPHICS, *DrawLayout);
	Api.CmdSetPipeline(Commands, *FindGrassPipeline(Typed, Draw.IsSpot));
	// The grass block is all the draw reads: it stands in both places
	Api.CmdSetRootDescriptor(Commands, Root);
	Root.rootDescriptorIndex = 1;
	Api.CmdSetRootDescriptor(Commands, Root);

	u32 WholeWidth = Surface->GetWidth();
	u32 WholeHeight = Surface->GetHeight();
	ViewSize(WholeWidth, WholeHeight);
	const RHIViewport Whole = { 0.0f, 0.0f, float(WholeWidth), float(WholeHeight), 0.0f, 1.0f };
	const RHIViewport& Drawn = Draw.Area ? *Draw.Area : Whole;
	const nri::Viewport Viewport = { Drawn.TopLeftX, Drawn.TopLeftY, Drawn.Width, Drawn.Height, Drawn.MinDepth, Drawn.MaxDepth };
	const nri::Rect Scissor = { s16(Drawn.TopLeftX), s16(Drawn.TopLeftY), nri::Dim_t(Drawn.Width), nri::Dim_t(Drawn.Height) };
	Api.CmdSetViewports(Commands, &Viewport, 1);
	Api.CmdSetScissors(Commands, &Scissor, 1);

	nri::RenderingDesc Rendering = {};
	Rendering.depth.descriptor = SliceView(*Draw.Target, Draw.Slice);
	Rendering.depth.loadOp = nri::LoadOp::LOAD;
	Rendering.depth.storeOp = nri::StoreOp::STORE;
	Api.CmdBeginRendering(Commands, Rendering);

	SetDesc.descriptorSet = Set.DrawSet;
	Api.CmdSetDescriptorSet(Commands, SetDesc);
	Api.CmdDrawIndirect(Commands, *Set.Args.Buffer, 0, 1, sizeof(nri::DrawDesc), nullptr, 0);
	Api.CmdEndRendering(Commands);
	EndNriCommands(&Commands);

	return true;
}
