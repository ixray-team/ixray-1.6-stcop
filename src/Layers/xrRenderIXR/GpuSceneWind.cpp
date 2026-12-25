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
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/Nature/NatureWind.h"
#include "GpuSceneInternal.h"
#include "DetailManager.h"

namespace GpuSceneInternal
{
nri::Descriptor* WindReads[4] = {};

namespace
{
constexpr nri::AccessLayoutStage WindWrite = { nri::AccessBits::SHADER_RESOURCE_STORAGE, nri::Layout::SHADER_RESOURCE_STORAGE, nri::StageBits::COMPUTE_SHADER | nri::StageBits::CLEAR_STORAGE };
constexpr nri::AccessLayoutStage WindRead = { nri::AccessBits::SHADER_RESOURCE, nri::Layout::SHADER_RESOURCE, nri::StageBits::ALL };
constexpr nri::AccessLayoutStage PaintWrite = { nri::AccessBits::COPY_DESTINATION, nri::Layout::COPY_DESTINATION, nri::StageBits::COPY };
// Where a texture holds nothing yet: every blade past its edge takes the far wind
constexpr float FarOrigin = -1e7f;
// The boxes and the sources a compose takes: four rows a box, two a source (g_items of scene_grass_wind)
constexpr u32 WindBoxCount = 16;
constexpr u32 WindSourceCount = 32;
constexpr u32 WindRows = WindBoxCount * 4 + WindSourceCount * 2;
// The gust layers of scene_grass_wind: noise of Side metres carried downwind at Pace of the wind's speed, turned off the
// wind by Turn give or take Wander radians over Period seconds, pushing along that heading by up to Strength of the
// wind's speed. Their noise repeats every GustPeriod of its cells, so each carried offset is kept within one
constexpr struct GustLayer
{
	float Side, Turn, Wander, Period, Pace, Strength;
} GustLayers[3] = { { 80.0f, 0.0f, 0.3f, 71.0f, 0.45f, 0.5f }, { 28.0f, 0.45f, 0.35f, 43.0f, 0.7f, 0.35f }, { 12.0f, -0.6f, 0.4f, 29.0f, 0.9f, 0.2f } };
constexpr float GustPeriod = 256.0f;
// What the trees' channel of the wind lags behind it by, seconds
constexpr float TreeLag = 0.6f;

nri::Texture* WindTextures[2] = {};
nri::Descriptor* WindWrites[2] = {};
nri::AccessLayoutStage WindStates[2] = {};
nri::PipelineLayout* WindLayout = nullptr;
nri::Pipeline* WindPipeline = nullptr;
nri::DescriptorPool* WindPool = nullptr;
nri::DescriptorSet* WindSets[2] = {}; // a texture written each, with the maps and the items
nri::Descriptor* WindBlock = nullptr;
Tracked WindItems;
nri::Descriptor* WindItemsView = nullptr;
ref_cs WindShader;
ref_cs WindViewShader;
u32 WindBuilt = 0; // the flow the sets hold (GrassWind::Built)
bool IsWindCleared = false;
u32 WindFrame = u32(-1);
u32 WindNow = 0; // the texture of the last frame composed
Fvector2 WindOrigins[2];
Fvector2 GustOffsets[3] = {};
Fvector2 WindWeather = {};
float WindStorm = 0.0f;
bool IsWindRead = false; // the readers load the textures: not at the lowest shading quality, the minimal preset's
nri::Descriptor* WindFlow = nullptr; // of the frame WindFrame
Fvector4 WindGrid = {}; // its corner, its cells across and down
xr_vector<std::pair<float, u32>> WindNear;
xr_vector<u32> PaintedTexels;
// What the trees read: the wind as the frame first looked at it, so every pass of the frame takes the same and no
// compose of the frame writes the texture it names. Culls may look from the task pool
xrCriticalSection ShownGuard;
u32 ShownFrame = u32(-1);
Hlsl::float4 Shown[3] = {};

void MoveWind(nri::CommandBuffer& Commands, u32 First, u32 Count, const nri::AccessLayoutStage& After)
{
	nri::TextureBarrierDesc Barriers[2] = {};

	for (u32 Index = 0; Index < Count; ++Index)
	{
		nri::TextureBarrierDesc& Barrier = Barriers[Index];
		Barrier.texture = WindTextures[First + Index];
		Barrier.before = WindStates[First + Index];
		Barrier.after = After;
		Barrier.mipNum = nri::REMAINING;
		Barrier.layerNum = nri::REMAINING;
		WindStates[First + Index] = After;
	}

	nri::BarrierDesc Desc = {};
	Desc.textures = Barriers;
	Desc.textureNum = Count;
	Api.CmdBarrier(Commands, Desc);
}

// The frame's first look at the wind: what its trees read, and a new level's maps bound wherever the wind is read
void ShowWind(GrassWind* Wind, u32 Frame)
{
	xrCriticalSectionGuard Guard(ShownGuard);

	if (ShownFrame == Frame || !WindLayout)
	{
		return;
	}

	ShownFrame = Frame;
	const u32 Built = Wind && Wind->View ? Wind->Built : 0;

	// Once a flow, before any command list of the frame reads them: no frame before read them, the readers knew no flow
	if (Built != WindBuilt)
	{
		WindBuilt = Built;
		WindReads[2] = Built ? Wind->View : WindReads[0];
		WindReads[3] = Built ? Wind->PaintedView : WindReads[0];
		nri::UpdateDescriptorRangeDesc Updates[5 + 2 * GpuScene::OwnViewCount];
		u32 Count = 0;
		const auto Add = [&](nri::DescriptorSet* Set, u32 Range, u32 Offset)
		{
			if (Set)
			{
				Updates[Count++] = { Set, Range, Offset, &WindReads[2], 2 };
			}
		};

		Add(WindSets[0], 0, 0);
		Add(WindSets[1], 0, 0);
		Add(DrawSet, 4, 2);
		Add(AlphaSet, 4, 2);
		Add(Grass.DrawSet, 4, 2);

		for (const OwnView& Own : OwnViews)
		{
			Add(Own.DrawSet, 4, 2);
			Add(Own.AlphaSet, 4, 2);
		}

		Api.UpdateDescriptorRanges(Updates, Count);
	}

	Shown[0].set(WindOrigins[0].x, WindOrigins[0].y, WindOrigins[1].x, WindOrigins[1].y);
	Shown[1].set(WindWeather.x, WindWeather.y, float(WindNow), IsWindRead ? 1.0f : 0.0f);
	Shown[2].set(WindGrid);
}

// The cells painted since the last compose into the painted map, at the frame's first grass as the tables' edits are
void PaintWind(nri::CommandBuffer& Commands, const GrassWind& Wind)
{
	Irect Rect;

	if (!Wind.Painted || !Nature::LevelWind().TakeDirtyFlow(Rect) || u32(Rect.x1) >= Wind.CellsWide || u32(Rect.y1) >= Wind.CellsDeep)
	{
		return;
	}

	const u32 X = u32(Rect.x1), Z = u32(Rect.y1);
	const u32 Wide = std::min(u32(Rect.x2), Wind.CellsWide) - X, Deep = std::min(u32(Rect.y2), Wind.CellsDeep) - Z;
	PaintedTexels.resize(size_t(Wide) * Deep);
	GrassWind::PaintTexels(X, Z, Wide, Deep, PaintedTexels.data());

	nri::TextureBarrierDesc Barrier = {};
	Barrier.texture = Wind.Painted;
	Barrier.before = WindRead;
	Barrier.after = PaintWrite;
	Barrier.mipNum = nri::REMAINING;
	Barrier.layerNum = nri::REMAINING;
	nri::BarrierDesc Barriers = {};
	Barriers.textures = &Barrier;
	Barriers.textureNum = 1;
	Api.CmdBarrier(Commands, Barriers);

	nri::StreamTextureDataDesc Data = {};
	Data.data = PaintedTexels.data();
	Data.dataRowPitch = Wide * 4;
	Data.dataSlicePitch = Wide * Deep * 4;
	Data.copyBatch = StreamApi.BeginStreamerCopyBatch(*Streamer);
	Data.dstTexture = Wind.Painted;
	Data.dstRegion = { nri::Dim_t(X), nri::Dim_t(Z), 0, nri::Dim_t(Wide), nri::Dim_t(Deep), 1, 0, 0, nri::PlaneBits::ALL };
	StreamApi.StreamTextureData(*Streamer, Data);
	StreamApi.CmdCopyStreamedData(Commands, *Streamer, Data.copyBatch);
	std::swap(Barrier.before, Barrier.after);
	Api.CmdBarrier(Commands, Barriers);
}

// The boxes and the sources the window around Middle takes into Rows, as g_items of scene_grass_wind holds them: the
// non-global boxes nearest the eye whose footprints reach the window, in the level's order, then the nearest sources.
// returns the boxes
u32 GatherWind(const Fvector2& Middle, float Half, Hlsl::float4* Rows, u32& Sources)
{
	Nature::Wind& Air = Nature::LevelWind();
	const Fvector& Eye = RFrame.vCameraPosition;
	WindNear.clear();

	for (u32 Index = 0; Index < Air.Boxes.size(); ++Index)
	{
		const Nature::WindBox& Box = Air.Boxes[Index];
		const float Across = std::max(std::abs(Box.Position.x - Middle.x) - Half, 0.0f), Down = std::max(std::abs(Box.Position.z - Middle.y) - Half, 0.0f);

		if (Across * Across + Down * Down < Box.Size.square_magnitude() * 0.25f)
		{
			WindNear.emplace_back(_sqr(Box.Position.x - Eye.x) + _sqr(Box.Position.z - Eye.z), Index);
		}
	}

	const u32 Boxes = std::min(u32(WindNear.size()), WindBoxCount);
	std::partial_sort(WindNear.begin(), WindNear.begin() + Boxes, WindNear.end());
	std::sort(WindNear.begin(), WindNear.begin() + Boxes, [](const auto& Left, const auto& Right) { return Left.second < Right.second; });

	for (u32 Item = 0; Item < Boxes; ++Item)
	{
		const Nature::WindBox& Box = Air.Boxes[WindNear[Item].second];
		Fmatrix Turn;
		Turn.setHPB(Box.Rotation.x, Box.Rotation.y, Box.Rotation.z);
		const Fvector& Side = Turn.i;
		const Fvector& Ahead = Turn.k;
		const float HalfX = std::max(Box.Size.x * 0.5f, 0.05f), HalfZ = std::max(Box.Size.z * 0.5f, 0.05f), Flat = std::max(std::hypot(Ahead.x, Ahead.z), 1e-4f);
		Hlsl::float4* Row = Rows + Item * 4;
		Row[0].set(Side.x / HalfX, Side.z / HalfX, -(Side.x * Box.Position.x + Side.z * Box.Position.z) / HalfX, 0.0f);
		Row[1].set(Ahead.x / HalfZ, Ahead.z / HalfZ, -(Ahead.x * Box.Position.x + Ahead.z * Box.Position.z) / HalfZ, 0.0f);
		Row[2].set(Ahead.x / Flat, Ahead.z / Flat, Box.Speed, Box.Turn);
		Row[3].set(Box.IsMetres ? 1.0f : 0.0f, 1.0f / std::max(Box.EdgeFade, 1e-3f), Box.Gusts, Box.Weight);
	}

	Nature::WindPush Pushes[WindSourceCount];
	Air.Tick(RFrame.fTimeGlobal);
	Sources = Air.Sources(Middle, Half, Pushes, WindSourceCount);

	for (u32 Item = 0; Item < Sources; ++Item)
	{
		Hlsl::float4* Row = Rows + Boxes * 4 + Item * 2;
		Row[0].set(Pushes[Item].Position.x, Pushes[Item].Position.y, Pushes[Item].Radius, Pushes[Item].Strength);
		Row[1].set(float(Pushes[Item].Kind), Pushes[Item].Phase, 0.0f, 0.0f);
	}

	return Boxes;
}

} // namespace

void MakeWind()
{
	if (WindLayout)
	{
		return;
	}

	nri::Device& Gpu = *GRHI->Nri->Device;
	const nri::StageBits Compute = nri::StageBits::COMPUTE_SHADER;
	const nri::DescriptorRangeDesc Ranges[3] = { { 0, 3, nri::DescriptorType::TEXTURE, Compute, nri::DescriptorRangeBits::PARTIALLY_BOUND }, { 0, 1, nri::DescriptorType::STORAGE_TEXTURE, Compute },
		{ 3, 1, nri::DescriptorType::STRUCTURED_BUFFER, Compute } };
	WindLayout = CreateLayout(Compute, Ranges, 3);
	WindShader = DEV->_CreateCS("common\\scene_grass_wind");
	nri::ComputePipelineDesc Desc = {};
	Desc.pipelineLayout = WindLayout;
	Desc.shader = ShaderCode(WindShader->sh, Compute);
	Api.CreateComputePipeline(Gpu, Desc, WindPipeline);

	nri::BufferViewDesc Block = {};
	Block.buffer = StreamApi.GetStreamerConstantBuffer(*Streamer);
	Block.type = nri::BufferView::CONSTANT_BUFFER;
	Block.size = 256;
	Api.CreateBufferView(Block, WindBlock);

	WindItems = {};
	WindItems.Buffer = CreateBuffer(WindRows * sizeof(Hlsl::float4), sizeof(Hlsl::float4), nri::BufferUsageBits::SHADER_RESOURCE, "Grass wind items");
	nri::BufferViewDesc Items = {};
	Items.buffer = WindItems.Buffer;
	Items.type = nri::BufferView::STRUCTURED_BUFFER;
	Items.structureStride = sizeof(Hlsl::float4);
	Api.CreateBufferView(Items, WindItemsView);

	nri::DescriptorPoolDesc PoolDesc = {};
	PoolDesc.descriptorSetMaxNum = 2;
	PoolDesc.textureMaxNum = 6;
	PoolDesc.storageTextureMaxNum = 2;
	PoolDesc.structuredBufferMaxNum = 2;
	Api.CreateDescriptorPool(Gpu, PoolDesc, WindPool);
	Api.AllocateDescriptorSets(*WindPool, *WindLayout, 0, WindSets, 2, 0);

	nri::TextureDesc Texture = {};
	Texture.type = nri::TextureType::TEXTURE_2D;
	Texture.usage = nri::TextureUsageBits::SHADER_RESOURCE | nri::TextureUsageBits::SHADER_RESOURCE_STORAGE;
	Texture.format = nri::Format::RGBA16_SFLOAT;
	Texture.width = nri::Dim_t(SCENE_GRASS_WIND);
	Texture.height = nri::Dim_t(SCENE_GRASS_WIND);
	Texture.depth = 1;
	Texture.mipNum = 1;
	Texture.layerNum = 1;
	Texture.sampleNum = 1;

	for (u32 Index = 0; Index < 2; ++Index)
	{
		Require(Api.CreateCommittedTexture(Gpu, nri::MemoryLocation::DEVICE, 0.0f, Texture, WindTextures[Index]), "The graphics device could not create the grass wind.");
		Api.SetDebugName(WindTextures[Index], "Grass wind");
		nri::TextureViewDesc View = {};
		View.texture = WindTextures[Index];
		View.type = nri::TextureView::TEXTURE;
		View.mipNum = 1;
		View.layerNum = 1;
		Api.CreateTextureView(View, WindReads[Index]);
		View.type = nri::TextureView::STORAGE_TEXTURE;
		Api.CreateTextureView(View, WindWrites[Index]);
		WindStates[Index] = {};
		WindOrigins[Index].set(FarOrigin, FarOrigin);
	}

	// The maps' places hold a window texture until a level's flow is shown: nothing reads them before. A compose reads
	// the texture it does not write, the frame before's
	WindReads[2] = WindReads[3] = WindReads[0];

	for (u32 Index = 0; Index < 2; ++Index)
	{
		const nri::UpdateDescriptorRangeDesc Updates[4] = { { WindSets[Index], 0, 0, &WindReads[2], 2 }, { WindSets[Index], 0, 2, &WindReads[Index ^ 1], 1 }, { WindSets[Index], 1, 0, &WindWrites[Index], 1 },
			{ WindSets[Index], 2, 0, &WindItemsView, 1 } };
		Api.UpdateDescriptorRanges(Updates, 4);
	}

	std::fill(std::begin(GustOffsets), std::end(GustOffsets), Fvector2());

	WindBuilt = 0;
	IsWindCleared = false;
	IsWindRead = false;
	WindFrame = u32(-1);
	ShownFrame = u32(-1);
	std::fill(std::begin(Shown), std::end(Shown), Hlsl::float4());
}

void ReleaseWind()
{
	if (!WindLayout)
	{
		return;
	}

	for (u32 Index = 0; Index < 2; ++Index)
	{
		Api.DestroyDescriptor(WindReads[Index]);
		Api.DestroyDescriptor(WindWrites[Index]);
		Api.DestroyTexture(WindTextures[Index]);
	}

	std::fill(std::begin(WindReads), std::end(WindReads), nullptr);
	Api.DestroyDescriptor(WindItemsView);
	Api.DestroyBuffer(WindItems.Buffer);
	WindItems = {};
	Api.DestroyDescriptor(WindBlock);
	Api.DestroyDescriptorPool(WindPool);
	Api.DestroyPipeline(WindPipeline);
	Api.DestroyPipelineLayout(WindLayout);
	WindLayout = nullptr;
	WindShader = nullptr;
	WindViewShader = nullptr;
	WindFlow = nullptr;
}

void ComposeWind(GrassWind* Wind, u32 Frame)
{
	if (WindFrame == Frame || !WindLayout)
	{
		return;
	}

	ShowWind(Wind, Frame);
	WindFrame = Frame;
	WindWeather = Wind ? Wind->Weather : Fvector2();
	WindStorm = Wind ? Wind->Storm : 0.0f;
	WindFlow = Wind ? Wind->View : nullptr;
	IsWindRead = ps_r_shading_quality != 0 && WindFlow;

	if (WindFlow)
	{
		WindGrid.set(Wind->Corner.x, Wind->Corner.y, float(Wind->CellsWide), float(Wind->CellsDeep));
	}

	if (IsWindCleared && !IsWindRead)
	{
		return;
	}

	GPU_EVENT(SceneGrassWind);
	nri::CommandBuffer& Commands = *BeginNriCommands();
	Api.CmdSetDescriptorPool(Commands, *WindPool);
	Api.CmdSetPipelineLayout(Commands, nri::BindPoint::COMPUTE, *WindLayout);
	nri::SetDescriptorSetDesc SetDesc = {};

	// Calm until a frame composes them, at any quality: every set of the readers holds both
	if (!IsWindCleared)
	{
		IsWindCleared = true;
		MoveWind(Commands, 0, 2, WindWrite);

		for (u32 Index = 0; Index < 2; ++Index)
		{
			SetDesc.descriptorSet = WindSets[Index];
			Api.CmdSetDescriptorSet(Commands, SetDesc);
			nri::ClearStorageDesc Clear = {};
			Clear.descriptor = WindWrites[Index];
			Clear.rangeIndex = 1;
			Api.CmdClearStorage(Commands, Clear);
		}

		MoveWind(Commands, 0, 2, WindRead);
	}

	if (IsWindRead)
	{
		PaintWind(Commands, *Wind);
		const Fvector2 Before = WindOrigins[WindNow];
		WindNow ^= 1;
		const float Half = float(SCENE_GRASS_WIND / 2);
		WindOrigins[WindNow].set(std::floor(RFrame.vCameraPosition.x) - Half, std::floor(RFrame.vCameraPosition.z) - Half);
		Hlsl::float4 Rows[WindRows];
		u32 Sources = 0;
		const u32 Boxes = GatherWind({ WindOrigins[WindNow].x + Half, WindOrigins[WindNow].y + Half }, Half, Rows, Sources);

		// None: the pass reads no item and its view holds what it held
		if (Boxes + Sources)
		{
			Move(Commands, WindItems, nri::AccessBits::COPY_DESTINATION, nri::StageBits::COPY);
			const nri::DataSize Chunk = { Rows, u64(Boxes * 4 + Sources * 2) * sizeof(Hlsl::float4) };
			nri::StreamBufferDataDesc Data = {};
			Data.dataChunks = &Chunk;
			Data.dataChunkNum = 1;
			Data.placementAlignment = 16;
			Data.copyBatch = StreamApi.BeginStreamerCopyBatch(*Streamer);
			Data.dstBuffer = WindItems.Buffer;
			StreamApi.StreamBufferData(*Streamer, Data);
			StreamApi.CmdCopyStreamedData(Commands, *Streamer, Data.copyBatch);
			Move(Commands, WindItems, nri::AccessBits::SHADER_RESOURCE, nri::StageBits::COMPUTE_SHADER);
		}

		// GrassWindBlock of scene_grass_wind. A layer's noise is carried by what the wind did each frame, never by the
		// time played times the wind of now
		const float Step = std::clamp(RFrame.fTimeDelta, 0.0f, 0.25f);
		const float Speed = WindWeather.magnitude();
		const Fvector2 Along = Speed > 1e-3f ? Fvector2{ WindWeather.x / Speed, WindWeather.y / Speed } : Fvector2{ 0.0f, 1.0f };
		Hlsl::float4 Block[9];
		Block[0].set(WindOrigins[WindNow].x, WindOrigins[WindNow].y, Wind->Corner.x, Wind->Corner.y);
		Block[1].set(float(Wind->CellsWide), float(Wind->CellsDeep), 1.0f / GrassWind::FlowSide, RFrame.fTimeGlobal);
		Block[2].set(WindWeather.x, WindWeather.y, (1.0f + WindStorm) * Wind->Gusts, 1.0f - std::exp(-Step / TreeLag));
		Block[3].set(float(Boxes), float(Sources), WindOrigins[WindNow].x - Before.x, WindOrigins[WindNow].y - Before.y);

		for (u32 Layer = 0; Layer < 3; ++Layer)
		{
			const GustLayer& Gust = GustLayers[Layer];
			const float Angle = Gust.Turn + Gust.Wander * std::sin(RFrame.fTimeGlobal * PI_MUL_2 / Gust.Period + 1.7f * float(Layer));
			const float Cosine = std::cos(Angle), Sine = std::sin(Angle);
			const float Carried = Speed * Gust.Pace * Step / Gust.Side;
			Fvector2& Offset = GustOffsets[Layer];
			Offset.x -= (Along.x * Cosine - Along.y * Sine) * Carried;
			Offset.y -= (Along.x * Sine + Along.y * Cosine) * Carried;
			Offset.set(Offset.x - GustPeriod * std::floor(Offset.x / GustPeriod), Offset.y - GustPeriod * std::floor(Offset.y / GustPeriod));
			Block[4 + Layer].set(Offset.x, Offset.y, Cosine, Sine);
		}

		Block[7].set(1.0f / GustLayers[0].Side, 1.0f / GustLayers[1].Side, 1.0f / GustLayers[2].Side, 0.0f);
		Block[8].set(GustLayers[0].Strength, GustLayers[1].Strength, GustLayers[2].Strength, 0.0f);

		nri::SetRootDescriptorDesc Root = {};
		Root.descriptor = WindBlock;
		Root.offset = StreamApi.StreamConstantData(*Streamer, &Block, sizeof(Block));

		MoveWind(Commands, WindNow, 1, WindWrite);
		Api.CmdSetPipeline(Commands, *WindPipeline);
		Api.CmdSetRootDescriptor(Commands, Root);
		SetDesc.descriptorSet = WindSets[WindNow];
		Api.CmdSetDescriptorSet(Commands, SetDesc);
		Api.CmdDispatch(Commands, { SCENE_GRASS_WIND / 8, SCENE_GRASS_WIND / 8, 1 });

		MoveWind(Commands, WindNow, 1, WindRead);
	}

	EndNriCommands(&Commands);
}

void WindFields(Hlsl::float4& Origin, Hlsl::float4& Field, Hlsl::float4& Grid)
{
	Origin.set(WindOrigins[0].x, WindOrigins[0].y, WindOrigins[1].x, WindOrigins[1].y);
	Field.set(WindWeather.x, WindWeather.y, float(WindNow), IsWindRead ? 1.0f : 0.0f);
	Grid.set(WindGrid);
}

void TreeWindFields(Hlsl::float4& Origin, Hlsl::float4& Field, Hlsl::float4& Grid)
{
	CDetailManager* Details = RImplementation.GetDetails();
	ShowWind(Details ? &Details->Wind : nullptr, RFrame.dwFrame);
	xrCriticalSectionGuard Guard(ShownGuard);
	Origin = Shown[0];
	Field = Shown[1];
	Grid = Shown[2];
}
} // namespace GpuSceneInternal

nri::Descriptor* GpuScene::WindMap(Fvector4& Place)
{
	// Of an earlier frame too: a frame that draws no grass composes none, and the wind a moment old is still the place's
	if (!WindLayout || WindFrame == u32(-1) || !IsWindRead)
	{
		return nullptr;
	}

	Place.set(WindOrigins[WindNow].x, WindOrigins[WindNow].y, WindWeather.x, WindWeather.y);
	return WindReads[WindNow];
}

void GpuScene::DrawWind(GfxCmdList& Cmd, IRHISurface* Depth, IRHISurface* Colour)
{
	if (!WindLayout || WindFrame != RFrame.dwFrame)
	{
		return;
	}

	if (!WindViewShader)
	{
		ShaderExternalMap Defines;
		Defines["WIND_VIEW"] = "1";
		WindViewShader = DEV->_CreateCS("common\\scene_grass_wind", Defines);
	}

	// The origin of this frame's texture, the flow's grid, the global wind; w: whether the readers load the textures
	const Fvector4 View[3] = { { WindOrigins[WindNow].x, WindOrigins[WindNow].y, WindGrid.x, WindGrid.y }, { WindGrid.z, WindGrid.w, 1.0f / GrassWind::FlowSide, IsWindRead ? 1.0f : 0.0f },
		{ WindWeather.x, WindWeather.y, 0.0f, 0.0f } };
	NriPass& Passes = RImplementation.NriPasses;
	NriBinding Reads[4] = { { 0, Depth }, { 1, nullptr, 0, WindReads[WindNow] }, { 3, nullptr, 0, Passes.StreamRecords(View, sizeof(View), sizeof(Fvector4)) }, { 2, nullptr, 0, WindFlow } };
	const NriBinding Written = { 0, Colour };
	u32 Width = Colour->GetWidth();
	u32 Height = Colour->GetHeight();
	ViewSize(Width, Height);
	Passes.Dispatch(Cmd, WindViewShader._get(), Reads, WindFlow ? 4 : 3, &Written, 1, (Width + 7) / 8, (Height + 7) / 8, 1);
}
