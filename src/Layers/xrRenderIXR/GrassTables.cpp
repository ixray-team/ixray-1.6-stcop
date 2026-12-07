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
#include "GrassTables.h"
#include "DetailModel.h"
#include "DetailFormat.h"
#include "GpuSceneInternal.h"
#include "../../xrEngine/Nature/NatureField.h"
#include "../../xrEngine/GameMtlLib.h"
#include "../../xrCore/Collision/cl_intersect.h"

namespace
{
constexpr u32 SlotSide = GRASS_CELL_SIDE / 2;
constexpr u32 TileTexels = GRASS_TILE_SIDE * GRASS_TILE_SIDE;
constexpr float TexelSize = float(GRASS_CELL_SIDE) / float(GRASS_TILE_SIDE);
constexpr u32 BlockWords = Nature::BlockSide * Nature::BlockSide / 4;
// Room past a level's own for the edits: about 1 MB of blocks and 2.2 MB of tiles with their sums
constexpr u32 SpareBlocks = 16384;
constexpr u32 SpareTiles = 2048;
// Farther off a slot's box the surface is mostly another structure than the ground the grass was set on
constexpr float GroundSlack = 2.0f;
static_assert(GRASS_FULL_DENSITY == Nature::FullDensity && Nature::BlockSide == GRASS_CELL_SIDE);

u32 TableStamp = 0;
xrCriticalSection PatchLock;

struct BlockEntry
{
	u32 Cell;
	u32 Kind;
	const Nature::Block* Source;
};

bool IsGrown(const Nature::Block& Block)
{
	return std::any_of(std::begin(Block.Density), std::end(Block.Density), [](u8 Value) { return Value != 0; });
}

void LightCell(const Nature::Field& Field, u32 CellsWide, u32 Index, Hlsl::GrassCell& Cell)
{
	for (u32 Slot = 0; Slot < SlotSide * SlotSide; ++Slot)
	{
		const u32 SlotX = Index % CellsWide * SlotSide + Slot % SlotSide, SlotZ = Index / CellsWide * SlotSide + Slot / SlotSide;
		const Nature::Ground Under = SlotX < Field.SlotsWide() && SlotZ < Field.SlotsDeep() ? Field.GroundOf(SlotX, SlotZ) : Nature::Ground();
		Cell.light[Slot / 4] |= u32(Under.Light) << (Slot % 4 * 8);
	}
}

// Into BlockWords words that are zero
void SumTexels(const BlockEntry* Blocks, u32 Count, u32* Sums)
{
	for (u32 Texel = 0; Texel < BlockWords * 4; ++Texel)
	{
		u32 Total = 0;
		for (u32 Block = 0; Block < Count; ++Block)
		{
			Total += Blocks[Block].Source->Density[Texel];
		}

		Sums[Texel / 4] |= std::min(Total, 255u) << (Texel % 4 * 8);
	}
}

void SendWords(nri::StreamerCopyBatch Batch, nri::Buffer* Buffer, u64 Offset, const void* Data, u64 Bytes)
{
	const nri::DataSize Chunk = { Data, Bytes };
	nri::StreamBufferDataDesc Desc = {};
	Desc.dataChunks = &Chunk;
	Desc.dataChunkNum = 1;
	Desc.placementAlignment = 16;
	Desc.copyBatch = Batch;
	Desc.dstBuffer = Buffer;
	Desc.dstOffset = Offset;
	StreamApi.StreamBufferData(*Streamer, Desc);
}

// The box of the old slot a texel of the field lies in, as the old grass unpacked it; false for a slot without ground
bool SlotBox(const Nature::Field& Field, s32 TexelX, s32 TexelZ, Fbox& Box)
{
	float Bottom, Tall;
	Field.Place(TexelX & ~1, TexelZ & ~1, Box.min.x, Box.min.z);

	if (!Field.HasGround(TexelX, TexelZ) || !Field.Height(Box.min.x, Box.min.z, Bottom, Tall))
	{
		return false;
	}

	Box.min.y = Bottom;
	Box.max.set(Box.min.x + DETAIL_SLOT_SIZE, Bottom + Tall, Box.min.z + DETAIL_SLOT_SIZE);
	return true;
}

// The ground under a tile's texels found as the old grass found a blade's: the first solid triangle of the slot's box
// under the texel, none where a triangle of an indoor sector comes before it. A texel whose box holds no ground (a box
// the level's builder or an old paint left off the collision) takes the solid surface nearest to the box, at most
// GroundSlack above or under it, unless that surface is indoor
void BakeTile(const Nature::Field& Field, CDB::MODEL* Model, const xr_vector<CDB::TRI>& Tris, u32 CellX, u32 CellZ, Hlsl::GrassCell& Cell, u32* Texels)
{
	const Fvector Down = { 0.0f, -1.0f, 0.0f };
	float Heights[TileTexels];
	Fvector Normals[TileTexels];
	float Low = flt_max, High = -flt_max;
	CDB::COLLIDER Collider;
	Collider.box_options(CDB::OPT_FULL_TEST);
	std::fill(std::begin(Heights), std::end(Heights), -flt_max);

	const auto IsIndoor = [](const CDB::TRI& Tri) { return RImplementation.pOutdoorSector && Tri.sector < RImplementation.Sectors.size() && RImplementation.Sectors[Tri.sector] != RImplementation.pOutdoorSector; };
	const auto IsSolid = [](const CDB::TRI& Tri) { return !GMLib.GetMaterialByIdx(Tri.material)->Flags.test(SGameMtl::flPassable); };

	for (u32 Slot = 0; Slot < SlotSide * SlotSide; ++Slot)
	{
		Fbox Box;
		if (!SlotBox(Field, s32(CellX * GRASS_CELL_SIDE + Slot % SlotSide * 2), s32(CellZ * GRASS_CELL_SIDE + Slot / SlotSide * 2), Box))
		{
			continue;
		}

		const Fvector Corner = Box.min;
		const float Roof = Box.max.y;
		const auto TexelOf = [Slot](u32 Part) { return (Slot / SlotSide * 4 + Part / 4) * GRASS_TILE_SIDE + Slot % SlotSide * 4 + Part % 4; };
		const auto PointOf = [&Corner](u32 Part, float Top) { return Fvector{ Corner.x + (float(Part % 4) + 0.5f) * TexelSize, Top, Corner.z + (float(Part / 4) + 0.5f) * TexelSize }; };
		u32 Missed = 0;
		Box.grow(EPS_L);
		Collider.box_query(Model, Box);

		for (u32 Part = 0; Part < 16; ++Part)
		{
			const u32 Texel = TexelOf(Part);
			const Fvector Point = PointOf(Part, Box.max.y);
			float Y = Box.min.y - 5.0f;

			for (CDB::RESULT& Hit : Collider.r_vec())
			{
				const CDB::TRI& Tri = Tris[Hit.id];
				float U, V, Range;

				if (!IsSolid(Tri))
				{
					continue;
				}

				if (IsIndoor(Tri))
				{
					Y = -flt_max;
					break;
				}

				if (CDB::TestRayTri(Point, Down, Hit.verts, U, V, Range, true))
				{
					Y = Range >= 0.0f ? std::max(Y, Point.y - Range) : Y;
					Normals[Texel].mknormal(Hit.verts[0], Hit.verts[1], Hit.verts[2]);
					break;
				}
			}

			if (Y >= Box.min.y)
			{
				Heights[Texel] = Y;
				Low = std::min(Low, Y);
				High = std::max(High, Y);
			}

			Missed |= u32(Y != -flt_max && Y < Box.min.y) << Part;
		}

		if (!Missed)
		{
			continue;
		}

		Box.min.y -= GroundSlack;
		Box.max.y += GroundSlack;
		Collider.box_query(Model, Box);

		for (u32 Part = 0; Part < 16; ++Part)
		{
			if (!(Missed >> Part & 1))
			{
				continue;
			}

			const Fvector Point = PointOf(Part, Box.max.y);
			const CDB::RESULT* Nearest = nullptr;
			float Gap = flt_max, Y = 0.0f;

			for (CDB::RESULT& Hit : Collider.r_vec())
			{
				float U, V, Range;
				if (!IsSolid(Tris[Hit.id]) || !CDB::TestRayTri(Point, Down, Hit.verts, U, V, Range, true) || Range < 0.0f)
				{
					continue;
				}

				const float At = Point.y - Range;
				const float Off = std::max(Corner.y - At, At - Roof);
				if (Off < Gap)
				{
					Nearest = &Hit;
					Gap = Off;
					Y = At;
				}
			}

			if (Nearest && !IsIndoor(Tris[Nearest->id]))
			{
				const u32 Texel = TexelOf(Part);
				Heights[Texel] = Y;
				Normals[Texel].mknormal(Nearest->verts[0], Nearest->verts[1], Nearest->verts[2]);
				Low = std::min(Low, Y);
				High = std::max(High, Y);
			}
		}
	}

	Cell.base = Low <= High ? Low : 0.0f;
	Cell.span = Low <= High ? std::max(High - Low, 0.01f) : 0.01f;

	for (u32 Texel = 0; Texel < TileTexels; ++Texel)
	{
		Texels[Texel] = GRASS_NO_GROUND;
		if (Heights[Texel] == -flt_max)
		{
			continue;
		}

		Fvector& Normal = Normals[Texel];
		Normal.mul(Normal.y < 0.0f ? -1.0f : 1.0f);
		const u32 Height = u32(std::min(iFloor((Heights[Texel] - Cell.base) / Cell.span * 65535.0f + 0.5f), 65534));
		const u32 NormalX = u8(s8(std::clamp(iFloor(Normal.x * 127.0f + 0.5f), -127, 127)));
		const u32 NormalZ = u8(s8(std::clamp(iFloor(Normal.z * 127.0f + 0.5f), -127, 127)));
		Texels[Texel] = Height | NormalX << 16 | NormalZ << 24;
	}
}

} // namespace

void GrassTables::Build(const Nature::Field& Field, const xr_vector<CDetail*>& Models)
{
	Release();
	Built = Edits = ++TableStamp;
	CellsWide = (Field.TexelsWide() + GRASS_CELL_SIDE - 1) / GRASS_CELL_SIDE;
	CellsDeep = (Field.TexelsDeep() + GRASS_CELL_SIDE - 1) / GRASS_CELL_SIDE;
	Field.Place(0, 0, Corner.x, Corner.y);
	xr_vector<BlockEntry> Entries;

	for (u32 Kind = 0; Kind < Field.Kinds().size(); ++Kind)
	{
		const u32 Model = Field.Kinds()[Kind].Model;
		const CDetail* Source = Model < Models.size() ? Models[Model] : nullptr;
		Species.push_back({ Model, Source && Source->m_Flags.is(DO_NO_WAVING) ? GRASS_STILL : 0u, Source ? Source->m_fMinScale * 0.3f : 0.0f, Source ? Source->m_fMaxScale * 0.9f : 0.0f });

		Field.ForBlocks(Kind, [&](u32 BlockX, u32 BlockZ, const Nature::Block& Block)
		{
			if (BlockX < CellsWide && BlockZ < CellsDeep && IsGrown(Block))
			{
				Entries.push_back({ BlockZ * CellsWide + BlockX, Kind, &Block });
			}
		});
	}

	if (Entries.size() >= 1u << 24)
	{
		Msg("! [grass] %u species-blocks: more than the tables can name", u32(Entries.size()));
		return;
	}

	std::sort(Entries.begin(), Entries.end(), [](const BlockEntry& A, const BlockEntry& B) { return A.Cell != B.Cell ? A.Cell < B.Cell : A.Kind < B.Kind; });
	BlockRoom = u32(std::min<size_t>(Entries.size() + SpareBlocks, 1u << 24));
	Cells.assign(size_t(CellsWide) * CellsDeep, { 0, GRASS_NO_TILE, 0.0f, 0.0f, {} });
	// The spare room is sent as zeros: Kinds gets back its used size after
	Kinds.resize(BlockRoom);
	xr_vector<u32> Density(size_t(BlockRoom) * BlockWords);

	for (size_t Index = 0; Index < Entries.size(); ++Index)
	{
		Hlsl::GrassCell& Cell = Cells[Entries[Index].Cell];
		Cell.blocks = Cell.blocks ? Cell.blocks + (1u << 24) : u32(Index) | 1u << 24;
		Kinds[Index] = Entries[Index].Kind;
		std::memcpy(&Density[Index * BlockWords], Entries[Index].Source->Density, sizeof(Nature::Block::Density));
	}

	xr_vector<u32> TileCells;

	for (u32 Index = 0; Index < Cells.size(); ++Index)
	{
		Hlsl::GrassCell& Cell = Cells[Index];
		if (Cell.blocks)
		{
			Cell.tile = u32(TileCells.size());
			TileCells.push_back(Index);
		}

		LightCell(Field, CellsWide, Index, Cell);
	}

	TileEnd = u32(TileCells.size());
	TileRoom = TileEnd + SpareTiles;
	xr_vector<u32> Ground(size_t(TileRoom) * TileTexels);
	xr_vector<u32> Sums(size_t(TileRoom) * BlockWords);
	CTimer Timer;
	Timer.Start();
	CDB::MODEL* Model = g_pGameLevel->ObjectSpace.GetStaticModel();
	const xr_vector<CDB::TRI>& Tris = g_pGameLevel->ObjectSpace.GetStaticTris();

	xr_parallel_for(size_t(0), TileCells.size(), [&](size_t Tile)
	{
		const u32 Index = TileCells[Tile];
		Hlsl::GrassCell& Cell = Cells[Index];
		BakeTile(Field, Model, Tris, Index % CellsWide, Index / CellsWide, Cell, &Ground[Tile * TileTexels]);
		SumTexels(Entries.data() + (Cell.blocks & 0xFFFFFF), Cell.blocks >> 24, &Sums[Tile * BlockWords]);
	});

	const u32 Took = Timer.GetElapsed_ms();
	const u64 Baked = u64(TileEnd) * TileTexels;
	const u64 Valid = u64(std::count_if(Ground.begin(), Ground.begin() + ptrdiff_t(Baked), [](u32 Texel) { return (Texel & 0xFFFF) != GRASS_NO_GROUND; }));

	const struct
	{
		const void* Data;
		size_t Bytes;
		u32 Stride;
		const char* Name;
	} Tables[u32(GrassTable::Count)] = {
		{ Species.data(), Species.size() * sizeof(Hlsl::GrassSpecies), sizeof(Hlsl::GrassSpecies), "Grass species" },
		{ Cells.data(), Cells.size() * sizeof(Hlsl::GrassCell), sizeof(Hlsl::GrassCell), "Grass cells" },
		{ Kinds.data(), Kinds.size() * sizeof(u32), 0, "Grass block kinds" },
		{ Density.data(), Density.size() * sizeof(u32), 0, "Grass density" },
		{ Ground.data(), Ground.size() * sizeof(u32), 0, "Grass ground" },
		{ Sums.data(), Sums.size() * sizeof(u32), 0, "Grass density sums" },
	};

	// The scene fetches these at its own load, which comes after this one
	nri::nriGetInterface(*GRHI->Nri->Device, NRI_INTERFACE(nri::CoreInterface), &Api);
	nri::nriGetInterface(*GRHI->Nri->Device, NRI_INTERFACE(nri::HelperInterface), &Help);

	for (u32 Index = 0; Index < u32(GrassTable::Count); ++Index)
	{
		const auto& Table = Tables[Index];
		Buffers[Index] = CreateTable(Table.Data, Table.Bytes, Table.Stride, Table.Name);
		nri::BufferViewDesc Desc = {};
		Desc.buffer = Buffers[Index];
		Desc.type = Table.Stride ? nri::BufferView::STRUCTURED_BUFFER : nri::BufferView::BUFFER;
		Desc.format = Table.Stride ? nri::Format::UNKNOWN : nri::Format::R32_UINT;
		Desc.structureStride = Table.Stride;
		Api.CreateBufferView(Desc, Views[Index]);
	}

	Kinds.resize(Entries.size());
	const auto Megabytes = [&Tables](GrassTable Table) { return double(Tables[u32(Table)].Bytes) / 1048576.0; };
	Msg("* [grass] tables: %u cells, %u with grass, %u species-blocks, %llu ground texels, %llu without ground; MB with the spare room: species %.2f, cells %.2f, kinds %.2f, density %.2f, ground %.2f, sums %.2f; ground baked in %u ms",
		u32(Cells.size()), TileEnd, u32(Entries.size()), Valid, Baked - Valid, Megabytes(GrassTable::Species), Megabytes(GrassTable::Cells), Megabytes(GrassTable::Kinds),
		Megabytes(GrassTable::Density), Megabytes(GrassTable::Ground), Megabytes(GrassTable::Sums), Took);
}

void GrassTables::Repaint(const Nature::Field& Field, float MinX, float MinZ, float MaxX, float MaxZ)
{
	const s32 Wide = s32((Field.TexelsWide() + GRASS_CELL_SIDE - 1) / GRASS_CELL_SIDE), Deep = s32((Field.TexelsDeep() + GRASS_CELL_SIDE - 1) / GRASS_CELL_SIDE);
	s32 FromX, FromZ, ToX, ToZ;
	Field.Texel(MinX, MinZ, FromX, FromZ);
	Field.Texel(MaxX, MaxZ, ToX, ToZ);
	const s32 FirstX = std::max(FromX, 0) / s32(GRASS_CELL_SIDE), LastX = std::min(ToX / s32(GRASS_CELL_SIDE), Wide - 1);
	const s32 FirstZ = std::max(FromZ, 0) / s32(GRASS_CELL_SIDE), LastZ = std::min(ToZ / s32(GRASS_CELL_SIDE), Deep - 1);

	if (FirstX > LastX || FirstZ > LastZ)
	{
		return;
	}

	xr_vector<Patch> Made;
	xr_vector<BlockEntry> Found;
	Made.reserve(size_t(LastX - FirstX + 1) * size_t(LastZ - FirstZ + 1));

	for (s32 Z = FirstZ; Z <= LastZ; ++Z)
	{
		for (s32 X = FirstX; X <= LastX; ++X)
		{
			const u32 Cell = u32(Z * Wide + X);
			Patch& Item = Made.emplace_back(Patch{ Cell, u32(Found.size()), 0, { 0, GRASS_NO_TILE, 0.0f, 0.0f, {} } });

			for (u32 Kind = 0; Kind < Field.Kinds().size(); ++Kind)
			{
				const Nature::Block* Block = Field.BlockAt(Kind, u32(X), u32(Z));
				if (Block && IsGrown(*Block))
				{
					Found.push_back({ Cell, Kind, Block });
				}
			}

			Item.Count = u32(Found.size()) - Item.First;
			LightCell(Field, u32(Wide), Cell, Item.Record);
		}
	}

	xr_vector<u32> Ground(Made.size() * TileTexels), Sums(Made.size() * BlockWords);
	CDB::MODEL* Model = g_pGameLevel->ObjectSpace.GetStaticModel();
	const xr_vector<CDB::TRI>& Tris = g_pGameLevel->ObjectSpace.GetStaticTris();

	xr_parallel_for(size_t(0), Made.size(), [&](size_t Index)
	{
		Patch& Item = Made[Index];
		BakeTile(Field, Model, Tris, Item.Cell % u32(Wide), Item.Cell / u32(Wide), Item.Record, &Ground[Index * TileTexels]);
		SumTexels(Found.data() + Item.First, Item.Count, &Sums[Index * BlockWords]);
	});

	xrCriticalSectionGuard Guard(PatchLock);

	if (IsStale || Patches.size() + Made.size() > SpareTiles || PatchKinds.size() + Found.size() > SpareBlocks)
	{
		Patches.clear();
		PatchKinds.clear();
		PatchDensity.clear();
		PatchGround.clear();
		PatchSums.clear();
		IsStale = true;
		return;
	}

	for (Patch& Item : Made)
	{
		Item.First += u32(PatchKinds.size());
	}

	Patches.insert(Patches.end(), Made.begin(), Made.end());
	PatchGround.insert(PatchGround.end(), Ground.begin(), Ground.end());
	PatchSums.insert(PatchSums.end(), Sums.begin(), Sums.end());

	for (const BlockEntry& Entry : Found)
	{
		PatchKinds.push_back(Entry.Kind);
		PatchDensity.resize(PatchDensity.size() + BlockWords);
		std::memcpy(PatchDensity.data() + PatchDensity.size() - BlockWords, Entry.Source->Density, sizeof(Nature::Block::Density));
	}
}

void GrassTables::Apply(const Nature::Field& Field, const xr_vector<CDetail*>& Models)
{
	xrCriticalSectionGuard Guard(PatchLock);
	if (Patches.empty() && !IsStale)
	{
		return;
	}

	// Counted as if every cell were appended: a full table is built again a little early
	u32 Appended = 0;
	for (const Patch& Item : Patches)
	{
		Appended += Item.Count;
	}

	if (IsStale || !Buffers[0] || Kinds.size() + Appended > BlockRoom || TileEnd + Patches.size() > TileRoom)
	{
		// Passes recorded before read the old buffers
		Msg("* [grass] the field's edits are taken by building the tables again");
		GRHI->Flush();
		Build(Field, Models);
		return;
	}

	nri::CommandBuffer& Commands = *BeginNriCommands();
	Tracked Written[u32(GrassTable::Count)];

	for (u32 Table = u32(GrassTable::Cells); Table < u32(GrassTable::Count); ++Table)
	{
		Written[Table] = { Buffers[Table], { nri::AccessBits::SHADER_RESOURCE, nri::StageBits::ALL } };
		Move(Commands, Written[Table], nri::AccessBits::COPY_DESTINATION, nri::StageBits::COPY);
	}

	const nri::StreamerCopyBatch Batch = StreamApi.BeginStreamerCopyBatch(*Streamer);
	const auto Send = [&](GrassTable Table, u64 Offset, const void* Data, u64 Bytes) { SendWords(Batch, Buffers[u32(Table)], Offset, Data, Bytes); };

	for (size_t Index = 0; Index < Patches.size(); ++Index)
	{
		const Patch& Item = Patches[Index];
		Hlsl::GrassCell& Cell = Cells[Item.Cell];
		u32 First = Cell.blocks & 0xFFFFFF;

		if (Item.Count > Cell.blocks >> 24)
		{
			First = u32(Kinds.size());
			Kinds.resize(size_t(First) + Item.Count);
		}

		if (Item.Count)
		{
			std::copy_n(PatchKinds.data() + Item.First, Item.Count, Kinds.data() + First);
			Send(GrassTable::Kinds, u64(First) * sizeof(u32), Kinds.data() + First, u64(Item.Count) * sizeof(u32));
			Send(GrassTable::Density, u64(First) * BlockWords * sizeof(u32), PatchDensity.data() + size_t(Item.First) * BlockWords, u64(Item.Count) * BlockWords * sizeof(u32));
		}

		Cell.tile = Cell.tile == GRASS_NO_TILE && Item.Count ? TileEnd++ : Cell.tile;

		if (Cell.tile != GRASS_NO_TILE)
		{
			Send(GrassTable::Ground, u64(Cell.tile) * TileTexels * sizeof(u32), PatchGround.data() + Index * TileTexels, TileTexels * sizeof(u32));
			Send(GrassTable::Sums, u64(Cell.tile) * BlockWords * sizeof(u32), PatchSums.data() + Index * BlockWords, BlockWords * sizeof(u32));
		}

		Cell.blocks = Item.Count ? First | Item.Count << 24 : 0;
		Cell.base = Item.Record.base;
		Cell.span = Item.Record.span;
		std::copy(std::begin(Item.Record.light), std::end(Item.Record.light), std::begin(Cell.light));
		Send(GrassTable::Cells, u64(Item.Cell) * sizeof(Hlsl::GrassCell), &Cell, sizeof(Hlsl::GrassCell));
	}

	StreamApi.CmdCopyStreamedData(Commands, *Streamer, Batch);

	for (u32 Table = u32(GrassTable::Cells); Table < u32(GrassTable::Count); ++Table)
	{
		Move(Commands, Written[Table], nri::AccessBits::SHADER_RESOURCE, nri::StageBits::ALL);
	}

	EndNriCommands(&Commands);
	Edits = ++TableStamp;
	Patches.clear();
	PatchKinds.clear();
	PatchDensity.clear();
	PatchGround.clear();
	PatchSums.clear();
}

void GrassTables::Release()
{
	for (u32 Index = 0; Index < u32(GrassTable::Count); ++Index)
	{
		if (Buffers[Index])
		{
			Api.DestroyDescriptor(Views[Index]);
			Api.DestroyBuffer(Buffers[Index]);
		}
	}

	*this = GrassTables();
}
