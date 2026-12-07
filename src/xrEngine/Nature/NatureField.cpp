#include "stdafx.h"
#include "NatureField.h"
#include "../IGame_Level.h"

namespace Nature
{
namespace
{
constexpr u32 FileVersion = 1;
constexpr u32 EmptyId = 63;
constexpr u32 SlotKinds = 4;
constexpr u32 Steps = 15;
constexpr const char* FieldFile = "level.nature";
constexpr const char* DetailsFile = "level.details";

struct Slot
{
	u64 Word;
	u16 Palette[SlotKinds];
};
static_assert(sizeof(Slot) == SlotBytes);

struct Entry
{
	u8 Kind;
	u8 Density[4];

	u32 Sum() const { return Density[0] + Density[1] + Density[2] + Density[3]; }
};

u32 SlotId(const Slot& From, u32 Index)
{
	return u32(From.Word >> (20 + 6 * Index)) & EmptyId;
}

u32 BlockKey(s32 TexelX, s32 TexelZ)
{
	return u32(TexelZ / s32(BlockSide)) << 16 | u32(TexelX / s32(BlockSide));
}

u32 BlockTexel(s32 TexelX, s32 TexelZ)
{
	return u32(TexelZ % s32(BlockSide)) * BlockSide + u32(TexelX % s32(BlockSide));
}
Slot Pack(const Ground& Cell, const Entry* Set, u32 Used)
{
	Slot To = { u64(Cell.Base) | u64(Cell.Height) << 12 | u64(Cell.Light) << 44 | u64(Cell.Colour) << 52, {} };

	// How many entries the species take when the slot's points are shared among so many: none when a density does
	// not come out in whole steps. A species denser than one entry holds takes a second one
	const auto Needed = [Set, Used](u32 Entries)
	{
		u32 Count = 0;

		for (const Entry* Each = Set; Each != Set + Used; ++Each)
		{
			u32 Top = 0;

			for (const u8 Value : Each->Density)
			{
				if (Value * Entries * Steps % FullDensity)
				{
					return 0u;
				}

				Top = std::max(Top, Value * Entries * Steps / FullDensity);
			}

			Count += std::max((Top + Steps - 1) / Steps, 1u);
		}

		return Count;
	};

	// The fewest entries that hold the densities as they are; the spare ones repeat a species with nothing to
	// grow and only take their share of the points, as the old files do
	u32 Entries = Used;
	while (Entries <= SlotKinds && Used && (!Needed(Entries) || Needed(Entries) > Entries))
	{
		++Entries;
	}

	Entries = Entries > SlotKinds ? Used : Entries;
	u32 Which = 0;

	for (u32 Each = 0; Each < Used; ++Each)
	{
		u32 Left[4];
		for (u32 Quarter = 0; Quarter < 4; ++Quarter)
		{
			Left[Quarter] = (Set[Each].Density[Quarter] * Entries * Steps + FullDensity / 2) / FullDensity;
		}

		bool HasMore = true;
		while (HasMore && Which + (Used - Each - 1) < SlotKinds)
		{
			HasMore = false;
			To.Word |= u64(Set[Each].Kind) << (20 + 6 * Which);

			for (u32 Quarter = 0; Quarter < 4; ++Quarter)
			{
				const u32 Taken = std::min(Left[Quarter], Steps);
				To.Palette[Which] |= u16(Taken << (4 * Quarter));
				Left[Quarter] -= Taken;
				HasMore |= Left[Quarter] != 0;
			}

			++Which;
		}
	}

	for (; Which < SlotKinds; ++Which)
	{
		To.Word |= u64(Which < Entries ? Set[0].Kind : EmptyId) << (20 + 6 * Which);
	}

	return To;
}
} // namespace

const Block* Field::Find(u32 Kind, s32 TexelX, s32 TexelZ) const
{
	if (TexelX < 0 || TexelZ < 0 || TexelX >= s32(TexelsWide()) || TexelZ >= s32(TexelsDeep()))
	{
		return nullptr;
	}

	return BlockAt(Kind, u32(TexelX) / BlockSide, u32(TexelZ) / BlockSide);
}

const Block* Field::BlockAt(u32 Kind, u32 BlockX, u32 BlockZ) const
{
	if (Kind >= Layers.size())
	{
		return nullptr;
	}

	const auto Found = Layers[Kind].Places.find(BlockZ << 16 | BlockX);
	return Found != Layers[Kind].Places.end() ? &Layers[Kind].Blocks[Found->second] : nullptr;
}

u32 Field::BlockCount() const
{
	u32 Count = 0;

	for (const Layer& Each : Layers)
	{
		Count += u32(Each.Blocks.size());
	}

	return Count;
}

bool Field::Texel(float X, float Z, s32& TexelX, s32& TexelZ) const
{
	TexelX = iFloor(X) + OriginX * 2;
	TexelZ = iFloor(Z) + OriginZ * 2;
	return TexelX >= 0 && TexelZ >= 0 && TexelX < s32(TexelsWide()) && TexelZ < s32(TexelsDeep());
}

u8 Field::Density(u32 Kind, s32 TexelX, s32 TexelZ) const
{
	const Block* Found = Find(Kind, TexelX, TexelZ);
	return Found ? Found->Density[BlockTexel(TexelX, TexelZ)] : 0;
}

void Field::SetDensity(u32 Kind, s32 TexelX, s32 TexelZ, u8 Value)
{
	if (Kind >= Layers.size() || TexelX < 0 || TexelZ < 0 || TexelX >= s32(TexelsWide()) || TexelZ >= s32(TexelsDeep()) || Density(Kind, TexelX, TexelZ) == Value)
	{
		return;
	}

	Layer& Target = Layers[Kind];
	const auto [Place, IsNew] = Target.Places.try_emplace(BlockKey(TexelX, TexelZ), u32(Target.Blocks.size()));
	if (IsNew)
	{
		Target.Blocks.emplace_back();
	}

	Target.Blocks[Place->second].Density[BlockTexel(TexelX, TexelZ)] = u8(std::min<u32>(Value, FullDensity));
	IsChanged = true;
}

bool Field::Height(float X, float Z, float& Low, float& Tall) const
{
	s32 TexelX, TexelZ;
	if (!Texel(X, Z, TexelX, TexelZ))
	{
		return false;
	}

	const Ground& Cell = Cells[size_t(TexelZ / 2) * Width + TexelX / 2];
	Low = float(Cell.Base) * 0.2f - 200.0f;
	Tall = float(Cell.Height) * 0.1f;
	return true;
}

void Field::FromSlots(const u8* Slots, u32 SlotsWide, u32 SlotsDeep, s32 OffsetX, s32 OffsetZ)
{
	Width = SlotsWide;
	Depth = SlotsDeep;
	OriginX = OffsetX;
	OriginZ = OffsetZ;
	Layers.assign(Listed.size(), Layer());
	Cells.assign(size_t(Width) * Depth, Ground());

	for (u32 Index = 0; Index < Width * Depth; ++Index)
	{
		Slot From;
		std::memcpy(&From, Slots + size_t(Index) * SlotBytes, SlotBytes);
		Cells[Index] = { u16(From.Word & 0xFFF), u8(From.Word >> 12), u8(From.Word >> 44), u16(From.Word >> 52 & 0xFFF) };

		// A slot the level's builder found no ground for lies 200 m under the level and grows nothing in the game, whatever
		// species it lists: Zaton has 23694 of them
		if (!Cells[Index].Base)
		{
			continue;
		}

		u32 Entries = 0;
		for (u32 Which = 0; Which < SlotKinds; ++Which)
		{
			Entries += SlotId(From, Which) != EmptyId;
		}

		// An entry takes its share of the slot's points whether it grows anything or not
		const u32 Share = Entries ? FullDensity / (Steps * Entries) : 0;
		const s32 TexelX = s32(Index % Width) * 2, TexelZ = s32(Index / Width) * 2;

		for (u32 Which = 0; Which < SlotKinds; ++Which)
		{
			const u32 Kind = SlotId(From, Which);

			for (u32 Quarter = 0; Quarter < 4 && Kind < Layers.size(); ++Quarter)
			{
				const u32 Step = From.Palette[Which] >> (4 * Quarter) & Steps;
				const s32 X = TexelX + s32(Quarter & 1), Z = TexelZ + s32(Quarter >> 1);

				if (Step)
				{
					SetDensity(Kind, X, Z, u8(std::min(Density(Kind, X, Z) + Step * Share, FullDensity)));
				}
			}
		}
	}

	IsChanged = false;
}

void Field::ToSlots(xr_vector<u8>& Slots) const
{
	xr_vector<Entry> Kept(size_t(Width) * Depth * SlotKinds);
	xr_vector<u8> Counts(size_t(Width) * Depth, 0);

	for (u32 Kind = 0; Kind < Layers.size(); ++Kind)
	{
		for (const auto& [Key, Place] : Layers[Kind].Places)
		{
			const Block& From = Layers[Kind].Blocks[Place];
			const u32 SlotX = (Key & 0xFFFF) * (BlockSide / 2), SlotZ = (Key >> 16) * (BlockSide / 2);

			for (u32 Cell = 0; Cell < BlockSide * BlockSide / 4; ++Cell)
			{
				const u32 X = Cell % (BlockSide / 2), Z = Cell / (BlockSide / 2);
				const u8* Row = From.Density + Z * 2 * BlockSide + X * 2;
				const Entry Found = { u8(Kind), { Row[0], Row[1], Row[BlockSide], Row[BlockSide + 1] } };

				if (!Found.Sum() || SlotX + X >= Width || SlotZ + Z >= Depth)
				{
					continue;
				}

				const size_t Index = size_t(SlotZ + Z) * Width + SlotX + X;
				Entry* Set = &Kept[Index * SlotKinds];
				if (Counts[Index] < SlotKinds)
				{
					Set[Counts[Index]++] = Found;
					continue;
				}

				Entry* Weakest = std::min_element(Set, Set + SlotKinds, [](const Entry& Left, const Entry& Right) { return Left.Sum() < Right.Sum(); });
				if (Weakest->Sum() < Found.Sum())
				{
					*Weakest = Found;
				}
			}
		}
	}

	Slots.assign(Cells.size() * SlotBytes, 0);

	for (size_t Index = 0; Index < Cells.size(); ++Index)
	{
		const Slot To = Pack(Cells[Index], &Kept[Index * SlotKinds], Counts[Index]);
		std::memcpy(Slots.data() + Index * SlotBytes, &To, SlotBytes);
	}
}

void Field::SlotsOf(u32 SlotX, u32 SlotZ, u32 SlotsWide, u32 SlotsDeep, u8* Slots) const
{
	for (u32 Index = 0; Index < SlotsWide * SlotsDeep; ++Index)
	{
		const u32 X = SlotX + Index % SlotsWide, Z = SlotZ + Index / SlotsWide;
		Entry Set[SlotKinds] = {};
		u32 Used = 0;

		for (u32 Kind = 0; Kind < Layers.size() && X < Width && Z < Depth; ++Kind)
		{
			const s32 TexelX = s32(X) * 2, TexelZ = s32(Z) * 2;
			const Entry Found = { u8(Kind), { Density(Kind, TexelX, TexelZ), Density(Kind, TexelX + 1, TexelZ), Density(Kind, TexelX, TexelZ + 1), Density(Kind, TexelX + 1, TexelZ + 1) } };
			Entry* Weakest = std::min_element(Set, Set + SlotKinds, [](const Entry& Left, const Entry& Right) { return Left.Sum() < Right.Sum(); });

			if (Found.Sum() && Used < SlotKinds)
			{
				Set[Used++] = Found;
			}
			else if (Found.Sum() > Weakest->Sum())
			{
				*Weakest = Found;
			}
		}

		const Slot To = Pack(X < Width && Z < Depth ? Cells[size_t(Z) * Width + X] : Ground(), Set, Used);
		std::memcpy(Slots + size_t(Index) * SlotBytes, &To, SlotBytes);
	}
}

bool Field::Centre(u32 Kind, float& X, float& Z) const
{
	if (Kind >= Layers.size() || Layers[Kind].Places.empty())
	{
		return false;
	}

	const xr_hash_map<u32, u32>& Places = Layers[Kind].Places;
	float MeanX = 0.0f, MeanZ = 0.0f;

	for (const auto& Place : Places)
	{
		MeanX += float(Place.first & 0xFFFF) / float(Places.size());
		MeanZ += float(Place.first >> 16) / float(Places.size());
	}

	const auto Nearest = std::min_element(Places.begin(), Places.end(), [MeanX, MeanZ](const auto& Left, const auto& Right)
	{
		const auto Far = [MeanX, MeanZ](u32 Key) { return _sqr(float(Key & 0xFFFF) - MeanX) + _sqr(float(Key >> 16) - MeanZ); };
		return Far(Left.first) < Far(Right.first);
	});

	const s32 Half = s32(BlockSide / 2);
	Place(s32(Nearest->first & 0xFFFF) * s32(BlockSide) + Half, s32(Nearest->first >> 16) * s32(BlockSide) + Half, X, Z);
	return true;
}

void Field::Place(s32 TexelX, s32 TexelZ, float& X, float& Z) const
{
	X = float(TexelX - OriginX * 2);
	Z = float(TexelZ - OriginZ * 2);
}

bool Field::HasGround(s32 TexelX, s32 TexelZ) const
{
	const bool IsInside = TexelX >= 0 && TexelZ >= 0 && TexelX < s32(TexelsWide()) && TexelZ < s32(TexelsDeep());
	return IsInside && Cells[size_t(TexelZ / 2) * Width + TexelX / 2].Base != 0;
}

void Field::SetGround(s32 TexelX, s32 TexelZ, float Low, float Tall)
{
	if (TexelX < 0 || TexelZ < 0 || TexelX >= s32(TexelsWide()) || TexelZ >= s32(TexelsDeep()))
	{
		return;
	}

	// The light of a cell nothing was baked for: in the sun, two thirds of the sky
	constexpr u8 PlainLight = 0xAF;
	Ground& Cell = Cells[size_t(TexelZ / 2) * Width + TexelX / 2];
	Cell.Base = u16(std::clamp(iFloor((Low + 200.0f) / 0.2f), 1, 4095));
	Cell.Height = u8(std::clamp(iCeil((Low + Tall - (float(Cell.Base) * 0.2f - 200.0f)) / 0.1f), 1, 255));
	Cell.Light = Cell.Light ? Cell.Light : PlainLight;
	IsChanged = true;
}

bool Field::operator==(const Field& Other) const
{
	if (Width != Other.Width || Depth != Other.Depth || OriginX != Other.OriginX || OriginZ != Other.OriginZ || Layers.size() != Other.Layers.size() || Cells != Other.Cells)
	{
		return false;
	}

	static const Block Bare;
	const auto Holds = [](const Layer& Left, const Layer& Right)
	{
		for (const auto& [Key, Place] : Left.Places)
		{
			const auto Found = Right.Places.find(Key);
			const Block& Theirs = Found != Right.Places.end() ? Right.Blocks[Found->second] : Bare;

			if (std::memcmp(Left.Blocks[Place].Density, Theirs.Density, sizeof(Theirs.Density)))
			{
				return false;
			}
		}

		return true;
	};

	for (size_t Kind = 0; Kind < Layers.size(); ++Kind)
	{
		if (!Holds(Layers[Kind], Other.Layers[Kind]) || !Holds(Other.Layers[Kind], Layers[Kind]))
		{
			return false;
		}
	}

	return true;
}

bool Field::Open(const shared_str& Level)
{
	string_path Path;
	FS.update_path(Path, "$level$", FieldFile);
	const xr_string Kept = Path;
	Close();
	Name = Level;
	File = Kept;

	if (FS.exist(Path, "$level$", FieldFile))
	{
		IReader* Saved = FS.r_open(Path);
		const bool IsRead = Saved && Load(*Saved);
		FS.r_close(Saved);

		if (IsRead)
		{
			return true;
		}

		Msg("! nature: %s is not read, the old grass is taken", Path);
		Close();
		Name = Level;
		File = Kept;
	}

	IReader* Details = FS.exist(Path, "$level$", DetailsFile) ? FS.r_open(Path) : nullptr;
	IReader* Head = Details ? Details->open_chunk(0) : nullptr;
	IReader* Models = Details ? Details->open_chunk(1) : nullptr;
	IReader* Slots = Details ? Details->open_chunk(2) : nullptr;

	if (Head && Slots && Head->length() >= 24)
	{
		Head->r_u32();
		const u32 Count = std::min(Head->r_u32(), EmptyId);
		const s32 OffsetX = Head->r_s32(), OffsetZ = Head->r_s32();
		const u32 SlotsWide = Head->r_u32(), SlotsDeep = Head->r_u32();
		Listed.resize(Count);

		for (u32 Kind = 0; Kind < Count; ++Kind)
		{
			// The old grass has no names and one texture for every model of a level: a species is told by its number, the
			// height its model grows to and whether the wind moves it
			xr_string Text;
			IReader* Model = Models ? Models->open_chunk(Kind) : nullptr;
			string64 Label;
			xr_sprintf(Label, "%02u", Kind);

			if (Model)
			{
				Model->r_stringZ(Text);
				Model->r_stringZ(Text);
				const bool IsStill = Model->r_u32() & 1;
				const float Least = Model->r_float(), Most = Model->r_float();
				const u32 Vertices = Model->r_u32();
				Model->r_u32();
				float Low = flt_max, High = -flt_max;

				for (u32 Vertex = 0; Vertex < Vertices && Model->elapsed() >= intptr_t(sizeof(float) * 5); ++Vertex)
				{
					float Corner[5];
					Model->r(Corner, sizeof(Corner));
					Low = std::min(Low, Corner[1]);
					High = std::max(High, Corner[1]);
				}

				const float Tall = std::max(High - Low, 0.0f);
				xr_sprintf(Label, "%02u  %.1f-%.1f m%s", Kind, Tall * Least, Tall * Most, IsStill ? "  still" : "");
				Model->close();
			}

			Listed[Kind] = { Label, Kind };
		}

		if (u64(SlotsWide) * SlotsDeep * SlotBytes == u64(Slots->length()) && SlotsWide < 0x8000 && SlotsDeep < 0x8000)
		{
			FromSlots(static_cast<const u8*>(Slots->pointer()), SlotsWide, SlotsDeep, OffsetX, OffsetZ);
		}
	}

	for (IReader* Chunk : { Head, Models, Slots })
	{
		if (Chunk)
		{
			Chunk->close();
		}
	}

	FS.r_close(Details);
	return IsOpen();
}

void Field::Close()
{
	*this = Field();
}

bool Field::Load(IReader& File)
{
	IReader* Head = File.open_chunk(0);
	IReader* Names = File.open_chunk(1);
	IReader* Land = File.open_chunk(2);
	IReader* Blocks = File.open_chunk(3);
	bool IsRead = Head && Names && Land && Blocks && Head->length() >= 24 && Head->r_u32() == FileVersion;

	if (IsRead)
	{
		OriginX = Head->r_s32();
		OriginZ = Head->r_s32();
		Width = Head->r_u32();
		Depth = Head->r_u32();
		Listed.resize(std::min(Head->r_u32(), EmptyId));
		Layers.assign(Listed.size(), Layer());
		Cells.resize(size_t(Width) * Depth);
		IsRead = Width < 0x8000 && Depth < 0x8000 && u64(Land->length()) == u64(Cells.size()) * sizeof(Ground);
	}

	if (IsRead)
	{
		Land->r(Cells.data(), Land->length());

		for (Species& Kind : Listed)
		{
			xr_string Texture;
			Names->r_stringZ(Texture);
			Kind = { Texture.c_str(), Names->r_u32() };
		}

		for (Layer& Each : Layers)
		{
			const u32 Count = Blocks->r_u32();
			IsRead = IsRead && u64(Count) * (sizeof(u32) + sizeof(Block)) <= u64(Blocks->elapsed());

			for (u32 Index = 0; Index < Count && IsRead; ++Index)
			{
				Each.Places.emplace(Blocks->r_u32(), u32(Each.Blocks.size()));
				Blocks->r(Each.Blocks.emplace_back().Density, sizeof(Block));
			}
		}
	}

	for (IReader* Chunk : { Head, Names, Land, Blocks })
	{
		if (Chunk)
		{
			Chunk->close();
		}
	}

	return IsRead;
}

bool Field::Save(xr_string& Error)
{
	IWriter* Saved = IsOpen() ? FS.w_open(File.c_str()) : nullptr;

	if (!Saved)
	{
		Error = "cannot write " + File;
		return false;
	}

	Saved->open_chunk(0);
	Saved->w_u32(FileVersion);
	Saved->w_s32(OriginX);
	Saved->w_s32(OriginZ);
	Saved->w_u32(Width);
	Saved->w_u32(Depth);
	Saved->w_u32(u32(Listed.size()));
	Saved->close_chunk();

	Saved->open_chunk(1);
	for (const Species& Kind : Listed)
	{
		Saved->w_stringZ(Kind.Name.c_str() ? Kind.Name.c_str() : "");
		Saved->w_u32(Kind.Model);
	}
	Saved->close_chunk();

	Saved->open_chunk(2);
	Saved->w(Cells.data(), Cells.size() * sizeof(Ground));
	Saved->close_chunk();

	static const Block Bare;
	Saved->open_chunk(3);
	for (const Layer& Each : Layers)
	{
		const auto IsGrown = [&Each](const std::pair<const u32, u32>& Place) { return std::memcmp(Each.Blocks[Place.second].Density, Bare.Density, sizeof(Bare.Density)) != 0; };
		Saved->w_u32(u32(std::count_if(Each.Places.begin(), Each.Places.end(), IsGrown)));

		for (const auto& Place : Each.Places)
		{
			if (IsGrown(Place))
			{
				Saved->w_u32(Place.first);
				Saved->w(Each.Blocks[Place.second].Density, sizeof(Block));
			}
		}
	}
	Saved->close_chunk();

	FS.w_close(Saved);
	IsChanged = false;
	return true;
}

Field& Level()
{
	static Field Instance;
	return Instance;
}

void Field::Check()
{
	if (!g_pGameLevel)
	{
		Msg("! nature: no level is loaded");
		return;
	}

	Field First;
	if (!First.Open(g_pGameLevel->name()))
	{
		Msg("! nature: the level has no grass to read");
		return;
	}

	xr_vector<u8> Slots;
	First.ToSlots(Slots);
	Field Second = First;
	Second.FromSlots(Slots.data(), First.Width, First.Depth, First.OriginX, First.OriginZ);

	u32 Largest = 0;
	u64 Differing = 0;

	for (u32 Kind = 0; Kind < First.Kinds().size(); ++Kind)
	{
		for (s32 Z = 0; Z < s32(First.TexelsDeep()); ++Z)
		{
			for (s32 X = 0; X < s32(First.TexelsWide()); ++X)
			{
				const u32 Gap = u32(std::abs(s32(First.Density(Kind, X, Z)) - s32(Second.Density(Kind, X, Z))));
				Differing += Gap != 0;
				Largest = std::max(Largest, Gap);
			}
		}
	}

	Msg("* nature: %s, %u species, %u x %u m, %u blocks of %u m (%.1f MB against %.1f MB of slots)", First.LevelName().c_str(), u32(First.Kinds().size()), First.TexelsWide(), First.TexelsDeep(), First.BlockCount(),
		BlockSide, float(First.BlockCount()) * float(sizeof(Block) + sizeof(u32)) / 1048576.0f, float(Slots.size()) / 1048576.0f);
	Msg("* nature: to slots and back: %s, %llu texels differ, the largest by %u of %u", First == Second ? "the same field" : "another field", Differing, Largest, FullDensity);
}
}
