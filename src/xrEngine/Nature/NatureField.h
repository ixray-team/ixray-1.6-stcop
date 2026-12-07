#pragma once

namespace Nature
{
inline constexpr u32 BlockSide = 8;
// Every candidate point of a texel grows the species. The old slot shares its points among one to four entries of
// fifteen steps each, and 180 holds every such share whole
inline constexpr u32 FullDensity = 180;
inline constexpr u32 SlotBytes = 16;

struct Species
{
	shared_str Name;
	u32 Model = 0;
};

struct Block
{
	u8 Density[BlockSide * BlockSide] = {};
};

// What a slot of the old grass carries besides its species: the ground under it and its baked light
struct Ground
{
	u16 Base = 0;
	u8 Height = 0;
	u8 Light = 0;
	u16 Colour = 0;

	bool operator==(const Ground&) const = default;
};

// The grass of a level: a density per species in texels of one metre, kept only in the blocks of eight metres a
// species grows in
class ENGINE_API Field
{
public:
	bool Open(const shared_str& Level);
	void Close();
	bool Save(xr_string& Error);

	bool IsOpen() const { return Width != 0; }
	bool IsDirty() const { return IsChanged; }
	const shared_str& LevelName() const { return Name; }
	const xr_vector<Species>& Kinds() const { return Listed; }
	u32 TexelsWide() const { return Width * 2; }
	u32 TexelsDeep() const { return Depth * 2; }
	u32 BlockCount() const;
	// The blocks of eight metres a species grows in
	u32 BlocksOf(u32 Kind) const { return Kind < Layers.size() ? u32(Layers[Kind].Blocks.size()) : 0; }
	// Visit(BlockX, BlockZ, Block) for every block of a species, in no order
	template <class F>
	void ForBlocks(u32 Kind, const F& Visit) const
	{
		for (const auto& [Key, Place] : Layers[Kind].Places)
		{
			Visit(Key & 0xFFFF, Key >> 16, Layers[Kind].Blocks[Place]);
		}
	}

	// The block of a species at block coordinates, null where it has none
	const Block* BlockAt(u32 Kind, u32 BlockX, u32 BlockZ) const;

	// A point of the level, in metres, to its texel; false outside the field
	bool Texel(float X, float Z, s32& TexelX, s32& TexelZ) const;
	u8 Density(u32 Kind, s32 TexelX, s32 TexelZ) const;
	void SetDensity(u32 Kind, s32 TexelX, s32 TexelZ, u8 Value);
	// The middle of the block of a species that stands nearest to the middle of all its blocks; false when it grows
	// nowhere
	bool Centre(u32 Kind, float& X, float& Z) const;
	// The corner of a texel with the least coordinates, in metres
	void Place(s32 TexelX, s32 TexelZ, float& X, float& Z) const;
	// The lowest point of the ground the old grass stands on there, and the height of its box
	bool Height(float X, float Z, float& Low, float& Tall) const;
	// Whether the cell of a texel has its ground; a cell the old level grew nothing in has none, and grass painted
	// there needs it set
	bool HasGround(s32 TexelX, s32 TexelZ) const;
	void SetGround(s32 TexelX, s32 TexelZ, float Low, float Tall);

	// The field as the old grass reads it, sixteen bytes a slot of two metres. A slot holds four species at most:
	// the densest stay
	void ToSlots(xr_vector<u8>& Slots) const;
	// The slots of a rectangle of them, row after row
	void SlotsOf(u32 SlotX, u32 SlotZ, u32 SlotsWide, u32 SlotsDeep, u8* Slots) const;
	u32 SlotsWide() const { return Width; }
	u32 SlotsDeep() const { return Depth; }
	const Ground& GroundOf(u32 SlotX, u32 SlotZ) const { return Cells[size_t(SlotZ) * Width + SlotX]; }
	s32 SlotOffsetX() const { return OriginX; }
	s32 SlotOffsetZ() const { return OriginZ; }
	void FromSlots(const u8* Slots, u32 SlotsWide, u32 SlotsDeep, s32 OffsetX, s32 OffsetZ);
	bool operator==(const Field& Other) const;
	// Converts the loaded level's grass to slots and back, and logs what the trip changed
	static void Check();

private:
	struct Layer
	{
		xr_hash_map<u32, u32> Places;
		xr_vector<Block> Blocks;
	};

	const Block* Find(u32 Kind, s32 TexelX, s32 TexelZ) const;
	bool Load(IReader& File);

	shared_str Name;
	// Where the field is saved: the folder of the level it was opened for, whichever level is loaded by then
	xr_string File;
	xr_vector<Species> Listed;
	xr_vector<Layer> Layers;
	xr_vector<Ground> Cells;
	s32 OriginX = 0, OriginZ = 0;
	u32 Width = 0, Depth = 0;
	bool IsChanged = false;
};

ENGINE_API Field& Level();
}
