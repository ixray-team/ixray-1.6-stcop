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
#pragma once
#include "DetailModel.h"

// Where the blades of the detail slots stand in the GPU's buffer of them: a slot's blades are sent once, when the
// slot is stored again or trampled. The details worker owns the places; the render thread takes what waits to be
// sent and keeps, for every place, which model and wind list its blade is of, and for every block of
// SCENE_GRASS_GROUP places the box around their culling spheres: the GPU culls the blocks with the frame's own camera
class GrassSlotStore
{
public:
	static constexpr u32 Absent = u32(-1);
	static constexpr u32 Bits = 21; // SCENE_GRASS_STORE_BITS: the most a forward entry names (SCENE_GRASS_ITEMS)
	static constexpr u32 Capacity = 1u << Bits; // blades
	static constexpr u32 Block = 64; // SCENE_GRASS_GROUP

	void Reset()
	{
		xrCriticalSectionGuard Guard(Lock);
		Holes.clear();
		Writes.clear();
		Items.clear();
		Keys.clear();
		End = 0;
		PlaceKeys.clear();
		BlockBoxes.clear();
		BlockLive.clear();
		KeyCounts.clear();
		Places = 0;
	}

	u32 Alloc(u32 Count)
	{
		for (size_t Index = 0; Index < Holes.size(); ++Index)
		{
			Range& Hole = Holes[Index];
			if (Hole.Count < Count)
			{
				continue;
			}

			const u32 First = Hole.First;
			Hole.First += Count;
			Hole.Count -= Count;

			if (!Hole.Count)
			{
				Holes.erase(Holes.begin() + Index);
			}

			return First;
		}

		if (End + Count > Capacity)
		{
			return Absent;
		}

		End += Count;
		return End - Count;
	}

	// The place is free at once: the render thread clears its blades before anything sent to it later is
	void Free(u32 First, u32 Count)
	{
		Release({ First, Count });
		xrCriticalSectionGuard Guard(Lock);
		Writes.push_back({ First, Count, {}, false });
	}

	// Keys: a key a blade, model * 3 + wind list, Absent for a blade that draws nothing. Box: around their culling spheres
	void Queue(u32 First, const CDetail::SlotItem* Blades, const u32* BladeKeys, u32 Count, const Fbox& Box)
	{
		xrCriticalSectionGuard Guard(Lock);
		Writes.push_back({ First, Count, Box, true });
		Items.insert(Items.end(), Blades, Blades + Count);
		Keys.insert(Keys.end(), BladeKeys, BladeKeys + Count);
	}

	// Render thread: Upload(First, Blades, Count) for every blade queued, in the order it was, and the keys, the blocks'
	// boxes and the count of blades a key follow
	template <class Fn>
	void Drain(u32 KeyCount, Fn&& Upload)
	{
		{
			xrCriticalSectionGuard Guard(Lock);
			Writes.swap(SentWrites);
			Items.swap(SentItems);
			Keys.swap(SentKeys);
		}

		if (PlaceKeys.empty())
		{
			PlaceKeys.assign(Capacity, Absent);
			BlockBoxes.resize(Capacity / Block);
			BlockLive.assign(Capacity / Block, 0);

			for (Fbox& Box : BlockBoxes)
			{
				Box.invalidate();
			}
		}

		KeyCounts.resize(std::max<size_t>(KeyCounts.size(), KeyCount), 0);
		size_t At = 0;

		for (const Write& Each : SentWrites)
		{
			if (Each.IsSent)
			{
				Upload(Each.First, SentItems.data() + At, Each.Count);
			}

			for (u32 Place = Each.First; Place < Each.First + Each.Count; ++Place)
			{
				const u32 BlockIdx = Place / Block;

				if (const u32 Old = PlaceKeys[Place]; Old != Absent)
				{
					--KeyCounts[Old];
					--BlockLive[BlockIdx];
				}

				const u32 New = Each.IsSent ? SentKeys[At + Place - Each.First] : Absent;
				PlaceKeys[Place] = New < KeyCounts.size() ? New : Absent;

				if (PlaceKeys[Place] != Absent)
				{
					++KeyCounts[New];
					++BlockLive[BlockIdx];
					BlockBoxes[BlockIdx].merge(Each.Box);
				}
				else if (!BlockLive[BlockIdx])
				{
					BlockBoxes[BlockIdx].invalidate();
				}
			}

			Places = std::max(Places, Each.First + Each.Count);
			At += Each.IsSent ? Each.Count : 0;
		}

		SentWrites.clear();
		SentItems.clear();
		SentKeys.clear();
	}

	// Render thread, after Drain: the places in use end before Places
	const u32* PlaceKey() const { return PlaceKeys.data(); }
	const Fbox* BlockBox() const { return BlockBoxes.data(); }
	u32 PlaceEnd() const { return Places; }
	u32 KeyBlades(u32 Key) const { return Key < KeyCounts.size() ? KeyCounts[Key] : 0; }

private:
	struct Range
	{
		u32 First;
		u32 Count;
	};

	struct Write
	{
		u32 First;
		u32 Count;
		Fbox Box;
		bool IsSent; // false: the places were freed
	};

	void Release(Range Block)
	{
		auto After = std::lower_bound(Holes.begin(), Holes.end(), Block.First, [](const Range& Hole, u32 First) { return Hole.First < First; });

		if (After != Holes.end() && Block.First + Block.Count == After->First)
		{
			After->First = Block.First;
			After->Count += Block.Count;
		}
		else
		{
			After = Holes.insert(After, Block);
		}

		if (After != Holes.begin() && (After - 1)->First + (After - 1)->Count == After->First)
		{
			(After - 1)->Count += After->Count;
			After = Holes.erase(After) - 1;
		}

		if (After->First + After->Count == End)
		{
			End = After->First;
			Holes.erase(After);
		}
	}

	xr_vector<Range> Holes; // by place
	u32 End = 0;
	xrCriticalSection Lock;
	xr_vector<Write> Writes;
	xr_vector<CDetail::SlotItem> Items;
	xr_vector<u32> Keys;
	xr_vector<Write> SentWrites;
	xr_vector<CDetail::SlotItem> SentItems;
	xr_vector<u32> SentKeys;
	xr_vector<u32> PlaceKeys;
	xr_vector<Fbox> BlockBoxes;
	xr_vector<u32> BlockLive;
	xr_vector<u32> KeyCounts;
	u32 Places = 0;
};
