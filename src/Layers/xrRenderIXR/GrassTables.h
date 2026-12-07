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
#include "ShaderConstants.h"

namespace nri
{
struct Buffer;
struct Descriptor;
} // namespace nri

namespace Nature
{
class Field;
}

class CDetail;

namespace Hlsl
{
#include "../../../shaders/common/grass_tables.hlsli"
}

static_assert(sizeof(Hlsl::GrassSpecies) == 16);
static_assert(sizeof(Hlsl::GrassCell) == 32);

enum class GrassTable : u32
{
	Species,
	Cells,
	Kinds,
	Density,
	Ground,
	Sums,
	Count
};

// The level's grass as the GPU grows it (grass_tables.hlsli): its species, its cells of 8 m with their blocks of density,
// and the ground under every cell that grows anything, baked from the collision at every load (79 ms for Zaton)
class GrassTables
{
public:
	void Build(const Nature::Field& Field, const xr_vector<CDetail*>& Models);
	// The cells a rectangle of the level touches made again from the field, on the thread that edits it, and queued
	void Repaint(const Nature::Field& Field, float MinX, float MinZ, float MaxX, float MaxZ);
	// The queued cells into the tables, on the thread that records the frame, before its first grass: rewritten in place
	// or appended into the spare room, the whole tables built again when it is full
	void Apply(const Nature::Field& Field, const xr_vector<CDetail*>& Models);
	void Release();
	nri::Descriptor* View(GrassTable Table) const { return Views[u32(Table)]; }

	xr_vector<Hlsl::GrassSpecies> Species;
	xr_vector<Hlsl::GrassCell> Cells;
	xr_vector<u32> Kinds;
	u32 CellsWide = 0;
	u32 CellsDeep = 0;
	Fvector2 Corner = {}; // of the first cell, world x and z
	// Taken anew by every build and every applied edit, never a value an earlier one had
	u32 Built = 0;
	u32 Edits = 0;

private:
	struct Patch
	{
		u32 Cell;
		u32 First; // of its blocks' kinds in PatchKinds, sixteen words a block in PatchDensity
		u32 Count;
		Hlsl::GrassCell Record; // its base, span and light
	};

	nri::Buffer* Buffers[u32(GrassTable::Count)] = {};
	nri::Descriptor* Views[u32(GrassTable::Count)] = {};
	u32 BlockRoom = 0; // of kinds and density, Kinds.size() of them used
	u32 TileEnd = 0;
	u32 TileRoom = 0;
	// A patch a queued cell, its tile and sums in PatchGround and PatchSums by its place
	xr_vector<Patch> Patches;
	xr_vector<u32> PatchKinds;
	xr_vector<u32> PatchDensity;
	xr_vector<u32> PatchGround;
	xr_vector<u32> PatchSums;
	bool IsStale = false; // more was queued than the spare room holds
};
