/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Shaders
***************************************************************************************
* Anyone may use, copy, modify and distribute this shader file, changed or
* unchanged, as part of the IX-Ray engine, its games and their modifications.
* It may not be sold on its own.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of this file.
**************************************************************************************/
#ifndef GRASS_TABLES_HLSLI
#define GRASS_TABLES_HLSLI

// The level's grass as the GPU makes its blades. Shared with the renderer (GrassTables.h): keep both in step.
// Besides the records: a word a species-block of a cell (its kind), sixteen a species-block (its 64 densities of 0..180,
// texel z * 8 + x, byte i in word i / 4 from bit (i % 4) * 8), 256 a tile (GRASS_TILE_SIDE squared ground texels,
// row after row: bits 0-15 the height over base..base + span, GRASS_NO_GROUND for none; bits 16-23 and 24-31 the
// normal's x and z as signed bytes of 127, its y positive), and sixteen a tile in the sums (the densities of the cell's
// blocks added up a texel, at most 255, laid out as a block's). Past what a level's load fills, the kinds, densities,
// tiles and sums have spare room the edits of the field are appended into

#define GRASS_CELL_SIDE 8u
#define GRASS_TILE_SIDE 16u
#define GRASS_NO_TILE 0xFFFFFFFFu
#define GRASS_NO_GROUND 0xFFFFu
#define GRASS_STILL 1u
#define GRASS_FULL_DENSITY 180u

struct GrassSpecies
{
	uint model;
	uint flags;
	// Of the blade's size, as the old placement took them: the model's least * 0.3 and most * 0.9
	float scale_min;
	float scale_max;
};

// A cell of the level's grid, row after row
struct GrassCell
{
	uint blocks; // bits 0-23 the first of its species-blocks, by kind, 24-31 how many
	uint tile;
	float base;
	float span; // the height a tile's 65535 stands for, above base
	// A byte a slot of 2 m, row after row: the old slot's baked light, the sun in the low nibble and the sky in the high one
	uint light[4];
};

#endif
