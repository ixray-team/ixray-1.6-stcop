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

namespace nri
{
struct Texture;
struct Descriptor;
} // namespace nri

class GrassTables;

// How the level's geometry turns the wind, baked from the collision at every load over the grass tables' rectangle:
// the potential flow around what stands more than 2 m above the ground nearby, for a wind along x and one along z.
// A texel a cell of FlowSide metres, RGBA16F: rg the velocity of a unit wind along x, ba of one along z; a wind w
// blows w.x * rg + w.y * ba there, nothing inside an obstacle. Beside it the level's painted flow (Nature::Wind) on the
// same cells, RGBA8 signed: rg its heading times the square root of its gain over Nature::Wind::MaxGain, b its weight;
// and the height of each cell's top surface, R32F in metres
class GrassWind
{
public:
	static constexpr float FlowSide = 4.0f;

	void Build(const GrassTables& Tables);
	void Release();
	// Texels of Painted from the painted flow, a row after another
	static void PaintTexels(u32 FirstX, u32 FirstZ, u32 Wide, u32 Deep, u32* Texels);
	static float Single(u16 Value); // of a half float
	// The authored wind at world x and z in m/s, as scene_grass_wind composes it before its gusts, sources and floor:
	// the frame's global wind through the flow, then the painted flow and the boxes
	Fvector2 At(float X, float Z) const;

	xr_vector<u16> Velocity; // Flow's texels, for At
	nri::Texture* Flow = nullptr;
	nri::Descriptor* View = nullptr;
	nri::Texture* Painted = nullptr;
	nri::Descriptor* PaintedView = nullptr;
	nri::Texture* Heights = nullptr;
	nri::Descriptor* HeightsView = nullptr;
	Fvector2 Corner = {}; // of the first cell, world x and z
	Fvector2 Weather = {}; // the frame's global wind before the flow, m/s (CDetailManager::Prepare)
	float Storm = 0.0f; // Nature::Wind::Storm of the frame
	float Gusts = 1.0f; // Nature::WindLevel::Gusts of the frame
	u32 CellsWide = 0;
	u32 CellsDeep = 0;
	u32 Built = 0; // taken anew by every build, never a value an earlier one had
};
