/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Engine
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

namespace Nature
{
// A mark as the renderer takes it
struct TrampleMark
{
	Fvector Position;
	float Radius;
	float Strength;
	float Age; // the share of its life gone since it was last pressed, 0..1
	float Lived; // seconds since it was made
};

// Where the creatures of the loaded level press the grass down: marks on the ground the grass recovers from over Life
// seconds. Any thread
class ENGINE_API Trample
{
public:
	static constexpr float Life = 3.0f;
	static constexpr u32 MaxMarks = 256;

	void Clear();
	// A creature standing or moving on the ground: a new mark once it has gone a third of Radius from its last one, else
	// its last one is pressed again, so one that stands still keeps one mark alive under itself
	void Step(u32 Owner, const Fvector& Position, float Radius, float Strength);
	// The live marks whose circles reach the square of Half metres around Middle (world x and z), nearest first, at most
	// Most of them: returns how many
	u32 Marks(const Fvector2& Middle, float Half, TrampleMark* Out, u32 Most);

private:
	struct Mark
	{
		Fvector Position;
		float Radius;
		float Strength;
		float Born;
		float Pressed;
		u32 Owner;
		bool IsLast; // the newest of its owner
	};

	void Drop(float Now);

	xr_vector<Mark> Live;
	xr_vector<std::pair<float, u32>> Near;
};

ENGINE_API Trample& LevelTrample();
}
