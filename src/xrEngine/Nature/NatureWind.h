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
#include "../../xrCore/Collision/ISpatial.h"

namespace Nature
{
// The box is its transform; for the wind it is its footprint on the ground. Where boxes overlap, the wind is their
// average, each by its Weight times its fade
struct WindBox
{
	u32 Id = 0;
	xr_string Name;
	Fvector Position = { 0.0f, 0.0f, 0.0f };
	Fvector Rotation = { 0.0f, 0.0f, 0.0f }; // radians, heading pitch bank as setHPB takes them
	Fvector Size = { 20.0f, 6.0f, 20.0f }; // full extents, metres
	float Turn = 1.0f; // how far the wind inside turns to the box's forward axis: 0 keeps its heading, 1 blows along the axis
	float Speed = 1.0f; // IsMetres: m/s, 0..100. Else what the wind's speed inside is multiplied by: 0 (calm) .. 1 (unchanged) .. 32
	bool IsMetres = false;
	float Gusts = 1.0f; // what the gusts inside are multiplied by, 0..4
	float Weight = 1.0f; // how far the box takes the wind inside, and its share against the boxes it overlaps, 0..1
	float EdgeFade = 0.25f; // the share of the half extents over which the effect fades in, 0..1
};

// The level's own wind, set on the editor's Wind header
struct WindLevel
{
	bool IsOverride = false; // replaces the weather's wind
	float Heading = 0.0f; // radians, as setHP turns it
	float Speed = 6.0f; // m/s
	float Gusts = 1.0f; // scales the gusts everywhere, 0..2
	float Sway = 1.0f; // scales what swings in a tree (its branches' swing, its leaves' shiver, its trunk's rocking), not its bend: 0..2
	float Leaves = 1.0f; // scales how many leaves the wind carries, 0..2
	float Dust = 1.0f; // scales how much dust the wind raises, 0..2
	float DustOpacity = 1.0f; // scales how opaque a puff of dust is, 0..2
};

// How a source pushes the air: Strength m/s where it is strongest, nothing from Radius out. Burst: outward from the
// centre, falling linearly to the radius. Swirl: counter-clockwise seen from above with the same falloff, a third of it
// drawn inward. Downwash: outward in a ring, strongest at half the radius, nothing at the centre and at the radius.
// Wave: a blast's ring running out to the radius over its life, slowing, a weaker pull behind it and turbulence inside.
// A transient source (Wind::Burst) other than a wave fades linearly over its life
enum class WindSourceKind : u8
{
	Burst,
	Swirl,
	Downwash,
	Wave
};

// A source as the renderer takes it, a transient one's fade in its strength
struct WindPush
{
	Fvector2 Position; // world x and z
	float Radius;
	float Strength;
	WindSourceKind Kind;
	float Phase; // the share of a transient source's life gone, 0 for a held one
};

// A source a game object holds as long as it wants: in the spatial database (ESPATIAL_TYPE::WIND) from Start to Stop.
// Any thread may call it
class ENGINE_API WindSource : public ISpatialOwner
{
public:
	WindSource();
	~WindSource() override;
	WindSource(const WindSource&) = delete;
	WindSource& operator=(const WindSource&) = delete;

	void Set(const Fvector& Position, float Radius, float Strength, WindSourceKind Kind = WindSourceKind::Burst);
	void Start();
	void Stop();
};

// The wind of the loaded level: its boxes (level.wind_zones), its painted flow (level.wind_flow), the storm and the
// sources. The boxes and the flow are the primary thread's: the editor writes them, the renderer reads them
class ENGINE_API Wind
{
public:
	static constexpr float CellSide = 4.0f;
	static constexpr u32 MaxBoxes = 4096;
	static constexpr float MaxGain = 32.0f; // of the painted flow, in multiples of the level's wind speed

	// Reads the level's files from its folder, where the saves go whichever level is loaded by then; a missing file is
	// nothing. The flow's grid is the nature field's rectangle when the field is open for the level, else empty
	void Open(const shared_str& Level);
	void Close();
	bool SaveBoxes(xr_string& Error);
	bool SaveFlow(xr_string& Error);
	const shared_str& LevelName() const { return Name; }

	xr_vector<WindBox> Boxes;
	WindLevel Level; // saved with the boxes
	u32 BoxesStamp = 0; // the editor bumps it with every change of Boxes or Level
	// 0..1, set by the game during an emission: the global wind is multiplied by 1 + 2 Storm, the gusts by 1 + Storm
	float Storm = 0.0f;
	Fvector2 Now = {}; // the level's wind of the last frame in m/s, written by the renderer

	// The painted flow: a cell of CellSide metres, a velocity and a weight, 0 where it is not painted
	u32 CellsWide() const { return Wide; }
	u32 CellsDeep() const { return Deep; }
	const Fvector2& Corner() const { return Origin; } // world x and z of the first cell's corner
	// A point of the level, in metres, to its cell; false outside the grid
	bool Cell(float X, float Z, s32& CellX, s32& CellZ) const;
	// Velocity: a heading times its gain, 0..MaxGain in multiples of the level's wind speed; weight 0 erases
	void SetFlow(s32 CellX, s32 CellZ, const Fvector2& Velocity, u8 Weight);
	// Nothing outside the grid
	void Flow(s32 CellX, s32 CellZ, Fvector2& Velocity, u8& Weight) const;
	u32 FlowStamp() const { return Painted; }
	bool IsFlowDirty() const { return IsFlowChanged; }
	// The renderer's: the cells painted since it last took them, x1 y1 inclusive, x2 y2 exclusive; false for none
	bool TakeDirtyFlow(Irect& Rect);

	// A transient source the module holds for Seconds. Any thread
	void Burst(const Fvector& Position, float Radius, float Strength, float Seconds, WindSourceKind Kind = WindSourceKind::Burst);
	// The renderer's, once a frame before Sources: ages the bursts to Time in seconds, drops those that lived out
	void Tick(float Time);
	// The sources whose circles reach the square of Half metres around Middle (world x and z), nearest first, at most
	// Most of them: returns how many
	u32 Sources(const Fvector2& Middle, float Half, WindPush* Out, u32 Most);

private:
	struct FlowCell
	{
		s8 X = 0;
		s8 Z = 0;
		u8 Weight = 0;

		bool operator==(const FlowCell&) const = default;
	};

	struct Transient
	{
		Fvector Position;
		float Radius;
		float Strength;
		float Seconds;
		float Left;
		WindSourceKind Kind;
	};

	bool LoadBoxes(IReader& File);
	void LoadOldBoxes(const char* Text, size_t Length);
	bool LoadFlow(IReader& File);
	static FlowCell Pack(const Fvector2& Velocity, u8 Weight);

	shared_str Name;
	xr_string BoxesFile;
	xr_string FlowFile;
	xr_vector<FlowCell> Cells;
	Fvector2 Origin = { 0.0f, 0.0f };
	s32 OriginX = 0, OriginZ = 0; // the nature field's slot offsets the grid was made from
	u32 Wide = 0, Deep = 0;
	u32 Painted = 0;
	Irect Dirty = { INT_MAX, INT_MAX, INT_MIN, INT_MIN };
	bool IsFlowChanged = false;
	xr_vector<Transient> Bursts;
	xr_vector<ISpatialShared> Found;
	xr_vector<std::pair<float, WindPush>> Near;
	float Ticked = -1.0f; // the time of the last tick
};

ENGINE_API Wind& LevelWind();
}
