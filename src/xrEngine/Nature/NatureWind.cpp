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
#include "stdafx.h"
#include "NatureWind.h"
#include "NatureField.h"

namespace Nature
{
namespace
{
constexpr u32 BoxesVersion = 4;
constexpr u32 FlowVersion = 3;
constexpr u32 MaxBursts = 256;
constexpr u32 MaxName = 63;
constexpr size_t MaxOldFile = 4u << 20;
constexpr const char* BoxesName = "level.wind_zones";
constexpr const char* FlowName = "level.wind_flow";

// The bursts, and the place, radius, strength and kind of every source: the game sets them, the renderer gathers them
xrCriticalSection SourceGuard;

class WindSpot : public ISpatial
{
public:
	using ISpatial::ISpatial;

	float Strength = 0.0f;
	WindSourceKind Kind = WindSourceKind::Burst;
};

float Bounded(float Value, float Low, float High, float Fallback)
{
	return std::isfinite(Value) ? std::clamp(Value, Low, High) : Fallback;
}

void Bound(WindBox& Box)
{
	for (u32 Axis = 0; Axis < 3; ++Axis)
	{
		Box.Position[Axis] = Bounded(Box.Position[Axis], -100000.0f, 100000.0f, 0.0f);
		Box.Rotation[Axis] = Bounded(Box.Rotation[Axis], -PI_MUL_2, PI_MUL_2, 0.0f);
		Box.Size[Axis] = Bounded(Box.Size[Axis], 0.1f, 10000.0f, 1.0f);
	}

	Box.Turn = Bounded(Box.Turn, 0.0f, 1.0f, 1.0f);
	Box.Speed = Bounded(Box.Speed, 0.0f, Box.IsMetres ? 100.0f : 32.0f, 1.0f);
	Box.Gusts = Bounded(Box.Gusts, 0.0f, 4.0f, 1.0f);
	Box.Weight = Bounded(Box.Weight, 0.0f, 1.0f, 1.0f);
	Box.EdgeFade = Bounded(Box.EdgeFade, 0.0f, 1.0f, 0.0f);
	Box.Name.resize(std::min<size_t>(Box.Name.size(), MaxName));
}

void Bound(WindLevel& Level)
{
	Level.Heading = Bounded(Level.Heading, -PI_MUL_2, PI_MUL_2, 0.0f);
	Level.Speed = Bounded(Level.Speed, 0.0f, 100.0f, 0.0f);
	Level.Gusts = Bounded(Level.Gusts, 0.0f, 2.0f, 1.0f);
	Level.Sway = Bounded(Level.Sway, 0.0f, 2.0f, 1.0f);
	Level.Leaves = Bounded(Level.Leaves, 0.0f, 2.0f, 1.0f);
	Level.Dust = Bounded(Level.Dust, 0.0f, 2.0f, 1.0f);
	Level.DustOpacity = Bounded(Level.DustOpacity, 0.0f, 2.0f, 1.0f);
}

xr_string Trimmed(const xr_string& Text)
{
	const size_t First = Text.find_first_not_of(" \t"), Last = Text.find_last_not_of(" \t");
	return First == xr_string::npos ? xr_string() : Text.substr(First, Last - First + 1);
}
} // namespace

WindSource::WindSource()
{
	SpatialComponent = xr_make_shared<WindSpot>(g_SpatialSpace, this);
	SpatialComponent->type = ESPATIAL_TYPE::WIND;
}

WindSource::~WindSource()
{
	Stop();
}

void WindSource::Set(const Fvector& Position, float Radius, float Strength, WindSourceKind Kind)
{
	{
		xrCriticalSectionGuard Guard(SourceGuard);
		WindSpot& Spot = static_cast<WindSpot&>(*SpatialComponent);
		Spot.sphere.P = Position;
		Spot.sphere.R = Bounded(Radius, 0.0f, 10000.0f, 0.0f);
		Spot.Strength = Bounded(Strength, -100.0f, 100.0f, 0.0f);
		Spot.Kind = Kind;
	}

	spatial_move();
}

void WindSource::Start()
{
	if (SpatialComponent->space)
	{
		spatial_register();
	}
}

void WindSource::Stop()
{
	spatial_unregister();
}

void Wind::Open(const shared_str& Level)
{
	string_path BoxesPath, FlowPath;
	FS.update_path(BoxesPath, "$level$", BoxesName);
	FS.update_path(FlowPath, "$level$", FlowName);
	Close();
	Name = Level;
	BoxesFile = BoxesPath;
	FlowFile = FlowPath;

	const Field& Grass = Nature::Level();
	if (Grass.IsOpen() && Grass.LevelName() == Level)
	{
		OriginX = Grass.SlotOffsetX();
		OriginZ = Grass.SlotOffsetZ();
		Wide = (Grass.SlotsWide() + 1) / 2;
		Deep = (Grass.SlotsDeep() + 1) / 2;
		Grass.Place(0, 0, Origin.x, Origin.y);
		Cells.assign(size_t(Wide) * Deep, FlowCell());
	}

	const auto Read = [](const xr_string& Path, const auto& Load)
	{
		IReader* File = FS.exist(Path.c_str()) ? FS.r_open(Path.c_str()) : nullptr;

		if (File && !Load(*File))
		{
			Msg("! wind: %s is not read", Path.c_str());
		}

		FS.r_close(File);
	};

	Read(BoxesFile, [this](IReader& File) { return LoadBoxes(File); });

	if (Wide)
	{
		Read(FlowFile, [this](IReader& File) { return LoadFlow(File); });
	}
}

void Wind::Close()
{
	xrCriticalSectionGuard Guard(SourceGuard);
	*this = Wind();
}

bool Wind::LoadBoxes(IReader& File)
{
	// A chunk file starts with its first chunk's id, 0; the old file is the text of an ltx
	u32 First = 1;
	std::memcpy(&First, File.pointer(), std::min<size_t>(size_t(File.length()), sizeof(First)));

	if (First != 0)
	{
		const bool IsSmall = size_t(File.length()) <= MaxOldFile;

		if (IsSmall)
		{
			LoadOldBoxes(static_cast<const char*>(File.pointer()), size_t(File.length()));
		}

		return IsSmall;
	}

	// Version 2 had Set, Boost and Calm boxes, a Set box flagged global standing for the level's wind; version 3 a
	// direction in m/s, a multiplier and a direction at a multiple, each with one amount
	IReader* Head = File.open_chunk(0);
	IReader* List = File.open_chunk(1);
	// A level with no boxes has an empty list, which opens as no chunk at all: it still has the level's wind
	bool IsRead = Head && Head->length() >= 8;
	const u32 Version = IsRead ? Head->r_u32() : 0;
	const bool IsOld = Version == 2, IsTyped = Version == 3, IsNew = Version == BoxesVersion;
	const u32 Count = IsRead ? Head->r_u32() : 0;
	const u32 Floats = IsOld ? 4 : IsTyped ? 2 : 5;
	IsRead = IsRead && (List || !Count) && Count <= MaxBoxes && (IsOld || ((IsTyped || IsNew) && Head->elapsed() >= 13));

	if (IsRead && !IsOld)
	{
		Level.IsOverride = Head->r_u8() != 0;
		Level.Heading = Head->r_float();
		Level.Speed = Head->r_float();
		Level.Gusts = Head->r_float();
		// Written since the tree sway and the debris came, with no new version
		for (float* Later : { &Level.Sway, &Level.Leaves, &Level.Dust, &Level.DustOpacity })
		{
			*Later = Head->elapsed() >= intptr_t(sizeof(float)) ? Head->r_float() : 1.0f;
		}
	}

	for (u32 Index = 0; Index < Count && IsRead; ++Index)
	{
		const u32 Length = List->elapsed() >= intptr_t(sizeof(u32)) ? List->r_u32() : MaxName + 1;
		IsRead = Length <= MaxName && List->elapsed() >= intptr_t(Length + (IsOld ? 2 : 1) + (9 + Floats) * sizeof(float));

		if (!IsRead)
		{
			break;
		}

		WindBox Box;
		Box.Id = Index + 1;
		Box.Name.assign(static_cast<const char*>(List->pointer()), Length);
		List->advance(Length);
		const u8 Type = List->r_u8();
		const bool IsGlobal = IsOld && List->r_u8() != 0;
		List->r(&Box.Position, sizeof(Fvector));
		List->r(&Box.Rotation, sizeof(Fvector));
		List->r(&Box.Size, sizeof(Fvector));
		// Version 2: amount, speed, turbulence, fade. Version 3: amount, fade. Now: turn, speed, gusts, weight, fade
		float Values[5] = {};
		List->r(Values, Floats * sizeof(float));

		if (IsOld && Type == 0 && IsGlobal)
		{
			Level = { true, Box.Rotation.x, Values[1], 1.0f };
			continue;
		}

		const float Amount = !IsOld ? Values[0] : Type == 0 ? Values[1] : Type == 2 ? 1.0f - Values[0] : Values[0];
		Box.IsMetres = IsNew ? Type != 0 : Type == 0;
		Box.Turn = IsNew ? Values[0] : Type == 0 || (IsTyped && Type == 2) ? 1.0f : 0.0f;
		Box.Speed = IsNew ? Values[1] : Amount;
		Box.Gusts = IsNew ? Values[2] : 1.0f;
		Box.Weight = IsNew ? Values[3] : 1.0f;
		Box.EdgeFade = Values[Floats - 1];
		Bound(Box);
		Boxes.push_back(std::move(Box));
	}

	Bound(Level);

	for (IReader* Chunk : { Head, List })
	{
		if (Chunk)
		{
			Chunk->close();
		}
	}

	if (!IsRead)
	{
		Boxes.clear();
		Level = WindLevel();
	}

	return IsRead;
}

// The zones the level editor saved before the boxes: a box or a sphere each, its speed, turbulence (0..1) and the
// softness of its edge in metres, read line by line; a zone becomes a box of the same place and size that multiplies
// the wind and does not turn it
void Wind::LoadOldBoxes(const char* Text, size_t Length)
{
	struct Zone
	{
		WindBox Box;
		bool IsSphere = false;
		float Values[3] = {};
	};

	xr_vector<Zone> Zones;
	Zone* Current = nullptr;
	const char* const End = Text + Length;

	while (Text < End)
	{
		const char* Stop = std::find_if(Text, End, [](char Symbol) { return Symbol == '\r' || Symbol == '\n'; });
		const xr_string Line = Trimmed(xr_string(Text, size_t(Stop - Text)));
		Text = Stop + (Stop < End);
		const size_t Equal = Line.find('=');

		if (!Line.empty() && Line[0] == '[')
		{
			Current = Line.starts_with("[zone_") && Zones.size() < MaxBoxes ? &Zones.emplace_back() : nullptr;
			continue;
		}

		if (!Current || Equal == xr_string::npos)
		{
			continue;
		}

		const xr_string Key = Trimmed(Line.substr(0, Equal)), Value = Trimmed(Line.substr(Equal + 1));
		float Read[3] = { 0.0f, 0.0f, 0.0f };
		const bool IsTriple = sscanf(Value.c_str(), "%f , %f , %f", Read, Read + 1, Read + 2) == 3;
		Fvector* const Vectors[3] = { &Current->Box.Position, &Current->Box.Rotation, &Current->Box.Size };
		const char* const Names[3] = { "position", "rotation", "size" };

		for (u32 Which = 0; Which < 3 && IsTriple; ++Which)
		{
			if (Key == Names[Which])
			{
				Vectors[Which]->set(Read[0], Read[1], Read[2]);
			}
		}

		if (Key == "wind" && IsTriple)
		{
			std::copy(Read, Read + 3, Current->Values);
		}

		Current->Box.Name = Key == "name" ? Value : Current->Box.Name;
		Current->IsSphere = Key == "shape" ? Value == "sphere" : Current->IsSphere;
	}

	for (Zone& Each : Zones)
	{
		WindBox& Box = Each.Box;
		Box.Id = u32(Boxes.size()) + 1;
		Box.Turn = 0.0f;
		Box.Rotation.mul(PI / 180.0f);
		Box.Size = Each.IsSphere ? Fvector().set(Box.Size.x, Box.Size.x, Box.Size.x).mul(2.0f) : Box.Size;
		Bound(Box);
		Box.Speed = Bounded(1.0f + Each.Values[0] / 10.0f, 1.0f, 4.0f, 1.0f);
		Box.EdgeFade = Bounded(Each.Values[2] / (0.5f * std::min(Box.Size.x, Box.Size.z)), 0.0f, 1.0f, 0.0f);
		Boxes.push_back(std::move(Box));
	}

	Msg("* wind: %s: %u zones of the old file taken as boxes", BoxesFile.c_str(), u32(Zones.size()));
}

bool Wind::LoadFlow(IReader& File)
{
	IReader* Head = File.open_chunk(0);
	IReader* List = File.open_chunk(1);
	// A flow with nothing painted has an empty list, which opens as no chunk at all
	bool IsRead = Head && Head->length() >= 24;
	const u32 Version = IsRead ? Head->r_u32() : 0;
	IsRead = IsRead && Version >= 1 && Version <= FlowVersion;
	// Version 1 held a unit heading, version 2 a velocity over 3
	const float Old = (Version == 1 ? 1.0f : 3.0f) / 127.0f;

	if (IsRead)
	{
		const s32 X = Head->r_s32(), Z = Head->r_s32();
		const u32 FileWide = Head->r_u32(), FileDeep = Head->r_u32(), Count = Head->r_u32();
		IsRead = X == OriginX && Z == OriginZ && FileWide == Wide && FileDeep == Deep && u64(Count) * 8 == u64(List ? List->length() : 0);

		for (u32 Index = 0; Index < Count && IsRead; ++Index)
		{
			const u32 At = List->r_u32();
			const s8 X = s8(List->r_u8()), Z = s8(List->r_u8());
			const u8 Weight = List->r_u8();
			List->r_u8();
			IsRead = At < Cells.size();

			if (IsRead)
			{
				Cells[At] = Version == FlowVersion ? FlowCell{ X, Z, Weight } : Pack({ float(X) * Old, float(Z) * Old }, Weight);
			}
		}
	}

	for (IReader* Chunk : { Head, List })
	{
		if (Chunk)
		{
			Chunk->close();
		}
	}

	if (!IsRead)
	{
		Cells.assign(Cells.size(), FlowCell());
	}

	return IsRead;
}

bool Wind::SaveBoxes(xr_string& Error)
{
	IWriter* Saved = BoxesFile.empty() ? nullptr : FS.w_open(BoxesFile.c_str());

	if (!Saved)
	{
		Error = "cannot write " + BoxesFile;
		return false;
	}

	const u32 Count = std::min(u32(Boxes.size()), MaxBoxes);
	Saved->open_chunk(0);
	Saved->w_u32(BoxesVersion);
	Saved->w_u32(Count);
	Saved->w_u8(Level.IsOverride ? 1 : 0);
	Saved->w_float(Level.Heading);
	Saved->w_float(Level.Speed);
	Saved->w_float(Level.Gusts);
	Saved->w_float(Level.Sway);
	Saved->w_float(Level.Leaves);
	Saved->w_float(Level.Dust);
	Saved->w_float(Level.DustOpacity);
	Saved->close_chunk();

	Saved->open_chunk(1);
	for (u32 Index = 0; Index < Count; ++Index)
	{
		const WindBox& Box = Boxes[Index];
		const u32 Length = u32(std::min<size_t>(Box.Name.size(), MaxName));
		Saved->w_u32(Length);
		Saved->w(Box.Name.data(), Length);
		Saved->w_u8(Box.IsMetres ? 1 : 0);
		Saved->w(&Box.Position, sizeof(Fvector));
		Saved->w(&Box.Rotation, sizeof(Fvector));
		Saved->w(&Box.Size, sizeof(Fvector));
		Saved->w_float(Box.Turn);
		Saved->w_float(Box.Speed);
		Saved->w_float(Box.Gusts);
		Saved->w_float(Box.Weight);
		Saved->w_float(Box.EdgeFade);
	}
	Saved->close_chunk();

	FS.w_close(Saved);
	return true;
}

bool Wind::SaveFlow(xr_string& Error)
{
	IWriter* Saved = FlowFile.empty() || !Wide ? nullptr : FS.w_open(FlowFile.c_str());

	if (!Saved)
	{
		Error = "cannot write " + FlowFile;
		return false;
	}

	Saved->open_chunk(0);
	Saved->w_u32(FlowVersion);
	Saved->w_s32(OriginX);
	Saved->w_s32(OriginZ);
	Saved->w_u32(Wide);
	Saved->w_u32(Deep);
	Saved->w_u32(u32(std::count_if(Cells.begin(), Cells.end(), [](const FlowCell& Cell) { return Cell.Weight != 0; })));
	Saved->close_chunk();

	Saved->open_chunk(1);
	for (u32 Index = 0; Index < Cells.size(); ++Index)
	{
		const FlowCell& Cell = Cells[Index];

		if (Cell.Weight)
		{
			Saved->w_u32(Index);
			Saved->w_u8(u8(Cell.X));
			Saved->w_u8(u8(Cell.Z));
			Saved->w_u8(Cell.Weight);
			Saved->w_u8(0);
		}
	}
	Saved->close_chunk();

	FS.w_close(Saved);
	IsFlowChanged = false;
	return true;
}

bool Wind::Cell(float X, float Z, s32& CellX, s32& CellZ) const
{
	CellX = iFloor((X - Origin.x) / CellSide);
	CellZ = iFloor((Z - Origin.y) / CellSide);
	return CellX >= 0 && CellZ >= 0 && CellX < s32(Wide) && CellZ < s32(Deep);
}

// A cell holds the heading times the square root of the gain over MaxGain, so a slow wind keeps its heading; a longer
// velocity is MaxGain
Wind::FlowCell Wind::Pack(const Fvector2& Velocity, u8 Weight)
{
	const float Length = Velocity.magnitude();
	const auto Byte = [Scale = 127.0f / std::sqrt(std::max(Length, EPS_S) * std::max(Length, MaxGain))](float Value) { return s8(std::clamp(iFloor(Value * Scale + 0.5f), -127, 127)); };
	return { Byte(Velocity.x), Byte(Velocity.y), Weight };
}

void Wind::SetFlow(s32 CellX, s32 CellZ, const Fvector2& Velocity, u8 Weight)
{
	if (CellX < 0 || CellZ < 0 || CellX >= s32(Wide) || CellZ >= s32(Deep) || !std::isfinite(Velocity.magnitude()))
	{
		return;
	}

	const FlowCell Made = Weight ? Pack(Velocity, Weight) : FlowCell();
	FlowCell& Cell = Cells[size_t(CellZ) * Wide + size_t(CellX)];

	if (Cell == Made)
	{
		return;
	}

	Cell = Made;
	Dirty = { std::min(Dirty.x1, CellX), std::min(Dirty.y1, CellZ), std::max(Dirty.x2, CellX + 1), std::max(Dirty.y2, CellZ + 1) };
	IsFlowChanged = true;
	++Painted;
}

void Wind::Flow(s32 CellX, s32 CellZ, Fvector2& Velocity, u8& Weight) const
{
	const bool IsInside = CellX >= 0 && CellZ >= 0 && CellX < s32(Wide) && CellZ < s32(Deep);
	const FlowCell Cell = IsInside ? Cells[size_t(CellZ) * Wide + size_t(CellX)] : FlowCell();
	const float Scale = std::hypot(float(Cell.X), float(Cell.Z)) * (MaxGain / (127.0f * 127.0f));
	Velocity.set(float(Cell.X) * Scale, float(Cell.Z) * Scale);
	Weight = Cell.Weight;
}

bool Wind::TakeDirtyFlow(Irect& Rect)
{
	if (Dirty.x1 >= Dirty.x2)
	{
		return false;
	}

	Rect = Dirty;
	Dirty = { INT_MAX, INT_MAX, INT_MIN, INT_MIN };
	return true;
}

void Wind::Burst(const Fvector& Position, float Radius, float Strength, float Seconds, WindSourceKind Kind)
{
	if (!(Radius > 0.0f && Seconds > 0.0f && std::isfinite(Radius + Seconds + Strength + Position.x + Position.y + Position.z)))
	{
		return;
	}

	xrCriticalSectionGuard Guard(SourceGuard);

	if (Bursts.size() < MaxBursts)
	{
		Bursts.push_back({ Position, Radius, Strength, Seconds, Seconds, Kind });
	}
}

void Wind::Tick(float Time)
{
	xrCriticalSectionGuard Guard(SourceGuard);
	const float Step = Ticked < 0.0f ? 0.0f : std::max(Time - Ticked, 0.0f);
	Ticked = Time;

	for (Transient& Each : Bursts)
	{
		Each.Left -= Step;
	}

	std::erase_if(Bursts, [](const Transient& Each) { return Each.Left <= 0.0f; });
}

u32 Wind::Sources(const Fvector2& Middle, float Half, WindPush* Out, u32 Most)
{
	xrCriticalSectionGuard Guard(SourceGuard);
	Near.clear();

	const auto Add = [&](const Fvector& At, float Radius, float Strength, WindSourceKind Kind, float Phase)
	{
		const float Across = std::max(std::abs(At.x - Middle.x) - Half, 0.0f), Down = std::max(std::abs(At.z - Middle.y) - Half, 0.0f);

		if (Strength != 0.0f && Across * Across + Down * Down < Radius * Radius)
		{
			Near.push_back({ _sqr(At.x - Middle.x) + _sqr(At.z - Middle.y), { { At.x, At.z }, Radius, Strength, Kind, Phase } });
		}
	};

	for (const Transient& Each : Bursts)
	{
		const float Left = Each.Left / Each.Seconds;
		Add(Each.Position, Each.Radius, Each.Kind == WindSourceKind::Wave ? Each.Strength : Each.Strength * Left, Each.Kind, 1.0f - Left);
	}

	if (g_SpatialSpace)
	{
		g_SpatialSpace->q_box(Found, 0, ESPATIAL_TYPE::WIND, Fbox{ Fvector{ Middle.x - Half, -100000.0f, Middle.y - Half }, Fvector{ Middle.x + Half, 100000.0f, Middle.y + Half } });

		for (const ISpatialShared& Item : Found)
		{
			const WindSpot& Spot = static_cast<const WindSpot&>(*Item);
			Add(Spot.sphere.P, Spot.sphere.R, Spot.Strength, Spot.Kind, 0.0f);
		}

		Found.clear();
	}

	const u32 Count = std::min(u32(Near.size()), Most);
	std::partial_sort(Near.begin(), Near.begin() + Count, Near.end(), [](const auto& Left, const auto& Right) { return Left.first < Right.first; });

	for (u32 Index = 0; Index < Count; ++Index)
	{
		Out[Index] = Near[Index].second;
	}

	return Count;
}

Wind& LevelWind()
{
	static Wind Instance;
	return Instance;
}
}
