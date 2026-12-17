#include "StdAfx.h"

#include "Build.h"
#include "../Mesh/xrFace.h"

#include <cstdint>
#include <tuple>
#include <tbb/parallel_for.h>

namespace GeometryMerge
{
constexpr u32 MergeThreshold = 3 * c_SS_HighVertLimit / 4;
constexpr u32 MaxFaces = 4 * c_SS_HighVertLimit / 3;
constexpr float MaxExtent = 4 * c_SS_maxsize / 3;
constexpr u32 SmallFaceLimit = c_SS_LowVertLimit / 2;
constexpr float LocalDiameter = c_SS_maxsize / 2.f;
constexpr float SmallExtent = LocalDiameter / 2.f;

// The material already includes the sector. Never mix lightmap pages or UV layouts.
using SplitKey = std::tuple<u16, size_t, std::uintptr_t>;
using SplitGroup = xr_vector<u32>;

struct Cell
{
	int X, Y, Z;

	static Cell FromBox(const Fbox& Box)
	{
		Fvector Center;
		Box.getcenter(Center);
		return {iFloor(Center.x / MaxExtent), iFloor(Center.y / MaxExtent), iFloor(Center.z / MaxExtent)};
	}

	bool operator==(const Cell&) const = default;
};
} // namespace GeometryMerge

template <>
struct std::hash<GeometryMerge::Cell>
{
	size_t operator()(const GeometryMerge::Cell& Key) const noexcept
	{
		return u32(Key.X) * 73856093u ^ u32(Key.Y) * 19349663u ^ u32(Key.Z) * 83492791u;
	}
};

namespace GeometryMerge
{
using Grid = xr_hash_map<Cell, SplitGroup>;

Fbox GetBounds(const vecFace& Faces)
{
	Fbox Box;
	Box.invalidate();
	for (const Face* Triangle : Faces)
	{
		Box.modify(Triangle->v[0]->P);
		Box.modify(Triangle->v[1]->P);
		Box.modify(Triangle->v[2]->P);
	}
	Box.grow(EPS_S);
	return Box;
}

float Extent(const Fbox& Box)
{
	return std::max({Box.max.x - Box.min.x, Box.max.y - Box.min.y, Box.max.z - Box.min.z});
}

bool IsSmall(u32 Id, const Fbox& Box)
{
	return g_XSplit[Id]->size() <= SmallFaceLimit && Extent(Box) <= SmallExtent;
}

// Prefer containment, then the least growth of the bounding sphere and surface area.
using Score = std::tuple<bool, float, float, u32>;

bool Evaluate(const Fbox& Base, const Fbox& Other, bool LocalOnly, u32 Id, Score& Result)
{
	Fbox Combined;
	Combined.merge(Base, Other);
	Fvector Size, A, B;
	Combined.getsize(Size);
	Base.getsize(A);
	Other.getsize(B);
	const float DiagonalSq = Size.square_magnitude();
	const bool Contained = Base.contains(Other) || Other.contains(Base);
	if (LocalOnly)
	{
		if (DiagonalSq > LocalDiameter * LocalDiameter)
		{
			return false;
		}
	}
	else if (!Contained)
	{
		if (Extent(Combined) > MaxExtent)
		{
			return false;
		}

		// A volume test alone accepts even coplanar sheets separated by
		// more than a full subdivision cell of empty space.
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			if (Base.min[Axis] - Other.max[Axis] > c_SS_maxsize || Other.min[Axis] - Base.max[Axis] > c_SS_maxsize)
			{
				return false;
			}
		}

		// Preserve the original empty-space limit for ordinary geometry.
		const float First = Extent(Base);
		const float Second = Extent(Other);
		if (Combined.getvolume() > 8.f * (First * First * First + Second * Second * Second))
		{
			return false;
		}
	}

	const auto Area = [](const Fvector& V)
	{ return V.x * V.y + V.y * V.z + V.z * V.x; };
	Result = {!Contained, DiagonalSq - std::max(A.square_magnitude(), B.square_magnitude()), Area(Size) - std::max(Area(A), Area(B)), Id};
	return true;
}

void GetCandidates(const Grid& Cells, const SplitGroup& Splits, const Fbox& Box, u32 Index, SplitGroup& Candidates)
{
	Candidates.clear();
	if (Extent(Box) > MaxExtent)
	{
		// Oversized splits can absorb contained geometry even across cell boundaries.
		Candidates.insert(Candidates.end(), Splits.begin() + Index + 1, Splits.end());
		return;
	}

	const Cell Center = Cell::FromBox(Box);
	for (int X = Center.X - 1; X <= Center.X + 1; ++X)
	{
		for (int Y = Center.Y - 1; Y <= Center.Y + 1; ++Y)
		{
			for (int Z = Center.Z - 1; Z <= Center.Z + 1; ++Z)
			{
				auto It = Cells.find({X, Y, Z});
				if (It != Cells.end())
				{
					const auto& Indices = It->second;
					for (auto Next = std::upper_bound(Indices.begin(), Indices.end(), Index); Next != Indices.end(); ++Next)
					{
						Candidates.push_back(Splits[*Next]);
					}
				}
			}
		}
	}
}

bool MergePass(SplitGroup& Splits, xr_vector<Fbox>& Bounds, bool LocalOnly)
{
	// Process large hosts before their details. Grid entries are indices in this order.
	const auto LargestFirst = [&](u32 Left, u32 Right)
	{
		const float A = Extent(Bounds[Left]);
		const float B = Extent(Bounds[Right]);
		return A != B ? A > B : Left < Right;
	};
	std::sort(Splits.begin(), Splits.end(), LargestFirst);

	Grid Cells;
	for (u32 Index = 0; Index < Splits.size(); ++Index)
	{
		Cells[Cell::FromBox(Bounds[Splits[Index]])].push_back(Index);
	}

	bool Changed = false;
	SplitGroup Candidates;
	for (u32 Index = 0; Index < Splits.size(); ++Index)
	{
		const u32 Id = Splits[Index];
		auto& Faces = *g_XSplit[Id];
		if (Faces.empty())
		{
			continue;
		}

		auto& Box = Bounds[Id];
		GetCandidates(Cells, Splits, Box, Index, Candidates);
		while (Faces.size() < MergeThreshold)
		{
			u32 Selected = Id;
			Score Best;
			size_t Remaining = 0;
			for (const u32 Candidate : Candidates)
			{
				const auto& Other = *g_XSplit[Candidate];
				if (Other.empty() || Faces.size() + Other.size() > MaxFaces)
				{
					continue;
				}

				Score Cost;
				if (!Evaluate(Box, Bounds[Candidate], LocalOnly, Candidate, Cost))
				{
					continue;
				}
				Candidates[Remaining++] = Candidate;
				if (Selected == Id || Cost < Best)
				{
					Selected = Candidate;
					Best = Cost;
				}
			}
			if (Selected == Id)
			{
				break;
			}

			auto& Source = *g_XSplit[Selected];
			Faces.insert(Faces.end(), Source.begin(), Source.end());
			Source.clear();
			Box.merge(Bounds[Selected]);
			Candidates.resize(Remaining);
			Changed = true;
		}
	}
	return Changed;
}

void MergeGroup(SplitGroup& Splits, xr_vector<Fbox>& Bounds)
{
	while (Splits.size() > 1 && MergePass(Splits, Bounds, false))
	{
		std::erase_if(Splits, [](u32 Id)
					  { return g_XSplit[Id]->size() >= MergeThreshold || g_XSplit[Id]->empty(); });
	}

	// Only residual small splits get the relaxed volume rule. Keep the diameter
	// bound on the whole cluster and never feed it back into ordinary merging.
	std::erase_if(Splits, [&](u32 Id)
				  { return !IsSmall(Id, Bounds[Id]); });
	if (Splits.size() > 1)
	{
		MergePass(Splits, Bounds, true);
	}
}
} // namespace GeometryMerge

void CBuild::xrPhase_MergeGeometry()
{
	using namespace GeometryMerge;

	const auto CountSmall = [](size_t Limit)
	{
		return size_t(std::count_if(g_XSplit.begin(), g_XSplit.end(), [Limit](const vecFace* Split)
									{ return !Split->empty() && Split->size() <= Limit; }));
	};
	const size_t Before = g_XSplit.size();
	const size_t TinyBefore = CountSmall(8);
	const size_t SmallBefore = CountSmall(24);
	xr_vector<Fbox> Bounds(Before);
	xr_map<SplitKey, SplitGroup> ByMaterial;
	for (u32 Id = 0; Id < Before; ++Id)
	{
		const auto& Faces = *g_XSplit[Id];
		if (Faces.empty() || Faces.size() >= MergeThreshold)
		{
			continue;
		}
		auto* First = Faces.front();
		ByMaterial[{First->dwMaterial, First->tc.size(), reinterpret_cast<std::uintptr_t>(First->lmap_layer)}].push_back(Id);
	}

	xr_vector<SplitGroup*> Groups;
	for (auto& [Key, Splits] : ByMaterial)
	{
		if (Splits.size() > 1)
		{
			Groups.push_back(&Splits);
		}
	}

	xrCriticalSection ProgressLock;
	size_t Completed = 0;
	const auto ProcessGroup = [&](size_t Index)
	{
		auto& Splits = *Groups[Index];
		for (u32 Id : Splits)
		{
			Bounds[Id] = GetBounds(*g_XSplit[Id]);
		}
		MergeGroup(Splits, Bounds);
		xrCriticalSectionGuard Guard(ProgressLock);
		Progress(float(++Completed) / float(Groups.size()));
	};
	tbb::parallel_for(size_t(0), Groups.size(), ProcessGroup);

	const auto DeleteEmpty = [](vecFace* Split)
	{
		if (!Split->empty())
		{
			return false;
		}
		xr_delete(Split);
		return true;
	};
	std::erase_if(g_XSplit, DeleteEmpty);
	validate_splits();
	clMsg("* Geometry splits: %zu -> %zu, up to 8 triangles: %zu -> %zu, up to 24: %zu -> %zu", Before, g_XSplit.size(), TinyBefore, CountSmall(8), SmallBefore, CountSmall(24));
	AditionalData("Splits Merged [%u]", u32(g_XSplit.size()));
}
