#include "StdAfx.h"
#include "../Build/Build.h"
#include "OGF_Face.h"
#include "../Mesh/xrFace.h"
#include "../../UI/CompilersUI.h"

#include <array>
#include <meshoptimizer.h>

namespace ProgressiveGeometry
{
// A collision here only conservatively protects an extra component.
u64 PositionKey(const Fvector& Point)
{
	const std::hash<float> Hash;
	return (Hash(Point.x) * 1099511628211ull ^ Hash(Point.y)) * 1099511628211ull ^ Hash(Point.z);
}

void SplitPositions::Collect()
{
	for (u32 Id = 0; Id < g_XSplit.size(); ++Id)
	{
		for (const Face* Triangle : *g_XSplit[Id])
		{
			for (const auto* Vertex : Triangle->v)
			{
				auto [It, Inserted] = Owners.try_emplace(PositionKey(Vertex->P), Id);
				if (!Inserted && It->second != Id)
				{
					It->second = u32(-1);
				}
			}
		}
	}
}

bool SplitPositions::IsShared(const Fvector& Position) const
{
	const auto It = Owners.find(PositionKey(Position));
	return It == Owners.end() || It->second == u32(-1);
}

// Only the two far windows may omit isolated details. Their removal
// is limited independently by component diameter and total surface area.
struct Target
{
	float TriangleRatio;
	float RelativeError;
	float MaxError;
	float AreaTolerance;
	float RelativeDiameter;
	float MaxDiameter;
	float DetailBudget;
};

// The renderer samples windows uniformly. Bound the quadric error both
// relative to the visual extent and in world units for large batches.
constexpr Target Targets[] = {
	{0.75f, 0.003f, 0.025f, 0.02f, 0.f, 0.f, 0.f},
	{0.40f, 0.012f, 0.10f, 0.07f, 0.05f, 0.5f, 0.015f},
	{0.15f, 0.035f, 0.25f, 0.1f, 0.10f, 1.2f, 0.04f},
};
constexpr size_t LevelCount = std::size(Targets) + 1;
constexpr u32 Options = meshopt_SimplifyLockBorder;
using Indices = xr_vector<u32>;

struct Attributes
{
	Fvector Normal;
	Fvector2 UV;
	Fvector2 Lightmap;
};

constexpr float Weights[] = {0.05f, 0.05f, 0.05f, 0.1f, 0.1f, 1.f, 1.f};

// On non-manifold meshes an edge may have an opposite but still be
// unbalanced. Preserve these contours as well as ordinary open borders.
template <typename Vertices>
xr_vector<u8> LockBoundaries(const Indices& Full, const Indices& PositionIds, const Vertices& Points, const SplitPositions& Splits, bool Thin)
{
	xr_hash_map<u32, int> Balance;
	Balance.reserve(Full.size());
	for (size_t I = 0; I < Full.size(); I += 3)
	{
		for (size_t J = 0; J < 3; ++J)
		{
			const u32 A = PositionIds[Full[I + J]];
			const u32 B = PositionIds[Full[I + (J + 1) % 3]];
			const u32 Key = (std::min(A, B) << 16) | std::max(A, B);
			Balance[Key] += A < B ? 1 : -1;
		}
	}

	xr_vector<u8> Locks(PositionIds.size(), 0);
	for (const auto& [Key, Value] : Balance)
	{
		if (Value != 0)
		{
			Locks[Key >> 16] = meshopt_SimplifyVertex_Lock;
			Locks[Key & 0xffff] = meshopt_SimplifyVertex_Lock;
		}
	}

	// Open ends of a free-standing round bar can have no interior
	// vertices. Unlock only small, smooth loops, never a cut between
	// batches. Meshoptimizer still handles seams and error limits.
	if (Thin)
	{
		xr_vector<Indices> Neighbours(Points.size());
		for (const auto& [Key, Value] : Balance)
		{
			if (Value != 0)
			{
				const u32 A = Key >> 16;
				const u32 B = Key & 0xffff;
				Neighbours[A].push_back(B);
				Neighbours[B].push_back(A);
				if (std::abs(Value) > 1)
				{
					Neighbours[A].push_back(A);
					Neighbours[B].push_back(B);
				}
			}
		}
		xr_vector<u8> Seen(Points.size(), 0);
		for (u32 Start = 0; Start < Points.size(); ++Start)
		{
			if (Seen[Start] || Neighbours[Start].size() != 2)
			{
				continue;
			}
			Indices Ring;
			u32 Previous = Start;
			u32 Id = Start;
			float Length = 0.f;
			while (!Seen[Id] && Neighbours[Id].size() == 2)
			{
				Seen[Id] = 1;
				const auto& Point = Points[Id].P;
				const auto& Adjacent = Neighbours[Id];
				Fvector A, B;
				A.sub(Points[Adjacent[0]].P, Point);
				B.sub(Points[Adjacent[1]].P, Point);
				if (Splits.IsShared(Point) || A.dotproduct(B) >= -0.3f * A.magnitude() * B.magnitude())
				{
					break;
				}
				Ring.push_back(Id);
				const u32 Next = Adjacent[0] == Previous ? Adjacent[1] : Adjacent[0];
				Length += std::sqrt(Point.distance_to_sqr(Points[Next].P));
				Previous = Id;
				Id = Next;
			}
			if (Id == Start && Ring.size() >= 6 && Length <= 0.35f)
			{
				for (u32 Vertex : Ring)
				{
					Locks[Vertex] = 0;
				}
			}
		}
	}
	return Locks;
}

template <typename Vertices>
double TriangleArea(const Vertices& Points, const Indices& List, size_t I)
{
	const auto& A = Points[List[I]].P;
	Fvector AB, AC, Cross;
	AB.sub(Points[List[I + 1]].P, A);
	AC.sub(Points[List[I + 2]].P, A);
	return 0.5 * Cross.crossproduct(AB, AC).magnitude();
}

// A visual can contain only part of a connected surface. Its apparent
// islands may continue across lightmap, material or spatial splits.
class DetailFilter
{
	struct Part
	{
		Fbox Bounds;
		double Area = 0;
		bool Protected = false;
		Part()
		{
			Bounds.invalidate();
		}
	};

	Indices Parent;
	xr_vector<Part> Parts;
	Indices Candidates;
	Indices Supports;
	xr_vector<u8> Present;
	xr_vector<u8> Removed;

	u32 Root(u32 Id)
	{
		while (Parent[Id] != Id)
		{
			Parent[Id] = Parent[Parent[Id]];
			Id = Parent[Id];
		}
		return Id;
	}

public:
	template <typename Vertices>
	DetailFilter(const Vertices& Points, const Indices& Full, const SplitPositions& Splits, xr_vector<u8>& Locks, Indices&& PositionIds)
		: Parent(std::move(PositionIds)), Parts(Points.size()), Present(Points.size()), Removed(Points.size(), 0)
	{
		for (size_t I = 0; I < Full.size(); I += 3)
		{
			const u32 A = Root(Full[I]);
			Parent[Root(Full[I + 1])] = A;
			Parent[Root(Full[I + 2])] = A;
		}

		// Preserve the support points of the original hull along axes,
		// face diagonals and space diagonals (both signs).
		static const Fvector Directions[] = {
			{1, 0, 0},
			{0, 1, 0},
			{0, 0, 1},
			{1, 1, 0},
			{1, -1, 0},
			{1, 0, 1},
			{1, 0, -1},
			{0, 1, 1},
			{0, 1, -1},
			{1, 1, 1},
			{-1, 1, 1},
			{1, -1, 1},
			{1, 1, -1},
		};
		for (const auto& Direction : Directions)
		{
			u32 Min = Full.front();
			u32 Max = Min;
			float Low = Points[Min].P.dotproduct(Direction);
			float High = Low;
			for (u32 Id = 0; Id < Points.size(); ++Id)
			{
				const float Projection = Points[Id].P.dotproduct(Direction);
				if (Projection < Low)
				{
					Min = Id;
					Low = Projection;
				}
				if (Projection > High)
				{
					Max = Id;
					High = Projection;
				}
			}
			Supports.push_back(Min);
			Supports.push_back(Max);
			Locks[Min] = Locks[Max] = meshopt_SimplifyVertex_Lock;
			Parts[Root(Min)].Protected = Parts[Root(Max)].Protected = true;
		}

		for (u32 Id = 0; Id < Points.size(); ++Id)
		{
			const u32 Group = Root(Id);
			Parent[Id] = Group;
			auto& Part = Parts[Group];
			Part.Bounds.modify(Points[Id].P);
			Part.Protected = Part.Protected || Splits.IsShared(Points[Id].P);
		}
		for (size_t I = 0; I < Full.size(); I += 3)
		{
			Parts[Parent[Full[I]]].Area += TriangleArea(Points, Full, I);
		}
		for (u32 Id = 0; Id < Points.size(); ++Id)
		{
			if (Parent[Id] == Id && !Parts[Id].Protected && Parts[Id].Area > 0)
			{
				Candidates.push_back(Id);
			}
		}
		const auto SmallerArea = [&](u32 Left, u32 Right)
		{
			const double A = Parts[Left].Area;
			const double B = Parts[Right].Area;
			return A != B ? A < B : Left < Right;
		};
		std::sort(Candidates.begin(), Candidates.end(), SmallerArea);
	}

	// A simplifier may discard an entire thin component, even with
	// pruning disabled. Reject that LOD unless we selected it explicitly.
	bool PreservesShape(const Indices& Output, const Indices& Input)
	{
		std::fill(Present.begin(), Present.end(), 0);
		for (u32 Id : Output)
		{
			Present[Id] = 1;
		}
		for (u32 Id : Supports)
		{
			if (!Present[Id])
			{
				return false;
			}
		}
		for (u32 Id : Output)
		{
			Present[Parent[Id]] = 1;
		}
		for (size_t I = 0; I < Input.size(); I += 3)
		{
			if (!Present[Parent[Input[I]]])
			{
				return false;
			}
		}
		return true;
	}

	// A small wire can disappear or shrink even when total surface area
	// barely changes. Compare the bounds and area of each surviving island.
	template <typename Vertices>
	bool PreservesSpans(const Vertices& Points, const Indices& Output, float Tolerance, float MaxShift) const
	{
		xr_vector<Part> Reduced(Parts.size());
		for (size_t I = 0; I < Output.size(); I += 3)
		{
			const u32 Id = Parent[Output[I]];
			auto& Current = Reduced[Id];
			for (size_t Corner = 0; Corner < 3; ++Corner)
			{
				const u32 Vertex = Output[I + Corner];
				if (Parent[Vertex] != Id)
				{
					return false;
				}
				Current.Bounds.modify(Points[Vertex].P);
			}
			const double Area = TriangleArea(Points, Output, I);
			if (!(Area > 0))
			{
				return false;
			}
			Current.Area += Area;
		}
		for (size_t Id = 0; Id < Parts.size(); ++Id)
		{
			const auto& Before = Parts[Id];
			const auto& After = Reduced[Id];
			if (Before.Area > 0 && (std::abs(Before.Area - After.Area) > Tolerance * Before.Area ||
				Before.Bounds.min.distance_to_sqr(After.Bounds.min) > MaxShift * MaxShift ||
				Before.Bounds.max.distance_to_sqr(After.Bounds.max) > MaxShift * MaxShift))
			{
				return false;
			}
		}
		return true;
	}

	void Filter(Indices& Result, const Indices& Full, float Diameter, double Budget)
	{
		// Keep details removed by earlier levels out of all coarser levels.
		for (u32 Id : Candidates)
		{
			if (Removed[Id])
			{
				Budget -= Parts[Id].Area;
			}
		}
		for (u32 Id : Candidates)
		{
			const auto& Part = Parts[Id];
			if (Removed[Id])
			{
				continue;
			}
			if (Part.Area > Budget)
			{
				break;
			}
			if (Part.Bounds.min.distance_to_sqr(Part.Bounds.max) <= Diameter * Diameter)
			{
				Removed[Id] = 1;
				Budget -= Part.Area;
			}
		}
		Result.clear();
		for (size_t I = 0; I < Full.size(); I += 3)
		{
			if (!Removed[Parent[Full[I]]])
			{
				Result.insert(Result.end(), Full.begin() + I, Full.begin() + I + 3);
			}
		}
	}
};

// Adjacent windows can address the same run of unchanged triangles.
// Match ordered indices, including multiplicities, so winding and seams survive.
size_t ShareTriangles(Indices& Fine, Indices& Coarse, size_t VertexCount)
{
	const auto Key = [](const Indices& List, size_t I)
	{
		return (u64(List[I]) << 32) | (u64(List[I + 1]) << 16) | List[I + 2];
	};

	xr_hash_map<u64, u32> Remaining;
	Remaining.reserve(Coarse.size() / 3);
	for (size_t I = 0; I < Coarse.size(); I += 3)
	{
		++Remaining[Key(Coarse, I)];
	}

	Indices Left, Shared, Right;
	Left.reserve(Fine.size());
	Shared.reserve(Coarse.size());
	for (size_t I = 0; I < Fine.size(); I += 3)
	{
		auto It = Remaining.find(Key(Fine, I));
		const bool Match = It != Remaining.end() && It->second;
		if (Match)
		{
			--It->second;
		}
		auto& Part = Match ? Shared : Left;
		Part.insert(Part.end(), Fine.begin() + I, Fine.begin() + I + 3);
	}
	if (Shared.size() < Coarse.size() / 8 || Shared.size() < 48)
	{
		return 0;
	}

	Right.reserve(Coarse.size() - Shared.size());
	for (size_t I = 0; I < Coarse.size(); I += 3)
	{
		auto& Count = Remaining.at(Key(Coarse, I));
		if (Count)
		{
			--Count;
			Right.insert(Right.end(), Coarse.begin() + I, Coarse.begin() + I + 3);
		}
	}

	// Keep the original layout if separating the runs hurts vertex reuse.
	const auto Cost = [VertexCount](const Indices& List)
	{
		return meshopt_analyzeVertexCache(List.data(), List.size(), VertexCount, 16, 0, 0).vertices_transformed;
	};
	const size_t Overlap = Shared.size();
	Left.insert(Left.end(), Shared.begin(), Shared.end());
	Shared.insert(Shared.end(), Right.begin(), Right.end());
	if (Cost(Left) > Cost(Fine) * 1.02f || Cost(Shared) > Cost(Coarse) * 1.02f)
	{
		return 0;
	}
	Fine.swap(Left);
	Coarse.swap(Shared);
	return Overlap;
}

// Small batches of wires and slats often contain more long, narrow
// triangles than compact ones. Texture and shader names are irrelevant.
bool IsThinBatch(const vecOGF_V& Vertices, const vecOGF_F& Faces)
{
	if (Faces.size() < 48)
	{
		return false;
	}
	size_t Thin = 0;
	for (const auto& Face : Faces)
	{
		if (Face.v[0] >= Vertices.size() || Face.v[1] >= Vertices.size() || Face.v[2] >= Vertices.size())
		{
			return false;
		}
		const auto& A = Vertices[Face.v[0]].P;
		const auto& B = Vertices[Face.v[1]].P;
		const auto& C = Vertices[Face.v[2]].P;
		const float LengthSq = std::max({A.distance_to_sqr(B), B.distance_to_sqr(C), C.distance_to_sqr(A)});
		Fvector AB, AC, Cross;
		AB.sub(B, A);
		AC.sub(C, A);
		const float TwiceArea = Cross.crossproduct(AB, AC).magnitude();
		if (TwiceArea > 0.f && TwiceArea <= 0.24f * LengthSq && TwiceArea * TwiceArea <= 0.25f * 0.25f * LengthSq)
		{
			++Thin;
		}
	}
	return Thin * 2 >= Faces.size();
}

template <typename Vertices>
class Mesh
{
	using Container = OGF::ogf_container<Vertices>;
	Container& Source;
	std::array<Indices, LevelCount> Levels;
	std::array<FSlideWindow, LevelCount> Windows{};
	Vertices OrderedVertices;
	vecOGF_F OrderedFaces;

	double SurfaceArea(const Indices& List) const
	{
		const auto& Points = Source.vertices;
		double Area = 0;
		for (size_t I = 0; I < List.size(); I += 3)
		{
			Area += TriangleArea(Points, List, I);
		}
		return Area;
	}

public:
	explicit Mesh(Container& Input)
		: Source(Input) {}

	bool Generate(const SplitPositions& Splits, bool Thin = false)
	{
		const auto& Points = Source.vertices;
		if (Points.empty() || Points.size() > u16(-1) || Source.faces.empty() || Source.faces.size() > u16(-1))
		{
			return false;
		}

		auto& Full = Levels.front();
		Full.reserve(Source.faces.size() * 3);
		for (const auto& Face : Source.faces)
		{
			for (u16 Index : Face.v)
			{
				if (Index >= Points.size())
				{
					return false;
				}
				Full.push_back(Index);
			}
		}

		const float* Positions = &Points.front().P.x;
		constexpr size_t Stride = sizeof(typename Vertices::value_type);
		const float Extent = meshopt_simplifyScale(Positions, Points.size(), Stride);
		if (!(Extent > EPS_S) || !std::isfinite(Extent))
		{
			return false;
		}

		xr_vector<Attributes> Channels;
		if constexpr (std::is_same_v<Vertices, vecOGF_V>)
		{
			Channels.reserve(Points.size());
			for (const auto& Vertex : Points)
			{
				if (Vertex.UV.empty())
				{
					return false;
				}
				Channels.push_back({Vertex.N, Vertex.UV[0], Vertex.UV.size() > 1 ? Vertex.UV[1] : Fvector2{}});
			}
		}

		Indices PositionIds(Points.size());
		meshopt_generatePositionRemap(PositionIds.data(), Positions, Points.size(), Stride);
		auto Locks = LockBoundaries(Full, PositionIds, Points, Splits, Thin);
		if (Thin)
		{
			for (u32 Id = 0; Id < Points.size(); ++Id)
			{
				// Permit normal splits on narrow strips, but protect both UV channels.
				if constexpr (std::is_same_v<Vertices, vecOGF_V>)
				{
					const auto& A = Channels[Id];
					const auto& B = Channels[PositionIds[Id]];
					if (A.UV.x != B.UV.x || A.UV.y != B.UV.y || A.Lightmap.x != B.Lightmap.x || A.Lightmap.y != B.Lightmap.y)
					{
						Locks[PositionIds[Id]] |= meshopt_SimplifyVertex_Protect;
						Locks[Id] |= meshopt_SimplifyVertex_Protect;
					}
				}
				if (Splits.IsShared(Points[Id].P))
				{
					Locks[PositionIds[Id]] = meshopt_SimplifyVertex_Lock;
				}
			}
		}
		DetailFilter Islands(Points, Full, Splits, Locks, std::move(PositionIds));
		Indices Filtered;
		const double FullArea = SurfaceArea(Full);
		const float* Values = Channels.empty() ? nullptr : &Channels.front().Normal.x;
		const size_t ChannelCount = Channels.empty() ? 0 : std::size(Weights);

		// Simplify from LOD0 each time so errors do not accumulate. Keep
		// attribute seams and open edges, including boundaries between visuals.
		size_t Previous = Full.size();
		for (size_t Index = 1; Index < LevelCount; ++Index)
		{
			const auto& Goal = Targets[Index - 1];
			if (Thin && Index == 1)
			{
				continue;
			}
			if (!Thin && Goal.DetailBudget > 0)
			{
				Islands.Filter(Filtered, Full, std::min(Extent * Goal.RelativeDiameter, Goal.MaxDiameter), FullArea * Goal.DetailBudget);
			}
			const auto& Input = Filtered.empty() ? Full : Filtered;
			const size_t Count = size_t(Input.size() / 3 * Goal.TriangleRatio) * 3;
			float Error = std::min(Goal.RelativeError, Goal.MaxError / Extent);
			if (Thin)
			{
				Error = std::min(Error, (Index == 2 ? 0.012f : 0.035f) / Extent);
			}
			const u32 Attempts = Thin ? 12 : (Index == 1 ? 3 : 5);
			const float Decay = Thin ? 0.74f : (Index == 1 ? 0.5f : 0.6f);
			auto& Output = Levels[Index];
			// A small quadric error alone can still flatten thin surfaces.
			// Retry with a tighter tolerance before reusing the last window.
			for (u32 Attempt = 0; Attempt < Attempts; ++Attempt, Error *= Decay)
			{
				Output.resize(Input.size());
				const size_t Size = meshopt_simplifyWithAttributes(Output.data(), Input.data(), Input.size(), Positions, Points.size(), Stride, Values, sizeof(Attributes), Weights, ChannelCount, Locks.data(), Count, Error, Thin ? u32(meshopt_SimplifyPermissive) : Options);
				if (Size >= Previous || Previous - Size < std::max(size_t(12), Full.size() / (Index == 1 ? 50 : 150)))
				{
					Output.clear();
					break;
				}

				Output.resize(Size);
				if (Size && std::abs(SurfaceArea(Output) - FullArea) <= Goal.AreaTolerance * FullArea &&
					Islands.PreservesShape(Output, Input) &&
					(!Thin || Islands.PreservesSpans(Points, Output, Goal.AreaTolerance, Index == 2 ? 0.012f : 0.035f)))
				{
					Previous = Size;
					break;
				}
				Output.clear();
			}
		}
		return true;
	}

	bool MeetsThreshold(float Reduction) const
	{
		for (size_t Index = 1; Index < LevelCount; ++Index)
		{
			if (!Levels[Index].empty() && Levels[Index].size() <= Levels.front().size() * (1.f - Reduction))
			{
				return true;
			}
		}
		return false;
	}

	void Pack()
	{
		// Number vertices from coarse to fine. Every window can then draw a
		// prefix of the same VB. Offsets in the IB are measured in indices.
		const auto& Points = Source.vertices;
		xr_vector<u32> Remap(Points.size(), u32(-1));
		OrderedVertices.reserve(Points.size());
		for (size_t Index = LevelCount; Index-- > 0;)
		{
			auto& List = Levels[Index];
			if (List.empty())
			{
				continue;
			}

			meshopt_optimizeVertexCache(List.data(), List.data(), List.size(), Points.size());
			for (auto& Id : List)
			{
				auto& NewId = Remap[Id];
				if (NewId == u32(-1))
				{
					NewId = u32(OrderedVertices.size());
					OrderedVertices.push_back(Points[Id]);
				}
				Id = NewId;
			}
			Windows[Index].num_verts = u16(OrderedVertices.size());
		}

		std::array<size_t, LevelCount> Overlaps{};
		size_t Previous = LevelCount;
		for (size_t Index = 0; Index < LevelCount; ++Index)
		{
			if (Levels[Index].empty())
			{
				continue;
			}
			if (Previous < LevelCount)
			{
				Overlaps[Index] = ShareTriangles(Levels[Previous], Levels[Index], Points.size());
			}
			Previous = Overlaps[Index] ? LevelCount : Index;
		}

		for (size_t Index = 0; Index < LevelCount; ++Index)
		{
			const auto& List = Levels[Index];
			if (List.empty())
			{
				Windows[Index] = Windows[Index - 1];
				continue;
			}

			Windows[Index].offset = u32(OrderedFaces.size() * 3 - Overlaps[Index]);
			Windows[Index].num_tris = u16(List.size() / 3);
			for (size_t I = Overlaps[Index]; I < List.size(); I += 3)
			{
				OrderedFaces.push_back({{u16(List[I]), u16(List[I + 1]), u16(List[I + 2])}});
			}
		}
		Source.m_SWI.sw = xr_alloc<FSlideWindow>(LevelCount);
	}

	void Commit()
	{
		std::copy(Windows.begin(), Windows.end(), Source.m_SWI.sw);
		Source.m_SWI.count = u32(LevelCount);
		Source.vertices.swap(OrderedVertices);
		Source.faces.swap(OrderedFaces);
	}
};
} // namespace ProgressiveGeometry

void OGF::MakeProgressive(float MetricLimit, const ProgressiveGeometry::SplitPositions& Splits)
{
	if (!gCompilerMode.LC_OGF_PROGRESSIVE || g_params().m_quality == ebqDraft || progressive_test())
	{
		return;
	}

	// Retain the normal policy for large visuals. Small thin batches only
	// pay for SWI data when the far windows have a meaningful reduction.
	const bool Thin = data.faces.size() < c_PM_FaceLimit * 4;
	if (Thin && !ProgressiveGeometry::IsThinBatch(data.vertices, data.faces))
	{
		return;
	}
	if (Thin)
	{
		MetricLimit = std::max(MetricLimit, 0.08f);
	}
	ProgressiveGeometry::Mesh<vecOGF_V> Main(data);
	ProgressiveGeometry::Mesh<vec_XV> Fast(fast_path_data);
	const bool HasFast = !fast_path_data.faces.empty();
	if (!Main.Generate(Splits, Thin) || (HasFast && !Fast.Generate(Splits, Thin)))
	{
		return;
	}
	if (!Main.MeetsThreshold(MetricLimit) && !(HasFast && Fast.MeetsThreshold(MetricLimit)))
	{
		return;
	}

	// MT_PROGRESSIVE requires a valid SWI for every present stream, even
	// when only the shadow mesh can be simplified.
	Main.Pack();
	if (HasFast)
	{
		Fast.Pack();
	}
	Main.Commit();
	if (HasFast)
	{
		Fast.Commit();
	}
}
