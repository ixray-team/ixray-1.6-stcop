#include "StdAfx.h"
#include "Build.h"
#include "../Light/xrDeflector.h"
#include "../Mesh/xrFace.h"
#include "xrLC_GlobalData.h"

#include <algorithm>

extern void Detach(vecFace* S);

namespace GeometrySubdivision
{
constexpr float MinGap = c_SS_maxsize / 2.f;

struct Interval
{
	float Lower;
	float Upper;
};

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
	return Box;
}

bool SplitByCenter(const vecFace& Faces, int Axis, float Plane, vecFace& Left, vecFace& Right)
{
	Left.clear();
	Right.clear();
	for (Face* Triangle : Faces)
	{
		Fvector Center;
		Triangle->CalcCenter(Center);
		// Rounding on either of the other two axes must not change sides.
		(Center[Axis] <= Plane ? Left : Right).push_back(Triangle);
	}
	return Left.size() >= c_SS_LowVertLimit && Right.size() >= c_SS_LowVertLimit;
}

bool RetrySplit(const vecFace& Faces, const Fbox& Box, int LongestAxis, bool MoveRight, vecFace& Left, vecFace& Right)
{
	// The first midpoint was already tried. Narrow its search interval before retrying.
	for (int Offset = 0; Offset < 3; ++Offset)
	{
		const int Axis = (LongestAxis + Offset) % 3;
		float Lower = Box.min[Axis];
		float Upper = Box.max[Axis];
		if (Offset == 0)
		{
			(MoveRight ? Lower : Upper) = Upper - (Upper - Lower) * 0.5f;
		}
		for (int Attempt = 0; Attempt < 10 && Lower < Upper; ++Attempt)
		{
			const float Plane = Upper - (Upper - Lower) * 0.5f;
			if (SplitByCenter(Faces, Axis, Plane, Left, Right))
			{
				return true;
			}
			if (Plane == Lower || Plane == Upper)
			{
				break;
			}
			if (Left.size() < c_SS_LowVertLimit)
			{
				Lower = Plane;
			}
			else
			{
				Upper = Plane;
			}
		}
	}
	return false;
}

// Only relax the face limit across empty space. A gap between centroids alone
// could cut a continuous wall or a cable made of long, thin triangles.
bool SplitAtGap(const vecFace& Faces, const Fvector& Size, xr_vector<Interval>& Ranges, vecFace& Left, vecFace& Right)
{
	int BestAxis = -1;
	float Boundary = 0.f;
	float BestGap = 0.f;
	size_t BestBalance = 0;
	for (int Axis = 0; Axis < 3; ++Axis)
	{
		if (Size[Axis] <= c_SS_maxsize)
		{
			continue;
		}

		Ranges.clear();
		Ranges.reserve(Faces.size());
		for (const Face* Triangle : Faces)
		{
			const auto Ends = std::minmax({Triangle->v[0]->P[Axis], Triangle->v[1]->P[Axis], Triangle->v[2]->P[Axis]});
			Ranges.push_back({Ends.first, Ends.second});
		}
		std::sort(Ranges.begin(), Ranges.end(), [](const Interval& A, const Interval& B)
				  { return A.Lower < B.Lower; });

		float Covered = Ranges.front().Upper;
		for (size_t Index = 1; Index < Ranges.size(); ++Index)
		{
			const float Gap = Ranges[Index].Lower - Covered;
			const size_t Balance = std::min(Index, Ranges.size() - Index);
			// Prefer balanced cuts so a row of equally spaced objects splits in logarithmic depth.
			if (Gap >= MinGap && (Balance > BestBalance || (Balance == BestBalance && Gap > BestGap)))
			{
				BestAxis = Axis;
				Boundary = Covered;
				BestGap = Gap;
				BestBalance = Balance;
			}
			Covered = std::max(Covered, Ranges[Index].Upper);
		}
	}
	if (BestAxis < 0)
	{
		return false;
	}

	// Every triangle lies entirely on one side. Preserve the original face order.
	Left.clear();
	Right.clear();
	for (Face* Triangle : Faces)
	{
		(Triangle->v[0]->P[BestAxis] <= Boundary ? Left : Right).push_back(Triangle);
	}
	return !Left.empty() && !Right.empty();
}

void ReplaceDeflector(CDeflector* Original, vecFace& Left, vecFace& Right)
{
	auto& Deflectors = lc_global_data()->g_deflectors();
	const auto It = std::find(Deflectors.begin(), Deflectors.end(), Original);
	if (It != Deflectors.end())
	{
		Deflectors.erase(It);
		xr_delete(Original);
	}

	for (vecFace* Part : {&Left, &Right})
	{
		auto Chart = xr_make_unique<CDeflector>();
		Chart->OA_Place(*Part);
		Chart->OA_Export();
		Deflectors.push_back(Chart.get());
		Chart.release();
	}
}
} // namespace GeometrySubdivision

void CBuild::xrPhase_Subdivide()
{
	using namespace GeometrySubdivision;

	Status("Subdividing in space...");
	vecFace Left, Right;
	xr_vector<Interval> Ranges;
	size_t GapCuts = 0;
	size_t OversizedLeaves = 0;
	const u32 MapLimit = u32(gCompilerMode.LC_sizeLmaps - 2 * gCompilerMode.LC_BORDER);

	// Append children in traversal order. Compact retired parents once at the end.
	for (size_t Index = 0; Index < g_XSplit.size(); ++Index)
	{
		Progress(float(Index) / float(g_XSplit.size()));
		const auto& Faces = *g_XSplit[Index];
		if (Faces.empty())
		{
			xr_delete(g_XSplit[Index]);
			continue;
		}
		if (Faces.size() == 1)
		{
			continue;
		}

		const Fbox Box = GetBounds(Faces);
		Fvector Size;
		Box.getsize(Size);
		const int Axis = Size.x >= Size.y && Size.x >= Size.z ? 0 : (Size.y >= Size.z ? 1 : 2);
		const bool Oversized = Size[Axis] > c_SS_maxsize;
		const bool CanSplitByCenter = Faces.size() >= 2 * c_SS_LowVertLimit;
		if (!Oversized && !CanSplitByCenter)
		{
			continue;
		}
		auto* Deflector = static_cast<CDeflector*>(Faces.front()->pDeflector);
		const bool LargeChart = Deflector && (Deflector->layer.width >= MapLimit || Deflector->layer.height >= MapLimit);
		if (!Oversized && Faces.size() <= c_SS_HighVertLimit && !LargeChart)
		{
			continue;
		}

		const float Midpoint = Box.max[Axis] - Size[Axis] * 0.5f;
		if (!CanSplitByCenter || !SplitByCenter(Faces, Axis, Midpoint, Left, Right))
		{
			// Isolate distant outliers before shifting the plane into dense geometry.
			const bool MoveRight = CanSplitByCenter && Left.size() < c_SS_LowVertLimit;
			if (Oversized && SplitAtGap(Faces, Size, Ranges, Left, Right))
			{
				++GapCuts;
			}
			else if (Faces.size() <= 4 * c_SS_LowVertLimit || !RetrySplit(Faces, Box, Axis, MoveRight, Left, Right))
			{
				OversizedLeaves += Oversized;
				continue;
			}
		}

		if (Deflector)
		{
			ReplaceDeflector(Deflector, Left, Right);
		}
		xr_delete(g_XSplit[Index]);
		for (vecFace* Part : {&Left, &Right})
		{
			Detach(Part);
			auto Child = xr_make_unique<vecFace>(std::move(*Part));
			g_XSplit.push_back(Child.get());
			Child.release();
		}
	}

	std::erase(g_XSplit, nullptr);
	clMsg("* Spatial splits: %zu groups, %zu gap cuts, %zu oversized multi-face groups remaining", g_XSplit.size(), GapCuts, OversizedLeaves);
	validate_splits();
}
