#include "StdAfx.h"
#include "Build.h"

#include "xrPhase_MergeLM_Surface.h"
#include "../Light/xrDeflector.h"
#include "xrLC_GlobalData.h"
#include "../Light/Lightmap.h"
#include "../../UI/CompilersUI.h"
#include <tuple>

#include "../Mesh/xrFace.h"
#include "../Mesh/face_smoth_flags.h"

extern CompilersMode gCompilerMode;

namespace LightmapStitch
{
struct Edge
{
	lm_layer* Layer;
	Face* Owner;
	u16 Index;
	Fvector2 UV[2];

	auto Key() const
	{
		const auto& A = Owner->v[Index]->P;
		const auto& B = Owner->v[(Index + 1) % 3]->P;
		auto Left = std::tie(A.x, A.y, A.z);
		auto Right = std::tie(B.x, B.y, B.z);
		return Left < Right ? std::make_pair(Left, Right) : std::make_pair(Right, Left);
	}
};

bool Compatible(const Edge& A, const Edge& B)
{
	if (A.Layer == B.Layer || A.Owner->dwMaterial != B.Owner->dwMaterial ||
		!do_connect_faces_by_faces_edge_flags(A.Owner->sm_group, B.Owner->sm_group, A.Index, B.Index))
	{
		return false;
	}
	for (int I = 0; I < 2; ++I)
	{
		const auto* L = A.Owner->v[(A.Index + I) % 3];
		const auto* R = B.Owner->v[(B.Index + 1 - I) % 3];
		if (L->P.x != R->P.x || L->P.y != R->P.y || L->P.z != R->P.z || L->N.dotproduct(R->N) < 0.9999f)
		{
			return false;
		}
	}
	return true;
}

struct Constraint
{
	s16* Values[8];
	float Weights[8];
	int Count = 0;
	float Delta = 0.f;
	float Norm = 0.f;

	bool Sample(const Edge& Side, float T, float Sign)
	{
		auto& Layer = *Side.Layer;
		const int Width = Layer.width + 2 * gCompilerMode.LC_BORDER;
		const int Height = Layer.height + 2 * gCompilerMode.LC_BORDER;
		Fvector2 P;
		P.lerp(Side.UV[0], Side.UV[1], T);
		const int X = iFloor(P.x);
		const int Y = iFloor(P.y);
		for (int J = 0; J < 4; ++J)
		{
			const int U = X + (J & 1);
			const int V = Y + (J >> 1);
			const float Weight = Sign * (1.f - std::abs(P.x - U)) * (1.f - std::abs(P.y - V));
			if (Weight == 0.f)
			{
				continue;
			}
			const int Offset = V * Width + U;
			if (U < 0 || V < 0 || U >= Width || V >= Height || Layer.marker[Offset] < 254 - gCompilerMode.LC_BORDER)
			{
				return false;
			}
			auto& Value = Layer.surface[Offset].h._value;
			Values[Count] = &Value;
			Weights[Count++] = Weight;
			Delta += Weight * Value;
			Norm += Weight * Weight;
		}
		return true;
	}

	void Project()
	{
		// Relax the bilinear equality constraint. Leave direct light and shadow masks intact.
		const float Scale = -0.65f * Delta / Norm;
		for (int I = 0; I < Count; ++I)
		{
			auto& Value = *Values[I];
			Value = s16(std::clamp(iFloor(Value + Scale * Weights[I] + 0.5f), 0, 32767));
		}
	}
};

void Run(const vecDefl& Charts)
{
	if (strstr(Core.Params, "-no_lm_stitch"))
	{
		return;
	}
	const u32 Border = gCompilerMode.LC_BORDER;
	const u32 Size = gCompilerMode.LC_sizeLmaps;
	xr_vector<Edge> Edges;
	xr_vector<UVtri> Tris;
	size_t Count = 0;
	for (auto* Chart : Charts)
	{
		Count += Chart->UVpolys.size();
	}
	Edges.reserve(3 * Count);
	for (auto* Chart : Charts)
	{
		auto& Layer = Chart->layer;
		if (Layer.width == 0 || Layer.height == 0 || Layer.Area() != Layer.surface.size() || Layer.Area() != Layer.marker.size())
		{
			continue;
		}
		Chart->RemapUV(Tris, Border, Border, Layer.width, Layer.height, Size, Size, false);
		for (auto& Tri : Tris)
		{
			for (auto& UV : Tri.uv)
			{
				// Match packed lightmap coordinates in local texel space.
				UV.x = iFloor(UV.x * 32768.f) * (Size / 32768.f) - 0.5f;
				UV.y = iFloor(UV.y * 32768.f) * (Size / 32768.f) - 0.5f;
			}
			for (u16 I = 0; I < 3; ++I)
			{
				Edges.push_back(Edge{&Layer, Tri.owner, I, {Tri.uv[I], Tri.uv[(I + 1) % 3]}});
			}
		}
	}
	std::sort(Edges.begin(), Edges.end(), [](const Edge& A, const Edge& B) { return A.Key() < B.Key(); });
	xr_vector<size_t> Seams;
	for (size_t I = 0, End = 0; I < Edges.size(); I = End)
	{
		End = I + 1;
		while (End < Edges.size() && Edges[End].Key() == Edges[I].Key())
		{
			++End;
		}
		if (End == I + 2 && Compatible(Edges[I], Edges[I + 1]))
		{
			Seams.push_back(I);
		}
	}
	constexpr int Iterations = 4;
	for (int Pass = 0; Pass <= Iterations + 1; ++Pass)
	{
		double Error = 0;
		size_t Samples = 0;
		for (const auto I : Seams)
		{
			const auto& A = Edges[I];
			const auto& B = Edges[I + 1];
			const float Length = std::max(A.UV[0].distance_to(A.UV[1]), B.UV[0].distance_to(B.UV[1]));
			const int Steps = std::max(1, iCeil(Length * 2.f));
			for (int J = 0; J <= Steps; ++J)
			{
				const float T = float(J) / Steps;
				Constraint Pair;
				if (Pair.Sample(A, T, 1.f) && Pair.Sample(B, 1.f - T, -1.f))
				{
					if (Pass > 0 && Pass <= Iterations)
					{
						Pair.Project();
					}
					Error += std::abs(Pair.Delta);
					++Samples;
				}
			}
		}
		if (Pass == 0 || Pass > Iterations)
		{
			clMsg("* LM stitch %s: %zu seams, %zu samples, mean hemi delta %.6f", Pass ? "after" : "before", Seams.size(), Samples, Samples ? Error * 16.0 / (32767.0 * Samples) : 0.0);
		}
	}
}
}

namespace LightmapMerge
{
using Charts = vecDefl;

bool ByHeight(const CDeflector* Left, const CDeflector* Right)
{
	return Left->layer.height < Right->layer.height;
}

// Use the same shelf layout for page counting and capture. A new row must
// start with its own height, even when the previous row had taller charts.
class ShelfLayout
{
	const u32 Padding = 2 * gCompilerMode.LC_BORDER;
	const u32 Start = Padding + Gap;
	const u32 Size = gCompilerMode.LC_sizeLmaps;
	u32 X = Start;
	u32 Y = Start;
	u32 RowHeight = 0;
	// Only used with non-increasing heights. Every existing row is tall
	// enough, so its remaining width alone determines whether it fits.
	xr_multimap<u32, u32> OpenRows;
	const bool BestFit;

public:
	static constexpr u32 Gap = 2;

	explicit ShelfLayout(bool UseBestFit) : BestFit(UseBestFit) {}

	bool Place(CDeflector* Chart, CLightmap* Page)
	{
		const u32 Width = Chart->layer.width + Padding;
		const u32 Height = Chart->layer.height + Padding;
		if (BestFit)
		{
			auto Row = OpenRows.lower_bound(Width);
			u32 Left = Start;
			u32 Top = Y;
			if (Row != OpenRows.end())
			{
				Left = Size - Row->first;
				Top = Row->second;
				OpenRows.erase(Row);
			}
			else
			{
				if (Left + Width > Size || Top + Height > Size)
				{
					return false;
				}
				Y += Height + Gap;
			}
			if (Left + Width + Gap < Size)
			{
				OpenRows.emplace(Size - Left - Width - Gap, Top);
			}
			if (Page)
			{
				Page->Capture(Chart, Left, Top, Width, Height, false);
			}
			return true;
		}
		if (X != Start && X + Width > Size - 32)
		{
			X = Start;
			Y += RowHeight + Gap;
			RowHeight = 0;
		}
		if (X + Width > Size || Y + Height > Size)
		{
			return false;
		}

		if (Page)
		{
			Page->Capture(Chart, X, Y, Width, Height, false);
		}
		RowHeight = std::max(RowHeight, Height);
		X += Width + Gap;
		return true;
	}
};

// A page break is part of the plan. Letting a few charts from the next
// material spill into unused space would create a second draw for it.
struct PagePlan
{
	xr_vector<size_t> Ends;
	size_t Bindings = 0;
	bool BestFit = false;

	auto Cost() const
	{
		return std::pair{Ends.size(), Bindings};
	}
};

u64 Footprint(const CDeflector* Chart)
{
	const u32 Margin = 2 * gCompilerMode.LC_BORDER + ShelfLayout::Gap;
	return u64(Chart->layer.width + Margin) * (Chart->layer.height + Margin);
}

PagePlan PlanPages(Charts& Layer, bool BestFit = false)
{
	PagePlan Plan;
	Plan.BestFit = BestFit;
	xr_vector<size_t> LastPage(pBuild->materials().size(), 0);

	for (size_t Begin = 0; Begin < Layer.size();)
	{
		size_t End = Layer.size();
		if (BestFit)
		{
			// Partition the spatially sorted stream before height sorting.
			// Estimate with gutters included, then check every actual shelf.
			const u64 Capacity = u64(gCompilerMode.LC_sizeLmaps) * gCompilerMode.LC_sizeLmaps;
			u64 Area = 0;
			End = Begin;
			do
			{
				Area += Footprint(Layer[End++]);
			} while (End < Layer.size() && Area < Capacity);
			std::stable_sort(Layer.begin() + Begin, Layer.begin() + End, [](const CDeflector* A, const CDeflector* B)
							 { return ByHeight(B, A); });
		}

		ShelfLayout Layout(BestFit);
		const size_t Page = Plan.Ends.size() + 1;
		size_t Next = Begin;
		while (Next < End && Layout.Place(Layer[Next], nullptr))
		{
			auto& Last = LastPage[Layer[Next]->GetBaseMaterial()];
			if (Last != Page)
			{
				Last = Page;
				++Plan.Bindings;
			}
			++Next;
		}
		CHECK_OR_EXIT(Next != Begin, "Lightmap chart does not fit on an empty page");
		Plan.Ends.push_back(Next);
		Begin = Next;
	}
	return Plan;
}

PagePlan OrderCharts(Charts& Layer, bool Fast)
{
	// The chart sphere is in world space. Keep charts of the same material
	// close in the input stream, independent of their orientation and area.
	using SortKey = std::tuple<u32, u16, u16, int, int, int>;
	xr_vector<std::pair<SortKey, CDeflector*>> Ordered;
	Ordered.reserve(Layer.size());
	for (auto* Chart : Layer)
	{
		constexpr float CellSize = c_SS_maxsize / 2.f;
		const auto Material = Chart->GetBaseMaterial();
		const auto& Info = pBuild->materials()[Material];
		const auto& P = Chart->Sphere.P;
		const SortKey Key{Info.internal_max_area, Info.sector, Material, iFloor(P.x / CellSize), iFloor(P.z / CellSize), iFloor(P.y / CellSize)};
		Ordered.emplace_back(Key, Chart);
	}
	std::stable_sort(Ordered.begin(), Ordered.end(), [](const auto& A, const auto& B)
					 { return A.first > B.first; });
	std::transform(Ordered.begin(), Ordered.end(), Layer.begin(), [](const auto& Entry)
				   { return Entry.second; });

	Charts SpatialOrder;
	if (Fast)
	{
		SpatialOrder = Layer;
	}

	// Limit size sorting to a fraction of a page. A global size sort would
	// separate small charts from their neighbours across multiple atlases.
	const u32 Budget = u32(gCompilerMode.LC_sizeLmaps) * gCompilerMode.LC_sizeLmaps / 4;
	for (auto Begin = Layer.begin(); Begin != Layer.end();)
	{
		auto End = Begin;
		u32 Area = 0;
		do
		{
			Area += (*End)->layer.Area();
			++End;
		} while (End != Layer.end() && Area < Budget);

		if (Fast)
		{
			std::stable_sort(Begin, End, ByHeight);
		}
		else
		{
			std::stable_sort(Begin, End, [](CDeflector* A, CDeflector* B)
							 { return A->layer.Area() > B->layer.Area(); });
		}
		Begin = End;
	}

	if (!Fast)
	{
		return {};
	}

	auto Best = PlanPages(Layer);
	if (Best.Ends.size() <= 1)
	{
		return Best;
	}
	Charts HeightOrder = SpatialOrder;
	std::stable_sort(HeightOrder.begin(), HeightOrder.end(), ByHeight);
	auto Dense = PlanPages(HeightOrder);
	if (Dense.Cost() < Best.Cost())
	{
		Layer.swap(HeightOrder);
		Best = std::move(Dense);
	}

	auto Local = PlanPages(SpatialOrder, true);
	clMsg("* Lightmap plans (pages, material/page pairs): baseline (%zu, %zu), local (%zu, %zu)", Best.Ends.size(), Best.Bindings, Local.Ends.size(), Local.Bindings);
	if (Local.Cost() < Best.Cost())
	{
		Layer.swap(SpatialOrder);
		Best = std::move(Local);
	}
	return Best;
}

void PackCompact(Charts& Layer, CLightmap* Page)
{
	placer_perpixel._InitSurface();
	xrCriticalSection CaptureLock;
	xr_atomic_u32 CurrentIndex = 0;
	xr_atomic_u32 Errors = 0;
	const size_t Workers = std::max(1, gCompilerMode.ThreadsPerWork);
	const auto PackCharts = [&](size_t)
	{
		while (true)
		{
			const u32 Index = CurrentIndex.fetch_add(1);
			if (Index >= Layer.size() || Errors.load() > 1024)
			{
				break;
			}

			auto* Chart = Layer[Index];
			auto& Pixels = Chart->layer;
			if (Errors.load() > 256 && Pixels.Area() > 4)
			{
				continue;
			}

			L_rect Rect;
			if (placer_perpixel.rect_place_full(Rect, &Pixels))
			{
				xrCriticalSectionGuard Guard(CaptureLock);
				Page->Capture(Chart, Rect.a.x, Rect.a.y, Rect.SizeX(), Rect.SizeY(), false);
				Chart->bMerged = true;
				Chart->clear_memory();
			}
			else if (Pixels.Area() < 128)
			{
				++Errors;
			}

			if (Index % 16 == 0)
			{
				xrCriticalSectionGuard Guard(CaptureLock);
				Progress(float(std::min(size_t(CurrentIndex.load()), Layer.size())) / float(Layer.size()));
			}
		}
	};
	xr_parallel_for(size_t(0), Workers, PackCharts);
}

void PackFast(Charts& Layer, CLightmap* Page, size_t Count, bool BestFit)
{
	ShelfLayout Layout(BestFit);
	for (size_t Index = 0; Index < Count; ++Index)
	{
		auto* Chart = Layer[Index];
		const bool Placed = Layout.Place(Chart, Page);
		CHECK_OR_EXIT(Placed, "Lightmap layout differs from planned page");
		Chart->bMerged = true;
	}
}
} // namespace LightmapMerge

void CBuild::xrPhase_MergeLM()
{
	auto& Layer = lc_global_data()->g_deflectors();
	Phase("Building Lmaps...");
	for (auto& Material : materials())
	{
		Material.internal_max_area = 0;
	}
	for (auto* Chart : Layer)
	{
		// Constant lightmaps may consist entirely of border texels.
		CHECK_OR_EXIT(Chart->layer.Area() != 0, "Lightmap chart has no texels including its border");
		auto& Material = materials()[Chart->GetBaseMaterial()];
		Material.internal_max_area = std::max(Chart->layer.Area(), Material.internal_max_area);
	}

	LightmapStitch::Run(Layer);
	const bool Fast = gCompilerMode.LC_fast_way;
	const auto Plan = LightmapMerge::OrderCharts(Layer, Fast);
	size_t PageIndex = 0;
	const size_t StartSize = Layer.size();
	while (!Layer.empty())
	{
		CTimer Timer;
		Timer.Start();
		auto* Page = new CLightmap();
		lc_global_data()->lightmaps().push_back(Page);

		if (Fast)
		{
			LightmapMerge::PackFast(Layer, Page, Plan.Ends[PageIndex++] - (StartSize - Layer.size()), Plan.BestFit);
		}
		else
		{
			LightmapMerge::PackCompact(Layer, Page);
		}

		const auto DeleteMerged = [](CDeflector* Chart)
		{
			if (!Chart->bMerged)
			{
				return false;
			}
			xr_delete(Chart);
			return true;
		};
		const size_t Merged = std::erase_if(Layer, DeleteMerged);
		CHECK_OR_EXIT(Merged != 0, "Lightmap packing made no progress");
		if (!Fast)
		{
			clMsg("* Lightmap occupancy: %.1f%%", 100.f * placer_perpixel.GetCurrFilled());
		}
		Page->Save(pBuild->path);
		Progress(1);
		clMsg("* [Lightmap: %zu] : Merging:[%zu/%zu] Time(%u ms)", lc_global_data()->lightmaps().size(), StartSize - Layer.size(), StartSize, Timer.GetElapsed_ms());
	}
	Layer.shrink_to_fit();
}
