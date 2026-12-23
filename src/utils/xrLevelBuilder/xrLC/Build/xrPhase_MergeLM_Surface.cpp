#include "StdAfx.h"
#include "xrPhase_MergeLM_Surface.h"
#include "../../UI/CompilersUI.h"

SurfacePlacePerpixel placer_perpixel;

float SurfacePlacePerpixel::GetMaxFilled()
{
	return 0.89f;
}

float SurfacePlacePerpixel::GetCurrFilled()
{
	xrCriticalSectionGuard Guard(csLMMerge);
	return float(FilledCount) / float(SurfaceGrid * SurfaceGrid);
}

void SurfacePlacePerpixel::UpdateFill()
{
	xrCriticalSectionGuard Guard(csLMMerge);
	const u32 Limit = u32(SurfaceGrid * GetMaxFilled());
	FullFilled = 0;
	for (auto& Row : occupied_y)
	{
		if (std::atomic_ref(Row).load(std::memory_order_relaxed) > Limit)
		{
			++FullFilled;
		}
	}
}

void SurfacePlacePerpixel::_InitSurface()
{
	BORDER = gCompilerMode.LC_BORDER;
	alpha_ref = 254 - BORDER;
	FilledCount = 0;
	FullFilled = 0;
	RegisterSize = 0;
	SurfaceGrid = gCompilerMode.LC_sizeLmaps;
	surface_tbb.assign(SurfaceGrid * SurfaceGrid, 0);
	occupied_y.assign(SurfaceGrid, 0);
}

bool SurfacePlacePerpixel::Place_Perpixel(L_rect& Rect, lm_layer* Layer)
{
	const u32 Width = Layer->width + 2 * BORDER;
	const u32 Height = Layer->height + 2 * BORDER;

	// Readers may see a partially registered chart. The writer always rechecks
	// the entire candidate under the lock before committing it.
	for (u32 Y = 0; Y < Height; ++Y)
	{
		auto* Pixels = surface_tbb.data() + (Y + Rect.a.y) * SurfaceGrid + Rect.a.x;
		const auto* Mask = Layer->marker.data() + Y * Width;
		for (u32 X = 0; X < Width; ++X)
		{
			if (Mask[X] >= alpha_ref && std::atomic_ref(Pixels[X]).load(std::memory_order_relaxed))
			{
				return false;
			}
		}
	}
	return true;
}

bool SurfacePlacePerpixel::_rect_register(L_rect& Rect, lm_layer* Layer)
{
	xrCriticalSectionGuard Guard(csLMMerge);
	if (!Place_Perpixel(Rect, Layer))
	{
		return false;
	}

	const u32 Width = Layer->width + 2 * BORDER;
	const u32 Height = Layer->height + 2 * BORDER;
	for (u32 Y = 0; Y < Height; ++Y)
	{
		const u32 Row = Y + Rect.a.y;
		auto* Pixels = surface_tbb.data() + Row * SurfaceGrid + Rect.a.x;
		const auto* Mask = Layer->marker.data() + Y * Width;
		u16 Count = 0;
		for (u32 X = 0; X < Width; ++X)
		{
			if (Mask[X] >= alpha_ref)
			{
				std::atomic_ref(Pixels[X]).store(255, std::memory_order_relaxed);
				++Count;
			}
		}
		auto Occupied = std::atomic_ref(occupied_y[Row]);
		Occupied.store(u16(Occupied.load(std::memory_order_relaxed) + Count), std::memory_order_relaxed);
		FilledCount += Count;
	}
	++RegisterSize;
	return true;
}

bool SurfacePlacePerpixel::rect_place_full(L_rect& Rect, lm_layer* Layer)
{
	const int Width = int(Layer->width + 2 * BORDER);
	const int Height = int(Layer->height + 2 * BORDER);
	const int MaxX = int(SurfaceGrid) - Width;
	const int MaxY = int(SurfaceGrid) - Height;
	const int Limit = int(SurfaceGrid * GetMaxFilled());

	for (int Y = 0; Y <= MaxY; ++Y)
	{
		const int Occupied = std::atomic_ref(occupied_y[Y]).load(std::memory_order_relaxed);
		if (Occupied > Limit || Occupied > MaxX)
		{
			continue;
		}

		for (int X = 0; X <= MaxX; X += Width)
		{
			// L_rect stores inclusive endpoints, including at the atlas boundary.
			Rect.init(X, Y, X + Width - 1, Y + Height - 1);
			if (Place_Perpixel(Rect, Layer) && _rect_register(Rect, Layer))
			{
				return true;
			}
		}
	}
	return false;
}
