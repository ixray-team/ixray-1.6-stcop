#include "stdafx.h"

#include "uv_tri.h"
#include "../Mesh/xrFace.h"
#include "uv_grid.h"

bool	UVtri::similar	( const UVtri &uv, float eps/*eps = EPS*/ ) const
{
	return uv.owner == owner && _TCF::similar( uv, eps );
}

void UVtri::computeAABB(const Fbox2& bounds)
{
    // 🔥 AABB в UV
    Fvector2 uv_min;
    Fvector2 uv_max;

    uv_min.x = std::min({ uv[0].x, uv[1].x, uv[2].x });
    uv_min.y = std::min({ uv[0].y, uv[1].y, uv[2].y });

    uv_max.x = std::max({ uv[0].x, uv[1].x, uv[2].x });
    uv_max.y = std::max({ uv[0].y, uv[1].y, uv[2].y });

	// A collapsed projection occupies the center of its single texel.
	const auto NormalizeRange = [](float Minimum, float Maximum, float Low, float High, float& OutLow, float& OutHigh)
	{
		if (Minimum == Maximum)
		{
			OutLow = OutHigh = 0.5f;
			return;
		}

		const float Scale = 1.f / (Maximum - Minimum);
		OutLow = (Low - Minimum) * Scale;
		OutHigh = (High - Minimum) * Scale;
	};

	NormalizeRange(bounds.min.x, bounds.max.x, uv_min.x, uv_max.x, uv_min_n.x, uv_max_n.x);
	NormalizeRange(bounds.min.y, bounds.max.y, uv_min.y, uv_max.y, uv_min_n.y, uv_max_n.y);
}

bool UVtri::overlapsCell(u32 cx, u32 cy) const
{
    constexpr float CELL_W = 1.0f / float(UV_GRID_X);
    constexpr float CELL_H = 1.0f / float(UV_GRID_Y);

    const float cell_min_x = float(cx) * CELL_W;
    const float cell_max_x = cell_min_x + CELL_W;
    const float cell_min_y = float(cy) * CELL_H;
    const float cell_max_y = cell_min_y + CELL_H;

    // AABB vs AABB
    if (uv_max_n.x < cell_min_x) return false;
    if (uv_min_n.x > cell_max_x) return false;
    if (uv_max_n.y < cell_min_y) return false;
    if (uv_min_n.y > cell_max_y) return false;

    return true;
}
