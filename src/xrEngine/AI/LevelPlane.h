#pragma once
#include <bit>
#include "../../xrCore/compression/pv3/_compressed_normal.h"

namespace LevelPlane
{
	// A decoded plane lies on the integer grid. Preserve signed zero too.
	inline u16 Pack(const Fvector& Normal)
	{
		const float Sum = fabsf(Normal.x) + fabsf(Normal.y) + fabsf(Normal.z);
		if (!(Sum > EPS_S) || !_valid(Sum))
		{
			return 0;
		}

		const float Scale = 126.f / Sum;
		int X = iFloor(fabsf(Normal.x) * Scale + 0.5f);
		int Y = iFloor(fabsf(Normal.y) * Scale + 0.5f);
		if (X + Y > 126)
		{
			return pvCompress(Normal);
		}
		if (X >= 64)
		{
			X = 127 - X;
			Y = 127 - Y;
		}
		const u16 Packed = u16((X << 7) | Y | ((std::bit_cast<u32>(Normal.x) >> 16) & pvXSIGN_MASK) |
			((std::bit_cast<u32>(Normal.y) >> 17) & pvYSIGN_MASK) | ((std::bit_cast<u32>(Normal.z) >> 18) & pvZSIGN_MASK));
		Fvector Decoded;
		pvDecompress(Decoded, Packed);
		return Decoded.similar(Normal, 0.000001f) ? Packed : pvCompress(Normal);
	}
}
