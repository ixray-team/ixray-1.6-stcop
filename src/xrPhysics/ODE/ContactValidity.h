#pragma once

#include <bit>

namespace ContactValidity
{
	// Keep the test effective even in a build that assumes finite FP operands.
	inline bool Finite(float Value)
	{
		return (std::bit_cast<u32>(Value) & 0x7f800000u) != 0x7f800000u;
	}

	inline bool Vector(const dReal* Point)
	{
		return Finite(Point[0]) && Finite(Point[1]) && Finite(Point[2]);
	}

	inline bool History(const dReal* Last)
	{
		return Last[0] != -dInfinity && Vector(Last);
	}

	inline bool LostPlane(bool MissingHistory, bool ContainsCenter)
	{
		return MissingHistory && !ContainsCenter;
	}

	inline bool Contact(const dContactGeom& Contact)
	{
		return Finite(Contact.depth) && Vector(Contact.normal) && Vector(Contact.pos);
	}
}
