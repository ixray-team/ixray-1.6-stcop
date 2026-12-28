#pragma once

namespace BoxTriangle
{
	struct Box
	{
		Fvector Center;
		Fvector Axis[3];
		Fvector Half;

		float Radius(const Fvector& Direction) const
		{
			return std::abs(Direction.dotproduct(Axis[0])) * Half.x + std::abs(Direction.dotproduct(Axis[1])) * Half.y +
				std::abs(Direction.dotproduct(Axis[2])) * Half.z;
		}
	};

	struct Separation
	{
		Fvector Normal;
		float Gap;
	};

	// Positive means separated. The normal points from the triangle to the box.
	// Project relative to the box center to retain precision far from the origin.
	inline Separation Measure(const Box& Shape, const Fvector* Vertices, const Fvector& Normal, bool FrontOnly = false)
	{
		const Fvector V[] = {Vertices[0] - Shape.Center, Vertices[1] - Shape.Center, Vertices[2] - Shape.Center};
		const float Plane = Normal.dotproduct(V[0]);
		Separation Best{Plane > 0.f ? Normal * -1.f : Normal, std::abs(Plane) - Shape.Radius(Normal)};
		// Only for confirmed overlap. Separation tests still need both sides.
		if (FrontOnly)
		{
			Best = {Normal, -Plane - Shape.Radius(Normal)};
		}
		const auto Test = [&](const Fvector& Axis)
		{
			const float A = Axis.dotproduct(V[0]);
			const float B = Axis.dotproduct(V[1]);
			const float C = Axis.dotproduct(V[2]);
			const float Low = std::min({A, B, C});
			const float High = std::max({A, B, C});
			const float Facing = FrontOnly ? Axis.dotproduct(Normal) : 0.f;
			const bool Negative = Facing < 0.f || (Facing == 0.f && Low > -High);
			const float Gap = (Negative ? Low : -High) - Shape.Radius(Axis);
			if (Gap > Best.Gap)
			{
				Best = {Negative ? Axis * -1.f : Axis, Gap};
			}
		};
		for (const auto& Axis : Shape.Axis)
		{
			Test(Axis);
		}
		for (int I = 0; I < 3; ++I)
		{
			const Fvector Edge = V[(I + 1) % 3] - V[I];
			for (const auto& Axis : Shape.Axis)
			{
				Fvector Cross;
				Cross.crossproduct(Edge, Axis);
				const float Length2 = Cross.square_magnitude();
				if (Length2 > 1.e-12f * Edge.square_magnitude())
				{
					Cross.mul(1.f / std::sqrt(Length2));
					Test(Cross);
				}
			}
		}
		return Best;
	}
}
