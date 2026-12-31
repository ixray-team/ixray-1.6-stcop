#include "stdafx.h"
#include "SkeletonDents.h"
#include "../../Include/xrRender/BodyDentSampling.h"
#include "../../xrCore/math/_random.h"
#include <algorithm>
#include <cmath>
#include <bit>

void BodyDentField::Imprint::InitWaves(u32 Seed, float Depth)
{
	// Keep the pattern constant along the impact axis, through the panel.
	if (Seed == 0)
	{
		Waves[0].set(8.7f, 5.9f, -6.1f);
		Waves[1].set(-11.5f, 17.9f, 9.7f);
		Waves[2].set(18.2f, -7.3f, 31.1f);
		for (auto& Wave : Waves)
		{
			Wave.mad(Axis, -Wave.dotproduct(Axis));
		}
		return;
	}

	// Use a stable reference for near-frontal impacts. Slight changes in
	// direction on a second hit should not turn the pattern by 90 degrees.
	const Fvector Reference = std::abs(Axis.y) < 0.95f ? Fvector(0.f, 1.f, 0.f) : Fvector(0.f, 0.f, 1.f);
	Fvector U, V;
	U.crossproduct(Reference, Axis);
	U.normalize();
	V.crossproduct(Axis, U);
	CFFxRandom Pattern(Seed, 0);
	constexpr float Frequencies[] = { 10.f, 19.f, 32.f };
	float Angle = Pattern.next_float_range(0.f, 2.f * PI);
	float Alignment = 0.f, Minor = 0.f;
	if (Patch)
	{
		// The minor axis of the pressure footprint is across the crease.
		// Work in metres, not cells: the grid may be very anisotropic.
		float XX = 0.f, XY = 0.f, YY = 0.f;
		const float Cx = PatchCenter.dotproduct(Patch->Right);
		const float Cy = PatchCenter.dotproduct(Up);
		for (int I = 0; I < Patch->Count; ++I)
		{
			const float X = float(I % Patch->Columns - Patch->Columns / 2) * Patch->StepX - Cx;
			const float Y = float(I / Patch->Columns - Patch->Rows / 2) * Patch->StepY - Cy;
			const float Weight = float(Patch->Depth[I]);
			XX += Weight * X * X;
			XY += Weight * X * Y;
			YY += Weight * Y * Y;
		}
		if (XX + YY > EPS_S)
		{
			Alignment = std::sqrt(_sqr(XX - YY) + 4.f * XY * XY) / (XX + YY);
			Minor = 0.5f * std::atan2(-2.f * XY, YY - XX);
			U = Patch->Right;
			V = Up;
			// Keep the sign nearest to the seeded wave, even on a mirrored panel.
			Angle += 0.75f * Alignment * std::remainder(Minor - 0.6f - Angle, PI);
		}
	}
	// A shallow impression stays round. Deep creases have a tighter root.
	Crease = std::min(Depth * 6.f, 1.f);
	for (u32 Index = 0; Index < 3; ++Index)
	{
		const float Frequency = Frequencies[Index] * Pattern.next_float_range(0.8f, 1.2f);
		Waves[Index].mul(U, Frequency * std::cos(Angle));
		Waves[Index].mad(V, Frequency * std::sin(Angle));
		Phases[Index] = Pattern.next_float_range(0.f, 2.f * PI);
		Angle += Pattern.next_float_range(0.7f, 1.4f);
		if (Index == 0)
		{
			Angle += 0.94f * Alignment * std::remainder(Minor - Angle, PI);
		}
	}
}

// The contact field is immutable across render, pose and bullet snapshots.
// Store the smoothed outward pressure gradient once per broad imprint.
struct BodyDentField::Imprint::Lip
{
	using Grid = IKinematics::BodyDentPatch;
	float X[Grid::Count];
	float Y[Grid::Count];

	Lip(const Grid& Patch, float Height)
	{
		const float Step = std::min(Patch.StepX, Patch.StepY);
		const float Scale = Height / std::sqrt(1.f + _sqr(Height / (0.5f * Step)));
		const auto Read = [&](int Col, int Row)
		{
			return Col >= 0 && Col < Grid::Columns && Row >= 0 && Row < Grid::Rows ?
				float(Patch.Depth[Row * Grid::Columns + Col]) / 255.f : 0.f;
		};
		for (int I = 0; I < Grid::Count; ++I)
		{
			const int Col = I % Grid::Columns, Row = I / Grid::Columns;
			// Average the difference across three parallel lines. A lip
			// follows the bumper contour, even on a flat contact plane.
			const float TL = Read(Col - 1, Row - 1), TR = Read(Col + 1, Row - 1);
			const float BL = Read(Col - 1, Row + 1), BR = Read(Col + 1, Row + 1);
			X[I] = Scale * 0.25f * (TL + BL - TR - BR + 2.f * (Read(Col - 1, Row) - Read(Col + 1, Row)));
			Y[I] = Scale * 0.25f * (TL + TR - BL - BR + 2.f * (Read(Col, Row - 1) - Read(Col, Row + 1)));
		}
	}
};

bool BodyDentField::Imprint::SamplePatch(const Fvector& Delta, BodyDentSampling::Lookup& Sample, float& Strength, Fvector& Gradient) const
{
	if (!Sample.Init(*Patch, Up, Delta))
	{
		return false;
	}
	float Dx, Dy;
	Strength = Sample.Interpolate(Patch->Depth, Dx, Dy) / 255.f;
	if (Strength <= 0.f)
	{
		return false;
	}
	Gradient.mul(Patch->Right, Dx / (255.f * Patch->StepX));
	Gradient.mad(Up, Dy / (255.f * Patch->StepY));
	return true;
}

template <int Count>
bool BodyDentField::Evaluate(const Fvector& Position, Fvector& Shift, Fvector* Directions) const
{
	constexpr bool Derivatives = Count != 0;
	Shift.set(0.f, 0.f, 0.f);
	Fvector Changes[Count ? Count : 1]{};
	bool Affected = false;
	bool HasStops = false;
	for (const auto& Dent : Dents)
	{
		Fvector Delta;
		Delta.sub(Position, Dent.Center);
		const auto& Span = Dent.Span;
		const bool Capsule = Span.Front > 0.f || Span.Back > 0.f;
		float Along = 0.f;
		float Strength = 1.f;
		Fvector FootprintGradient{};
		BodyDentSampling::Lookup Footprint;
		if (Dent.Patch)
		{
			const float Z = Delta.dotproduct(Dent.Axis);
			HasStops |= Dent.Constrained && Z * Z < Dent.RadiusSquared;
			if (Z * Z >= Dent.RadiusSquared || !Dent.SamplePatch(Delta, Footprint, Strength, FootprintGradient))
			{
				continue;
			}
			// Depth in the tangent plane is already encoded by the footprint.
			Delta.mul(Dent.Axis, Z);
		}
		else if (Capsule)
		{
			Along = Delta.dotproduct(Span.Axis);
			Delta.mad(Span.Axis, -std::clamp(Along, -Span.Back, Span.Front));
		}
		const float Distance2 = Delta.square_magnitude();
		const float Radius2 = Dent.RadiusSquared;
		if (Distance2 >= Radius2)
		{
			continue;
		}
		Affected = true;
		// Interpolate from full depth at the original hit to the measured
		// strength of each end. Smoothstep matches the spherical caps at C1.
		float Slope = 0.f;
		const bool Interior = Along > -Span.Back && Along < Span.Front;
		if (Capsule && Along != 0.f)
		{
			const float Reach = Along < 0.f ? Span.Back : Span.Front;
			if (Reach > 0.f)
			{
				const float End = Along < 0.f ? Span.BackWeight : Span.FrontWeight;
				const float T = std::min(std::abs(Along) / Reach, 1.f);
				Strength += (End - 1.f) * T * T * (3.f - 2.f * T);
				if constexpr (Derivatives)
				{
					Slope = (End - 1.f) * 6.f * T * (1.f - T) / (Along < 0.f ? -Reach : Reach);
				}
			}
		}
		const float Weight = 1.f - Distance2 / Radius2;
		const float Base = Weight * Weight;
		float Profile = Base;
		Fvector BaseGradient{}, Gradient{};
		if constexpr (Derivatives)
		{
			BaseGradient.mul(Delta, -4.f * Weight / Radius2);
			Gradient = BaseGradient;
		}
		float Twist = 0.f;
		Fvector TwistGradient{};
		if (Settings.Randomness > 0.f)
		{
			// The long wave bends and modulates the shorter creases. Use the
			// same three phases for displacement, shear and the analytic normal.
			const float Phase = Position.dotproduct(Dent.Waves[0]) + Dent.Phases[0];
			const float Bend = std::sin(Phase);
			Fvector BendGradient{};
			if constexpr (Derivatives)
			{
				BendGradient.mul(Dent.Waves[0], std::cos(Phase));
			}
			const float Detail = 1.f + 0.32f * Bend;
			float Noise = 0.34f * Bend;
			Fvector NoiseGradient{};
			if constexpr (Derivatives)
			{
				NoiseGradient.mul(BendGradient, 0.34f);
			}
			for (u32 Index = 1; Index < 3; ++Index)
			{
				const float Warp = Index == 1 ? 0.83f : -1.17f;
				const float Amplitude = Index == 1 ? 0.21f : 0.12f;
				const float Angle = Position.dotproduct(Dent.Waves[Index]) + Dent.Phases[Index] + Warp * Bend;
				const float Wave = std::sin(Angle);
				float Shape = Wave, Slope = 1.f;
				if (Index == 1 && Dent.Crease > 0.f)
				{
					// Rounded absolute value gives a narrow inward ridge without
					// a discontinuous tangent at the bottom of the crease.
					const float Root = std::sqrt(Wave * Wave + 0.0144f);
					Shape += Dent.Crease * (1.65f * (0.66f - Root) - Wave);
					Slope -= Dent.Crease * (1.f + 1.65f * Wave / Root);
				}
				Noise += Amplitude * Detail * Shape;
				if constexpr (Derivatives)
				{
					const float Scale = Amplitude * Detail * Slope * std::cos(Angle);
					NoiseGradient.mad(Dent.Waves[Index], Scale);
					NoiseGradient.mad(BendGradient, Scale * Warp + Amplitude * 0.32f * Shape);
				}
			}
			Noise *= Settings.Randomness;
			if constexpr (Derivatives)
			{
				NoiseGradient.mul(Settings.Randomness);
			}
			const float Shear = 0.065f * Settings.Randomness;
			Twist = Shear * Bend;
			if constexpr (Derivatives)
			{
				TwistGradient.mul(BendGradient, Shear);
			}
			if (Dent.Constrained)
			{
				// Leave room for exaggerated inward folds, but never reverse
				// the direction of compression at the highest setting.
				const float Fold = 0.16f * Noise;
				const float Limit = 1.f / std::sqrt(1.f + Fold * Fold);
				const float Amount = 1.f + Fold * Limit;
				if constexpr (Derivatives)
				{
					Gradient.mul(Amount);
					Gradient.mad(NoiseGradient, 0.16f * Base * Limit * Limit * Limit);
				}
				Profile *= Amount;
			}
			else
			{
				const float Excess = std::abs(Noise) - 0.75f;
				if (Excess > 0.f)
				{
					const float Attenuation = 1.f / (1.f + 4.f * Excess);
					Noise = std::copysign(1.f - 0.25f * Attenuation, Noise);
					if constexpr (Derivatives)
					{
						NoiseGradient.mul(Attenuation * Attenuation);
					}
				}
				// Keep the anchor fixed but fold the edges of a flat local
				// contact too. Its in-plane falloff lives in the depth grid.
				const float Coverage = Dent.Patch ? Strength : 1.f;
				const float Envelope = Base * (1.f - Base * Coverage);
				if constexpr (Derivatives)
				{
					Gradient.mul(1.f + Noise * (1.f - 2.f * Base * Coverage));
					Gradient.mad(NoiseGradient, Envelope);
					if (Dent.Patch)
					{
						Gradient.mad(FootprintGradient, -Noise * Base * Base);
					}
				}
				Profile += Noise * Envelope;
			}
		}
		if (Dent.Patch)
		{
			const float Edge = 1.f - Strength;
			if (Dent.EdgeFlow)
			{
				// Fade to zero at the actual footprint boundary. The lip can
				// rise along the wall without pushing a crest through it.
				const float Coverage = Strength * (2.f - Strength);
				const float Amount = Profile * Coverage;
				const auto Deflect = [&](const float* Values, const Fvector& Direction)
				{
					float Dx, Dy;
					const float Height = Footprint.Interpolate(Values, Dx, Dy);
					Shift.mad(Direction, Height * Amount);
					if constexpr (Derivatives)
					{
						Fvector Slope;
						Slope.mul(Gradient, Height * Coverage);
						Slope.mad(FootprintGradient, 2.f * Edge * Height * Profile);
						Slope.mad(Dent.Patch->Right, Amount * Dx / Dent.Patch->StepX);
						Slope.mad(Dent.Up, Amount * Dy / Dent.Patch->StepY);
						for (int K = 0; K < Count; ++K)
						{
							Changes[K].mad(Direction, Slope.dotproduct(Directions[K]));
						}
					}
				};
				Deflect(Dent.EdgeFlow->X, Dent.Patch->Right);
				Deflect(Dent.EdgeFlow->Y, Dent.Up);
			}
			if (Dent.SpreadScale > 0.f || Dent.BuckleScale > 0.f)
			{
				Fvector Radial;
				Radial.sub(Position, Dent.Center);
				Radial.sub(Delta);
				Radial.sub(Dent.PatchCenter);
				float Drive;
				Fvector DriveGradient{};
				if (Dent.Constrained)
				{
					// The raised shoulder peaks at Base = 4/5, behind the wall.
					const float Base2 = Base * Base;
					const float Gain = Dent.SpreadScale + Dent.BuckleScale * Base2 * Base * (1.f - Base);
					Drive = Profile * Gain;
					if constexpr (Derivatives)
					{
						const float Slope = Dent.BuckleScale * Base2 * (3.f - 4.f * Base);
						DriveGradient.mul(Gradient, Gain);
						DriveGradient.mad(BaseGradient, Profile * Slope);
					}
				}
				else
				{
					Drive = Dent.SpreadScale * Base;
					if constexpr (Derivatives)
					{
						DriveGradient.mul(BaseGradient, Dent.SpreadScale);
					}
				}
				// Limit the actual sideways distance, not the gain at the
				// outer radius. A thin post can still bend the nearby metal.
				// Apply the coverage ramp last so the outer row stays fixed.
				const float Coverage = Dent.Constrained ? Strength : Strength * Edge;
				const float R2 = Radial.square_magnitude();
				const float Damping = 1.f / Radius2 + _sqr(Drive * Dent.InverseFlowLimit);
				const float Inv = 1.f / std::sqrt(1.f + R2 * Damping);
				const float Scale = Drive * Inv * Coverage;
				Fvector Side, FlowDirection;
				Side.crossproduct(Dent.Axis, Radial);
				FlowDirection.mad(Radial, Side, Twist);
				Shift.mad(FlowDirection, Scale);
				if constexpr (Derivatives)
				{
					Fvector FlowGradient;
					FlowGradient.mul(DriveGradient, 1.f + R2 / Radius2);
					FlowGradient.mad(Radial, -Drive * Damping);
					FlowGradient.mul(Coverage * Inv * Inv * Inv);
					FlowGradient.mad(FootprintGradient, Drive * Inv * (Dent.Constrained ? 1.f : Edge - Strength));
					const auto SpreadDerivative = [&](Fvector& Result, const Fvector& Direction)
					{
						Result.mad(Direction, Scale);
						Result.mad(Dent.Axis, -Scale * Direction.dotproduct(Dent.Axis));
						Fvector Perpendicular;
						Perpendicular.crossproduct(Dent.Axis, Direction);
						Result.mad(Perpendicular, Scale * Twist);
						Result.mad(Side, Scale * TwistGradient.dotproduct(Direction));
						Result.mad(FlowDirection, FlowGradient.dotproduct(Direction));
					};
					for (int K = 0; K < Count; ++K)
					{
						SpreadDerivative(Changes[K], Directions[K]);
					}
				}
			}
			// Local footprints keep the axial rim around the object. A broad
			// wall instead redirects that ridge into lateral buckling above.
			const float Bulge = Dent.Constrained ? 0.f : Settings.Bulge;
			const float Rim = Bulge * Edge * Edge;
			const float Shape = Strength * (1.f - Rim);
			if constexpr (Derivatives)
			{
				Gradient.mul(Shape);
				Gradient.mad(FootprintGradient, Profile * (1.f - Rim + 2.f * Bulge * Strength * Edge));
			}
			Profile *= Shape;
		}
		else if (Settings.Bulge > 0.f || Dent.SpreadScale > 0.f)
		{
			// In-plane distance keeps the rim off the back of the panel.
			Fvector Radial;
			Radial.mad(Delta, Dent.Axis, -Delta.dotproduct(Dent.Axis));
			if (Settings.Bulge > 0.f)
			{
				// For q = (radial distance / radius)^2 the ring q^8 (1-q)^2
				// peaks at q = 4/5. Its value and slope vanish at both ends.
				constexpr float Normalize = 3125.f / 256.f;
				const float Q = Radial.square_magnitude() / Radius2;
				const float Q2 = Q * Q;
				const float Q7 = Q2 * Q2 * Q2 * Q;
				const float Rim = Settings.Bulge * Normalize * Normalize * Q7;
				Profile -= Rim * Q * Base;
				if constexpr (Derivatives)
				{
					Gradient.mad(BaseGradient, -Rim * Q);
					Fvector RimGradient = Radial;
					if (Interior)
					{
						RimGradient.mad(Span.Axis, -Radial.dotproduct(Span.Axis));
					}
					Gradient.mad(RimGradient, -16.f * Rim * Base / Radius2);
				}
			}
			if (Dent.SpreadScale > 0.f)
			{
				const float Scale = Dent.SpreadScale * Base * Strength;
				Shift.mad(Radial, Scale);
				if constexpr (Derivatives)
				{
					const auto SpreadDerivative = [&](Fvector& Result, const Fvector& Direction)
					{
						Result.mad(Direction, Scale);
						Result.mad(Dent.Axis, -Direction.dotproduct(Dent.Axis) * Scale);
						float Derivative = Strength * BaseGradient.dotproduct(Direction);
						if (Interior)
						{
							// The closest point moves along the segment with the vertex.
							const float Projection = Direction.dotproduct(Span.Axis);
							Result.mad(Span.Axis, -Scale * Projection);
							Result.mad(Dent.Axis, Scale * Projection * Span.Axis.dotproduct(Dent.Axis));
							Derivative += Base * Slope * Projection;
						}
						Result.mad(Radial, Dent.SpreadScale * Derivative);
					};
					for (int K = 0; K < Count; ++K)
					{
						SpreadDerivative(Changes[K], Directions[K]);
					}
				}
			}
		}
		if (Capsule)
		{
			if constexpr (Derivatives)
			{
				Gradient.mul(Strength);
				Gradient.mad(Span.Axis, Profile * Slope);
			}
			Profile *= Strength;
		}
		Shift.mad(Dent.Offset, Profile);
		if constexpr (Derivatives)
		{
			for (int K = 0; K < Count; ++K)
			{
				Changes[K].mad(Dent.Offset, Gradient.dotproduct(Directions[K]));
			}
		}
	}
	if (HasStops)
	{
		// Check the final position, even when this vertex missed every depth
		// sample. Keep the global displacement cap authoritative below.
		for (const auto& Dent : Dents)
		{
			if (!Dent.Constrained)
			{
				continue;
			}
			Fvector Delta;
			Delta.sub(Position, Dent.Center);
			if (_sqr(Delta.dotproduct(Dent.Axis)) >= Dent.RadiusSquared)
			{
				continue;
			}
			Delta.add(Shift);
			Fvector Gradient;
			const float Correction = BodyDentSampling::Press(*Dent.Patch, Dent.Up, Dent.Axis, Delta,
				0.002f + 0.002f * std::min(Settings.Randomness, 2.f), Gradient);
			if (Correction > 0.f)
			{
				Affected = true;
				if constexpr (Derivatives)
				{
					for (int K = 0; K < Count; ++K)
					{
						Changes[K].mad(Dent.Axis, Gradient.dotproduct(Directions[K] + Changes[K]));
					}
				}
				Shift.mad(Dent.Axis, Correction);
			}
		}
	}
	if (!Affected)
	{
		return false;
	}
	// Limit the sum, including overlapping impacts. Differentiate the
	// projection onto the limit sphere so shading follows the clamped shape.
	const float Length = Settings.MaxOffset > 0.f ? Shift.magnitude() : 0.f;
	if (Length > Settings.MaxOffset)
	{
		const float Scale = Settings.MaxOffset / Length;
		if constexpr (Derivatives)
		{
			Fvector Axis;
			Axis.mul(Shift, 1.f / Length);
			const auto Project = [&](Fvector& Delta)
			{
				Delta.mad(Axis, -Delta.dotproduct(Axis));
				Delta.mul(Scale);
			};
			for (int K = 0; K < Count; ++K)
			{
				Project(Changes[K]);
			}
		}
		Shift.mul(Scale);
	}
	if constexpr (Derivatives)
	{
		for (int K = 0; K < Count; ++K)
		{
			Directions[K].add(Changes[K]);
		}
	}
	return true;
}

bool BodyDentField::Sample(const Fvector& Position, Fvector& Shift) const
{
	return Evaluate<0>(Position, Shift, nullptr);
}

bool BodyDentField::Deform(Fvector& Position, Fvector& Normal, Fvector& Tangent, Fvector& Binormal,
	xr_vector<Mapping>& Cache, u16 Slot) const
{
	Fvector T, B;
	if (Slot == u16(-1))
	{
		Fvector Shift;
		Fvector Pair[] = { Tangent, Binormal };
		if (!Evaluate<2>(Position, Shift, Pair))
		{
			return false;
		}
		Position.add(Shift);
		T = Pair[0];
		B = Pair[1];
	}
	else
	{
		// Slots are assigned in order of first appearance in the bind mesh.
		if (Slot == Cache.size())
		{
			auto& Entry = Cache.emplace_back();
			Entry.Basis[0].set(1.f, 0.f, 0.f);
			Entry.Basis[1].set(0.f, 1.f, 0.f);
			Entry.Basis[2].set(0.f, 0.f, 1.f);
			Entry.Affected = Evaluate<3>(Position, Entry.Shift, Entry.Basis);
		}
		const auto& Entry = Cache[Slot];
		if (!Entry.Affected)
		{
			return false;
		}
		Position.add(Entry.Shift);
		const auto Transform = [&](Fvector& Result, const Fvector& Direction)
		{
			Result.mul(Entry.Basis[0], Direction.x);
			Result.mad(Entry.Basis[1], Direction.y);
			Result.mad(Entry.Basis[2], Direction.z);
		};
		Transform(T, Tangent);
		Transform(B, Binormal);
	}

	// Preserve the original handedness of mirrored UV islands.
	Fvector N, Original;
	N.crossproduct(T, B);
	Original.crossproduct(Tangent, Binormal);
	if (N.square_magnitude() > EPS_S && Original.square_magnitude() > EPS_S)
	{
		if (Original.dotproduct(Normal) < 0.f)
		{
			N.invert();
		}
		Normal.normalize(N);
		Tangent.normalize(T);
		Binormal.normalize(B);
	}
	return true;
}

void BodyDentPart::Prepare(const BodyDentField& Field, xrCriticalSection& Mutex)
{
	// A save or a second hit can request the profile before the first draw.
	// Publish only complete, immutable tables, separately from the pose lock.
	xrCriticalSectionGuard Guard(Mutex);
	if (Ready)
	{
		return;
	}
	const auto Build = [&](auto& Source)
	{
		const auto* Vertices = *Source;
		const u32 Count = Source.size();
		if (Count < 128 || Count > u16(-1))
		{
			return;
		}
		// Flat temporary hash table. Compare positions exactly on collisions;
		// no welding of nearby panels or of the normals at hard edges.
		const u32 Capacity = std::bit_ceil(Count * 2u);
		xr_vector<u16> First(Capacity, u16(-1));
		xr_vector<u16> Index(Count, u16(-1));
		u32 Next = 0;
		for (u32 I = 0; I < Count; ++I)
		{
			if (Field.IsRigid(Vertices[I]))
			{
				continue;
			}
			const Fvector P = Vertices[I].P;
			u32 Hash = std::bit_cast<u32>(P.x) * 73856093u ^ std::bit_cast<u32>(P.y) * 19349663u ^ std::bit_cast<u32>(P.z) * 83492791u;
			Hash ^= Hash >> 16;
			u32 Bucket = Hash & (Capacity - 1);
			while (First[Bucket] != u16(-1) && !(Vertices[First[Bucket]].P == P))
			{
				Bucket = (Bucket + 1) & (Capacity - 1);
			}
			if (First[Bucket] == u16(-1))
			{
				First[Bucket] = u16(I);
				Index[I] = u16(Next++);
			}
			else
			{
				Index[I] = Index[First[Bucket]];
			}
		}
		// Three basis derivatives cost more than two tangent derivatives.
		// Keep the direct path on meshes with few duplicated positions.
		if (!Next)
		{
			Rigid = true;
		}
		else if (Next * 4 <= Count * 3)
		{
			Unique = Next;
			Slots.swap(Index);
		}
	};
	if (*Mesh->Vertices1W)
	{
		Build(Mesh->Vertices1W);
	}
	else if (*Mesh->Vertices2W)
	{
		Build(Mesh->Vertices2W);
	}
	else if (*Mesh->Vertices3W)
	{
		Build(Mesh->Vertices3W);
	}
	else if (*Mesh->Vertices4W)
	{
		Build(Mesh->Vertices4W);
	}
	Ready = true;
}

void CKinematics::BindBodyDents(const BodyDentSettings& Settings, const xr_vector<BodyDentWheel>& Wheels, const xr_vector<u16>& Controls)
{
	BodyDamage = xr_make_shared<BodyDentState>();
	BodyDamage->Pending.Settings = Settings;
	auto& Field = BodyDamage->Current;
	Field.Settings = Settings;
	for (const auto& Group : { &children, &children_invisible })
	{
		for (auto* Child : *Group)
		{
			auto& Part = BodyDamage->BindMeshes.emplace_back();
			Part.Mesh = static_cast<CSkeletonX*>(Child);
			Part.Bounds = Part.Mesh->getVisData().box;
			if (Part.Bounds.is_valid() && _valid(Part.Bounds.min) && _valid(Part.Bounds.max) && Part.Bounds.getradius() > EPS_S)
			{
				Part.Bounds.grow(0.002f);
			}
			else
			{
				Part.Bounds.invalidate();
			}
		}
	}
	const u16 Count = LL_BoneCount();
	Field.BoneModes.resize(Count, BodyDentField::Deformable);
	for (const auto& Wheel : Wheels)
	{
		if (Wheel.Bone < Count && Wheel.Bone != LL_GetBoneRoot())
		{
			Field.BoneModes[Wheel.Bone] = Wheel.Fixed ? BodyDentField::Rigid : BodyDentField::WheelPivot;
		}
	}

	// Protect the entire subtree, but move only the topmost control.
	// A descendant inherits its parent's translation through normal skinning.
	for (u16 Bone : Controls)
	{
		if (Bone < Count && Bone != LL_GetBoneRoot() && !LL_GetBoneInstance(Bone).callback_overwrite() && Field.BoneModes[Bone] == BodyDentField::Deformable)
		{
			Field.BoneModes[Bone] = BodyDentField::ControlPivot;
		}
	}
	for (u16 Bone = 0; Bone < Count; ++Bone)
	{
		const u16 Parent = LL_GetData(Bone).GetParentID();
		for (u16 Ancestor = Parent; Ancestor < Count; Ancestor = LL_GetData(Ancestor).GetParentID())
		{
			if (Field.BoneModes[Ancestor] != BodyDentField::Deformable)
			{
				Field.BoneModes[Bone] = BodyDentField::Rigid;
				break;
			}
		}
		if (Field.BoneModes[Bone] == BodyDentField::ControlPivot && Parent < Count)
		{
			Fmatrix Bind;
			Bind.invert(LL_GetData(Bone).m2b_transform);
			BodyDamage->Pivots.push_back({ Bone, Bind.c, LL_GetData(Parent).m2b_transform });
		}
	}
	for (const auto& Wheel : Wheels)
	{
		if (Wheel.Bone < Count && Field.BoneModes[Wheel.Bone] == BodyDentField::WheelPivot)
		{
			BodyDamage->Wheels.push_back(Wheel);
		}
	}
	if (!BodyDamage->Pivots.empty())
	{
		BodyDamage->LocalOffsets.resize(Count, Fvector(0.f, 0.f, 0.f));
	}
}

u32 CKinematics::BindBulletGlass(u32& LayoutId)
{
	if (!GlassPanes || GlassPanes->empty())
	{
		return 0;
	}
	if (!BodyDamage)
	{
		// Cars without collision dents still need an instance-local index mask.
		BindBodyDents({}, {}, {});
	}
	// A replacement OGF can have the same number of panes in a different
	// order. Use the original mount and bounds, never animated positions.
	xr_vector<float> Layout;
	Layout.reserve(GlassPanes->size() * 7);
	for (const auto& Pane : *GlassPanes)
	{
		const auto& Box = Pane.Box;
		Layout.insert(Layout.end(), { float(Pane.Points.front().Bone), Box.min.x, Box.min.y, Box.min.z, Box.max.x, Box.max.y, Box.max.z });
	}
	LayoutId = crc32(Layout.data(), Layout.size() * sizeof(float));
	return u32(GlassPanes->size());
}

bool CKinematics::GetGlassPaneSize(u32 Pane, Fvector& Size) const
{
	if (!GlassPanes || Pane >= GlassPanes->size())
	{
		return false;
	}
	(*GlassPanes)[Pane].Box.getsize(Size);
	return true;
}

bool CKinematics::GetGlassPaneCenter(u32 Pane, Fvector& Center, u16& Bone) const
{
	if (!GlassPanes || Pane >= GlassPanes->size() || (*GlassPanes)[Pane].Points.empty())
	{
		return false;
	}
	const auto& Glass = (*GlassPanes)[Pane];
	Glass.Box.getcenter(Center);
	Bone = Glass.Points.front().Bone;
	if (BodyDamage)
	{
		xrCriticalSectionGuard Guard(BodyDamage->Mutex);
		Fvector Shift;
		if (BodyDamage->Pending.Sample(Center, Shift))
		{
			Center.add(Shift);
		}
	}
	return true;
}

void CKinematics::SetBulletGlassDamage(const xr_vector<float>& Damage)
{
	if (!BodyDamage || !GlassPanes || (!Damage.empty() && Damage.size() != GlassPanes->size()))
	{
		return;
	}
	xrCriticalSectionGuard Guard(BodyDamage->Mutex);
	auto& Flags = BodyDamage->PaneDamage;
	Flags.resize(GlassPanes->size(), 0);
	bool Changed = false;
	for (size_t I = 0; I < Flags.size(); ++I)
	{
		const bool WasHidden = Flags[I] != 0;
		const bool Broken = !Damage.empty() && Damage[I] >= 1.f;
		Flags[I] = u8((Flags[I] & BodyDentState::Crushed) | (Broken ? BodyDentState::Shot : 0));
		Changed |= WasHidden != (Flags[I] != 0);
	}
	if (Changed)
	{
		BodyDamage->PublishGlass(*GlassPanes);
	}
}

void CKinematics::BodyDentState::PublishGlass(const WindowLighting::GlassLayout& Layout)
{
	Pending.BrokenGlass.clear();
	for (size_t I = 0; I < Layout.size(); ++I)
	{
		if (PaneDamage[I])
		{
			for (const auto& Piece : Layout[I].Pieces)
			{
				Pending.BrokenGlass.push_back(&Piece);
			}
		}
	}
	++GlassRevision;
	GlassChanged = true;
}

xr_vector<IKinematics::BodyDentGlassBreak> CKinematics::BodyDentState::UpdateGlass(const WindowLighting::GlassLayout& Layout, xr_vector<u8>* CrushedPanes)
{
	xr_vector<IKinematics::BodyDentGlassBreak> Breaks;
	const float Limit = Pending.Settings.GlassLimit;
	bool Changed = false;
	PaneDamage.resize(Layout.size(), 0);
	if (CrushedPanes && !CrushedPanes->empty() && CrushedPanes->size() != Layout.size())
	{
		CrushedPanes->clear();
	}
	for (size_t Index = 0; Index < Layout.size(); ++Index)
	{
		const auto& Pane = Layout[Index];
		const bool WasBroken = PaneDamage[Index] != 0;
		// Expiring or merging an imprint is not a repair. Keep collision
		// damage independent of the bullet mask and of the eight dent slots.
		bool Broken = CrushedPanes && !CrushedPanes->empty() && (*CrushedPanes)[Index];
		if (!Broken && !Pending.Dents.empty() && Limit > 0.f)
		{
			IKinematics::BodyDentGlassBreak Event;
			for (const auto& Point : Pane.Points)
			{
				Fvector Shift;
				if (Pending.Sample(Point.Position, Shift) &&
					Event.CheckPoint(Point.Position, Point.Bone, Shift, Limit * Limit, WasBroken))
				{
					Broken = true;
					if (WasBroken)
					{
						break;
					}
				}
			}
			if (Event.DisplacementSquared > 0.f)
			{
				Event.Pane = u32(Index);
				Breaks.push_back(Event);
			}
		}
		if (Broken && CrushedPanes)
		{
			if (CrushedPanes->empty())
			{
				CrushedPanes->resize(Layout.size(), 0);
			}
			(*CrushedPanes)[Index] = 1;
		}
		PaneDamage[Index] = u8((PaneDamage[Index] & Shot) | (Broken ? Crushed : 0));
		Changed |= WasBroken != (PaneDamage[Index] != 0);
	}
	if (Changed)
	{
		PublishGlass(Layout);
	}
	return Breaks;
}

bool CKinematics::GetBodyDentProfile(const BodyDent& Impact, const BodyDentPatch& Patch, const xr_vector<BodyDent>& Previous, BodyDentProfile& Profile) const
{
	if (!BodyDamage || !(Impact.Offset.square_magnitude() > 0.f && Patch.StepX > 0.f && Patch.StepY > 0.f))
	{
		return false;
	}
	// The snapshot can include hits not published to Pending yet (save during
	// cooldown, or several windows closing together). Rebuild just the CPU field.
	BodyDentField Field;
	Field.Settings = BodyDamage->Current.Settings;
	Field.SetDents(Previous);
	const auto& MeshField = BodyDamage->Current;
	Fvector Axis = Impact.Offset;
	Axis.normalize();
	Fvector Up;
	Up.crossproduct(Axis, Patch.Right);
	const float Radius = Impact.Radius * Field.Settings.RadiusFactor;
	BodyDentSampling::Projection Surface(Profile, Radius);
	xr_vector<BodyDentSampling::Vertex> Projected;
	const auto Collect = [&](const BodyDentPart& Part, CSkeletonX& Mesh, auto& Source)
	{
		const auto* Vertices = *Source;
		const u32 Count = Source.size();
		const bool Cached = !Part.Slots.empty();
		Projected.resize(Cached ? Part.Unique : Count);
		u32 Next = 0;
		for (u32 I = 0; I < Count; ++I)
		{
			const auto& Vertex = Vertices[I];
			const u32 Index = Cached ? Part.Slots[I] : I;
			if (Cached && Index != Next)
			{
				continue;
			}
			++Next;
			auto& P = Projected[Index];
			P.Rest = flt_max;
			if (!Cached && MeshField.IsRigid(Vertex))
			{
				continue;
			}
			Fvector Delta;
			Delta.sub(Vertex.P, Impact.Center);
			const float Rest = Delta.dotproduct(Axis);
			Fvector Shift;
			if (!Field.Dents.empty() && Field.Sample(Vertex.P, Shift))
			{
				Delta.add(Shift);
			}
			if (!_valid(Delta))
			{
				continue;
			}
			P.Rest = Rest;
			P.Current = Delta.dotproduct(Axis);
			P.X = Delta.dotproduct(Patch.Right) / Patch.StepX + float(BodyDentPatch::Columns / 2);
			P.Y = Delta.dotproduct(Up) / Patch.StepY + float(BodyDentPatch::Rows / 2);
			Surface.Point(P);
		}
		// Same full-detail index window as the CPU bullet mesh. A long
		// bumper may have no vertices at all in the middle of its face.
		if (!*Mesh.m_Indices)
		{
			return;
		}
		const u32 Start = Mesh.BulletIndexStart();
		const u32 Indices = Mesh.BulletIndexCount();
		if (Start > Mesh.m_Indices.size() || Indices > Mesh.m_Indices.size() - Start)
		{
			return;
		}
		const u32 Base = Mesh.BulletVertexStart();
		for (u32 I = 0; I + 2 < Indices; I += 3)
		{
			const u32 A = Base + Mesh.m_Indices[Start + I];
			const u32 B = Base + Mesh.m_Indices[Start + I + 1];
			const u32 C = Base + Mesh.m_Indices[Start + I + 2];
			if (A < Count && B < Count && C < Count)
			{
				if (Cached)
				{
					const u16 X = Part.Slots[A], Y = Part.Slots[B], Z = Part.Slots[C];
					if (X != u16(-1) && Y != u16(-1) && Z != u16(-1))
					{
						Surface.Triangle(Projected[X], Projected[Y], Projected[Z]);
					}
				}
				else
				{
					Surface.Triangle(Projected[A], Projected[B], Projected[C]);
				}
			}
		}
	};
	for (auto& Part : BodyDamage->BindMeshes)
	{
		// Projection::Record uses *rest* depth, even after previous hits.
		// Reject whole meshes only, keeping triangles crossing the slab.
		if (Part.Bounds.is_valid())
		{
			Fvector Center, Half;
			Part.Bounds.getcenter(Center);
			Part.Bounds.getradius(Half);
			const float Extent = std::abs(Axis.x) * Half.x + std::abs(Axis.y) * Half.y + std::abs(Axis.z) * Half.z;
			if (std::abs((Center - Impact.Center).dotproduct(Axis)) > Radius + Extent)
			{
				continue;
			}
		}
		Part.Prepare(MeshField, BodyDamage->LayoutMutex);
		if (Part.Rigid)
		{
			continue;
		}
		auto* Mesh = Part.Mesh;
		if (*Mesh->Vertices1W)
		{
			Collect(Part, *Mesh, Mesh->Vertices1W);
		}
		else if (*Mesh->Vertices2W)
		{
			Collect(Part, *Mesh, Mesh->Vertices2W);
		}
		else if (*Mesh->Vertices3W)
		{
			Collect(Part, *Mesh, Mesh->Vertices3W);
		}
		else if (*Mesh->Vertices4W)
		{
			Collect(Part, *Mesh, Mesh->Vertices4W);
		}
	}
	return Surface.HasSamples();
}

void BodyDentField::Imprint::InitBounds()
{
	const float Radius = std::sqrt(RadiusSquared);
	if (!Patch)
	{
		Bounds.min.mad(Center, Span.Axis, -Span.Back);
		Bounds.max = Bounds.min;
		Fvector End;
		End.mad(Center, Span.Axis, Span.Front);
		Bounds.modify(End);
		Bounds.grow(Radius + EPS_L);
		return;
	}
	// The zero extension of bilinear interpolation reaches one extra cell.
	Bounds.invalidate();
	for (int I = 0; I < Patch->Count; ++I)
	{
		if (Patch->Depth[I] || Patch->Stop[I] > 0.f)
		{
			Fvector Point;
			Point.mad(Center, Patch->Right, float(I % Patch->Columns - Patch->Columns / 2) * Patch->StepX);
			Point.mad(Up, float(I / Patch->Columns - Patch->Rows / 2) * Patch->StepY);
			Bounds.modify(Point);
		}
	}
	for (int K = 0; K < 3; ++K)
	{
		const float Extent = std::abs(Patch->Right[K]) * Patch->StepX +
			std::abs(Up[K]) * Patch->StepY + std::abs(Axis[K]) * Radius + EPS_L;
		Bounds.min[K] -= Extent;
		Bounds.max[K] += Extent;
	}
}

void BodyDentField::SetDents(const xr_vector<IKinematics::BodyDent>& Values)
{
	Dents.clear();
	for (const auto& Dent : Values)
	{
		const float Depth = Dent.Offset.magnitude();
		const float Radius = Dent.Radius * Settings.RadiusFactor;
		if (!(Depth > 0.f && Radius > 0.f))
		{
			continue;
		}
		auto& Output = Dents.emplace_back();
		Output.Center = Dent.Center;
		Output.Offset = Dent.Offset;
		Output.RadiusSquared = Radius * Radius;
		Output.Axis.mul(Dent.Offset, 1.f / Depth);
		Output.Span = Dent.Span;
		Output.Patch = Dent.Patch;
		if (Dent.Patch)
		{
			Output.Constrained = Dent.Patch->HasStop();
			Output.Up.crossproduct(Output.Axis, Dent.Patch->Right);
			float X = 0.f, Y = 0.f, Total = 0.f;
			for (int I = 0; I < Dent.Patch->Count; ++I)
			{
				const float Amount = float(Dent.Patch->Depth[I]);
				X += float(I % Dent.Patch->Columns - Dent.Patch->Columns / 2) * Amount;
				Y += float(I / Dent.Patch->Columns - Dent.Patch->Rows / 2) * Amount;
				Total += Amount;
			}
			if (Total > 0.f)
			{
				Output.PatchCenter.mul(Dent.Patch->Right, X * Dent.Patch->StepX / Total);
				Output.PatchCenter.mad(Output.Up, Y * Dent.Patch->StepY / Total);
			}
		}
		Output.InitBounds();
		if (Dent.Patch)
		{
			const float Step = std::min(Dent.Patch->StepX, Dent.Patch->StepY);
			const float MaxTwist = 0.065f * Settings.Randomness;
			Output.InverseFlowLimit = std::sqrt(1.f + MaxTwist * MaxTwist) / ((Output.Constrained ? 0.85f : 0.62f) * Step);
		}
		if (Output.Constrained)
		{
			// Normalize the shoulder at Base = 4/5. Limit sideways motion
			// to a fraction of a cell even when both controls are at maximum.
			constexpr float ShoulderPeakInverse = 3125.f / 256.f;
			Output.SpreadScale = Settings.Spread * Depth / Radius;
			Output.BuckleScale = 0.42f * Settings.Bulge * ShoulderPeakInverse * Depth / Radius;
			if (Settings.Bulge > 0.f)
			{
				Output.EdgeFlow = xr_make_shared<Imprint::Lip>(*Dent.Patch, 0.62f * Settings.Bulge * Depth);
			}
		}
		else
		{
			// Normalize r * (1-r^2)^2 at its peak r = 1/sqrt(5).
			constexpr float SpreadPeakInverse = 3.4938562f;
			Output.SpreadScale = Settings.Spread * SpreadPeakInverse * Depth / Radius;
		}
		if (Settings.Randomness > 0.f)
		{
			Output.InitWaves(Dent.Seed, Depth);
			if (Output.Constrained)
			{
				// Wide impacts bend long bumper panels. Keep the larger folds
				// coherent across adjacent triangles and duplicated UV seams.
				for (auto& Wave : Output.Waves)
				{
					Wave.mul(0.55f);
				}
			}
		}
	}
}

xr_vector<IKinematics::BodyDentGlassBreak> CKinematics::SetBodyDents(const xr_vector<BodyDent>& Dents, xr_vector<BodyDentLight>& Lights, xr_vector<BodyDentHinge>& Hinges, xr_vector<u8>* CrushedPanes)
{
	if (!BodyDamage)
	{
		return {};
	}
	xrCriticalSectionGuard Guard(BodyDamage->Mutex);
	const auto& Settings = BodyDamage->Pending.Settings;
	BodyDamage->Pending.SetDents(Dents);
	auto& Pending = BodyDamage->Pending;
	Pending.Hinges.clear();
	for (auto& Hinge : Hinges)
	{
		if (Pending.Sample(Hinge.Anchor, Hinge.Shift) && Hinge.Bone < LL_BoneCount() &&
			Hinge.Shift.square_magnitude() > EPS_S * EPS_S)
		{
			Pending.Hinges.push_back(Hinge);
		}
	}
	bool AnyBroken = false;
	for (auto& Light : Lights)
	{
		Pending.Sample(Light.Center, Light.Shift);
		AnyBroken |= Light.Broken();
	}
	// Include working neighbors when masking a shared bone. The closest lamp
	// owns its triangles even if another lamp just beside it is broken.
	if (AnyBroken)
	{
		Pending.Lights = Lights;
	}
	else
	{
		Pending.Lights.clear();
	}
	xr_vector<BodyDentGlassBreak> Breaks;
	if (GlassPanes && Settings.GlassLimit > 0.f)
	{
		Breaks = BodyDamage->UpdateGlass(*GlassPanes, CrushedPanes);
	}
	++BodyDamage->Revision;
	BodyDamage->Dirty = true;
	return Breaks;
}

void CKinematics::BodyDentState::PreparePose()
{
	// Called with the skeleton update lock. Publish the surface field only
	// when its matching pivot offsets are ready for this bone calculation.
	if (PoseFrame == RDEVICE.dwFrame)
	{
		return;
	}
	PoseFrame = RDEVICE.dwFrame;
	if (!Dirty)
	{
		return;
	}
	xrCriticalSectionGuard Guard(Mutex);
	for (const auto& Item : Pivots)
	{
		Fvector Shift;
		Pending.Sample(Item.Position, Shift);
		Item.ModelToParent.transform_dir(LocalOffsets[Item.Bone], Shift);
	}
	Posed.swap(Pending.Dents);
	PosedLights.swap(Pending.Lights);
	PosedHinges.swap(Pending.Hinges);
	Dirty = false;
	PoseChanged = true;
}

void CKinematics::BodyDentState::PrepareDraw()
{
	// Freeze one snapshot for the main view, secondary views and shadows.
	if (Frame == RDEVICE.dwFrame)
	{
		return;
	}
	Frame = RDEVICE.dwFrame;
	if (!PoseChanged && !GlassChanged)
	{
		return;
	}
	bool UpdatePose = false;
	bool UpdateGlassMask = false;
	{
		xrCriticalSectionGuard Guard(Mutex);
		if (GlassChanged)
		{
			Current.BrokenGlass = Pending.BrokenGlass;
			GlassChanged = false;
			UpdateGlassMask = true;
		}
		if (PoseChanged)
		{
			Current.Dents.swap(Posed);
			++DrawRevision;
			Current.Lights.swap(PosedLights);
			Current.Hinges.swap(PosedHinges);
			PoseChanged = false;
			UpdatePose = true;
		}
	}
	// Release graphics resources outside the gameplay lock. On glass-only
	// updates retain all unrelated meshes, including their dented vertices.
	if (UpdateGlassMask)
	{
		for (size_t I = 0; I < MaskedGlassChildren.size() && I < Surfaces.size(); ++I)
		{
			if (MaskedGlassChildren[I])
			{
				Surfaces[I].reset();
			}
		}
		MaskedGlassChildren.clear();
		for (const auto* Piece : Current.BrokenGlass)
		{
			if (Piece->Child >= MaskedGlassChildren.size())
			{
				MaskedGlassChildren.resize(size_t(Piece->Child) + 1, 0);
			}
			MaskedGlassChildren[Piece->Child] = 1;
			if (Piece->Child < Surfaces.size())
			{
				Surfaces[Piece->Child].reset();
			}
		}
	}
	if (!UpdatePose)
	{
		return;
	}
	Surfaces.clear();
	WheelOffsets.clear();
	for (const auto& Wheel : Wheels)
	{
		Fvector Shift;
		if (Current.Sample(Wheel.Center, Shift) && Shift.x * Shift.x + Shift.z * Shift.z > EPS_S * EPS_S)
		{
			WheelOffsets.push_back({ Wheel.Bone, Shift });
		}
	}
}

BodyDentSurface* CKinematics::BodyDentState::GetSurface(CSkeletonX& Mesh)
{
	const bool MaskGlass = Mesh.ChildIDX < MaskedGlassChildren.size() && MaskedGlassChildren[Mesh.ChildIDX];
	if (Mesh.ChildIDX == u16(-1) || (Current.Dents.empty() && !MaskGlass))
	{
		return nullptr;
	}
	if (Surfaces.size() <= Mesh.ChildIDX)
	{
		Surfaces.resize(size_t(Mesh.ChildIDX) + 1);
	}
	auto& Entry = Surfaces[Mesh.ChildIDX];
	if (!Entry)
	{
		Entry = xr_make_unique<BodyDentSurface>();
		BodyDentPart* Part = nullptr;
		if (Mesh.ChildIDX < BindMeshes.size() && BindMeshes[Mesh.ChildIDX].Mesh == &Mesh)
		{
			Part = &BindMeshes[Mesh.ChildIDX];
		}
		else
		{
			for (auto& Candidate : BindMeshes)
			{
				if (Candidate.Mesh == &Mesh)
				{
					Part = &Candidate;
					break;
				}
			}
		}
		const bool InRange = !Current.Dents.empty() && (!Part || !Part->Bounds.is_valid() || std::any_of(Current.Dents.begin(), Current.Dents.end(),
			[&](const BodyDentField::Imprint& Dent) { return Dent.Bounds.intersectAABB(Part->Bounds); }));
		if (InRange && Part)
		{
			Part->Prepare(Current, LayoutMutex);
		}
		// Broken light/glass masks still apply outside all dent bounds.
		Entry->Build(Mesh, Current, Part, InRange && (!Part || !Part->Rigid));
	}
	// Keep the empty entry as a negative cache, but let unaffected software
	// meshes reuse their ordinary vertex stream.
	return Entry->rm_geom || !Entry->Soft1.empty() || !Entry->Soft2.empty() || !Entry->Soft3.empty() || !Entry->Soft4.empty() ? Entry.get() : nullptr;
}

namespace
{
	void TranslatePivotBranch(const CBoneData& Bone, const Fvector& Shift, CBoneInstance* Pose)
	{
		auto& Instance = Pose[Bone.GetSelfID()];
		Instance.mTransform.c.add(Shift);
		Instance.mRenderTransform.c.add(Shift);
		for (const CBoneData* Child : Bone.children)
		{
			TranslatePivotBranch(*Child, Shift, Pose);
		}
	}
}

CBoneInstance* CKinematics::BodyDentState::ApplyPivotOffsets(CKinematics& Model, CBoneInstance* Pose, const Fmatrix& World)
{
	if (WheelOffsets.empty() && Current.Hinges.empty())
	{
		return Pose;
	}
	if (PivotFrame != RDEVICE.dwFrame)
	{
		PivotFrame = RDEVICE.dwFrame;
		PivotPoseUsed = false;
		const auto Translate = [&](u16 Bone, const Fvector& Shift)
		{
			if (Shift.square_magnitude() <= EPS_S * EPS_S)
			{
				return;
			}
			// Closed doors need no pose copy even when the hinge is dented.
			if (!PivotPoseUsed)
			{
				PivotPose.resize(Model.LL_BoneCount());
				for (size_t Index = 0; Index < PivotPose.size(); ++Index)
				{
					PivotPose[Index].mTransform = Pose[Index].mTransform;
					PivotPose[Index].mRenderTransform = Pose[Index].mRenderTransform;
				}
				PivotPoseUsed = true;
			}
			TranslatePivotBranch(Model.LL_GetData(Bone), Shift, PivotPose.data());
		};

		if (!WheelOffsets.empty())
		{
			// Project after pitch/roll so even a tilted chassis keeps axle height.
			Fvector Up(World.i.y, World.j.y, World.k.y);
			Up.normalize_safe();
			for (const auto& Wheel : WheelOffsets)
			{
				Translate(Wheel.Bone, IKinematics::BodyDentWheel::HorizontalShift(Wheel.Shift, Up));
			}
		}

		// Read both rotations from the original pose. Nested leaves inherit
		// the outer translation once and contribute only their own correction.
		for (const auto& Hinge : Current.Hinges)
		{
			const Fmatrix& Parent = Hinge.Parent < Model.LL_BoneCount() ? Pose[Hinge.Parent].mRenderTransform : Fidentity;
			Translate(Hinge.Bone, Hinge.Correction(Parent, Pose[Hinge.Bone].mRenderTransform));
		}
	}
	return PivotPoseUsed ? PivotPose.data() : Pose;
}
