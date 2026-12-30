#pragma once

#include "Kinematics.h"
#include <algorithm>
#include <cmath>

namespace BodyDentSampling
{
	using Grid = IKinematics::BodyDentPatch;

	// Grid coordinates are in samples. Both merging and drawing must read
	// the same field, including its zero extension outside the footprint.
	struct Lookup
	{
		int X, Y;
		float U, V;

		bool Init(const Grid& Patch, const Fvector& Up, const Fvector& Delta)
		{
			const float Col = Delta.dotproduct(Patch.Right) / Patch.StepX + float(Grid::Columns / 2);
			const float Row = Delta.dotproduct(Up) / Patch.StepY + float(Grid::Rows / 2);
			if (!(Col > -1.f && Col < Grid::Columns && Row > -1.f && Row < Grid::Rows))
			{
				return false;
			}
			X = int(std::floor(Col));
			Y = int(std::floor(Row));
			U = Col - float(X);
			V = Row - float(Y);
			return true;
		}

		template <typename T>
		float Interpolate(const T* Data, float& Dx, float& Dy, bool Mask = false) const
		{
			const auto Read = [&](int Col, int Row)
			{
				return Col >= 0 && Col < Grid::Columns && Row >= 0 && Row < Grid::Rows ?
					(Mask ? float(Data[Row * Grid::Columns + Col] != 0) : float(Data[Row * Grid::Columns + Col])) : 0.f;
			};
			const float A = Read(X, Y), B = Read(X + 1, Y);
			const float C = Read(X, Y + 1), D = Read(X + 1, Y + 1);
			const float Top = A + (B - A) * U, Bottom = C + (D - C) * U;
			Dx = (B - A) * (1.f - V) + (D - C) * V;
			Dy = Bottom - Top;
			return Top + (Bottom - Top) * V;
		}
	};

	// Apply only the shortfall after natural folds, rims and spread. A soft
	// knee preserves a few mm of relief and a nonzero normal derivative.
	inline float Press(const Grid& Patch, const Fvector& Up, const Fvector& Axis, const Fvector& Delta, float Relief, Fvector& Gradient)
	{
		Lookup Sample;
		if (!Sample.Init(Patch, Up, Delta))
		{
			return 0.f;
		}
		float Dx, Dy;
		const float Height = Sample.Interpolate(Patch.Stop, Dx, Dy);
		if (Height <= 0.f)
		{
			return 0.f;
		}
		float Mx, My;
		const float Coverage = Sample.Interpolate(Patch.Stop, Mx, My, true);
		if (Coverage <= 0.5f)
		{
			return 0.f;
		}
		const float Target = 0.001f * Height / Coverage;
		const float Gap = Target - Delta.dotproduct(Axis);
		if (Gap <= 0.f)
		{
			return 0.f;
		}
		const float T = 2.f * Coverage - 1.f;
		const float Fade = T * T * (3.f - 2.f * T);
		const float Slope = 12.f * T * (1.f - T);
		const float Ratio = Gap / (Gap + Relief);
		const float Correction = Gap * Ratio;
		const float Gain = Fade * Ratio * (2.f - Ratio);
		Gradient.mul(Axis, -Gain);
		const auto Partial = [&](float D, float M)
		{
			return Gain * (0.001f * D - Target * M) / Coverage + Correction * Slope * M;
		};
		Gradient.mad(Patch.Right, Partial(Dx, Mx) / Patch.StepX);
		Gradient.mad(Up, Partial(Dy, My) / Patch.StepY);
		return Correction * Fade;
	}

	struct Vertex
	{
		float X, Y, Rest, Current;
	};

	// Rasterize the deformed surface into the contact frame. Keep the
	// original depth of the winner too, since imprints use bind coordinates.
	class Projection
	{
		IKinematics::BodyDentProfile& Profile;
		float Radius;
		bool Found = false;

		void Record(int Col, int Row, float Rest, float Current)
		{
			const int Cell = Row * Grid::Columns + Col;
			if (std::abs(Rest) < Radius && Current < Profile.Current[Cell])
			{
				Profile.Rest[Cell] = Rest;
				Profile.Current[Cell] = Current;
				Found = true;
			}
		}

	public:
		Projection(IKinematics::BodyDentProfile& Output, float Reach) : Profile(Output), Radius(Reach)
		{
			std::fill_n(Profile.Rest, Grid::Count, flt_max);
			std::fill_n(Profile.Current, Grid::Count, flt_max);
		}

		bool HasSamples() const { return Found; }

		void Point(const Vertex& P)
		{
			if (P.X >= -0.5f && P.X < Grid::Columns - 0.5f && P.Y >= -0.5f && P.Y < Grid::Rows - 0.5f)
			{
				Record(int(P.X + 0.5f), int(P.Y + 0.5f), P.Rest, P.Current);
			}
		}

		void Triangle(const Vertex& A, const Vertex& B, const Vertex& C)
		{
			if (A.Rest == flt_max || B.Rest == flt_max || C.Rest == flt_max ||
				std::min({ A.Rest, B.Rest, C.Rest }) >= Radius || std::max({ A.Rest, B.Rest, C.Rest }) <= -Radius)
			{
				return;
			}
			const float Left = std::max(0.f, std::min({ A.X, B.X, C.X }));
			const float Right = std::min(float(Grid::Columns - 1), std::max({ A.X, B.X, C.X }));
			const float Top = std::max(0.f, std::min({ A.Y, B.Y, C.Y }));
			const float Bottom = std::min(float(Grid::Rows - 1), std::max({ A.Y, B.Y, C.Y }));
			if (std::ceil(Left) > Right || std::ceil(Top) > Bottom)
			{
				return;
			}
			const float Bx = B.X - A.X, By = B.Y - A.Y;
			const float Cx = C.X - A.X, Cy = C.Y - A.Y;
			const float Det = Bx * Cy - By * Cx;
			if (!(std::abs(Det) > EPS_S))
			{
				return;
			}
			const float Inv = 1.f / Det;
			for (int Row = int(std::ceil(Top)); Row <= int(Bottom); ++Row)
			{
				for (int Col = int(std::ceil(Left)); Col <= int(Right); ++Col)
				{
					const float Dx = float(Col) - A.X, Dy = float(Row) - A.Y;
					const float U = (Dx * Cy - Dy * Cx) * Inv;
					const float V = (Dy * Bx - Dx * By) * Inv;
					if (U >= -EPS_S && V >= -EPS_S && U + V <= 1.f + EPS_S)
					{
						const float W = 1.f - U - V;
						Record(Col, Row, A.Rest * W + B.Rest * U + C.Rest * V, A.Current * W + B.Current * U + C.Current * V);
					}
				}
			}
		}
	};
}
