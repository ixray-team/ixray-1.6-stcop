#pragma once

#include "../xrPhysics/PhysicsShell.h"
#include "../xrPhysics/PHContact.h"
#include "../xrPhysics/IPhysicsShellHolder.h"
#include "../xrEngine/GameMtlLib.h"
#include "../xrCore/Collision/xrCDB.h"
#include "../Include/xrRender/Kinematics.h"
#include <algorithm>
#include <array>
#include <cmath>

namespace CarDeformation
{
	using Patch = IKinematics::BodyDentPatch;
	using Shape = SPhysicsImpactShape;

	// Axis points from the obstacle into the vehicle. A larger signed height
	// is closer to the car. All samples are in the struck element's bind pose.
	struct ImpactGeometry
	{
		bool Static = false;
		Fmatrix WorldToBind{};
		float Tolerance = 0.f;
		xr_vector<Shape> Shapes;

		void Capture(const CPHContact* Contact, bool First, const Fmatrix& Inverse, const Fvector& Point, const Fvector& Size)
		{
			Static = false;
			Shapes.clear();
			if (!Contact || !_valid(Inverse) || !_valid(Contact->GetDepth()))
			{
				return;
			}
			WorldToBind = Inverse;
			Tolerance = std::clamp(Contact->GetDepth() + 0.06f, 0.08f, 0.6f);
			IPhysicsShellHolder* Object = Contact->GetObject(!First);
			if (!Object)
			{
				Static = !Contact->GetCharacter(!First);
				return;
			}

			// A shell may contain several separate parts on one bone. Anchor on
			// the actual colliding geom. No borrowed handles cross the callback.
			const CODEGeom* Hit = nullptr;
			Fmatrix Box;
			Fvector Bounds;
			if (!Contact->GetGeometryBox(!First, Box, Bounds, nullptr, &Hit) || !Hit)
			{
				return;
			}
			const float VehicleReach = Size.magnitude() + 0.5f;
			const auto Append = [&](const CODEGeom* Geom)
			{
				Shape Part;
				if (!PHGeomGetImpactShape(Geom, Part) || !_valid(Part.Form) || !_valid(Part.HalfSize) || !(Part.HalfSize.x > EPS))
				{
					return;
				}
				Fmatrix Local;
				Local.mul_43(Inverse, Part.Form);
				Part.Form = Local;
				const float Reach = VehicleReach + Part.HalfSize.magnitude();
				if (Geom == Hit || Point.distance_to_sqr(Local.c) <= Reach * Reach)
				{
					Shapes.push_back(Part);
				}
			};
			Append(Hit);
			auto* Shell = Object->ObjectPPhysicsShell();
			if (!Shell || Shapes.empty())
			{
				return;
			}
			constexpr size_t MaxParts = 32;
			for (u16 I = 0; I < Shell->get_ElementsNumber() && Shapes.size() < MaxParts; ++I)
			{
				auto* Element = Shell->get_ElementByStoreOrder(I);
				if (!Element || !Element->isActive())
				{
					continue;
				}
				for (u16 J = 0; J < Element->numberOfGeoms() && Shapes.size() < MaxParts; ++J)
				{
					const auto* Part = Element->geometry(J);
					if (Part && Part != Hit)
					{
						Append(Part);
					}
				}
			}
		}
	};

	// Intersect the complete line with a finite solid. Clipping both ends
	// handles a contact already inside the other shape and cylinder end caps.
	inline bool ShapeHeight(const Shape& Part, const Fvector& Point, const Fvector& Axis, float& Height)
	{
		Fvector Delta;
		Delta.sub(Point, Part.Form.c);
		const auto& Half = Part.HalfSize;
		float Low = -flt_max, High = flt_max;
		const auto Slab = [&](const Fvector& Normal, float Extent)
		{
			const float Origin = Delta.dotproduct(Normal);
			const float Speed = Axis.dotproduct(Normal);
			if (std::abs(Speed) < EPS_S)
			{
				return std::abs(Origin) <= Extent + EPS_S;
			}
			const float A = (-Extent - Origin) / Speed;
			const float B = (Extent - Origin) / Speed;
			Low = std::max(Low, std::min(A, B));
			High = std::min(High, std::max(A, B));
			return Low <= High;
		};
		if (Part.Type == Shape::Kind::Box)
		{
			if (!Slab(Part.Form.i, Half.x) || !Slab(Part.Form.j, Half.y) || !Slab(Part.Form.k, Half.z))
			{
				return false;
			}
		}
		else
		{
			Fvector Dir = Axis;
			if (Part.Type == Shape::Kind::Cylinder)
			{
				if (!Slab(Part.Form.j, Half.y))
				{
					return false;
				}
				Dir.mad(Part.Form.j, -Axis.dotproduct(Part.Form.j));
				Delta.mad(Part.Form.j, -Delta.dotproduct(Part.Form.j));
			}
			const float A = Dir.square_magnitude();
			const float B = Dir.dotproduct(Delta);
			const float C = Delta.square_magnitude() - Half.x * Half.x;
			if (A > EPS_S * EPS_S)
			{
				const float Discriminant = B * B - A * C;
				if (!(Discriminant >= 0.f))
				{
					return false;
				}
				const float Root = std::sqrt(Discriminant);
				Low = std::max(Low, (-B - Root) / A);
				High = std::min(High, (-B + Root) / A);
			}
			else if (C > 0.f)
			{
				return false;
			}
		}
		Height = High;
		return Low <= High && std::isfinite(High) && High < flt_max;
	}

	struct ImpactTriangle
	{
		Fvector A, Edge, Side, Normal;
		float Denominator;

		bool Init(const Fvector& First, const Fvector& Second, const Fvector& Third, const Fvector& Axis)
		{
			A = First;
			Edge.sub(Second, A);
			Side.sub(Third, A);
			Normal.crossproduct(Edge, Side);
			Denominator = Normal.dotproduct(Axis);
			const float Area2 = Normal.square_magnitude();
			// Ignore nearly edge-on faces, in particular the floor at a wall.
			return Area2 > EPS_S * EPS_S && Denominator * Denominator > 0.0625f * Area2;
		}

		bool Height(const Fvector& Point, const Fvector& Axis, float& Value) const
		{
			Fvector Delta, Cross;
			Delta.sub(Point, A);
			Cross.crossproduct(Delta, Axis);
			const float U = -Cross.dotproduct(Side) / Denominator;
			const float V = Cross.dotproduct(Edge) / Denominator;
			if (U < -EPS_S || V < -EPS_S || U + V > 1.f + EPS_S)
			{
				return false;
			}
			Value = -Delta.dotproduct(Normal) / Denominator;
			return std::isfinite(Value);
		}
	};

	// Diagnostics are attached to a single impact, not to the render frame.
	struct ImpactInfo
	{
		const char* Result = "no_geometry";
		const char* Support = "none";
		int Covered = 0;
		int Samples = 0;
		int Pressed = 0;
		float Stroke = 0.f;
		float First = 0.f;
	};

	struct ImpactScratch
	{
		ImpactInfo Info;
		xr_vector<ImpactTriangle> Triangles;
		float Surface[Patch::Count];
		IKinematics::BodyDentProfile Profile;
	};

	struct ImpactPlane
	{
		Fvector Center, Up, Axis;
		Patch Grid;

		struct Rectangle
		{
			int Left = 0, Right = -1, Top = 0, Bottom = -1;
			Fvector Normal{};
			float Origin = 0.f;
		};
		Rectangle Wall;

		bool Init(const Fvector& Point, const Fvector& Inward, const Fvector& ModelCenter, const Fvector& Size)
		{
			if (!_valid(Size) || Size.x <= EPS || Size.y <= EPS || Size.z <= EPS || Size.square_magnitude() > 40000.f)
			{
				return false;
			}
			Axis = Inward;
			// Project the longest tangential vehicle axis. Use stable lattice
			// coordinates even if the first contacting corner alternates.
			int Best = 0;
			float Longest = 0.f;
			for (int I = 0; I < 3; ++I)
			{
				const float Score = Size[I] * (1.f - std::abs(Axis[I]));
				if (Score > Longest)
				{
					Longest = Score;
					Best = I;
				}
			}
			Grid = {};
			Grid.Right.mul(Axis, -Axis[Best]);
			Grid.Right[Best] += 1.f;
			if (Grid.Right.square_magnitude() <= EPS_L)
			{
				return false;
			}
			Grid.Right.normalize();
			Up.crossproduct(Axis, Grid.Right);
			const auto Extent = [&](const Fvector& Direction)
			{
				return std::abs(Direction.x) * Size.x + std::abs(Direction.y) * Size.y + std::abs(Direction.z) * Size.z;
			};
			Grid.StepX = std::max(0.025f, Extent(Grid.Right) / float(Patch::Columns - 1));
			Grid.StepY = std::max(0.025f, Extent(Up) / float(Patch::Rows - 1));
			Fvector Delta;
			Delta.sub(Point, ModelCenter);
			Center.mad(ModelCenter, Axis, Delta.dotproduct(Axis));
			return _valid(Center);
		}

		Fvector Sample(int I) const
		{
			Fvector GridPoint = Center;
			GridPoint.mad(Grid.Right, float(I % Patch::Columns - Patch::Columns / 2) * Grid.StepX);
			GridPoint.mad(Up, float(I / Patch::Columns - Patch::Rows / 2) * Grid.StepY);
			return GridPoint;
		}

		bool GatherStatic(CObjectSpace& Space, const ImpactGeometry& Geometry, float Reach, ImpactScratch& Scratch) const
		{
			Fvector Extent;
			for (int I = 0; I < 3; ++I)
			{
				Extent[I] = std::abs(Grid.Right[I]) * Grid.StepX * float(Patch::Columns / 2) +
					std::abs(Up[I]) * Grid.StepY * float(Patch::Rows / 2) + std::abs(Axis[I]) * Reach;
			}
			Fmatrix BindToWorld;
			BindToWorld.invert(Geometry.WorldToBind);
			Fbox Bounds;
			Bounds.xform(Fbox().set(Center - Extent, Center + Extent), BindToWorld);
			CDB::COLLIDER Collider;
			Collider.box_query(Space, Bounds);
			Scratch.Info.Result = "no_triangles";
			auto& Triangles = Scratch.Triangles;
			Triangles.clear();
			for (const auto& Hit : Collider.r_vec())
			{
				const auto& Face = Hit.model->get_tris()[Hit.tris_id];
				if (GMLib.GetMaterialByIdx(Face.material)->Flags.test(SGameMtl::flPassable))
				{
					continue;
				}
				Fmatrix ToBind;
				ToBind.mul_43(Geometry.WorldToBind, Hit.ModelWorldTransform);
				Fvector Points[3];
				float Min = flt_max, Max = -flt_max;
				for (int I = 0; I < 3; ++I)
				{
					ToBind.transform_tiny(Points[I], Hit.model->get_verts()[Face.verts[I]]);
					const float Height = (Points[I] - Center).dotproduct(Axis);
					Min = std::min(Min, Height);
					Max = std::max(Max, Height);
				}
				ImpactTriangle Triangle;
				if (Min <= Reach && Max >= -Reach && Triangle.Init(Points[0], Points[1], Points[2], Axis))
				{
					// Prefer a local dent over an arbitrary prefix of a dense mesh.
					if (Triangles.size() >= 256)
					{
						Scratch.Info.Result = "triangle_limit";
						return false;
					}
					Triangles.push_back(Triangle);
				}
			}
			return !Triangles.empty();
		}

		// Inscribe a rectangle containing the contact. Require support at
		// nodes and half steps, including between rows, so two independent
		// strips cannot qualify just because their combined bounds are wide.
		template <typename Supported>
		void FindWall(int AnchorCell, Supported&& Covers)
		{
			const int Ax = AnchorCell % Patch::Columns, Ay = AnchorCell / Patch::Columns;
			constexpr int Lines = 2 * Patch::Rows - 1;
			int Left[Lines], Right[Lines];
			for (int Y = 0; Y < Lines; ++Y)
			{
				Fvector Point;
				Point.mad(Center, Up, float(Y - Patch::Rows + 1) * 0.5f * Grid.StepY);
				const auto SupportedAt = [&](int X)
				{
					Fvector Position;
					Position.mad(Point, Grid.Right, float(X - Patch::Columns + 1) * 0.5f * Grid.StepX);
					return Covers(Position, X, Y);
				};
				if (!SupportedAt(Ax * 2))
				{
					Left[Y] = Patch::Columns;
					Right[Y] = -1;
					continue;
				}
				int L = Ax * 2, R = Ax * 2;
				while (L > 0 && SupportedAt(L - 1))
				{
					--L;
				}
				while (R < (Patch::Columns - 1) * 2 && SupportedAt(R + 1))
				{
					++R;
				}
				Left[Y] = (L + 1) / 2;
				Right[Y] = R / 2;
			}

			int Best = 0;
			for (int Top = 0; Top <= Ay; ++Top)
			{
				int L = 0, R = Patch::Columns - 1;
				for (int Y = Top * 2; Y < Lines; ++Y)
				{
					L = std::max(L, Left[Y]);
					R = std::min(R, Right[Y]);
					if (R - L < 3 || float(R - L) * Grid.StepX < 0.75f)
					{
						break;
					}
					const int Bottom = Y / 2;
					if (Y % 2 || Bottom < Ay || Bottom - Top < 3 || float(Bottom - Top) * Grid.StepY < 0.75f)
					{
						continue;
					}
					const int Area = (R - L) * (Bottom - Top);
					if (Area > Best)
					{
						Best = Area;
						Wall = { L, R, Top, Bottom };
					}
				}
			}
		}

		// Only visit the half-grid cells under each triangle. Depth and
		// coplanar support are distinct: a nearer face can hide a wall.
		static constexpr int HalfColumns = 2 * Patch::Columns - 1;
		static constexpr int HalfRows = 2 * Patch::Rows - 1;
		using SupportMask = std::array<bool, HalfColumns * HalfRows>;

		void ProjectStatic(ImpactScratch& Scratch, float Low, float High, const Fvector& Contact,
			float Anchor, const Fvector& Face, float Parallel, float Seam, bool CheckWall, SupportMask& Support) const
		{
			std::fill_n(Scratch.Surface, Patch::Count, -flt_max);
			for (const auto& Tri : Scratch.Triangles)
			{
				const bool WallFace = CheckWall && Tri.Denominator * Tri.Denominator >= Parallel * Parallel * Tri.Normal.square_magnitude();
				const auto Range = [&](const Fvector& Direction, float Step, int Count, int& Start, int& End)
				{
					const float Scale = 2.f / Step;
					const float A = (Tri.A - Center).dotproduct(Direction) * Scale + float(Count / 2);
					const float B = A + Tri.Edge.dotproduct(Direction) * Scale;
					const float C = A + Tri.Side.dotproduct(Direction) * Scale;
					const float Min = std::min({ A, B, C }), Max = std::max({ A, B, C });
					const float Pad = 0.001f + 4.f * EPS_S * (Max - Min);
					if (!(Max + Pad >= 0.f && Min - Pad <= float(Count - 1)))
					{
						return false;
					}
					Start = int(std::ceil(std::max(0.f, Min - Pad)));
					End = int(std::min(float(Count - 1), Max + Pad));
					if (!WallFace)
					{
						Start += Start & 1;
					}
					return Start <= End;
				};
				int Left, Right, Top, Bottom;
				if (!Range(Grid.Right, Grid.StepX, HalfColumns, Left, Right) || !Range(Up, Grid.StepY, HalfRows, Top, Bottom))
				{
					continue;
				}
				const int Stride = WallFace ? 1 : 2;
				for (int Y = Top; Y <= Bottom; Y += Stride)
				{
					Fvector Row;
					Row.mad(Center, Up, float(Y - HalfRows / 2) * 0.5f * Grid.StepY);
					for (int X = Left; X <= Right; X += Stride)
					{
						Fvector Point;
						Point.mad(Row, Grid.Right, float(X - HalfColumns / 2) * 0.5f * Grid.StepX);
						float Z;
						if (!Tri.Height(Point, Axis, Z))
						{
							continue;
						}
						if (((X | Y) & 1) == 0 && Z >= Low && Z <= High)
						{
							float& Height = Scratch.Surface[(Y / 2) * Patch::Columns + X / 2];
							Height = std::max(Height, Z);
						}
						if (WallFace && std::abs(Z - (Anchor - (Point - Contact).dotproduct(Face))) <= Seam)
						{
							Support[Y * HalfColumns + X] = true;
						}
					}
				}
			}
		}

		bool SampleObstacle(const ImpactGeometry& Geometry, const Fvector& Contact, float Depth, ImpactScratch& Scratch)
		{
			Wall = {};
			Scratch.Info.Result = "anchor_miss";
			float Anchor = flt_max;
			Fvector Face{};
			// A curved surface is never a wall, even when its local tangent
			// or a neighboring box happens to line up with the contact normal.
			constexpr float Parallel = 0.9986f; // About three degrees.
			constexpr float Seam = 0.008f;
			if (Geometry.Static)
			{
				for (const auto& Tri : Scratch.Triangles)
				{
					float Z;
					if (Tri.Height(Contact, Axis, Z) && std::abs(Z) < std::abs(Anchor))
					{
						Anchor = Z;
						Face.mul(Tri.Normal, 1.f / Tri.Denominator);
					}
				}
			}
			else if (Geometry.Shapes.empty() || !ShapeHeight(Geometry.Shapes.front(), Contact, Axis, Anchor))
			{
				return false;
			}
			if (std::abs(Anchor) > Geometry.Tolerance)
			{
				return false;
			}
			if (!Geometry.Static && Geometry.Shapes.front().Type == Shape::Kind::Box)
			{
				const auto& Box = Geometry.Shapes.front();
				const Fvector Basis[] = { Box.Form.i, Box.Form.j, Box.Form.k };
				for (int I = 0; I < 3; ++I)
				{
					const float Dot = Basis[I].dotproduct(Axis);
					if (std::abs(Dot) >= Parallel)
					{
						const float Side = (Contact - Box.Form.c).dotproduct(Basis[I]) + Anchor * Dot;
						if (std::abs(Side - std::copysign(Box.HalfSize[I], Dot)) <= Seam)
						{
							Face.mul(Basis[I], 1.f / Dot);
						}
					}
				}
			}
			const auto HeightAt = [&](const Fvector& Point)
			{
				float Height = -flt_max;
				const auto Cover = [&](float Z)
				{
					// Limit the slab to the stroke. Don't let an unrelated wall
					// or a second layer behind a thin panel take over the hit.
					if (Z >= Anchor - Depth - 0.1f && Z <= Anchor + Geometry.Tolerance)
					{
						Height = std::max(Height, Z);
					}
				};
				float Z;
				if (Geometry.Static)
				{
					for (const auto& Tri : Scratch.Triangles)
					{
						if (Tri.Height(Point, Axis, Z))
						{
							Cover(Z);
						}
					}
				}
				else
				{
					for (const auto& Part : Geometry.Shapes)
					{
						if (ShapeHeight(Part, Point, Axis, Z))
						{
							Cover(Z);
						}
					}
				}
				return Height;
			};
			// A narrow post can fall entirely between two columns. Preserve
			// stable coordinates for broad faces and align one node only if
			// the grid would miss the recorded contact.
			const Fvector Delta = Contact - Center;
			const int Col = std::clamp(int(std::round(Delta.dotproduct(Grid.Right) / Grid.StepX)), -Patch::Columns / 2, Patch::Columns / 2);
			const int Row = std::clamp(int(std::round(Delta.dotproduct(Up) / Grid.StepY)), -Patch::Rows / 2, Patch::Rows / 2);
			const int AnchorCell = Patch::Count / 2 + Row * Patch::Columns + Col;
			const Fvector Nearest = Sample(AnchorCell);
			// A second part behind a post may cover the nearest node even
			// though the struck primitive falls between samples.
			float NearestHeight;
			const bool OnAnchor = Geometry.Static ?
				std::abs(HeightAt(Nearest) - Anchor) <= Seam :
				ShapeHeight(Geometry.Shapes.front(), Nearest, Axis, NearestHeight) && std::abs(NearestHeight - Anchor) <= Seam;
			if (!OnAnchor)
			{
				Center.add(Contact - Nearest);
			}
			const float Length2 = Face.square_magnitude();
			const bool CheckWall = Length2 > EPS && Length2 <= 1.f / (Parallel * Parallel);
			SupportMask Support{};
			if (Geometry.Static)
			{
				ProjectStatic(Scratch, Anchor - Depth - 0.1f, Anchor + Geometry.Tolerance,
					Contact, Anchor, Face, Parallel, Seam, CheckWall, Support);
			}
			else
			{
				for (int I = 0; I < Patch::Count; ++I)
				{
					Scratch.Surface[I] = HeightAt(Sample(I));
				}
			}
			Scratch.Info.Covered = 0;
			for (float Height : Scratch.Surface)
			{
				Scratch.Info.Covered += Height != -flt_max;
			}
			if (Scratch.Surface[AnchorCell] == -flt_max)
			{
				Scratch.Info.Result = "no_coverage";
				return false;
			}
			Scratch.Info.Support = "local";
			if (CheckWall)
			{
				FindWall(AnchorCell, [&](const Fvector& Point, int X, int Y)
				{
					if (Geometry.Static)
					{
						return Support[Y * HalfColumns + X];
					}
					const float Expected = Anchor - (Point - Contact).dotproduct(Face);
					float Z;
					return ShapeHeight(Geometry.Shapes.front(), Point, Axis, Z) && std::abs(Z - Expected) <= Seam;
				});
				if (Wall.Right >= Wall.Left)
				{
					Scratch.Info.Support = Geometry.Static ? "wall" : "box_face";
					Wall.Normal = Face;
					Wall.Origin = Anchor - (Center - Contact).dotproduct(Face);
				}
			}
			return true;
		}

		bool Crush(ImpactScratch& Scratch, float Stroke, float Maximum)
		{
			auto& Info = Scratch.Info;
			Info.Samples = 0;
			Info.Pressed = 0;
			Info.Result = "no_overlap";
			const auto& Profile = Scratch.Profile;
			float First = flt_max;
			for (int I = 0; I < Patch::Count; ++I)
			{
				if (Scratch.Surface[I] != -flt_max && Profile.Current[I] != flt_max)
				{
					++Info.Samples;
					First = std::min(First, Profile.Current[I] - Scratch.Surface[I]);
				}
			}
			if (First == flt_max || !(Stroke > EPS))
			{
				return false;
			}
			float Rest = flt_max;
			for (int I = 0; I < Patch::Count; ++I)
			{
				if (Scratch.Surface[I] == -flt_max || Profile.Current[I] == flt_max)
				{
					continue;
				}
				const float Gap = Profile.Current[I] - Scratch.Surface[I] - First;
				const float Weight = std::clamp(1.f - Gap / Stroke, 0.f, 1.f);
				Grid.Depth[I] = u8(255.f * Weight + 0.5f);
				if (Grid.Depth[I])
				{
					Rest = std::min(Rest, Profile.Rest[I]);
				}
			}
			if (Rest == flt_max)
			{
				return false;
			}
			// A sparse panel can have widely spaced vertices. Interpolate the
			// missing vehicle samples only where the obstacle actually exists.
			for (int I = 0; I < Patch::Count; ++I)
			{
				if (Scratch.Surface[I] == -flt_max || Profile.Current[I] != flt_max)
				{
					continue;
				}
				int Sum = 0, Count = 0;
				for (int Row = std::max(0, I / Patch::Columns - 1); Row <= std::min(Patch::Rows - 1, I / Patch::Columns + 1); ++Row)
				{
					for (int Col = std::max(0, I % Patch::Columns - 1); Col <= std::min(Patch::Columns - 1, I % Patch::Columns + 1); ++Col)
					{
						const int Other = Row * Patch::Columns + Col;
						if (Profile.Current[Other] != flt_max && Scratch.Surface[Other] != -flt_max)
						{
							Sum += Grid.Depth[Other];
							++Count;
						}
					}
				}
				if (Count)
				{
					Grid.Depth[I] = u8(Sum / Count);
				}
			}
			Info.First = First;
			Info.Result = "patch";
			// The first point on the *current* contour sets the stroke. Store
			// absolute limits in the rest frame, not extra offsets to sum.
			for (int Row = Wall.Top; Row <= Wall.Bottom; ++Row)
			{
				for (int Col = Wall.Left; Col <= Wall.Right; ++Col)
				{
					const int I = Row * Patch::Columns + Col;
					const float Face = Wall.Origin - (Sample(I) - Center).dotproduct(Wall.Normal);
					if (Scratch.Surface[I] == -flt_max || std::abs(Scratch.Surface[I] - Face) > 0.008f)
					{
						continue;
					}
					const float Target = First + Stroke + Face - Rest;
					Grid.Stop[I] = u16(std::clamp(Target, 0.f, Maximum) * 1000.f + 0.5f);
					Info.Pressed += Grid.Stop[I] != 0;
				}
			}
			Center.mad(Axis, Rest);
			return true;
		}
	};
}
