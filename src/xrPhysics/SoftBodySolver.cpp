#include "StdAfx.h"
#include "SoftBodySolver.h"

#include <algorithm>
#include <array>
#include <bit>
#include <cmath>

// The solver is unusably slow without optimization, so Debug optimizes this file too.
#if defined(DEBUG) && defined(_MSC_VER) && !defined(__clang__)
#pragma optimize("gty", on)
#endif

namespace SoftBodyMath
{
	// Deep overlaps are resolved at this speed instead of in one substep.
	constexpr float MaxRecoverySpeed = 3.f;
	// Limit of a particle path in one substep, in contact radii.
	constexpr float MaxMove = 0.9f;
	constexpr float MaxSubsteps = 8.f;
	// A particle can be this far behind a face of another body and still return to the front.
	constexpr float BackTolerance = 0.005f;

	static ICF Fvector Cross(const Fvector& A, const Fvector& B)
	{
		return Fvector().crossproduct(A, B);
	}

	static ICF float Volume(const Fvector& A, const Fvector& B, const Fvector& C, const Fvector& D)
	{
		return Cross(B - A, C - A).dotproduct(D - A) / 6.f;
	}

	// Barycentric coordinates of the triangle point closest to the given one.
	static ICF Fvector ClosestWeights(const Fvector& Point, const Fvector (&Triangle)[3])
	{
		const Fvector& A = Triangle[0];
		const Fvector& B = Triangle[1];
		const Fvector& C = Triangle[2];
		const Fvector AB = B - A;
		const Fvector AC = C - A;

		const Fvector AP = Point - A;
		const float D1 = AB.dotproduct(AP);
		const float D2 = AC.dotproduct(AP);
		if (D1 <= 0.f && D2 <= 0.f)
		{
			return Fvector(1.f, 0.f, 0.f);
		}

		const Fvector BP = Point - B;
		const float D3 = AB.dotproduct(BP);
		const float D4 = AC.dotproduct(BP);
		if (D3 >= 0.f && D4 <= D3)
		{
			return Fvector(0.f, 1.f, 0.f);
		}

		const float VC = D1 * D4 - D3 * D2;
		if (VC <= 0.f && D1 >= 0.f && D3 <= 0.f)
		{
			const float T = D1 / (D1 - D3);
			return Fvector(1.f - T, T, 0.f);
		}

		const Fvector CP = Point - C;
		const float D5 = AB.dotproduct(CP);
		const float D6 = AC.dotproduct(CP);
		if (D6 >= 0.f && D5 <= D6)
		{
			return Fvector(0.f, 0.f, 1.f);
		}

		const float VB = D5 * D2 - D1 * D6;
		if (VB <= 0.f && D2 >= 0.f && D6 <= 0.f)
		{
			const float T = D2 / (D2 - D6);
			return Fvector(1.f - T, 0.f, T);
		}

		const float VA = D3 * D6 - D5 * D4;
		if (VA <= 0.f && D4 >= D3 && D5 >= D6)
		{
			const float T = (D4 - D3) / ((D4 - D3) + (D5 - D6));
			return Fvector(0.f, 1.f - T, T);
		}

		const float Scale = 1.f / (VA + VB + VC);
		return Fvector(1.f - (VB + VC) * Scale, VB * Scale, VC * Scale);
	}

	static ICF Fvector Mix(const Fvector (&Triangle)[3], const Fvector& Weights)
	{
		return Triangle[0] * Weights.x + Triangle[1] * Weights.y + Triangle[2] * Weights.z;
	}

	static ICF Fvector ClosestPoint(const Fvector& Point, const Fvector (&Triangle)[3])
	{
		return Mix(Triangle, ClosestWeights(Point, Triangle));
	}

	static ICF bool IsInBox(const Fvector& Point, const Fbox& Box, float Margin)
	{
		return Point.x > Box.min.x - Margin && Point.x < Box.max.x + Margin &&
			Point.y > Box.min.y - Margin && Point.y < Box.max.y + Margin &&
			Point.z > Box.min.z - Margin && Point.z < Box.max.z + Margin;
	}

	static ICF Fbox TriangleBox(const Fvector (&Triangle)[3])
	{
		Fbox Box;
		Box.invalidate();
		Box.modify(Triangle[0]);
		Box.modify(Triangle[1]);
		Box.modify(Triangle[2]);
		return Box;
	}
}

// Four vectors at once, one per lane.
namespace SoftBodySimd
{
	constexpr u32 Lanes = 4;

	struct SVectors
	{
		__m128 X;
		__m128 Y;
		__m128 Z;
	};

	static ICF SVectors operator+(const SVectors& A, const SVectors& B)
	{
		return { _mm_add_ps(A.X, B.X), _mm_add_ps(A.Y, B.Y), _mm_add_ps(A.Z, B.Z) };
	}

	static ICF SVectors operator-(const SVectors& A, const SVectors& B)
	{
		return { _mm_sub_ps(A.X, B.X), _mm_sub_ps(A.Y, B.Y), _mm_sub_ps(A.Z, B.Z) };
	}

	static ICF SVectors operator*(const SVectors& A, __m128 Scale)
	{
		return { _mm_mul_ps(A.X, Scale), _mm_mul_ps(A.Y, Scale), _mm_mul_ps(A.Z, Scale) };
	}

	static ICF __m128 Dot(const SVectors& A, const SVectors& B)
	{
		return _mm_add_ps(_mm_add_ps(_mm_mul_ps(A.X, B.X), _mm_mul_ps(A.Y, B.Y)), _mm_mul_ps(A.Z, B.Z));
	}

	static ICF SVectors Cross(const SVectors& A, const SVectors& B)
	{
		return
		{
			_mm_sub_ps(_mm_mul_ps(A.Y, B.Z), _mm_mul_ps(A.Z, B.Y)),
			_mm_sub_ps(_mm_mul_ps(A.Z, B.X), _mm_mul_ps(A.X, B.Z)),
			_mm_sub_ps(_mm_mul_ps(A.X, B.Y), _mm_mul_ps(A.Y, B.X))
		};
	}

	static ICF SVectors Splat(const Fvector& Value)
	{
		return { _mm_set1_ps(Value.x), _mm_set1_ps(Value.y), _mm_set1_ps(Value.z) };
	}

	// Fvector has no padding, so the fourth float must not be touched.
	static ICF __m128 LoadOne(const Fvector& Source)
	{
		const __m128 Low = _mm_loadl_pi(_mm_setzero_ps(), reinterpret_cast<const __m64*>(&Source.x));
		return _mm_movelh_ps(Low, _mm_load_ss(&Source.z));
	}

	static ICF void StoreOne(Fvector& Target, __m128 Value)
	{
		_mm_storel_pi(reinterpret_cast<__m64*>(&Target.x), Value);
		_mm_store_ss(&Target.z, _mm_movehl_ps(Value, Value));
	}

	static ICF SVectors Load(const Fvector* Source, const u32 (&Indices)[Lanes])
	{
		__m128 Row0 = LoadOne(Source[Indices[0]]);
		__m128 Row1 = LoadOne(Source[Indices[1]]);
		__m128 Row2 = LoadOne(Source[Indices[2]]);
		__m128 Row3 = LoadOne(Source[Indices[3]]);
		_MM_TRANSPOSE4_PS(Row0, Row1, Row2, Row3);
		return { Row0, Row1, Row2 };
	}

	static ICF void Store(Fvector* Target, const u32 (&Indices)[Lanes], const SVectors& Value)
	{
		__m128 Row0 = Value.X;
		__m128 Row1 = Value.Y;
		__m128 Row2 = Value.Z;
		__m128 Row3 = _mm_setzero_ps();
		_MM_TRANSPOSE4_PS(Row0, Row1, Row2, Row3);
		StoreOne(Target[Indices[0]], Row0);
		StoreOne(Target[Indices[1]], Row1);
		StoreOne(Target[Indices[2]], Row2);
		StoreOne(Target[Indices[3]], Row3);
	}

	// Particles prepared for the search of contacts.
	struct SPointBlock
	{
		float X[Lanes];
		float Y[Lanes];
		float Z[Lanes];
		u32 Particles[Lanes];
	};

	class CPointBlocks
	{
		xr_vector<SPointBlock> Blocks;
		u32 Count = 0;

	public:
		bool IsEmpty() const { return Count == 0; }

		void Add(const Fvector& Position, u32 Particle)
		{
			const u32 Lane = Count % Lanes;
			if (Lane == 0)
			{
				// Empty lanes are out of reach of any triangle.
				constexpr float Far = 1.e15f;
				SPointBlock& Block = Blocks.emplace_back();
				std::fill_n(Block.X, Lanes, Far);
				std::fill_n(Block.Y, Lanes, Far);
				std::fill_n(Block.Z, Lanes, Far);
			}
			SPointBlock& Block = Blocks.back();
			Block.X[Lane] = Position.x;
			Block.Y[Lane] = Position.y;
			Block.Z[Lane] = Position.z;
			Block.Particles[Lane] = Particle;
			++Count;
		}

		// Calls Found for particles inside the grown box of the triangle that are
		// less than Front before its plane and less than Back behind it.
		template <typename TCallback>
		void ForEachNear(const Fvector (&Triangle)[3], float Front, float Back, const TCallback& Found) const
		{
			Fvector Normal = SoftBodyMath::Cross(Triangle[1] - Triangle[0], Triangle[2] - Triangle[0]);
			const float Length = Normal.magnitude();
			if (Length < 1.e-10f)
			{
				return;
			}
			Normal *= 1.f / Length;

			Fbox Box = SoftBodyMath::TriangleBox(Triangle);
			Box.grow(Front);
			const SVectors Min = Splat(Box.min);
			const SVectors Max = Splat(Box.max);
			const SVectors Direction = Splat(Normal);
			const SVectors Corner = Splat(Triangle[0]);
			const __m128 Nearest = _mm_set1_ps(-Back);
			const __m128 Farthest = _mm_set1_ps(Front);
			for (const SPointBlock& Block : Blocks)
			{
				const SVectors Points = { _mm_loadu_ps(Block.X), _mm_loadu_ps(Block.Y), _mm_loadu_ps(Block.Z) };
				__m128 IsNear = _mm_and_ps(_mm_cmpgt_ps(Points.X, Min.X), _mm_cmplt_ps(Points.X, Max.X));
				IsNear = _mm_and_ps(IsNear, _mm_and_ps(_mm_cmpgt_ps(Points.Y, Min.Y), _mm_cmplt_ps(Points.Y, Max.Y)));
				IsNear = _mm_and_ps(IsNear, _mm_and_ps(_mm_cmpgt_ps(Points.Z, Min.Z), _mm_cmplt_ps(Points.Z, Max.Z)));
				if (_mm_movemask_ps(IsNear) == 0)
				{
					continue;
				}
				const __m128 Distance = Dot(Direction, Points - Corner);
				IsNear = _mm_and_ps(IsNear, _mm_and_ps(_mm_cmpgt_ps(Distance, Nearest), _mm_cmplt_ps(Distance, Farthest)));
				for (u32 Mask = u32(_mm_movemask_ps(IsNear)); Mask != 0; Mask &= Mask - 1)
				{
					Found(Block.Particles[std::countr_zero(Mask)]);
				}
			}
		}
	};
}

Fvector SSoftBodyRigid::PointVelocity(const Fvector& Point) const
{
	return Linear + SoftBodyMath::Cross(Angular, Point - Center);
}

float SSoftBodyRigid::InvMassAt(const Fvector& Point, const Fvector& Direction) const
{
	if (InvMass <= 0.f)
	{
		return 0.f;
	}
	const Fvector Arm = SoftBodyMath::Cross(Point - Center, Direction);
	const Fvector Turn(InvInertia[0].dotproduct(Arm), InvInertia[1].dotproduct(Arm), InvInertia[2].dotproduct(Arm));
	return InvMass + Arm.dotproduct(Turn);
}

void SSoftBodyRigid::ApplyImpulse(const Fvector& Point, const Fvector& Impulse)
{
	if (InvMass <= 0.f)
	{
		return;
	}
	Linear += Impulse * InvMass;
	const Fvector Torque = SoftBodyMath::Cross(Point - Center, Impulse);
	Angular += Fvector(InvInertia[0].dotproduct(Torque), InvInertia[1].dotproduct(Torque), InvInertia[2].dotproduct(Torque));
}

template <size_t Count>
void CSoftBodySolver::MakeBatches(xr_vector<TConstraint<Count>>& Constraints, const xr_vector<float>& InvMasses, xr_vector<TBatch<Count>>& Batches)
{
	using SoftBodySimd::Lanes;
	struct SGroup
	{
		TConstraint<Count> Items[Lanes];
		u32 Size = 0;

		bool Accepts(const TConstraint<Count>& Constraint) const
		{
			return std::none_of(Items, Items + Size, [&Constraint](const TConstraint<Count>& Item)
			{
				return std::find_first_of(std::begin(Item.Vertices), std::end(Item.Vertices), std::begin(Constraint.Vertices), std::end(Constraint.Vertices)) != std::end(Item.Vertices);
			});
		}
	};

	Batches.clear();
	xr_vector<SGroup> Open;
	xr_vector<TConstraint<Count>> Sorted;
	Sorted.reserve(Constraints.size());
	for (const TConstraint<Count>& Constraint : Constraints)
	{
		auto Group = std::find_if(Open.begin(), Open.end(), [&Constraint](const SGroup& Candidate) { return Candidate.Accepts(Constraint); });
		if (Group == Open.end())
		{
			Open.emplace_back();
			Group = Open.end() - 1;
		}
		Group->Items[Group->Size++] = Constraint;
		if (Group->Size < Lanes)
		{
			continue;
		}

		TBatch<Count>& Batch = Batches.emplace_back();
		for (u32 Lane = 0; Lane < Lanes; ++Lane)
		{
			const TConstraint<Count>& Item = Group->Items[Lane];
			Sorted.push_back(Item);
			Batch.Rest[Lane] = Item.Rest;
			for (size_t I = 0; I < Count; ++I)
			{
				Batch.Vertices[I][Lane] = Item.Vertices[I];
				Batch.InvMasses[I][Lane] = InvMasses[Item.Vertices[I]];
			}
		}
		Open.erase(Group);
	}
	for (const SGroup& Group : Open)
	{
		Sorted.insert(Sorted.end(), Group.Items, Group.Items + Group.Size);
	}
	Constraints.swap(Sorted);
}

void CSoftBodySolver::Create(const STetMesh& Mesh, const Fvector& Position, const SSoftBodyParams& NewParams)
{
	Params = NewParams;
	Params.Substeps = std::max(Params.Substeps, 1u);
	Origin = Position;
	Positions = Mesh.Vertices;
	Previous = Positions;
	Velocities.assign(Positions.size(), Fvector(0.f, 0.f, 0.f));
	InvMasses.assign(Positions.size(), 0.f);
	Edges.clear();
	Tets.clear();
	SurfaceParticles.clear();
	SurfaceFaces.clear();
	PeakSpeed = 0.f;

	xr_vector<std::pair<u32, u32>> Pairs;
	struct SFaceSource
	{
		std::array<u32, 3> Key;
		u32 Opposite;
	};
	xr_vector<SFaceSource> Faces;
	for (const auto& Source : Mesh.Tetrahedra)
	{
		TConstraint<4> Tet;
		std::copy_n(Source.Vertices, 4, Tet.Vertices);
		Tet.Rest = SoftBodyMath::Volume(Positions[Tet.Vertices[0]], Positions[Tet.Vertices[1]], Positions[Tet.Vertices[2]], Positions[Tet.Vertices[3]]);
		if (Tet.Rest < 0.f)
		{
			std::swap(Tet.Vertices[2], Tet.Vertices[3]);
			Tet.Rest = -Tet.Rest;
		}
		Tets.push_back(Tet);

		for (u32 I = 0; I < 4; ++I)
		{
			// Accumulates mass here, inverted below.
			InvMasses[Tet.Vertices[I]] += Params.Density * Tet.Rest * 0.25f;
			for (u32 J = I + 1; J < 4; ++J)
			{
				Pairs.push_back(std::minmax({ Tet.Vertices[I], Tet.Vertices[J] }));
			}
			std::array<u32, 3> Face = { Tet.Vertices[(I + 1) % 4], Tet.Vertices[(I + 2) % 4], Tet.Vertices[(I + 3) % 4] };
			std::sort(Face.begin(), Face.end());
			Faces.push_back({ Face, Tet.Vertices[I] });
		}
	}
	for (float& Mass : InvMasses)
	{
		Mass = Mass > 0.f ? 1.f / Mass : 0.f;
	}

	std::sort(Pairs.begin(), Pairs.end());
	Pairs.erase(std::unique(Pairs.begin(), Pairs.end()), Pairs.end());
	for (const auto& [First, Second] : Pairs)
	{
		Edges.push_back({ { First, Second }, (Positions[First] - Positions[Second]).magnitude() });
	}

	MakeBatches(Edges, InvMasses, EdgeBatches);
	MakeBatches(Tets, InvMasses, TetBatches);

	// A face that belongs to a single tetrahedron is on the surface.
	std::sort(Faces.begin(), Faces.end(), [](const SFaceSource& First, const SFaceSource& Second) { return First.Key < Second.Key; });
	for (size_t I = 0; I < Faces.size();)
	{
		size_t Next = I + 1;
		while (Next < Faces.size() && Faces[Next].Key == Faces[I].Key)
		{
			++Next;
		}
		if (Next == I + 1)
		{
			const auto& Face = Faces[I].Key;
			// The inner side is where the fourth vertex of the tetrahedron is.
			const bool LooksInside = SoftBodyMath::Volume(Positions[Face[0]], Positions[Face[1]], Positions[Face[2]], Positions[Faces[I].Opposite]) > 0.f;
			SurfaceFaces.push_back({ { Face[0], Face[LooksInside ? 2 : 1], Face[LooksInside ? 1 : 2] } });
			SurfaceParticles.insert(SurfaceParticles.end(), Face.begin(), Face.end());
		}
		I = Next;
	}
	std::sort(SurfaceParticles.begin(), SurfaceParticles.end());
	SurfaceParticles.erase(std::unique(SurfaceParticles.begin(), SurfaceParticles.end()), SurfaceParticles.end());
}

float CSoftBodySolver::Reach(float DeltaTime, const Fvector& Gravity) const
{
	// The fastest particle sets the limit: on impact the others are dragged along with it.
	constexpr float Slack = 0.02f;
	return Params.Radius + Slack + (PeakSpeed + Gravity.magnitude() * DeltaTime) * DeltaTime;
}

Fvector CSoftBodySolver::GetMeanVelocity() const
{
	Fvector Mean(0.f, 0.f, 0.f);
	for (const Fvector& Velocity : Velocities)
	{
		Mean += Velocity;
	}
	return Mean * (1.f / float(Velocities.size()));
}

float CSoftBodySolver::GetRelativeMove(float DeltaTime, const Fvector& Reference) const
{
	float Speed = 0.f;
	for (const Fvector& Velocity : Velocities)
	{
		Speed = std::max(Speed, (Velocity - Reference).square_magnitude());
	}
	// LimitMoves allows no more than this.
	const float Limit = SoftBodyMath::MaxMove * Params.Radius * std::max(float(Params.Substeps), SoftBodyMath::MaxSubsteps);
	return std::min(std::sqrt(Speed) * DeltaTime, Limit);
}

float CSoftBodySolver::GetMass() const
{
	float Mass = 0.f;
	for (const float InvMass : InvMasses)
	{
		Mass += InvMass > 0.f ? 1.f / InvMass : 0.f;
	}
	return Mass;
}

Fbox CSoftBodySolver::GetBounds() const
{
	Fbox Bounds;
	Bounds.invalidate();
	for (const u32 Particle : SurfaceParticles)
	{
		Bounds.modify(Positions[Particle]);
	}
	return Bounds;
}

bool CSoftBodySolver::IsInside(const Fvector& Point) const
{
	using SoftBodyMath::Volume;
	for (const TConstraint<4>& Tet : Tets)
	{
		const Fvector& A = Positions[Tet.Vertices[0]];
		const Fvector& B = Positions[Tet.Vertices[1]];
		const Fvector& C = Positions[Tet.Vertices[2]];
		const Fvector& D = Positions[Tet.Vertices[3]];
		if (Point.y < std::min({ A.y, B.y, C.y, D.y }) || Point.y > std::max({ A.y, B.y, C.y, D.y }) ||
			Point.x < std::min({ A.x, B.x, C.x, D.x }) || Point.x > std::max({ A.x, B.x, C.x, D.x }) ||
			Point.z < std::min({ A.z, B.z, C.z, D.z }) || Point.z > std::max({ A.z, B.z, C.z, D.z }))
		{
			continue;
		}
		if (Volume(Point, B, C, D) >= 0.f && Volume(A, Point, C, D) >= 0.f && Volume(A, B, Point, D) >= 0.f && Volume(A, B, C, Point) >= 0.f)
		{
			return true;
		}
	}
	return false;
}

bool CSoftBodySolver::IsValid() const
{
	return std::all_of(Positions.begin(), Positions.end(), [](const Fvector& Position) { return !!_valid(Position); });
}

void CSoftBodySolver::Rebase()
{
	constexpr float MaxOffset = 2.f;
	if (Positions.empty() || Positions[0].square_magnitude() < MaxOffset * MaxOffset)
	{
		return;
	}
	SetOrigin(Origin + Positions[0]);
}

void CSoftBodySolver::SetOrigin(const Fvector& NewOrigin)
{
	const Fvector Shift = NewOrigin - Origin;
	if (Shift.square_magnitude() == 0.f)
	{
		return;
	}
	Origin = NewOrigin;
	for (Fvector& Position : Positions)
	{
		Position -= Shift;
	}
}

void CSoftBodySolver::SolveEdges(float Compliance)
{
	using namespace SoftBodySimd;
	Fvector* const Points = Positions.data();
	const __m128 Softness = _mm_set1_ps(Compliance);
	const __m128 MinLength = _mm_set1_ps(EPS_S);
	const __m128 Smallest = _mm_set1_ps(1.e-20f);
	for (const TBatch<2>& Batch : EdgeBatches)
	{
		const SVectors First = Load(Points, Batch.Vertices[0]);
		const SVectors Second = Load(Points, Batch.Vertices[1]);
		const __m128 FirstWeight = _mm_loadu_ps(Batch.InvMasses[0]);
		const __m128 SecondWeight = _mm_loadu_ps(Batch.InvMasses[1]);
		const SVectors Direction = First - Second;
		const __m128 Length = _mm_sqrt_ps(Dot(Direction, Direction));
		const __m128 Weight = _mm_add_ps(_mm_add_ps(FirstWeight, SecondWeight), Softness);
		const __m128 IsUsable = _mm_and_ps(_mm_cmpge_ps(Length, MinLength), _mm_cmpgt_ps(Weight, _mm_setzero_ps()));
		// One iteration per substep, so the accumulated multiplier is always zero here.
		const __m128 Error = _mm_sub_ps(_mm_loadu_ps(Batch.Rest), Length);
		const __m128 Scale = _mm_and_ps(IsUsable, _mm_div_ps(Error, _mm_max_ps(_mm_mul_ps(Weight, Length), Smallest)));
		Store(Points, Batch.Vertices[0], First + Direction * _mm_mul_ps(Scale, FirstWeight));
		Store(Points, Batch.Vertices[1], Second - Direction * _mm_mul_ps(Scale, SecondWeight));
	}

	for (size_t Index = EdgeBatches.size() * Lanes; Index < Edges.size(); ++Index)
	{
		const TConstraint<2>& Edge = Edges[Index];
		Fvector& First = Points[Edge.Vertices[0]];
		Fvector& Second = Points[Edge.Vertices[1]];
		const float FirstWeight = InvMasses[Edge.Vertices[0]];
		const float SecondWeight = InvMasses[Edge.Vertices[1]];
		Fvector Direction = First - Second;
		const float Length = Direction.magnitude();
		const float Weight = FirstWeight + SecondWeight + Compliance;
		if (Length < EPS_S || Weight <= 0.f)
		{
			continue;
		}
		Direction *= (Edge.Rest - Length) / (Weight * Length);
		First += Direction * FirstWeight;
		Second -= Direction * SecondWeight;
	}
}

void CSoftBodySolver::SolveVolumes(float Compliance)
{
	using namespace SoftBodySimd;
	constexpr float MinWeight = 1.e-12f;
	Fvector* const Points = Positions.data();
	const __m128 Softness = _mm_set1_ps(Compliance);
	const __m128 Smallest = _mm_set1_ps(MinWeight);
	const __m128 Sixth = _mm_set1_ps(1.f / 6.f);
	for (const TBatch<4>& Batch : TetBatches)
	{
		SVectors Corners[4];
		__m128 Weights[4];
		for (u32 I = 0; I < 4; ++I)
		{
			Corners[I] = Load(Points, Batch.Vertices[I]);
			Weights[I] = _mm_loadu_ps(Batch.InvMasses[I]);
		}
		const SVectors A = Corners[1] - Corners[0];
		const SVectors B = Corners[2] - Corners[0];
		const SVectors C = Corners[3] - Corners[0];

		SVectors Gradients[4];
		Gradients[1] = Cross(B, C) * Sixth;
		Gradients[2] = Cross(C, A) * Sixth;
		Gradients[3] = Cross(A, B) * Sixth;
		Gradients[0] = (Gradients[1] + Gradients[2] + Gradients[3]) * _mm_set1_ps(-1.f);

		__m128 Weight = Softness;
		for (u32 I = 0; I < 4; ++I)
		{
			Weight = _mm_add_ps(Weight, _mm_mul_ps(Weights[I], Dot(Gradients[I], Gradients[I])));
		}
		const __m128 IsUsable = _mm_cmpge_ps(Weight, Smallest);
		const __m128 Error = _mm_sub_ps(_mm_loadu_ps(Batch.Rest), Dot(A, Gradients[1]));
		const __m128 Lambda = _mm_and_ps(IsUsable, _mm_div_ps(Error, _mm_max_ps(Weight, Smallest)));
		for (u32 I = 0; I < 4; ++I)
		{
			Store(Points, Batch.Vertices[I], Corners[I] + Gradients[I] * _mm_mul_ps(Lambda, Weights[I]));
		}
	}

	for (size_t Index = TetBatches.size() * Lanes; Index < Tets.size(); ++Index)
	{
		const TConstraint<4>& Tet = Tets[Index];
		const auto& V = Tet.Vertices;
		const Fvector A = Points[V[1]] - Points[V[0]];
		const Fvector B = Points[V[2]] - Points[V[0]];
		const Fvector C = Points[V[3]] - Points[V[0]];

		Fvector Gradients[4];
		Gradients[1] = SoftBodyMath::Cross(B, C) / 6.f;
		Gradients[2] = SoftBodyMath::Cross(C, A) / 6.f;
		Gradients[3] = SoftBodyMath::Cross(A, B) / 6.f;
		Gradients[0] = Fvector(0.f, 0.f, 0.f) - Gradients[1] - Gradients[2] - Gradients[3];

		float Weight = Compliance;
		for (u32 I = 0; I < 4; ++I)
		{
			Weight += InvMasses[V[I]] * Gradients[I].square_magnitude();
		}
		if (Weight < MinWeight)
		{
			continue;
		}
		const float Lambda = (Tet.Rest - A.dotproduct(Gradients[1])) / Weight;
		for (u32 I = 0; I < 4; ++I)
		{
			Points[V[I]] += Gradients[I] * (Lambda * InvMasses[V[I]]);
		}
	}
}

void CSoftBodySolver::SolveTriangle(const STriangleContact& Contact, const STriangle& Triangle, float DeltaTime)
{
	Fvector& Position = Positions[Contact.Particle];
	const Fvector& Old = Previous[Contact.Particle];

	Fvector Face = SoftBodyMath::Cross(Triangle.Vertices[1] - Triangle.Vertices[0], Triangle.Vertices[2] - Triangle.Vertices[0]);
	const float FaceLength = Face.magnitude();
	if (FaceLength < 1.e-10f)
	{
		return;
	}
	Face *= 1.f / FaceLength;

	// The side comes from the position before the substep: level geometry may be two-sided.
	float OldDistance = Face.dotproduct(Old - Triangle.Vertices[0]);
	if (OldDistance < 0.f)
	{
		Face *= -1.f;
		OldDistance = -OldDistance;
	}

	Fvector Normal = Face;
	float Distance = Face.dotproduct(Position - Triangle.Vertices[0]);
	bool IsCrossed = false;
	if (Distance <= 0.f)
	{
		// Constraints can throw a particle farther than its radius in one substep,
		// so test the whole path and not only the final position.
		constexpr float SeamTolerance = 0.001f;
		const float Path = OldDistance - Distance;
		const Fvector Hit = Path > EPS_S ? Old + (Position - Old) * (OldDistance / Path) : Old;
		IsCrossed = (Hit - SoftBodyMath::ClosestPoint(Hit, Triangle.Vertices)).magnitude() < SeamTolerance;
	}
	if (!IsCrossed)
	{
		// No point of the triangle is closer than its plane.
		if (Distance >= Params.Radius)
		{
			return;
		}
		const Fvector Closest = SoftBodyMath::ClosestPoint(Position, Triangle.Vertices);
		const Fvector Offset = Position - Closest;
		Distance = Offset.magnitude();
		if (Distance >= Params.Radius)
		{
			return;
		}
		if (Distance > EPS_S)
		{
			Normal = Offset * (1.f / Distance);
		}
		OldDistance = std::max(0.f, Normal.dotproduct(Old - Closest));
	}

	const float Target = std::min(Params.Radius, OldDistance + SoftBodyMath::MaxRecoverySpeed * DeltaTime);
	const float Push = Target - Distance;
	if (Push <= 0.f)
	{
		return;
	}
	Position += Normal * Push;

	Fvector Slip = Position - Old;
	Slip -= Normal * Slip.dotproduct(Normal);
	const float SlipLength = Slip.magnitude();
	if (SlipLength > EPS_S * EPS_S)
	{
		Position -= Slip * std::min(1.f, Params.Friction * Push / SlipLength);
	}
}

void CSoftBodySolver::SolveRigid(const SSoftBodyRigidContact& Contact, const Fvector& Surface, SSoftBodyRigid& Rigid, float DeltaTime)
{
	Fvector& Position = Positions[Contact.Particle];
	const Fvector& Old = Previous[Contact.Particle];
	const Fvector& Normal = Contact.Normal;
	const float ParticleWeight = InvMasses[Contact.Particle];

	// The body moves with its current velocity, which already contains
	// the impulses of the contacts solved before this one.
	const Fvector Moved = Surface + Rigid.PointVelocity(Surface) * DeltaTime;
	const float Gap = Normal.dotproduct(Position - Moved) - Params.Radius;
	const float OldGap = Normal.dotproduct(Old - Surface) - Params.Radius;
	const float Target = std::min(0.f, OldGap + SoftBodyMath::MaxRecoverySpeed * DeltaTime);
	if (Gap >= Target)
	{
		return;
	}

	const float NormalWeight = ParticleWeight + Rigid.InvMassAt(Surface, Normal);
	if (NormalWeight <= 0.f)
	{
		return;
	}
	const float Lambda = (Target - Gap) / NormalWeight;
	Position += Normal * (Lambda * ParticleWeight);
	Rigid.ApplyImpulse(Surface, Normal * (-Lambda / DeltaTime));

	Fvector Slip = (Position - Old) - Rigid.PointVelocity(Surface) * DeltaTime;
	Slip -= Normal * Slip.dotproduct(Normal);
	const float SlipLength = Slip.magnitude();
	if (SlipLength <= EPS_S * EPS_S)
	{
		return;
	}
	Slip *= 1.f / SlipLength;
	const float SlipWeight = ParticleWeight + Rigid.InvMassAt(Surface, Slip);
	const float SlipLambda = std::min(SlipLength / SlipWeight, Params.Friction * Lambda);
	Position -= Slip * (SlipLambda * ParticleWeight);
	Rigid.ApplyImpulse(Surface, Slip * (SlipLambda / DeltaTime));
}

u32 CSoftBodySolver::GetSubsteps(float DeltaTime, const Fvector& Gravity) const
{
	// A particle must not cross a triangle between two contact passes, so fast bodies get more substeps.
	const float Path = (PeakSpeed + Gravity.magnitude() * DeltaTime) * DeltaTime;
	return std::max(Params.Substeps, u32(std::ceil(std::min(Path / (SoftBodyMath::MaxMove * Params.Radius), SoftBodyMath::MaxSubsteps))));
}

void CSoftBodySolver::CollectLevelContacts(float Range)
{
	TriangleContacts.clear();
	if (!Triangles.empty())
	{
		SoftBodySimd::CPointBlocks Points;
		for (const u32 Particle : SurfaceParticles)
		{
			Points.Add(Positions[Particle], Particle);
		}
		for (u32 TriangleIndex = 0; TriangleIndex < Triangles.size(); ++TriangleIndex)
		{
			// Both sides: level geometry may be two-sided.
			Points.ForEachNear(Triangles[TriangleIndex].Vertices, Range, Range, [this, TriangleIndex](u32 Particle)
			{
				TriangleContacts.push_back({ Particle, TriangleIndex });
			});
		}
	}

	ContactSurfaces.clear();
	for (const auto& Contact : RigidContacts)
	{
		ContactSurfaces.push_back(Contact.Surface);
	}
}

void CSoftBodySolver::Predict(float DeltaTime, const Fvector& Gravity)
{
	const float Keep = std::max(0.f, 1.f - Params.Damping * DeltaTime);
	const float MaxSpeed = SoftBodyMath::MaxMove * Params.Radius / DeltaTime;
	for (size_t I = 0; I < Positions.size(); ++I)
	{
		Fvector& Velocity = Velocities[I];
		Velocity = (Velocity + Gravity * DeltaTime) * Keep;
		const float Speed = Velocity.square_magnitude();
		if (Speed > MaxSpeed * MaxSpeed)
		{
			Velocity *= MaxSpeed / std::sqrt(Speed);
		}
		Previous[I] = Positions[I];
		Positions[I] += Velocity * DeltaTime;
	}
}

// A crushed tetrahedron can ask for an enormous correction, which comes back as speed and blows up the whole heap.
void CSoftBodySolver::LimitMoves()
{
	const float Limit = SoftBodyMath::MaxMove * Params.Radius;
	for (size_t I = 0; I < Positions.size(); ++I)
	{
		const Fvector Move = Positions[I] - Previous[I];
		const float Distance = Move.square_magnitude();
		if (Distance > Limit * Limit)
		{
			Positions[I] = Previous[I] + Move * (Limit / std::sqrt(Distance));
		}
	}
}

void CSoftBodySolver::SolveRigids(xr_vector<SSoftBodyRigid>& Rigids, float DeltaTime)
{
	for (size_t I = 0; I < RigidContacts.size(); ++I)
	{
		SolveRigid(RigidContacts[I], ContactSurfaces[I], Rigids[RigidContacts[I].Rigid], DeltaTime);
	}
}

void CSoftBodySolver::MoveSurfaces(const xr_vector<SSoftBodyRigid>& Rigids, float DeltaTime)
{
	for (size_t I = 0; I < RigidContacts.size(); ++I)
	{
		ContactSurfaces[I] += Rigids[RigidContacts[I].Rigid].PointVelocity(ContactSurfaces[I]) * DeltaTime;
	}
}

void CSoftBodySolver::SolveLevel(float DeltaTime)
{
	for (const auto& Contact : TriangleContacts)
	{
		SolveTriangle(Contact, Triangles[Contact.Triangle], DeltaTime);
	}
}

void CSoftBodySolver::UpdateVelocities(float DeltaTime)
{
	const float Rate = 1.f / DeltaTime;
	float Peak = 0.f;
	for (size_t I = 0; I < Positions.size(); ++I)
	{
		Velocities[I] = (Positions[I] - Previous[I]) * Rate;
		Peak = std::max(Peak, Velocities[I].square_magnitude());
	}
	PeakSpeed = std::sqrt(Peak);
}

void CSoftBodySolver::Step(float DeltaTime, const Fvector& Gravity, const xr_vector<CSoftBodySolver*>& Solvers, xr_vector<CSoftBodyPair>& Pairs, xr_vector<SSoftBodyRigid>& Rigids)
{
	u32 Substeps = 1;
	for (CSoftBodySolver* Solver : Solvers)
	{
		Solver->CollectLevelContacts(Solver->Reach(DeltaTime, Gravity));
		Substeps = std::max(Substeps, Solver->GetSubsteps(DeltaTime, Gravity));
	}
	// Only reads the bodies, unlike the substeps, where every contact uses the result of the previous one.
	constexpr size_t PairsPerTask = 4;
	xr_parallel_for(size_t(0), Pairs.size(), PairsPerTask, [&Pairs, DeltaTime](size_t Index)
	{
		Pairs[Index].Collect(DeltaTime);
	});

	const float SubstepTime = DeltaTime / float(Substeps);
	const float InvSubstepSquared = 1.f / (SubstepTime * SubstepTime);
	for (u32 Substep = 0; Substep < Substeps; ++Substep)
	{
		for (CSoftBodySolver* Solver : Solvers)
		{
			Solver->Predict(SubstepTime, Gravity);
			Solver->SolveEdges(Solver->Params.EdgeCompliance * InvSubstepSquared);
			Solver->SolveVolumes(Solver->Params.VolumeCompliance * InvSubstepSquared);
		}
		for (CSoftBodySolver* Solver : Solvers)
		{
			Solver->SolveRigids(Rigids, SubstepTime);
		}
		for (CSoftBodySolver* Solver : Solvers)
		{
			Solver->MoveSurfaces(Rigids, SubstepTime);
		}
		for (CSoftBodyPair& Pair : Pairs)
		{
			Pair.Solve(SubstepTime);
		}
		// The level goes last: a heavy body must not press particles through the ground.
		for (CSoftBodySolver* Solver : Solvers)
		{
			Solver->LimitMoves();
			Solver->SolveLevel(SubstepTime);
			Solver->UpdateVelocities(SubstepTime);
		}
	}
}

CSoftBodyPair::CSoftBodyPair(CSoftBodySolver& First, CSoftBodySolver& Second)
{
	Sides[0].Owner = Sides[1].Other = &First;
	Sides[1].Owner = Sides[0].Other = &Second;
}

void CSoftBodyPair::Collect(float DeltaTime)
{
	// Contacts are checked in every substep, so each extra one is expensive.
	constexpr float Slack = 0.006f;
	const CSoftBodySolver& First = *Sides[0].Owner;
	const CSoftBodySolver& Second = *Sides[1].Owner;
	const Fvector Common = (First.GetMeanVelocity() + Second.GetMeanVelocity()) * 0.5f;
	const float Move = Slack + First.GetRelativeMove(DeltaTime, Common) + Second.GetRelativeMove(DeltaTime, Common);
	const float Gap = First.Params.Skin + Second.Params.Skin;
	for (SSide& Side : Sides)
	{
		CollectSide(Side, Gap, Move);
	}
	if (!Sides[0].Inside.empty() || !Sides[1].Inside.empty())
	{
		ResolveOverlap();
	}
}

void CSoftBodyPair::CollectSide(SSide& Side, float Gap, float Move)
{
	const float Range = Gap + Move;
	Side.Contacts.clear();
	Side.Inside.clear();

	const CSoftBodySolver& Owner = *Side.Owner;
	const CSoftBodySolver& Other = *Side.Other;
	const Fbox OtherBounds = Other.GetBounds();
	SoftBodySimd::CPointBlocks Near;
	Fbox NearBounds;
	NearBounds.invalidate();
	for (const u32 Particle : Owner.SurfaceParticles)
	{
		const Fvector& Position = Owner.Positions[Particle];
		if (!SoftBodyMath::IsInBox(Position, OtherBounds, Range))
		{
			continue;
		}
		if (SoftBodyMath::IsInBox(Position, OtherBounds, EPS_S) && Other.IsInside(Position))
		{
			Side.Inside.push_back(Particle);
		}
		else
		{
			Near.Add(Position, Particle);
			NearBounds.modify(Position);
		}
	}
	if (Near.IsEmpty())
	{
		return;
	}
	NearBounds.grow(Range);

	for (u32 FaceIndex = 0; FaceIndex < Other.SurfaceFaces.size(); ++FaceIndex)
	{
		const auto& Vertices = Other.SurfaceFaces[FaceIndex].Vertices;
		const Fvector Triangle[3] = { Other.Positions[Vertices[0]], Other.Positions[Vertices[1]], Other.Positions[Vertices[2]] };
		if (!NearBounds.intersect(SoftBodyMath::TriangleBox(Triangle)))
		{
			continue;
		}
		Near.ForEachNear(Triangle, Range, SoftBodyMath::BackTolerance + Move, [&](u32 Particle)
		{
			const Fvector& Position = Owner.Positions[Particle];
			if ((Position - SoftBodyMath::ClosestPoint(Position, Triangle)).square_magnitude() < Range * Range)
			{
				Side.Contacts.push_back({ Particle, FaceIndex });
			}
		});
	}
}

// Bodies spawned inside each other have no usable surface contacts, so they leave along the shortest axis.
void CSoftBodyPair::ResolveOverlap()
{
	constexpr float EscapeSpeed = 2.f;
	constexpr float DeepPart = 0.25f;
	constexpr float TieMargin = 0.001f;
	const Fbox First = Sides[0].Owner->GetBounds();
	const Fbox Second = Sides[1].Owner->GetBounds();

	float Depth = flt_max;
	float Smallest = flt_max;
	Fvector Direction(0.f, 1.f, 0.f);
	// Up goes first: it is the free side for bodies on the ground.
	for (const u32 Axis : { 1u, 0u, 2u })
	{
		Smallest = std::min({ Smallest, First.max[Axis] - First.min[Axis], Second.max[Axis] - Second.min[Axis] });
		const float Forward = Second.max[Axis] - First.min[Axis];
		const float Backward = First.max[Axis] - Second.min[Axis];
		if (Forward < Depth - TieMargin)
		{
			Depth = Forward;
			Direction.set(0.f, 0.f, 0.f);
			Direction[Axis] = 1.f;
		}
		if (Backward < Depth - TieMargin)
		{
			Depth = Backward;
			Direction.set(0.f, 0.f, 0.f);
			Direction[Axis] = -1.f;
		}
	}

	// The lighter body moves faster.
	const float FirstMass = Sides[0].Owner->GetMass();
	const float SecondMass = Sides[1].Owner->GetMass();
	const float FirstShare = SecondMass / (FirstMass + SecondMass);
	Sides[0].EscapeVelocity = Direction * (EscapeSpeed * FirstShare);
	Sides[1].EscapeVelocity = Direction * (EscapeSpeed * (FirstShare - 1.f));

	if (Depth > DeepPart * Smallest)
	{
		Sides[0].Contacts.clear();
		Sides[1].Contacts.clear();
	}
}

void CSoftBodyPair::Solve(float DeltaTime)
{
	for (const SSide& Side : Sides)
	{
		// Most contacts are not touching yet, so they are rejected four at a time.
		const size_t BatchedCount = Side.Contacts.size() - Side.Contacts.size() % SoftBodySimd::Lanes;
		for (size_t First = 0; First < BatchedCount; First += SoftBodySimd::Lanes)
		{
			for (u32 Mask = FindTouching(Side, &Side.Contacts[First]); Mask != 0; Mask &= Mask - 1)
			{
				SolveContact(Side, Side.Contacts[First + std::countr_zero(Mask)], DeltaTime);
			}
		}
		for (size_t Index = BatchedCount; Index < Side.Contacts.size(); ++Index)
		{
			SolveContact(Side, Side.Contacts[Index], DeltaTime);
		}
	}
	for (const SSide& Side : Sides)
	{
		PushOut(Side, DeltaTime);
	}
}

void CSoftBodyPair::PushOut(const SSide& Side, float DeltaTime)
{
	const float Speed = Side.EscapeVelocity.magnitude();
	if (Side.Inside.empty() || Speed < EPS_S)
	{
		return;
	}
	const Fvector Direction = Side.EscapeVelocity * (1.f / Speed);
	CSoftBodySolver& Owner = *Side.Owner;
	for (const u32 Particle : Side.Inside)
	{
		const float Missing = Speed * DeltaTime - Direction.dotproduct(Owner.Positions[Particle] - Owner.Previous[Particle]);
		if (Missing > 0.f)
		{
			Owner.Positions[Particle] += Direction * Missing;
		}
	}
}

// Bit mask of contacts whose particle is closer to the plane of the face than the gap, or behind it.
u32 CSoftBodyPair::FindTouching(const SSide& Side, const SContact* Contacts)
{
	using namespace SoftBodySimd;
	const CSoftBodySolver& Owner = *Side.Owner;
	const CSoftBodySolver& Other = *Side.Other;
	u32 Particles[Lanes];
	u32 Vertices[3][Lanes];
	for (u32 Lane = 0; Lane < Lanes; ++Lane)
	{
		Particles[Lane] = Contacts[Lane].Particle;
		const auto& Face = Other.SurfaceFaces[Contacts[Lane].Face];
		for (u32 I = 0; I < 3; ++I)
		{
			Vertices[I][Lane] = Face.Vertices[I];
		}
	}
	const Fvector* const Points = Other.Positions.data();
	const SVectors Corner = Load(Points, Vertices[0]);
	const SVectors Normal = Cross(Load(Points, Vertices[1]) - Corner, Load(Points, Vertices[2]) - Corner);
	const __m128 Distance = Dot(Normal, Load(Owner.Positions.data(), Particles) - Corner);
	const __m128 Gap = _mm_mul_ps(_mm_set1_ps(Owner.Params.Skin + Other.Params.Skin), _mm_sqrt_ps(Dot(Normal, Normal)));
	return u32(_mm_movemask_ps(_mm_cmplt_ps(Distance, Gap)));
}

void CSoftBodyPair::SolveContact(const SSide& Side, const SContact& Contact, float DeltaTime)
{
	CSoftBodySolver& Owner = *Side.Owner;
	CSoftBodySolver& Other = *Side.Other;
	const auto& Vertices = Other.SurfaceFaces[Contact.Face].Vertices;
	// Gap between two bodies. Faces are one-sided and the whole path of a particle is tested,
	// so it can be much thinner than the contact radius. Resting bodies start to tremble below 1 cm.
	const float Radius = Owner.Params.Skin + Other.Params.Skin;
	Fvector& Position = Owner.Positions[Contact.Particle];
	const Fvector& Old = Owner.Previous[Contact.Particle];

	const Fvector Triangle[3] = { Other.Positions[Vertices[0]], Other.Positions[Vertices[1]], Other.Positions[Vertices[2]] };
	Fvector Normal = SoftBodyMath::Cross(Triangle[1] - Triangle[0], Triangle[2] - Triangle[0]);
	const float Length = Normal.magnitude();
	if (Length < 1.e-10f)
	{
		return;
	}
	Normal *= 1.f / Length;
	float Distance = Normal.dotproduct(Position - Triangle[0]);
	if (Distance >= Radius)
	{
		return;
	}

	// Only a particle that was in front of the face can hit it.
	const Fvector OldTriangle[3] = { Other.Previous[Vertices[0]], Other.Previous[Vertices[1]], Other.Previous[Vertices[2]] };
	const Fvector OldNormal = SoftBodyMath::Cross(OldTriangle[1] - OldTriangle[0], OldTriangle[2] - OldTriangle[0]);
	if (OldNormal.dotproduct(Old - OldTriangle[0]) < -SoftBodyMath::BackTolerance * OldNormal.magnitude())
	{
		return;
	}

	const Fvector Weights = SoftBodyMath::ClosestWeights(Position, Triangle);
	const Fvector Offset = Position - SoftBodyMath::Mix(Triangle, Weights);
	const float OffsetLength = Offset.magnitude();
	if (Distance > 0.f)
	{
		if (OffsetLength >= Radius)
		{
			return;
		}
		if (OffsetLength > EPS_S)
		{
			Normal = Offset * (1.f / OffsetLength);
			Distance = OffsetLength;
		}
	}
	else
	{
		// Behind the plane, but past the edge of the face.
		constexpr float SeamTolerance = 0.001f;
		if (OffsetLength > SeamTolerance - Distance)
		{
			return;
		}
	}

	const Fvector OldSurface = SoftBodyMath::Mix(OldTriangle, Weights);
	const float OldDistance = std::max(0.f, Normal.dotproduct(Old - OldSurface));
	const float Target = std::min(Radius, OldDistance + SoftBodyMath::MaxRecoverySpeed * DeltaTime);
	const float Push = Target - Distance;
	float TotalWeight = Owner.InvMasses[Contact.Particle];
	for (u32 I = 0; I < 3; ++I)
	{
		TotalWeight += Weights[I] * Weights[I] * Other.InvMasses[Vertices[I]];
	}
	if (Push <= 0.f || TotalWeight <= 0.f)
	{
		return;
	}

	const auto Apply = [&](const Fvector& Direction, float Lambda)
	{
		Position += Direction * (Lambda * Owner.InvMasses[Contact.Particle]);
		for (u32 I = 0; I < 3; ++I)
		{
			Other.Positions[Vertices[I]] -= Direction * (Lambda * Weights[I] * Other.InvMasses[Vertices[I]]);
		}
	};
	const float Lambda = Push / TotalWeight;
	Apply(Normal, Lambda);

	const Fvector Moved[3] = { Other.Positions[Vertices[0]], Other.Positions[Vertices[1]], Other.Positions[Vertices[2]] };
	Fvector Slip = (Position - Old) - (SoftBodyMath::Mix(Moved, Weights) - OldSurface);
	Slip -= Normal * Slip.dotproduct(Normal);
	const float SlipLength = Slip.magnitude();
	if (SlipLength > EPS_S * EPS_S)
	{
		const float Friction = std::min(Owner.Params.Friction, Other.Params.Friction);
		Apply(Slip * (1.f / SlipLength), -std::min(SlipLength / TotalWeight, Friction * Lambda));
	}
}
