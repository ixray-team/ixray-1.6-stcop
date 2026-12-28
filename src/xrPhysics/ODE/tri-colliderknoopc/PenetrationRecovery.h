#pragma once
#include "dTriCollideK.h"
#include "dTriColliderCommon.h"
#include "dTriColliderMath.h"
#include "__aabb_tri.h"
#include "BoxTriangle.h"
#include "../../MathUtils.h"
#include "../../console_vars.h"
#include "../PHWorld.h"
#include "../PHObject.h"
#include "../ContactOrigin.h"
#include "../dcylinder/dCylinder.h"
#include "../../../xrCore/Collision/xr_area.h"
#include "../../../xrEngine/GameMtlLib.h"
#ifdef DEBUG
#include "../../debug_output.h"
#endif
#include "../../../xrCore/Collision/xrCDB.h"

namespace PenetrationRecovery
{
	inline constexpr float MinGroundUp = 0.65f;
	inline constexpr float Margin = 0.002f;
	inline constexpr float MaxPath = 32.f;
	inline constexpr float StallDelay = 1.5f;
	inline constexpr u32 ProbePeriod = 5;

	inline float DistantReturn(float Radius)
	{
		return std::max(1.5f, 3.f * Radius);
	}

	inline float ShapeRadius(dxGeom* Shape)
	{
		const int Type = dGeomGetClass(Shape);
		if (Type == dSphereClass)
		{
			return dGeomSphereGetRadius(Shape);
		}
		if (Type == dBoxClass)
		{
			dVector3 Sides;
			dGeomBoxGetLengths(Shape, Sides);
			return 0.5f * _sqrt(dDOT(Sides, Sides));
		}
		float Radius, Length;
		dGeomCylinderGetParams(Shape, &Radius, &Length);
		return _sqrt(Radius * Radius + 0.25f * Length * Length);
	}

	struct Crossing
	{
		float Range = 0.f;
		Fvector Normal{};
		size_t Id = size_t(-1);
	};

	struct CylinderProbe
	{
		Fvector Axis;
		float Radius, HalfLength;
		float ExitGap = 0.f;

		float Support(const Fvector& Direction) const
		{
			const float Axial = std::abs(Axis.dotproduct(Direction));
			Fvector Radial;
			return HalfLength * Axial + Radius * Radial.crossproduct(Axis, Direction).magnitude();
		}

		// A separating axis proves clearance; an inconclusive result keeps the blocker.
		bool Separated(const Fvector& Center, const Fvector (&Vertices)[3], const Fvector& Normal) const
		{
			const auto Clear = [&](const Fvector& Direction)
			{
				const float Squared = Direction.square_magnitude();
				if (!(Squared > 1.e-10f))
				{
					return false;
				}
				const float Extent = Support(Direction) + Margin * std::sqrt(Squared);
				const float A = Direction.dotproduct(Vertices[0] - Center);
				const float B = Direction.dotproduct(Vertices[1] - Center);
				const float C = Direction.dotproduct(Vertices[2] - Center);
				return std::min({A, B, C}) > Extent || std::max({A, B, C}) < -Extent;
			};
			if (Clear(Normal) || Clear(Axis))
			{
				return true;
			}
			for (int I = 0; I < 3; ++I)
			{
				Fvector EdgeAxis, Radial;
				EdgeAxis.crossproduct(Axis, Vertices[(I + 1) % 3] - Vertices[I]);
				const Fvector Offset = Vertices[I] - Center;
				Radial.mad(Offset, Axis, -Axis.dotproduct(Offset));
				if (Clear(EdgeAxis) || Clear(Radial))
				{
					return true;
				}
			}
			return false;
		}
	};

	inline CylinderProbe ReadCylinder(dxGeom* Shape)
	{
		CylinderProbe Probe{};
		const auto* Rotation = dGeomGetRotation(Shape);
		Probe.Axis.set(Rotation[1], Rotation[5], Rotation[9]).normalize();
		dGeomCylinderGetParams(Shape, &Probe.Radius, &Probe.HalfLength);
		Probe.HalfLength *= 0.5f;
		return Probe;
	}

	inline bool NearReturn(float Distance, float Radius, float Stall)
	{
		return Stall >= StallDelay && Distance > 1.25f * Radius && Distance <= DistantReturn(Radius);
	}

	// The historical segment must enter the saved face and leave a narrow
	// solid. A single sheet or a second obstacle on the segment is ambiguous.
	template <class Query>
	inline const char* CheckExit(Query&& Cast, const Fvector& Last, const Fvector& Position, const Fvector& Normal,
		size_t Saved, float Radius, bool& Release, CylinderProbe* Cylinder = nullptr, const BoxTriangle::Box* Box = nullptr)
	{
		Release = false;
		Fvector Direction = Position - Last;
		const float Length = Direction.magnitude();
		const float Minimum = Box ? Box->Radius(Normal) + Margin : Cylinder ? 1.25f * Radius : DistantReturn(Radius);
		if (!(Length > Minimum && Length <= MaxPath && std::abs(Normal.y) < MinGroundUp))
		{
			return "range-or-slope";
		}
		Direction.mul(1.f / Length);
		Fvector Start;
		// The saved centre can lie exactly on the entry plane.
		constexpr float Padding = 0.03f;
		Start.mad(Last, Direction, -Padding);
		Crossing Hits[2];
		if (!Cast(Start, Direction, Length + Padding, Hits, 2))
		{
			return "ambiguous-path";
		}
		if (Hits[0].Range > Hits[1].Range)
		{
			std::swap(Hits[0], Hits[1]);
		}
		const auto& Entry = Hits[0];
		const auto& Exit = Hits[1];
		const float Thickness = Exit.Range - Entry.Range;
		const float Clearance = Direction.dotproduct(Exit.Normal) * (Length + Padding - Exit.Range);
		if (Cylinder)
		{
			Cylinder->ExitGap = Clearance - Cylinder->Support(Exit.Normal);
		}
		if (!(Entry.Id == Saved && Entry.Range >= Padding - Margin && Direction.dotproduct(Entry.Normal) < -0.025f &&
			Thickness > 0.04f && Thickness < 2.f && std::abs(Exit.Normal.y) < 0.75f &&
			(Box ? Clearance > Box->Radius(Exit.Normal) + Margin : Cylinder ? Cylinder->ExitGap > Margin : Clearance > Radius + 0.05f)))
		{
			return "no-clear-exit";
		}
		// A thick wall also has an exit. Require solid outward faces close
		// to both sides of the chord, along the horizontal entry tangent.
		Fvector Middle, Tangent;
		Middle.mad(Start, Direction, Entry.Range + 0.5f * Thickness);
		Tangent.set(Normal.z, 0.f, -Normal.x).normalize();
		for (int Side = 0; Side < 2; ++Side)
		{
			Crossing Edge;
			if (!Cast(Middle, Tangent, 1.25f, &Edge, 1) || !(Edge.Range > 0.01f && Tangent.dotproduct(Edge.Normal) > 0.2f))
			{
				return "unbounded-side";
			}
			Tangent.mul(-1.f);
		}
		Release = true;
		return "narrow-exit";
	}

	inline bool SolidHits(CObjectSpace& Space, const TriabgleCDBData& Saved, const Fvector& Start, const Fvector& Direction,
		float Range, Crossing* Hits, int Expected, u32* Blocker = nullptr)
	{
		thread_local CDB::COLLIDER Probe;
		Probe.ray_options(0);
		Probe.ray_query(Space, Start, Direction, Range);
		if (Probe.r_count() > 32)
		{
			return false;
		}
		int Count = 0;
		for (const auto& Hit : Probe.r_vec())
		{
			TriabgleCDBData Face{Hit.ModelWorldTransform, Hit.model, Hit.tris_id};
			if (GMLibrary().GetMaterialByIdx(Face.GetTri().material)->Flags.test(SGameMtl::flPassable))
			{
				continue;
			}
			if (Expected == 0)
			{
				// A clear segment must miss solids in every model instance, from either side.
				if (Blocker)
				{
					*Blocker = u32(Face.tris_id);
				}
				return false;
			}
			const auto& A = Face.InvXFORM;
			const auto& B = Saved.InvXFORM;
			if (Count >= Expected || Face.model != Saved.model || !A.c.similar(B.c) || !A.i.similar(B.i) || !A.j.similar(B.j) || !A.k.similar(B.k))
			{
				return false;
			}
			Triangle Plane;
			InitTriangle(Face, Plane);
			Hits[Count++] = {Hit.range, cast_fv(Plane.norm), size_t(Hit.tris_id)};
		}
		return Count == Expected;
	}

	inline bool ReverseWinding(const CDB::TRI& Face, const CDB::TRI& Other)
	{
		for (int I = 0; I < 3; ++I)
		{
			if (Face.verts[0] == Other.verts[I] && Face.verts[1] == Other.verts[(I + 2) % 3] &&
				Face.verts[2] == Other.verts[(I + 1) % 3])
			{
				return Face.material == Other.material;
			}
		}
		return false;
	}

	// SolidHits has already required exactly two solid hits in the saved
	// model instance. A fence sheet has no measurable entry/exit thickness.
	inline bool PairedSheet(const TriabgleCDBData& Saved, const Crossing* Hits)
	{
		const auto Other = Hits[0].Id == Saved.tris_id ? Hits[1].Id : Hits[0].Id;
		return (Hits[0].Id == Saved.tris_id || Hits[1].Id == Saved.tris_id) && Other != Saved.tris_id &&
			Other < Saved.model->tris.size() && ReverseWinding(Saved.GetTri(), Saved.model->tris[Other]);
	}

	struct ReturnBounds
	{
		Fvector Center, Half;

		// Enclose the entire cylinder from its current centre to a position
		// wholly in front of the saved plane, moving along the normal.
		ReturnBounds(const Fvector& Position, const Fvector& Normal, float SignedDistance, float Radius)
		{
			const float Extent = Radius + Margin;
			const float HalfTravel = 0.5f * (Extent - SignedDistance);
			Center.mad(Position, Normal, HalfTravel);
			for (int I = 0; I < 3; ++I)
			{
				Half[I] = Extent + std::abs(Normal[I]) * HalfTravel;
			}
		}

		bool Overlaps(const Fvector (&Points)[3]) const
		{
			const TriPoint TrianglePoints[] = {TriPoint(&Points[0].x), TriPoint(&Points[1].x), TriPoint(&Points[2].x)};
			return __aabb_tri(TriPoint(Center.x, Center.y, Center.z), TriPoint(Half.x, Half.y, Half.z), TrianglePoints);
		}
	};

	inline bool ClearSheetReturn(CObjectSpace& Space, const ReturnBounds& Bounds, u32* Blocker)
	{
		// The cached candidates cover the current cylinder only. Check the
		// whole corridor, including adjacent fence panels, posts and terrain.
		thread_local CDB::COLLIDER Probe;
		Probe.box_options(0);
		Probe.box_query(Space, Bounds.Center, Bounds.Half);
		for (const auto& Hit : Probe.r_vec())
		{
			TriabgleCDBData Face{Hit.ModelWorldTransform, Hit.model, Hit.tris_id};
			if (GMLibrary().GetMaterialByIdx(Face.GetTri().material)->Flags.test(SGameMtl::flPassable))
			{
				continue;
			}
			Fvector Points[3];
			Face.GetVerts(Points);
			if (Bounds.Overlaps(Points))
			{
				if (Blocker)
				{
					*Blocker = u32(Face.tris_id);
				}
				return false;
			}
		}
		return true;
	}

	// Count simulated time once per step, even if the same shape is queried twice.
	inline bool Stalled(dxGeomUserData& Data, const dReal* Position)
	{
		const u64 Step = inl_ph_world().StepsNum();
		if (Step != Data.RecoveryStep)
		{
			const float Distance = cast_fv(Position).distance_to(cast_fv(Data.last_pos));
			if (!Data.RecoveryStep || Step - Data.RecoveryStep != 1 || Distance + 0.005f < Data.RecoveryDistance)
			{
				Data.RecoveryDistance = Distance;
				Data.RecoveryStall = 0.f;
			}
			else
			{
				Data.RecoveryStall += fixed_step;
			}
			Data.RecoveryStep = Step;
		}
		return Data.RecoveryStall >= 0.5f;
	}

	inline bool DynamicElement(dxGeom* Shape, const dxGeomUserData& Data)
	{
		// Geometry owners assign element slots even to untraced shapes with
		// no ph_object. Temporary activation boxes have no element slot.
		if (Data.element_position == u16(-1))
		{
			return false;
		}
		if (Data.ph_object && (Data.ph_object->CastType() == CPHObject::tpCharacter || Data.ph_object->CastType() == CPHObject::tpStaticShell))
		{
			return false;
		}
		const auto Body = dGeomGetBody(Shape);
		// In this ODE fork the getter returns true when position updates are enabled.
		return Body && dBodyGetNoUpdatePosMode(Body);
	}

	inline bool DynamicBox(dxGeom* Shape, const dxGeomUserData& Data)
	{
		return dGeomGetClass(Shape) == dBoxClass && DynamicElement(Shape, Data);
	}

	inline bool DynamicCylinder(dxGeom* Shape, const dxGeomUserData& Data)
	{
		return dGeomGetClass(Shape) == dCylinderClassUser && DynamicElement(Shape, Data);
	}

	inline BoxTriangle::Box ReadBox(dxGeom* Shape, const Fvector& Center)
	{
		BoxTriangle::Box Box;
		Box.Center = Center;
		dVector3 Size;
		dGeomBoxGetLengths(Shape, Size);
		Box.Half.mul(cast_fv(Size), 0.5f);
		const auto* Rotation = dGeomGetRotation(Shape);
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			Box.Axis[Axis].set(Rotation[Axis], Rotation[4 + Axis], Rotation[8 + Axis]);
		}
		return Box;
	}

	inline bool BlocksBoxReturn(const BoxTriangle::Box& Box, const Fvector (&Vertices)[3], const Triangle& Face)
	{
		// Keep ground, ceilings and faces covering the centre. Incidental
		// side contacts at a corner will be regenerated by the ordinary pass.
		if (BoxTriangle::Measure(Box, Vertices, cast_fv(Face.norm)).Gap > Margin)
		{
			return false;
		}
		return std::abs(Face.norm[1]) >= MinGroundUp ||
			TriContainPoint(cast_fp(Vertices[0]), cast_fp(Vertices[1]), cast_fp(Vertices[2]), Face.norm, Face.side0, Face.side1, cast_fp(Box.Center));
	}

	inline bool HasBlockingFace(dxGeomUserData& Data, const dReal* Position, const Fvector& Bounds, u32* Blocker = nullptr,
		const CylinderProbe* Cylinder = nullptr, const BoxTriangle::Box* Box = nullptr)
	{
		// A centre behind the plane of a neighbouring solid face may still be
		// under the terrain. Never release it on the timeout alone.
		for (auto& Candidate : Data.cashed_tries)
		{
			Fvector Vertices[3];
			Candidate.GetVerts(Vertices);
			if (!__aabb_tri(TriPoint(Position), TriPoint(Bounds.x, Bounds.y, Bounds.z), reinterpret_cast<const TriPoint*>(Vertices)))
			{
				continue;
			}
			Triangle Face;
			CalculateTri(Candidate, Position, Face);
			if (Face.dist < 0.f && !GMLibrary().GetMaterialByIdx(Candidate.GetTri().material)->Flags.test(SGameMtl::flPassable))
			{
				if (Cylinder && Cylinder->Separated(cast_fv(Position), Vertices, cast_fv(Face.norm)))
				{
					continue;
				}
				if (Box && !BlocksBoxReturn(*Box, Vertices, Face))
				{
					continue;
				}
				if (Blocker)
				{
					*Blocker = u32(Candidate.tris_id);
				}
				return true;
			}
		}
		return false;
	}

	template <class Query>
	inline bool ClearBoxTrajectory(dxGeomUserData& Data, const BoxTriangle::Box& Box, const Fvector& Bounds,
		const Triangle& Saved, const Fvector (&Vertices)[3], u32& Blocker, Query&& ClearPath)
	{
		Blocker = u32(Saved.T.tris_id);
		const auto& Last = cast_fv(Data.last_pos);
		const auto& Normal = cast_fv(Saved.norm);
		if (!(std::abs(Normal.y) < MinGroundUp && Normal.dotproduct(Last - Vertices[0]) >= 0.f &&
			BoxTriangle::Measure(Box, Vertices, Normal).Gap > Margin))
		{
			return false;
		}

		Blocker = u32(-1);
		Fvector Direction = Box.Center - Last;
		const float Distance = Direction.magnitude();
		if (!(Distance > Margin && Distance <= MaxPath) || HasBlockingFace(Data, cast_fp(Box.Center), Bounds, &Blocker, nullptr, &Box))
		{
			return false;
		}

		// The current cache can miss an intervening wall. Check the entire
		// centre segment, including both endpoints, against the level.
		Direction.mul(1.f / Distance);
		Fvector Start;
		Start.mad(Last, Direction, -Margin);
		return ClearPath(Start, Direction, Distance + 2.f * Margin, Blocker);
	}

	// A separating-axis test can disprove overlap, but cannot by itself
	// prove that a finite edge is inside the cylinder. Clip to the cap slab,
	// then minimize squared radial distance on the remaining segment.
	inline bool CylinderEdgeInside(const CylinderProbe& Cylinder, const Fvector& A, const Fvector& B)
	{
		const float Half = Cylinder.HalfLength - Margin;
		const float Radius = Cylinder.Radius - Margin;
		if (!(Half > 0.f && Radius > 0.f))
		{
			return false;
		}
		const Fvector Edge = B - A;
		const float Start = A.dotproduct(Cylinder.Axis);
		const float Rise = Edge.dotproduct(Cylinder.Axis);
		float Low = 0.f, High = 1.f;
		if (std::abs(Rise) > EPS_S)
		{
			const float From = (-Half - Start) / Rise;
			const float To = (Half - Start) / Rise;
			Low = std::max(Low, std::min(From, To));
			High = std::min(High, std::max(From, To));
			if (Low > High)
			{
				return false;
			}
		}
		else if (std::abs(Start) > Half)
		{
			return false;
		}
		const Fvector Radial = A - Cylinder.Axis * Start;
		const Fvector Delta = Edge - Cylinder.Axis * Rise;
		const float Length2 = Delta.square_magnitude();
		const float T = Length2 > EPS_S * EPS_S ? std::clamp(-Radial.dotproduct(Delta) / Length2, Low, High) : Low;
		return std::abs(Start + T * Rise) <= Half + EPS_S && (Radial + Delta * T).square_magnitude() < Radius * Radius;
	}

	inline bool CylinderFaceReturn(const CylinderProbe& Cylinder, const Fvector& Center, const Fvector& Last,
		const Fvector (&Vertices)[3], const Fvector& Normal, dContactGeom& Contact)
	{
		// History chooses the entry side only. Return the centre to that
		// plane; the ordinary collider handles remaining overlap.
		const float Depth = Normal.dotproduct(Vertices[0] - Center);
		if (!(Depth > 0.f && Normal.dotproduct(Last - Vertices[0]) >= 0.f && Depth < Cylinder.Support(Normal)))
		{
			return false;
		}
		for (int I = 0; I < 3; ++I)
		{
			if (CylinderEdgeInside(Cylinder, Vertices[I] - Center, Vertices[(I + 1) % 3] - Center))
			{
				cast_fv(Contact.normal).invert(Normal);
				Contact.depth = Depth;
				return true;
			}
		}
		return false;
	}
}
