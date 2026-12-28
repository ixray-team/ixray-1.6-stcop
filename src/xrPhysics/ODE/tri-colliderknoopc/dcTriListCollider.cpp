// Do NOT build this file seperately. It is included in dTriList.cpp automatically.

#include "StdAfx.h"
#include "../../../xrCore/Collision/cl_intersect.h"
#include "dTriCollideK.h"
#include "dSortTriPrimitive.h"
#include "../dcylinder/dCylinder.h"
#include "../../MathUtils.h"
//#include "../level.h"
#ifdef	DEBUG
#include "../../debug_output.h"
#endif

dcTriListCollider::dcTriListCollider(dxGeom* Geometry)
{
	this->Geometry = Geometry;
	GeomData = (dxTriList*)dGeomGetClassData(Geometry);


}

dcTriListCollider::~dcTriListCollider() = default;

namespace
{
	// The plane cuts the bounding sphere in a disk containing the entire contact
	// footprint. Only edges touching this disk can interrupt the supporting plane.
	bool EdgeInBounds(const Fvector& A, const Fvector& B, const Fvector& Center, float RadiusSquared)
	{
		Fvector Edge, Offset;
		Edge.sub(B, A);
		Offset.sub(Center, A);
		const float LengthSquared = Edge.square_magnitude();
		if (LengthSquared <= EPS_S * EPS_S)
		{
			return true;
		}
		const float T = std::clamp(Offset.dotproduct(Edge) / LengthSquared, 0.f, 1.f);
		Offset.mad(Edge, -T);
		return Offset.square_magnitude() <= RadiusSquared;
	}

	bool OnSeedPlane(const Triangle& Seed, const Fvector (&Vertices)[3])
	{
		// Check both angle and offset. A small angle alone is unsafe on long edges.
		constexpr float PlaneTolerance = 0.00025f;
		const Fvector& Normal = cast_fv(Seed.norm);
		for (const Fvector& Vertex : Vertices)
		{
			if (std::abs(Normal.dotproduct(Vertex) - Seed.pos) > PlaneTolerance)
			{
				return false;
			}
		}

		Fvector U, V, Cross;
		U.sub(Vertices[1], Vertices[0]);
		V.sub(Vertices[2], Vertices[0]);
		Cross.crossproduct(U, V);
		const float Area = Cross.magnitude();
		return Area > EPS_S && Cross.dotproduct(Normal) >= Area * 0.999999f;
	}
}

void dcTriListCollider::ResetContactQuery()
{
	PendingFeatures.clear();
	CylinderSupports.clear();
	CylinderEdges.clear();
	BoxSupports.clear();
	Scratch.clear();
	CylinderScanBudget = CylinderScanLimit;
}

void dcTriListCollider::PrepareFaceScratch()
{
	static_assert(CylinderScanLimit + 1 <= std::numeric_limits<u16>::max());
	if (Scratch.empty())
	{
		// Both callers reserve a complete scan before looking up an edge.
		VERIFY(size_t(E - B) <= CylinderScanLimit);
		Scratch.resize(E - B);
	}
	VERIFY(Scratch.size() == size_t(E - B));
}

// Require exactly one reversed edge in the same instance.
size_t dcTriListCollider::FindSeamNeighbor(size_t Index, size_t Edge, bool AllowMaterialBoundary)
{
	PrepareFaceScratch();
	const auto& Face = B[Index];
	const auto& Tri = Face.GetTri();
	const size_t Candidates = E - B;
	// Cache topology only: flat patches and cylinder seams have different material rules.
	const auto Filter = [&](size_t Neighbor)
	{
		return Neighbor == Candidates || AllowMaterialBoundary || B[Neighbor].GetTri().material == Tri.material ? Neighbor : Candidates;
	};
	auto& Cached = Scratch[Index].Neighbors[Edge];
	if (Cached)
	{
		return Filter(Cached - 1);
	}
	Cached = u16(Candidates + 1);
	const auto Start = Tri.verts[Edge];
	const auto End = Tri.verts[(Edge + 1) % 3];
	size_t Neighbor = Candidates;
	size_t ReverseEdge = 0;
	for (size_t OtherIndex = 0; OtherIndex < Candidates; ++OtherIndex)
	{
		if (OtherIndex == Index || B[OtherIndex].model != Face.model)
		{
			continue;
		}
		const auto& Other = B[OtherIndex].GetTri();
		for (size_t J = 0; J < 3; ++J)
		{
			if (Other.verts[J] != Start)
			{
				continue;
			}
			const bool Reversed = Other.verts[(J + 2) % 3] == End;
			if ((!Reversed && Other.verts[(J + 1) % 3] != End) || !SameInstance(Face, B[OtherIndex]))
			{
				continue;
			}
			if (!Reversed || Neighbor != Candidates)
			{
				return Candidates;
			}
			Neighbor = OtherIndex;
			ReverseEdge = (J + 2) % 3;
		}
	}
	if (Neighbor != Candidates)
	{
		Cached = u16(Neighbor + 1);
		// Only a unique, non-degenerate pair has an unambiguous reverse lookup.
		const auto Third = Tri.verts[(Edge + 2) % 3];
		const auto Opposite = B[Neighbor].GetTri().verts[(ReverseEdge + 2) % 3];
		if (Start != End && Third != Start && Third != End && Opposite != Start && Opposite != End)
		{
			Scratch[Neighbor].Neighbors[ReverseEdge] = u16(Index + 1);
		}
	}
	return Filter(Neighbor);
}

size_t dcTriListCollider::CylinderSeamNeighbor(size_t Edge, const Fvector& FaceNormal, const Fvector& ContactNormal, const Fvector& Center)
{
	const size_t Candidates = E - B;
	if (!CollisionFixes || Candidates < 2 || Candidates > CylinderScanLimit ||
		GMLibrary().GetMaterialByIdx(I->GetTri().material)->Flags.test(SGameMtl::flPassable))
	{
		return Candidates;
	}
	// Only the topology check may cross a material boundary. Never merge
	// the planes: each support must retain its own friction and callback.
	const size_t Neighbor = FindSeamNeighbor(I - B, Edge, true);
	if (Neighbor == Candidates || GMLibrary().GetMaterialByIdx(B[Neighbor].GetTri().material)->Flags.test(SGameMtl::flPassable))
	{
		return Candidates;
	}
	Fvector Vertices[3];
	B[Neighbor].GetVerts(Vertices);
	Fvector OtherNormal;
	OtherNormal.crossproduct(Vertices[1] - Vertices[0], Vertices[2] - Vertices[0]);
	const float Area = OtherNormal.magnitude();
	I->GetVerts(Vertices);
	Fvector Direction = Vertices[(Edge + 1) % 3] - Vertices[Edge];
	const float Length = Direction.magnitude();
	if (!(Area > EPS_S && Length > EPS_S))
	{
		return Candidates;
	}
	Direction.mul(1.f / Length);
	OtherNormal.mul(1.f / Area);
	// Only consider a continuous, front-facing surface. Keep sharp corners,
	// walls and back-side contacts on the original SAT path.
	const Fvector ToCenter = Center - Vertices[Edge];
	if (!(FaceNormal.dotproduct(OtherNormal) > 0.f && ToCenter.dotproduct(FaceNormal) >= 0.f &&
		ToCenter.dotproduct(OtherNormal) >= 0.f))
	{
		return Candidates;
	}

	// A supporting plane through the edge must leave BOTH triangle interiors
	// on the mesh side. ODE's normal points into the mesh. Opposite winding
	// reverses the edge direction on the neighbor. This keeps the full normal
	// cone of a convex ridge, even for a very small dihedral angle.
	Fvector Inward, OtherInward;
	Inward.crossproduct(FaceNormal, Direction);
	OtherInward.crossproduct(Direction, OtherNormal);
	if (std::abs(ContactNormal.dotproduct(Direction)) > EPS_S ||
		ContactNormal.dotproduct(Inward) < -EPS_S || ContactNormal.dotproduct(OtherInward) < -EPS_S)
	{
		return Neighbor;
	}
	return Candidates;
}

bool dcTriListCollider::InternalCylinderVertex(u32 Vertex, const Fvector& Center, CylinderFeature& Feature) const
{
	const size_t Candidates = E - B;
	if (!CollisionFixes || Candidates < 3 || Candidates > CylinderScanLimit)
	{
		return false;
	}

	// Each oriented triangle contributes a directed link between two rays
	// from the vertex. Require one closed cycle, not just two shared edges.
	u32 From[MaxFan], To[MaxFan];
	Fvector Normals[MaxFan];
	bool OutsideCone = false;
	Feature.Count = 0;
	for (size_t J = 0; J < Candidates; ++J)
	{
		const auto& Face = B[J];
		const auto& Tri = Face.GetTri();
		size_t K = 0;
		while (K < 3 && Tri.verts[K] != Vertex)
		{
			++K;
		}
		if (K == 3 || !SameInstance(*I, Face))
		{
			continue;
		}
		const size_t Slot = Feature.Count;
		if (Slot == MaxFan || GMLibrary().GetMaterialByIdx(Tri.material)->Flags.test(SGameMtl::flPassable))
		{
			return false;
		}
		const size_t A = (K + 1) % 3, C = (K + 2) % 3;
		From[Slot] = Tri.verts[A];
		To[Slot] = Tri.verts[C];
		Fvector V[3];
		Face.GetVerts(V);
		const Fvector Ray = V[A] - V[K];
		auto& Normal = Normals[Slot];
		Normal.crossproduct(Ray, V[C] - V[K]);
		const float Area = Normal.magnitude();
		if (!(Area > EPS_S && Normal.dotproduct(Center - V[K]) >= 0.f))
		{
			return false;
		}
		Normal.mul(1.f / Area);
		for (size_t L = 0; L < Slot; ++L)
		{
			if (From[L] == From[Slot] || To[L] == To[Slot] || Normal.dotproduct(Normals[L]) <= 0.f)
			{
				return false;
			}
		}
		// ODE points into the mesh. A true supporting plane leaves every
		// outgoing ray on its mesh side, including at a convex summit.
		OutsideCone |= Feature.Normal.dotproduct(Ray) < -EPS_S * Ray.magnitude();
		Feature.Faces[Slot] = J;
		++Feature.Count;
	}
	if (!OutsideCone || Feature.Count < 3)
	{
		return false;
	}
	size_t Link = 0;
	for (size_t Step = 0; Step < Feature.Count; ++Step)
	{
		Link = std::find(From, From + Feature.Count, To[Link]) - From;
		if (Link == Feature.Count || (Link == 0 && Step + 1 != Feature.Count))
		{
			return false;
		}
	}
	auto* Source = std::find(Feature.Faces, Feature.Faces + Feature.Count, size_t(I - B));
	if (Link != 0 || Source == Feature.Faces + Feature.Count)
	{
		return false;
	}
	std::swap(*Source, Feature.Faces[0]);
	return true;
}

bool dcTriListCollider::CollectFlatPatch(const Triangle& Seed, const Fvector& Center, float RadiusSquared, size_t& Budget, bool Cylinder)
{
	// Walk the full fan at vertices, including triangles preceding I. Never
	// discard an individual contact unless the whole disk has continuous support.
	constexpr size_t MaxFaces = 64;
	size_t Queue[MaxFaces];
	size_t Count = 1;
	Queue[0] = I - B;
	gl_cl_tries_state[Queue[0]].set(PatchVisited, true);
	const auto Material = Seed.T.GetTri().material;
	if (GMLibrary().GetMaterialByIdx(Material)->Flags.test(SGameMtl::flPassable))
	{
		return false;
	}

	const size_t Candidates = E - B;
	// Bound the difference between the two planes over the actual footprint,
	// not at remote mesh vertices. The ball/plane intersection is a disk.
	const Fvector& Axis = cast_fv(Seed.norm);
	const float DiskRadius = Cylinder ? _sqrt(std::max(0.f, RadiusSquared - Seed.dist * Seed.dist)) : 0.f;
	for (size_t Head = 0; Head < Count; ++Head)
	{
		const auto& Face = B[Queue[Head]];
		Fvector Vertices[3];
		Face.GetVerts(Vertices);
		if (!OnSeedPlane(Seed, Vertices))
		{
			if (!Cylinder || Head == 0)
			{
				return false;
			}
			Fvector Normal;
			Normal.crossproduct(Vertices[1] - Vertices[0], Vertices[2] - Vertices[0]);
			const float Area = Normal.magnitude();
			if (!(Area > EPS_S))
			{
				return false;
			}
			Normal.mul(1.f / Area);
			Fvector Tilt;
			Tilt.crossproduct(Axis, Normal);
			const float Cosine = Normal.dotproduct(Axis);
			const float Offset = Normal.dotproduct(Center - Vertices[0]) - Seed.dist * Cosine;
			if (!(Cosine >= 0.999999f && std::abs(Offset) + DiskRadius * Tilt.magnitude() <= 0.00025f * Cosine))
			{
				return false;
			}
		}

		for (size_t Edge = 0; Edge < 3; ++Edge)
		{
			const size_t Next = (Edge + 1) % 3;
			if (!EdgeInBounds(Vertices[Edge], Vertices[Next], Center, RadiusSquared))
			{
				continue;
			}
			if (Candidates > Budget)
			{
				Budget = 0;
				return false;
			}
			Budget -= Candidates;

			const size_t Neighbor = FindSeamNeighbor(Queue[Head], Edge);
			if (Neighbor == Candidates)
			{
				return false;
			}
			auto& State = gl_cl_tries_state[Neighbor];
			if (State.test(PatchVisited))
			{
				if (std::find(Queue, Queue + Count, Neighbor) == Queue + Count)
				{
					return false;
				}
				continue;
			}
			if (Count == MaxFaces)
			{
				return false;
			}
			State.set(PatchVisited, true);
			Queue[Count++] = Neighbor;
		}
	}
	if (Count == 1)
	{
		return false;
	}
	for (size_t Index = 0; Index < Count; ++Index)
	{
		gl_cl_tries_state[Queue[Index]].set(PatchCovered, true);
	}
	return true;
}

int dCollideBP (const dxGeom* o1, const dxGeom* o2, int flags, dContactGeom *contact, int skip);	// ODE internal function



//#define CONTACT(Ptr, Stride) ((dContactGeom*) (((byte*)Ptr) + (Stride)))
//#define SURFACE(Ptr, Stride) ((dSurfaceParameters*) (((byte*)Ptr) + (Stride-sizeof(dSurfaceParameters))))

int dcTriListCollider::CollideBox(dxGeom* Box, int Flags, dContactGeom* Contacts, int Stride)
{
	Fvector AABB;
	dVector3 BoxSides;
	dGeomBoxGetLengths(Box,BoxSides);
	dReal* R=const_cast<dReal*>(dGeomGetRotation(Box));
	AABB.x=(dFabs(BoxSides[0]*R[0])+dFabs(BoxSides[1]*R[1])+dFabs(BoxSides[2]*R[2]))/2.f +10.f*EPS_L;
	AABB.y=(dFabs(BoxSides[0]*R[4])+dFabs(BoxSides[1]*R[5])+dFabs(BoxSides[2]*R[6]))/2.f +10.f*EPS_L;
	AABB.z=(dFabs(BoxSides[0]*R[8])+dFabs(BoxSides[1]*R[9])+dFabs(BoxSides[2]*R[10]))/2.f+10.f*EPS_L;
	dBodyID box_body=dGeomGetBody(Box);
	if(box_body)	{
		const dReal*velocity=dBodyGetLinearVel(box_body);
		AABB.x+=dFabs(velocity[0])*0.04f;
		AABB.y+=dFabs(velocity[1])*0.04f;
		AABB.z+=dFabs(velocity[2])*0.04f;

	}

	
	BoxTri	bt(*this);
	return dSortTriPrimitiveCollide
		(bt,
		Box,
		Geometry,
		Flags,
		Contacts,   
		Stride,
		AABB
		);
}



int dcTriListCollider::CollideCylinder(dxGeom* Cylinder, int Flags, dContactGeom* Contacts, int Stride){



	Fvector AABB;
	dReal CylinderRadius,CylinderLength;


	dGeomCylinderGetParams (Cylinder, &CylinderRadius,&CylinderLength);

	dReal* R=const_cast<dReal*>(dGeomGetRotation(Cylinder));

	AABB.x =  REAL(0.5) * dFabs (R[1] * CylinderLength) + (_sqrt(R[0]*R[0]+R[2]*R[2]) * CylinderRadius);

	AABB.y =  REAL(0.5) * dFabs (R[5] * CylinderLength) + (_sqrt(R[4]*R[4]+R[6]*R[6]) * CylinderRadius);

	AABB.z =  REAL(0.5) * dFabs (R[9] * CylinderLength) + (_sqrt(R[8]*R[8]+R[10]*R[10]) * CylinderRadius);

	const dReal*velocity=dBodyGetLinearVel(dGeomGetBody(Cylinder));
	AABB.x+=dFabs(velocity[0])*0.04f;
	AABB.y+=dFabs(velocity[1])*0.04f;
	AABB.z+=dFabs(velocity[2])*0.04f;

	CylTri	ct(*this);
	return dSortTriPrimitiveCollide
		(
		ct,
		Cylinder,
		Geometry,
		Flags,
		Contacts,   
		Stride,
		AABB
		);

}


					 ////////////////////////////////////////////////////////////////////////////
	
					 ///////////////////////////////////////////////////////////////////////////
int dcTriListCollider::CollideSphere(dxGeom* Sphere, int Flags, dContactGeom* Contacts, int Stride){
	const float SphereRadius = dGeomSphereGetRadius(Sphere);						 
	Fvector AABB;
	// Make AABB 						 
	AABB.x=SphereRadius;						 
	AABB.y=SphereRadius;						 
	AABB.z=SphereRadius;
	
	const dReal*velocity=dBodyGetLinearVel(dGeomGetBody(Sphere));
	AABB.x+=dFabs(velocity[0])*0.04f;
	AABB.y+=dFabs(velocity[1])*0.04f;
	AABB.z+=dFabs(velocity[2])*0.04f;
	SphereTri	st(*this);
	return dSortTriPrimitiveCollide(st,Sphere,Geometry,Flags,Contacts,Stride, AABB);
}

	


