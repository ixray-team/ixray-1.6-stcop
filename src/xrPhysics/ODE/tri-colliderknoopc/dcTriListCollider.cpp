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

bool dcTriListCollider::CollectFlatPatch(const Triangle& Seed, const Fvector& Center, float RadiusSquared, size_t& Budget)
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
	for (size_t Head = 0; Head < Count; ++Head)
	{
		const auto& Face = B[Queue[Head]];
		Fvector Vertices[3];
		Face.GetVerts(Vertices);
		if (!OnSeedPlane(Seed, Vertices))
		{
			return false;
		}

		const auto& Indices = Face.GetTri().verts;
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

			// Require exactly one opposite winding. Unwelded, non-manifold,
			// mixed-material and incomplete neighborhoods retain the SAT path.
			size_t Neighbor = Candidates;
			for (size_t Index = 0; Index < Candidates; ++Index)
			{
				if (Index == Queue[Head] || B[Index].model != Face.model)
				{
					continue;
				}
				const auto& Other = B[Index].GetTri();
				for (size_t J = 0; J < 3; ++J)
				{
					if (Other.verts[J] != Indices[Edge])
					{
						continue;
					}
					const bool Reversed = Other.verts[(J + 2) % 3] == Indices[Next];
					if ((!Reversed && Other.verts[(J + 1) % 3] != Indices[Next]) || !SameInstance(Face, B[Index]))
					{
						continue;
					}
					if (!Reversed || Neighbor != Candidates || Other.material != Material)
					{
						return false;
					}
					Neighbor = Index;
				}
			}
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

	


