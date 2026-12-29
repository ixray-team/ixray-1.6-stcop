#include "StdAfx.h"
#include "dTriColliderCommon.h"
#include "dTriColliderMath.h"
#include "dTriSphere.h"
#include "../ContactOrigin.h"
#include "dcTriListCollider.h"
#include "../PHWorld.h"
#include "../../../xrCore/Collision/xr_area.h"
////////////////////////////////////////////////////////////////////////////
IC dReal dcTriListCollider::PointSphereTest(const dReal* center,
                                            const dReal radius,
                                            const dReal* pt,
                                            dReal* norm)
{
	norm[0] = center[0] - pt[0];
	norm[1] = center[1] - pt[1];
	norm[2] = center[2] - pt[2];
	dReal mag = dSqrt(dDOT(norm,norm));
	dReal depth = radius - mag;
	if (depth < 0.f)
		return -1.f;
	if (mag > 0.f)
	{
		norm[0] /= mag;
		norm[1] /= mag;
		norm[2] /= mag;
	}
	else
	{
		norm[0] = 0;
		norm[1] = 1;
		norm[2] = 0;
	}
	return depth;
}


inline dReal dcTriListCollider::FragmentonSphereTest(const dReal* center,
                                                     const dReal radius,
                                                     const dReal* pt1,
                                                     const dReal* pt2,
                                                     dReal* norm)
{
	dVector3 direction = {pt2[0] - pt1[0], pt2[1] - pt1[1], pt2[2] - pt1[2]};
	cast_fv(direction).normalize();
	dReal center_prg = dDOT(center, direction);
	dReal pt1_prg = dDOT(pt1, direction);
	dReal pt2_prg = dDOT(pt2, direction);
	dReal from1_dist = center_prg - pt1_prg;
	if (center_prg < pt1_prg || center_prg > pt2_prg)
		return -1;
	dVector3 line_to_center = {
		-pt1[0] - direction[0] * from1_dist + center[0],
		-pt1[1] - direction[1] * from1_dist + center[1],
		-pt1[2] - direction[2] * from1_dist + center[2]
	};

	float mag = dSqrt(dDOT(line_to_center,line_to_center));
	//dNormalize3(norm);


	dReal depth = radius - mag;
	if (depth < 0.f)
		return -1.f;
	if (mag > 0.f)
	{
		norm[0] = line_to_center[0] / mag;
		norm[1] = line_to_center[1] / mag;
		norm[2] = line_to_center[2] / mag;
	}
	else
	{
		norm[0] = 0;
		norm[1] = 1;
		norm[2] = 0;
	}
	return depth;
}


///////////////////////////////////////////////////////////////////////////////
IC bool dcTriListCollider::FragmentonSphereTest(const dReal* center,
                                                const dReal radius,
                                                const dReal* pt1,
                                                const dReal* pt2,
                                                dReal* norm,
                                                dReal& depth)
{
	dVector3 V = {pt2[0] - pt1[0], pt2[1] - pt1[1], pt2[2] - pt1[2]};
	dVector3 L = {pt1[0] - center[0], pt1[1] - center[1], pt1[2] - center[2]};
	dReal sq_mag_V = dDOT(V, V);
	dReal dot_L_V = dDOT(L, V);
	dReal t = -dot_L_V / sq_mag_V; //t
	if (t < 0.f || t > 1.f)
		return false;
	dVector3 Pc = {pt1[0] + t * V[0], pt1[1] + t * V[1], pt1[2] + t * V[2]};
	dVector3 Dc = {center[0] - Pc[0], center[1] - Pc[1], center[2] - Pc[2]};
	dReal sq_mag_Dc = dDOT(Dc, Dc);
	if (sq_mag_Dc > radius * radius)
		return false;
	//dReal dot_V_Pc=dDOT(V,Pc);
	//if(dDOT(V,pt1)>dot_V_Pc||dDOT(V,pt2)<dot_V_Pc) return false;

	dReal mag = dSqrt(sq_mag_Dc);
	depth = radius - mag;
	if (mag > 0.f)
	{
		norm[0] = Dc[0] / mag;
		norm[1] = Dc[1] / mag;
		norm[2] = Dc[2] / mag;
	}
	else
	{
		norm[0] = 0;
		norm[1] = 1;
		norm[2] = 0;
	}
	return true;
}

IC bool dcTriListCollider::PointSphereTest(const dReal* center,
                                           const dReal radius,
                                           const dReal* pt,
                                           dReal* norm,
                                           dReal& depth)
{
	norm[0] = center[0] - pt[0];
	norm[1] = center[1] - pt[1];
	norm[2] = center[2] - pt[2];
	dReal smag = dDOT(norm, norm);
	if (smag > radius * radius)
		return false;
	float mag = dSqrt(smag);
	depth = radius - mag;
	if (mag > 0.f)
	{
		norm[0] /= mag;
		norm[1] /= mag;
		norm[2] /= mag;
	}
	else
	{
		norm[0] = 0;
		norm[1] = 1;
		norm[2] = 0;
	}
	return true;
}

/////////////////////////////////////////////////////////////////////////////
//////////////////////////////////////////////////////////////////////////////
int dcTriListCollider::dSortedTriSphere(const dReal* /**v1/**/,
                                        const dReal* /**v2/**/,
                                        const dReal* triAx,
                                        const TriabgleCDBData& T,
                                        dReal dist,
                                        dxGeom* Sphere,
                                        dxGeom* Geometry_,
                                        int Flags,
                                        dContactGeom* Contacts,
                                        int skip
)
{
	//const dReal* v1=(dReal*)T->verts[1];
	//const dReal* v2=(dReal*)T->verts[2];
	const dReal* SphereCenter = dGeomGetPosition(Sphere);
	const float SphereRadius = dGeomSphereGetRadius(Sphere);


	//	dNormalize3(triAx);
	const dReal* ContactNormal = triAx; //{triAx[0],triAx[1],triAx[2]};
	dVector3 ContactPos = {SphereCenter[0] - triAx[0] * SphereRadius, SphereCenter[1] - triAx[1] * SphereRadius, SphereCenter[2] - triAx[2] * SphereRadius};

	float ContactDepth = -dist + SphereRadius;
	if (ContactDepth >= 0)
	{
		Contacts->normal[0] = -ContactNormal[0];
		Contacts->normal[1] = -ContactNormal[1];
		Contacts->normal[2] = -ContactNormal[2];
		Contacts->depth = ContactDepth;
		////////////////////

		Contacts->pos[0] = ContactPos[0];
		Contacts->pos[1] = ContactPos[1];
		Contacts->pos[2] = ContactPos[2];
		Contacts->g1 = Geometry_;
		Contacts->g2 = Sphere;
		auto& Tri = T.GetTri();
		((dxGeomUserData*)dGeomGetData(Sphere))->tri_material = Tri.material;
		if (dGeomGetUserData(Sphere)->callback)
		{
			PHCallContactCallback(dGeomGetUserData(Sphere)->callback, T, Contacts);
		}
		SURFACE(Contacts, 0)->mode = Tri.material;
		//////////////////////////////////
		return 1;
	}

	return 0;
}


int dcTriListCollider::dTriSphere(const dReal* v0,
                                  const dReal* v1,
                                  const dReal* v2,
                                  Triangle* T,
                                  dxGeom* Sphere,
                                  dxGeom* Geometry_,
                                  int Flags,
                                  dContactGeom* Contacts,
                                  int /**skip/**/)
{
	const dVector3& triSideAx0 = T->side0;
	const dVector3& triSideAx1 = T->side1;
	const dVector3& triAx = T->norm;

	//if(!TriPlaneContainPoint(triAx,v0,SphereCenter)) return 0;


	const dReal radius = dGeomSphereGetRadius(Sphere);
	float Depth = -T->dist + radius;
	if (Depth < 0.f)
		return 0;
	const dReal* pos = dGeomGetPosition(Sphere);
	dVector3 ContactNormal;
	bool FaceSupport = false;
#ifdef DEBUG_DRAW
	const char* ContactFeature = "face";
#endif
	auto& Tri = T->T.GetTri();
	if (CollisionFixes)
	{
		// In the face region the orthogonal projection is closest. Outside it,
		// compare all finite segments before committing a feature to the cache.
		const Dvector Center = cast_fv(pos);
		const Dvector Normal = cast_fv(triAx);
		const Dvector Vertices[] = { cast_fv(v0), cast_fv(v1), cast_fv(v2) };
		bool Inside = true;
		double BestSquared = std::numeric_limits<double>::max();
		Dvector BestOffset;
		int Feature = 0;
		bool IsVertex = false;
		for (int Edge = 0; Edge < 3; ++Edge)
		{
			const int Next = (Edge + 1) % 3;
			const Dvector Direction = Vertices[Next] - Vertices[Edge];
			const Dvector Relative = Center - Vertices[Edge];
			Dvector Inward;
			Inward.crossproduct(Normal, Direction);
			if (Inward.dotproduct(Relative) < 0.0)
			{
				Inside = false;
			}

			const double LengthSquared = Direction.square_magnitude();
			if (LengthSquared <= 0.0)
			{
				continue;
			}
			const double Fraction = std::clamp(Relative.dotproduct(Direction) / LengthSquared, 0.0, 1.0);
			const Dvector Offset = Relative - Direction * Fraction;
			const double Squared = Offset.square_magnitude();
			if (Squared < BestSquared)
			{
				BestSquared = Squared;
				BestOffset = Offset;
				IsVertex = Fraction == 0.0 || Fraction == 1.0;
				Feature = Fraction == 1.0 ? Next : Edge;
			}
		}

		cast_fv(ContactNormal).set(Normal);
		FaceSupport = Inside;
		if (!Inside)
		{
			if (BestSquared > double(radius) * radius)
			{
				return 0;
			}
			const u8 Mask = u8((IsVertex ? fl_engaged_v0 : fl_engaged_s0) << Feature);
#ifdef DEBUG_DRAW
			ContactFeature = IsVertex ? "vertex" : "edge";
#endif
			if (gl_cl_tries_state[I - B].test(Mask))
			{
				return 0;
			}
			const double Distance = std::sqrt(BestSquared);
			Depth = float(radius - Distance);
			if (Distance > 0.0)
			{
				cast_fv(ContactNormal).set(BestOffset / Distance);
			}
			SeamFeature Candidate{};
			Candidate.Normal = cast_fv(ContactNormal) * -1.f;
			Candidate.Point = cast_fv(pos) + Candidate.Normal * radius;
			Candidate.Depth = Depth;
			Fvector Witness;
			Witness.set(Center - BestOffset);
			const bool Internal = CheckSeam(IsVertex, Feature, cast_fv(triAx), cast_fv(pos), Candidate, &Witness);
			if (IsVertex)
			{
				VxToGlClTriState(Tri.verts[Feature]);
			}
			else
			{
				SideToGlClTriState(Tri.verts[Feature], Tri.verts[(Feature + 1) % 3]);
			}
			if (Internal)
			{
				PendingFeatures.push_back(Candidate);
				return 0;
			}
		}
	}
	else if (TriContainPoint(v0, v1, v2, triAx, triSideAx0, triSideAx1, pos))
	{
		ContactNormal[0] = triAx[0];
		ContactNormal[1] = triAx[1];
		ContactNormal[2] = triAx[2];
		//dVector3 ContactPos={pos[0]-triAx[0]* radius,pos[1]-triAx[1]* radius,pos[2]-triAx[2]* radius};
	}
	else
	{
		//VERIFY( g_pGameLevel );
		flags8& gl_state = gl_cl_tries_state[I - B];
		if (gl_state.test(fl_engaged_s0) || gl_state.test(fl_engaged_s1) || gl_state.test(fl_engaged_s2))
		{
			return 0;
		}
#ifdef DEBUG_DRAW
		ContactFeature = "edge";
#endif
		if (FragmentonSphereTest(pos, radius, v0, v1, ContactNormal, Depth))
		{
			SideToGlClTriState(Tri.verts[0], Tri.verts[1]);
		}
		else if (FragmentonSphereTest(pos, radius, v1, v2, ContactNormal, Depth))
		{
			SideToGlClTriState(Tri.verts[1], Tri.verts[2]);
		}
		else if (FragmentonSphereTest(pos, radius, v2, v0, ContactNormal, Depth))
		{
			SideToGlClTriState(Tri.verts[2], Tri.verts[0]);
		}
		else
		{
			if (gl_state.test(fl_engaged_v0) || gl_state.test(fl_engaged_v1) || gl_state.test(fl_engaged_v2))
			{
				return 0;
			}
#ifdef DEBUG_DRAW
			ContactFeature = "vertex";
#endif
			if (PointSphereTest(pos, radius, v0, ContactNormal, Depth))
			{
				VxToGlClTriState(Tri.verts[0]);
			}
			else if (PointSphereTest(pos, radius, v1, ContactNormal, Depth))
			{
				VxToGlClTriState(Tri.verts[1]);
			}
			else if (PointSphereTest(pos, radius, v2, ContactNormal, Depth))
			{
				VxToGlClTriState(Tri.verts[2]);
			}
			else
			{
				return 0;
			}
		}
	}

	Contacts->normal[0] = -ContactNormal[0];
#ifdef DEBUG_DRAW
	ContactOrigin::Record(Contacts, 1, ContactFeature, cast_fv(triAx), false, u32(I->tris_id), 0.f, 0.f, false, Seam);
#endif
	Contacts->normal[1] = -ContactNormal[1];
	Contacts->normal[2] = -ContactNormal[2];
	Contacts->depth = Depth;
	////////////////////

	Contacts->pos[0] = pos[0] - ContactNormal[0] * radius;
	Contacts->pos[1] = pos[1] - ContactNormal[1] * radius;
	Contacts->pos[2] = pos[2] - ContactNormal[2] * radius;
	Contacts->g1 = Geometry_;
	Contacts->g2 = Sphere;
	((dxGeomUserData*)dGeomGetData(Sphere))->tri_material = Tri.material;
	if (dGeomGetUserData(Sphere)->callback)
	{
		PHCallContactCallback(dGeomGetUserData(Sphere)->callback, T->T, Contacts);
	}
	SURFACE(Contacts, 0)->mode = Tri.material;
	if (FaceSupport)
	{
		CylinderSupports.push_back({size_t(I - B), Contacts});
	}
	//////////////////////////////////
	//	++OutTriCount;
	return 1;
}

// A neighboring plane is a replacement only if the finite triangle actually
// emitted a face contact. Defer this decision until both orders are equivalent.
int dcTriListCollider::FinishSphereFeatures(dxGeom* Shape, dxGeom* Mesh, dContactGeom* Contacts, int Stride, int Count, int Limit)
{
	for (const auto& Feature : PendingFeatures)
	{
		if (Count >= Limit)
		{
			break;
		}
		const auto* End = Feature.Faces + Feature.Count;
		if (std::any_of(CylinderSupports.begin(), CylinderSupports.end(), [&](const FaceContact& Support)
		{
			return std::find(Feature.Faces, End, Support.Face) != End;
		}))
		{
			continue;
		}
		const auto& Face = B[Feature.Faces[0]];
		auto* Point = CONTACT(Contacts, Count * Stride);
		Point->g1 = Mesh;
		Point->g2 = Shape;
		cast_fv(Point->pos) = Feature.Point;
		cast_fv(Point->normal) = Feature.Normal;
		Point->depth = Feature.Depth;
		SURFACE(Contacts, Count * Stride)->mode = Face.GetTri().material;
		auto* Data = dGeomGetUserData(Shape);
		Data->tri_material = Face.GetTri().material;
		if (Data->callback)
		{
			PHCallContactCallback(Data->callback, Face, Point);
		}
#ifdef DEBUG_DRAW
		auto Trace = Feature.Trace;
		Trace.Fallback = true;
		ContactOrigin::Record(Point, 1, Feature.Count == 2 ? "edge" : "vertex", Feature.FaceNormal,
			false, u32(Face.tris_id), 0.f, 0.f, false, Trace);
#endif
		++Count;
	}
	return Count;
}
