#include "StdAfx.h"
#include "dTriColliderCommon.h"
#include "dTriBox.h"
#include "../ContactOrigin.h"
#include "dcTriListCollider.h"
#include "BoxTriangle.h"


int dcTriListCollider::dSortedTriBox(
	const dReal* triSideAx0,
	const dReal* triSideAx1,
	const dReal* triAx,
	//const dReal* v0,
	//const dReal* v1,
	//const dReal* v2,
	const TriabgleCDBData& T,
	dReal dist,
	dxGeom* o1,
	dxGeom* o2,
	int flags,
	dContactGeom* contact,
	int skip
)
{
	VERIFY(skip >= (int)sizeof(dContactGeom));
	VERIFY(dGeomGetClass(o1) == dBoxClass);


	const dReal* R = dGeomGetRotation(o1);
	const dReal* p = dGeomGetPosition(o1);
	dVector3 hside;
	dGeomBoxGetLengths(o1, hside);
	hside[0] /= 2.f;
	hside[1] /= 2.f;
	hside[2] /= 2.f;
	// find number of contacts requested
	int maxc = flags & NUMC_MASK;
	if (maxc < 1)
		maxc = 1;
	if (maxc > 3)
		maxc = 3; // no more than 3 contacts per box allowed

	int code = 0;
	dReal outDepth;
	char signum; //,sn;


	dReal sidePr =
		dFabs(dDOT14(triAx,R+0)*hside[0]) +
		dFabs(dDOT14(triAx,R+1)*hside[1]) +
		dFabs(dDOT14(triAx,R+2)*hside[2]);


	dReal depth = sidePr - dist; //dFabs(dist);
	outDepth = depth;
	signum = -1; //dist<0.f ? -1 : 1;
	code = 0;

	if (depth < 0.f)
		return 0;

	unsigned int i;

	dVector3 norm, pos;
	unsigned int ret = 1;

	if (code == 0)
	{
		norm[0] = triAx[0] * signum;
		norm[1] = triAx[1] * signum;
		norm[2] = triAx[2] * signum;

		/////////////////////////////////////////// from geom.cpp dCollideBP
		dReal Q1 = -signum * dDOT14(triAx, R + 0);
		dReal Q2 = -signum * dDOT14(triAx, R + 1);
		dReal Q3 = -signum * dDOT14(triAx, R + 2);
		dReal A1 = 2.f * hside[0] * Q1;
		dReal A2 = 2.f * hside[1] * Q2;
		dReal A3 = 2.f * hside[2] * Q3;
		dReal B1 = dFabs(A1);
		dReal B2 = dFabs(A2);
		dReal B3 = dFabs(A3);

		pos[0] = p[0];
		pos[1] = p[1];
		pos[2] = p[2];

#define FOO(i,op) \
  pos[0] op hside[i] * R[0+i]; \
  pos[1] op hside[i] * R[4+i]; \
  pos[2] op hside[i] * R[8+i];
#define BAR(i,iinc) if (A ## iinc > 0) { FOO(i,-=) } else { FOO(i,+=) }
		BAR(0, 1);
		BAR(1, 2);
		BAR(2, 3);
#undef FOO
#undef BAR

		///////////////////////////////////////////////////////////


		if (maxc == 1)
			goto done;

		// get the second and third contact points by starting from `p' and going
		// along the two sides with the smallest projected length.

		//(@slipch) it is not perfectly right for triangle collision 
		//because it need to check if additional points are in the triangle but it seems cause no problem

#define FOO(i,j,op) \
  CONTACT(contact,i*skip)->pos[0] = pos[0] op 2.f*hside[j] * R[0+j]; \
  CONTACT(contact,i*skip)->pos[1] = pos[1] op 2.f*hside[j] * R[4+j]; \
  CONTACT(contact,i*skip)->pos[2] = pos[2] op 2.f*hside[j] * R[8+j];
#define BAR(ctact,side,sideinc) \
  depth -= B ## sideinc; \
  if (depth < 0) goto done; \
  if (A ## sideinc > 0) { FOO(ctact,side,+) } else { FOO(ctact,side,-) } \
  CONTACT(contact,ctact*skip)->depth = depth; \
  ++ret;

		CONTACT(contact, skip)->normal[0] = triAx[0] * signum;
		CONTACT(contact, skip)->normal[1] = triAx[1] * signum;
		CONTACT(contact, skip)->normal[2] = triAx[2] * signum;
		if (maxc == 3)
		{
			CONTACT(contact, 2 * skip)->normal[0] = triAx[0] * signum;
			CONTACT(contact, 2 * skip)->normal[1] = triAx[1] * signum;
			CONTACT(contact, 2 * skip)->normal[2] = triAx[2] * signum;
		}

		if (B1 < B2)
		{
			if (B3 < B1)
				goto use_side_3;
			else
			{
				BAR(1, 0, 1); // use side 1
				if (maxc == 2)
					goto done;
				if (B2 < B3)
					goto contact2_2;
				else
					goto contact2_3;
			}
		}
		else
		{
			if (B3 < B2)
			{
			use_side_3: // use side 3
				BAR(1, 2, 3);
				if (maxc == 2)
					goto done;
				if (B1 < B2)
					goto contact2_1;
				else
					goto contact2_2;
			}
			else
			{
				BAR(1, 1, 2); // use side 2
				if (maxc == 2)
					goto done;
				if (B1 < B3)
					goto contact2_1;
				else
					goto contact2_3;
			}
		}

	contact2_1: BAR(2, 0, 1);
		goto done;
	contact2_2: BAR(2, 1, 2);
		goto done;
	contact2_3: BAR(2, 2, 3);
		goto done;
#undef FOO
#undef BAR

	done: ;

		////////////////////////////////////////////////////////////// end (from geom.cpp dCollideBP)
	}


	contact->pos[0] = pos[0];
	contact->pos[1] = pos[1];
	contact->pos[2] = pos[2];

	contact->depth = outDepth;

	auto& Tri = T.GetTri();
	for (i = 0; i < ret; ++i)
	{
		CONTACT(contact, i * skip)->g1 = const_cast<dxGeom*>(o2);
		CONTACT(contact, i * skip)->g2 = const_cast<dxGeom*>(o1);
		CONTACT(contact, i * skip)->normal[0] = norm[0];
		CONTACT(contact, i * skip)->normal[1] = norm[1];
		CONTACT(contact, i * skip)->normal[2] = norm[2];
		SURFACE(contact, i * skip)->mode = Tri.material;
	}
	if (ret && dGeomGetUserData(o1)->callback)
	{
		PHCallContactCallback(dGeomGetUserData(o1)->callback, T, contact);
	}
	return ret;
}

/*
bool test_cross_side( dReal* outAx, dReal& outDepth, dReal *pos, dReal& outSignum, int &code, u8 c,  const dReal* R, const dReal* hside, const dReal* p,  const dReal* triSideAx, const dReal* vax,   const dReal* vox  )
{

for( u8 i=0;i<3;++i){
	dVector3 axis;
	dCROSS114(axis,=,triSideAx ,R+i );
	accurate_normalize(axis);
	int ix1=(i+1)%3;
	int ix2=(i+2)%3;
	dReal sidePr=
		dFabs(dDOT14(axis,R+ix1)*hside[ix1])+
		dFabs(dDOT14(axis,R+ix2)*hside[ix2]);

	dReal	dist_ax=dDOT(vax,axis)-dDOT(p,axis);
	dReal	dist_ox=dDOT(vox,axis)-dDOT(p,axis);

	bool isPdistax=dist_ax>0.f;
	bool isPdistox=dist_ox>0.f;
	if(isPdistax != isPdistox) continue;

	dReal depth_ax=sidePr-dFabs(dist_ax);
	dReal depth_ox=sidePr-dFabs(dist_ox);
	if( depth_ax>depth_ox ){
		if(depth_ax>0.f){
			if(depth_ax*1.05f<outDepth) 
						{
							dReal sgn=dist_ax<0.f ? -1.f : 1.f;
							dReal sgn1=sgn*dDOT14(axis,R+ix1)<0.f ? -1.f : 1.f;
							dReal sgn2=sgn*dDOT14(axis,R+ix2)<0.f ? -1.f : 1.f;
							dVector3 crpos;
							for(int ii=0;ii<3;++ii)
								crpos[ii]=p[ii]+R[ii*4+ix1]*hside[ix1]*sgn1+R[ii*4+ix2]*hside[ix2]*sgn2;
						
							if( dcTriListCollider::CrossProjLine14( vax, triSideAx, crpos,R+i, hside[i], pos ) )
							{
							outDepth=depth_ax;
							outSignum=sgn;
							outAx[0]=axis[0];
							outAx[1]=axis[1];
							outAx[2]=axis[2];
							code=c+i;
							}
						}
					}
			else return true;
		}
	}
 return false;
}
*/
IC bool normalize_if_possible(dReal* v)
{
	dReal sqr_magnitude = dDOT(v, v);
	if (sqr_magnitude < EPS_S)
		return false;
	dReal l = dRecipSqrt(sqr_magnitude);
	v[0] *= l;
	v[1] *= l;
	v[2] *= l;
	return true;
}

namespace
{
	// A triangle clipped against six box planes has at most nine vertices.
	// Keep all geometry relative to the box center on large levels.
	struct SupportPolygon
	{
		Dvector Points[9];
		int Count = 0;

		void Append(const Dvector& Point)
		{
			if (Count < 9)
			{
				Points[Count++] = Point;
			}
		}

		void Clip(const Dvector& Origin, const Dvector& Inward, SupportPolygon& Result) const
		{
			Result.Count = 0;
			if (!Count)
			{
				return;
			}
			Dvector Previous = Points[Count - 1];
			double From = Inward.dotproduct(Previous - Origin);
			for (int Index = 0; Index < Count; ++Index)
			{
				const Dvector& Current = Points[Index];
				const double To = Inward.dotproduct(Current - Origin);
				if ((From < 0.0 && To > 0.0) || (From > 0.0 && To < 0.0))
				{
					Result.Append(Previous + (Current - Previous) * (From / (From - To)));
				}
				if (To >= 0.0)
				{
					Result.Append(Current);
				}
				Previous = Current;
				From = To;
			}
		}
	};

	// A large normal change needs a clear improvement over the face manifold.
	constexpr float SupportGain(float Facing)
	{
		// Interpolate in cosine space around the old 15, 45 and 75 degree cuts.
		const auto Ramp = [Facing](float Start, float End)
		{
			const float T = std::clamp((Start - Facing) / (Start - End), 0.f, 1.f);
			return T * T * (3.f - 2.f * T);
		};
		return 0.05f + 0.10f * Ramp(0.995f, 0.937f) + 0.10f * Ramp(0.83f, 0.584f) + 0.15f * Ramp(0.43f, 0.088f);
	}

	constexpr bool PreferFiniteSupport(float Facing, float Depth, float Reference)
	{
		constexpr float MinGain = 0.001f;
		const float Gain = SupportGain(Facing);
		return Facing >= 0.f && Depth > 0.f && Reference - Depth > MinGain && Depth < Reference * (1.f - Gain);
	}

	static_assert(PreferFiniteSupport(0.f, 0.002f, 0.09f));
	static_assert(!PreferFiniteSupport(0.f, 0.07f, 0.09f));
	static_assert(!PreferFiniteSupport(0.99f, 0.001f, 0.0018f));
	static_assert(!PreferFiniteSupport(-0.1f, 0.002f, 0.09f));

	// Clip before choosing the endpoints so a remote triangle vertex cannot
	// apply torque outside the box. A single available slot gets the midpoint.
	u32 BoxTriangleWitnesses(const BoxTriangle::Box& Shape, const Fvector* Vertices, const Fvector& Normal,
		const Fvector& FaceNormal, float SatDepth, dContactGeom* Contacts, int Stride, int Limit)
	{
		SupportPolygon Polygon, Scratch;
		const Dvector Center(Shape.Center);
		for (int I = 0; I < 3; ++I)
		{
			Polygon.Append(Dvector(Vertices[I]) - Center);
		}
		for (int I = 0; I < 3; ++I)
		{
			const Dvector Axis(Shape.Axis[I]);
			const Dvector Extent = Axis * double(Shape.Half[I]);
			Polygon.Clip(Extent * -1.0, Axis, Scratch);
			Scratch.Clip(Extent, Axis * -1.0, Polygon);
		}
		if (!Polygon.Count)
		{
			return 0;
		}
		const Dvector Direction(Normal);
		Dvector Along;
		Along.crossproduct(Dvector(FaceNormal), Direction);
		const auto* Extreme = std::max_element(Polygon.Points, Polygon.Points + Polygon.Count, [&](const auto& A, const auto& B)
		{
			return Direction.dotproduct(A) < Direction.dotproduct(B);
		});
		const double Peak = Direction.dotproduct(*Extreme);
		// Measure from the box support plane, not from a remote triangle vertex.
		const double Radius = Shape.Radius(Normal);
		// For a nearly parallel box face its support corner overestimates
		// penetration at the shallow end. Intersect that face along the SAT axis.
		int Face = -1;
		double Facing = 0.0;
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			const double Projection = Direction.dotproduct(Dvector(Shape.Axis[Axis]));
			if (std::abs(Projection) > 0.999)
			{
				Face = Axis;
				Facing = Projection;
				break;
			}
		}
		const auto DepthAt = [&](const Dvector& Point)
		{
			double Value = std::min(double(SatDepth), Radius + Direction.dotproduct(Point));
			if (Face >= 0)
			{
				const double Offset = Point.dotproduct(Dvector(Shape.Axis[Face]));
				const double Local = (Shape.Half[Face] + (Facing > 0.0 ? Offset : -Offset)) / std::abs(Facing);
				const double Weight = std::min(1.0, (std::abs(Facing) - 0.999) / 0.0009);
				Value += Weight * (std::min(Value, Local) - Value);
			}
			return Value;
		};
		const double Depth = std::min(double(SatDepth), Radius + Peak);
		if (!(Depth > 0.0) || Limit < 1)
		{
			return 0;
		}
		const double Band = std::min(Depth * 0.25, std::clamp(Radius * 0.002, 1.e-5, 0.001));
		const Dvector* Low = nullptr;
		const Dvector* High = nullptr;
		for (int Index = 0; Index < Polygon.Count; ++Index)
		{
			const auto& Point = Polygon.Points[Index];
			if (Peak - Direction.dotproduct(Point) > Band || DepthAt(Point) <= 0.0)
			{
				continue;
			}
			if (!Low || Along.dotproduct(Point) < Along.dotproduct(*Low))
			{
				Low = &Point;
			}
			if (!High || Along.dotproduct(Point) > Along.dotproduct(*High))
			{
				High = &Point;
			}
		}
		if (!Low)
		{
			return 0;
		}
		const auto Write = [&](dContactGeom* Contact, const Dvector& Point)
		{
			cast_fv(Contact->pos).set(Center + Point);
			Contact->depth = float(DepthAt(Point));
		};
		const double MinSpan = std::clamp(Radius * 0.005, 0.001, 0.005);
		if (Limit >= 2 && Low->distance_to_sqr(*High) > MinSpan * MinSpan)
		{
			if (DepthAt(*High) > DepthAt(*Low))
			{
				std::swap(Low, High);
			}
			Write(Contacts, *Low);
			Write(CONTACT(Contacts, Stride), *High);
			return 2;
		}
		Write(Contacts, (*Low + *High) * 0.5);
		return 1;
	}

	struct SupportPoint
	{
		Dvector Offset;
		double Depth;
	};

	bool ClipEdgeToBox(const Dvector& From, const Dvector& Delta, const Dvector* Axes, const dReal* HalfSize,
		int SkipAxis, double& First, double& Last)
	{
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			if (Axis == SkipAxis)
			{
				continue;
			}
			const double Offset = Axes[Axis].dotproduct(From);
			const double Step = Axes[Axis].dotproduct(Delta);
			if (std::abs(Step) < 1.e-12)
			{
				if (std::abs(Offset) > HalfSize[Axis])
				{
					return false;
				}
				continue;
			}
			const double A = (-HalfSize[Axis] - Offset) / Step;
			const double B = (HalfSize[Axis] - Offset) / Step;
			First = std::max(First, std::min(A, B));
			Last = std::min(Last, std::max(A, B));
			if (First > Last)
			{
				return false;
			}
		}
		return true;
	}

	// An edge almost parallel to a box face can support both ends of its
	// intersection with that face. A single SAT witness flips ends as the
	// box rocks through zero tilt. Keep the finite edge and clip in box space.
	int ClipBoxEdge(const dReal* Start, const dReal* End, const dReal* Position, const dReal* Rotation,
		const dReal* HalfSize, const dReal* TriangleNormal, dReal* Normal, dContactGeom* Contacts, int Stride, int Limit)
	{
		constexpr double FaceAlignment = 0.99985; // About one degree.
		int Face = -1;
		Dvector Axes[3];
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			Axes[Axis].set(Rotation[Axis], Rotation[4 + Axis], Rotation[8 + Axis]);
			if (std::abs(dDOT14(Normal, Rotation + Axis)) >= FaceAlignment)
			{
				Face = Axis;
			}
		}
		if (Face < 0)
		{
			return 0;
		}

		const Dvector FaceNormal = Axes[Face] * (dDOT14(Normal, Rotation + Face) < 0.f ? -1.0 : 1.0);
		if (FaceNormal.dotproduct(Dvector(cast_fv(TriangleNormal))) > 0.0)
		{
			return 0;
		}

		const Dvector Center = cast_fv(Position);
		const Dvector From = Dvector(cast_fv(Start)) - Center;
		const Dvector Delta = Dvector(cast_fv(End)) - Dvector(cast_fv(Start));
		double First = 0.0;
		double Last = 1.0;
		if (!ClipEdgeToBox(From, Delta, Axes, HalfSize, Face, First, Last))
		{
			return 0;
		}

		// Prefer the deeper endpoint when only one contact is available.
		if (FaceNormal.dotproduct(Delta) < 0.0)
		{
			std::swap(First, Last);
		}
		int Count = 0;
		for (double Fraction : { First, Last })
		{
			const Dvector Point = From + Delta * Fraction;
			const double Depth = HalfSize[Face] - FaceNormal.dotproduct(Point);
			if (Depth < 0.0 || Depth > HalfSize[Face] || Count == Limit)
			{
				break;
			}
			Fvector WorldPoint;
			WorldPoint.set(Center + Point);
			if (Count && WorldPoint.distance_to_sqr(cast_fv(Contacts->pos)) <= 1.e-8f)
			{
				break;
			}
			auto* Contact = CONTACT(Contacts, Count * Stride);
			cast_fv(Contact->pos).set(WorldPoint);
			Contact->depth = float(Depth);
			++Count;
		}
		if (Count)
		{
			cast_fv(Normal).set(FaceNormal);
		}
		return Count;
	}

	int ClipBoxSupport(const dReal* V0, const dReal* V1, const dReal* V2, const dReal* PlaneNormal,
		const dReal* Position, const dReal* Rotation, const dReal* HalfSize, dContactGeom* Contacts, int Stride, int Limit)
	{
		const Dvector Center = cast_fv(Position);
		const Dvector Normal = cast_fv(PlaneNormal);
		const Dvector TrianglePoints[] = { Dvector(cast_fv(V0)) - Center, Dvector(cast_fv(V1)) - Center, Dvector(cast_fv(V2)) - Center };
		Dvector Inward[3], Spans[3];
		for (int Index = 0; Index < 3; ++Index)
		{
			Inward[Index].crossproduct(Normal, TrianglePoints[(Index + 1) % 3] - TrianglePoints[Index]);
			const Dvector Axis(Rotation[Index], Rotation[4 + Index], Rotation[8 + Index]);
			Spans[Index] = Axis * HalfSize[Index];
		}

		// A tilted box can present up to three faces to a ledge. Clipping only
		// the lowest corners loses support on strips narrower than the box.
		SupportPoint Candidates[3 * 7];
		int Count = 0;
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			const double Projection = Normal.dotproduct(Spans[Axis]);
			if (std::abs(Projection) <= 1.e-7 * HalfSize[Axis])
			{
				continue;
			}
			const Dvector Mid = Projection > 0.0 ? -Spans[Axis] : Spans[Axis];
			const Dvector& U = Spans[(Axis + 1) % 3];
			const Dvector& V = Spans[(Axis + 2) % 3];
			SupportPolygon Face, Clipped;
			Face.Count = 4;
			Face.Points[0] = Mid - U - V;
			Face.Points[1] = Mid + U - V;
			Face.Points[2] = Mid + U + V;
			Face.Points[3] = Mid - U + V;
			Face.Clip(TrianglePoints[0], Inward[0], Clipped);
			Clipped.Clip(TrianglePoints[1], Inward[1], Face);
			Face.Clip(TrianglePoints[2], Inward[2], Clipped);
			for (int Index = 0; Index < Clipped.Count; ++Index)
			{
				const auto& Point = Clipped.Points[Index];
				const double Depth = Normal.dotproduct(TrianglePoints[0] - Point);
				if (Depth >= 0.0)
				{
					Candidates[Count++] = { Point, Depth };
				}
			}
		}

		// Keep the deepest point, then spread the others in the tangent plane.
		// Shared corners and coincident intersections must not add solver rows.
		int Selected = 0;
		while (Selected < Count && Selected < Limit)
		{
			int Best = -1;
			double BestScore = Selected == 0 ? -1.0 : 1.e-12;
			for (int Index = Selected; Index < Count; ++Index)
			{
				double Score = Candidates[Index].Depth;
				for (int Prev = 0; Prev < Selected; ++Prev)
				{
					const Dvector Delta = Candidates[Index].Offset - Candidates[Prev].Offset;
					const Dvector Tangent = Delta - Normal * Normal.dotproduct(Delta);
					const double Squared = Tangent.square_magnitude();
					Score = Prev == 0 ? Squared : std::min(Score, Squared);
				}
				if (Score > BestScore)
				{
					BestScore = Score;
					Best = Index;
				}
			}
			if (Best < 0)
			{
				break;
			}
			std::swap(Candidates[Selected], Candidates[Best]);
			auto* Contact = CONTACT(Contacts, Selected * Stride);
			cast_fv(Contact->pos).set(Center + Candidates[Selected].Offset);
			Contact->depth = float(Candidates[Selected].Depth);
			++Selected;
		}
		return Selected;
	}
}

#ifdef IXRAY_UNIT_TEST
bool dcTriListCollider::TestBoxRim()
{
	float Previous = SupportGain(1.f);
	for (int Step = 1; Step <= 10000; ++Step)
	{
		const float Gain = SupportGain(1.f - Step * 0.0001f);
		if (Gain < Previous - 1.e-6f || Gain - Previous > 0.0003f)
		{
			return false;
		}
		Previous = Gain;
	}
	// A long rim grazes a slightly yawed box. Both ends must survive, with
	// the shallow end changing sides as the yaw crosses zero.
	const Fvector Up(0.f, 1.f, 0.f), Outward(-1.f, 0.f, 0.f);
	for (float Origin : {0.f, 1024.f})
	{
		const Fvector V[] = {{Origin, 0.f, -4.f}, {Origin, 0.f, 4.f}, {Origin + 2.f, 0.f, 0.f}};
		BoxTriangle::Box Shape;
		Shape.Center.set(Origin - 0.49f, 0.1f, 0.f);
		Shape.Half.set(0.5f, 0.2f, 1.f);
		Shape.Axis[1] = Up;
		for (int Step = -10; Step <= 10; ++Step)
		{
			const float Angle = Step * 0.0001f;
			Shape.Axis[0].set(std::cos(Angle), 0.f, -std::sin(Angle));
			Shape.Axis[2].set(std::sin(Angle), 0.f, std::cos(Angle));
			const float Depth = Shape.Radius(Outward) - (Origin - Shape.Center.x);
			dContact Points[2]{};
			if (BoxTriangleWitnesses(Shape, V, Outward, Up, Depth, &Points[0].geom, sizeof(dContact), 2) != 2 ||
				std::abs(Points[0].geom.pos[2] - Points[1].geom.pos[2]) < 1.99f ||
				std::abs(Points[0].geom.depth - Points[1].geom.depth - 2.f * std::abs(Angle)) > 1.e-5f || Points[1].geom.depth <= 0.f)
			{
				return false;
			}
			Points[1].geom.depth = -1.f;
			if (BoxTriangleWitnesses(Shape, V, Outward, Up, Depth, &Points[0].geom, sizeof(dContact), 1) != 1 ||
				std::abs(Points[0].geom.pos[2]) > 0.001f || Points[1].geom.depth != -1.f)
			{
				return false;
			}
		}
	}
	return true;
}
#endif

bool dcTriListCollider::CheckBoxEdge(int Edge, const Fvector (&Vertices)[3], const BoxTriangle::Box& Shape, const Fvector& FaceNormal,
	SeamFeature& Feature, const Fvector* Witness)
{
	// A single witness can miss an exposed end. For a point contact keep
	// the original witness test, or require a full edge if there is none.
	const Dvector Start(Vertices[Edge]);
	const Dvector Delta = Dvector(Vertices[(Edge + 1) % 3]) - Start;
	const Dvector Axes[] = {Dvector(Shape.Axis[0]), Dvector(Shape.Axis[1]), Dvector(Shape.Axis[2])};
	EdgeCoverage Coverage;
	const bool HasSpan = ClipEdgeToBox(Start - Dvector(Shape.Center), Delta, Axes, cast_fp(Shape.Half), -1, Coverage.First, Coverage.Last) &&
		Coverage.Last > Coverage.First;
	return CheckSeam(false, Edge, FaceNormal, Shape.Center, Feature, HasSpan ? nullptr : Witness, HasSpan ? &Coverage : nullptr);
}

bool dcTriListCollider::IsInternalBoxSupport(const Fvector (&Vertices)[3], const BoxTriangle::Box& Shape, const Fvector& FaceNormal, const Fvector& Outward)
{
	SeamFeature Feature{};
	Feature.Normal = Outward * -1.f;
	const auto& Center = Shape.Center;
	const bool Exhausted = size_t(E - B) > SeamScanBudget && E - B >= 2;
	float Projection[3];
	for (int Index = 0; Index < 3; ++Index)
	{
		Projection[Index] = Outward.dotproduct(Vertices[Index] - Center);
	}
	const auto Peak = std::max_element(Projection, Projection + 3);
	for (int Edge = 0; Edge < 3; ++Edge)
	{
		if (*Peak - Projection[Edge] <= EPS_S && *Peak - Projection[(Edge + 1) % 3] <= EPS_S)
		{
			return CheckBoxEdge(Edge, Vertices, Shape, FaceNormal, Feature) || Exhausted;
		}
	}
	return CheckSeam(true, int(Peak - Projection), FaceNormal, Center, Feature) || Exhausted;
}

// Only compare accepted contacts from this box/mesh query. At a shared vertex
// different triangle normals can yield exactly the same solver constraint.
u32 dcTriListCollider::FilterBoxContacts(size_t Face, dContactGeom* Contacts, int Stride, u32 Count, float Tolerance)
{
	const auto& Source = B[Face];
	const float DistanceSquared = Tolerance * Tolerance;
	u32 Kept = 0;
	for (u32 Index = 0; Index < Count; ++Index)
	{
		const auto* Point = CONTACT(Contacts, Index * Stride);
		const bool Duplicate = std::any_of(BoxSupports.begin(), BoxSupports.end(), [&](const FaceContact& Existing)
		{
			const auto* Other = Existing.Point;
			return cast_fv(Point->pos).distance_to_sqr(cast_fv(Other->pos)) <= DistanceSquared &&
				std::abs(Point->depth - Other->depth) <= Tolerance &&
				cast_fv(Point->normal).distance_to_sqr(cast_fv(Other->normal)) <= 1.e-6f &&
				Source.GetTri().material == B[Existing.Face].GetTri().material && SameInstance(Source, B[Existing.Face]);
		});
		if (Duplicate)
		{
			continue;
		}
		auto* Target = CONTACT(Contacts, Kept * Stride);
		if (Target != Point)
		{
			// Geometry IDs, material and normal are common to the entire batch.
			cast_fv(Target->pos) = cast_fv(Point->pos);
			Target->depth = Point->depth;
		}
		BoxSupports.push_back({Face, Target});
		++Kept;
	}
	return Kept;
}

int dcTriListCollider::dTriBox(
	const dReal* v0,
	const dReal* v1,
	const dReal* v2,
	Triangle* T,
	dxGeom* o1,
	dxGeom* o2,
	int flags,
	dContactGeom* contact,
	int skip
)
{
	VERIFY(skip >= (int)sizeof(dContactGeom));
	VERIFY(dGeomGetClass(o1) == dBoxClass);


	const dReal* R = dGeomGetRotation(o1);
	const dReal* p = dGeomGetPosition(o1);
	dVector3 hside;
	dGeomBoxGetLengths(o1, hside);
	hside[0] /= 2.f;
	hside[1] /= 2.f;
	hside[2] /= 2.f;

	//dVector3 triAx;
	const dReal* triSideAx0 = T->side0; //{v1[0]-v0[0],v1[1]-v0[1],v1[2]-v0[2]};
	const dReal* triSideAx1 = T->side1; //{v2[0]-v1[0],v2[1]-v1[1],v2[2]-v1[2]};
	dVector3 triSideAx2 = {v0[0] - v2[0], v0[1] - v2[1], v0[2] - v2[2]};
	//dCROSS(triAx,=,triSideAx0,triSideAx1);
	int code = 0;
	dReal outDepth;
	dReal signum;
	//sepparation along tri plane normal;
	const dReal* triAx = T->norm;
	//accurate_normalize(triAx);


	dReal sidePr =
		dFabs(dDOT14(triAx,R+0)*hside[0]) +
		dFabs(dDOT14(triAx,R+1)*hside[1]) +
		dFabs(dDOT14(triAx,R+2)*hside[2]);

	dReal dist = -T->dist;
	//dist=dDOT(triAx,v0)-dDOT(triAx,p);
	dReal depth = sidePr - dFabs(dist);
	outDepth = depth;
	signum = dist < 0.f ? -1.f : 1.f;
	code = 0;
	if (depth < 0.f)
		return 0;


	bool isPdist0, isPdist1, isPdist2;
	bool test0 = true, test1 = true, test2 = true;
	bool test00, test01, test02;
	bool test10, test11, test12;
	bool test20, test21, test22;

	dReal depth0, depth1, depth2;
	dReal dist0, dist1, dist2;


#define CMP(sd,c)	\
if(depth0>depth1)\
		if(depth0>depth2) \
			if(test0##sd){\
			  if(test0)\
				if(depth0<outDepth)\
					{\
					outDepth=depth0;\
					signum=dist0<0.f ? -1.f : 1.f;\
					code=c;\
					}\
			}\
			else return 0;\
		else\
			if(test2##sd){\
			  if(test2)\
				if(depth2<outDepth) \
					{\
					outDepth=depth2;\
					signum=dist2<0.f ? -1.f : 1.f;\
					code=c+2;\
					}\
			}\
			else return 0;\
else\
		if(depth1>depth2)\
			if(test1##sd){\
			  if(test1)\
				if(depth1<outDepth) \
					{\
					outDepth=depth1;\
					signum=dist1<0.f ? -1.f : 1.f;\
					code=c+1;\
					}\
			}\
			else return 0;\
\
		else\
			if(test2##sd){\
			  if(test2)\
				if(depth2<outDepth) \
					{\
					outDepth=depth2;\
					signum=dist2<0.f ? -1.f : 1.f;\
					code=c+2;\
					}\
			}\
			else return 0;


#define TEST(sd, c) \
\
dist0=dDOT14(v0,R+sd)-dDOT14(p,R+sd);\
dist1=dDOT14(v1,R+sd)-dDOT14(p,R+sd);\
dist2=dDOT14(v2,R+sd)-dDOT14(p,R+sd);\
\
isPdist0=dist0>0.f;\
isPdist1=dist1>0.f;\
isPdist2=dist2>0.f;\
\
depth0=hside[sd]-dFabs(dist0);\
depth1=hside[sd]-dFabs(dist1);\
depth2=hside[sd]-dFabs(dist2);\
test0##sd = depth0>0.f;\
test1##sd = depth1>0.f;\
test2##sd = depth2>0.f;\
\
test0 =test0 && test0##sd;\
test1 =test1 && test1##sd;\
test2 =test2 && test2##sd;\
\
if(isPdist0==isPdist1 && isPdist1==isPdist2)\
{\
CMP(sd,c)\
}

	const bool Flat = CollisionFixes && gl_cl_tries_state[I - B].test(PatchCovered);
	if (!Flat)
	{
		TEST(0, 1)
		TEST(1, 4)
		TEST(2, 7)
	}

#undef CMP
#undef TEST

	unsigned int i;

	dVector3 axis, outAx;

	/*
	#define TEST(ax,ox,c) \
	for(i=0;i<3;++i){\
		dCROSS114(axis,=,triSideAx##ax,R+i);\
		accurate_normalize(axis);\
		int ix1=(i+1)%3;\
		int ix2=(i+2)%3;\
		sidePr=\
			dFabs(dDOT14(axis,R+ix1)*hside[ix1])+\
			dFabs(dDOT14(axis,R+ix2)*hside[ix2]);\
	\
		dist##ax=(dDOT(v##ax,axis)-dDOT(p,axis));\
		dist##ox=(dDOT(v##ox,axis)-dDOT(p,axis));\
				signum=dist##ox<0.f ? -1.f : 1.f;\
	\
	depth##ax=sidePr-signum*dist##ax;\
	depth##ox=sidePr-signum*dist##ox;\
		if(depth##ax<depth##ox){\
				if(depth##ax>0.f){\
				if(depth##ax<outDepth){ \
					if(dDOT(axis,triAx)*signum<0.f)	{\
							outDepth=depth##ax;\
							outAx[0]=axis[0];\
							outAx[1]=axis[1];\
							outAx[2]=axis[2];\
							code=c+i;\
						}\
				}\
					}\
				else return 0;\
		}\
	}
	*/
	dVector3 pos;

#define TEST(ax,ox,c) \
for(i=0;i<3;++i){\
	dCROSS114(axis,=,triSideAx##ax,R+i);\
	if(!normalize_if_possible(axis)) continue;\
	int ix1=(i+1)%3;\
	int ix2=(i+2)%3;\
	sidePr=\
		dFabs(dDOT14(axis,R+ix1)*hside[ix1])+\
		dFabs(dDOT14(axis,R+ix2)*hside[ix2]);\
\
	dist##ax=dDOT(v##ax,axis)-dDOT(p,axis);\
	dist##ox=dDOT(v##ox,axis)-dDOT(p,axis);\
\
isPdist##ax=dist##ax>0.f;\
isPdist##ox=dist##ox>0.f;\
if(isPdist##ax != isPdist##ox) continue;\
\
depth##ax=sidePr-dFabs(dist##ax);\
depth##ox=sidePr-dFabs(dist##ox);\
	if(depth##ax>depth##ox){\
			if(depth##ax>0.f){\
				if(depth##ax*1.05f<outDepth) \
					{\
						dReal sgn=dist##ax<0.f ? -1.f : 1.f;\
						dReal sgn1=sgn*dDOT14(axis,R+ix1)<0.f ? -1.f : 1.f;\
						dReal sgn2=sgn*dDOT14(axis,R+ix2)<0.f ? -1.f : 1.f;\
						for(int ii=0;ii<3;++ii) crpos[ii]=p[ii]+R[ii*4+ix1]*hside[ix1]*sgn1+R[ii*4+ix2]*hside[ix2]*sgn2;\
						if(CrossProjLine14(v##ax,triSideAx##ax,crpos,R+i,hside[i],pos))\
						{\
						outDepth=depth##ax;\
						signum=sgn;\
						outAx[0]=axis[0];\
						outAx[1]=axis[1];\
						outAx[2]=axis[2];\
						code=c+i;\
						}\
					}\
				}\
			else return 0;\
	}\
}

	dVector3 crpos;
	//#define TEST(ax,ox,c) 
	//test_cross_side( dReal* outAx, dReal& outDepth, dReal *pos, dReal& outSignum, u8 &code, u8 c,  const dReal* R, const dReal* hside, const dReal* p,  const dReal* triSideAx, const dReal* vax,   const dReal* vox  )
	//if( test_cross_side (outAx,outDepth,pos,signum,code,10,R,hside,p,triSideAx0,v0,v2) )
	// return 0;
	if (!Flat)
	{
		TEST(0, 2, 10)
		TEST(1, 0, 13)
		TEST(2, 1, 16)
	}

#undef TEST

	//////////////////////////////////////////////////////////////////////
	///if we get to this poit tri touches box
	dVector3 norm;
	unsigned int ret = 1;

	// An early box-axis test can select a vertex before the other two
	// coordinates have been checked. Never apply the impulse at a remote vertex.
	if (CollisionFixes && code > 0 && code <= 9)
	{
		const dReal* Vertices[] = { v0, v1, v2 };
		const Fvector Offset = cast_fv(Vertices[(code - 1) % 3]) - cast_fv(p);
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			if (std::abs(dDOT14(&Offset.x, R + Axis)) > hside[Axis] + EPS_S)
			{
				code = 0;
				break;
			}
		}
	}

#ifdef DEBUG_DRAW
	bool FiniteSupport = false;
#endif
	const auto GetBox = [&]()
	{
		BoxTriangle::Box Shape;
		Shape.Center = cast_fv(p);
		Shape.Half = cast_fv(hside);
		for (int Axis = 0; Axis < 3; ++Axis)
		{
			Shape.Axis[Axis].set(R[Axis], R[4 + Axis], R[8 + Axis]);
		}
		return Shape;
	};
	bool ClipSupport = CollisionFixes && !Flat && code == 0;
	if (ClipSupport)
	{
		ret = ClipBoxSupport(v0, v1, v2, triAx, p, R, hside, contact, skip, std::clamp(flags & NUMC_MASK, 1, 4));
		if (!ret)
		{
			return 0;
		}
		cast_fv(norm).invert(cast_fv(triAx));
		// The legacy axis tests require a valid vertex/edge pair and can miss
		// a separating axis. Recheck the finite triangle, not the infinite plane.
		const auto Shape = GetBox();
		const Fvector Vertices[] = {cast_fv(v0), cast_fv(v1), cast_fv(v2)};
		auto Separation = BoxTriangle::Measure(Shape, Vertices, cast_fv(triAx));
		if (Separation.Gap > EPS_S)
		{
			return 0;
		}
		// Keep the original manifold on near ties and never push into a one-sided face.
		const float ReferenceDepth = contact->depth; // ClipBoxSupport selects the deepest point first.
		const auto& FaceNormal = cast_fv(triAx);
		if (Separation.Gap < 0.f && Separation.Normal.dotproduct(FaceNormal) < 0.f)
		{
			Separation = BoxTriangle::Measure(Shape, Vertices, FaceNormal, true);
		}
		const bool Prefer = PreferFiniteSupport(Separation.Normal.dotproduct(FaceNormal), -Separation.Gap, ReferenceDepth);
		if (Prefer && !IsInternalBoxSupport(Vertices, Shape, FaceNormal, Separation.Normal))
		{
			const u32 Count = BoxTriangleWitnesses(Shape, Vertices, Separation.Normal, FaceNormal, -Separation.Gap, contact, skip, flags & NUMC_MASK);
			if (Count)
			{
				ret = Count;
#ifdef DEBUG_DRAW
				FiniteSupport = true;
#endif
				cast_fv(norm).invert(Separation.Normal);
			}
		}
	}
	else if (code == 0)
	{
		norm[0] = triAx[0] * signum;
		norm[1] = triAx[1] * signum;
		norm[2] = triAx[2] * signum;

		/////////////////////////////////////////// from geom.cpp dCollideBP
		dReal Q1 = -signum * dDOT14(triAx, R + 0);
		dReal Q2 = -signum * dDOT14(triAx, R + 1);
		dReal Q3 = -signum * dDOT14(triAx, R + 2);
		dReal A1 = 2.f * hside[0] * Q1;
		dReal A2 = 2.f * hside[1] * Q2;
		dReal A3 = 2.f * hside[2] * Q3;
		dReal B1 = dFabs(A1);
		dReal B2 = dFabs(A2);
		dReal B3 = dFabs(A3);

		pos[0] = p[0];
		pos[1] = p[1];
		pos[2] = p[2];

#define FOO(i,op) \
  pos[0] op hside[i] * R[0+i]; \
  pos[1] op hside[i] * R[4+i]; \
  pos[2] op hside[i] * R[8+i];
#define BAR(i,iinc) if (A ## iinc > 0) { FOO(i,-=) } else { FOO(i,+=) }
		BAR(0, 1);
		BAR(1, 2);
		BAR(2, 3);
#undef FOO
#undef BAR

		///////////////////////////////////////////////////////////


#define TRI_CONTAIN_POINT(pos)	{\
 dVector3 cross0, cross1, cross2;\
 dReal ds0,ds1,ds2;\
 \
  dCROSS(cross0,=,triAx,triSideAx0);\
  ds0=dDOT(cross0,v0);\
\
  dCROSS(cross1,=,triAx,triSideAx1);\
  ds1=dDOT(cross1,v1);\
\
  dCROSS(cross2,=,triAx,triSideAx2);\
  ds2=dDOT(cross2,v2);\
\
  if(dDOT(cross0,pos)-ds0>0.f && \
	 dDOT(cross1,pos)-ds1>0.f && \
	 dDOT(cross2,pos)-ds2>0.f) ++ret;\
}
		///////////////////////////////////////////////////////////


		// get the second and third contact points by starting from `p' and going
		// along the two sides with the smallest projected length.

		dReal* pdepth;
		dContactGeom *prc, *c = CONTACT(contact, ret * skip);
		prc = c;
#define FOO(j,op,spoint) \
	c->pos[0] = spoint[0] op 2.f*hside[j] * R[0+j]; \
	c->pos[1] = spoint[1] op 2.f*hside[j] * R[4+j]; \
	c->pos[2] = spoint[2] op 2.f*hside[j] * R[8+j];
#define BAR(side,sideinc,spos,sdepth) \
  {\
  pdepth=&(c->depth);\
  *pdepth =sdepth-B ## sideinc; \
  if (A ## sideinc > 0) { FOO(side,+,spos) } else { FOO(side,-,spos) } \
  prc=c;\
  if (!(*pdepth < 0)) \
	{\
	++ret;\
	c=CONTACT(contact,ret*skip);\
	}\
  }
		//TRI_CONTAIN_POINT(CONTACT(contact,ret*skip)->pos)

		if (B1 < B2)
		{
			BAR(0, 1, pos, depth);
			if (B2 < B3)
			{
				BAR(1, 2, pos, depth);
				BAR(0, 1, prc->pos, prc->depth);
			}
			else
			{
				BAR(2, 3, pos, depth);
				BAR(0, 1, prc->pos, prc->depth);
			}
		}
		else
		{
			BAR(1, 2, pos, depth);
			if (B1 < B3)
			{
				BAR(0, 1, pos, depth);
				BAR(1, 2, prc->pos, prc->depth);
			}
			else
			{
				BAR(2, 3, pos, depth);
				BAR(1, 2, prc->pos, prc->depth);
			}
		}
		/*
	  
		if (B1 < B2) {
		  if (B3 < B1) goto use_side_3; else {
		    BAR(0,1,pos);	// use side 1
		    if (maxc == 2) goto done;
		    if (B2 < B3) goto contact2_2; else goto contact2_3;
		  }
		}
		else {
		  if (B3 < B2) {
		    use_side_3:	// use side 3
		    BAR(2,3,pos);
		    if (maxc == 2) goto done;
		    if (B1 < B2) goto contact2_1; else goto contact2_2;
		  }
		  else {
		    BAR(1,2,pos);	// use side 2
		    if (maxc == 2) goto done;
		    if (B1 < B3) goto contact2_1; else goto contact2_3;
		  }
		}
	  
		contact2_1: BAR(0,1,pos); goto done;
		contact2_2: BAR(1,2,pos); goto done;
		contact2_3: BAR(2,3,pos); goto done;
	  */
#undef FOO
#undef FOO1
#undef BAR
#undef TRI_CONTAIN_POINT
		//done: ;

		////////////////////////////////////////////////////////////// end (from geom.cpp dCollideBP)
	}
	else if (code <= 9)
	{
		switch ((code - 1) % 3)
		{
			case 0:
				pos[0] = v0[0];
				pos[1] = v0[1];
				pos[2] = v0[2];
				break;
			case 1:
				pos[0] = v1[0];
				pos[1] = v1[1];
				pos[2] = v1[2];
				break;
			case 2:
				pos[0] = v2[0];
				pos[1] = v2[1];
				pos[2] = v2[2];
				break;
		}
		switch ((code - 1) / 3)
		{
			case 0:
			{
				norm[0] = R[0] * signum;
				norm[1] = R[4] * signum;
				norm[2] = R[8] * signum;
			}
			break;

			case 1:
			{
				norm[0] = R[1] * signum;
				norm[1] = R[5] * signum;
				norm[2] = R[9] * signum;
			}
			break;
			case 2:
			{
				norm[0] = R[2] * signum;
				norm[1] = R[6] * signum;
				norm[2] = R[10] * signum;
			}
			break;
		}
	}
	else
	{
		norm[0] = outAx[0] * signum;
		norm[1] = outAx[1] * signum;
		norm[2] = outAx[2] * signum;

		//pos[0]=crpos[0];
		//pos[1]=crpos[1];
		//pos[2]=crpos[2];


		/////////////
		/*
		  dReal Q1 = -signum*dDOT14(outAx,R+0);
		  dReal Q2 = -signum*dDOT14(outAx,R+1);
		  dReal Q3 = -signum*dDOT14(outAx,R+2);
		  dReal A1 = 2.f*hside[0] * Q1;
		  dReal A2 = 2.f*hside[1] * Q2;
		  dReal A3 = 2.f*hside[2] * Q3;
		  pos[0]=p[0];
		  pos[1]=p[1];
		  pos[2]=p[2];
		
		#define FOO(i,op) \
		  pos[0] op hside[i] * R[0+i]; \
		  pos[1] op hside[i] * R[4+i]; \
		  pos[2] op hside[i] * R[8+i];
		#define BAR(i,iinc) if (A ## iinc > 0) { FOO(i,-=) } else { FOO(i,+=) }
		  BAR(0,1);
		  BAR(1,2);
		  BAR(2,3);
		#undef FOO
		#undef BAR
		////////////////
		
		
		switch((code-10)/3){
		
		case 0:
					CrossProjLine1(v0,triSideAx0,pos,R+(code-10),pos);
					if(pos[0]==dInfinity){
											pos[0]=(v1[0]+v0[0])/2.f;
											pos[1]=(v1[1]+v0[1])/2.f;
											pos[2]=(v1[2]+v0[2])/2.f;
										}
		break;
		
		case 1:
					CrossProjLine1(v1,triSideAx1,pos,R+(code-13),pos);
					if(pos[0]==dInfinity){
											pos[0]=(v2[0]+v1[0])/2.f;
											pos[1]=(v2[1]+v1[1])/2.f;
											pos[2]=(v2[2]+v1[2])/2.f;
											}
		break;
		
		case 2:
					CrossProjLine1(v0,triSideAx2,pos,R+(code-16),pos);
					if(pos[0]==dInfinity){
											pos[0]=(v2[0]+v0[0])/2.f;
											pos[1]=(v2[1]+v0[1])/2.f;
											pos[2]=(v2[2]+v0[2])/2.f;
										}
		
		}
		*/
	}

	if (dDOT(norm, triAx) > 0.f)
		return 0;


	if (CollisionFixes && code > 0 && !Flat)
	{
		const bool Vertex = code <= 9;
		const int Index = Vertex ? (code - 1) % 3 : (code - 10) / 3;
		SeamFeature Feature{cast_fv(pos), cast_fv(norm), outDepth, 0, {}};
		const Fvector Vertices[] = {cast_fv(v0), cast_fv(v1), cast_fv(v2)};
		const bool Internal = Vertex ? CheckSeam(true, Index, cast_fv(triAx), cast_fv(p), Feature) :
			CheckBoxEdge(Index, Vertices, GetBox(), cast_fv(triAx), Feature, &Feature.Point);
		if (Internal)
		{
			// Only replace a false feature when the finite source face actually
			// supports the box. Never drop the original SAT contact on failure.
			const int Count = ClipBoxSupport(v0, v1, v2, triAx, p, R, hside, contact, skip, std::clamp(flags & NUMC_MASK, 1, 4));
			if (Count > 0)
			{
				cast_fv(norm).invert(cast_fv(triAx));
				ret = Count;
				ClipSupport = true;
			}
#ifdef DEBUG_DRAW
			Seam.Fallback = !ClipSupport;
#endif
		}
	}
	if (CollisionFixes && code >= 10 && !ClipSupport)
	{
		const int Edge = (code - 10) / 3;
		if (gl_cl_tries_state[I - B].test(u8(fl_engaged_s0 << Edge)))
		{
			return 0;
		}
		const dReal* Vertices[] = { v0, v1, v2 };
		const int Next = (Edge + 1) % 3;
		const int Count = ClipBoxEdge(Vertices[Edge], Vertices[Next], p, R, hside, triAx, norm, contact, skip,
			std::clamp(flags & NUMC_MASK, 1, 2));
		if (Count)
		{
			const auto& Tri = T->T.GetTri();
			SideToGlClTriState(Tri.verts[Edge], Tri.verts[Next]);
			ret = Count;
			ClipSupport = true;
		}
	}

	if (!ClipSupport)
	{
		contact->pos[0] = pos[0];
		contact->pos[1] = pos[1];
		contact->pos[2] = pos[2];
		contact->depth = outDepth;
	}
	for (u32 i_ = 0; i_ < ret; ++i_)
	{
		CONTACT(contact, i_ * skip)->g1 = const_cast<dxGeom*>(o2);
		CONTACT(contact, i_ * skip)->g2 = const_cast<dxGeom*>(o1);
		CONTACT(contact, i_ * skip)->normal[0] = norm[0];
		CONTACT(contact, i_ * skip)->normal[1] = norm[1];
		CONTACT(contact, i_ * skip)->normal[2] = norm[2];
		SURFACE(contact, i_ * skip)->mode = T->T.GetTri().material;
	}
	if (CollisionFixes && ret)
	{
		// Keep the tolerance below 0.1% of the shortest side for thin boxes.
		const float Tolerance = std::min(0.0005f, 0.002f * std::min({hside[0], hside[1], hside[2]}));
		ret = FilterBoxContacts(size_t(I - B), contact, skip, ret, Tolerance);
	}
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
	if (ContactOrigin::Base && ret)
	{
		const auto Probe = GetBox();
		const Fvector Points[] = {cast_fv(v0), cast_fv(v1), cast_fv(v2)};
		const auto& FaceNormal = cast_fv(triAx);
		const float PlaneDepth = Probe.Radius(FaceNormal) - FaceNormal.dotproduct(Probe.Center - Points[0]);
		const auto Sat = BoxTriangle::Measure(Probe, Points, FaceNormal);
		ContactOrigin::Record(contact, ret, FiniteSupport ? "finite" : Seam.Internal && !Seam.Fallback ? "face-seam" : code == 0 ? "face" : code <= 9 ? "vertex" : "edge",
			FaceNormal, false, u32(T->T.tris_id), PlaneDepth, -Sat.Gap, Flat, Seam);
	}
#endif
	if (ret && dGeomGetUserData(o1)->callback)
	{
		Fvector verts[3];
		T->T.GetVerts(verts);
		PHCallContactCallback(dGeomGetUserData(o1)->callback,T->T, contact);
	}
	return ret;
}
