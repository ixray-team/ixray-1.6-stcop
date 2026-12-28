#pragma once
#include "dcTriangle.h"
#include "../ContactOrigin.h"
#include <cstring>
struct dxGeom;
struct dxGeomUserData;
struct dxTriList;

namespace BoxTriangle
{
	struct Box;
}

enum
{
	fl_engaged_v0 = 1 << 0,
	fl_engaged_v1 = 1 << 1,
	fl_engaged_v2 = 1 << 2,
	fl_engaged_s0 = 1 << 3,
	fl_engaged_s1 = 1 << 4,
	fl_engaged_s2 = 1 << 5,
	PatchVisited = 1 << 6,
	PatchCovered = 1 << 7,
};

class dcTriListCollider;

class dcTriListCollider
{
#if defined(IXRAY_UNIT_TEST)
	public:
	bool TestFlatContacts();
	static bool TestBoxRim();
	static bool TestBoxTransfer(u16 Material);
private:
#endif
	bool CollisionFixes = false;
	static bool TransferGroundSupport(dxGeom* Cylinder, const xr_vector<TriabgleCDBData>& Candidates, Triangle& Ground);
	template <class Query>
	static bool TransferBoxSupport(dxGeom* Shape, dxGeomUserData& Data, Triangle& Saved, Query&& CrossOnly);
	template <class T>
	int CollidePositive(T& Primitive, Triangle& Face, Fvector (&Vertices)[3], dxGeom* Shape, dxGeom* Mesh,
		dContactGeom* Contacts, int Stride, float RadiusSquared, size_t& Budget);
	bool CollectFlatPatch(const Triangle& Seed, const Fvector& Center, float RadiusSquared, size_t& Budget, bool Cylinder = false);
	// Query-local indices, never retained across changes to the candidate list.
	struct FaceScratch
	{
		u16 Neighbors[3]{}; // Zero: unknown. Otherwise one plus the index (or candidate count for a miss).
		bool InGroup = false;
	};
	xr_vector<FaceScratch> Scratch;
	void ResetContactQuery();
	void PrepareFaceScratch();
	// Only the portion of a finite edge inside the oriented box needs support.
	static constexpr size_t MaxFan = 16;
	struct EdgeCoverage
	{
		struct Segment
		{
			double From, To;
			size_t Face;
		};
		double First = 0.0, Last = 1.0;
		size_t Count = 0;
		Segment Parts[MaxFan];
	};
	size_t FindSeamNeighbor(size_t Index, size_t Edge, bool AllowMaterialBoundary = false, const Fvector* Witness = nullptr, EdgeCoverage* Coverage = nullptr);
#ifdef DEBUG_DRAW
	SSeamTrace Seam{};
#endif
	struct SeamFeature
	{
		Fvector Point, Normal;
		float Depth;
		size_t Count;
		size_t Faces[MaxFan]; // Source first. Two faces for an edge, a closed fan for a vertex.
#ifdef DEBUG_DRAW
		Fvector FaceNormal{};
		SSeamTrace Trace{};
#endif
	};
	xr_vector<SeamFeature> PendingFeatures;
	struct FaceContact
	{
		size_t Face;
		dContactGeom* Point;
	};
	xr_vector<FaceContact> CylinderSupports;
	xr_vector<FaceContact> CylinderEdges;
	bool KeepCylinderEdge(size_t Face, dContactGeom* Point, float MinHalfExtent);
	xr_vector<FaceContact> BoxSupports;
	bool CheckBoxEdge(int Edge, const Fvector (&Vertices)[3], const BoxTriangle::Box& Shape, const Fvector& FaceNormal,
		SeamFeature& Feature, const Fvector* Witness = nullptr);
	bool IsInternalBoxSupport(const Fvector (&Vertices)[3], const BoxTriangle::Box& Shape, const Fvector& FaceNormal, const Fvector& Outward);
	u32 FilterBoxContacts(size_t Face, dContactGeom* Contacts, int Stride, u32 Count, float Tolerance);
	struct CylinderSupportPoint
	{
		Fvector Position, Normal;
		float Depth;
		size_t Face;
	};
	xr_vector<size_t> CylinderGroup;
	xr_vector<CylinderSupportPoint> CylinderCandidates;
	static int ClipCylinderSupport(const TriabgleCDBData& Face, size_t Index, const Fvector& Center, const Fvector& Axis,
		float Radius, float HalfLength, CylinderSupportPoint* Output);
	static constexpr size_t SeamScanLimit = 4096;
	size_t SeamScanBudget = SeamScanLimit;
	bool BeginSeamScan();
	size_t InternalSeamNeighbor(size_t Edge, const Fvector& FaceNormal, const Fvector& ContactNormal, const Fvector& Center, const Fvector* Witness = nullptr, EdgeCoverage* Coverage = nullptr);
	bool RejectSeamNormal(size_t Edge, size_t Neighbor, const Fvector& FaceNormal, const Fvector& ContactNormal, const Fvector& Center);
	bool CheckSeam(bool Vertex, int Index, const Fvector& FaceNormal, const Fvector& Center, SeamFeature& Feature, const Fvector* Witness = nullptr, EdgeCoverage* Coverage = nullptr);
	bool InternalSeamVertex(u32 Vertex, const Fvector& Center, SeamFeature& Feature) const;
	int FinishCylinderFeatures(dxGeom* Shape, dxGeom* Mesh, dContactGeom* Contacts, int Stride, int Count, int Limit);
	int FinishSphereFeatures(dxGeom* Shape, dxGeom* Mesh, dContactGeom* Contacts, int Stride, int Count, int Limit);
	static bool SameInstance(const TriabgleCDBData& Left, const TriabgleCDBData& Right)
	{
		return Left.model == Right.model && std::memcmp(&Left.InvXFORM, &Right.InvXFORM, sizeof(Fmatrix)) == 0;
	}

	dxGeom* Geometry; // The geom object
	dxTriList* GeomData; // Buffered pointer to classdata

	xr_vector<Triangle> pos_tries;
	xr_vector<Triangle> neg_tries;
	xr_vector<flags8> gl_cl_tries_state;
	xr_vector<TriabgleCDBData>::iterator I,E,B;
public:
	dcTriListCollider(dxGeom* Geometry);
	~dcTriListCollider();
	int CollideBox(dxGeom* Box, int Flags, dContactGeom* Contact, int Stride);
	int CollideSphere(dxGeom* Sphere, int Flags, dContactGeom* Contact, int Stride);
	int CollideCylinder(dxGeom* Cylinder, int Flags, dContactGeom* Contacts, int Stride);

private:
	IC void VxToGlClTriState(u32 v);
	IC void SideToGlClTriState(u32 v0, u32 v1);
	template <class T>
	IC int dSortTriPrimitiveCollide(T primitive,
	                                dxGeom* o1,
	                                dxGeom* o2,
	                                int flags,
	                                dContactGeom* contact,
	                                int skip,
	                                const Fvector& AABB
	);
	IC dReal PointSphereTest(const dReal* center,
	                         const dReal radius,
	                         const dReal* pt,
	                         dReal* norm);
	IC dReal FragmentonSphereTest(const dReal* center,
	                              const dReal radius,
	                              const dReal* pt1,
	                              const dReal* pt2,
	                              dReal* norm);
	IC bool FragmentonSphereTest(const dReal* center,
	                             const dReal radius,
	                             const dReal* pt1,
	                             const dReal* pt2,
	                             dReal* norm,
	                             dReal& depth);
	IC bool PointSphereTest(const dReal* center,
	                        const dReal radius,
	                        const dReal* pt,
	                        dReal* norm,
	                        dReal& depth);
	int dSortedTriSphere(const dReal* /**v1/**/,
	                     const dReal* /**v2/**/,
	                     const dReal* triAx,
	                     const TriabgleCDBData& T,
	                     dReal dist,
	                     dxGeom* Sphere,
	                     dxGeom* Geometry,
	                     int Flags,
	                     dContactGeom* Contacts,
	                     int skip
	);
	IC float dSphereProj(dxGeom* sphere, const dReal* /**normal/**/)
	{
		VERIFY(dGeomGetClass(sphere)== dSphereClass);
		return dGeomSphereGetRadius(sphere);
	}

	int dTriSphere(const dReal* v0,
	               const dReal* v1,
	               const dReal* v2,
	               Triangle* T,
	               dxGeom* Sphere,
	               dxGeom* Geometry,
	               int Flags,
	               dContactGeom* Contacts,
	               int /**skip/**/);
	IC float dBoxProj(dxGeom* box, const dReal* normal);
	IC void CrossProjLine(const dReal* pt1, const dReal* vc1, const dReal* pt2, const dReal* vc2, dReal* proj);
	IC void CrossProjLine1(const dReal* pt1, const dReal* vc1, const dReal* pt2, const dReal* vc2, dReal* proj);
	IC bool CrossProjLine14(const dReal* pt1, const dReal* vc1, const dReal* pt2, const dReal* vc2, dReal hside, dReal* proj);
	IC bool IsPtInBx(const dReal* Pt, const dReal* BxP, const dReal* BxEx, const dReal* BxR);
	IC dReal FragmentonBoxTest(const dReal* Pt1, const dReal* Pt2, const dReal* BxP, const dReal* BxEx, const dReal* R, dReal* norm, dReal* pos);
	int dSortedTriBox(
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
	);
	int dTriBox(
		const dReal* v0,
		const dReal* v1,
		const dReal* v2,
		Triangle* T,
		dxGeom* o1,
		dxGeom* o2,
		int flags,
		dContactGeom* contact,
		int skip
	);
	IC bool circleLineIntersection(const dReal* cn, const dReal* cp, dReal r, const dReal* lv, const dReal* lp, dReal sign, dVector3 point);
	IC float dCylProj(dxGeom* cylinder, const dReal* normal);
	int dSortedTriCyl(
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
	);
	int dTriCyl(
		const dReal* v0,
		const dReal* v1,
		const dReal* v2,
		Triangle* T,
		dxGeom* o1,
		dxGeom* o2,
		int flags,
		dContactGeom* contact,
		int skip
	);
	IC bool cylinderCrossesLine(const dReal* p,
	                            const dReal* R,
	                            dReal hlz,
	                            const dReal* v0,
	                            const dReal* v1,
	                            const dReal* l,
	                            dVector3 pos);
	IC float Proj(dxGeom* o, const dReal* normal);
	IC int Collide(
		const dReal* v0,
		const dReal* v1,
		const dReal* v2,
		Triangle* T,
		dxGeom* o1,
		dxGeom* o2,
		int flags,
		dContactGeom* contact,
		int skip
	);
	IC int CollidePlain(
		const dReal* triSideAx0,
		const dReal* triSideAx1,
		const dReal* triAx,
		CDB::TRI* T,
		dReal dist,
		dxGeom* o1,
		dxGeom* o2,
		int flags,
		dContactGeom* contact,
		int skip
	);
	TRI_PRIMITIVE_COLIDE_CLASS_DECLARE(Cyl)

	TRI_PRIMITIVE_COLIDE_CLASS_DECLARE(Sphere)

	TRI_PRIMITIVE_COLIDE_CLASS_DECLARE(Box)
};

TRI_PRIMITIVE_COLIDE_CLASS_IMPLEMENT(Box)
TRI_PRIMITIVE_COLIDE_CLASS_IMPLEMENT(Cyl)
TRI_PRIMITIVE_COLIDE_CLASS_IMPLEMENT(Sphere)
IC void dcTriListCollider::VxToGlClTriState(u32 v)
{
	//CDB::TRI*       T_array      = Level().ObjectSpace.GetStaticTris();
	auto LI = I + 1;
	for (; E != LI; ++LI)
	{
		if (CollisionFixes && (I->GetTri().material != LI->GetTri().material || !SameInstance(*I, *LI)))
		{
			continue;
		}
		auto& verts = LI->GetTri().verts;
		flags8& state = gl_cl_tries_state[LI - B];
		if (verts[0] == v)
		{
			state.set(fl_engaged_v0,true);
		}
		if (verts[1] == v)
		{
			state.set(fl_engaged_v1,true);
		}
		if (verts[2] == v)
		{
			state.set(fl_engaged_v2,true);
		}
	}
}

IC void dcTriListCollider::SideToGlClTriState(u32 v0, u32 v1)
{
	//      = Level().ObjectSpace.GetStaticTris();
	auto LI = I + 1;
	for (; E != LI; ++LI)
	{
		if (CollisionFixes && (I->GetTri().material != LI->GetTri().material || !SameInstance(*I, *LI)))
		{
			continue;
		}
		auto& verts = LI->GetTri().verts;
		flags8& state = gl_cl_tries_state[LI - B];
		if (verts[0] == v1 && verts[1] == v0)
		{
			state.set(fl_engaged_s0,true);
		}
		if (verts[1] == v1 && verts[2] == v0)
		{
			state.set(fl_engaged_s1,true);
		}
		if (verts[2] == v1 && verts[0] == v0)
		{
			state.set(fl_engaged_s2,true);
		}
	}
}
