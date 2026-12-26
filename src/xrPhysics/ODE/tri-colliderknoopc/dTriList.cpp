#include "StdAfx.h"

#include "dTriCollideK.h"
#include "dxTriList.h"
#include "dcTriListCollider.h"
#include "../ExtendedGeom.h"
#include "dSortTriPrimitive.h"

int dTriListClass = -1;

dcTriListCollider* GetData(dxGeom* TriList)
{
	dxTriList* Data = (dxTriList*)dGeomGetClassData(TriList);

	return Data->Collider;
}


inline bool ValidateCollision(dxGeom* o1, dxGeom* o2)
{
	return dGeomGetUserData(o1)->b_static_colide;
	/*
	dxBody* b1 = dGeomGetBody(o1);

	dxBody* b2 = dGeomGetBody(o2);



	if (b1){

		if (!dBodyIsEnabled(b1)){

			b1 = 0;

		}

	}

	if (b2){

		if (!dBodyIsEnabled(b2)){

			b2 = 0;

		}

	}

	return b1 || b2;
	*/
	//return true;
}


int dCollideSTL(dxGeom* TriList, dxGeom* Sphere, int Flags, dContactGeom* Contact, int Stride) throw()
{
	if (ValidateCollision(Sphere, TriList))
	{
		return GetData(TriList)->CollideSphere(Sphere, Flags, Contact, Stride);
	}

	else
		return 0;
}


int dCollideBTL(dxGeom* TriList, dxGeom* Box, int Flags, dContactGeom* Contact, int Stride) throw()
{
	if (ValidateCollision(Box, TriList))
	{
		return GetData(TriList)->CollideBox(Box, Flags, Contact, Stride);
	}

	else
		return 0;
}

int dCollideCTL(dxGeom* TriList, dxGeom* Cyl, int Flags, dContactGeom* Contact, int Stride) throw()
{
	if (ValidateCollision(Cyl, TriList))
	{
		return GetData(TriList)->CollideCylinder(Cyl, Flags, Contact, Stride);
	}

	else
		return 0;
}


dColliderFn* dTriListColliderFn(int num)
{
	//	Log("in dTriListColliderFn ");
	//	Msg("num=%d",num);
	if (num == dBoxClass)
	{
		return (dColliderFn*)&dCollideBTL;
	}
	if (num == dSphereClass)
	{
		return (dColliderFn*)&dCollideSTL;
	}

	if (num == dCylinderClassUser)
		return (dColliderFn*)&dCollideCTL;

	return 0;
}

int dAABBTestTL(dxGeom* TriList, dxGeom* Object, dReal AABB[6]) throw()
{
	return 1;
}

void dDestroyTriList(dGeomID g)
{
	xr_delete(((dxTriList*)dGeomGetClassData(g))->Collider);
}


/* External functions */

void dGeomTriListSetCallback(dGeomID g, dTriCallback* Callback)
{
	dxTriList* Data = (dxTriList*)dGeomGetClassData(g);

	Data->Callback = Callback;
}


dTriCallback* dGeomTriListGetCallback(dGeomID g)
{
	dxTriList* Data = (dxTriList*)dGeomGetClassData(g);

	return Data->Callback;
}


void dGeomTriListSetArrayCallback(dGeomID g, dTriArrayCallback* ArrayCallback)
{
	dxTriList* Data = (dxTriList*)dGeomGetClassData(g);

	Data->ArrayCallback = ArrayCallback;
}


dTriArrayCallback* dGeomTriListGetArrayCallback(dGeomID g)
{
	dxTriList* Data = (dxTriList*)dGeomGetClassData(g);

	return Data->ArrayCallback;
}


dxGeom* dCreateTriList(dSpaceID space, dTriCallback* Callback, dTriArrayCallback* ArrayCallback)
{
	if (dTriListClass == -1)
	{
		dGeomClass c;

		c.bytes = sizeof(dxTriList);

		c.collider = &dTriListColliderFn;

		c.aabb = &dInfiniteAABB;

		c.aabb_test = &dAABBTestTL;

		//	c.aabb_test=nullptr;
		c.dtor = &dDestroyTriList;


		dTriListClass = dCreateGeomClass(&c);
	}


	dxGeom* g = dCreateGeom(dTriListClass);

	if (space)
		dSpaceAdd(space, g);


	dxTriList* Data = (dxTriList*)dGeomGetClassData(g);

	Data->Callback = Callback;

	Data->ArrayCallback = ArrayCallback;

	Data->Collider = new dcTriListCollider(g);


	return g;
}

#if defined(IXRAY_UNIT_TEST)
namespace
{
	using TestGeometry = std::unique_ptr<dxGeom, decltype(&dGeomDestroy)>;
}

XRPHYSICS_API bool ValidateFlatContactsForTest()
{
	TestGeometry Mesh(dCreateTriList(nullptr, nullptr, nullptr), dGeomDestroy);
	return GetData(Mesh.get())->TestFlatContacts();
}

bool dcTriListCollider::TestFlatContacts()
{
	// Local copy of the 120 m ai_test seam. No dependency on a mounted addon,
	// the active level's collision model, or the user's console setting.
	CDB::MODEL Model;
	Model.verts.resize(4);
	Model.verts[0].set(872.000061f, -5.4f, 374.200012f);
	Model.verts[1].set(752.000061f, -5.4f, 374.200012f);
	Model.verts[2].set(887.000061f, -5.4f, 389.200012f);
	Model.verts[3].set(842.000061f, -5.4f, 344.200012f);
	u32 Material = 0;
	while (Material < GMLibrary().CountMaterial() && GMLibrary().GetMaterialByIdx(u16(Material))->Flags.test(SGameMtl::flPassable))
	{
		++Material;
	}
	if (Material == GMLibrary().CountMaterial())
	{
		return false;
	}
	Model.tris.resize(2);
	const u32 Indices[2][3] = { { 0, 1, 2 }, { 0, 3, 1 } };
	xr_vector<TriabgleCDBData> Faces(2);
	for (size_t Index = 0; Index < 2; ++Index)
	{
		std::copy_n(Indices[Index], 3, Model.tris[Index].verts);
		Model.tris[Index].material = u16(Material);
		Faces[Index].model = &Model;
		Faces[Index].tris_id = Index;
	}

	CollisionFixes = true;
	constexpr float Radius = 0.33783f;
	constexpr float Width = 0.237456f;
	constexpr float Depth = 0.005f;
	dContact Contacts[8] = {};
	const auto Gather = [&](auto Primitive, dxGeom* Shape, float RadiusSquared)
	{
		ResetContactQuery();
		const auto* Center = dGeomGetPosition(Shape);
		size_t Budget = 4096;
		gl_cl_tries_state.assign(Faces.size(), Flags8().assign(0));
		B = Faces.begin();
		E = Faces.end();
		int Count = 0;
		for (I = B; I != E; ++I)
		{
			Triangle Face;
			CalculateTri(*I, Center, Face);
			Fvector Vertices[3];
			I->GetVerts(Vertices);
			Count += CollidePositive(Primitive, Face, Vertices, Shape, Geometry, &Contacts[Count].geom, sizeof(dContact), RadiusSquared, Budget);
		}
		return FinishCylinderFeatures(Shape, Geometry, &Contacts[0].geom, sizeof(dContact), Count, 8);
	};
	const auto Check = [&](auto Primitive, dxGeom* Shape, float Offset, int Expected)
	{
		dGeomSetPosition(Shape, 812.f, Model.verts[0].y + Radius - Depth, Model.verts[0].z - Offset);
		const auto* Center = dGeomGetPosition(Shape);
		const int Count = Gather(Primitive, Shape, 0.25f);
		if (Count != Expected)
		{
			Msg("! [selftest] physics_flat_contacts: shape %d returned %d contacts, expected %d", dGeomGetClass(Shape), Count, Expected);
			return false;
		}
		for (int Index = 0; Index < Count; ++Index)
		{
			const auto& Point = Contacts[Index].geom;
			if (!(Point.normal[1] < -0.99999f && std::abs(Point.depth - Depth) < 0.0001f &&
				cast_fv(Point.pos).distance_to_sqr(cast_fv(Center)) < 0.25f))
			{
				return false;
			}
		}
		return true;
	};

	dxGeomUserData Data{};
	TestGeometry Wheel(dCreateCylinder(nullptr, Radius, Width), dGeomDestroy);
	TestGeometry Sphere(dCreateSphere(nullptr, Radius), dGeomDestroy);
	TestGeometry Box(dCreateBox(nullptr, Width, 2.f * Radius, Width), dGeomDestroy);
	dGeomSetData(Wheel.get(), &Data);
	dGeomSetData(Sphere.get(), &Data);
	dGeomSetData(Box.get(), &Data);
	const dMatrix3 Across = { 0, 1, 0, 0, 1, 0, 0, 0, 0, 0, -1, 0 };
	const dMatrix3 Sideways = { 1, 0, 0, 0, 0, 0, -1, 0, 0, 1, 0, 0 };
	for (int Order = 0; Order < 2; ++Order)
	{
		dGeomSetRotation(Wheel.get(), Across);
		if (!Check(CylTri(*this), Wheel.get(), 0.03f, 2) || !Check(CylTri(*this), Wheel.get(), 0.f, 2) ||
			!Check(SphereTri(*this), Sphere.get(), 0.03f, 1) || !Check(BoxTri(*this), Box.get(), 0.f, 4))
		{
			return false;
		}
		dGeomSetRotation(Wheel.get(), Sideways);
		if (!Check(CylTri(*this), Wheel.get(), 0.11673f, 2))
		{
			return false;
		}
		std::swap(Faces[0], Faces[1]);
	}

	const auto CanMerge = [&]()
	{
		ResetContactQuery();
		B = Faces.begin();
		E = Faces.end();
		I = B;
		gl_cl_tries_state.assign(Faces.size(), Flags8().assign(0));
		size_t Budget = 4096;
		Triangle Seed;
		const auto* Center = dGeomGetPosition(Box.get());
		CalculateTri(*I, Center, Seed);
		return CollectFlatPatch(Seed, cast_fv(Center), 0.25f, Budget);
	};
	// Warm the cache in both directions, then change instance and candidate order.
	// A cached neighbor must still consume a full scan of the patch budget.
	if (!CanMerge() || FindSeamNeighbor(0, 0) != 1 || FindSeamNeighbor(1, 2) != 0)
	{
		return false;
	}
	gl_cl_tries_state.assign(Faces.size(), Flags8().assign(0));
	Triangle CachedSeed;
	const auto* BoxCenter = dGeomGetPosition(Box.get());
	CalculateTri(*I, BoxCenter, CachedSeed);
	size_t ShortBudget = Faces.size() - 1;
	if (CollectFlatPatch(CachedSeed, cast_fv(BoxCenter), 0.25f, ShortBudget) || ShortBudget != 0)
	{
		return false;
	}
	Faces[1].InvXFORM.c.x += 1.f;
	if (CanMerge() || FindSeamNeighbor(0, 0, true) != Faces.size())
	{
		return false;
	}
	Faces[1] = Faces[0];
	Faces[1].tris_id = 1;
	std::swap(Faces[0], Faces[1]);
	if (!CanMerge() || FindSeamNeighbor(0, 0) != Faces.size() || FindSeamNeighbor(0, 2) != 1)
	{
		return false;
	}
	std::swap(Faces[0], Faces[1]);
	// A shallow road seam must keep separate faces but reject a sideways
	// cylinder impulse. The same normal is legitimate on an exposed edge.
	const auto IsInternal = [&]()
	{
		const Fvector Normal = { 0.f, -0.96f, 0.28f };
		const Fvector Up = { 0.f, 1.f, 0.f };
		return CylinderSeamNeighbor(0, Up, Normal, cast_fv(dGeomGetPosition(Box.get()))) < Faces.size();
	};
	Model.verts[3].y += 1.f;
	if (CanMerge() || !IsInternal())
	{
		return false;
	}
	CollisionFixes = false;
	const bool CorrectedWhenDisabled = IsInternal();
	CollisionFixes = true;
	Model.verts[3].y = Model.verts[0].y - 1.f;
	const Fvector RidgeNormal = { 0.f, -0.999872f, 0.016f };
	if (CorrectedWhenDisabled || CylinderSeamNeighbor(0, Fvector{0.f, 1.f, 0.f}, RidgeNormal, cast_fv(dGeomGetPosition(Box.get()))) != Faces.size())
	{
		return false;
	}
	// Place the cylinder just past the crest, with its axis along the seam.
	// The flat face supports both rims; the sloping neighbor must add no third point.
	dGeomSetRotation(Wheel.get(), Across);
	for (int Order = 0; Order < 2; ++Order)
	{
		if (!Check(CylTri(*this), Wheel.get(), -0.03f, 2))
		{
			return false;
		}
		// Simulate both triangles selecting the seam instead of a face.
		if (PendingFeatures.size() != 1)
		{
			return false;
		}
		CylinderSupports.clear();
		if (FinishCylinderFeatures(Wheel.get(), Geometry, &Contacts[0].geom, sizeof(dContact), 0, 8) != 2 ||
			std::abs(std::abs(Contacts[0].geom.pos[0] - Contacts[1].geom.pos[0]) - Width) > 0.0001f)
		{
			return false;
		}
		for (int J = 0; J < 2; ++J)
		{
			const auto& Point = Contacts[J].geom;
			if (Point.normal[1] > -0.99999f || std::abs(Point.depth - Depth) > 0.0001f ||
				std::abs(Point.pos[2] - dGeomGetPosition(Wheel.get())[2]) > 0.0001f)
			{
				return false;
			}
		}
		PendingFeatures.clear();
		std::swap(Faces[0], Faces[1]);
	}
	Model.verts[3].y = Model.verts[0].y;
	u32 Shoulder = Material + 1;
	while (Shoulder < GMLibrary().CountMaterial() && GMLibrary().GetMaterialByIdx(u16(Shoulder))->Flags.test(SGameMtl::flPassable))
	{
		++Shoulder;
	}
	if (Shoulder < GMLibrary().CountMaterial())
	{
		Model.tris[1].material = u16(Shoulder);
		if (CanMerge() || !IsInternal() || FindSeamNeighbor(0, 0) != Faces.size() ||
			FindSeamNeighbor(1, 2, true) != 0 || FindSeamNeighbor(1, 2) != Faces.size())
		{
			return false;
		}
	}
	else
	{
		Shoulder = Material;
	}
	Model.tris[1].material = u16(Material);
	// Zaton 1218669/1218670: a turning wheel lost all face contacts on this
	// seam. Sweep across it in both traversal orders, with the axle skewed.
	const auto SavedVertices = Model.verts;
	Model.verts[0].set(193.648010f, 33.242802f, -336.695007f);
	Model.verts[1].set(204.149002f, 33.241501f, -338.255005f);
	Model.verts[2].set(197.808014f, 33.237099f, -344.332001f);
	Model.verts[3].set(195.316986f, 33.242802f, -335.811005f);
	const dMatrix3 Turning = {0.96f, 0.28f, 0, 0, 0, 0, 1, 0, 0.28f, -0.96f, 0, 0};
	dGeomSetRotation(Wheel.get(), Turning);
	for (int Order = 0; Order < 2; ++Order)
	{
		for (int Step = -4; Step <= 4; ++Step)
		{
			dGeomSetPosition(Wheel.get(), 198.440f, 33.242f + Radius - 0.023f, -337.407f + 0.02f * Step);
			if (Gather(CylTri(*this), Wheel.get(), Radius * Radius + Width * Width * 0.25f + 0.0005f) != 2)
			{
				return false;
			}
			for (int J = 0; J < 2; ++J)
			{
				const auto& Point = Contacts[J].geom;
				if (!(Point.normal[1] < -0.99999f && std::abs(Point.depth - 0.023f) < 0.0005f))
				{
					return false;
				}
			}
		}
		std::swap(Faces[0], Faces[1]);
	}
	// Jupiter vertex 2771, triangles 1994/1995/2339/2343/14657. Replay the
	// sideways SAT normal in mesh convention, with and without face support.
	Model.verts.resize(6);
	Model.verts[0].set(440.181885f, 1.901758f, 358.630005f);
	Model.verts[1].set(440.281860f, 2.101758f, 341.200012f);
	Model.verts[2].set(430.216370f, 1.901758f, 358.630005f);
	Model.verts[3].set(441.624481f, 2.145781f, 358.385590f);
	Model.verts[4].set(429.968750f, 2.335117f, 374.613892f);
	Model.verts[5].set(439.899536f, 2.335117f, 374.613892f);
	const u32 Fan[5][3] = {{0, 1, 2}, {3, 1, 0}, {2, 4, 0}, {0, 5, 3}, {5, 0, 4}};
	Model.tris.resize(5);
	Faces.resize(5);
	for (size_t J = 0; J < 5; ++J)
	{
		std::copy_n(Fan[J], 3, Model.tris[J].verts);
		Model.tris[J].material = u16(J == 1 || J == 3 ? Shoulder : Material);
		Faces[J].model = &Model;
		Faces[J].tris_id = J;
	}
	const Fvector FanCenter = Model.verts[0] + Fvector{0.f, Radius - 0.04f, 0.1f};
	dGeomSetPosition(Wheel.get(), FanCenter.x, FanCenter.y, FanCenter.z);
	dGeomSetRotation(Wheel.get(), Across);
	CylinderFeature Side{Model.verts[0], {0.990f, -0.106f, -0.093f}, 0.039f, 0, {}};
#ifdef DEBUG_DRAW
	Side.FaceNormal.set(-0.165f, 0.986f, 0.010f);
#endif
	for (int Pass = 0; Pass < 2; ++Pass)
	{
		ResetContactQuery();
		B = Faces.begin();
		E = Faces.end();
		I = B + (Pass ? 3 : 1);
		if (!InternalCylinderVertex(0, FanCenter, Side) || Side.Count != 5)
		{
			return false;
		}
		// A vertex and two adjacent edges must produce one manifold, even
		// when their order and the underlying candidate order both change.
		PendingFeatures.assign(1, Side);
		for (size_t J : {size_t(1), size_t(4)})
		{
			auto Edge = Side;
			Edge.Count = 2;
			Edge.Faces[0] = Pass ? 1 : 3;
			Edge.Faces[1] = Pass ? 4 - J : J;
			PendingFeatures.push_back(Edge);
		}
		if (Pass)
		{
			std::reverse(PendingFeatures.begin(), PendingFeatures.end());
		}
		CylinderSupports.clear();
		Contacts[1].geom.depth = -1.f;
		if (FinishCylinderFeatures(Wheel.get(), Geometry, &Contacts[0].geom, sizeof(dContact), 0, 1) != 1 ||
			Contacts[1].geom.depth != -1.f ||
			FinishCylinderFeatures(Wheel.get(), Geometry, &Contacts[0].geom, sizeof(dContact), 1, 8) != 2 ||
			FinishCylinderFeatures(Wheel.get(), Geometry, &Contacts[0].geom, sizeof(dContact), 2, 8) != 2 ||
			!CylinderCandidates.empty() || std::any_of(Scratch.begin(), Scratch.end(), [](const FaceScratch& Face) { return Face.InGroup; }))
		{
			return false;
		}
		if (std::abs(std::abs(Contacts[0].geom.pos[0] - Contacts[1].geom.pos[0]) - Width) > 0.0001f)
		{
			return false;
		}
		for (int J = 0; J < 2; ++J)
		{
			const auto& Point = Contacts[J].geom;
			if (!(Point.normal[1] < -0.98f && Point.depth > 0.f &&
				Contacts[J].surface.mode == int(Point.pos[0] < FanCenter.x ? Material : Shoulder)))
			{
				return false;
			}
		}
		ResetContactQuery();
		const dMatrix3 Tilted = {-0.28f, 0.96f, 0.f, 0.f, 0.96f, 0.28f, 0.f, 0.f, 0.f, 0.f, -1.f, 0.f};
		dGeomSetRotation(Wheel.get(), Tilted);
		PendingFeatures.push_back(Side);
		const int TiltCount = FinishCylinderFeatures(Wheel.get(), Geometry, &Contacts[0].geom, sizeof(dContact), 0, 8);
		if (TiltCount < 1 || TiltCount > 2 || !(Contacts[0].geom.depth > 0.f && Contacts[0].geom.normal[1] < -0.98f))
		{
			return false;
		}
		ResetContactQuery();
		dGeomSetRotation(Wheel.get(), Across);
		std::reverse(Faces.begin(), Faces.end());
	}
	// The cap path must remain available even on a closed vertex fan.
	const Fvector Vertical = {0.f, 1.f, 0.f};
	const Fvector Horizontal = {1.f, 0.f, 0.f};
	CylinderScanBudget = Faces.size();
	if (BeginCylinderScan(Vertical, Vertical) || CylinderSideContact(Vertical, 0) ||
		!BeginCylinderScan(Horizontal, Vertical) || BeginCylinderScan(Horizontal, Vertical))
	{
		return false;
	}
	CylinderScanBudget = CylinderScanLimit;
	I = B + 1;
	--E;
	if (InternalCylinderVertex(0, FanCenter, Side))
	{
		return false; // Open fan.
	}
	++E;
	Model.verts[0].y += 0.5f;
	Side.Normal.set(0.f, -1.f, 0.f);
	if (InternalCylinderVertex(0, Model.verts[0] + Fvector{0.f, Radius, 0.f}, Side))
	{
		return false; // Valid upward reaction at a convex summit.
	}
	Faces.resize(2);
	Model.tris.resize(2);
	for (size_t J = 0; J < 2; ++J)
	{
		std::copy_n(Indices[J], 3, Model.tris[J].verts);
		Model.tris[J].material = u16(Material);
	}
	Model.verts = SavedVertices;
	Faces[1].InvXFORM.c.x += 1.f;
	if (CanMerge() || IsInternal())
	{
		return false;
	}
	Faces.pop_back();
	if (CanMerge() || IsInternal())
	{
		return false;
	}

	// Run the actual single-triangle fallback. There is no neighbor to merge.
	const auto SingleFace = [&](auto Primitive, dxGeom* Shape, const Fvector& Position, u8 Engaged = 0)
	{
		ResetContactQuery();
		dGeomSetPosition(Shape, Position.x, Position.y, Position.z);
		B = Faces.begin();
		E = Faces.end();
		I = B;
		gl_cl_tries_state.assign(1, Flags8().assign(Engaged));
		size_t Budget = 4096;
		Triangle Face;
		CalculateTri(*I, dGeomGetPosition(Shape), Face);
		Fvector Vertices[3];
		I->GetVerts(Vertices);
		return CollidePositive(Primitive, Face, Vertices, Shape, Geometry, &Contacts[0].geom, sizeof(dContact), 0.25f, Budget);
	};

	// Two edges are in range. The closer one must win regardless of winding start.
	Model.verts[0].set(0.f, 0.f, 0.f);
	Model.verts[1].set(1.f, 0.f, 0.2f);
	Model.verts[2].set(1.f, 0.f, 0.f);
	dGeomSphereSetRadius(Sphere.get(), 0.16f);
	const auto CheckSphere = [&](const Fvector& Center, const Fvector& Closest, u8 Engaged = 0)
	{
		if (SingleFace(SphereTri(*this), Sphere.get(), Center, Engaged) != 1)
		{
			return false;
		}
		const auto& Point = Contacts[0].geom;
		const float Distance = Center.distance_to(Closest);
		const Fvector Expected = (Closest - Center) / Distance;
		return std::abs(Point.depth - (0.16f - Distance)) < 1.e-5f &&
			cast_fv(Point.normal).distance_to_sqr(Expected) < 1.e-10f &&
			cast_fv(Point.pos).distance_to_sqr(Center + Expected * 0.16f) < 1.e-10f;
	};
	const Fvector SphereCenter(0.5f, 0.1f, -0.01f);
	const Fvector ClosestEdge(0.5f, 0.f, 0.f);
	auto& Order = Model.tris[0].verts;
	for (int Shift = 0; Shift < 3; ++Shift)
	{
		if (!CheckSphere(SphereCenter, ClosestEdge) ||
			!CheckSphere(Fvector(-0.03f, 0.1f, -0.04f), Fvector(0.f, 0.f, 0.f)))
		{
			Msg("! [selftest] physics_flat_contacts: sphere edge/vertex order %d", Shift);
			return false;
		}
		std::rotate(Order, Order + 1, Order + 3);
	}
	if (!CheckSphere(Fvector(0.5f, 0.1f, 0.05f), Fvector(0.5f, 0.f, 0.05f)) ||
		!CheckSphere(SphereCenter, ClosestEdge, fl_engaged_s0) ||
		SingleFace(SphereTri(*this), Sphere.get(), SphereCenter, fl_engaged_s2) != 0 ||
		SingleFace(SphereTri(*this), Sphere.get(), Fvector(0.5f, 0.1f, -0.2f)) != 0)
	{
		Msg("! [selftest] physics_flat_contacts: sphere feature filtering");
		return false;
	}

	// A 20 cm cube rests on the last 2 cm of a platform. Then replace the
	// platform with a narrow strip under the cube, missing every original corner.
	dGeomBoxSetLengths(Box.get(), 0.2f, 0.2f, 0.2f);
	Model.verts[0].set(0.f, 0.f, -1.f);
	Model.verts[1].set(0.f, 0.f, 1.f);
	const auto CheckBox = [&](float CenterX, float Extent, float MinSpan)
	{
		Model.verts[2].set(Extent, 0.f, 0.f);
		const int Count = SingleFace(BoxTri(*this), Box.get(), Fvector(CenterX, 0.095f, 0.f));
		if (Count != 4)
		{
			return false;
		}
		float MinX = 1.f;
		float MaxX = -1.f;
		for (int Index = 0; Index < Count; ++Index)
		{
			const auto& Point = Contacts[Index].geom;
			const Fvector& P = cast_fv(Point.pos);
			if (!(Point.normal[1] < -0.99999f && std::abs(Point.depth - Depth) < 1.e-5f &&
				std::abs(P.y + Depth) < 1.e-5f && std::abs(P.z) <= 0.10001f && std::abs(P.x - CenterX) <= 0.10001f &&
				P.x >= -1.e-5f && P.x <= Extent * (1.f - std::abs(P.z)) + 1.e-5f))
			{
				return false;
			}
			MinX = std::min(MinX, P.x);
			MaxX = std::max(MaxX, P.x);
			for (int Previous = 0; Previous < Index; ++Previous)
			{
				if (P.distance_to_sqr(cast_fv(Contacts[Previous].geom.pos)) < 1.e-10f)
				{
					return false;
				}
			}
		}
		return MaxX - MinX >= MinSpan;
	};
	if (!CheckBox(-0.08f, 1.f, 0.01999f) || !CheckBox(0.0125f, 0.025f, 0.022f) ||
		SingleFace(BoxTri(*this), Box.get(), Fvector(-0.12f, 0.095f, 0.f)) != 0)
	{
		Msg("! [selftest] physics_flat_contacts: box overhang or narrow support");
		return false;
	}

	// Overlapping triangles should contribute the four support points only once.
	// Repeat the query with a material boundary: both batches must survive.
	dGeomSetPosition(Box.get(), -0.08f, 0.095f, 0.f);
	Model.verts[2].set(1.f, 0.f, 0.f);
	Model.tris[1] = Model.tris[0];
	Faces.resize(2);
	Faces[1] = Faces[0];
	Faces[1].tris_id = 1;
	if (Gather(BoxTri(*this), Box.get(), 0.25f) != 4)
	{
		return false;
	}
	if (Shoulder != Material)
	{
		Model.tris[1].material = u16(Shoulder);
		if (Gather(BoxTri(*this), Box.get(), 0.25f) != 8 || Contacts[4].surface.mode != int(Shoulder))
		{
			return false;
		}
		Model.tris[1].material = u16(Material);
	}
	Faces.pop_back();

	// Tilt about X. Each clipped point must retain its own penetration depth.
	const float Sine = std::sin(0.02f);
	const float Cosine = std::cos(0.02f);
	const dMatrix3 Tilt = { 1, 0, 0, 0, 0, Cosine, -Sine, 0, 0, Sine, Cosine, 0 };
	dGeomSetRotation(Box.get(), Tilt);
	Model.verts[2].set(1.f, 0.f, 0.f);
	const int TiltCount = SingleFace(BoxTri(*this), Box.get(), Fvector(-0.08f, 0.095f, 0.f));
	bool Shallow = false;
	bool Deep = false;
	for (int Index = 0; Index < TiltCount; ++Index)
	{
		const auto& Point = Contacts[Index].geom;
		if (!(Point.pos[0] >= -1.e-5f && Point.pos[0] <= 0.02001f && std::abs(Point.depth + Point.pos[1]) < 1.e-5f))
		{
			return false;
		}
		Shallow |= Point.depth < 0.004f;
		Deep |= Point.depth > 0.006f;
	}
	if (!Shallow || !Deep)
	{
		return false;
	}

	// ai_test triangles 53544 and 55592 under box_wood_01 in the ridge scene.
	// Use the original world coordinates to exercise precision far from zero.
	Model.verts[0].set(758.673279f, -10.317377f, 547.651794f);
	Model.verts[1].set(757.149292f, -10.317377f, 549.175781f);
	Model.verts[2].set(766.293457f, -10.317377f, 553.747925f);
	Model.verts[3].set(758.666748f, -10.4f, 547.533325f);
	Model.tris[1].verts[1] = 2;
	Model.tris[1].verts[2] = 3;
	Faces.resize(2);
	Faces[1] = Faces[0];
	Faces[1].tris_id = 1;
	constexpr float HalfHeight = 0.3974f;
	dGeomBoxSetLengths(Box.get(), 0.8488f, 2.f * HalfHeight, 0.8704f);
	const Fvector Pivot(764.275574f, -10.317377f, 552.133606f);
	Fvector Along = Model.verts[2] - Model.verts[0];
	Along.normalize();
	const Fvector AcrossEdge(Along.z, 0.f, -Along.x);
	for (int Pass = 0; Pass < 2; ++Pass)
	{
		for (float Slope : { -0.005f, -0.001f, 0.f, 0.001f, 0.005f })
		{
			Fvector Up = Fvector(0.f, 1.f, 0.f) + AcrossEdge * 0.06f + Along * Slope;
			Up.normalize();
			Fvector Right(Up.y, -Up.x, 0.f);
			Right.normalize();
			Fvector Forward;
			Forward.crossproduct(Right, Up);
			const dMatrix3 Rotation = { Right.x, Up.x, Forward.x, 0, Right.y, Up.y, Forward.y, 0, Right.z, Up.z, Forward.z, 0 };
			dGeomSetRotation(Box.get(), Rotation);
			const Fvector Center = Pivot + Up * (HalfHeight - 0.002f);
			dGeomSetPosition(Box.get(), Center.x, Center.y, Center.z);
			const int Count = Gather(BoxTri(*this), Box.get(), 0.55f);
			const bool Both = std::abs(Slope) < 0.004f;
			if (Count != (Both ? 2 : 1))
			{
				Msg("! [selftest] physics_flat_contacts: ridge order %d slope %f count %d", Pass, Slope, Count);
				return false;
			}
			bool LeftEnd = false;
			bool RightEnd = false;
			for (int Index = 0; Index < Count; ++Index)
			{
				const auto& Point = Contacts[Index].geom;
				const Fvector Offset = cast_fv(Point.pos) - Pivot;
				const float Distance = Along.dotproduct(Offset);
				const float ExpectedDepth = HalfHeight + Up.dotproduct(cast_fv(Point.pos) - Center);
				if (!(std::abs(std::abs(Distance) - 0.544f) < 0.001f &&
					std::abs(AcrossEdge.dotproduct(Offset)) < 0.0001f && std::abs(Offset.y) < 0.0001f &&
					Up.dotproduct(cast_fv(Point.normal)) < -0.99999f && Point.depth > 0.f &&
					std::abs(Point.depth - ExpectedDepth) < 0.0001f))
				{
					return false;
				}
				LeftEnd |= Distance < 0.f;
				RightEnd |= Distance > 0.f;
			}
			if (LeftEnd != (Both || Slope < 0.f) || RightEnd != (Both || Slope > 0.f))
			{
				return false;
			}
		}
		std::swap(Faces[0], Faces[1]);
	}
	// Replay the bumper contact shared by multiple triangles. A duplicate at
	// the head of a batch must not displace the next distinct support.
	BoxSupports.clear();
	B = Faces.begin();
	constexpr float Tolerance = 0.0005f;
	const auto Submit = [&](size_t Face, int Start, u32 Count)
	{
		return FilterBoxContacts(Face, &Contacts[Start].geom, sizeof(dContact), Count, Tolerance);
	};
	for (auto& Contact : Contacts)
	{
		cast_fv(Contact.geom.pos).set(440.654f, 3.368f, 413.938f);
		cast_fv(Contact.geom.normal).set(-0.067f, 0.998f, -0.002f);
		Contact.geom.depth = 0.0091f;
	}
	Contacts[2].geom.pos[0] += 0.01f;
	Contacts[3].geom.depth += 0.002f;
	cast_fv(Contacts[4].geom.normal).set(1.f, 0.f, 0.f);
	if (Submit(0, 0, 1) != 1 || Submit(1, 1, 2) != 1 || Contacts[1].geom.pos[0] != Contacts[2].geom.pos[0] ||
		Submit(0, 3, 1) != 1 || Submit(1, 4, 1) != 1 || Submit(1, 5, 1) != 0)
	{
		return false;
	}
	BoxSupports.clear();
	// Step 16547: two triangle normals, one edge constraint. Reuse the
	// distinct position, depth and reaction cases above in the same query.
	const auto KeepEdge = [&](size_t Face, int Index)
	{
		return KeepCylinderEdge(Face, &Contacts[Index].geom, Width * 0.5f);
	};
	ResetContactQuery();
	if (!KeepEdge(0, 0) || KeepEdge(1, 5) || !KeepEdge(1, 1) || !KeepEdge(1, 3) || !KeepEdge(1, 4))
	{
		return false;
	}
	if (Shoulder != Material)
	{
		ResetContactQuery();
		Model.tris[1].material = u16(Shoulder);
		if (!KeepEdge(1, 5) || !KeepEdge(0, 0))
		{
			return false;
		}
		Model.tris[1].material = u16(Material);
	}
	ResetContactQuery();
	Faces[1].InvXFORM.c.x += 1.f;
	if (Submit(0, 0, 1) != 1 || Submit(1, 5, 1) != 1 || !KeepEdge(0, 0) || !KeepEdge(1, 5))
	{
		return false;
	}
	ResetContactQuery();
	return true;
}
#endif
