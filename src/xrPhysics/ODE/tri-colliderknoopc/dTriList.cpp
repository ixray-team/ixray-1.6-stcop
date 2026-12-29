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
#include "../../../xrCore/Collision/cl_intersect.h"
#include "../PHIsland.h"
#include <limits>

namespace
{
	using TestGeometry = std::unique_ptr<dxGeom, decltype(&dGeomDestroy)>;

	void MakeTestWall(CDB::MODEL& Wall, TriabgleCDBData& Face, u16 Material)
	{
		Wall.verts.resize(3);
		Wall.verts[0].set(0.f, -1.f, 0.f);
		Wall.verts[1].set(0.f, 1.f, 0.f);
		Wall.verts[2].set(0.f, 0.f, 1.f);
		Wall.tris.resize(1);
		const u32 Indices[] = {0, 1, 2};
		std::copy_n(Indices, 3, Wall.tris[0].verts);
		Wall.tris[0].material = Material;
		Face.model = &Wall;
		Face.tris_id = 0;
	}

	bool TestBoxTrajectory(u16 Material)
	{
		// Jupiter, step 6680. Reconstruct the bumper relative to its centre.
		// The body has no vehicle flag or game object.
		dxGeomUserData Data{};
		std::unique_ptr<dxBody, decltype(&dBodyDestroy)> Body(dBodyCreate(nullptr), dBodyDestroy);
		TestGeometry Shape(dCreateBox(nullptr, 0.12f, 0.46f, 1.88f), dGeomDestroy);
		if (PenetrationRecovery::DynamicBox(Shape.get(), Data))
		{
			return false;
		}
		dGeomSetBody(Shape.get(), Body.get());
		Data.element_position = u16(-1);
		if (PenetrationRecovery::DynamicBox(Shape.get(), Data))
		{
			return false;
		}
		Data.element_position = 0;
		dBodySetNoUpdatePosMode(Body.get(), 1);
		if (PenetrationRecovery::DynamicBox(Shape.get(), Data))
		{
			return false;
		}
		dBodySetNoUpdatePosMode(Body.get(), 0);
		if (!PenetrationRecovery::DynamicBox(Shape.get(), Data) || PenetrationRecovery::DynamicCylinder(Shape.get(), Data))
		{
			return false;
		}
		const dMatrix3 Rotation = {-0.701216f, 0.712251f, 0.031530f, 0.f,
			-0.100654f, -0.055118f, -0.993394f, 0.f, -0.705808f, -0.699757f, 0.110341f, 0.f};
		dGeomSetRotation(Shape.get(), Rotation);
		auto Box = PenetrationRecovery::ReadBox(Shape.get(), {0.f, 0.f, 0.f});
		const Fvector Bounds = {0.237f, 0.954f, 0.309f};
		cast_fv(Data.last_pos).set(0.087121f, -0.05129f, -0.32342f);
		const Fvector Entry[] = {{-0.008521f, -0.741056f, -0.185511f}, {-0.210242f, 0.378354f, -0.180994f}, {0.081292f, -0.716453f, -0.127192f}};
		CDB::MODEL Model;
		// Triangle 1974350 overlaps only the AABB. Triangle 1974300
		// touches a corner but does not cover the centre or cross its path.
		Model.verts = {{-0.102592f, -0.764777f, -0.124720f}, Entry[1], Entry[0],
			{0.203317f, -0.740392f, 0.048529f}, {0.346139f, 0.306981f, 0.222784f}, {0.110604f, -0.712167f, 0.003363f},
			Entry[0], Entry[1], Entry[2]};
		Model.tris.resize(3);
		for (u32 Index = 0; Index < 3; ++Index)
		{
			auto& Face = Data.cashed_tries.emplace_back();
			Face.model = &Model;
			Face.tris_id = Index;
			Model.tris[Index].material = Material;
			for (u32 Corner = 0; Corner < 3; ++Corner)
			{
				Model.tris[Index].verts[Corner] = Index * 3 + Corner;
			}
		}
		Triangle Saved;
		CalculateTri(Data.cashed_tries.back(), cast_fp(Box.Center), Saved);
		u32 Blocker = u32(-1);
		const auto Clear = [&](Fvector* Wall)
		{
			const auto Segment = [&](const Fvector& Start, const Fvector& Direction, float Range, u32& Hit)
			{
				float U, V, Distance;
				if (Wall && CDB::TestRayTri(Start, Direction, Wall, U, V, Distance, false) && Distance >= 0.f && Distance <= Range)
				{
					Hit = 3;
					return false;
				}
				return true;
			};
			return PenetrationRecovery::ClearBoxTrajectory(Data, Box, Bounds, Saved, Entry, Blocker, Segment);
		};
		if (!PenetrationRecovery::HasBlockingFace(Data, cast_fp(Box.Center), Bounds, &Blocker) || Blocker != 0 || !Clear(nullptr))
		{
			return false;
		}
		// A solid wall outside the local cache must block from either side.
		Fvector Wall[] = {{-1.f, -1.f, -0.15f}, {1.f, -1.f, -0.15f}, {0.f, 1.f, -0.15f}};
		if (Clear(Wall) || Blocker != 3)
		{
			return false;
		}
		std::swap(Wall[0], Wall[1]);
		if (Clear(Wall) || Blocker != 3)
		{
			return false;
		}
		Box.Half.x = 0.2f;
		if (Clear(nullptr) || Blocker != 2)
		{
			return false;
		}
		Box.Half.x = 0.06f;
		// A back-facing wall covering the centre is still a local blocker.
		Model.verts[0].set(0.08f, -1.f, -1.f);
		Model.verts[1].set(0.08f, 1.f, -1.f);
		Model.verts[2].set(0.08f, 0.f, 1.f);
		if (Clear(nullptr) || Blocker != 0)
		{
			return false;
		}
		Model.verts[0].set(-1.f, 0.1f, -1.f);
		Model.verts[1].set(0.f, 0.1f, 1.f);
		Model.verts[2].set(1.f, 0.1f, -1.f);
		return !Clear(nullptr) && Blocker == 0;
	}
}

bool dcTriListCollider::TestBoxTransfer(u16 Material)
{
	// Jupiter, GAZ-24, step 12291. The entry and exit faces of the trunk
	// share one vertex. Use an ordinary dynamic box without a vehicle owner.
	std::unique_ptr<dxBody, decltype(&dBodyDestroy)> Body(dBodyCreate(nullptr), dBodyDestroy);
	TestGeometry Shape(dCreateBox(nullptr, 1.82f, 0.32f, 0.50f), dGeomDestroy);
	dGeomSetBody(Shape.get(), Body.get());
	const dMatrix3 Rotation = {0.010666f, -0.713646f, -0.700425f, 0.f,
		0.999924f, 0.011914f, 0.003088f, 0.f, 0.006141f, -0.700405f, 0.713719f, 0.f};
	dGeomSetRotation(Shape.get(), Rotation);
	const Fvector Last{-0.432662f, 0.004122f, -0.430045f};
	dxGeomUserData Data{};
	Data.element_position = 0;
	Data.pushing_neg = true;
	Data.RecoveryStep = 100;
	cast_fv(Data.last_pos) = Last;
	CDB::MODEL Model;
	Model.verts = {{-0.198562f, 1.923117f, -0.332648f}, {-0.288131f, -1.890657f, -0.168402f},
		{-0.278213f, 1.954516f, -0.121726f}, {-0.011672f, -1.838499f, 0.221124f},
		{-0.170425f, 1.911269f, 0.075342f}, {-0.278213f, 1.954516f, -0.121726f}};
	const u32 Indices[][3] = {{0, 1, 2}, {3, 2, 1}, {2, 3, 4}}; // 1655951, 1655950, 1655949
	Model.tris.resize(3);
	for (size_t Index = 0; Index < 3; ++Index)
	{
		std::copy_n(Indices[Index], 3, Model.tris[Index].verts);
		Model.tris[Index].material = Material;
		auto& Face = Data.cashed_tries.emplace_back();
		Face.model = &Model;
		Face.tris_id = Index;
	}
	Data.neg_tri = Data.cashed_tries.front();
	Triangle Saved;
	CalculateTri(Data.neg_tri, dGeomGetPosition(Shape.get()), Saved);
	size_t Blocked = size_t(-1);
	const auto CrossOnly = [&](const Fvector& Start, const Fvector& Direction, float Range, size_t Expected)
	{
		int Count = 0;
		for (const auto& Face : Data.cashed_tries)
		{
			Fvector Vertices[3];
			Face.GetVerts(Vertices);
			float U, V, Distance;
			if (CDB::TestRayTri(Start, Direction, Vertices, U, V, Distance, false) && Distance >= 0.f && Distance <= Range)
			{
				if (Face.tris_id != Expected || Expected == Blocked)
				{
					return false;
				}
				++Count;
			}
		}
		return Count == 1;
	};
	const auto Transfer = [&]()
	{
		return TransferBoxSupport(Shape.get(), Data, Saved, CrossOnly);
	};
	Data.RecoveryStall = 1.49f;
	if (Transfer())
	{
		return false;
	}
	Data.RecoveryStall = 1.5f;
	Data.pushing_b_neg = true;
	if (Transfer())
	{
		return false;
	}
	Data.pushing_b_neg = false;
	dBodySetLinearVel(Body.get(), 0.f, 0.1f, 0.f);
	if (Transfer())
	{
		return false;
	}
	dBodySetLinearVel(Body.get(), 0.f, 0.f, 0.f);
	dBodySetAngularVel(Body.get(), 0.2f, 0.f, 0.f);
	if (Transfer())
	{
		return false;
	}
	dBodySetAngularVel(Body.get(), 0.f, 0.f, 0.f);
	// The larger box still touches the original face.
	dGeomBoxSetLengths(Shape.get(), 1.82f, 0.8f, 0.50f);
	if (Transfer())
	{
		return false;
	}
	dGeomBoxSetLengths(Shape.get(), 1.82f, 0.32f, 0.50f);
	// A coincident vertex with a different index or a different instance is not a neighbour.
	Model.tris[2].verts[0] = 5;
	if (Transfer())
	{
		return false;
	}
	Model.tris[2].verts[0] = 2;
	Data.cashed_tries[2].InvXFORM.c.y = 0.001f;
	if (Transfer())
	{
		return false;
	}
	Data.cashed_tries[2].InvXFORM.c.y = 0.f;
	// The old position is still in front of the entry, but behind the proposed exit.
	cast_fv(Data.last_pos).mul(Last, 0.8f);
	if (Transfer())
	{
		return false;
	}
	cast_fv(Data.last_pos) = Last;
	Blocked = 0;
	if (Transfer())
	{
		return false;
	}
	Blocked = 2;
	if (Transfer())
	{
		return false;
	}
	Blocked = size_t(-1);
	std::swap(Data.cashed_tries.front(), Data.cashed_tries.back());
	return Saved.T.tris_id == 0 && Data.neg_tri.tris_id == 0 && Transfer() && Saved.T.tris_id == 2 &&
		Data.neg_tri.tris_id == 2 && Data.pushing_neg && Saved.dist < 0.f && Data.RecoveryStep == 0 &&
		Data.RecoveryStall == 0.f && cast_fv(Data.last_pos).similar(Last);
}

XRPHYSICS_API bool ValidateContactHistoryForTest()
{
	using namespace ContactValidity;
	dxGeomUserData Data{};
	TestGeometry Shape(dCreateBox(nullptr, 1.f, 1.f, 1.f), dGeomDestroy);
	dGeomSetData(Shape.get(), &Data);
	CDB::MODEL Wall;
	Triangle Face;
	MakeTestWall(Wall, Face.T, 0);
	dVector3 Center = {0.f, 1.f, 0.f};
	dVector3 Last = {-dInfinity, -dInfinity, -dInfinity};
	dContact Result{};
	if (History(Last) || !LostPlane(true, false) || LostPlane(true, true) || LostPlane(false, false) ||
		SetBackTrajectoryCnt(Center, Last, Face, Shape.get(), nullptr, &Result.geom) != 0)
	{
		return false;
	}
	cast_fv(Last).set(0.f, 2.f, 0.f);
	if (!History(Last) || SetBackTrajectoryCnt(Center, Last, Face, Shape.get(), nullptr, &Result.geom) != 1 ||
		!Contact(Result.geom) || Result.geom.depth != 1.f || Result.geom.normal[1] != -1.f)
	{
		return false;
	}
	Last[1] = std::numeric_limits<float>::quiet_NaN();
	if (History(Last) || SetBackTrajectoryCnt(Center, Last, Face, Shape.get(), nullptr, &Result.geom))
	{
		return false;
	}
	Result.geom.depth = std::numeric_limits<float>::infinity();
	if (Contact(Result.geom))
	{
		return false;
	}
	Result.geom.depth = 0.f;
	Result.geom.normal[2] = Last[1];
	if (Contact(Result.geom))
	{
		return false;
	}
	Result.geom.normal[2] = 0.f;
	Result.geom.pos[0] = Last[1];
	return !Contact(Result.geom);
}

XRPHYSICS_API bool ValidateRecoveryEnergyForTest()
{
	CDB::MODEL Wall;
	TriabgleCDBData Face;
	MakeTestWall(Wall, Face, 0);
	TestGeometry Mesh(dCreateTriList(nullptr, nullptr, nullptr), dGeomDestroy);
	const auto Run = [&](int Hz, bool Quick, bool Edge, float HistoryZ)
	{
		// dWorldCreate resets the level's shared solver settings in this fork.
		dxWorld World{};
		dxGeomUserData Data{};
		std::unique_ptr<dxBody, decltype(&dBodyDestroy)> Body(dBodyCreate(&World), dBodyDestroy);
		TestGeometry Tire(dCreateCylinder(nullptr, 0.33783f, 0.237456f), dGeomDestroy);
		dGeomSetData(Tire.get(), &Data);
		dGeomSetBody(Tire.get(), Body.get());
		dBodySetGravityMode(Body.get(), 0);
		const Fvector Start(-0.08f, 0.f, Edge ? -0.2f : -0.5f);
		const Fvector Last(Edge ? 0.1f : 0.6f, 0.f, HistoryZ);
		dBodySetPosition(Body.get(), Start.x, Start.y, Start.z);
		constexpr float Tangent = 0.3f;
		dBodySetLinearVel(Body.get(), 0.f, Tangent, 0.f);

		// For a single frictionless row through the centre of a unit mass
		// the first impulse is known. A separating body needs no second one.
		constexpr float ERP = 0.23077f;
		constexpr float CFM = 1.e-6f;
		const float Step = 1.f / Hz;
		const Fvector Offset = Edge ? Fvector(-Start.x, 0.f, 0.f) : Last - Start;
		const float Depth = Offset.magnitude();
		const float Bias = ERP * std::max(0.f, Depth - World.contactp.min_depth) / Step;
		const float Speed = std::min(Bias, World.contactp.max_vel) / (1.f + CFM / Step);
		const Fvector Expected = Offset * (Speed / Depth) + Fvector(0.f, Tangent, 0.f);
		const float Tolerance = 0.001f * std::max(1.f, Speed);
		for (int Frame = 0; Frame < Hz / 4; ++Frame)
		{
			const auto* Center = dBodyGetPosition(Body.get());
			std::unique_ptr<dxJoint, decltype(&dJointDestroy)> Joint(nullptr, dJointDestroy);
			if (Center[0] < 0.f)
			{
				Triangle Saved;
				CalculateTri(Face, Center, Saved);
				dContact Contact{};
				SetBackTrajectoryCnt(Center, cast_fp(Last), Saved, Tire.get(), Mesh.get(), &Contact.geom, true);
				Contact.surface.mode = dContactSoftERP | dContactSoftCFM;
				Contact.surface.soft_erp = ERP;
				Contact.surface.soft_cfm = CFM;
				Joint.reset(dJointCreateContact(&World, nullptr, &Contact));
				dJointAttach(Joint.get(), nullptr, Body.get());
			}
			if (Quick)
			{
				dWorldQuickStep(&World, Step);
			}
			else
			{
				dWorldStep(&World, Step);
			}
			const auto& Velocity = cast_fv(dBodyGetLinearVel(Body.get()));
			const auto& Angular = cast_fv(dBodyGetAngularVel(Body.get()));
			if (!(Velocity.distance_to_sqr(Expected) <= Tolerance * Tolerance && Angular.square_magnitude() < 1.e-8f))
			{
				Msg("! [selftest] physics_recovery_energy: %d Hz quick=%d edge=%d last_z=%f step=%d velocity=(%f %f %f) expected=(%f %f %f)",
					Hz, int(Quick), int(Edge), HistoryZ, Frame, Velocity.x, Velocity.y, Velocity.z, Expected.x, Expected.y, Expected.z);
				return false;
			}
		}
		return dBodyGetPosition(Body.get())[0] > 0.f;
	};
	for (int Hz : {50, 100, 150})
	{
		for (bool Quick : {false, true})
		{
			// A touching edge must ignore tangential history. A clear edge
			// must still use the full diagonal return of about 1.11 metres.
			if (!Run(Hz, Quick, true, 0.25f) || !Run(Hz, Quick, true, 7.25f) || !Run(Hz, Quick, false, -1.38f))
			{
				return false;
			}
		}
	}
	return true;
}

XRPHYSICS_API bool ValidateFlatContactsForTest()
{
	TestGeometry Mesh(dCreateTriList(nullptr, nullptr, nullptr), dGeomDestroy);
	return GetData(Mesh.get())->TestFlatContacts();
}

bool dcTriListCollider::TestFlatContacts()
{
	// Jupiter, GAZ-24, triangle 413166. Positions relative to the frozen
	// return target at steps 3325, 3330 and 3335 of the 50 Hz trace.
	{
		CDB::TRI Face{}, Reverse{};
		Face.verts[0] = 1;
		Face.verts[1] = 2;
		Face.verts[2] = 3;
		Reverse.verts[0] = 3;
		Reverse.verts[1] = 2;
		Reverse.verts[2] = 1;
		if (!PenetrationRecovery::ReverseWinding(Face, Reverse) || PenetrationRecovery::ReverseWinding(Face, Face))
		{
			return false;
		}
		CDB::MODEL Panel;
		Panel.tris.resize(3);
		Panel.tris[0] = Face;
		Panel.tris[1] = Reverse;
		Panel.tris[2] = Face;
		TriabgleCDBData Saved;
		Saved.model = &Panel;
		Saved.tris_id = 0;
		PenetrationRecovery::Crossing Hits[2]{};
		const auto Paired = [&](size_t First, size_t Second)
		{
			Hits[0].Id = First;
			Hits[1].Id = Second;
			return PenetrationRecovery::PairedSheet(Saved, Hits);
		};
		if (!Paired(0, 1) || !Paired(1, 0) || Paired(0, 0) || Paired(0, 2) || Paired(1, 2) || Paired(0, 3))
		{
			Msg("! [selftest] physics_flat_contacts: ambiguous double-sided sheet");
			return false;
		}
		Panel.tris[1].material = Panel.tris[0].material ^ 1;
		if (Paired(0, 1))
		{
			return false;
		}
		Reverse.verts[0] = 4;
		if (PenetrationRecovery::ReverseWinding(Face, Reverse))
		{
			return false;
		}
		const Fvector Fence[] = {{-2.70535f, -0.56920f, 4.69942f}, {0.13556f, 1.49296f, -0.28427f}, {0.19550f, -0.55588f, -0.31870f}};
		const Fvector Soil[] = {{12.85300f, -0.70642f, -11.67579f}, {2.92731f, -0.71881f, -8.69897f}, {-3.50226f, -0.82941f, 4.74578f}};
		const Fvector Post[] = {{0.18417f, 1.61610f, -0.29602f}, {0.15781f, -0.99491f, -0.45729f}, {0.08136f, 1.61508f, -0.41325f}};
		Fvector Axis;
		Axis.mknormal(Fence[0], Fence[1], Fence[2]);
		const auto Corridor = [&](const Fvector& Position)
		{
			return PenetrationRecovery::ReturnBounds(Position, Axis, Axis.dotproduct(Position - Fence[0]), 0.36179f);
		};
		const auto Clear = Corridor({1.78251f, 0.09734f, -1.05364f});
		if (Clear.Overlaps(Fence) || Clear.Overlaps(Soil) || Clear.Overlaps(Post) ||
			!Corridor({1.73351f, -0.54766f, -1.31664f}).Overlaps(Soil) ||
			!Corridor({1.83351f, 0.47634f, -0.77564f}).Overlaps(Post))
		{
			Msg("! [selftest] physics_flat_contacts: fence clearance, ground or post");
			return false;
		}
		const Fvector Wall[] = {{0.f, -5.f, -5.f}, {0.f, 5.f, -5.f}, {0.f, 0.f, 5.f}};
		const PenetrationRecovery::ReturnBounds BehindWall({2.f, 0.f, 0.f}, {-1.f, 0.f, 0.f}, -2.f, 0.36f);
		if (!BehindWall.Overlaps(Wall))
		{
			Msg("! [selftest] physics_flat_contacts: cannot release across a continuous wall");
			return false;
		}
	}
	// A stale return behind a narrow solid, a wall, an open sheet and a
	// second obstacle. Deliberately provide the direct hits in reverse order.
	{
		const Fvector Last = {0.f, 0.f, 0.f};
		const Fvector Position = {9.f, 0.f, 0.f};
		const Fvector Normal = {-1.f, 0.f, 0.f};
		const Fvector Opposite = {1.f, 0.f, 0.f};
		// The same short chord clears the end cap but intersects the tread
		// after a quarter turn. The distant-return rule must reject both.
		const Fvector NearPosition = {0.7f, 0.f, 0.f};
		const Fvector Up = {0.f, 1.f, 0.f};
		PenetrationRecovery::CylinderProbe Wheel{Opposite, 0.34f, 0.12f};
		const auto ShortChord = [&](const Fvector& Start, const Fvector& Direction, float, PenetrationRecovery::Crossing* Hits, int Expected)
		{
			if (Expected == 2)
			{
				Hits[0] = {0.1f - Start.x, Normal, 7};
				Hits[1] = {0.45f - Start.x, Opposite, 8};
			}
			else
			{
				Hits[0] = {0.2f, Direction, 9};
			}
			return true;
		};
		const Fvector Wall[] = {{0.45f, -1.f, -1.f}, {0.45f, 1.f, -1.f}, {0.45f, 0.f, 1.f}};
		// The centre still projects inside the entry triangle. A long seat
		// clears the trunk sideways but intersects it after a quarter turn.
		BoxTriangle::Box Seat{NearPosition, {Opposite, Up, {0.f, 0.f, 1.f}}, {0.2f, 0.35f, 0.3f}};
		const auto SeatExit = [&]()
		{
			bool Release = false;
			PenetrationRecovery::CheckExit(ShortChord, Fvector{0.1f, 0.f, 0.f}, NearPosition, Normal, 7, 0.503f, Release, nullptr, &Seat);
			return Release;
		};
		if (!SeatExit() || BoxTriangle::Measure(Seat, Wall, Opposite).Gap <= 0.002f)
		{
			return false;
		}
		std::swap(Seat.Half.x, Seat.Half.z);
		if (SeatExit() || BoxTriangle::Measure(Seat, Wall, Opposite).Gap >= 0.f)
		{
			return false;
		}
		const auto ShortExit = [&](PenetrationRecovery::CylinderProbe* Probe)
		{
			bool Release = false;
			PenetrationRecovery::CheckExit(ShortChord, Last, NearPosition, Normal, 7, 0.361f, Release, Probe);
			return Release;
		};
		if (PenetrationRecovery::NearReturn(0.7f, 0.361f, 1.f) || !PenetrationRecovery::NearReturn(0.7f, 0.361f, 2.f) ||
			PenetrationRecovery::NearReturn(0.35f, 0.361f, 2.f) || ShortExit(nullptr) || !ShortExit(&Wheel) || !Wheel.Separated(NearPosition, Wall, Normal))
		{
			Msg("! [selftest] physics_flat_contacts: near cylinder return, clearance or delay");
			return false;
		}
		Wheel.Axis = Up;
		if (ShortExit(&Wheel) || Wheel.Separated(NearPosition, Wall, Normal))
		{
			Msg("! [selftest] physics_flat_contacts: overlapping cylinder tread released");
			return false;
		}
		const auto TestExit = [&](int DirectHits, float FarRange, int Sides, size_t Saved, float Radius)
		{
			const auto Cast = [&](const Fvector& Start, const Fvector& Direction, float Range, PenetrationRecovery::Crossing* Hits, int Expected)
			{
				if (Expected == 2)
				{
					Hits[0] = {FarRange, Opposite, 8};
					Hits[1] = {1.f - Start.x, Normal, 7};
					return DirectHits == 2 && Direction.x > 0.99f && Range > FarRange;
				}
				Hits[0] = {0.25f, Direction, 9};
				return Start.x > 1.f && Start.x < 1.6f && std::abs(Direction.z) > 0.99f &&
					(Sides == 2 || (Sides == 1 && Direction.z > 0.f));
			};
			bool Release = false;
			PenetrationRecovery::CheckExit(Cast, Last, Position, Normal, Saved, Radius, Release);
			return Release;
		};
		if (!TestExit(2, 1.53f, 2, 7, 0.35f) || TestExit(2, 1.53f, 0, 7, 0.35f) || TestExit(2, 1.53f, 1, 7, 0.35f) ||
			TestExit(1, 1.53f, 2, 7, 0.35f) || TestExit(3, 1.53f, 2, 7, 0.35f) || TestExit(2, 1.53f, 2, 6, 0.35f) ||
			TestExit(2, 1.04f, 2, 7, 0.35f) || TestExit(2, 1.53f, 2, 7, 4.f))
		{
			Msg("! [selftest] physics_flat_contacts: stale trajectory exit or wall protection");
			return false;
		}
	}
	if (!TestBoxRim())
	{
		Msg("! [selftest] physics_flat_contacts: rim tilt or normal threshold");
		return false;
	}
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
	if (!TestBoxTrajectory(u16(Material)))
	{
		Msg("! [selftest] physics_flat_contacts: dynamic box trajectory, wall or terrain");
		return false;
	}
	if (!TestBoxTransfer(u16(Material)))
	{
		Msg("! [selftest] physics_flat_contacts: stalled box support transfer");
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
	dContact Contacts[12] = {}; // Up to four contacts per box face candidate.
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
		return dGeomGetClass(Shape) == dSphereClass ? FinishSphereFeatures(Shape, Geometry, &Contacts[0].geom, sizeof(dContact), Count, 8) :
			FinishCylinderFeatures(Shape, Geometry, &Contacts[0].geom, sizeof(dContact), Count, 8);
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
	// Jupiter, step 10993. A long return must use the full centre distance
	// with a unit normal. Wheel ERP is applied later by the contact solver.
	{
		const dVector3 Center = {442.964f, 8.728f, 14.294f, 0.f};
		const dVector3 Last = {443.815521f, 8.607259f, 13.590351f, 0.f};
		Triangle Saved;
		CalculateTri(Faces.front(), Center, Saved);
		dContact Return{};
		SetBackTrajectoryCnt(Center, Last, Saved, Wheel.get(), Geometry, &Return.geom);
		const Fvector Offset = cast_fv(Center) - cast_fv(Last);
		const auto& Normal = cast_fv(Return.geom.normal);
		if (!((Normal * Return.geom.depth).similar(Offset, 1.e-5f) && std::abs(Normal.square_magnitude() - 1.f) < 1.e-5f))
		{
			Msg("! [selftest] physics_flat_contacts: truncated return distance");
			return false;
		}
	}
	const dMatrix3 Across = { 0, 1, 0, 0, 1, 0, 0, 0, 0, 0, -1, 0 };
	const dMatrix3 Sideways = { 1, 0, 0, 0, 0, 0, -1, 0, 0, 1, 0, 0 };
	// Wall facing +X. The centre projects outside the edge at Z = 0.
	{
		CDB::MODEL Wall;
		TriabgleCDBData Face;
		MakeTestWall(Wall, Face, u16(Material));
		// A free cylinder with no holder, wheel joint or motion-ray registration.
		dxGeomUserData Element{};
		Element.element_position = 0;
		std::unique_ptr<dxBody, decltype(&dBodyDestroy)> Body(dBodyCreate(nullptr), dBodyDestroy);
		TestGeometry Tire(dCreateCylinder(nullptr, Radius, Width), dGeomDestroy);
		dGeomSetData(Tire.get(), &Element);
		if (PenetrationRecovery::DynamicCylinder(Tire.get(), Element))
		{
			return false;
		}
		dGeomSetBody(Tire.get(), Body.get());
		Element.element_position = u16(-1);
		if (PenetrationRecovery::DynamicCylinder(Tire.get(), Element))
		{
			return false;
		}
		Element.element_position = 0;
		dBodySetNoUpdatePosMode(Body.get(), 1);
		if (PenetrationRecovery::DynamicCylinder(Tire.get(), Element))
		{
			return false;
		}
		dBodySetNoUpdatePosMode(Body.get(), 0);
		const auto CheckReturn = [&](float Y, float Z, float LastX, bool Enabled, bool ExpectFace)
		{
			const dVector3 Center = {-0.08f, Y, Z, 0.f};
			const dVector3 Last = {LastX, 0.f, 0.25f, 0.f};
			dGeomSetPosition(Tire.get(), Center[0], Y, Z);
			Triangle Saved;
			CalculateTri(Face, Center, Saved);
			dContact Return{};
			SetBackTrajectoryCnt(Center, Last, Saved, Tire.get(), Geometry, &Return.geom,
				Enabled && PenetrationRecovery::DynamicCylinder(Tire.get(), Element));
			const auto& Normal = cast_fv(Return.geom.normal);
			if (ExpectFace)
			{
				return Normal.x < -0.99999f && std::abs(Return.geom.depth - 0.08f) < 1.e-5f;
			}
			return (Normal * Return.geom.depth).similar(cast_fv(Center) - cast_fv(Last), 1.e-5f);
		};
		// The vertical edge passes through both caps of the upright cylinder.
		if (!CheckReturn(0.f, -0.2f, 0.1f, true, true) || !CheckReturn(1.2f, -0.2f, 0.1f, true, false))
		{
			Msg("! [selftest] physics_flat_contacts: upright cylinder edge");
			return false;
		}
		dGeomSetRotation(Tire.get(), Across);
		if (!CheckReturn(0.f, -0.2f, 0.1f, true, true) || !CheckReturn(0.8f, -0.2f, 0.1f, true, true) ||
			!CheckReturn(0.f, -0.2f, 0.1f, false, false) || !CheckReturn(0.f, -0.2f, -0.1f, true, false) ||
			!CheckReturn(1.5f, -0.2f, 0.1f, true, false) || !CheckReturn(0.f, -Radius + 0.001f, 0.1f, true, false))
		{
			Msg("! [selftest] physics_flat_contacts: finite wheel edge return");
			return false;
		}
		// Rotating the axle to Z puts the same edge beyond the cap.
		dGeomSetRotation(Tire.get(), Sideways);
		if (!CheckReturn(0.f, -0.2f, 0.1f, true, false) || !CheckReturn(0.f, -0.05f, 0.1f, true, true))
		{
			Msg("! [selftest] physics_flat_contacts: rotated wheel cap clearance");
			return false;
		}
	}
	// Jupiter, GAZ-24 front left wheel. The cached query no longer needs
	// to contain the entry triangle (212454) to find its neighbour (210770).
	{
		CDB::MODEL Terrain;
		Terrain.verts.resize(5);
		Terrain.verts[0].set(-106.124832f, 8.246768f, -91.7983093f);
		Terrain.verts[1].set(-112.391838f, 7.99252939f, -91.5897141f);
		Terrain.verts[2].set(-106.478699f, 9.07810593f, -86.1793823f);
		Terrain.verts[3].set(-113.14389f, 9.24746132f, -85.6146164f);
		Terrain.verts[4] = Terrain.verts[1];
		Terrain.tris.resize(2);
		const u32 GroundIndices[2][3] = {{0, 1, 2}, {1, 3, 2}};
		for (size_t Index = 0; Index < 2; ++Index)
		{
			std::copy_n(GroundIndices[Index], 3, Terrain.tris[Index].verts);
			Terrain.tris[Index].material = u16(Material);
		}
		TriabgleCDBData Entry;
		Entry.model = &Terrain;
		Entry.tris_id = 0;
		xr_vector<TriabgleCDBData> Nearby(1, Entry);
		Nearby[0].tris_id = 1;
		TestGeometry Tire(dCreateCylinder(nullptr, 0.346784f, 0.202692f), dGeomDestroy);
		dGeomSetData(Tire.get(), &Data);
		dGeomSetRotation(Tire.get(), Across);
		Triangle Ground;
		const auto Transfer = [&](const Fvector& Center)
		{
			dGeomSetPosition(Tire.get(), Center.x, Center.y, Center.z);
			CalculateTri(Entry, dGeomGetPosition(Tire.get()), Ground);
			return TransferGroundSupport(Tire.get(), Nearby, Ground);
		};
		// At step 937 the old plane would pull backwards. By step 980 it
		// would release the wheel with its centre still 15.5 cm below ground.
		const Fvector Landing = {-111.449f, 8.577f, -88.f};
		if (!Transfer({-110.516f, 8.468f, -88.328f}) || !Transfer(Landing) ||
			Ground.T.tris_id != 1 || std::abs(Ground.dist + 0.1554f) > 0.001f ||
			CylTri(*this).CollidePlain(Ground.side0, Ground.side1, Ground.norm, Ground.T, Ground.dist,
				Tire.get(), Geometry, 3, &Contacts[0].geom, sizeof(dContact)) < 1 || Contacts[0].geom.normal[1] > -0.97f)
		{
			Msg("! [selftest] physics_flat_contacts: missing wheel ground transfer");
			return false;
		}
		if (Transfer({-111.449f, 8.88f, -88.f}) || Transfer({-111.449f, 8.2f, -88.f}) || Transfer({-113.3f, 8.43f, -88.f}))
		{
			Msg("! [selftest] physics_flat_contacts: wheel above, below or beyond finite ground");
			return false;
		}
		dMatrix3 Upright;
		dRSetIdentity(Upright);
		dGeomSetRotation(Tire.get(), Upright);
		if (Transfer(Landing))
		{
			Msg("! [selftest] physics_flat_contacts: ground beyond wheel cap");
			return false;
		}
		dGeomSetRotation(Tire.get(), Across);
		Nearby[0].InvXFORM.c.x = 0.01f;
		if (Transfer(Landing))
		{
			Msg("! [selftest] physics_flat_contacts: ground in another instance");
			return false;
		}
		Nearby[0].InvXFORM.c.x = 0.f;
		Terrain.verts[3].y = 10.5f;
		if (Transfer({-111.449f, 9.2f, -88.f}))
		{
			Msg("! [selftest] physics_flat_contacts: wheel followed a sharp crease");
			return false;
		}
		Terrain.verts[3].y = 9.24746132f;
		Terrain.tris.resize(3);
		Terrain.tris[2] = Terrain.tris[1];
		Nearby.push_back(Entry);
		Nearby.back().tris_id = 2;
		if (Transfer(Landing) || Ground.T.tris_id != Entry.tris_id)
		{
			Msg("! [selftest] physics_flat_contacts: ambiguous wheel support");
			return false;
		}
		Nearby.pop_back();
		Terrain.tris[1].verts[0] = 4;
		if (Transfer(Landing) || Ground.T.tris_id != Entry.tris_id)
		{
			Msg("! [selftest] physics_flat_contacts: wheel jumped across disconnected terrain");
			return false;
		}
	}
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
		return InternalSeamNeighbor(0, Up, Normal, cast_fv(dGeomGetPosition(Box.get()))) < Faces.size();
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
	if (CorrectedWhenDisabled || InternalSeamNeighbor(0, Fvector{0.f, 1.f, 0.f}, RidgeNormal, cast_fv(dGeomGetPosition(Box.get()))) != Faces.size())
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
	SeamFeature Side{Model.verts[0], {0.990f, -0.106f, -0.093f}, 0.039f, 0, {}};
#ifdef DEBUG_DRAW
	Side.FaceNormal.set(-0.165f, 0.986f, 0.010f);
#endif
	for (int Pass = 0; Pass < 2; ++Pass)
	{
		ResetContactQuery();
		B = Faces.begin();
		E = Faces.end();
		I = B + (Pass ? 3 : 1);
		if (!InternalSeamVertex(0, FanCenter, Side) || Side.Count != 5)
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
	// The topology budget applies independently of primitive orientation.
	SeamScanBudget = Faces.size();
	if (!BeginSeamScan() || BeginSeamScan())
	{
		return false;
	}
	SeamScanBudget = SeamScanLimit;
	I = B + 1;
	--E;
	if (InternalSeamVertex(0, FanCenter, Side))
	{
		return false; // Open fan.
	}
	++E;
	Model.verts[0].y += 0.5f;
	Side.Normal.set(0.f, -1.f, 0.f);
	if (InternalSeamVertex(0, Model.verts[0] + Fvector{0.f, Radius, 0.f}, Side))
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

	// The plane penetrates 9 cm, but the finite triangle overlaps only 2 mm.
	Model.verts[2].set(1.f, 0.f, 0.f);
	const Fvector RimCenter(-0.098f, 0.01f, 0.f);
	// Move through the 54 mm crossover once, avoiding the exact float tie.
	for (int Step = -20; Step < 20; ++Step)
	{
		const float Offset = (Step + 0.5f) * 0.0002f;
		const int Count = SingleFace(BoxTri(*this), Box.get(), Fvector(-0.046f + Offset, 0.01f, 0.f));
		if (Count <= 0 || (Step < 0 ? Contacts[0].geom.normal[0] < 0.999f : Contacts[0].geom.normal[1] > -0.999f))
		{
			Msg("! [selftest] physics_flat_contacts: box crossover %d", Step);
			return false;
		}
	}
	for (int Shift = 0; Shift < 3; ++Shift)
	{
		if (SingleFace(BoxTri(*this), Box.get(), RimCenter) != 2 ||
			std::abs(Contacts[0].geom.pos[2] - Contacts[1].geom.pos[2]) < 0.19999f)
		{
			Msg("! [selftest] physics_flat_contacts: finite box rim order %d", Shift);
			return false;
		}
		for (int Index = 0; Index < 2; ++Index)
		{
			const auto& Point = Contacts[Index].geom;
			if (std::abs(Point.depth - 0.002f) > 1.e-5f || Point.normal[0] < 0.999f ||
				std::abs(Point.pos[0]) > 1.e-5f || std::abs(Point.pos[1]) > 1.e-5f || std::abs(Point.pos[2]) > 0.10001f)
			{
				return false;
			}
		}
		std::rotate(Order, Order + 1, Order + 3);
	}

	// Continue the same rim across a solid material seam. It must now
	// support the box vertically, even with the smaller patch visited first.
	Model.verts[3].set(-1.f, 0.f, 0.f);
	std::copy_n(Indices[1], 3, Model.tris[1].verts);
	Model.tris[1].material = u16(Shoulder);
	Faces.resize(2);
	Faces[1] = Faces[0];
	Faces[1].tris_id = 1;
	for (int Pass = 0; Pass < 2; ++Pass)
	{
		const int Count = Gather(BoxTri(*this), Box.get(), 0.25f);
		if (!Count || std::any_of(Contacts, Contacts + Count, [](const dContact& Point) { return Point.geom.normal[1] > -0.999f; }))
		{
			Msg("! [selftest] physics_flat_contacts: internal box seam order %d", Pass);
			return false;
		}
		std::swap(Faces[0], Faces[1]);
	}

	// An exact unwelded seam should work in both orders. A spent scan budget
	// must conservatively keep the plane even for an unverified rim.
	Model.verts.resize(6);
	Model.verts[4] = Model.verts[0];
	Model.verts[5] = Model.verts[1];
	Model.tris[1].verts[0] = 4;
	Model.tris[1].verts[2] = 5;
	for (int Pass = 0; Pass < 2; ++Pass)
	{
		ResetContactQuery();
		B = Faces.begin();
		E = Faces.end();
		I = B + Pass;
		Fvector Points[3];
		I->GetVerts(Points);
		const Fvector Up(0.f, 1.f, 0.f), Outward(-1.f, 0.f, 0.f);
		const auto ProbeBox = PenetrationRecovery::ReadBox(Box.get(), RimCenter);
		if (!IsInternalBoxSupport(Points, ProbeBox, Up, Outward))
		{
			return false;
		}
		SeamScanBudget = 1;
		if (!IsInternalBoxSupport(Points, ProbeBox, Up, Outward) || SeamScanBudget != 1)
		{
			return false;
		}
		dGeomSetPosition(Sphere.get(), -0.03f, 0.15f, 0.f);
		if (Gather(SphereTri(*this), Sphere.get(), 0.25f) != 1 || Contacts[0].geom.normal[1] > -0.999f ||
			std::abs(Contacts[0].geom.depth - 0.01f) > 1.e-5f || Contacts[0].surface.mode != int(Shoulder))
		{
			Msg("! [selftest] physics_flat_contacts: sphere seam order %d", Pass);
			return false;
		}
		std::swap(Faces[0], Faces[1]);
	}
	ResetContactQuery();
	B = Faces.begin();
	E = Faces.end();
	I = B;
	CylinderSupportPoint CapPoints[3];
	for (float Tilt : {0.f, 0.1f, -0.1f})
	{
		const Fvector Axis(Tilt, std::sqrt(1.f - Tilt * Tilt), 0.f);
		const int Count = ClipCylinderSupport(*I, 0, Fvector(0.4f, 0.09f, 0.f), Axis, 0.05f, 0.1f, CapPoints);
		if (Count != 3 || CapPoints[0].Position.distance_to_sqr(CapPoints[1].Position) < 0.007f)
		{
			return false;
		}
		for (const auto& Point : CapPoints)
		{
			if (!(Point.Depth > 0.f && std::abs(Point.Position.y + Point.Depth) < 1.e-5f))
			{
				return false;
			}
		}
	}
	// Split at z=0. Partial matches must not poison the full-edge cache.
	Model.verts[5].z = 0.f;
	const Fvector Shared(0.f, 0.f, -0.5f), Exposed(0.f, 0.f, 0.5f);
	if (FindSeamNeighbor(0, 0, true, &Shared) != 1 || FindSeamNeighbor(0, 0, true, &Exposed) != 2 ||
		FindSeamNeighbor(0, 0, true) != 2 || FindSeamNeighbor(0, 0, true, &Shared) != 1)
	{
		return false;
	}
	Model.verts[4].x = Model.verts[5].x = -0.0001f;
	if (FindSeamNeighbor(0, 0, true, &Shared) != 2)
	{
		return false;
	}
	Model.verts[4] = Model.verts[0];
	Model.verts[5] = Model.verts[1];

	// The long edge overlaps the cube by 2 mm. On a continuous surface
	// both sides must support it vertically at the full 5 mm plane depth.
	const auto CheckJunction = [&](float Z, bool Continuous)
	{
		dGeomSetPosition(Box.get(), -0.098f, 0.095f, Z);
		const int Count = Gather(BoxTri(*this), Box.get(), 0.25f);
		bool Right = false, Left = false, Lateral = false;
		for (int J = 0; J < Count; ++J)
		{
			const auto& Point = Contacts[J].geom;
			if (Continuous && !(Point.normal[1] < -0.99999f && std::abs(Point.depth - Depth) < 1.e-5f))
			{
				return false;
			}
			Right |= Point.pos[0] > 0.001f && Contacts[J].surface.mode == int(Material);
			Left |= Point.pos[0] < -0.1f && Contacts[J].surface.mode == int(Shoulder);
			Lateral |= Point.normal[0] > 0.99999f && std::abs(Point.depth - 0.002f) < 1.e-5f;
		}
		return Continuous ? Right && Left : Lateral;
	};
	Model.verts[5].z = 0.f;
	for (int Pass = 0; Pass < 2; ++Pass)
	{
		// At -5 cm the centre lies over the neighbour but the cube extends
		// 5 cm past it. A single projected witness would hide the ledge.
		if (!CheckJunction(-0.5f, true) || !CheckJunction(-0.05f, false) || !CheckJunction(0.5f, false))
		{
			Msg("! [selftest] physics_flat_contacts: partial box seam order %d", Pass);
			return false;
		}
		std::swap(Faces[0], Faces[1]);
	}
	Model.verts[4].x = Model.verts[5].x = -0.0001f;
	if (!CheckJunction(-0.5f, false))
	{
		Msg("! [selftest] physics_flat_contacts: parallel gap at box seam");
		return false;
	}
	Model.verts[4].x = Model.verts[5].x = 0.f;

	// The witness stays on the short edge. Turning the longer axis of
	// the box along the seam must still expose the open end.
	ResetContactQuery();
	B = Faces.begin();
	E = Faces.end();
	I = B;
	Fvector JunctionVertices[3];
	I->GetVerts(JunctionVertices);
	const Fvector JunctionUp(0.f, 1.f, 0.f);
	auto Probe = PenetrationRecovery::ReadBox(Box.get(), Fvector(-0.098f, 0.095f, -0.15f));
	Probe.Half.x = 0.2f;
	const auto CheckWitness = [&]()
	{
		SeamFeature Feature{};
		Feature.Point.set(0.f, 0.f, -0.15f);
		Feature.Normal.set(1.f, 0.f, 0.f);
		return CheckBoxEdge(0, JunctionVertices, Probe, JunctionUp, Feature, &Feature.Point);
	};
	if (!CheckWitness())
	{
		return false;
	}
	Probe.Axis[0].set(0.f, 0.f, -1.f);
	Probe.Axis[2].set(1.f, 0.f, 0.f);
	if (CheckWitness())
	{
		Msg("! [selftest] physics_flat_contacts: rotated box hides exposed rim");
		return false;
	}

	// Two short edges meet under the cube. Test every query order, then
	// displace one endpoint to leave a gap or create an overlapping sheet.
	Model.verts.resize(8);
	Model.verts[6] = Model.verts[1];
	Model.verts[7] = Model.verts[5];
	Model.tris.resize(3);
	Model.tris[2] = Model.tris[1];
	Model.tris[2].verts[0] = 7;
	Model.tris[2].verts[2] = 6;
	Faces.resize(3);
	Faces[2] = Faces[1];
	Faces[2].tris_id = 2;
	do
	{
		if (!CheckJunction(0.f, true))
		{
			Msg("! [selftest] physics_flat_contacts: split box seam order %u %u %u",
				u32(Faces[0].tris_id), u32(Faces[1].tris_id), u32(Faces[2].tris_id));
			return false;
		}
	}
	while (std::next_permutation(Faces.begin(), Faces.end(), [](const auto& A, const auto& B) { return A.tris_id < B.tris_id; }));
	Faces[2].InvXFORM.c.y += 0.01f;
	if (!CheckJunction(0.f, false))
	{
		Msg("! [selftest] physics_flat_contacts: box seam crossed mesh instances");
		return false;
	}
	Faces[2].InvXFORM = Faces[0].InvXFORM;
	for (float Offset : {-0.002f, 0.002f})
	{
		Model.verts[7].z = Offset;
		if (!CheckJunction(0.f, false))
		{
			Msg("! [selftest] physics_flat_contacts: ambiguous box seam offset %f", Offset);
			return false;
		}
	}
	Faces.resize(2);
	Model.tris.resize(2);
	Model.verts.resize(6);
	Model.verts[5] = Model.verts[1];

	// The two sides of a narrow trough must not merge or cancel. This checks
	// contact generation only; the solver can still amplify their joint bias.
	const auto RimVertices = Model.verts;
	for (int SideIndex = 0; SideIndex < 2; ++SideIndex)
	{
		const float Sign = SideIndex ? 1.f : -1.f;
		const int Start = 3 * SideIndex;
		Model.verts[Start].set(-0.17f * Sign, -1.f, Sign);
		Model.verts[Start + 1].set(0.33f * Sign, 1.f, 0.f);
		Model.verts[Start + 2].set(-0.17f * Sign, -1.f, -Sign);
		for (int Corner = 0; Corner < 3; ++Corner)
		{
			Model.tris[SideIndex].verts[Corner] = Start + Corner;
		}
	}
	dGeomSetPosition(Box.get(), 0.f, 0.f, 0.f);
	for (int Pass = 0; Pass < 2; ++Pass)
	{
		const int Count = Gather(BoxTri(*this), Box.get(), 0.25f);
		bool Left = false, Right = false;
		for (int Index = 0; Index < Count; ++Index)
		{
			const auto& Point = Contacts[Index].geom;
			if (!(Point.depth > 0.f && Point.depth < 0.05f && Point.normal[1] < -0.2f))
			{
				return false;
			}
			Left |= Point.normal[0] < -0.9f;
			Right |= Point.normal[0] > 0.9f;
		}
		if (!Left || !Right)
		{
			Msg("! [selftest] physics_flat_contacts: wedge order %d", Pass);
			return false;
		}
		std::swap(Faces[0], Faces[1]);
	}
	Model.verts = RimVertices;
	Model.verts.resize(4);

	// Overlapping triangles should contribute the four support points only once.
	// Repeat the query with a material boundary: both batches must survive.
	dGeomSetPosition(Box.get(), -0.08f, 0.095f, 0.f);
	Model.verts[2].set(1.f, 0.f, 0.f);
	Model.tris[1] = Model.tris[0];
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
