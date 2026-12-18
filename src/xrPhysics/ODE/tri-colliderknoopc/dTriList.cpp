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
		return Count;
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
	Model.verts[3].y += 1.f;
	if (CanMerge())
	{
		return false;
	}
	Model.verts[3].y = Model.verts[0].y;
	Model.tris[1].material ^= 1;
	if (CanMerge())
	{
		return false;
	}
	Model.tris[1].material = u16(Material);
	Faces[1].InvXFORM.c.x += 1.f;
	if (CanMerge())
	{
		return false;
	}
	Faces.pop_back();
	if (CanMerge())
	{
		return false;
	}

	// Run the actual single-triangle fallback. There is no neighbor to merge.
	const auto SingleFace = [&](auto Primitive, dxGeom* Shape, const Fvector& Position, u8 Engaged = 0)
	{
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
	return true;
}
#endif