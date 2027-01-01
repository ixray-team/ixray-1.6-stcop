#include "StdAfx.h"
#include "../SoftBody.h"

#include "Physics.h"
#include "PHObject.h"
#include "PHCharacter.h"
#include "PHWorld.h"
#include "PHUpdateObject.h"
#include "../../3rd-party/ode/include/ode/collision.h"
#include "../../3rd-party/ode/include/ode/odemath.h"
#include "../../xrCore/Collision/xr_area.h"
#include "../../xrEngine/GameMtlLib.h"

// Unusably slow without optimization, so Debug optimizes this file too.
#if defined(DEBUG) && defined(_MSC_VER) && !defined(__clang__)
#pragma optimize("gty", on)
#endif

// Bodies touched by a group of soft bodies. Shared, because two of them may push the same box.
struct SSoftBodyRigidSet
{
	xr_vector<SSoftBodyRigid> Rigids;
	xr_vector<dBodyID> Bodies;	// parallel to Rigids
	Fvector BodyGravity;		// velocity ODE is going to add in this step

	static void ReadVelocity(dBodyID Body, SSoftBodyRigid& Rigid)
	{
		const dReal* Linear = dBodyGetLinearVel(Body);
		const dReal* Angular = dBodyGetAngularVel(Body);
		Rigid.Linear.set(Linear[0], Linear[1], Linear[2]);
		Rigid.Angular.set(Angular[0], Angular[1], Angular[2]);
	}

	// Bodies moved by the group, the others only push it.
	void ReadVelocities();
	void WriteVelocities() const;
	bool SharesBody(const SSoftBodyRigidSet& Other) const;
};

class CSoftBody final
{
	struct SProbe
	{
		CSoftBody* Body;
		CPHObject* Object;
		SSoftBodyRigidSet* Set;
		float Margin;
		u32 Particle;
	};

	CSoftBodySolver Solver;
	dGeomID Probe = nullptr;

	xr_vector<ISpatialShared> Nearby;

	// Only the physics step writes the snapshot, so it may read it without the lock.
	mutable xrCriticalSection SnapshotCS;
	xr_vector<Fvector> Snapshot;
	xr_vector<Fvector> PreviousSnapshot;
	Fbox SurfaceBounds;

	size_t SleepNeighbours = 0;

	static void NearCallback(void* Data, dGeomID First, dGeomID Second);
	void AddContact(const SProbe& Query, dGeomID Geometry, const dContactGeom& Contact);
	u32 FindRigid(SSoftBodyRigidSet& Set, CPHObject* Object, dBodyID Body, float ParticleSpeed);
	void CollectTriangles(const Fbox& Bounds);
	void CollectRigids(SSoftBodyRigidSet& Set, const Fbox& Bounds, float Reach);
	void UpdateSnapshot();
	static bool IsMoving(CPHObject& Object);
	bool FindActiveNeighbour(size_t& Count);

public:
	CSoftBody(const STetMesh& Mesh, const Fvector& Center, const SSoftBodyParams& Params);
	~CSoftBody();

	void Prepare(SSoftBodyRigidSet& Set, float DeltaTime, const Fvector& Gravity);
	void Finish(float DeltaTime);

	// True when nothing moves nearby and no neighbour is gone: it could have been a support.
	bool KeepsSleeping();
	bool CanSleep();
	void FallAsleep();

	CSoftBodySolver& GetSolver() { return Solver; }
	void GetPose(xr_vector<Fvector>& Vertices, float Phase) const;
	Fbox GetBounds() const;

	u32 ID = 0;
	bool IsFailed = false;
	bool IsAsleep = false;
	float CalmTime = 0.f;
};

// Steps all soft bodies. Runs before ODE integrates the bodies: solving after that leaves the corrected
// velocity out of step with the body position, and resting objects get thrown off.
class CSoftBodyScene final : public CPHUpdateObject
{
	// Bodies that can touch each other during the step. They move together.
	struct SGroup
	{
		xr_vector<CSoftBody*> Bodies;
		xr_vector<CSoftBodySolver*> Solvers;
		xr_vector<CSoftBodyPair> Pairs;
		SSoftBodyRigidSet Set;
	};

	xr_vector<SGroup> Groups;

	static bool AreNear(CSoftBody& First, CSoftBody& Second, float DeltaTime, const Fvector& Gravity);
	static bool IsGroupSleeping(const SGroup& Group);
	static void PrepareGroup(SGroup& Group, float DeltaTime, const Fvector& Gravity);
	static void SolveGroup(SGroup& Group, float DeltaTime, const Fvector& Gravity);
	static void FinishGroup(SGroup& Group, float DeltaTime);
	void CollectGroups(float DeltaTime, const Fvector& Gravity);
	void SolveGroups(float DeltaTime, const Fvector& Gravity);

public:
	xr_vector<xr_unique_ptr<CSoftBody>> Instances;

	CSoftBodyScene() { Activate(); }
	~CSoftBodyScene() override { Deactivate(); }

	void PhTune(float DeltaTime) override;
	void PhDataUpdate(float) override {}
};

void SSoftBodyRigidSet::ReadVelocities()
{
	for (size_t I = 0; I < Rigids.size(); ++I)
	{
		if (Rigids[I].InvMass <= 0.f)
		{
			continue;
		}
		ReadVelocity(Bodies[I], Rigids[I]);
		if (dBodyGetGravityMode(Bodies[I]))
		{
			Rigids[I].Linear += BodyGravity;
		}
	}
}

void SSoftBodyRigidSet::WriteVelocities() const
{
	for (size_t I = 0; I < Rigids.size(); ++I)
	{
		const SSoftBodyRigid& Rigid = Rigids[I];
		const dBodyID Body = Bodies[I];
		if (Rigid.InvMass > 0.f && _valid(Rigid.Linear) && _valid(Rigid.Angular))
		{
			const Fvector Linear = dBodyGetGravityMode(Body) ? Rigid.Linear - BodyGravity : Rigid.Linear;
			dBodySetLinearVel(Body, Linear.x, Linear.y, Linear.z);
			dBodySetAngularVel(Body, Rigid.Angular.x, Rigid.Angular.y, Rigid.Angular.z);
		}
	}
}

bool SSoftBodyRigidSet::SharesBody(const SSoftBodyRigidSet& Other) const
{
	for (size_t I = 0; I < Bodies.size(); ++I)
	{
		if (Rigids[I].InvMass > 0.f && std::find(Other.Bodies.begin(), Other.Bodies.end(), Bodies[I]) != Other.Bodies.end())
		{
			return true;
		}
	}
	return false;
}

CSoftBody::CSoftBody(const STetMesh& Mesh, const Fvector& Center, const SSoftBodyParams& Params)
{
	Solver.Create(Mesh, Center, Params);
	Probe = dCreateSphere(nullptr, Params.Radius);
	UpdateSnapshot();
	PreviousSnapshot = Snapshot;
}

CSoftBody::~CSoftBody()
{
	dGeomDestroy(Probe);
}

u32 CSoftBody::FindRigid(SSoftBodyRigidSet& Set, CPHObject* Object, dBodyID Body, float ParticleSpeed)
{
	for (u32 I = 0; I < Set.Bodies.size(); ++I)
	{
		if (Set.Bodies[I] == Body)
		{
			return I;
		}
	}

	SSoftBodyRigid Rigid;
	if (Body)
	{
		// A sleeping body acts as a static one until something fast touches it.
		constexpr float WakeSpeed = 0.5f;
		const bool IsCharacter = Object->CastType() == CPHObject::tpCharacter;
		if (!IsCharacter && !dBodyIsEnabled(Body) && ParticleSpeed > WakeSpeed)
		{
			Object->EnableObject(nullptr);
			dBodyEnable(Body);
		}

		const dReal* Position = dBodyGetPosition(Body);
		Rigid.Center = Fvector(Position[0], Position[1], Position[2]) - Solver.GetOrigin();
		if (dBodyIsEnabled(Body))
		{
			SSoftBodyRigidSet::ReadVelocity(Body, Rigid);

			// Characters push the soft body but are controlled by their own movement code.
			if (!IsCharacter)
			{
				dMatrix3 Local;
				dMatrix3 World;
				dMULTIPLY2_333(Local, Body->invI, Body->R);
				dMULTIPLY0_333(World, Body->R, Local);
				for (u32 Row = 0; Row < 3; ++Row)
				{
					Rigid.InvInertia[Row].set(World[Row * 4], World[Row * 4 + 1], World[Row * 4 + 2]);
				}
				Rigid.InvMass = Body->invMass;
				if (dBodyGetGravityMode(Body))
				{
					Rigid.Linear += Set.BodyGravity;
				}
			}
		}
	}
	Set.Bodies.push_back(Body);
	Set.Rigids.push_back(Rigid);
	return u32(Set.Rigids.size() - 1);
}

void CSoftBody::AddContact(const SProbe& Query, dGeomID Geometry, const dContactGeom& Contact)
{
	// dCollide gets the probe first, so the normal points to the particle.
	const Fvector Normal(Contact.normal[0], Contact.normal[1], Contact.normal[2]);
	if (!_valid(Normal) || !_valid(Contact.depth) || Normal.square_magnitude() < 0.5f)
	{
		return;
	}

	const u32 RigidIndex = FindRigid(*Query.Set, Query.Object, dGeomGetBody(Geometry), Solver.GetVelocities()[Query.Particle].magnitude());
	const float Distance = Query.Margin - Contact.depth;

	SSoftBodyRigidContact Result;
	Result.Particle = Query.Particle;
	Result.Rigid = RigidIndex;
	Result.Normal = Normal;
	Result.Surface = Solver.GetPositions()[Query.Particle] - Normal * Distance;
	Solver.RigidContacts.push_back(Result);
}

void CSoftBody::NearCallback(void* Data, dGeomID First, dGeomID Second)
{
	if (dGeomIsSpace(First) || dGeomIsSpace(Second))
	{
		dSpaceCollide2(First, Second, Data, &CSoftBody::NearCallback);
		return;
	}

	const SProbe& Query = *static_cast<const SProbe*>(Data);
	const dGeomID Geometry = First == Query.Body->Probe ? Second : First;
	constexpr int MaxContacts = 4;
	dContactGeom Found[MaxContacts];
	const int Count = dCollide(Query.Body->Probe, Geometry, MaxContacts, Found, sizeof(dContactGeom));
	for (int I = 0; I < Count; ++I)
	{
		Query.Body->AddContact(Query, Geometry, Found[I]);
	}
}

void CSoftBody::CollectTriangles(const Fbox& Bounds)
{
	Solver.Triangles.clear();
	thread_local CDB::COLLIDER Collider;
	Collider.box_options(0);
	Collider.box_query(ph_world->ObjectSpace(), Bounds);
	const Fvector& Origin = Solver.GetOrigin();
	for (const auto& Result : Collider.r_vec())
	{
		const auto& Source = Result.model->tris[Result.tris_id];
		const SGameMtl* Material = GMLibrary().GetMaterialByIdx(Source.material);
		if (Material && Material->Flags.test(SGameMtl::flPassable))
		{
			continue;
		}
		auto& Triangle = Solver.Triangles.emplace_back();
		for (u32 I = 0; I < 3; ++I)
		{
			Fvector Vertex;
			Result.ModelWorldTransform.transform_tiny(Vertex, Result.model->verts[Source.verts[I]]);
			Triangle.Vertices[I] = Vertex - Origin;
		}
	}
}

void CSoftBody::CollectRigids(SSoftBodyRigidSet& Set, const Fbox& Bounds, float Reach)
{
	dGeomSphereSetRadius(Probe, Reach);
	Solver.RigidContacts.clear();
	Nearby.clear();
	g_SpatialSpacePhysic->q_box(Nearby, 0, ESPATIAL_TYPE::PHYSIC, Bounds);
	for (const auto& Spatial : Nearby)
	{
		CPHObject* Object = Spatial->dcast_CPHObject();
		if (!Object || Object->IsCollisionDisabled())
		{
			continue;
		}
		const dGeomID Geometry = Object->dSpacedGeom();
		if (!Geometry)
		{
			continue;
		}
		dReal Box[6];
		dGeomGetAABB(Geometry, Box);
		for (const u32 Particle : Solver.GetSurfaceParticles())
		{
			const Fvector Position = Solver.GetPositions()[Particle] + Solver.GetOrigin();
			if (Position.x < Box[0] - Reach || Position.x > Box[1] + Reach ||
				Position.y < Box[2] - Reach || Position.y > Box[3] + Reach ||
				Position.z < Box[4] - Reach || Position.z > Box[5] + Reach)
			{
				continue;
			}
			SProbe Query{ this, Object, &Set, Reach, Particle };
			dGeomSetPosition(Probe, Position.x, Position.y, Position.z);
			NearCallback(&Query, Probe, Geometry);
		}
	}
}

bool CSoftBody::IsMoving(CPHObject& Object)
{
	if (!Object.is_active())
	{
		return false;
	}
	if (Object.CastType() != CPHObject::tpCharacter)
	{
		return true;
	}
	// Characters are always active, even when they just stand there.
	constexpr float StandingSpeed = 0.3f;
	Fvector Velocity;
	static_cast<CPHCharacter&>(Object).GetVelocity(Velocity);
	return Velocity.square_magnitude() > StandingSpeed * StandingSpeed;
}

bool CSoftBody::FindActiveNeighbour(size_t& Count)
{
	constexpr float Margin = 0.2f;
	Fbox Bounds = SurfaceBounds;
	Bounds.grow(Margin);
	Nearby.clear();
	g_SpatialSpacePhysic->q_box(Nearby, 0, ESPATIAL_TYPE::PHYSIC, Bounds);
	Count = 0;
	bool IsActive = false;
	for (const auto& Spatial : Nearby)
	{
		CPHObject* Object = Spatial->dcast_CPHObject();
		const dGeomID Geometry = Object ? Object->dSpacedGeom() : nullptr;
		if (!Geometry)
		{
			continue;
		}
		// The query tests bounding spheres, and the one of a character is far wider than the character.
		dReal Box[6];
		dGeomGetAABB(Geometry, Box);
		if (Box[0] > Bounds.max.x || Box[1] < Bounds.min.x ||
			Box[2] > Bounds.max.y || Box[3] < Bounds.min.y ||
			Box[4] > Bounds.max.z || Box[5] < Bounds.min.z)
		{
			continue;
		}
		++Count;
		IsActive |= IsMoving(*Object);
	}
	return IsActive;
}

bool CSoftBody::KeepsSleeping()
{
	size_t Count = 0;
	return !FindActiveNeighbour(Count) && Count == SleepNeighbours;
}

bool CSoftBody::CanSleep()
{
	return !FindActiveNeighbour(SleepNeighbours);
}

void CSoftBody::FallAsleep()
{
	IsAsleep = true;
	// Nothing to interpolate until the next step.
	xrCriticalSectionGuard Guard(SnapshotCS);
	PreviousSnapshot = Snapshot;
}

void CSoftBody::Prepare(SSoftBodyRigidSet& Set, float DeltaTime, const Fvector& Gravity)
{
	Fbox Bounds = SurfaceBounds;
	const float Reach = Solver.Reach(DeltaTime, Gravity);
	Bounds.grow(Reach);

	CollectTriangles(Bounds);
	// Bodies are still at the start of the step and may fly towards the particles.
	constexpr float MaxApproachSpeed = 10.f;
	const float Approach = MaxApproachSpeed * DeltaTime;
	Bounds.grow(Approach);
	CollectRigids(Set, Bounds, Reach + Approach);
}

void CSoftBody::Finish(float DeltaTime)
{
	// Also stops a body that has fallen out of the level.
	if (!Solver.IsValid() || SurfaceBounds.max.y < phBoundaries.y1)
	{
		IsFailed = true;
		Msg("! soft body stopped: diverged or left the level");
		return;
	}
	UpdateSnapshot();

	constexpr float CalmSpeed = 0.08f;
	CalmTime = Solver.GetPeakSpeed() < CalmSpeed ? CalmTime + DeltaTime : 0.f;
}

void CSoftBody::UpdateSnapshot()
{
	xrCriticalSectionGuard Guard(SnapshotCS);
	PreviousSnapshot.swap(Snapshot);
	Snapshot.clear();
	SurfaceBounds.invalidate();
	for (const Fvector& Position : Solver.GetPositions())
	{
		Snapshot.push_back(Position + Solver.GetOrigin());
		SurfaceBounds.modify(Snapshot.back());
	}
}

void CSoftBody::GetPose(xr_vector<Fvector>& Vertices, float Phase) const
{
	xrCriticalSectionGuard Guard(SnapshotCS);
	Vertices.resize(Snapshot.size());
	for (size_t I = 0; I < Snapshot.size(); ++I)
	{
		Vertices[I] = PreviousSnapshot[I] + (Snapshot[I] - PreviousSnapshot[I]) * Phase;
	}
}

Fbox CSoftBody::GetBounds() const
{
	xrCriticalSectionGuard Guard(SnapshotCS);
	return SurfaceBounds;
}

bool CSoftBodyScene::AreNear(CSoftBody& First, CSoftBody& Second, float DeltaTime, const Fvector& Gravity)
{
	Fbox Bounds = First.GetBounds();
	Bounds.grow(First.GetSolver().Reach(DeltaTime, Gravity) + Second.GetSolver().Reach(DeltaTime, Gravity));
	return !!Bounds.intersect(Second.GetBounds());
}

bool CSoftBodyScene::IsGroupSleeping(const SGroup& Group)
{
	return std::all_of(Group.Bodies.begin(), Group.Bodies.end(), [](CSoftBody* Body) { return Body->IsAsleep && Body->KeepsSleeping(); });
}

void CSoftBodyScene::PhTune(float DeltaTime)
{
	PROF_EVENT("CSoftBodyScene::PhTune");
	const Fvector Gravity(0.f, -ph_world->Gravity(), 0.f);
	CollectGroups(DeltaTime, Gravity);
	SolveGroups(DeltaTime, Gravity);
	for (SGroup& Group : Groups)
	{
		FinishGroup(Group, DeltaTime);
	}
	Groups.clear();
}

void CSoftBodyScene::CollectGroups(float DeltaTime, const Fvector& Gravity)
{
	PROF_EVENT("CSoftBodyScene::CollectGroups");
	xr_vector<CSoftBody*> Pending;
	for (const auto& Instance : Instances)
	{
		if (!Instance->IsFailed)
		{
			Pending.push_back(Instance.get());
		}
	}

	while (!Pending.empty())
	{
		SGroup Group;
		Group.Bodies.push_back(Pending.front());
		Pending.erase(Pending.begin());
		for (size_t Current = 0; Current < Group.Bodies.size(); ++Current)
		{
			CSoftBody* Body = Group.Bodies[Current];
			// Members found earlier but not visited yet are touched too.
			for (size_t I = Current + 1; I < Group.Bodies.size(); ++I)
			{
				if (AreNear(*Body, *Group.Bodies[I], DeltaTime, Gravity))
				{
					Group.Pairs.emplace_back(Body->GetSolver(), Group.Bodies[I]->GetSolver());
				}
			}
			for (size_t I = 0; I < Pending.size();)
			{
				if (!AreNear(*Body, *Pending[I], DeltaTime, Gravity))
				{
					++I;
					continue;
				}
				Group.Pairs.emplace_back(Body->GetSolver(), Pending[I]->GetSolver());
				Group.Bodies.push_back(Pending[I]);
				Pending.erase(Pending.begin() + I);
			}
		}

		if (!IsGroupSleeping(Group))
		{
			PrepareGroup(Group, DeltaTime, Gravity);
			Groups.push_back(std::move(Group));
		}
	}
}

// Queries ODE, the spatial database and the level, so it stays on the physics thread.
void CSoftBodyScene::PrepareGroup(SGroup& Group, float DeltaTime, const Fvector& Gravity)
{
	Group.Set.BodyGravity = Gravity * DeltaTime;
	CSoftBodySolver& Leader = Group.Bodies.front()->GetSolver();
	Leader.Rebase();
	for (CSoftBody* Body : Group.Bodies)
	{
		if (Body->IsAsleep)
		{
			Body->IsAsleep = false;
			Body->CalmTime = 0.f;
		}
		Body->GetSolver().SetOrigin(Leader.GetOrigin());
		Body->Prepare(Group.Set, DeltaTime, Gravity);
		Group.Solvers.push_back(&Body->GetSolver());
	}
}

void CSoftBodyScene::SolveGroup(SGroup& Group, float DeltaTime, const Fvector& Gravity)
{
	PROF_EVENT("CSoftBodyScene::SolveGroup");
	// Another group of the same task could have pushed the bodies.
	Group.Set.ReadVelocities();
	CSoftBodySolver::Step(DeltaTime, Gravity, Group.Solvers, Group.Pairs, Group.Set.Rigids);
	Group.Set.WriteVelocities();
}

void CSoftBodyScene::SolveGroups(float DeltaTime, const Fvector& Gravity)
{
	// Groups that push the same body go one after another in one task, the rest do not depend on each other.
	xr_vector<xr_vector<SGroup*>> Tasks;
	for (SGroup& Group : Groups)
	{
		xr_vector<SGroup*> Task;
		for (auto Other = Tasks.begin(); Other != Tasks.end();)
		{
			const bool IsLinked = std::any_of(Other->begin(), Other->end(), [&Group](const SGroup* Member) { return Group.Set.SharesBody(Member->Set); });
			if (!IsLinked)
			{
				++Other;
				continue;
			}
			Task.insert(Task.end(), Other->begin(), Other->end());
			Other = Tasks.erase(Other);
		}
		Task.push_back(&Group);
		Tasks.push_back(std::move(Task));
	}

	xr_parallel_for(size_t(0), Tasks.size(), [&Tasks, DeltaTime, &Gravity](size_t Index)
	{
		for (SGroup* Group : Tasks[Index])
		{
			SolveGroup(*Group, DeltaTime, Gravity);
		}
	});
}

void CSoftBodyScene::FinishGroup(SGroup& Group, float DeltaTime)
{
	bool IsCalm = true;
	constexpr float CalmDuration = 0.5f;
	for (CSoftBody* Body : Group.Bodies)
	{
		Body->Finish(DeltaTime);
		IsCalm &= !Body->IsFailed && Body->CalmTime >= CalmDuration;
	}
	if (!IsCalm)
	{
		return;
	}

	// The whole group falls asleep or nobody does. Another try comes after the next calm period.
	bool IsAsleep = true;
	for (CSoftBody* Body : Group.Bodies)
	{
		Body->CalmTime = 0.f;
		IsAsleep &= Body->CanSleep();
	}
	if (IsAsleep)
	{
		for (CSoftBody* Body : Group.Bodies)
		{
			Body->FallAsleep();
		}
	}
}

namespace SoftBodies
{
	static xr_unique_ptr<CSoftBodyScene> Scene;
	static u32 LastID = 0;

	// The update list must not change during a step, and a frozen world keeps its objects in another list.
	static bool IsWorldReady()
	{
		return ph_world && ph_world->Exist() && !ph_world->Processing() && !ph_world->IsFreezed();
	}

	static const CSoftBody* Find(u32 ID)
	{
		if (!Scene)
		{
			return nullptr;
		}
		const auto Found = std::ranges::find_if(Scene->Instances, [ID](const auto& Instance) { return Instance->ID == ID; });
		return Found != Scene->Instances.end() ? Found->get() : nullptr;
	}

	u32 Spawn(const STetMesh& Mesh, const Fvector& Center, const SSoftBodyParams& Params)
	{
		if (!IsWorldReady())
		{
			return 0;
		}
		if (!Scene)
		{
			Scene = xr_make_unique<CSoftBodyScene>();
		}
		Scene->Instances.push_back(xr_make_unique<CSoftBody>(Mesh, Center, Params));
		Scene->Instances.back()->ID = ++LastID;
		return LastID;
	}

	void Destroy(u32 ID)
	{
		if (!Scene)
		{
			return;
		}
		std::erase_if(Scene->Instances, [ID](const auto& Instance) { return Instance->ID == ID; });
		// The body could have been a support for the others.
		for (const auto& Instance : Scene->Instances)
		{
			Instance->IsAsleep = false;
		}
	}

	bool GetPose(u32 ID, xr_vector<Fvector>& Vertices)
	{
		const CSoftBody* Body = Find(ID);
		if (!Body)
		{
			return false;
		}
		float Phase = ph_world->FrameTime() / fixed_step;
		clamp(Phase, 0.f, 1.f);
		Body->GetPose(Vertices, Phase);
		return true;
	}

	void Shutdown()
	{
		Scene.reset();
	}
}
