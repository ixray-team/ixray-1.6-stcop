#include "StdAfx.h"
#include "Hit.h"
#include "Vehicles/Car/Car.h"
#include "Vehicles/Car/CarCorpsePlacement.h"
#include "entity_alive.h"
#include "../xrCore/Collision/ISpatial.h"
#include "../xrCore/Collision/xr_area.h"
#include "../xrEngine/IGame_Level.h"
#include "Level.h"
#include "../xrEngine/bone.h"

extern bool rs_car_damage_debug;

namespace CarCorpsePlacement
{
	// Keep even a small lateral separation; only an exactly coincident XZ pair has no direction.
	static float NormalizeHorizontal(Fvector& Direction)
	{
		Direction.y = 0.f;
		const float Length = std::hypot(Direction.x, Direction.z);
		if (Length > 0.f)
		{
			Direction.x /= Length;
			Direction.z /= Length;
		}
		return Length;
	}

	// The prebuilt shell may still be in its bind pose. Measure the collision
	// shapes in the pose that will actually be handed to physics.
	static Fbox PosedBounds(IKinematics& Pose, const Fmatrix& ModelToSpace)
	{
		Fbox Bounds;
		Bounds.invalidate();
		for (u16 Bone = 0; Bone < Pose.LL_BoneCount(); ++Bone)
		{
			const SBoneShape& Shape = Pose.LL_GetData(Bone).shape;
			if (!Pose.LL_GetBoneVisible(Bone) || Shape.flags.test(SBoneShape::sfNoPhysics) || Shape.type == SBoneShape::stNone)
			{
				continue;
			}

			Fmatrix BoneToSpace;
			BoneToSpace.mul_43(ModelToSpace, Pose.LL_GetTransform(Bone));
			Fvector Center, Half;
			switch (Shape.type)
			{
			case SBoneShape::stBox:
			{
				Fmatrix BoxToBone;
				Shape.box.xform_get(BoxToBone);
				Fbox Box;
				Box.setb(Fvector{}, Shape.box.m_halfsize);
				Bounds.merge(Box.xform(BoneToSpace.mulB_43(BoxToBone)));
				continue;
			}
			case SBoneShape::stSphere:
				BoneToSpace.transform_tiny(Center, Shape.sphere.P);
				Half = Fvector(Shape.sphere.R);
				break;
			case SBoneShape::stCylinder:
			{
				const Fcylinder& Cylinder = Shape.cylinder;
				BoneToSpace.transform_tiny(Center, Cylinder.m_center);
				Fvector Axis;
				BoneToSpace.transform_dir(Axis, Cylinder.m_direction);
				Axis.normalize_safe();
				for (int I = 0; I < 3; ++I)
				{
					Half[I] = 0.5f * Cylinder.m_height * std::abs(Axis[I]) + Cylinder.m_radius * std::sqrt(std::max(0.f, 1.f - Axis[I] * Axis[I]));
				}
				break;
			}
			default:
				continue;
			}
			Bounds.modify(Center - Half);
			Bounds.modify(Center + Half);
		}
		return Bounds;
	}

	static float ClipTravel(ALife::_OBJECT_ID CarID, const CEntityAlive& Victim, const Fmatrix& SweepToWorld, const Fmatrix& WorldToSweep, Fbox Body, float Distance)
	{
		// In this frame travel is along +Z. The leading face sweeps a box, so
		// clipping triangles gives the first contact even for thin or oblique walls.
		constexpr float Skin = 0.01f;
		const float Front = Body.max.z;
		Fbox Corridor = Body;
		Corridor.min.z = (Body.min.z + Front) * 0.5f;
		Corridor.min.y += std::min(Skin, (Body.max.y - Body.min.y) * 0.25f);
		Corridor.max.z = Front + Distance + Skin;
		Fbox WorldBounds;
		WorldBounds.xform(Corridor, SweepToWorld);

		float Nearest = flt_max;
		CDB::COLLIDER Collider;
#ifdef IXRAY_TRACE
		if (g_TraceRecorder.HasChannel(Trace::ChannelCpu))
		{
			static_cast<CLevel&>(Victim.OwningLevel()).CarTrace.OtherBoxes.fetch_add(1, std::memory_order_relaxed);
		}
#endif
		Collider.box_query(Victim.OwningLevel().ObjectSpace, WorldBounds);
		for (const CDB::RESULT& Hit : Collider.r_vec())
		{
			const auto& Triangle = Hit.model->get_tris()[Hit.tris_id];
			if (GMLib.GetMaterialByIdx(Triangle.material)->Flags.test(SGameMtl::flPassable))
			{
				continue;
			}
			Fmatrix ToSweep;
			ToSweep.mul_43(WorldToSweep, Hit.ModelWorldTransform);
			Fvector Points[3];
			for (int I = 0; I < 3; ++I)
			{
				ToSweep.transform_tiny(Points[I], Hit.model->get_verts()[Triangle.verts[I]]);
			}
			// Resting on the floor or backing away from a surface already touching
			// the body should not cancel horizontal travel. Ignore winding order.
			if (Body.intersectTri(Points))
			{
				Fvector Normal, Center;
				Normal.mknormal_non_normalized(Points[0], Points[1], Points[2]);
				Body.getcenter(Center);
				if (Normal.z * Normal.dotproduct(Center - Points[0]) >= 0.f)
				{
					continue;
				}
			}
			Corridor.FindContactsClipping(Points, [](const Fvector& Point, void* Context)
			{
				float& Depth = *static_cast<float*>(Context);
				Depth = std::min(Depth, Point.z);
			}, &Nearest);
		}

		// Dynamic obstacles use the bounds of each physical element (e.g. an open
		// door). This is a read-only query; the car and the victim never block it.
		xr_vector<ISpatialShared> Candidates;
		if (Victim.SpatialComponent && Victim.SpatialComponent->space)
		{
			Victim.SpatialComponent->space->q_box(Candidates, 0, ESPATIAL_TYPE::COLLIDEABLE, WorldBounds);
		}
		for (const auto& Candidate : Candidates)
		{
			CObject* Object = Candidate->dcast_CObject();
			if (!Object || Object->ID() == CarID || Object == &Victim || Object->H_Parent() || Object->getDestroy())
			{
				continue;
			}
			auto* Holder = Object->cast_physics_shell_holder();
			CPhysicsShell* Shell = Holder ? Holder->PPhysicsShell() : nullptr;
			if (!Shell || !Shell->isActive() || Shell->IsCollisionDisabled())
			{
				continue;
			}
			for (u16 I = 0; I < Shell->get_ElementsNumber(); ++I)
			{
				const CPhysicsElement* Element = Shell->get_ElementByStoreOrder(I);
				if (!Element || !Element->isActive() || !Element->numberOfGeoms())
				{
					continue;
				}
				Fvector Size, Center;
				get_box(Element, SweepToWorld, Size, Center);
				WorldToSweep.transform_tiny(Center);
				Fbox Obstacle;
				Obstacle.setb(Center, Size.mul(0.5f));
				if (Corridor.intersect(Obstacle))
				{
					Nearest = std::min(Nearest, Obstacle.min.z);
				}
			}
		}
		return std::clamp(Nearest - Front - Skin, 0.f, Distance);
	}
}

SRagdollImpact CCar::CaptureRagdollImpact() const
{
	if (!m_pPhysicsShell || !m_pPhysicsShell->get_ElementsNumber())
	{
		return {};
	}
	CPhysicsElement* Chassis = m_pPhysicsShell->get_ElementByStoreOrder(0);
	if (!Chassis || !Chassis->isActive())
	{
		return {};
	}
	SRagdollImpact Impact;
	Impact.SourceID = ID();
	Fvector Velocity;
	Chassis->get_LinearVel(Velocity);
	Impact.SourceSpeed = Velocity.magnitude();
	if (m_ram_corpse_speed_factor > 0.f)
	{
		Impact.LaunchSpeed = Impact.SourceSpeed * m_ram_corpse_speed_factor;
	}
	Impact.MotionDirection = Velocity;
	const float HorizontalSpeed = CarCorpsePlacement::NormalizeHorizontal(Impact.MotionDirection);
	Impact.TravelDistance = HorizontalSpeed * 3.6f * 0.01f * RamCorpseTeleportFactor;
	if (!Impact.LaunchSpeed && Impact.TravelDistance == 0.f)
	{
		return Impact;
	}
	if (HorizontalSpeed == 0.f)
	{
		// A purely vertical hit also has a speed. If the centers coincide, use the chassis heading.
		Fmatrix Form;
		Chassis->GetGlobalTransformDynamic(&Form);
		Impact.MotionDirection = Form.k;
		if (CarCorpsePlacement::NormalizeHorizontal(Impact.MotionDirection) == 0.f)
		{
			Impact.MotionDirection.set(0.f, 0.f, 1.f);
		}
	}
	if (Chassis->has_geoms())
	{
		Fvector Size;
		get_box(Chassis, Fidentity, Size, Impact.Center);
	}
	else
	{
		// Some models have a placeholder root. Do not query the whole shell:
		// detached or deactivated doors no longer have live collision geometry.
		Chassis->GetGlobalPositionDynamic(&Impact.Center);
	}
	return Impact;
}

CarCorpsePlacement::SPlacement CarCorpsePlacement::Calculate(const SRagdollImpact& Impact, const CEntityAlive& Victim, IKinematics& Pose)
{
	SPlacement Result;
	if (!Impact.LaunchSpeed && Impact.TravelDistance == 0.f)
	{
		return Result;
	}
	Fbox Bounds = PosedBounds(Pose, Victim.XFORM());
	const bool HasBounds = Bounds.is_valid();
	Fmatrix SweepToWorld = Fidentity;
	if (HasBounds)
	{
		Bounds.getcenter(SweepToWorld.c);
	}
	else
	{
		SweepToWorld.c = Victim.Position();
	}
	Fvector& Direction = SweepToWorld.k;
	Direction.sub(SweepToWorld.c, Impact.Center);
	if (NormalizeHorizontal(Direction) == 0.f)
	{
		Direction = Impact.MotionDirection;
	}
	if (Impact.LaunchSpeed)
	{
		Result.LaunchVelocity = Fvector().mul(Direction, *Impact.LaunchSpeed);
		if (rs_car_damage_debug)
		{
			Msg("[car-ragdoll-dir] obj=%s car_id=%u car_xz=(%.6f, %.6f) body_xz=(%.6f, %.6f) dir_xz=(%.6f, %.6f)", Victim.cName().c_str(), u32(Impact.SourceID), Impact.Center.x, Impact.Center.z, SweepToWorld.c.x, SweepToWorld.c.z, Direction.x, Direction.z);
		}
	}
	float Distance = Impact.TravelDistance;
	if (Distance <= 0.f || !std::isfinite(Distance) || !HasBounds)
	{
		return Result;
	}
	// A large configured factor must not place any part of the pose beyond
	// the level or produce an unbounded broad-phase query.
	const Fbox& LevelBounds = Victim.OwningLevel().ObjectSpace.GetBoundingVolume();
	for (int Axis : {0, 2})
	{
		if (Direction[Axis] > 0.f)
		{
			Distance = std::min(Distance, (LevelBounds.max[Axis] - Bounds.max[Axis]) / Direction[Axis]);
		}
		else if (Direction[Axis] < 0.f)
		{
			Distance = std::min(Distance, (LevelBounds.min[Axis] - Bounds.min[Axis]) / Direction[Axis]);
		}
	}
	if (Distance <= 0.f)
	{
		return Result;
	}
	SweepToWorld.i.set(Direction.z, 0.f, -Direction.x);
	Fmatrix WorldToSweep;
	WorldToSweep.invert(SweepToWorld);
	Fmatrix ModelToSweep;
	ModelToSweep.mul_43(WorldToSweep, Victim.XFORM());
	const Fbox Body = PosedBounds(Pose, ModelToSweep);
	Result.Offset.mul(Direction, ClipTravel(Impact.SourceID, Victim, SweepToWorld, WorldToSweep, Body, Distance));
	return Result;
}

void CarCorpsePlacement::ApplyLaunchVelocity(CPhysicsShell& Shell, const Fvector& Velocity)
{
	Shell.Enable();
	for (u16 I = 0; I < Shell.get_ElementsNumber(); ++I)
	{
		Shell.get_ElementByStoreOrder(I)->SetLaunchVelocity(Velocity);
	}
	if (rs_car_damage_debug && Shell.get_ElementsNumber())
	{
		auto* Root = Shell.get_ElementByStoreOrder(0);
		const auto* Owner = Root->PhysicsRefObject();
		Fvector Actual;
		Root->get_LinearVel(Actual);
		Msg("[car-ragdoll] obj=%s launch=%.3f m/s actual=%.3f m/s velocity=(%.3f, %.3f, %.3f)", Owner ? Owner->ObjectName() : "?", Velocity.magnitude(), Actual.magnitude(), Actual.x, Actual.y, Actual.z);
	}
}
