#include "StdAfx.h"

#include "entity_alive.h"
#include "Level.h"
collide::rq_result GetPickResult(Fvector pos, Fvector dir, float range, CObject* ignore);
#ifdef DEBUG
#include "ode_include.h"
#include "../xrEngine/StatGraph.h"
#include "PHDebug.h"
#endif
#include "alife_space.h"
#include "Hit.h"
#include "PHDestroyable.h"
#include "Vehicles/Car/Car.h"
#include "../Include/xrRender/Kinematics.h"
#include "ExtendedGeom.h"
#include "MathUtilsOde.h"
#include <cmath>

// A wheel with zero health keeps its suspension but loses half of its grip.
constexpr float BrokenWheelGripFactor = 0.5f;
constexpr float BrokenWheelSpringFactor = 10.f;
// Longer jumps between consecutive ground probes are treated as a teleport
// or a surface change and start a fresh tire trail mark instead of stretching.
constexpr float MaxTireTrailStepDistance = 4.f;
// Queue one trail mark per this much simulated time instead of one per physics
// step. At 150 Hz every third step is used, so changing ph_frequency no longer
// changes the mark spacing and the stretched trail shape.
constexpr float TireTrailSampleInterval = 0.02f;
constexpr float MaxTireTrailGap = 0.02f;
constexpr float TireTrailGroundTolerance = 0.005f;

// A broken wheel also rolls a little worse on every surface: the surface
// flotation factor is multiplied by this value, so the drag of an already
// heavy surface grows with it too. Liquid contacts are skipped: the water
// drag comes from CCar::UpdateWaterDrag(), and their contact override is
// deliberately kept at 1 to avoid applying it twice.
constexpr float BrokenWheelFlotationScale = 0.98f;

// Centre of the wheel collision shape in bone space. The physics body origin
// is not usable for this: it is placed at the configured centre of mass
// (bind_mass_pos), which can be offset from the wheel. The shape centre is
// independent of the mass setup.
static bool GetWheelShapeCenter(const SBoneShape& shape, Fvector& center)
{
	switch (shape.type)
	{
	case SBoneShape::stBox:
		center.set(shape.box.m_translate);
		return true;
	case SBoneShape::stSphere:
		center.set(shape.sphere.P);
		return true;
	case SBoneShape::stCylinder:
		center.set(shape.cylinder.m_center);
		return true;
	default:
		return false;
	}
}

#if defined(DEBUG) || defined(DEBUG_DRAW)
extern bool rs_car_anti_gravity;
#endif

CCar::SWheel::SWheelCollisionParams::SWheelCollisionParams()
{
		spring_factor								=1.0f	;
		damping_factor								=1.0f	;
		mu_factor									=1.0f	;
		surface_friction							=1.0f	;
		surface_flotation							=1.0f	;
		surface_material							=nullptr;
		friction_slip_factor						=1.0f	;
		friction2_slip_factor						=1.0f	;
		friction_nitro_factor						=1.0f	;
		current_friction_factor						=1.0f	;
		current_friction2_factor					=1.0f	;
		friction_rain_factor						=1.0f	;
		break_start									=0.f	;
		last_contact_time							=0		;
		contact_position.set(0.f, 0.f, 0.f);
		contact_step = u64(-1);
		contact_count = 0;
		slide = false;
		was_slide = false;
		buxe = false;
		was_buxe = false;
		diff_slip = 0.f;
		breaking = false;
		breaking_abs = false;
		traction = false;
		pwheel = NULL;
}

namespace
{
	int SelectTirePlane(const IKinematics::TireContacts& Contacts, const float (&Depths)[2],
		const Fvector& Axis, const Fvector& Normal, float Depth)
	{
		// Accept the tread against a curb, but not the end cap rubbing along a wall.
		if (!(Normal.y >= -0.05f && std::abs(Axis.dotproduct(Normal)) < 0.8f && Depth >= 0.f && std::isfinite(Depth)))
		{
			return -1;
		}

		// Group triangles within 15 degrees. Only the deepest point defines each plane.
		constexpr float SameFace = 0.9659258f;
		const Fvector& First = Contacts.Planes[0].Normal;
		const Fvector& Second = Contacts.Planes[1].Normal;
		const float A = First.dotproduct(Normal);
		const float B = Second.dotproduct(Normal);
		if (std::max(A, B) >= SameFace)
		{
			const int Slot = A >= B ? 0 : 1;
			return Depth > Depths[Slot] ? Slot : -1;
		}
		if (Depths[0] < 0.f)
		{
			return 0;
		}
		if (Depths[1] < 0.f)
		{
			return 1;
		}

		// Retain the most upright support and the deepest remaining obstacle.
		if (Normal.y > First.y)
		{
			return Depths[0] < Depths[1] ? 0 : 1;
		}
		return Depth > Depths[1] ? 1 : -1;
	}
}

void CCar::SWheel::RecordTireContact(u64 Step, u32 Generation, const Fvector& Normal, float Depth)
{
	if (Tire.Step != Step || Tire.Contacts.Generation != Generation)
	{
		Tire.Step = Step;
		Tire.Contacts = IKinematics::TireContacts{ Generation };
		Tire.Depth[0] = Tire.Depth[1] = -1.f;
		collision_element->XFORM().transform_dir(Tire.Axis, Tire.LocalAxis);
	}

	const int Slot = SelectTirePlane(Tire.Contacts, Tire.Depth, Tire.Axis, Normal, Depth);
	if (Slot < 0)
	{
		return;
	}

	// The reported point may lie on either shape. Reconstruct the plane from
	// the cylinder support before the solver moves the wheel.
	float Low, High;
	collision_element->get_Extensions(Normal, 0.f, Low, High);
	if (!(Low < High && std::isfinite(Low + Depth)))
	{
		return;
	}
	auto& Planes = Tire.Contacts.Planes;
	Planes[Slot] = { Normal, Low + Depth };
	Tire.Depth[Slot] = Depth;
	if (Planes[1].Normal.y > Planes[0].Normal.y && Tire.Depth[1] >= 0.f)
	{
		std::swap(Planes[0], Planes[1]);
		std::swap(Tire.Depth[0], Tire.Depth[1]);
	}
}

#ifndef IXRAY_PHYSICS_BOX3D
namespace
{
	float LockedWheelGrip(float RoadSpeed, float RimSpeed, float LateralFactor, float LockFactor)
	{
		// The lock flag comes from the previous step. Ignore it after the wheel catches up.
		if (LockFactor >= 1.f || !std::isfinite(RoadSpeed) || !std::isfinite(RimSpeed) || RimSpeed >= RoadSpeed)
		{
			return LateralFactor;
		}

		const float SlipSpeed = RoadSpeed - RimSpeed;
		constexpr float ReferenceSlip = 0.20f;
		constexpr float MinSpeed = 5.f;
		constexpr float DeadZone = 0.05f;
		const float Ratio = std::max(0.f, SlipSpeed - DeadZone) / (std::max(MinSpeed, RoadSpeed) - DeadZone);
		const float K = Ratio / ReferenceSlip;
		// Normalize the old curve so full lock reaches the configured factor.
		constexpr float FullLockGrip = 0.196116135f; // 1 / sqrt(1 + 1 / 0.2^2)
		const float Curve = 1.f / std::sqrt(1.f + K * K);
		const float Weight = std::clamp((Curve - FullLockGrip) / (1.f - FullLockGrip), 0.f, 1.f);
		const float Remaining = LockFactor + (1.f - LockFactor) * Weight;
		// Keep the stronger reduction instead of multiplying the two losses.
		return std::min(LateralFactor, std::max(1.f, LateralFactor) * Remaining);
	}

	void ScaleWheelContact(CPHContact& Contact, float Spring, float Damping, bool Independent, bool Broken)
	{
		if (Independent)
		{
			Contact.ScaleSpringDamping(Broken ? Spring * BrokenWheelSpringFactor : Spring, Damping);
			return;
		}

		// Old wheel configs were tuned with CFM passed as both outputs of
		// MulSprDmp. Reproduce the two CFM multiplications without aliasing ERP.
		auto& Cfm = Contact.Native().surface.soft_cfm;
		const float Denominator = Spring * Cfm + Damping * (1.f - Cfm);
		if (Spring <= 0.f || Damping < 0.f || !(Denominator > 0.f) || !std::isfinite(Denominator))
		{
			return;
		}
		const float Factor = 1.f / Denominator;
		const float Result = (Cfm * Factor) * (Factor * Spring);
		if (Result > 0.f && std::isfinite(Result))
		{
			Cfm = Result;
			// Scale the resulting stiffness only. Raising the legacy input would soften the tire.
			if (Broken)
			{
				Contact.ScaleSpringDamping(BrokenWheelSpringFactor, 1.f);
			}
		}
	}
}

#if defined(IXRAY_UNIT_TEST) && !defined(IXRAY_PHYSICS_BOX3D)
bool ValidateWheelContactForTest()
{
	const Fvector Axle(1.f, 0.f, 0.f);
	const Fvector Road(0.f, 1.f, 0.f);
	const Fvector Edge(0.f, 0.8f, -0.6f);
	const Fvector Wall(0.f, 0.f, -1.f);
	IKinematics::TireContacts Contacts{};
	float Depths[2] = { -1.f, -1.f };
	auto Select = [&](const Fvector& Normal, float Depth)
	{
		return SelectTirePlane(Contacts, Depths, Axle, Normal, Depth);
	};
	if (Select(Road, 0.02f) != 0 || Select(Wall, 0.01f) != 0 || Select(Axle, 0.1f) != -1)
	{
		return false;
	}
	Contacts.Planes[0].Normal = Road;
	Depths[0] = 0.02f;
	if (Select(Edge, 0.01f) != 1 || Select(Wall, 0.01f) != 1 ||
		Select({ 0.f, 0.995f, -0.099875f }, 0.01f) != -1 || Select(Road, 0.03f) != 0)
	{
		return false;
	}
	Contacts.Planes[1].Normal = Edge;
	Depths[1] = 0.01f;
	if (Select(Wall, 0.03f) != 1 || Select(Edge, 0.005f) != -1 || Select(Road, -0.01f) != -1)
	{
		return false;
	}

	const float Partial = LockedWheelGrip(20.f, 16.f, 1.f, 0.2f);
	if (!(Partial > 0.70f && Partial < 0.72f) ||
		std::abs(LockedWheelGrip(20.f, 0.f, 1.f, 0.4f) - 0.4f) > 1.e-5f ||
		LockedWheelGrip(20.f, 0.f, 0.8f, 1.f) != 0.8f ||
		LockedWheelGrip(20.f, 0.f, 1.f, 0.f) > 1.e-5f ||
		LockedWheelGrip(20.f, 16.f, 0.5f, 0.2f) != 0.5f ||
		LockedWheelGrip(20.f, 25.f, 1.f, 0.2f) != 1.f ||
		LockedWheelGrip(0.01f, 0.f, 1.f, 0.2f) != 1.f)
	{
		return false;
	}

	for (float Step : { 0.02f, 0.01f })
	{
		constexpr float Stiffness = 38400000.f;
		constexpr float Damping = 800000.f;
		dContact Base{};
		Base.surface.soft_cfm = 1.f / (Step * Stiffness + Damping);
		Base.surface.soft_erp = Step * Stiffness * Base.surface.soft_cfm;
		auto Scale = [&](float SpringFactor, float DampingFactor, bool Independent, bool Broken = false)
		{
			dContact Native = Base;
			CPHContact Contact(Native);
			ScaleWheelContact(Contact, SpringFactor, DampingFactor, Independent, Broken);
			return Native.surface;
		};

		// Different factors must change the two physical quantities independently.
		const auto Scaled = Scale(0.5f, 2.f, true);
		const float ExpectedCfm = 1.f / (Step * Stiffness * 0.5f + Damping * 2.f);
		const float ExpectedErp = Step * Stiffness * 0.5f * ExpectedCfm;
		if (!(std::abs(Scaled.soft_cfm / ExpectedCfm - 1.f) < 1.e-5f && std::abs(Scaled.soft_erp - ExpectedErp) < 1.e-5f))
		{
			return false;
		}

		for (float OldDamping : { 0.15f, 0.2f, 0.25f })
		{
			const auto Legacy = Scale(1.f, OldDamping, false);
			const float Factor = OldDamping * OldDamping;
			const auto Migrated = Scale(Factor, Factor, true);
			if (!(Legacy.soft_erp == Base.surface.soft_erp && std::abs(Migrated.soft_erp - Legacy.soft_erp) < 1.e-5f &&
				std::abs(Migrated.soft_cfm / Legacy.soft_cfm - 1.f) < 2.e-5f))
			{
				return false;
			}
		}
		for (bool Independent : { false, true })
		{
			const float SpringFactor = Independent ? 0.04f : 1.f;
			const float DampingFactor = Independent ? 0.04f : 0.2f;
			const auto Intact = Scale(SpringFactor, DampingFactor, Independent);
			const auto Broken = Scale(SpringFactor, DampingFactor, Independent, true);
			const float Ratio = Intact.soft_cfm / Broken.soft_cfm;
			const float SpringRatio = Ratio * Broken.soft_erp / Intact.soft_erp;
			const float DampingRatio = Ratio * (1.f - Broken.soft_erp) / (1.f - Intact.soft_erp);
			if (!(std::abs(SpringRatio - 10.f) < 1.e-4f && std::abs(DampingRatio - 1.f) < 1.e-4f))
			{
				return false;
			}
		}
		const auto Invalid = Scale(0.f, 0.f, true);
		if (Invalid.soft_cfm != Base.surface.soft_cfm || Invalid.soft_erp != Base.surface.soft_erp)
		{
			return false;
		}
	}
	return true;
}
#endif

#endif

IC void CCar::SWheel::applywheelCollisionParams(bool OwnerIsFirst,bool& do_colide,CPHContact& cphc,SGameMtl* material_1,SGameMtl* material_2)
{
	if(cphc.HasObjectCallback(OwnerIsFirst, WheellCollisionCallback))
	{
		SWheelCollisionParams	&cp	=		*((SWheelCollisionParams*)(cphc.GetCallbackData(OwnerIsFirst)))	;
		float Mu = 0.f;
		float Mu2 = 0.f;
		Fvector contact_normal = cphc.GetNormal();
		const bool ContactNormalValid = safe_normalize(contact_normal);

		Fvector fdir{};
		if (cp.pwheel->car->b_awd && cp.pwheel->car->e_state_drive == drive)
		{
			// Legacy AWD-in-gear direction.
			Fvector wheel_bind_i;
			cp.pwheel->car->XFORM().transform_dir(wheel_bind_i, cp.pwheel->car->bones_bind_forms[cp.pwheel->bone_id].i);
			fdir.crossproduct(cp.pwheel->joint->PSecond_element()->XFORM().k, wheel_bind_i);
		}
		else
		{
			fdir.set(cp.pwheel->car->XFORM().k);
		}

		// ODE expects fdir1 to be a unit tangent to the contact plane. The legacy
		// car/wheel axes are not tangent on slopes; using them as-is makes the
		// friction rows degenerate and can trigger an LCP solver warning on the
		// first wheel contact after a car is spawned.
		if (ContactNormalValid)
		{
			fdir.mad(contact_normal, -contact_normal.dotproduct(fdir));
			if (!safe_normalize(fdir))
			{
				fdir = cp.pwheel->car->XFORM().i;
				fdir.mad(contact_normal, -contact_normal.dotproduct(fdir));
				if (!safe_normalize(fdir))
				{
					fdir.crossproduct(contact_normal, cp.pwheel->car->XFORM().j);
					if (!safe_normalize(fdir))
					{
						const Fvector axis = std::abs(contact_normal.x) < 0.9f ? Fvector().set(1.f, 0.f, 0.f) : Fvector().set(0.f, 1.f, 0.f);
						fdir.crossproduct(contact_normal, axis);
						safe_normalize(fdir);
					}
				}
			}
		}
		else
		{
			safe_normalize(fdir);
		}

		if (!(cp.buxe || cp.breaking || cp.slide))
			cp.pwheel->tire_particle_scale = cp.pwheel->tire_particle_scale + (cp.pwheel->tire_particle_scale_min - cp.pwheel->tire_particle_scale) * 2.f * 0.4f * fixed_step;
		else
			if (cp.buxe)
				cp.pwheel->tire_particle_scale = cp.pwheel->tire_particle_scale + (cp.pwheel->tire_particle_scale_max - cp.pwheel->tire_particle_scale) * 0.4f * fixed_step;
			else
				cp.pwheel->tire_particle_scale = cp.pwheel->tire_particle_scale + (cp.pwheel->tire_particle_scale_max - cp.pwheel->tire_particle_scale) * 0.5f * 0.4f * fixed_step;

		SGameMtl* SurfaceMaterial = OwnerIsFirst ? material_2 : material_1;
		cp.surface_material = SurfaceMaterial;
		cp.surface_flotation = SurfaceMaterial ? SurfaceMaterial->fFlotationFactor : 1.f;

		float MaterialFriction = 1.f;
		if (material_1)
			MaterialFriction *= material_1->fPHFriction;
		if (material_2)
			MaterialFriction *= material_2->fPHFriction;
		cp.surface_friction = MaterialFriction;

		const bool LiquidSurface = SurfaceMaterial && SurfaceMaterial->Flags.test(SGameMtl::flLiquid);
		if (LiquidSurface)
		{
			// Water drag is applied by CCar::UpdateWaterDrag() from the wheel
			// immersion, including the gradual factor for a wheel that only
			// touches the surface. Do not add the full per-surface flotation
			// from vehicles.ltx as a contact override.
			cp.surface_flotation = 1.f;
			cphc.SetFlotation(OwnerIsFirst, SurfaceMaterial, 1.f);
			if (cp.pwheel)
			{
				// The down-ray probe in UpdateWaterDrag() refreshes this on the
				// same step, but a wheel touching the surface must not use rain
				// friction for its other contacts.
				cp.pwheel->InWater = true;
				if (cp.pwheel->car)
					cp.pwheel->car->WheelsInWater = true;
			}
		}

		const bool LevelContact = (cphc.GetObject(!OwnerIsFirst) == nullptr);
		const SSurfaceParams* Params = (LevelContact && cp.pwheel && cp.pwheel->car) ? cp.pwheel->car->FindSurfaceParams(SurfaceMaterial) : nullptr;
		if (Params)
		{
			if (Params->HasFriction)
			{
				MaterialFriction = Params->Friction;
				cp.surface_friction = Params->Friction;
			}
			if (Params->HasFlotation && !LiquidSurface)
			{
				cp.surface_flotation = Params->Flotation;
				cphc.SetFlotation(OwnerIsFirst, SurfaceMaterial, Params->Flotation);
			}
		}

		// A broken wheel drags on every surface. This is a multiplier on the
		// flotation factor that is already in effect for this contact (the
		// material value or the car surface override), so a draggier surface
		// stays proportionally draggier. The per-body effector merges contacts
		// by the strongest drag, and min(f * k) == k * min(f), so the result
		// is exactly the multiplied factor even with several contacts.
		if (cp.pwheel && cp.pwheel->IsBroken() && !LiquidSurface)
		{
			cp.surface_flotation *= BrokenWheelFlotationScale;
			cphc.SetFlotation(OwnerIsFirst, SurfaceMaterial, cp.surface_flotation);
		}

		Mu							=		MaterialFriction								;
		Mu							*=		cp.mu_factor									;
		if (material_2 || !material_1)
		{
			// Rain only wets the tire. A wheel touching or submerged in water
			// is already handled by the water drag and must keep its grip.
			const bool WheelInWater = LiquidSurface || (cp.pwheel && cp.pwheel->InWater);
			if (!WheelInWater)
				Mu						*=		cp.friction_rain_factor;
			Mu							*=		cp.friction_nitro_factor;
		}
		bool TrackSupport = false;
		if (cp.pwheel->car && cp.pwheel && material_2 && material_1 && !material_2->Flags.test(SGameMtl::flPassable) && !material_1->Flags.test(SGameMtl::flPassable))
		{
			cp.pwheel->car->m_last_contact_time = Device.dwTimeGlobal;
			cp.pwheel->car->mb_traction = true;
			cp.last_contact_time = Device.dwTimeGlobal;
			cp.traction = true;

			// A curb can deform the tread without being ground for tracks or grass.
			const Fvector& ContactNormal = cphc.GetNormal();
			if (LevelContact && !LiquidSurface && do_colide && ContactNormalValid && cp.pwheel->collision_element)
			{
				if (const u32 Generation = cp.pwheel->Tire.GetGeneration())
				{
					Fvector Support = contact_normal;
					if (!OwnerIsFirst)
					{
						Support.invert();
					}
					cp.pwheel->RecordTireContact(physics_world()->StepsNum(), Generation, Support, cphc.GetDepth());
				}
			}

			const bool GroundContact = LevelContact && !LiquidSurface && fabsf(ContactNormal.y) >= 0.25f;
			if (GroundContact)
			{
				const u64 Step = physics_world()->StepsNum();
				if (do_colide)
				{
					cp.pwheel->car->TireGroundStep = Step;
					TrackSupport = cp.pwheel->car->TrackTurnAssist && ContactNormalValid;
				}
				if (cp.contact_step != Step)
				{
					cp.contact_step = Step;
					cp.contact_position.set(0.f, 0.f, 0.f);
					cp.contact_count = 0;
				}
				cp.contact_position.add(cphc.GetPosition());
				++cp.contact_count;
			}

			cp.pwheel->Play(cphc.GetPosition(), material_1->GetID(), material_2->GetID(), !!(cp.buxe || cp.breaking || cp.slide), GroundContact && do_colide);
		}

		if (!cp.pwheel->steer_wheel)
		{
			//if(vel_current > 0.f && vel_total > 0.f && _abs(dJointGetHinge2Param(cp.pwheel->joint->GetDJoint(), dParamVel2)) > 5.0f)

			Mu2 = cp.pwheel->car->m_friction2_nonsteering_wheels * Mu;//если ведущее то 2 направления трения одно в направлении колеса другое по направлению движения
		}
		else
		{
			Mu2 = cp.pwheel->car->m_friction2_steering_wheels * Mu;
			constexpr float MinHandbrakeBoostSpeedKmh = 5.f;
			if (cp.pwheel->car->brp && (cp.pwheel->wheel_state == wheel_left || cp.pwheel->wheel_state == wheel_right) &&
				cp.pwheel->car->GetSpeedKmH() > MinHandbrakeBoostSpeedKmh)
			{
				Mu2 *= cp.pwheel->car->m_friction2_brp_boost;
			}
		}

		Mu *= cp.friction_slip_factor;
		float LateralFactor = cp.friction2_slip_factor;
#ifndef IXRAY_PHYSICS_BOX3D
		const float LockFactor = cp.pwheel->car->Friction2LockFactor;
		if (!cp.pwheel->steer_wheel && LockFactor < 1.f &&
			cp.breaking && ContactNormalValid && !LiquidSurface && Mu > 0.f && Mu2 > 0.f)
		{
			Fvector Velocity;
			cp.pwheel->joint->PSecond_element()->get_LinearVel(Velocity);
			const float RimSpeed = cp.pwheel->GetSurfaceSpeed();
			LateralFactor = LockedWheelGrip(Velocity.magnitude(), RimSpeed, LateralFactor, LockFactor);
		}
#endif
		Mu2 *= LateralFactor;

#if defined(DEBUG) || defined(DEBUG_DRAW)
		if (!rs_car_anti_gravity)
		{
			// Without anti-gravity the car is twice as heavy; halve the tire
			// grip so the debug test reflects the increased load.
			Mu *= 0.5f;
			Mu2 *= 0.5f;
		}
#endif

		const bool Broken = cp.pwheel->IsBroken();
		if (Broken)
		{
			Mu *= BrokenWheelGripFactor;
			Mu2 *= BrokenWheelGripFactor;
		}

		cp.current_friction_factor = Mu;
		if (TrackSupport)
		{
			// Count each roller once, even at triangle seams. Keep wall and water
			// contacts from overwriting its ground grip later in the same step.
			const u64 Step = cp.contact_step;
			const float Grip = std::max(0.f, Mu) * std::abs(contact_normal.y);
			cp.TrackGrip = cp.TrackGripStep == Step ? std::min(cp.TrackGrip, Grip) : Grip;
			cp.TrackGripStep = Step;
		}
		cp.current_friction2_factor = Mu2;
		cphc.SetDirectionalFriction(fdir, Mu, Mu2);
#ifdef IXRAY_PHYSICS_BOX3D
		cphc.ScaleSpringDamping(cp.spring_factor, cp.damping_factor);
#else
		ScaleWheelContact(cphc, cp.spring_factor, cp.damping_factor, cp.IndependentContactFactors, Broken);
#endif
	}
}

void  CCar::SWheel::WheellCollisionCallback(bool& do_colide,bool bo1,CPHContact& cphc,SGameMtl* material_1,SGameMtl* material_2)
{
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
	if (ph_console::CarCollisionDebug())
	{
		cphc.Observers[bo1] = CarCollisionDebug::Observe;
	}
#endif
#ifdef IXRAY_TRACE
	CTraceScope Scope("Car.WheelContact");
	if (g_TraceRecorder.HasChannel(Trace::ChannelCpu))
	{
		const auto* Params = static_cast<const SWheelCollisionParams*>(cphc.GetCallbackData(bo1));
		if (Params && Params->pwheel && Params->pwheel->car)
		{
			auto& Owner = static_cast<CLevel&>(Params->pwheel->car->OwningLevel());
			Owner.CarTrace.WheelContacts.fetch_add(1, std::memory_order_relaxed);
		}
	}
#endif
	// HACK: living mutants/NPCs currently ignore the real rolling wheel because
	// a character can otherwise grab it and drag the whole car through its
	// joint. TODO: replace this with a proper character wheel blocker later.
	// Actor is kept unchanged.
	CPhysicsShellHolder* Other = smart_cast<CPhysicsShellHolder*>(cphc.GetObject(!bo1));
	if (Other != nullptr && Other->cast_actor() == nullptr)
	{
		CEntityAlive* Alive = Other->cast_entity_alive();
		if (Alive != nullptr && Alive->g_Alive())
		{
			do_colide = false;
			return;
		}
	}

	applywheelCollisionParams		(true,do_colide,cphc,material_1,material_2)						;
	applywheelCollisionParams		(false,do_colide,cphc,material_1,material_2)						;
}
/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
bool CCar::WheelHit(float P,s16 element,ALife::EHitType hit_type)
{
	xr_map   <u16,SWheel>::iterator i=m_wheels_map.find(element);
	if(i!=m_wheels_map.end())
	{
		i->second.Hit(P);
		return true;
	}
	else return false;
}
void CCar::SWheel::Init()
{
	if(inited) return;
	GroundProbeStep = u64(-1);
	ResetTireTrail();
	BONE_P_PAIR_CIT bone= car->bone_map.find(bone_id);
	R_ASSERT2(bone->second.element,"No Element was created for wheel. Check collision is set");
	CPhysicsElement	*e=bone->second.element	;
	CPhysicsJoint	*j=bone->second.joint	;
	collision_element=e;
	collision_radius=e->getRadius();
	R_ASSERT2(j,"No wheel joint was set for a wheel");
	joint=j;
	joint->SetBackRef(&joint);
	R_ASSERT2(joint->IsWheelJoint(),"No wheel join was set for a wheel, only wheel-joint valid!!!");
	// Remember the axis1 limits from the model before any damage logic widens
	// them. Non-steering wheels use these to build the second play band.
	axis1_lo_stop = joint->GetNativeParam(CPhysicsJoint::EParam::LoStop, 0);
	axis1_hi_stop = joint->GetNativeParam(CPhysicsJoint::EParam::HiStop, 0);
	ApplyDriveAxisVelTorque(0.f,0.f);
	e->add_ObjectContactCallback(WheellCollisionCallback);
	e->set_ContactCallback(NULL);
	e->set_CallbackData((void*)&collision_params);
	e->set_DynamicLimits(default_l_limit, default_w_limit * 100.f);
	e->SetAirResistance(0.0f, 0.0f);
	if (SuspensionFreeDroop > 0.f)
	{
		const float End = SuspensionFreeDroop * GetDroopAxisSign();
		if (End == 0.f || !joint->SetSuspensionFreeDroop(End))
		{
			SuspensionFreeDroop = 0.f;
		}
	}
	// Compression is opposite to droop, including mirrored wheel bones.
	if (SuspensionBumpLimit > 0.f)
	{
		const float BumpEnd = -GetDroopAxisSign() * SuspensionBumpLimit;
		if (BumpEnd == 0.f || !joint->SetSuspensionBumpLimit(BumpEnd))
		{
			SuspensionBumpLimit = 0.f;
		}
	}
	e->set_ApplyByGravity(WheelGravityOverride.value_or(SuspensionFreeDroop > 0.f));
	tire_particle_scale = 1.f;

	// The driving loop is cloned from the surface-specific sound in Play().
	inited=true;
	collision_params.pwheel = this;
	WheelFlags.set(eWheelType::wheel, TRUE);

	UpdateWheelSize();
	BindTireDeformation();
	UpdateAxisPlay();
	joint->GetJointSDfactors(spring_factor_default, damping_factor_default);
	spring_last = spring_factor_default;
	damping_last = damping_factor_default;
	spring_damping_scale = 1.f;
}

void CCar::SWheel::BindTireDeformation()
{
	Tire.ContactGeneration = nullptr;
	if (!Tire.Configured)
	{
		return;
	}
	IKinematics* Model = PKinematics(car->Visual());
	if (!Model || !(collision_radius > EPS) || !std::isfinite(collision_radius) || bone_id >= car->bones_bind_forms.size())
	{
		return;
	}

	const auto& Shape = Model->GetBoneData(bone_id).get_shape();
	if (Shape.type != SBoneShape::stCylinder)
	{
		return;
	}
	// The skinning matrix transforms bind-space vertices, including any visual axle tilt.
	const Fmatrix& Bind = car->bones_bind_forms[bone_id];
	IKinematics::TireShape Geometry;
	Bind.transform_tiny(Geometry.Center, Shape.cylinder.m_center);
	Bind.transform_dir(Geometry.Axis, Shape.cylinder.m_direction);
	if (!safe_normalize(Geometry.Axis))
	{
		return;
	}
	Tire.LocalAxis = Shape.cylinder.m_direction;
	Tire.LocalAxis.normalize_safe();
	Geometry.HalfWidth = 0.5f * Shape.cylinder.m_height;
	Geometry.RimRadius = collision_radius * Tire.RimFactor;
	Geometry.BulgeFactor = Tire.BulgeFactor;
	Tire.ContactGeneration = Model->BindTire(bone_id, Geometry);
}

void CCar::SWheel::Load(LPCSTR section)
{
	IKinematics		*K			=PKinematics(car->Visual())		;
	CInifile		*ini		=car->Definitions()				;
	VERIFY						(ini)							;

	suspension_distance = 0.0f;
	suspension_force_inc = 0.0f;
	suspension_spring_factor = 1.0f;
	suspension_damping_factor = 1.0f;
	suspension_inertia = 0.5f;
	broken_radius_factor = 1.f;
	broken_axis_play = 1.f;
	Tire = STireDeformation{};
	auto ReadTire = [&](const char* Section)
	{
		Tire.Configured = ini->read_if_exists<bool>(Section, "tire_deformation", Tire.Configured);
		Tire.RimFactor = ini->read_if_exists<float>(Section, "tire_rim_radius_factor", Tire.RimFactor);
		Tire.BulgeFactor = ini->read_if_exists<float>(Section, "tire_bulge_factor", Tire.BulgeFactor);
	};
	wheel_vel_factor = 1.f;
	wheel_trq_factor = 1.f;
	wheel_diff_power = 1.f;
	collision_params.IndependentContactFactors = ini->read_if_exists<bool>("wheels_params", "independent_contact_factors", false);

	if (ini->section_exist("wheels_params"))
	{
		ReadTire("wheels_params");
		collision_params.damping_factor = ini->read_if_exists<float>("wheels_params", "damping_factor", collision_params.damping_factor);
		collision_params.spring_factor = ini->read_if_exists<float>("wheels_params", "spring_factor", collision_params.spring_factor);
		collision_params.mu_factor = ini->read_if_exists<float>("wheels_params", "friction_factor", collision_params.mu_factor);
		suspension_distance = ini->read_if_exists<float>("wheels_params", "suspension_distance", suspension_distance);
		suspension_force_inc = ini->read_if_exists<float>("wheels_params", "suspension_force_inc", suspension_force_inc);
		suspension_inertia = ini->read_if_exists<float>("wheels_params", "suspension_inertia", suspension_inertia);
		suspension_spring_factor = ini->read_if_exists<float>("wheels_params", "suspension_spring_factor", suspension_spring_factor);
		suspension_damping_factor = ini->read_if_exists<float>("wheels_params", "suspension_damping_factor", suspension_damping_factor);
		broken_radius_factor = ini->read_if_exists<float>("wheels_params", "broken_radius_factor", broken_radius_factor);
		broken_axis_play = ini->read_if_exists<float>("wheels_params", "broken_axis_play", broken_axis_play);
		wheel_vel_factor = ini->read_if_exists<float>("wheels_params", "velocity_factor", wheel_vel_factor);
		wheel_trq_factor = ini->read_if_exists<float>("wheels_params", "torque_factor", wheel_trq_factor);
	}
	if(ini->section_exist(section))
	{
		ReadTire(section);
		collision_params.IndependentContactFactors = ini->read_if_exists<bool>(section, "independent_contact_factors", collision_params.IndependentContactFactors);
		collision_params.damping_factor	=ini->read_if_exists<float>(section,"damping_factor",collision_params.damping_factor);
		collision_params.spring_factor	=ini->read_if_exists<float>(section,"spring_factor",collision_params.spring_factor);
		collision_params.mu_factor		=ini->read_if_exists<float>(section,"friction_factor",collision_params.mu_factor);
		broken_radius_factor = ini->read_if_exists<float>(section, "broken_radius_factor", broken_radius_factor);
		broken_axis_play = ini->read_if_exists<float>(section, "broken_axis_play", broken_axis_play);
		wheel_vel_factor = ini->read_if_exists<float>(section, "velocity_factor", wheel_vel_factor);
		wheel_trq_factor = ini->read_if_exists<float>(section, "torque_factor", wheel_trq_factor);
		suspension_distance = ini->read_if_exists<float>(section, "suspension_distance", suspension_distance);
		suspension_force_inc = ini->read_if_exists<float>(section, "suspension_force_inc", suspension_force_inc);
		suspension_inertia = ini->read_if_exists<float>("wheels_params", "suspension_inertia", suspension_inertia);
		suspension_spring_factor = ini->read_if_exists<float>(section, "suspension_spring_factor", suspension_spring_factor);
		suspension_damping_factor = ini->read_if_exists<float>(section, "suspension_damping_factor", suspension_damping_factor);
	} 
	if (!ini->line_exist(section, "bind_position_add") && ini->line_exist("wheels_params", "bind_position_add"))
	{
		xr_vector<Fmatrix> BindGlobals;
		K->LL_GetBindTransform(BindGlobals);
		car->ApplyBindPositionAdd(K, BindGlobals, bone_id, ini->r_fvector3("wheels_params", "bind_position_add"));
	}
	if (!ini->line_exist(section, "bind_direction_add") && ini->line_exist("wheels_params", "bind_direction_add"))
		car->ApplyBindDirectionAdd(K, bone_id, ini->r_fvector3("wheels_params", "bind_direction_add"));
	clamp(suspension_inertia, 0.f, 1.f);
	SuspensionFreeDroop = ini->read_if_exists<float>("wheels_params", "suspension_free_droop", 0.f);
	SuspensionFreeDroop = ini->read_if_exists<float>(section, "suspension_free_droop", SuspensionFreeDroop);
	if (!std::isfinite(SuspensionFreeDroop) || SuspensionFreeDroop < 0.f)
	{
		SuspensionFreeDroop = 0.f;
	}
	SuspensionBumpLimit = ini->read_if_exists<float>("wheels_params", "suspension_bump_limit", 0.f);
	SuspensionBumpLimit = ini->read_if_exists<float>(section, "suspension_bump_limit", SuspensionBumpLimit);
	if (!std::isfinite(SuspensionBumpLimit) || SuspensionBumpLimit <= 0.f)
	{
		SuspensionBumpLimit = 0.f;
	}
	WheelGravityOverride.reset();
	bool Gravity;
	if (ini->r_bool_nullable(section, "wheel_gravity", Gravity) || ini->r_bool_nullable("wheels_params", "wheel_gravity", Gravity))
	{
		WheelGravityOverride = Gravity;
	}
	if (!std::isfinite(broken_radius_factor))
		broken_radius_factor = 1.f;
	clamp(broken_radius_factor, 0.1f, 1.f);
	// A tire mesh can be larger than its collision cylinder.
	if (!std::isfinite(Tire.RimFactor) || Tire.RimFactor < 0.f)
	{
		Tire.RimFactor = 0.55f;
	}
	Tire.BulgeFactor = std::isfinite(Tire.BulgeFactor) ? std::clamp(Tire.BulgeFactor, 0.f, 1.f) : 0.35f;
	// Keep the free play small: larger values let the axle flip past its
	// steering axis and destabilize the car.
	if (!std::isfinite(broken_axis_play))
		broken_axis_play = 1.f;
	clamp(broken_axis_play, 0.f, 10.f);
	tire_trail_wallmark_size = pSettings->read_if_exists<float>(car->cNameSect_str(), "tire_trail_wallmark_size", 0.15f);
	tire_trail_simulars_factor = pSettings->read_if_exists<float>(car->cNameSect_str(), "tire_trail_similars",  0.01f);
	tire_trail_wallmark_avlbl = pSettings->read_if_exists<bool>(car->cNameSect_str(), "tire_trails", true);
	tire_particle_scale_min = pSettings->read_if_exists<float>(car->cNameSect_str(), "tire_particle_scale_min", 1.f);
	tire_particle_scale_max = pSettings->read_if_exists<float>(car->cNameSect_str(), "tire_particle_scale_max", 3.f);
	// Tire audio is opt-in: configs that want the LA wheel sounds must set
	// tire_sounds explicitly, so stock/third-party cars stay silent.
	tire_sounds = pSettings->read_if_exists<bool>(car->cNameSect_str(), "tire_sounds", false);
}

float CCar::SWheel::GetDroopAxisSign() const
{
	// Axis 1 is wheel-bone +X. Orient it in model space, so mirroring the
	// wheel or spawning the car on its roof cannot exchange droop and bump.
	const float AxisY = car->bones_bind_forms[bone_id].i.y;
	if (std::abs(AxisY) <= EPS_S)
	{
		return 0.f;
	}
	return AxisY > 0.f ? -1.f : 1.f;
}

bool CCar::SWheel::IsWithinSavedWheelTravel(const Fvector& Position, const Fvector& SpawnPosition, float Tolerance) const
{
	Fvector Delta;
	Delta.sub(Position, SpawnPosition);
	if (SuspensionFreeDroop > 0.f)
	{
		// Keep the old corruption tolerance around the allowed segment only.
		const Fvector& Axis = car->bones_bind_forms[bone_id].i;
		const float Sign = GetDroopAxisSign();
		const float Along = clampr(Sign * Delta.dotproduct(Axis), 0.f, SuspensionFreeDroop);
		Delta.mad(Axis, -Sign * Along);
	}
	return Delta.magnitude() <= Tolerance;
}

void CCar::SWheel::UpdateSounds()
{
	BONE_P_PAIR_CIT bone = car->bone_map.find(bone_id);
	if (bone == car->bone_map.end())
		return;

	if (CPhysicsElement* element = bone->second.element)
	{
		if(tire_drive._p && tire_drive.is_playing())
			tire_drive.set_position(element->mXFORM.c);
		if (tire_drive_damaged._p && tire_drive_damaged.is_playing())
			tire_drive_damaged.set_position(element->mXFORM.c);
	}
}

void CCar::SWheel::UpdateTireDriveLoop(ref_sound& Drive, const ref_sound*& DriveSource, float& FrequencyFactor, const ref_sound* Sound, const Fvector& WheelCenter, float Volume, float Frequency, bool WheelStopped)
{
	if (Sound == nullptr || Sound->_p == nullptr)
	{
		// This state has no configured sound: stop the loop and forget the
		// source so a later state change clones from the right one.
		if (Drive._p)
		{
			Drive.stop();
			DriveSource = nullptr;
		}
		return;
	}

	if (!Drive._p || DriveSource != Sound)
	{
		Drive.destroy();
		Drive.clone(*Sound, st_Effect, sg_SourceType);
		DriveSource = Sound;
	}

	if (!Drive._p)
		return;

	if (WheelStopped || Volume < 0.01f)
	{
		// Do not keep a silent looped source alive at standstill.
		Drive.stop();
		return;
	}

	if (!Drive.is_playing())
	{
		// Roll a small random pitch offset for this run of the loop. The
		// wheel speed is recalculated every frame, so the offset only
		// detunes the loop instead of replacing the speed; a fresh start
		// picks a new one and the sample is not heard at an identical
		// pitch twice in a row.
		FrequencyFactor = ::Random.randF(0.93f, 1.07f);

		// The wheel loops belong to the car, like the engine and the doors,
		// so they must not be muffled by occluders. In deep water the ray
		// from the listener to a submerged wheel crosses the water surface;
		// without sm_NoOCC the water geometry would halve the loop volume
		// and the wheel would get quieter the deeper it sinks.
		Drive.play_at_pos(car, WheelCenter, sm_Looped | sm_NoOCC);
	}

	if (Drive.is_playing())
	{
		Drive.set_volume(Volume);
		Drive.set_frequency(Frequency * FrequencyFactor);
		Drive.set_position(WheelCenter);
	}
}

Fvector CCar::SWheel::TireProbeCenter(const Fmatrix& WheelTransform) const
{
	// The collision shape can be offset from the bone and the center of mass.
	Fvector Center = WheelTransform.c;
	if (IKinematics* Kinematics = smart_cast<IKinematics*>(car->Visual()))
	{
		Fvector Local;
		if (GetWheelShapeCenter(Kinematics->GetBoneData(bone_id).get_shape(), Local))
		{
			WheelTransform.transform_tiny(Center, Local);
		}
	}
	return Center;
}

void CCar::SWheel::ResetTireTrail()
{
	TireTrailStep = u64(-1);
	TireTrailElapsed = 0.f;
	TireTrailGap = 0.f;
}

void CCar::SWheel::CheckTireTrailGap(u64 Step, float StepSeconds)
{
	// All contact callbacks have run. Even a single step without support
	// anywhere on the car ends every trail, regardless of the jump height.
	if (car->TireGroundStep != Step || TireTrailStep + 1 != Step || !tire_trail_wallmark_avlbl ||
		TireTrailGap + StepSeconds > MaxTireTrailGap + EPS_S || !joint || !joint->bActive)
	{
		ResetTireTrail();
		return;
	}

	// Only probe a missing sample on a live trail. The normal effects ray
	// reaches 10 cm below the tire, which is too far for this decision.
	const float Range = radius + TireTrailGroundTolerance;
	collide::rq_result Probe;
	if (GroundProbeStep == Step)
	{
		Probe = GroundProbe;
	}
	else
	{
		CPhysicsElement* Element = joint->PSecond_element();
		if (!Element || !Element->isActive() || !Element->HasBody())
		{
			ResetTireTrail();
			return;
		}
		Probe = GetPickResult(TireProbeCenter(Element->XFORM()), Fvector(car->XFORM().j).invert(), Range, car);
	}
	if (!Probe.IsStatic() || Probe.element < 0 || Probe.range > Range)
	{
		ResetTireTrail();
		return;
	}
	const CDB::TRI& Face = Probe.GetStatic()->tris[Probe.element];
	if (Face.suppress_wm || Face.material != TireTrailMaterial)
	{
		ResetTireTrail();
		return;
	}
	TireTrailStep = Step;
	TireTrailGap += StepSeconds;
	TireTrailElapsed += StepSeconds;
}

void CCar::SWheel::UpdateTireTrail(IWallMarkArray* Marks, const Fvector& Point, const Fvector& Direction)
{
	if (TireTrailStep == GroundProbeStep)
	{
		return;
	}
	if (!Marks || Marks->empty() || tire_trail_wallmark_size <= EPS_L ||
		!GroundProbe.IsStatic() || GroundProbe.element < 0)
	{
		ResetTireTrail();
		return;
	}

	const CDB::MODEL* Model = GroundProbe.GetStatic();
	const CDB::TRI& Tri = Model->tris[GroundProbe.element];
	if (Tri.suppress_wm)
	{
		ResetTireTrail();
		return;
	}

	Fvector Delta = zero_vel;
	bool Continuation = TireTrailStep != u64(-1) && TireTrailStep + 1 == GroundProbeStep && TireTrailMaterial == Tri.material;
	if (Continuation)
	{
		Delta.sub(Point, TireTrailPoint);
		Continuation = Delta.square_magnitude() <= _sqr(MaxTireTrailStepDistance);
	}
	TireTrailStep = GroundProbeStep;
	TireTrailMaterial = u16(Tri.material);
	TireTrailGap = 0.f;
	TireTrailElapsed = Continuation ? TireTrailElapsed + fixed_step : 0.f;
	if (Continuation && TireTrailElapsed + EPS_S < TireTrailSampleInterval)
	{
		return;
	}

	Fvector Verts[3];
	for (u32 Index = 0; Index < 3; ++Index)
	{
		GroundProbe.xform.transform_tiny(Verts[Index], Model->verts[Tri.verts[Index]]);
	}

	Fvector Center = Point;
	Fvector Along = Direction;
	float HalfLength = tire_trail_wallmark_size;
	if (Continuation)
	{
		// A resumed trace emits one strip, never a burst of overdue marks.
		TireTrailElapsed = std::max(0.f, TireTrailElapsed - TireTrailSampleInterval);
		if (TireTrailElapsed + EPS_S >= TireTrailSampleInterval)
		{
			TireTrailElapsed = 0.f;
		}
		Fvector Normal;
		Normal.mknormal(Verts[0], Verts[1], Verts[2]);
		Delta.mad(Normal, -Normal.dotproduct(Delta));
		const float Length = Delta.magnitude();
		if (std::isfinite(Length) && Length > EPS_L)
		{
			Along.div(Delta, Length);
			Center.mad(Delta, -0.5f);
			HalfLength += 0.5f * Length;
		}
	}

	Level().ph_commander().add_call(new CPHOnesCondition(),
		new CPHWallMarksCallStatic(Marks, Center, tire_trail_wallmark_size, Tri, Verts,
			tire_trail_simulars_factor, Along, HalfLength));
	TireTrailPoint = Point;
}

void CCar::SWheel::Play(Fvector c_pos, u16 m1_id, u16 m2_id, bool tire_fulleffects, bool GroundContact)
{
	// A destroyed car has no tires left to squeal, and the loops were already
	// released with the explosion. Physics callbacks for the last frame must
	// not clone and restart them.
	if (car->b_exploded)
		return;

	Fvector velocity = zero_vel;
	BONE_P_PAIR_CIT bone = car->bone_map.find(bone_id);

	if (CPhysicsElement* element = bone->second.element)
	{
		element->get_LinearVel(velocity);
		Fmatrix Wheel_Mtx = element->XFORM();
		const Fvector wheel_center = TireProbeCenter(Wheel_Mtx);
		Fmatrix wheel_bind_xform = car->bones_bind_forms[bone_id];
		wheel_bind_xform.mulA_43(car->XFORM());
		Fvector wheel_dir = Fvector().crossproduct(Wheel_Mtx.k, wheel_bind_xform.i);
		Wheel_Mtx.k = velocity.magnitude() ? Fvector(velocity).normalize().invert() : wheel_dir.invert();
		Wheel_Mtx.c.set(c_pos);

		SGameMtlPair* mtl_pair = GMLib.GetMaterialPair(GMLib.GetMaterialIdx(m2_id), GMLib.GetMaterialIdx(m1_id));
		const bool SkidSoundActive = tire_fulleffects && tire_sounds && mtl_pair != nullptr;
		const bool SkidMarksActive = GroundContact && tire_fulleffects && tire_trail_wallmark_avlbl;
		if (SkidMarksActive && !mtl_pair)
		{
			ResetTireTrail();
		}
		if (!SkidSoundActive)
		{
			SkidSoundStartTime = -1.f;
		}
		else if (SkidSoundStartTime < 0.f)
		{
			// Start on the first qualifying contact, before the shared one-shot cooldown.
			SkidSoundStartTime = Device.fTimeGlobal;
		}
		if (mtl_pair && (tire_sounds || SkidMarksActive))
		{
			const ETireSurface ContactSurface = car->GetTireSurface(m1_id, m2_id);
			// A submerged tire uses water sounds even when its contact is with the road below.
			const ETireSurface Surface = InWater ? TireSurfaceWater : ContactSurface;
			collide::rq_result	result;
			bool reach_ground = false;
			Fvector end_point = zero_vel;

			// The ground probe is only used by the particle and wallmark
			// blocks. It depends on the wheel collision centre, not on the
			// individual contact point, so one probe per wheel per physics
			// step is enough.
			if (SkidSoundActive || SkidMarksActive)
			{
				const u64 Step = physics_world()->StepsNum();
				if (GroundProbeStep != Step)
				{
					GroundProbe = GetPickResult(wheel_center, Fvector(car->XFORM().j).invert(), radius + 0.1f, car);
					GroundProbeStep = Step;
				}

				result = GroundProbe;
				reach_ground = result.element >= 0;
				end_point = Fvector().mad(wheel_center, Fvector(car->XFORM().j).invert(), result.range);
			}

			if (SkidSoundActive)
			{
				if (car->m_wheels_sound_timer < Device.fTimeGlobal)
					car->m_wheels_sound_timer = Device.fTimeGlobal + car->m_wheels_sound_delay;

				if (car->m_wheels_sound_timer <= Device.fTimeGlobal + (car->m_wheels_sound_delay * 0.5f))
				{
					ref_sound* pSound = car->GetTireSkidSound(Surface);
					if (pSound && pSound->_p)
					{
						Fvector ang_vel;
						element->get_AngularVel(ang_vel);
						float ang = ang_vel.magnitude();
						float volume = 0.5f + 0.25f * (ang * radius / std::max(car->GetVelocityM(), EPS_S));
						clamp(volume, volume, 1.f);

						float vol_start = 0.4f + (Device.fTimeGlobal - car->m_slip_start_time) * 0.5f;
						clamp(vol_start, vol_start, 1.f);
						volume *= vol_start;
						float freq = ::Random.randF(0.89f, 1.11f) * (0.9f + 0.1f * volume);
						volume *= clampr((Device.fTimeGlobal - SkidSoundStartTime) * 2.f, 0.f, 1.f);
						// Same as the drive loop: a submerged wheel must not be
						// muffled by the water surface between it and the listener.
						pSound->play_no_feedback(car, sm_NoOCC, 0.f, &Wheel_Mtx.c, &volume, &freq);
					}
					car->m_wheels_sound_timer = Device.fTimeGlobal - car->m_wheels_sound_delay;
				}
			}
			if (SkidSoundActive && reach_ground)
			{
				SkidContactStep = GroundProbeStep;
				// Contacts precede the wheel update; include this step's time in the smoke check.
				// UpdateWheelWaterSplash owns splashes, including wheelspin against a submerged road.
				if (Surface != TireSurfaceWater &&
					(Surface != TireSurfaceWetRoad || TireHeatSeconds + fixed_step >= WetRoadSmokeHeatSeconds - EPS_S))
				{
					Fmatrix particle_xform = Fmatrix(Wheel_Mtx);
					Fvector particle_c = end_point;
					particle_xform.k.mul(tire_particle_scale);//тут можно немного увеличить или уменьшить партиклы скольжения колеса
					particle_xform.j.mul(tire_particle_scale);//тут можно немного увеличить или уменьшить партиклы скольжения колеса
					particle_xform.i.mul(tire_particle_scale);//тут можно немного увеличить или уменьшить партиклы скольжения колеса
					particle_xform.c = particle_c;

					const char* ParticleName = car->GetTireParticle(Surface);
					if (!ParticleName || !*ParticleName)
					{
						ParticleName = mtl_pair->CollideParticles.empty() ? "phy_fx\\generic_body_dust_01" :
							*mtl_pair->CollideParticles[::Random.randI(0, mtl_pair->CollideParticles.size())];
					}
					Level().ph_commander().add_call(new CPHOnesCondition(), new CCarParticlesPlayCall(particle_xform, velocity, ParticleName));
#ifdef IXRAY_TRACE
					if (g_TraceRecorder.HasChannel(Trace::ChannelCpu))
					{
						static_cast<CLevel&>(car->OwningLevel()).CarTrace.SkidParticleRequests.fetch_add(1, std::memory_order_relaxed);
					}
#endif
				}
			}
			if (tire_sounds)
			{
				const float SurfaceSpeed = GetSurfaceSpeed();
				float wheelspeedvol = SurfaceSpeed * 3.6f;
				clamp(wheelspeedvol, 0.0f, 140.f);
				wheelspeedvol /= 140.f;
				wheelspeedvol = sinf(0.5f * PI * powf(wheelspeedvol, 0.5f));
				float wheelspeedfreq = wheelspeedvol;

				clamp(wheelspeedvol, 0.0f, 1.f);
				clamp(wheelspeedfreq, 0.1f, 2.f);

				const bool WheelStopped = car->GetSpeedKmH() < 1.f && SurfaceSpeed < 0.5f;

				// The surface loop always plays. A fully broken wheel adds the
				// damaged loop on top of it instead of replacing it; when the
				// key is absent the damaged sound is silent and the surface
				// loop is unaffected.
				const ref_sound* SurfaceSound = car->GetTireSound(Surface);
				UpdateTireDriveLoop(tire_drive, tire_drive_source,
					tire_drive_frequency_factor, SurfaceSound,
					wheel_center, wheelspeedvol, wheelspeedfreq, WheelStopped);
				UpdateTireDriveLoop(tire_drive_damaged, tire_drive_damaged_source,
					tire_drive_damaged_frequency_factor,
					IsBroken() ? &car->m_tire_sound_damaged : nullptr,
					wheel_center, wheelspeedvol, wheelspeedfreq, WheelStopped);
			}
			if (SkidMarksActive)
			{
				IWallMarkArray* marks = &*mtl_pair->m_pCollideMarks;
				if (marks->empty())
					marks = car->GetTireWallmarks(ContactSurface);

				UpdateTireTrail(marks, end_point, Fvector(Wheel_Mtx.k).invert());
			}
		}
	}
}

void CCar::SWheel::Neutral()
{
	// Neutral clears drive/service-brake requests but retains axle friction.
	// Brake effects stop in the same frame the brakes are released.
	BrakeTorque = 0.f;
	EngineTorque = 0.f;
	ApplyDriveAxisVelTorque(0.f, car->m_axle_friction);
}
float CCar::SWheel::GetDriveAngleRate()
{
	if (!joint) return 0.0f;
	return joint->GetAxisAngleRate(1);
}

float CCar::SWheel::GetSurfaceSpeed()
{
	return std::abs(GetDriveAngleRate()) * radius;
}

float CCar::SWheel::GetSteerAngleRate()
{
	if (!joint) return 0.0f;
	return joint->GetAxisAngleRate(0);
}
float CCar::SWheel::GetSteerAngle()
{
	if (!joint) return 0.0f;
	return joint->GetAxisAngle(0);
}
void CCar::SWheel::ApplyDriveAxisTorque(float torque)
{
	if(!joint) return;
	joint->SetNativeParam(CPhysicsJoint::EParam::MaxForce, 1, torque);//car->m_axle_friction
}
void CCar::SWheel::ApplyDriveAxisVel(float vel)
{
	if(!joint) return;
	joint->SetNativeParam(CPhysicsJoint::EParam::Velocity, 1, vel);
}


void CCar::SWheel::ApplyDriveAxisVelTorque(float vel,float torque)
{
	ApplyDriveAxisVel(vel);
	ApplyDriveAxisTorque(torque);

}
void CCar::SWheel::ApplySteerAxisVel(float vel)
{
	if(!joint) return;
	joint->SetNativeParam(CPhysicsJoint::EParam::Velocity, 0, vel);
}

void CCar::SWheel::ApplySteerAxisTorque(float torque)
{
	if(!joint) return;
	joint->SetNativeParam(CPhysicsJoint::EParam::MaxForce, 0, torque);
}

void CCar::SWheel::ApplySteerAxisVelTorque(float vel,float torque)
{
	ApplySteerAxisVel(vel);
	ApplySteerAxisTorque(torque);
}

void CCar::SWheel::SetSteerHiLimit(float hi)
{
	if(!joint) return;
	joint->SetNativeParam(CPhysicsJoint::EParam::HiStop, 0, hi);
}
void CCar::SWheel::SetSteerLoLimit(float lo)
{
	if(!joint) return;
	joint->SetNativeParam(CPhysicsJoint::EParam::LoStop, 0, lo);
}
void CCar::SWheel::SetSteerLimits(float hi,float lo)
{
	SetSteerHiLimit(hi);
	SetSteerLoLimit(lo);
}

float CCar::SWheel::RadiusRatio(float ReferenceRadius) const
{
	return (ReferenceRadius > EPS && std::isfinite(collision_radius) && collision_radius > EPS) ? collision_radius / ReferenceRadius : 1.f;
}

void CCar::SWheel::UpdateWheelSize()
{
	if (!collision_element || !(collision_radius > 0.f))
	{
		return;
	}

	// Always resize from the original geometry so repeated restores cannot compound damage.
	const float SizeFactor = IsBroken() ? broken_radius_factor : 1.f;
	collision_element->SetCollisionRadius(collision_radius * SizeFactor);
	// Some physics backends keep the original collision shape.
	radius = collision_element->getRadius();
}

float CCar::SWheel::GetAxisPlay() const
{
	// Play only makes sense while the wheel is loaded by a contact. In the air
	// both relaxed axes become free rotational DOFs: a spinning wheel precesses
	// and the drive motor can swing it around. Keep them rigid while the tire
	// is unloaded.
	if (!IsBroken() || !collision_params.traction)
		return 0.f;

	// A steering wheel must stay rigid. The play band is a free camber degree
	// of freedom perpendicular to the hinge axis, and the steering motor has
	// no Jacobian row over it: it cannot see the lean and cannot correct it.
	// The tire then leans into the outside of a turn (the lateral force acts
	// on the wheel radius below the hub) and keeps that lean on the straight,
	// so a broken steering wheel pulled the car to one side. Only non-steering
	// wheels wobble.
	if (steer_wheel)
		return 0.f;

	return deg2rad(broken_axis_play);
}

void CCar::SWheel::UpdateAxisPlay()
{
	if (!joint)
		return;

	if (!joint->HasNativeJoint() || !joint->IsWheelJoint())
		return;

	const float Play = GetAxisPlay();
	joint->SetWheelAxisPlay(Play);

	// Steering wheels already move around axis1 through the steering motor and
	// its limits, so their stops must stay under the steering logic. They also
	// never get a play band (see GetAxisPlay), so the single call above already
	// restored the rigid perpendicularity row. A broken non-steering wheel has
	// no steering motion: the same dead band on axis1 lets it keep spinning on
	// its axle while rocking on both remaining axes.
	if (steer_wheel)
		return;

	if (Play > 0.f)
	{
		joint->SetNativeParam(CPhysicsJoint::EParam::LoStop, 0, axis1_lo_stop - Play);
		joint->SetNativeParam(CPhysicsJoint::EParam::HiStop, 0, axis1_hi_stop + Play);

		// Joint building copies the bone friction to both hinge2 axes, and a
		// model may also set joint_force on the wheel bone. Car code owns this
		// motor only for steering wheels, so a non-steering wheel can inherit
		// a nonzero one. While the stops were equal ODE ignored it; with the
		// band open it would brake the loose axis and swallow the play. The
		// motor is inert again once the stops coincide, so it is not restored.
		joint->SetNativeParam(CPhysicsJoint::EParam::MaxForce, 0, 0.f);
	}
	else
	{
		joint->SetNativeParam(CPhysicsJoint::EParam::LoStop, 0, axis1_lo_stop);
		joint->SetNativeParam(CPhysicsJoint::EParam::HiStop, 0, axis1_hi_stop);
	}
}

void CCar::SWheel::Hit(float P)
{
	// A pop is a one-shot for the moment the wheel becomes broken. Repeated
	// hits on an already broken wheel must not retrigger it, and indestructible
	// wheels (max health zero) never report as broken.
	const bool WasBroken = IsBroken();
	inherited::Hit(P);
	if (!WasBroken && IsBroken())
		PlayBreakSound();
}

void CCar::SWheel::PlayBreakSound()
{
	if (car->m_tire_sound_pop._p == nullptr)
		return;

	BONE_P_PAIR_CIT Bone = car->bone_map.find(bone_id);
	if (Bone == car->bone_map.end())
		return;

	CPhysicsElement* Element = Bone->second.element;
	if (Element == nullptr)
		return;

	const Fvector Position = Element->mXFORM.c;
	// The pop belongs to the car too: a wheel that bursts under water must
	// not be muffled by the water surface between it and the listener.
	car->m_tire_sound_pop.play_at_pos(car, Position, sm_NoOCC);
}

Fvector CCar::SWheel::GetDamageParticleDirection() const
{
	// Model up expressed in the wheel bind frame. The bind transform maps bone
	// space to model space, so its inverse gives the constant local axis that
	// points up while the wheel is at its bind pose.
	Fvector LocalUp;
	LocalUp.set(0.f, 1.f, 0.f);

	if (car != nullptr)
	{
		auto BoneIt = car->bone_map.find(bone_id);
		if (bone_id < car->bones_bind_forms.size() &&
			BoneIt != car->bone_map.end() &&
			BoneIt->second.element != nullptr)
		{
			Fmatrix InvBind;
			InvBind.invert(car->bones_bind_forms[bone_id]);

			Fvector BoneUp;
			InvBind.transform_dir(BoneUp, LocalUp);

			// The wheel body carries the current suspension, steering and spin,
			// so the direction rotates together with the wheel.
			BoneIt->second.element->mXFORM.transform_dir(LocalUp, BoneUp);
			LocalUp.normalize_safe();
		}
	}

	// The effects are authored along the opposite axis, so flip the result to
	// make them leave the wheel instead of entering it.
	LocalUp.invert();
	return LocalUp;
}

void CCar::SWheel::ApplyDamage(u16 level)
{
	// Apply each stage once. A repeated direct call would restart the one-shot
	// effect and push its deferred stop deadline forward forever.
	if (level == m_level_applied)
		return;

	inherited::ApplyDamage(level);
	if (!joint)
		return;
	if (level == 0)
		return;

	switch (level)
	{
	case 1:
		car->m_damage_particles.PlayWheel1(car, bone_id, GetDamageParticleDirection());
		break;
	case 2:
		car->m_damage_particles.PlayWheel2(car, bone_id, GetDamageParticleDirection());
		break;
	default:
		NODEFAULT;
	}

	UpdateAxisPlay();
	UpdateWheelSize();
}

void CCar::SWheel::Repair()
{
	inherited::Repair();
	UpdateAxisPlay();
	UpdateWheelSize();

	// A repaired wheel is rigid again, so its damaged loop must stop even when
	// the wheel is not touching the ground and Play() does not run. Stop both
	// stages unconditionally: the level bookkeeping may already be reset, but
	// a leftover effect must not survive the repair.
	if (tire_drive_damaged._p)
		tire_drive_damaged.stop();

	car->m_damage_particles.StopWheel1(car, bone_id);
	car->m_damage_particles.StopWheel2(car, bone_id);
}

void CCar::SWheel::SaveNetState(NET_Packet& P)
{
	CSE_ALifeCar::SWheelState ws;
	ws.health=Health();
	ws.write(P);
}

void CCar::SWheel::RestoreNetState(const CSE_ALifeCar::SWheelState& a_state, bool fromSave)
{
	RestoreHealth(a_state.health, a_state.MaxHealth, fromSave);
	RestoreEffect();
	UpdateAxisPlay();
	UpdateWheelSize();

	// RestoreEffect can only add missing stages. A state that reports a less
	// damaged wheel must also remove the effects left from a more damaged one,
	// otherwise the looped wheel effect keeps playing after the sync.
	const u16 RestoredLevel = DamageLevel();
	if (RestoredLevel < m_level_applied)
	{
		if (RestoredLevel < 1)
			car->m_damage_particles.StopWheel1(car, bone_id);
		if (RestoredLevel < 2)
			car->m_damage_particles.StopWheel2(car, bone_id);
		m_level_applied = RestoredLevel;
	}

	// A net state that reports a healthy wheel must not leave the damaged
	// loop playing; a broken state does not retrigger the one-shot pop.
	if (!IsBroken() && tire_drive_damaged._p)
		tire_drive_damaged.stop();
}
////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
namespace CarTrackSteering
{
	// Steering speed is the number of centre-to-lock sweeps per second.
	float Advance(float Current, float Target, float Step, float SteeringSpeed)
	{
		const float Change = Step * std::max(0.f, SteeringSpeed);
		// Avoid deferring a full lock by one step due to accumulated roundoff.
		const float Delta = Target - Current;
		return std::abs(Delta) <= Change + EPS ? Target : Current + std::copysign(Change, Delta);
	}

	float PivotEntry(float Steering, float Target, float ForwardSpeed, float PivotSpeed)
	{
		// Blend in the existing command only for a turn already in progress.
		// A stationary vehicle with preselected steering still ramps from zero.
		if (Steering * Target <= 0.f || PivotSpeed <= EPS)
		{
			return 0.f;
		}
		return Steering * std::min(1.f, std::abs(ForwardSpeed) / PivotSpeed);
	}

	float DriveTorque(float BaseTorque, float Side, float SteeringBrake)
	{
		// Transfer the inside share to the outside, independently of gear direction.
		return BaseTorque * (1.f - Side * SteeringBrake);
	}

	float ServiceTorque(float BaseTorque, float Side, float Bias)
	{
		return BaseTorque * (1.f + Side * Bias);
	}

	float MotorTarget(float Normal, float Radius, float SideInput, float OuterSpeed, float Factor)
	{
		if (SideInput == 0.f || Radius <= EPS || Factor <= 0.f)
		{
			return Normal;
		}

		// Reduce the inside target and increase the outside one by the same
		// amount, so the sum of both target magnitudes stays unchanged.
		// Compare linear speeds across different wheel sizes. Preserve both
		// the gear sign and the mirrored hinge direction on either side.
		const float Scale = std::min(std::abs(SideInput), 1.f);
		const float FullTurn = std::min(std::abs(Normal), OuterSpeed / Radius) * (1.f - Factor);
		const float Reduced = std::lerp(std::abs(Normal), FullTurn, Scale);
		const float Target = SideInput > 0.f ? Reduced : 2.f * std::abs(Normal) - Reduced;
		return std::copysign(Target, Normal);
	}
}

#if defined(IXRAY_UNIT_TEST)
bool ValidateTrackSteeringForTest()
{
	using namespace CarTrackSteering;
	for (const float Side : {-1.f, 1.f})
	{
		for (const float Amount : {0.f, 0.25f, 0.5f, 0.7f, 1.f})
		{
			const float Inner = DriveTorque(100.f, Side, Side * Amount);
			const float Outer = DriveTorque(100.f, -Side, Side * Amount);
			// Equivalent expressions may round differently after reassociation.
			constexpr float TorqueTolerance = 2.f * 200.f * std::numeric_limits<float>::epsilon();
			if (std::abs(ServiceTorque(100.f, Side, Side * Amount) - Outer) > TorqueTolerance ||
				std::abs(ServiceTorque(100.f, -Side, Side * Amount) - Inner) > TorqueTolerance ||
				ServiceTorque(100.f, 0.f, Side * Amount) != 100.f ||
				std::abs(Inner - (100.f - 100.f * Amount)) > TorqueTolerance ||
				std::abs(Outer - (100.f + 100.f * Amount)) > TorqueTolerance ||
				DriveTorque(100.f, 0.f, Side * Amount) != 100.f)
			{
				Msg("! [selftest] track torque side=%g amount=%g inner=%.9g outer=%.9g", Side, Amount, Inner, Outer);
				return false;
			}
		}
	}
	for (const int Frequency : { 50, 100, 150 })
	{
		const float Step = 1.f / float(Frequency);
		for (const float Side : { -1.f, 1.f })
		{
			const float Held = Side * 0.75f;
			const float Entry = PivotEntry(Held, Side, 5.f, 1.f);
			if (Entry != Held || PivotEntry(Held, Side, -5.f, 1.f) != Held ||
				PivotEntry(Held, Side, 0.f, 1.f) != 0.f || PivotEntry(Held, -Side, 5.f, 1.f) != 0.f ||
				Advance(Entry, Side, Step, 1.5f) * Side < std::abs(Held))
			{
				Msg("! [selftest] track pivot entry hz=%d side=%g", Frequency, Side);
				return false;
			}
		}
		float Input = 0.f;
		for (int I = 0; I < Frequency / 5; ++I)
		{
			Input = Advance(Input, 1.f, Step, 0.5f);
		}
		if (std::abs(Input - 0.1f) > EPS)
		{
			Msg("! [selftest] track advance hz=%d input=%.9g", Frequency, Input);
			return false;
		}
		// Reversing the command first unwinds the current side at the release rate.
		if (Advance(Input, -1.f, Step, 0.5f) != Advance(Input, 0.f, Step, 0.5f))
		{
			Msg("! [selftest] track reversal hz=%d input=%.9g", Frequency, Input);
			return false;
		}
		for (int I = 0; I < Frequency / 5 + 1; ++I)
		{
			Input = Advance(Input, 0.f, Step, 0.5f);
		}
		if (Input != 0.f)
		{
			Msg("! [selftest] track release hz=%d input=%.9g", Frequency, Input);
			return false;
		}
		// The brake reaches its hold state on the first step at or after 0.53 s.
		const int LockStep = (Frequency * 53 + 99) / 100;
		for (int I = 1; I <= LockStep; ++I)
		{
			Input = Advance(Input, -1.f, Step, 1.f / 0.53f);
			if ((Input == -1.f) != (I == LockStep))
			{
				Msg("! [selftest] track lock hz=%d step=%d input=%.9g", Frequency, I, Input);
				return false;
			}
		}
	}

	// At 8 m/s of geared wheel speed and 4 m/s on the outside, a full inside
	// request moves 6.8 m/s to the outside: 1.2 m/s inside and 14.8 m/s
	// outside for either hinge orientation, gear direction and radius.
	for (const float Sign : { -1.f, 1.f })
	{
		for (const float Radius : { 0.25f, 0.5f })
		{
			const float Normal = Sign * 8.f / Radius;
			const float Inner = MotorTarget(Normal, Radius, 1.f, 4.f, 0.7f);
			const float Outer = MotorTarget(Normal, Radius, -1.f, 4.f, 0.7f);
			if (std::abs(Inner * Radius - Sign * 1.2f) > EPS ||
				std::abs(Outer * Radius - Sign * 14.8f) > EPS ||
				std::abs(std::abs(Inner * Radius) + std::abs(Outer * Radius) - 16.f) > EPS ||
				std::abs(MotorTarget(Normal, Radius, 0.5f, 4.f, 0.7f) * Radius - Sign * 4.6f) > EPS ||
				std::abs(MotorTarget(Normal, Radius, -0.5f, 4.f, 0.7f) * Radius - Sign * 11.4f) > EPS ||
				std::abs(MotorTarget(Normal, Radius, 1.f, 2.f, 0.7f) * Radius - Sign * 0.6f) > EPS ||
				std::abs(MotorTarget(Normal, Radius, 1.f, 20.f, 0.5f) * Radius - Sign * 4.f) > EPS ||
				MotorTarget(Normal, Radius, 0.f, 4.f, 0.7f) != Normal ||
				MotorTarget(Normal, 0.f, 1.f, 4.f, 0.7f) != Normal ||
				MotorTarget(Normal, Radius, 1.f, 4.f, 0.f) != Normal ||
				MotorTarget(Normal, Radius, 1.f, 4.f, 1.f) != 0.f ||
				MotorTarget(Normal, Radius, 1.f, 0.f, 0.7f) != 0.f)
			{
				Msg("! [selftest] track target normal=%g inner=%.9g outer=%.9g", Normal, Inner, Outer);
				return false;
			}
			// The first step from rest must not transfer the entire motor target.
			for (const float Side : { -1.f, 1.f })
			{
				const float Input = Advance(0.f, Side, 0.01f, 0.5f);
				const float Target = MotorTarget(Normal, Radius, Input, 0.f, 1.f);
				if (std::abs(Target / Normal - (1.f - Input)) > EPS || Advance(Input, 0.f, 0.01f, 0.5f) != 0.f)
				{
					Msg("! [selftest] track start normal=%g input=%.9g target=%.9g", Normal, Input, Target);
					return false;
				}
			}
		}
	}
	return true;
}
#endif

void CCar::AdvanceTrackSteering(float Step)
{
	const float Target = e_state_steer == right ? 1.f : (e_state_steer == left ? -1.f : 0.f);
	TrackSteering = CarTrackSteering::Advance(TrackSteering, Target, Step, m_steering_speed);
}

bool CCar::IsTrackPivot() const
{
	return TrackDrive && TrackPivotSpeed > EPS && m_steering_speed > 0.f && fwp && bkp &&
		b_engine_on && !b_starting && !brp && e_state_steer != idle;
}

void CCar::PrepareTrackPivot(float Step)
{
	if (!IsTrackPivot())
	{
		TrackPivotInput = 0.f;
		return;
	}

	const float Target = e_state_steer == right ? 1.f : -1.f;
	const float ForwardSpeed = GetVelocity().dotproduct(XFORM().k);
	if (!fwpbkp)
	{
		TrackPivotInput = CarTrackSteering::PivotEntry(TrackSteering, Target, ForwardSpeed, TrackPivotSpeed);
	}
	TrackPivotInput = CarTrackSteering::Advance(TrackPivotInput, Target, Step, m_steering_speed);
	Clutch();
	e_state_drive = drive;
	b_burnout = false;
	// Avoid a downshift at road speed. Use the same low ratio for torque
	// and RPM as for the belt speed limit once counter-rotation begins.
	if (std::abs(ForwardSpeed) <= TrackPivotSpeed)
	{
		if (CurrentTransmission() != 1)
		{
			Transmission(1, CurrentTransmission() == 0 ? ETransmissionStage::SwitchUp : ETransmissionStage::SwitchDown);
		}
		if (b_cvt_transmission)
		{
			m_current_gear_ratio = m_gear_ratious[1][0];
		}
	}
}

float CCar::TrackBrakeInput() const
{
	// Service braking retains steering, but the handbrake and burnout take priority.
	if (!TrackDrive || !b_engine_on || b_starting || brp || fwpbkp || (fwp && bkp && !IsPedalCoast()))
	{
		return 0.f;
	}
	return TrackSteering;
}

void CCar::UpdateTrackSteering()
{
	if (e_state_drive != drive || !b_engine_on || !b_clutch || b_starting || brp || b_breaks || fwpbkp)
	{
		return;
	}

	if (TrackDrive && TracksSynchronized)
	{
		TrackOuterSpeed = std::abs(TrackSpeeds[TrackSteering > 0.f ? 0 : 1]);
	}
	else
	{
		// Uncoupled return rollers can spin up to the gear limit.
		// Only use recent ground contacts on the outside of the turn.
		const u64 CurrentStep = physics_world()->StepsNum();
		float Sum = 0.f;
		u32 Count = 0;
		for (const SWheelDrive& DriveWheel : m_driving_wheels)
		{
			SWheel& Wheel = *DriveWheel.pwheel;
			const auto& Contact = Wheel.collision_params;
			if (DriveWheel.TrackSide * TrackSteering >= 0.f || !Wheel.joint || !Wheel.joint->bActive ||
				!Contact.traction || Contact.buxe || !Contact.contact_count || CurrentStep - Contact.contact_step > 2)
			{
				continue;
			}
			Sum += Wheel.GetSurfaceSpeed();
			++Count;
		}
		TrackOuterSpeed = Count ? Sum / float(Count) : std::abs(GetVelocity().dotproduct(XFORM().k));
	}

	// Also restore the old inside wheels when crossing centre or releasing
	// steering. The drive targets otherwise persist until the next gear change.
	const float Brake = TracksSynchronized ? TrackBrakeFraction(TrackBrakeInput(), TrackTurnFactor, TrackTurnSpeedDelta, TrackOuterSpeed) : 0.f;
	for (SWheelDrive& DriveWheel : m_driving_wheels)
	{
		DriveWheel.Drive();
		if (Brake != 0.f && DriveWheel.TrackSide != 0.f)
		{
			// UpdatePower has already computed this step's torque, including
			// gearing and differential. Holding a locked belt is separate.
			SWheel& Wheel = *DriveWheel.pwheel;
			Wheel.EngineTorque = CarTrackSteering::DriveTorque(Wheel.EngineTorque, DriveWheel.TrackSide, Brake);
			const bool Locked = Brake * DriveWheel.TrackSide >= 1.f;
			if (Locked)
			{
				// The absolute speed delta can stop the belt before full steering.
				Wheel.ApplyDriveAxisVel(0.f);
			}
			Wheel.ApplyDriveAxisTorque(Locked ? DriveWheel.TrackHoldTorque : Wheel.EngineTorque);
		}
	}
}

void CCar::SWheelDrive::Init()
{
	pwheel->Init();
	gear_factor = pwheel->RadiusRatio(pwheel->car->m_ref_radius);
	CBoneData& bone_data= smart_cast<IKinematics*>(pwheel->car->Visual())->LL_GetData(u16(pwheel->bone_id));
	switch(bone_data.IK_data.type)
	{
	case jtWheel:
		// Use the bind-space wheel orientation. The physics element transform
		// is already rotated with the car, so the raw k.x flips when a car is
		// loaded facing south and reverses the drive direction.
		pos_fvd = pwheel->car->bones_bind_forms[pwheel->bone_id].k.x;
		break;

	default: NODEFAULT;
	}

	pos_fvd=pos_fvd>0.f ? -1.f : 1.f;
	pwheel->drive_wheel = true;
	pwheel->WheelFlags.set(SWheel::eWheelType::wheel_drive, TRUE);
	pwheel->max_control_velocity = std::abs(ASpeedMaximum());
}
void CCar::SWheelDrive::Drive()
{
	// A shift between physics steps must not replace the signed belt target
	// while the drive axis still has the pivot brake torque.
	if (pwheel->car->IsTrackPivot())
	{
		return;
	}

	// The starter has not finished: do not write the drive target. UpdatePower
	// restores it right after engine_sound_start_dellay if a direction is held.
	if (pwheel->car->b_starting)
		return;

	// The handbrake holds a braked wheel with a zero motor target. Writing the
	// drive target here would make the hinge motor accelerate toward it with
	// the brake torque until the next physics step, so the wheel would twitch
	// when the player presses gas with the handbrake engaged.
	if (pwheel->car->brp && pwheel->WheelFlags.test(SWheel::eWheelType::wheel_breaking))
		return;

	const CCar& Car = *pwheel->car;
	const float Speed = pwheel->car->RefWheelMaxSpeed() / gear_factor;
	const float MotorSpeed = pos_fvd * Speed * pwheel->wheel_vel_factor;
	const float Input = Car.TracksSynchronized ? Car.TrackBrakeInput() : Car.TrackSteering;
	const float FullBrake = Car.TrackTurnSpeedDelta > 0.f ?
		TrackBrakeFraction(1.f, Car.TrackTurnFactor, Car.TrackTurnSpeedDelta, Car.TrackOuterSpeed) : Car.TrackTurnFactor;
	pwheel->ApplyDriveAxisVel(CarTrackSteering::MotorTarget(MotorSpeed, BeltRadius(), TrackSide * Input, Car.TrackOuterSpeed, FullBrake));
}

float CCar::SWheelDrive::ASpeedMaximum()
{
	float cur_speed = pwheel->car->RefWheelMaxSpeedByLastGear() / gear_factor;
	return (pos_fvd*cur_speed)* pwheel->wheel_vel_factor;
}


void CCar::SWheelDrive::UpdatePower()
{
	// A wheel without ground contact or with a spinning tire cannot put its
	// share of the engine torque down. Move that share to the driving wheels
	// that still grip instead of leaving power on the slipping wheel.
	float Target = 1.f;
	// diff_lock_power = 0 disables the transfer (the default). A positive value
	// is the reciprocal of the slip at which a wheel gives all its torque away:
	// 1 at full slip, 2 at half, and so on.
	if (pwheel->car->m_diff_lock_power > 0.f)
	{
		const auto IsBadWheel = [](const SWheel& Wheel)
		{
			return !Wheel.collision_params.traction || Wheel.collision_params.buxe;
		};

		// No wheel drops below diff_lock_power_min and the released share goes
		// only to the wheels that can still use it, so a value above 1 moves
		// that threshold instead of asking for a negative torque (the physics
		// joint ignores those) or overloading the wheels that still grip.
		const float Transfer = pwheel->car->m_diff_lock_power;
		// Never take the whole drive share away: an airborne or fully slipped
		// wheel keeps a small part and still turns instead of stopping.
		const float MinPower = clampr(pwheel->car->m_diff_lock_power_min, 0.f, 1.f);

		size_t BadCount = 0;
		float BadBase = 0.f;
		float Released = 0.f;
		for (const auto& WheelDrive : pwheel->car->m_driving_wheels)
		{
			const SWheel& Wheel = *WheelDrive.pwheel;
			if (IsBadWheel(Wheel))
			{
				++BadCount;
				const float Base = std::max(MinPower, 1.f - Transfer * Wheel.collision_params.diff_slip);
				BadBase += Base;
				Released += 1.f - Base;
			}
		}

		const size_t DriveCount = pwheel->car->m_driving_wheels.size();
		const size_t HealthyCount = DriveCount - BadCount;
		if (HealthyCount > 0)
		{
			// The released share follows diff_slip, so a wheel just crossing
			// the buxe threshold changes the torque smoothly instead of
			// dropping to zero. Healthy targets take exactly the released sum,
			// which keeps the total at N.
			if (IsBadWheel(*pwheel))
				Target = std::max(MinPower, 1.f - Transfer * pwheel->collision_params.diff_slip);
			else
				Target = 1.f + Released / float(HealthyCount);
		}
		else if (BadBase > 0.f)
		{
			// Every driving wheel is spinning or airborne: there is no gripping
			// wheel to take the released share, but the wheels still differ in
			// how much grip they lost. Split the engine share in proportion to
			// the remaining base coefficient, so a wheel that slips more gives
			// torque to one that slips less. Normalizing by the sum keeps every
			// target at or above its own base and therefore at or above
			// diff_lock_power_min; the equal-share fallback only applies when
			// the sum is zero, which needs diff_lock_power_min = 0.
			const float Base = std::max(MinPower, 1.f - Transfer * pwheel->collision_params.diff_slip);
			Target = Base * float(DriveCount) / BadBase;
		}
	}

	// The same smoothing for every wheel keeps the sum of the coefficients at
	// N during the transition as well. diff_lock_speed is a rate in 1/s.
	const float Alpha = clampr(pwheel->car->m_diff_lock_speed * fixed_step, 0.f, 1.f);
	pwheel->wheel_diff_power += (Target - pwheel->wheel_diff_power) * Alpha;

	// Drive speed divides by the radius ratio. Multiply torque by it to preserve tractive force.
	const float Torque = pwheel->car->RefWheelCurTorque() * gear_factor * pwheel->wheel_trq_factor * pwheel->wheel_diff_power;
	pwheel->EngineTorque = Torque;
	pwheel->ApplyDriveAxisTorque(Torque);
}
void CCar::SWheelDrive::Neutral()
{
	pwheel->ApplyDriveAxisVelTorque(0.f,pwheel->car->m_axle_friction);
}

float CCar::SWheelDrive::ASpeed()
{
	CPhysicsJoint* J=pwheel->joint;
	if(!J) return 0.f;
	return ((J->GetAxisAngleRate(1))*pos_fvd)* gear_factor;//dFabs
}
/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
void CCar::SWheelSteer::Init()
{
	IKinematics* pKinematics=smart_cast<IKinematics*>(pwheel->car->Visual());
	pwheel->Init();
	(pwheel->car->bone_map.find(pwheel->bone_id))->second.joint->GetLimits(lo_limit,hi_limit,0);
	CBoneData& bone_data= pKinematics->LL_GetData(u16(pwheel->bone_id));
	switch(bone_data.IK_data.type)
	{
	case jtWheel:
		// Use the bind-space steering axis. The physics element transform is
		// already rotated with the car, so its world-space Y component flips
		// when a car is loaded rolled over and reverses the nonlinear steering
		// direction.
		pos_right = pwheel->car->bones_bind_forms[pwheel->bone_id].i.y;
		break;

	default: NODEFAULT;
	}
	pwheel->wheel_state = wheel_idle;
	pos_right=pos_right>0.f ? -1.f : 1.f;
	float steering_torque = pwheel->car->Definitions()->read_if_exists<float>("car_definition", "steering_torque", 1.0f);
	pwheel->ApplySteerAxisTorque(steering_torque);
	pwheel->joint->SetNativeParam(CPhysicsJoint::EParam::FudgeFactor, 0, (1.f/steering_torque) * 70.f);
	pwheel->ApplySteerAxisVel(0.f);
	limited=false;
	HeldSteer = wheel_idle;
	Center = CenterState::Free;
	pwheel->steer_wheel = true;
	pwheel->WheelFlags.set(SWheel::eWheelType::wheel_steering, TRUE);
	// The wheel was initialised while steer_wheel was still false, so its joint
	// may have been left with the play band of a broken non-steering wheel.
	// Re-sync it now that the wheel is known to be a steering one.
	pwheel->UpdateAxisPlay();
}

void CCar::SWheelSteer::SyncJointParams()
{
	if (!pwheel->joint) return;
	// The hinge motor caches the global ODE CFM at joint creation. Refresh it
	// so a runtime ph_frequency change also affects the steering motor. The
	// limit stops stay hard (ERP 1, CFM 0) and are deliberately not touched.
	pwheel->joint->SetNativeParam(CPhysicsJoint::EParam::CFM, 0, world_cfm);
}

void CCar::SWheelSteer::SteerRight()
{
	Steer(false);
}

void CCar::SWheelSteer::SteerLeft()
{
	Steer(true);
}

void CCar::SWheelSteer::Steer(bool bLeft)
{
	Center = CenterState::Free;
	pwheel->wheel_state = bLeft ? wheel_left : wheel_right;

	CCar* car = pwheel->car;
	// Requested steering direction on the joint axis, including steer inversion.
	const float direction = (bLeft ? 1.f : -1.f) * (car->m_steer_invert ? -1.f : 1.f);
	const float steer_angle = GetSteerAngle();

	// Once at full lock, let the joint correct drift instead of restarting
	// the motor whenever a physics step moves the wheel off the stop.
	const bool AtStop = direction < 0.f
		? steer_angle < lo_limit + car->m_steer_threshold
		: steer_angle > hi_limit - car->m_steer_threshold;
	if (HeldSteer == pwheel->wheel_state || AtStop)
	{
		HeldSteer = pwheel->wheel_state;
		const float Stop = direction < 0.f ? lo_limit : hi_limit;
		pwheel->SetSteerLimits(Stop, Stop);
		pwheel->ApplySteerAxisVel(0.f);
		return;
	}

	HeldSteer = wheel_idle;
	limited = true; // no need to limit wheels when steering
	pwheel->SetSteerLimits(hi_limit, lo_limit);
	pwheel->ApplySteerAxisVel(direction * CalculateSteerSpeed(steer_angle, direction));
}

float CCar::SWheelSteer::CalculateSteerSpeed(float steer_angle, float direction)
{
	CCar* car = pwheel->car;
	if (!car->m_steer_nonlinear)
	{
		return car->m_steering_speed;
	}

	float time = (Device.fTimeGlobal - car->m_steer_start_time) / car->m_steering_speed;
	clamp(time, 0.f, 1.f);

	float back = 1.f;
	if (steer_angle * direction < 0.f)
	{
		time = 1.f;
		back = 1.5f;
	}
	else
	{
		float speed_factor = (car->GetSpeedKmH() - 20.f) * 0.01f;
		clamp(speed_factor, 0.f, 0.6f);
		clamp(time, 0.f, 1.f - speed_factor);
	}

	float sliding = 0.85f + car->m_current_slip_sliding * 1.5f;
	clamp(sliding, 1.f, 3.f);

	return sliding * back * (0.05f + 1.15f * sinf(0.5f * PI * powf(time, 0.5f))) * car->m_steering_speed;
}
void CCar::SWheelSteer::SteerIdle()
{
	HeldSteer = wheel_idle;
	pwheel->wheel_state = wheel_idle;

	// A coarse physics step can cross zero without sampling the capture band.
	// Once centered, let the locked joint correct drift until steering resumes.
	const float Angle = pwheel->GetSteerAngle();
	const CenterState Side = Angle < 0.f ? CenterState::FromNegative : CenterState::FromPositive;
	const bool CrossedCenter = Center != CenterState::Free && Center != CenterState::Held && Center != Side;
	if (Center == CenterState::Held || CrossedCenter || std::abs(Angle) < pwheel->car->m_steer_threshold)
	{
		Center = CenterState::Held;
		pwheel->SetSteerLimits(0.f, 0.f);
		pwheel->ApplySteerAxisVel(0.f);
		return;
	}

	Center = Side;
	limited = false;
	float wheel_steer_speed = pwheel->car->m_steering_speed;
	if (pwheel->car->m_steer_nonlinear)
	{
		float cur_steer = 0.f;
		if (hi_limit > 0.f)
			cur_steer = (fabsf(GetSteerAngle()) / hi_limit) * (1.f / 0.4f);
		clamp(cur_steer, cur_steer, 1.f);
		float return_speed = 0.05f + 0.95f * cur_steer;

		float time = 2.f * (Device.fTimeGlobal - pwheel->car->m_steer_start_time) / pwheel->car->m_steering_speed;
		clamp(time, 0.f, 0.8f);
		wheel_steer_speed = (0.1f + 1.1f * sinf(1.5f * powf(time, 0.5f)));
		//float sliding = 0.9f + pwheel->car->m_current_slip_sliding * 2.5f; // replace with angular acceleration
		Fvector ang_vel;
		pwheel->car->m_pPhysicsShell->get_AngularVel(ang_vel);
		float angular = (ang_vel.magnitude() - 0.1f) * 2.f;
		clamp(angular, 1.f, 5.f);

		float spd = 1.f + pwheel->GetSurfaceSpeed() * 0.03f;
		wheel_steer_speed = wheel_steer_speed * pwheel->car->m_steering_speed * angular * spd * return_speed;
	}

	if (Angle < 0.f)
	{
		// Keep the outer stop beyond the current angle. If it is inside, the
		// motor is powered away from an active limit and ODE cuts its force by
		// dParamFudgeFactor, leaving the wheel stuck at full lock.
		pwheel->SetSteerLimits(0.f, lo_limit - 0.01f);
		pwheel->ApplySteerAxisVel(wheel_steer_speed);
	}
	else
	{
		pwheel->SetSteerLimits(hi_limit + 0.01f, 0.f);
		pwheel->ApplySteerAxisVel(-wheel_steer_speed);
	}

}

void CCar::SWheelSteer::Limit()
{
	CPhysicsJoint* J=pwheel->joint;
	if(!J) return;
	pwheel->wheel_state = wheel_limit;
	if(!limited)
	{
		float angle = J->GetAxisAngle(0);
		if(std::abs(angle)<M_PI/180.f)
		{
			pwheel->SetSteerLimits(0.f,0.f);
			pwheel->ApplySteerAxisVel(0.f);
			limited=true;
		}
	}
	pwheel->car->b_wheels_limited=pwheel->car->b_wheels_limited&&limited;
}
///////////////////////////////////////////////////////////////////////////////////////////////////////////////////
void CCar::SWheelBreak::Init(float BrakeRadius)
{
	pwheel->Init();
	const float BrakeFactor = pwheel->RadiusRatio(BrakeRadius);

	// Recompute from the configured values: a second Init() (for example after
	// the physics shell is rebuilt) must not multiply the torque again.
	break_torque = break_torque_base * BrakeFactor;
	hand_break_torque = hand_break_torque_base * BrakeFactor;
	pwheel->break_wheel = true;
	pwheel->WheelFlags.set(SWheel::eWheelType::wheel_breaking, TRUE);
}
void CCar::SWheelBreak::Load(LPCSTR section)
{
	CInifile* ini = pwheel->car->Definitions();
	VERIFY						(ini)																			;
	// Read into the unscaled values so a later Load() never treats a value
	// already scaled by Init() as the configured torque.
	break_torque_base		=		ini->read_if_exists<float>("car_definition", "break_torque", break_torque_base)	;
	hand_break_torque_base	=		ini->read_if_exists<float>("car_definition","hand_break_torque",break_torque_base)	;
	// Common wheel settings override the vehicle defaults independently.
	if (ini->section_exist("wheels_params"))
	{
		break_torque_base = ini->read_if_exists<float>("wheels_params", "break_torque", break_torque_base);
		hand_break_torque_base = ini->read_if_exists<float>("wheels_params", "hand_break_torque", hand_break_torque_base);
	}
	if(ini->section_exist(section))
	{	
		break_torque_base				=ini->read_if_exists<float>(section,"break_torque",break_torque_base);
		hand_break_torque_base			=ini->read_if_exists<float>(section,"hand_break_torque",hand_break_torque_base);
	}
	break_torque			=		break_torque_base;
	hand_break_torque		=		hand_break_torque_base;
}
void CCar::SWheelBreak::Break(float k, float TrackBias)
{
	float current_wheel_block_factor = 100000.f * break_torque * k;
	float max_wheel_block_factor = 100000.f * hand_break_torque;
	if (!pwheel->car->brp)
	{
		if (!pwheel->car->m_break_abs_individual || !pwheel->car->m_break_abs)
		{
			current_wheel_block_factor = CarTrackSteering::ServiceTorque(current_wheel_block_factor, TrackSide, TrackBias);
			pwheel->BrakeTorque = current_wheel_block_factor;
			pwheel->ApplyDriveAxisVelTorque(0.f, current_wheel_block_factor);
			if (pwheel->collision_params.breaking_abs && pwheel->car->m_break_abs)
			{
				if (Device.fTimeGlobal - pwheel->car->m_break_start > pwheel->car->m_break_time)
					pwheel->car->m_break_start = Device.fTimeGlobal - pwheel->car->m_break_time;
				if (pwheel->car->m_break_time > 0.f)
				{
					pwheel->car->m_break_start += 0.015f * pwheel->car->m_break_abs_power * fixed_step * FixedStepCompensation;
					if (pwheel->car->m_break_start > Device.fTimeGlobal)
						pwheel->car->m_break_start = Device.fTimeGlobal;
				}
			}
		}
		else
		{
			float n = 1.f;
			float time = (Device.fTimeGlobal - pwheel->collision_params.break_start);
			if (time < pwheel->car->m_break_time)
			{
				n *= (time / pwheel->car->m_break_time);
			}
			const float current_wheel_individual_block_factor = CarTrackSteering::ServiceTorque(100000.f * break_torque * n, TrackSide, TrackBias);
			pwheel->BrakeTorque = current_wheel_individual_block_factor;
			pwheel->ApplyDriveAxisVelTorque(0.f, current_wheel_individual_block_factor);
			if (Device.fTimeGlobal - pwheel->collision_params.break_start > pwheel->car->m_break_time)
				pwheel->collision_params.break_start = Device.fTimeGlobal - pwheel->car->m_break_time;
			if (pwheel->car->m_break_time > 0.f && pwheel->collision_params.breaking_abs)
			{
				pwheel->collision_params.break_start += 0.03f * pwheel->car->m_break_abs_power * fixed_step * FixedStepCompensation;
				if (pwheel->collision_params.break_start > Device.fTimeGlobal)
					pwheel->collision_params.break_start = Device.fTimeGlobal;
			}
		}
	}
	else
	{
		pwheel->BrakeTorque = current_wheel_block_factor + max_wheel_block_factor;
		pwheel->ApplyDriveAxisVelTorque(0.f, current_wheel_block_factor + max_wheel_block_factor);
	}
}

void CCar::SWheelBreak::HandBreak(float k)
{
	float current_wheel_block_factor = 100000.f * break_torque * k;
	float max_wheel_block_factor = 100000.f * hand_break_torque;
	if (!pwheel->car->b_breaks)
	{
		pwheel->BrakeTorque = max_wheel_block_factor;
		pwheel->ApplyDriveAxisVelTorque(0.f, max_wheel_block_factor);
	}
	else
	{
		pwheel->BrakeTorque = max_wheel_block_factor + current_wheel_block_factor;
		pwheel->ApplyDriveAxisVelTorque(0.f, max_wheel_block_factor + current_wheel_block_factor);
	}
}

void CCar::SWheelBreak::Neutral()
{
	pwheel->ApplyDriveAxisVelTorque(0.f, pwheel->car->m_axle_friction);
}

#if defined(IXRAY_UNIT_TEST)
u32 CCar::EnableTireTest()
{
	u32 Bound = 0;
	for (auto& [Id, Wheel] : m_wheels_map)
	{
		if (Wheel.Tire.ContactGeneration == nullptr)
		{
			Wheel.Tire.Configured = true;
			Wheel.BindTireDeformation();
		}
		if (Wheel.Tire.ContactGeneration != nullptr)
			++Bound;
	}
	return Bound;
}

void CCar::ReadTireTestStats(IKinematics::TireTestStats& Stats) const
{
	for (const auto& [Id, Wheel] : m_wheels_map)
	{
		Stats.PhysicsGeneration = Wheel.Tire.GetGeneration();
		if (Wheel.Tire.Contacts.Planes[0].Normal.square_magnitude() > EPS)
			++Stats.PhysicsContactWheels;
	}
	if (IKinematics* Model = PKinematics(Visual()))
		Model->ReadTireTestStats(Stats);
}
#endif
