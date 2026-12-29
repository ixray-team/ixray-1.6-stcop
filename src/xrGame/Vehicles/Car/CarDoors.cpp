#include "StdAfx.h"
#ifdef DEBUG
#	include "ode_include.h"
#	include "../xrEngine/StatGraph.h"
#	include "PHDebug.h"
#endif
#include "alife_space.h"
#include "Hit.h"
#include "PHDestroyable.h"
#include "Vehicles/Car/Car.h"
#include "Level.h"
#include "../xrCore/net_utils.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrEngine/bone.h"
#include "MathUtils.h"
#include "game_object_space.h"
#include "Actor.h"
#include "CharacterPhysicsSupport.h"
#include "Inventory.h"
#include "xrServer_Objects_ALife_Items.h"
#include "ai_space.h"
#include "alife_simulator.h"
#include "UIGameSP.h"
#include "../xrEngine/xr_input.h"
#include "../xrPhysics/ODE/Physics.h"
#include "../xrPhysics/ODE/PHElement.h"
#include "../xrPhysics/ODE/PHShell.h"
#include "../xrPhysics/IPHWorld.h"
/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////

namespace
{
	bool IsDoorPhysicsProcessing()
	{
		IPHWorld* World = physics_world();
		return World != nullptr && World->Processing();
	}

	bool IsPickableBoneShape(const SBoneShape& Shape)
	{
		// Match CCF_Skeleton::BuildState(): only visible bone shapes that are
		// not explicitly marked sfNoPickable enter the pickable collision model.
		return Shape.type != SBoneShape::stNone && !Shape.flags.is(SBoneShape::sfNoPickable);
	}

	bool HasRigidPickableCollision(CCar& Car, const CCar::SDoor& Door)
	{
		if (Door.joint != nullptr || Door.bone_id == BI_NONE)
			return false;

		IKinematics* K = PKinematics(Car.Visual());
		if (K == nullptr || Door.bone_id >= K->LL_BoneCount())
			return false;

		const u16 BoneCount = K->LL_BoneCount();
		for (u16 Bone = 0; Bone < BoneCount; ++Bone)
		{
			if (!K->LL_GetBoneVisible(Bone))
				continue;
			if (Car.GetDoorBone(Bone) != Door.bone_id)
				continue;
			if (IsPickableBoneShape(K->LL_GetData(Bone).shape))
				return true;
		}
		return false;
	}

	bool RayHitsRigidDoorCollision(CCar& Car, const CCar::SDoor& Door, const Fvector& Pos, const Fvector& Dir)
	{
		Fvector LookDir = Dir;
		if (!safe_normalize(LookDir))
			return false;
		if (g_pGameLevel == nullptr || Car.collidable.model == nullptr || Door.bone_id == BI_NONE)
			return false;

		// Collect every hit on the car skeleton, not only the nearest one. From
		// inside the cabin the ray starts inside the body collision (or crosses
		// another body shape before reaching the door), so a nearest-only query
		// is blocked by the car's own hull. The ray still has to hit this door's
		// pickable collision, which keeps the interaction aim-based.
		collide::rq_results Results;
		Results.results.reserve(16);
		collide::ray_defs Q(Pos, LookDir, Car.Radius() * 2.f, 0u, collide::rqtObject);
		if (!g_pGameLevel->ObjectSpace.RayQuery(Results, Car.collidable.model, Q))
			return false;

		for (const collide::rq_result& Result : Results.results)
		{
			if (Result.element >= 0 && Car.GetDoorBone(u16(Result.element)) == Door.bone_id)
				return true;
		}
		return false;
	}
}

constexpr float CarDoorHoldSpeed = 0.5f;
constexpr float CarDoorSpringDamping = 0.5f;
constexpr float CarDoorSpringSettleAngle = 0.01f;
constexpr float CarDoorSpringSettleRate = 0.2f;
constexpr float CarDoorTopExitNormalY = 0.7f;
// A rigid door without pickable collision is entered and left by aiming near
// its visual centre. The full aim cone is twice this half-angle.
constexpr float CarDoorRigidAimCos = 0.70710678f;
// A door that cannot reach its open limit must stop pushing. The opening
// motor drives at a constant force, so a blocked leaf would keep pressing
// the obstacle (and wake the physics every step) forever.
constexpr u32 CarDoorOpenTimeoutMs = 3000;
// A no_deactivate door may only be pinned once its leaf has reached the
// closed pose. This is the absolute angle (radians) between the current leaf
// direction and the closed one, about 6.9 degrees.
constexpr float CarDoorLatchAngle = 0.12f;
// If the leaf cannot be pinned (it is still moving, or its bodies are not in a
// world yet), the closing motor is kept for this long before the door falls
// back to the old deactivation scheme.
constexpr u32 CarDoorLatchGiveUpMs = 2500;

bool CCar::DoorHit(float P,s16 element,ALife::EHitType hit_type)
{
	if(hit_type==ALife::eHitTypeStrike && P > 20.f)
	{
		xr_map<u16,SDoor>::iterator	   i=m_doors.begin(),e=m_doors.end();
	}
	xr_map   <u16,SDoor>::iterator i=m_doors.find(element);
	if(i!=m_doors.end())
	{
		// A door without a physics joint cannot open or visually break.
		// Damaging it only flips the logical state and can reach a null
		// joint in Break(); keep such doors intact regardless of
		// [damage_items].
		if (i->second.joint != nullptr)
		{
			i->second.Hit(P);
		}
		return true;
	}
	else return false;
}
void CCar::SDoor::Init()
{
	if (pcar == nullptr || bone_id == BI_NONE)
	{
		joint = nullptr;
		return;
	}

	update=false;
	float OpenTorqueFactor = pcar->m_doors_torque_factor;
	float HoldTorqueFactor = pcar->m_doors_hold_factor;
	float OpenVelFactor = pcar->m_doors_vel_factor;
	float LinearFactor = pcar->DoorsLinearFactor;
	float AngularFactor = pcar->DoorsAngularFactor;
	hold_at_speed = pcar->m_doors_hold_at_speed;
	// The [doors] table (and the veh_base_doors section it inherits from) is
	// the default for every leaf; a [bone_name] line below still overrides it.
	no_deactivate = pcar->m_doors_no_deactivate;
	dist_to_door_avlbl = pcar->m_doors_use_distance;
	NoEntryExit = pcar->DoorsNoEntryExit;
	NoOpenInside = pcar->DoorsNoOpenInside;
	NoOpenOutside = pcar->DoorsNoOpenOutside;
	spring_loaded_door = pcar->m_doors_spring_loaded;
	broken_door_handle = pcar->m_doors_broken_door_handle;
	lamba_door = pcar->m_doors_lamba_door;
	exclusive_group = pcar->m_doors_exclusive_group;

	// A door bone without a usable hinge never opens, but its [bone_name]
	// settings still control the use distance and the enter/exit flags.
	// Read them before the early return so a rigid door honours them too.
	IKinematics* pKinematics = smart_cast<IKinematics*>(pcar->Visual());
	CInifile* ini = pKinematics != nullptr ? pKinematics->LL_UserData() : nullptr;
	LPCSTR bone_name = pKinematics != nullptr ? pKinematics->LL_BoneName_dbg(bone_id) : nullptr;
	if (ini != nullptr && bone_name != nullptr && ini->section_exist(bone_name))
	{
		if (ini->line_exist(bone_name, "use_distance"))
			dist_to_door_avlbl = ini->r_float(bone_name, "use_distance");
		OpenTorqueFactor = ini->read_if_exists<float>(bone_name, "open_torque_factor", OpenTorqueFactor);
		HoldTorqueFactor = ini->read_if_exists<float>(bone_name, "hold_torque_factor", HoldTorqueFactor);
		OpenVelFactor = ini->read_if_exists<float>(bone_name, "open_vel_factor", OpenVelFactor);
		LinearFactor = ini->read_if_exists<float>(bone_name, "linear_factor", LinearFactor);
		AngularFactor = ini->read_if_exists<float>(bone_name, "angular_factor", AngularFactor);

		NoEntryExit = ini->read_if_exists<bool>(bone_name, "no_entry_exit", NoEntryExit);
		NoOpenInside = ini->read_if_exists<bool>(bone_name, "no_open_inside", NoOpenInside);
		NoOpenOutside = ini->read_if_exists<bool>(bone_name, "no_open_outside", NoOpenOutside);
		if (ini->line_exist(bone_name, "spring_loaded"))
			spring_loaded_door = !!ini->r_bool(bone_name, "spring_loaded");
		if (ini->line_exist(bone_name, "hold_at_speed"))
			hold_at_speed = !!ini->r_bool(bone_name, "hold_at_speed");
		if (ini->line_exist(bone_name, "broken_door_handle"))
			broken_door_handle = !!ini->r_bool(bone_name, "broken_door_handle");
		if (ini->line_exist(bone_name, "lamba_door"))
			lamba_door = !!ini->r_bool(bone_name, "lamba_door");
		if (ini->line_exist(bone_name, "exclusive_group"))
			exclusive_group = ini->r_string(bone_name, "exclusive_group");

		if (ini->line_exist(bone_name, "no_deactivate"))
			no_deactivate = !!ini->r_bool(bone_name, "no_deactivate");
	}

	auto BoneIt = pcar->bone_map.find(bone_id);
	joint = BoneIt != pcar->bone_map.end() ? BoneIt->second.joint : nullptr;
	ExitCollisionBounds.invalidate();
	CPhysicsElement* Element = BoneIt != pcar->bone_map.end() ? BoneIt->second.element : nullptr;
	if (pKinematics && Element && Element->isActive() && Element->numberOfGeoms())
	{
		// A rigid door can share the chassis element. Only a hinged leaf owns
		// the whole element when its collision is authored on child bones.
		const IPhysicsGeometry* Shape = pcar->PPhysicsShell()->get_GeomByID(bone_id);
		const bool OwnsElement = joint && joint->PSecond_element() == Element;
		if (Shape || OwnsElement)
		{
			Fmatrix BoneWorld;
			if (OwnsElement)
			{
				Element->GetGlobalTransformDynamic(&BoneWorld);
			}
			else
			{
				BoneWorld.mul_43(pcar->XFORM(), pKinematics->LL_GetTransform(bone_id));
			}
			Fmatrix ShapeWorld = BoneWorld;
			Fvector Size;
			if (Shape)
			{
				Shape->get_Box(ShapeWorld, Size);
			}
			else
			{
				get_box(Element, BoneWorld, Size, ShapeWorld.c);
			}
			Fmatrix WorldToBone;
			WorldToBone.invert(BoneWorld);
			ExitCollisionBounds.xform_set(WorldToBone.mulB_43(ShapeWorld));
			ExitCollisionBounds.m_halfsize.mul(Size, 0.5f);
		}
	}
	if (joint == nullptr || joint->PSecond_element() == nullptr)
	{
		// A door bone without a usable hinge can still be damaged and broken;
		// keep it as a non-physical door instead of dereferencing null later.
		joint = nullptr;
		return;
	}
	R_ASSERT2(joint->IsHingeJoint(),"Wrong door joint!!! Only simple joint valid for a door and only one axis can be active, check other axes are zerro limited !!!");
	joint->SetBackRef(&joint);
	joint->GetAxisDirDynamic(0, default_hinge_axis);
	joint->GetJointSDfactors(default_joint_sf, default_joint_df);
	joint->GetAxisSDfactors(default_axis_sf, default_axis_df, 0);
	Fvector door_axis;
	joint->GetAxisDirDynamic(0, door_axis);
	// A rigid door never plays these sounds, so only a jointed door creates them.
	if (ini != nullptr && bone_name != nullptr &&
		ini->section_exist("car_sound") && ini->line_exist("car_sound", "snd_volume"))
	{
		string128 door_line_open, door_line_close;
		xr_sprintf(door_line_open, "%s_open", bone_name);
		xr_sprintf(door_line_close, "%s_close", bone_name);
		// Not muffled in the cabin
		if (ini->line_exist("car_sound", door_line_open))
		{
			snd_door_open.create(ini->r_string("car_sound", door_line_open), st_Effect, sg_SourceType);
			snd_door_open.set_ignore_bus_shaders(true);
		}
		if (ini->line_exist("car_sound", door_line_close))
		{
			snd_door_close.create(ini->r_string("car_sound", door_line_close), st_Effect, sg_SourceType);
			snd_door_close.set_ignore_bus_shaders(true);
		}
	}
	Fmatrix door_transform;
	joint->PSecond_element()->InterpolateGlobalTransform(&door_transform);
	// The element transform is world-space here; the door math expects a car-local form.
	Fmatrix inv_car_form = pcar->XFORM();
	inv_car_form.invert();
	closed_door_form_in_object.mul(inv_car_form, door_transform);

	// Closed doors are deactivated and pinned by ClosedBoneCallback. Store
	// the closed pose relative to the door's parent element so the visual
	// follows a movable body joint instead of the car root.
	if (CPhysicsElement* Parent = joint->PFirst_element())
	{
		Fmatrix parent_transform;
		Parent->InterpolateGlobalTransform(&parent_transform);
		Fmatrix inv_parent_form;
		inv_parent_form.invert(parent_transform);
		closed_door_form_in_parent.mul(inv_parent_form, door_transform);
	}
	else
	{
		closed_door_form_in_parent.set(closed_door_form_in_object);
	}

	{
		Fvector WorldAxis;
		joint->GetAxisDirDynamic(0, WorldAxis);
		inv_car_form.transform_dir(hinge_axis_in_object, WorldAxis);
		hinge_axis_in_object.normalize();

		Fvector WorldAnchor;
		joint->GetAnchorDynamic(WorldAnchor);
		inv_car_form.transform_tiny(hinge_anchor_in_object, WorldAnchor);
	}
/////////////////////////////////////////////////////////////////////////////////
/////////////////////////////////////////////////////////////////////////////////
/////////////////////////////////////////////////////////////////////////////////
	Fvector jaxis, janchor;
	float lo_ext, hi_ext;
	joint->GetAxisDirDynamic(0, jaxis);
	joint->GetAnchorDynamic(janchor);
	joint->PSecond_element()->get_Extensions(jaxis, janchor.dotproduct(jaxis), lo_ext, hi_ext);
	door_plane_ext.x = hi_ext - lo_ext;

	const Fvector DoorAxes[3] = { door_transform.i, door_transform.j, door_transform.k };

	// The hinge is one of the door's local axes. Pick it by the largest
	// absolute component: the sign of the hinge direction depends on how the
	// bone was authored and must not decide which axis is treated as the hinge.
	const float HingeComponents[3] =
	{
		fabsf(DoorAxes[0].dotproduct(jaxis)),
		fabsf(DoorAxes[1].dotproduct(jaxis)),
		fabsf(DoorAxes[2].dotproduct(jaxis))
	};
	int HingeAxisIndex = 0;
	if (HingeComponents[1] > HingeComponents[HingeAxisIndex])
	{
		HingeAxisIndex = 1;
	}
	if (HingeComponents[2] > HingeComponents[HingeAxisIndex])
	{
		HingeAxisIndex = 2;
	}

	// Of the two axes perpendicular to the hinge, the longer one is the
	// direction from the hinge into the leaf; the other is the panel thickness.
	float door_dir_sign = 1.f;
	int LeafAxisIndex = (HingeAxisIndex + 1) % 3;
	float LeafExtent = -1.f;
	for (int Index = 0; Index < 3; ++Index)
	{
		if (Index == HingeAxisIndex)
		{
			continue;
		}

		joint->PSecond_element()->get_Extensions(DoorAxes[Index], janchor.dotproduct(DoorAxes[Index]), lo_ext, hi_ext);
		const float Extent = hi_ext - lo_ext;
		if (Extent > LeafExtent)
		{
			LeafExtent = Extent;
			door_dir_sign = hi_ext > -lo_ext ? 1.f : -1.f;
			LeafAxisIndex = Index;
		}
	}
	door_plane_ext.y = LeafExtent;
	door_plane_axes.x = HingeAxisIndex;
	door_plane_axes.y = LeafAxisIndex;

	switch(door_plane_axes.y) 
	{
		case 0:
			door_dir_in_door.set(door_dir_sign,0.f,0.f);
			break;
		case 1:
			door_dir_in_door.set(0.f,door_dir_sign,0.f);
			break;
		case 2:
			door_dir_in_door.set(0.f,0.f,door_dir_sign);
			break;
		default: NODEFAULT;
	}
///////////////////////////////////////////////////////////////////////////
//////////////////////////////////////////////////////////////////////////
	///////////////////////////define positive open///////////////////////////////////
	Fvector door_dir, Lever, PanelNormal;
	door_transform.transform_dir(door_dir, door_dir_in_door);

	// The direction from the hinge to the leaf centre of mass points into the
	// leaf independently of the extent-based width axis, whose sign can be
	// ambiguous for a short or centrally hinged leaf. Project out the hinge
	// axis so the lever lies in the door plane.
	Fvector HingeAxis = door_axis;
	HingeAxis.normalize();
	const Fvector& LeafCenter = joint->PSecond_element()->mass_Center();
	Lever.sub(LeafCenter, janchor);
	Lever.mad(HingeAxis, -Lever.dotproduct(HingeAxis));
	if (safe_normalize(Lever) && door_dir.dotproduct(Lever) < 0.f)
	{
		// The leaf extends to the other side of the hinge than the extent
		// based width axis assumed.
		door_dir.invert();
	}

	PanelNormal.crossproduct(door_dir, HingeAxis);
	safe_normalize(PanelNormal);

	// The leaf lies on the outside of the car body. Compare the panel normal
	// with the direction from the car origin to the leaf centre instead of
	// taking the body's extents along the normal: a hull element is often
	// symmetric around the door plane (for a hood the roof and the chassis
	// lie on opposite sides), and the larger side can flip between models.
	// The car origin is used rather than the parent element because a
	// recursive door's parent already lies outside the hull.
	// ODE negates the hinge angle relative to the rotation of the second body,
	// so a positive motor velocity moves the leaf along the panel normal
	// (the same side as Lever x HingeAxis). Thus the sign also selects which
	// hinge limit is the open one, and no embedded pos_open_invert is needed.
	Fvector ToLeaf;
	ToLeaf.sub(LeafCenter, pcar->XFORM().c);
	float Side = PanelNormal.dotproduct(ToLeaf);
	if (fabsf(Side) < 1e-3f && joint->PFirst_element() != nullptr)
	{
		// The leaf centre is almost in the door plane through the car origin;
		// fall back to the parent element's centre of mass.
		ToLeaf.sub(LeafCenter, joint->PFirst_element()->mass_Center());
		Side = PanelNormal.dotproduct(ToLeaf);
	}
	pos_open = Side < 0.f ? -1.f : 1.f;

	if(pos_open>0.f)
	{
		pos_open=1.f;
		joint->GetLimits(closed_angle,opened_angle,0);
		//	closed_angle+=2.f*M_PI/180.f;
		// Keep the same small margin as the opposite hinge direction; the old
		// 25% reduction made positive-side doors report "opened" long before
		// the actual limit and they visibly stopped short.
		opened_angle-=2.f*M_PI/180.f;
	}
	else
	{
		pos_open=-1.f;
		joint->GetLimits(opened_angle,closed_angle,0);
		opened_angle+=2.f*M_PI/180.f;
		closed_angle-=2.f*M_PI/180.f;
	}
	joint->GetLimits(default_opened_angle,default_closed_angle,0);
	// GetLimits returns the lower limit first and the upper limit second.
	// The opening direction depends on pos_open, so select the real open
	// limit explicitly instead of assuming default_opened_angle is always it.
	spring_opened_angle = (pos_open > 0.f) ? default_closed_angle : default_opened_angle;
	default_lin_resist = default_k_l * LinearFactor;
	default_ang_resist = default_k_w * AngularFactor;
	joint->PSecond_element()->SetAirResistance(default_lin_resist, default_ang_resist);
	saved_mass = joint->PSecond_element()->getMass();
	Fvector shoulder;

	shoulder.sub(door_transform.c,joint->PSecond_element()->mass_Center());
	torque=shoulder.magnitude()*joint->PSecond_element()->getMass()*OpenTorqueFactor*10.f;
	// A spring-loaded door holds with its opening torque. Only ordinary doors
	// use configurable static friction to resist gravity on slopes.
	clamp(HoldTorqueFactor, 0.f, 10.f);
	hold_torque = spring_loaded_door ? torque : torque * HoldTorqueFactor;
	a_vel=M_PI*OpenVelFactor;
	state=opened;
//	Close();
}
bool CCar::SDoor::Open()
{
	// A rigid door has no leaf to animate and always stays closed. Returning
	// before the exclusive-group check also keeps its configured group from
	// refusing a door that cannot open anyway.
	if (!joint)
		return true;

	// A door may only start opening while its exclusive group is free. A door
	// that is already opening or opened is never refused: stopping it would
	// leave a half-open leaf with a dead motor.
	if ((state == closed || state == closing) && !CanStartOpening())
		return false;

	switch(state) 
	{
	case closed:
			ClosedToOpening();
			PlaceInUpdate();
			[[fallthrough]];
	case closing:
			DeferredLatch = false;
			DeferredLegacy = false;
			LatchPendingStart = 0;
			if (LatchMode == LatchPending)
				LatchMode = LatchNone;
			OpenStartTime = Device.dwTimeGlobal;
			OpenForceReleased = false;
			state=opening;
			ApplyTorque(torque, a_vel);
			break;
	case opened:
	case opening: break;
	case broken : break;
	default: NODEFAULT;
	}

	return true;
}

bool CCar::SDoor::IsFullyOpen()
{
	if (state != opened)
		return false;

	// A blocked door releases its opening effort after the timeout and counts
	// as open from then on. Treat it as fully open so the exit path does not
	// restart the opening into the same obstacle.
	if (OpenForceReleased)
		return true;

	if (!joint || !joint->bActive)
		return false;

	const float Current = pos_open * GetAngle();
	const float Limit = pos_open * opened_angle;
	return Current >= Limit - 0.01f;
}

bool CCar::SDoor::Reopen()
{
	// A rigid door is already passable without a motor and its state must stay
	// closed, so the exit path has nothing to retry.
	if (!joint)
		return true;

	// The exit path retries a door that is not fully open. A door that has to
	// start from closed or closing obeys the exclusive group like Open() does.
	if ((state == closed || state == closing) && !CanStartOpening())
		return false;

	if (state == broken)
		return true;

	// A door can report `opened` while it has physically settled to a slightly
	// open position. Restart the opening from that position instead of waiting
	// for the old state machine.
	if (state == closed)
	{
		ClosedToOpening();
	}
	else
	{
		real_open_time = Device.dwTimeGlobal;
		real_close_time = 0;
	}

	// A retry is a new opening attempt, so a previous timeout must not leave
	// the door marked as open and without effort.
	OpenStartTime = Device.dwTimeGlobal;
	OpenForceReleased = false;

	Unlatch(EUnlatch::Open);
	EnsureHingeActive();
	RequestAirResistance(default_lin_resist, default_ang_resist);

	state = opening;
	PlaceInUpdate();
	ApplyTorque(torque, a_vel);
	return true;
}

bool CCar::SDoor::CanStartOpening() const
{
	if (!pcar || !exclusive_group.size())
		return true;

	// opening/opened/broken: the leaf is out of the doorway or will be soon,
	// so a second door of the same group must stay shut. A closing door is on
	// its way back and frees the group.
	for (const auto& DoorEntry : pcar->m_doors)
	{
		const SDoor& Other = DoorEntry.second;
		if (&Other == this || Other.exclusive_group != exclusive_group)
			continue;

		if (Other.state == opening || Other.state == opened || Other.state == broken)
			return false;
	}

	return true;
}

void CCar::SDoor::Close()
{
	if (!joint)
		return;

	switch(state)
	{
	case opened:
		PlaceInUpdate();
	case opening:
		state=closing;
		ApplyTorque(torque, -a_vel);
		PlaceInUpdate();
	case closed:
	case closing:
		break;
	default: NODEFAULT;
	}

}

void CCar::SDoor::PlaceInUpdate()
{
	if(update) return;
	pcar->m_doors_update.push_back(this);
	update=true;
}

void CCar::SDoor::RemoveFromUpdate()
{
	update=false;
}
void CCar::SDoor::Update()
{
	PROF_EVENT("Car.DoorPhysics");
	if (joint && joint->bActive)
	{
		float door_angle = GetAngle();
		switch (state)
		{
			case closing:
			{
				if (pos_open * closed_angle > pos_open * door_angle)
				{
					ClosingToClosed();

					// A no_deactivate door is pinned as soon as the leaf reaches
					// the stop instead of waiting the settle delay. TryLatch()
					// checks the pose itself, so a leaf that is blocked or still
					// swinging is left to the timer and the retry in the closed
					// branch; a plain closure no longer has a window where the
					// leaf can be pushed open.
					if (no_deactivate)
						Deactivate();
				}
				break;
			}
			case closed:
			{
				// A no_deactivate door that could not be pinned yet retries the
				// latch; until it succeeds the closing motor keeps the leaf on
				// the stop.
				if (no_deactivate && (LatchMode == LatchPending || DeferredLatch))
					RetryLatch();
				break;
			}
			case opening:
			{
				if (pos_open * opened_angle < pos_open * door_angle)
				{
					if (!spring_loaded_door)
						NeutralTorque(hold_torque);
					state = opened;
					break;
				}

				// Ordinary doors use a constant-force motor with no spring to
				// finish the movement. If something stops the leaf before the
				// open limit (geometry, another door, the actor), release the
				// effort instead of pressing the obstacle forever and count
				// the door as open, so it can still be closed or used to exit.
				if (!spring_loaded_door &&
					Device.dwTimeGlobal - OpenStartTime >= CarDoorOpenTimeoutMs)
				{
					NeutralTorque(hold_torque);
					OpenForceReleased = true;
					state = opened;
				}
				break;
			}
			case opened:
			{
				// Access flags do not affect the spring motor.
				if (spring_loaded_door)
				{
					// The hard hinge limit is the target, not opened_angle:
					// opened_angle is intentionally two degrees inside the limit
					// so the state machine can report "opened" before the leaf
					// hits the stop. spring_opened_angle selects the upper or
					// lower limit according to pos_open.
					const float Range = fabsf(spring_opened_angle - closed_angle);
					if (Range > EPS)
					{
						const float Error = pos_open * (spring_opened_angle - door_angle);
						const float Rate = pos_open * GetAngleRate();

						if (fabsf(Error) < CarDoorSpringSettleAngle &&
							fabsf(Rate) < CarDoorSpringSettleRate)
						{
							if (!hold_applied)
								NeutralTorque(hold_torque);
						}
						else if (Error > -CarDoorSpringSettleAngle)
						{
							// Drive only toward the open limit. A negative target
							// would pull the leaf closed after an overshoot, so the
							// result is clamped to zero. Damping the current rate
							// stops the constant-speed motor from hammering the
							// hinge stop and keeps the door body asleep once settled.
							float TargetVel = Error * (a_vel / Range) - Rate * CarDoorSpringDamping;
							clamp(TargetVel, 0.f, a_vel);
							ApplySpringTorque(torque, TargetVel);
						}
						else if (!hold_applied)
						{
							// The leaf is past the stop; let the hinge and the
							// static hold settle it instead of reversing the spring.
							NeutralTorque(hold_torque);
						}
					}
					break;
				}

				// A parked car must not lose the door hold. The moving-car
				// branch used to replace it with a near-zero motor force while
				// the car slowly rolled on a slope, and the door then closed
				// under gravity. hold_at_speed keeps the hold active even when
				// the car is moving. Apply it only once per stop so the motor
				// does not keep the physics shell awake every frame.
				if (hold_at_speed || !pcar->m_pPhysicsShell->isEnabled() || pcar->GetVelocityM() <= CarDoorHoldSpeed)
				{
					if (!hold_applied)
						NeutralTorque(hold_torque);
					break;
				}

				Fvector car_ang_vel;
				pcar->m_pPhysicsShell->get_AngularVel(car_ang_vel);
				const float odoor_trq = car_ang_vel.magnitude();
				const float odoor_vel = odoor_trq - pcar->GetVelocityM() * 0.8f;
				ApplyTorque(odoor_trq, odoor_vel);
				break;
			}
		}
		if (!spring_loaded_door &&
			Device.dwTimeGlobal - real_open_time > 1000 &&
			std::abs(GetAngleRate()) > 1.0f)
		{
			if (pos_open * closed_angle > pos_open * door_angle)
			{
				ClosingToClosed();

				// The same instant pin applies to a leaf that physics slammed
				// shut from any state, not only to a motor-driven closing.
				if (no_deactivate)
					Deactivate();
			}
		}
	}

	if (real_close_time && Device.dwTimeGlobal - real_close_time > 1000)
		Deactivate();

	if (snd_door_open._p)
	{
		if (snd_door_open.is_playing())
			snd_door_open.set_position(GetWorldPosition());
	}
	if (snd_door_close._p)
	{
		if (snd_door_close.is_playing())
			snd_door_close.set_position(GetWorldPosition());
	}
}

void CCar::SDoor::Use()
{
	switch(state) 
	{
		case opened:
		case opening: 
			Close();
			break;
		case closed: 
		case closing:
			if(broken_door_handle && !pcar->Owner())break;
			Open();
			break;
		default:	return;
	}
}

bool CCar::SDoor::Switch()
{
	switch(state) {
case opened:
	Close();
	return true;
case closed: 
	return Open();
default:	return false;
	}
}

void CCar::SDoor::ApplyTorque(float atorque,float aa_vel)
{
	RequestMotor(atorque, aa_vel, MotorWakeAlways, false);
}

void CCar::SDoor::ApplySpringTorque(float atorque,float aa_vel)
{
	RequestMotor(atorque, aa_vel, MotorWakeIfShellEnabled, false);
}

void CCar::SDoor::NeutralTorque(float atorque)
{
	RequestMotor(atorque, 0.f, MotorWakeNone, true);
}

void CCar::SDoor::RequestMotor(float Force, float Vel, EMotorWake Wake, bool Hold)
{
	if (IsDoorPhysicsProcessing())
	{
		DeferredMotor = true;
		DeferredMotorForce = Force;
		DeferredMotorVel = Vel;
		DeferredMotorHold = Hold;
		DeferredMotorWake = Wake;
		return;
	}

	DeferredMotor = false;
	DeferredMotorWake = MotorWakeNone;
	ApplyMotorNow(Force, Vel, Wake, Hold);
}

void CCar::SDoor::ApplyMotorNow(float Force, float Vel, EMotorWake Wake, bool Hold)
{
	if (joint == nullptr || !joint->bActive)
		return;

	CPhysicsElement* Element = joint->PSecond_element();
	if (Wake == MotorWakeAlways)
	{
		if (Element != nullptr)
			Element->Enable();
	}
	else if (Wake == MotorWakeIfShellEnabled)
	{
		// The door leaf may have gone to sleep while the shell is still active.
		// EnableObject() is a no-op when the shell is already active, so this
		// wakes only the leaf and lets the motor finish the return.
		if (Element != nullptr && !Element->isEnabled() &&
			pcar != nullptr && pcar->m_pPhysicsShell != nullptr &&
			pcar->m_pPhysicsShell->isEnabled())
		{
			Element->Enable();
		}
	}

	hold_applied = Hold;
	joint->SetNativeParam(CPhysicsJoint::EParam::MaxForce, 0, Force);
	joint->SetNativeParam(CPhysicsJoint::EParam::Velocity, 0, Vel * pos_open);
}

void CCar::SDoor::RequestAirResistance(float Linear, float Angular)
{
	if (IsDoorPhysicsProcessing())
	{
		DeferredAirResistance = true;
		DeferredAirResistanceLinear = Linear;
		DeferredAirResistanceAngular = Angular;
		return;
	}

	DeferredAirResistance = false;
	ApplyAirResistanceNow(Linear, Angular);
}

void CCar::SDoor::ApplyAirResistanceNow(float Linear, float Angular)
{
	if (joint == nullptr)
		return;

	if (CPhysicsElement* Leaf = joint->PSecond_element())
		Leaf->SetAirResistance(Linear, Angular);
}

void CCar::SDoor::ClosedToOpening(bool obuser)
{
	if (state != closed) return;

	// Some doors have no physics joint (for example, a door bone without a
	// hinge in the model). They can still be damaged and broken; only the
	// physics part of the opening must be skipped.
	if (joint == nullptr || joint->PSecond_element() == nullptr)
		return;

	// A pinned no_deactivate leaf must be released before it can move.
	Unlatch(EUnlatch::Open);
	EnsureHingeActive();

	if (snd_door_open._p && obuser)
	{
		snd_door_open.play_at_pos(pcar, GetWorldPosition(), sm_NoCarFactor | sm_NoOCC);
		snd_door_open.set_frequency(Random.randF(0.9f, 1.1f));
	}
	real_open_time = Device.dwTimeGlobal;
	real_close_time = 0;
	OpenStartTime = Device.dwTimeGlobal;
	OpenForceReleased = false;
	RequestAirResistance(default_lin_resist, default_ang_resist);
	//joint->SetLimits(default_opened_angle,default_closed_angle,0);
	//joint->PSecond_element()->set_ApplyByGravity(TRUE);
}

void CCar::SDoor::ClosingToClosed(bool obuser)
{
	if (state==closed) return;
	state = closed;
	if(!joint) return;
	real_close_time = Device.dwTimeGlobal;
	ApplyTorque(torque, -a_vel);

	if (snd_door_close._p && obuser)
	{
		snd_door_close.play_at_pos(pcar, GetWorldPosition(), sm_NoCarFactor | sm_NoOCC);
		snd_door_close.set_frequency(Random.randF(0.9f, 1.1f));
	}
	//joint->SetLimits(0,0,0);
	RequestAirResistance(0.0f, 0.0f);
	//joint->PSecond_element()->set_ApplyByGravity(FALSE);
	//RemoveFromUpdate();
}

void CCar::SDoor::ClosedBoneCallback(CBoneInstance* B)
{
	SDoor* Door = static_cast<SDoor*>(B->callback_param());
	if (Door == nullptr || Door->pcar == nullptr)
		return;

	if (CPhysicsElement* Parent = Door->joint != nullptr ? Door->joint->PFirst_element() : nullptr)
	{
		// The shell interpolation in VisualUpdate already writes each
		// element's global XFORM together with the car XFORM. Re-interpolating
		// the parent here can sample it at a different physics time and makes
		// the door jitter against a rigid parent.
		const Fmatrix& parent_world = Parent->XFORM();

		Fmatrix door_world;
		door_world.mul_43(parent_world, Door->closed_door_form_in_parent);

		Fmatrix inv_car = Door->pcar->XFORM();
		inv_car.invert();
		B->mTransform.mul_43(inv_car, door_world);
		return;
	}

	B->mTransform.set(Door->closed_door_form_in_object);
}

void CCar::SDoor::PinClosedPose()
{
	if (pcar == nullptr || joint == nullptr || bone_id == BI_NONE)
		return;

	IKinematics* K = PKinematics(pcar->Visual());
	if (K == nullptr || bone_id >= K->LL_BoneCount())
		return;

	CBoneInstance& B = K->LL_GetBoneInstance(bone_id);
	// The closed door is deactivated, so there is no physics callback. A
	// custom callback is needed: CalculateBones() would otherwise rebuild the
	// bone from its bind transform on the next frame and the leaf could snap
	// away from the car until the door is activated again.
	B.set_callback(bctCustom, ClosedBoneCallback, this, true);
	B.mTransform.set(closed_door_form_in_object);
}

void CCar::SDoor::RebuildFromSavedOrientation()
{
	if (pcar == nullptr || joint == nullptr || joint->PSecond_element() == nullptr)
		return;

	CPhysicsElement* Element = joint->PSecond_element();
	if (!Element->isActive())
		return;

	Fmatrix Before;
	Element->GetGlobalTransformDynamic(&Before);

	Fmatrix InvCar = pcar->XFORM();
	InvCar.invert();
	Fmatrix SavedLocal;
	SavedLocal.mul_43(InvCar, Before);

	Fvector Axis = hinge_axis_in_object;
	Axis.normalize();

	Fvector Helper = std::abs(Axis.x) < 0.9f ? Fvector().set(1.f, 0.f, 0.f) : Fvector().set(0.f, 1.f, 0.f);
	Fvector Probe;
	Probe.crossproduct(Axis, Helper);
	if (!safe_normalize(Probe))
		return;

	Fvector BindProbe;
	Fvector SavedProbe;
	closed_door_form_in_object.transform_dir(BindProbe, Probe);
	SavedLocal.transform_dir(SavedProbe, Probe);

	const float CosAngle = BindProbe.dotproduct(SavedProbe);
	Fvector Cross;
	Cross.crossproduct(BindProbe, SavedProbe);
	const float SinAngle = Axis.dotproduct(Cross);
	const float Angle = atan2f(SinAngle, CosAngle);

	Fmatrix Rot;
	Rot.rotation(Axis, Angle);

	Fmatrix Target = closed_door_form_in_object;
	Fvector AxisI;
	Fvector AxisJ;
	Fvector AxisK;
	Rot.transform_dir(AxisI, Target.i);
	Rot.transform_dir(AxisJ, Target.j);
	Rot.transform_dir(AxisK, Target.k);
	Target.i = AxisI;
	Target.j = AxisJ;
	Target.k = AxisK;

	Fvector Relative;
	Relative.sub(Target.c, hinge_anchor_in_object);
	Fvector Rotated;
	Rot.transform_tiny(Rotated, Relative);
	Target.c.add(hinge_anchor_in_object, Rotated);

	Fmatrix World;
	World.mul_43(pcar->XFORM(), Target);
	Element->SetTransform(World, mh_clear);
	Element->ResetInterpolation();
	Element->set_LinearVel(Fvector().set(0.f, 0.f, 0.f));
	Element->set_AngularVel(Fvector().set(0.f, 0.f, 0.f));
}

CPhysicsShell* CCar::SDoor::GetDoorShell() const
{
	if (joint != nullptr)
	{
		if (CPhysicsShell* Shell = joint->JointShell())
			return Shell;

		if (CPhysicsElement* Leaf = joint->PSecond_element())
		{
			if (CPhysicsShell* Shell = Leaf->PhysicsShell())
				return Shell;
		}
	}

	if (pcar != nullptr)
		return pcar->m_pPhysicsShell;

	return nullptr;
}

bool CCar::SDoor::IsLatchPermanentlyImpossible() const
{
	if (joint == nullptr)
		return true;

	CPhysicsElement* Parent = joint->PFirst_element();
	CPhysicsElement* Leaf = joint->PSecond_element();
	if (Parent == nullptr || Leaf == nullptr)
		return true;

	// Latching needs a dynamic parent; a fixed parent always uses the legacy
	// deactivation path.
	if (Parent->isFixed())
		return true;

	// The physics backend decides whether the leaf and its parent were split apart for good.
	CPhysicsShell* Shell = GetDoorShell();
	return Shell != nullptr && Shell->GetWeldState(Parent, Leaf) == CPhysicsShell::EWeldState::Impossible;
}

bool CCar::SDoor::CanLatch() const
{
	if (!no_deactivate || joint == nullptr || LatchJoint != nullptr)
		return false;

	if (IsDoorPhysicsProcessing() || IsLatchPermanentlyImpossible())
		return false;

	CPhysicsElement* Leaf = joint->PSecond_element();
	CPhysicsElement* Parent = joint->PFirst_element();
	if (Leaf == nullptr || Parent == nullptr || !Leaf->isActive() || !Parent->isActive())
		return false;

	// The latch is owned by the door shell; the backend reports whether both
	// bodies can be linked right now.
	CPhysicsShell* Shell = GetDoorShell();
	return Shell != nullptr && Shell->GetWeldState(Parent, Leaf) == CPhysicsShell::EWeldState::Ready;
}

bool CCar::SDoor::SnapLeafToClosedPose()
{
	if (joint == nullptr || joint->PSecond_element() == nullptr)
		return false;

	CPhysicsElement* Leaf = joint->PSecond_element();
	if (!Leaf->isActive())
		return false;

	Fmatrix DoorWorld;
	if (!GetClosedDoorWorld(DoorWorld))
		return false;

	Leaf->SetTransform(DoorWorld, mh_clear);
	Leaf->ResetInterpolation();

	// Body velocity is measured at the center of mass, which moves around
	// the parent even when the door is locked and the car is just turning.
	Fvector Linear(0.f, 0.f, 0.f);
	Fvector Angular(0.f, 0.f, 0.f);
	CPhysicsElement* Parent = joint->PFirst_element();
	if (Parent && Parent->isActive() && Parent->isEnabled())
	{
		Parent->GetPointVel(Linear, Leaf->mass_Center());
		Parent->get_AngularVel(Angular);
	}
	Leaf->set_LinearVel(Linear);
	Leaf->set_AngularVel(Angular);
	return true;
}

bool CCar::SDoor::TryLatch()
{
	if (IsDoorPhysicsProcessing())
		return false;

	if (DeferredBreak || DeferredRepair)
		return false;

	if (!CanLatch())
		return false;

	// Pinning a leaf that is still swinging would freeze it in mid-air, so wait
	// until it is close enough to the closed pose.
	if (!IsAtClosedPose(CarDoorLatchAngle))
		return false;

	if (!SnapLeafToClosedPose())
		return false;

	CPhysicsElement* Leaf = joint->PSecond_element();
	CPhysicsElement* Parent = joint->PFirst_element();
	CPhysicsShell* Shell = GetDoorShell();
	if (Shell == nullptr)
		return false;

	IPHWeld* NewJoint = Shell->CreateWeld(Parent, Leaf);
	if (NewJoint == nullptr)
		return false;

	LatchJoint = NewJoint;

	// The hinge is no longer needed while the leaf is pinned, and it would
	// otherwise fight the fixed joint. Only deactivate it after the fixed joint
	// has been registered so a failure leaves the door on its hinge.
	joint->Deactivate();

	// The fixed joint holds the leaf; keep it enabled only when its parent is
	// simulated, so a loaded sleeping shell is not woken by a single door leaf.
	if (Parent->isEnabled())
		Leaf->WakeBody();

	LatchMode = LatchFixed;
	LatchPendingStart = 0;
	DeferredLatch = false;
	DeferredUnlatch = EUnlatch::None;
	DeferredActivate = false;
	DeferredMotor = false;
	DeferredMotorWake = MotorWakeNone;
	DeferredAirResistance = false;

	RemoveFromUpdate();
	real_close_time = 0;
	return true;
}

void CCar::SDoor::RetryLatch()
{
	if (!no_deactivate || joint == nullptr || joint->PSecond_element() == nullptr)
		return;

	if (IsLatched() || LatchMode == LatchLegacy)
	{
		RemoveFromUpdate();
		real_close_time = 0;
		return;
	}

	const u32 Now = Device.dwTimeGlobal;

	if (IsDoorPhysicsProcessing())
	{
		LatchMode = LatchPending;
		if (LatchPendingStart == 0)
			LatchPendingStart = Now;
		DeferredLatch = true;
		real_close_time = 0;
		PlaceInUpdate();
		ApplyTorque(torque, -a_vel);
		return;
	}

	DeferredLatch = false;

	if (TryLatch())
		return;

	if (IsLatchPermanentlyImpossible())
	{
		DeactivateLegacy();
		return;
	}

	if (joint->bActive && std::abs(GetAngle() - closed_angle) > 2.f * CarDoorLatchAngle)
	{
		// A leaf that is far from the closed stop was pushed open, so this is
		// an ordinary interrupted closing rather than a stuck latch. Return the
		// door to closing and let the motor bring it back; the latch is tried
		// again when the leaf reaches the closed pose.
		LatchMode = LatchNone;
		LatchPendingStart = 0;
		real_close_time = 0;
		state = closing;
		PlaceInUpdate();
		ApplyTorque(torque, -a_vel);
		return;
	}

	if (LatchPendingStart == 0)
		LatchPendingStart = Now;

	if (Now - LatchPendingStart >= CarDoorLatchGiveUpMs)
	{
		DeactivateLegacy();
		return;
	}

	// The leaf is at the stop but cannot be pinned yet (its bodies are not in
	// a world). Keep the closing motor and retry for a while before falling
	// back to the old scheme.
	LatchMode = LatchPending;
	real_close_time = 0;
	PlaceInUpdate();
	ApplyTorque(torque, -a_vel);
}

void CCar::SDoor::RemoveLatchJoint()
{
	if (LatchJoint == nullptr)
		return;

	// The weld leaves the door shell it was added to as it is destroyed.
	xr_delete(LatchJoint);
}

void CCar::SDoor::ClearDeferredPhysics()
{
	DeferredUnlatch = EUnlatch::None;
	DeferredLatch = false;
	DeferredLegacy = false;
	DeferredActivate = false;
	DeferredBreak = false;
	DeferredRepair = false;
	DeferredReleaseLatch = false;
	DeferredMotor = false;
	DeferredMotorWake = MotorWakeNone;
	DeferredAirResistance = false;
}

void CCar::SDoor::Unlatch(EUnlatch Action)
{
	const bool HadLatchJoint = (LatchJoint != nullptr);
	LatchMode = LatchNone;
	LatchPendingStart = 0;
	DeferredLatch = false;
	DeferredLegacy = false;
	DeferredActivate = false;
	DeferredMotor = false;
	DeferredMotorWake = MotorWakeNone;
	DeferredAirResistance = false;

	if (!HadLatchJoint)
	{
		DeferredUnlatch = EUnlatch::None;
		return;
	}

	if (IsDoorPhysicsProcessing())
	{
		DeferredUnlatch = Action;
		return;
	}

	UnlatchNow(Action);
}

void CCar::SDoor::UnlatchNow(EUnlatch Action)
{
	DeferredUnlatch = EUnlatch::None;
	RemoveLatchJoint();

	if (joint != nullptr && !joint->bActive)
	{
		CPhysicsElement* Leaf = joint->PSecond_element();
		if (Leaf != nullptr && Leaf->isActive())
		{
			// A loaded pose or a shell about to fracture must stay untouched.
			// For opening, remove any weld drift before creating the hinge.
			if (Action == EUnlatch::Open)
			{
				SnapLeafToClosedPose();
			}
			joint->Activate();
			Leaf->WakeBody();
		}
	}
}

void CCar::SDoor::ReleaseLatch()
{
	DeferredLatch = false;
	LatchPendingStart = 0;
	LatchMode = LatchNone;

	if (IsDoorPhysicsProcessing())
	{
		DeferredReleaseLatch = true;
		DeferredUnlatch = EUnlatch::None;
		DeferredLegacy = false;
		DeferredActivate = false;
		DeferredBreak = false;
		DeferredRepair = false;
		DeferredMotor = false;
		DeferredMotorWake = MotorWakeNone;
		DeferredAirResistance = false;
		return;
	}

	ReleaseLatchNow();
}

void CCar::SDoor::ReleaseLatchNow()
{
	RemoveLatchJoint();

	// The shell is being torn down: the hinge stays dead.
	LatchMode = LatchNone;
	LatchPendingStart = 0;
	ClearDeferredPhysics();
}

bool CCar::SDoor::IsAtClosedPose(float MaxAngle)
{
	if (joint == nullptr || joint->PSecond_element() == nullptr)
		return false;

	CPhysicsElement* Leaf = joint->PSecond_element();
	if (!Leaf->isActive())
		return false;

	Fmatrix ClosedWorld;
	if (!GetClosedDoorWorld(ClosedWorld))
		return false;

	Fmatrix DoorForm;
	Leaf->GetGlobalTransformDynamic(&DoorForm);

	Fvector DoorDir;
	Fvector ClosedDir;
	DoorForm.transform_dir(DoorDir, door_dir_in_door);
	ClosedWorld.transform_dir(ClosedDir, door_dir_in_door);

	if (!safe_normalize(DoorDir) || !safe_normalize(ClosedDir))
		return false;

	float Dot = DoorDir.dotproduct(ClosedDir);
	clamp(Dot, -1.f, 1.f);
	return acosf(Dot) <= MaxAngle;
}

void CCar::SDoor::DeactivateLegacy()
{
	if (IsDoorPhysicsProcessing())
	{
		ClearDeferredPhysics();
		DeferredLegacy = true;
		LatchMode = LatchLegacy;
		LatchPendingStart = 0;
		real_close_time = 0;
		return;
	}

	DeactivateLegacyNow();
}

void CCar::SDoor::DeactivateLegacyNow()
{
	// A latched child leaf is pinned to this element's body; its fixed joint
	// would dangle once that body is destroyed.
	if (joint != nullptr)
	{
		if (CPhysicsElement* Leaf = joint->PSecond_element())
		{
			if (pcar != nullptr)
			{
				for (auto& DoorEntry : pcar->m_doors)
				{
					SDoor& Child = DoorEntry.second;
					if (&Child == this || Child.joint == nullptr)
						continue;

					if (Child.joint->PFirst_element() == Leaf)
					{
						Child.RemoveLatchJoint();
						Child.DeactivateLegacyNow();
					}
				}
			}
		}
	}

	RemoveLatchJoint();
	LatchMode = LatchLegacy;
	ClearDeferredPhysics();
	LatchPendingStart = 0;

	if (joint != nullptr)
	{
		// A latch that was just released leaves the hinge dead while the leaf
		// element is still alive; deactivate the element either way so its body
		// does not fall out of the shell.
		if (CPhysicsElement* Leaf = joint->PSecond_element())
		{
			if (Leaf->isActive())
				Leaf->Deactivate();
		}
		joint->Deactivate();
	}

	RemoveFromUpdate();
	real_close_time = 0;
	PinClosedPose();
}

void CCar::SDoor::Deactivate()
{
	if (state != closed) return;
	if (!joint) return;

	if (no_deactivate)
	{
		RetryLatch();
		return;
	}

	DeactivateLegacy();
}

void CCar::SDoor::EnsureHingeActive()
{
	if (joint == nullptr || joint->PSecond_element() == nullptr)
		return;

	if (IsDoorPhysicsProcessing())
	{
		DeferredActivate = true;
		return;
	}

	ActivateHingeNow();
}

void CCar::SDoor::ActivateHingeNow()
{
	if (joint == nullptr)
		return;

	CPhysicsElement* Leaf = joint->PSecond_element();
	if (Leaf == nullptr)
		return;

	if (!Leaf->isActive())
	{
		if (pcar != nullptr && pcar->m_pPhysicsShell != nullptr)
			pcar->m_pPhysicsShell->Enable();

		IKinematics* pKinematics = pcar != nullptr ? PKinematics(pcar->Visual()) : nullptr;
		if (pKinematics != nullptr && bone_id != BI_NONE)
		{
			Fmatrix door_form;
			pKinematics->Bone_GetAnimPos(door_form, u16(bone_id), u8(-1), false);
			Leaf->mXFORM.set(door_form);
		}

		Fmatrix root_form;
		if (pcar != nullptr && pcar->m_pPhysicsShell != nullptr)
			pcar->m_pPhysicsShell->GetGlobalTransformDynamic(&root_form);
		else
			root_form.identity();

		Leaf->Activate(root_form, true);
		if (!joint->bActive)
			joint->Activate();
	}
	else
	{
		if (!joint->bActive)
			joint->Activate();
		Leaf->WakeBody();
	}
}

void CCar::SDoor::ApplyBreakHingeNow()
{
	if (joint == nullptr || !joint->bActive)
		return;

	Fvector v;
	float sf, df;
	joint->GetAxisDirDynamic(0, v);
	v.x += 0.1f;
	v.y += 0.1f;
	v.z += 0.1f;
	v.normalize();
	joint->SetHingeAxisDynamic(v);
	joint->GetJointSDfactors(sf, df);
	sf /= 30.f;
	df *= 8.f;
	joint->SetJointSDfactors(sf, df);
	joint->GetAxisSDfactors(sf, df, 0);
	sf /= 20.f;
	df *= 8.f;
	joint->SetAxisSDfactors(sf, df, 0);
	float lo, hi;
	joint->GetLimits(lo, hi, 0);
	if (pos_open > 0.f)
		joint->SetLimits(lo + M_PI / 4.f, hi, 0);
	else
		joint->SetLimits(lo, hi - M_PI / 4.f, 0);
}

void CCar::SDoor::ApplyRepairHingeNow()
{
	if (joint == nullptr || !joint->bActive)
		return;

	joint->SetHingeAxisDynamic(default_hinge_axis);
	joint->SetJointSDfactors(default_joint_sf, default_joint_df);
	joint->SetAxisSDfactors(default_axis_sf, default_axis_df, 0);
	joint->SetLimits(default_opened_angle, default_closed_angle, 0);
}

void CCar::SDoor::FlushDeferredPhysics()
{
	if (IsDoorPhysicsProcessing())
		return;

	if (DeferredReleaseLatch)
	{
		ReleaseLatchNow();
		return;
	}

	if (DeferredLegacy)
	{
		DeactivateLegacyNow();
		return;
	}

	if (DeferredUnlatch != EUnlatch::None)
	{
		UnlatchNow(DeferredUnlatch);
	}

	if (DeferredActivate)
	{
		DeferredActivate = false;
		ActivateHingeNow();
	}

	if (DeferredRepair)
	{
		DeferredRepair = false;
		ApplyRepairHingeNow();
	}

	if (DeferredBreak)
	{
		DeferredBreak = false;
		ApplyBreakHingeNow();
	}

	if (DeferredLatch)
		RetryLatch();

	if (DeferredMotor)
	{
		const float Force = DeferredMotorForce;
		const float Vel = DeferredMotorVel;
		const bool Hold = DeferredMotorHold;
		const EMotorWake Wake = DeferredMotorWake;
		DeferredMotor = false;
		DeferredMotorWake = MotorWakeNone;
		ApplyMotorNow(Force, Vel, Wake, Hold);
	}

	if (DeferredAirResistance)
	{
		const float Linear = DeferredAirResistanceLinear;
		const float Angular = DeferredAirResistanceAngular;
		DeferredAirResistance = false;
		ApplyAirResistanceNow(Linear, Angular);
	}
}


float CCar::SDoor::GetAngleRate()
{
	if (!joint || !joint->bActive) return 0.f;
	return joint->GetAxisAngleRate(0);
}
float CCar::SDoor::GetAngle()
{
	if(!joint||!joint->bActive) return 0.f;
	return joint->GetAxisAngle(0);
}

namespace CarDoorExit
{
	static bool HasFace(const Fvector& Half)
	{
		// A flat panel has a normal; a single vertex or a line does not.
		return (Half.x > EPS_L) + (Half.y > EPS_L) + (Half.z > EPS_L) >= 2;
	}
}

bool CCar::SDoor::GetLocalDoorBounds(Fobb& OutBounds) const
{
	if (pcar == nullptr || bone_id == BI_NONE)
		return false;

	// The cached visual bounds describe the whole leaf, including vertices
	// that are not part of the bone OBB. They are already in the door's bind
	// space, so no extra rotation is needed.
	if (ExitAreaValid)
	{
		Fvector Center;
		Fvector Half;
		ExitArea.get_CD(Center, Half);

		if (CarDoorExit::HasFace(Half))
		{
			OutBounds.m_rotate.identity();
			OutBounds.m_translate = Center;
			OutBounds.m_halfsize = Half;
			return true;
		}
	}

	IKinematics* K = PKinematics(pcar->Visual());
	if (K == nullptr || bone_id >= K->LL_BoneCount())
		return false;

	OutBounds = K->LL_GetData(bone_id).obb;
	return CarDoorExit::HasFace(OutBounds.m_halfsize);
}

Fvector CCar::SDoor::GetWorldPosition()
{
	if (pcar == nullptr)
		return Fvector().set(0.f, 0.f, 0.f);

	IKinematics* K = PKinematics(pcar->Visual());
	if (K == nullptr || bone_id == BI_NONE || bone_id >= K->LL_BoneCount())
		return pcar->XFORM().c;

	// A rigid door never moves, so its visual leaf centre is a better aim and
	// distance point than the bone pivot, which often sits on the hinge.
	if (joint == nullptr && pcar->bones_bind_forms.size() > bone_id)
	{
		Fobb Bounds;
		if (GetLocalDoorBounds(Bounds))
		{
			Fmatrix DoorForm;
			DoorForm.mul(pcar->XFORM(), pcar->bones_bind_forms[bone_id]);
			Fvector Center;
			DoorForm.transform_tiny(Center, Bounds.m_translate);
			return Center;
		}
	}

	Fmatrix BoneMatrix;
	Fmatrix BoneMatrixRes;
	Fobb BoneOBB = K->LL_GetBox(bone_id);
	BoneOBB.xform_get(BoneMatrix);
	BoneMatrixRes.mul(K->LL_GetTransform(bone_id), BoneMatrix);
	BoneMatrix.mul(pcar->XFORM(), BoneMatrixRes);
	return BoneMatrix.c;
}

Fvector CCar::SDoor::GetClosedWorldPosition()
{
	// A rigid door is always in its closed bind pose.
	if (joint == nullptr)
		return GetWorldPosition();

	if (pcar == nullptr || pcar->bones_bind_forms.empty() || bone_id == BI_NONE)
		return GetWorldPosition();

	IKinematics* K = PKinematics(pcar->Visual());
	if (K == nullptr || bone_id >= K->LL_BoneCount())
		return GetWorldPosition();

	const Fmatrix* DoorForm = nullptr;
	if (joint != nullptr)
		DoorForm = &closed_door_form_in_object;
	else if (pcar->bones_bind_forms.size() > bone_id)
		DoorForm = &pcar->bones_bind_forms[bone_id];

	if (DoorForm == nullptr)
		return GetWorldPosition();

	Fmatrix BoneMatrix;
	Fobb BoneOBB = K->LL_GetBox(bone_id);
	BoneOBB.xform_get(BoneMatrix);
	Fmatrix BoneMatrixRes;
	BoneMatrixRes.mul(*DoorForm, BoneMatrix);
	BoneMatrix.mul(pcar->XFORM(), BoneMatrixRes);
	return BoneMatrix.c;
}

bool CCar::SDoor::IsDistOfSight(const Fvector& pos)
{
	if (GetWorldPosition().distance_to(pos) <= dist_to_door_avlbl)
		return true;

	return false;
}

bool CCar::SDoor::IsLineOfSight()
{
	Fvector diff;
	diff.sub(Fvector(GetWorldPosition()), Fvector(Device.vCameraPosition));
	if (!safe_normalize(diff)) return false;
	float ang_diff_H				= angle_difference(Device.vCameraDirection.getH(), diff.getH());
	float ang_diff_P				= angle_difference(Device.vCameraDirection.getP(), diff.getP());
	if(ang_diff_H <= 1.2f && ang_diff_P <= 1.2f)
		return true;

	return false;
}

bool CCar::SDoor::IsFront(const Fvector& pos,const Fvector& dir)
{
	if (pcar == nullptr || pcar->bones_bind_forms.empty() || bone_id == BI_NONE || bone_id >= pcar->bones_bind_forms.size())
		return false;

	Fvector tdir;tdir.set(pcar->XFORM().i);if(tdir.dotproduct(dir)<0.f)tdir.invert();
	Fmatrix pf;
	pf.mul(pcar->XFORM(),pcar->bones_bind_forms[bone_id]);
	Fvector dif,dif1;
	dif.sub(pf.c,pos);
	pcar->Center(dif1);
	Fvector c_to_d;c_to_d.sub(pf.c,dif1);

	dif1.sub(pos);
	dif.normalize_safe();
	return (dif1.dotproduct(tdir)>dif.dotproduct(tdir) && abs(c_to_d.dotproduct(tdir)) < dif1.dotproduct(tdir) );
}
bool CCar::SDoor::IsInArea(const Fvector& pos,const Fvector& dir)
{
	if (pcar == nullptr || pcar->bones_bind_forms.empty() || bone_id == BI_NONE || bone_id >= pcar->bones_bind_forms.size())
		return false;
	if(!joint)
	{
		if(!IsFront(pos,dir))return false;

		IKinematics* K=PKinematics(pcar->Visual());
		//CBoneInstance bi=K->LL_GetBoneInstance(bone_id);
		//CBoneData& bd=K->LL_GetData(bone_id);
		//		Fobb bb=bd.obb;
		Fvector tdir;tdir.set(pcar->XFORM().i);if(tdir.dotproduct(dir)<0.f)tdir.invert();
		Fmatrix pf;
		pf.mul(pcar->XFORM(),pcar->bones_bind_forms[bone_id]);
		Fvector dif,dif1;
		dif.sub(pf.c,pos);
		pcar->Center(dif1);
		Fvector c_to_d;c_to_d.sub(pf.c,dif1);
		dif1.sub(pos);
		return 2.f*abs(c_to_d.dotproduct(pcar->XFORM().i))>abs(dif1.dotproduct(pcar->XFORM().i));
	}
	Fmatrix closed_door_form,door_form;
	Fvector closed_door_dir,door_dir,anchor_to_pos,door_axis;
	if (joint && joint->bActive)
	{
		joint->GetAxisDirDynamic(0, door_axis);
		joint->PSecond_element()->InterpolateGlobalTransform(&door_form);
	}

	closed_door_form.mul(pcar->XFORM(),closed_door_form_in_object);
	closed_door_form.transform_dir(closed_door_dir,door_dir_in_door);
	//closed_door_form_in_object.transform_dir(closed_door_dir,door_dir_in_door);
	//pcar->XFORM().transform_dir(closed_door_dir);


	door_form.transform_dir(door_dir,door_dir_in_door);
	safe_normalize(door_dir);
	safe_normalize(closed_door_dir);
	float cprg=door_dir.dotproduct(door_form.c);
	float loe,hie;
	if (joint && joint->bActive)
		joint->PSecond_element()->get_Extensions(door_dir,cprg,loe,hie);
	float signum=(hie>-loe) ? 1.f : -1.f;

	Fvector closed_door_norm,door_norm;
	closed_door_norm.crossproduct(door_axis,closed_door_dir);
	door_norm.crossproduct(door_axis,door_dir);
	anchor_to_pos.sub(pos,closed_door_form.c);
	float a,b,c;
	a=anchor_to_pos.dotproduct(closed_door_dir)*signum;
	b=anchor_to_pos.dotproduct(door_dir)*signum;
	c= anchor_to_pos.dotproduct(closed_door_norm)*anchor_to_pos.dotproduct(door_norm);
	if(
		a	<	(signum>0.f ? hie : -loe)	&&	a	>	0.f	&&
		b	<	(signum>0.f ? hie : -loe)	&&	b	>	0.f	&&
		anchor_to_pos.dotproduct(closed_door_norm)*anchor_to_pos.dotproduct(door_norm)<0.f
		)return true;
	else return false;
}

bool CCar::SDoor::CanExit(const Fvector& pos, const Fvector& dir, bool& DirectHit)
{
	DirectHit = false;
	if ((state == closed && joint) || pcar->GetTrunkBone() == bone_id || NoEntryExit)
	{
		return false;
	}

	// A miss on a real leaf must not fall through to its larger collision or bounds.
	if (joint && ExitAreaValid && pcar->HasFirstCam() && !pcar->IsGunnerActive())
	{
		DirectHit = RayHitsClosedDoor(pos, dir);
		return DirectHit;
	}

	// Keep the original pass test and lower-priority bounds fallback for rigid
	// doors, leaves without mesh data and exits from other cameras.
	DirectHit = TestPass(pos, dir);
	return DirectHit || ((state == opened || state == opening || state == broken) && IsExitThroughDoor(pos, dir));
}

bool CCar::SDoor::RayHitsClosedDoor(const Fvector& Pos, const Fvector& Dir, float* HitDistance)
{
	IKinematics* K = PKinematics(pcar->Visual());
	if (!K || bone_id >= K->LL_BoneCount())
	{
		return false;
	}

	// Match ClosedBoneCallback's interpolated pose, including moving cabs.
	Fmatrix ClosedWorld;
	if (CPhysicsElement* Parent = joint->PFirst_element())
	{
		ClosedWorld.mul_43(Parent->XFORM(), closed_door_form_in_parent);
	}
	else
	{
		ClosedWorld.mul_43(pcar->XFORM(), closed_door_form_in_object);
	}

	Fmatrix WorldToDoor;
	WorldToDoor.invert(ClosedWorld);
	Fvector LocalPos, LocalDir, BoxHit;
	WorldToDoor.transform_tiny(LocalPos, Pos);
	WorldToDoor.transform_dir(LocalDir, Dir);
	if (!safe_normalize(LocalDir) || ExitArea.Pick2(LocalPos, LocalDir, BoxHit) == Fbox::rpNone)
	{
		return false;
	}

	// Carry the ray from the closed leaf to the current leaf in model space.
	// PickBone can then test the live mesh without changing the skeleton.
	K->CalculateBones(TRUE);
	const Fmatrix& Current = K->LL_GetTransform(bone_id);
	Fvector ModelPos, ModelDir;
	Current.transform_tiny(ModelPos, LocalPos);
	Current.transform_dir(ModelDir, LocalDir);

	float Range = pcar->Radius() * 2.f;
	bool Found = false;
	const u16 BoneCount = K->LL_BoneCount();
	for (u16 Bone = 0; Bone < BoneCount; ++Bone)
	{
		if (!K->LL_GetBoneVisible(Bone) || pcar->GetDoorBone(Bone) != bone_id)
		{
			continue;
		}

		IKinematics::pick_result Hit;
		if (K->PickBone(Fidentity, Hit, Range, ModelPos, ModelDir, Bone) && Hit.dist > 0.f && Hit.dist < Range)
		{
			if (!HitDistance)
			{
				return true;
			}
			Range = Hit.dist;
			*HitDistance = Range;
			Found = true;
		}
	}

	return Found;
}

void CCar::SDoor::BuildExitArea()
{
	ExitArea.invalidate();
	ExitAreaValid = false;

	IKinematics* K = PKinematics(pcar->Visual());
	if (!K || bone_id == BI_NONE || bone_id >= K->LL_BoneCount())
		return;

	// Cache the visual bounds in the door's bind space, not in the current
	// model pose. A car loaded from a save may already have this door open, and
	// the doorway must still be where the closed door was.
	Fmatrix DoorCurrent = K->LL_GetTransform(bone_id);
	Fmatrix DoorCurrentInv;
	DoorCurrentInv.invert(DoorCurrent);

	u32 VertexCount = 0;
	for (auto& Bone : *K->LL_Bones())
	{
		const u16 TestBone = Bone.second;
		if (pcar->GetDoorBone(TestBone) != bone_id)
			continue;

		xr_vector<Fvector> Vertices;
		K->EnumBoneVertices(Vertices, TestBone);
		VertexCount += u32(Vertices.size());
		for (const Fvector& Vertex : Vertices)
		{
			Fvector Local;
			DoorCurrentInv.transform_tiny(Local, Vertex);
			ExitArea.modify(Local);
		}
	}

	ExitAreaValid = VertexCount > 0;
}

bool CCar::SDoor::IsExitThroughDoor(const Fvector& pos, const Fvector& dir, float* HitDistance)
{
	if (pcar->bones_bind_forms.empty() || bone_id == BI_NONE || bone_id >= pcar->bones_bind_forms.size())
		return false;

	IKinematics* K = PKinematics(pcar->Visual());
	if (!K || bone_id >= K->LL_BoneCount())
		return false;

	Fvector RayDir = dir;
	if (!safe_normalize(RayDir))
		return false;

	// The visual door bounds include the transparent upper insert, which may
	// not be part of the physics bone OBB. BuildExitArea() caches the bounds in
	// the door's bind space, so the test stays inside the place where the door
	// was even when the door itself is already open.
	if (ExitAreaValid)
	{
		Fvector Center, Half;
		ExitArea.get_CD(Center, Half);

		Fobb LocalOBB;
		LocalOBB.m_rotate.identity();
		LocalOBB.m_translate = Center;
		LocalOBB.m_halfsize = Half;

		Fmatrix DoorForm;
		DoorForm.mul(pcar->XFORM(), pcar->bones_bind_forms[bone_id]);

		Fobb WorldOBB;
		WorldOBB.transform(LocalOBB, DoorForm);

		float Distance = dist_to_door_avlbl;
		if (WorldOBB.intersect(pos, RayDir, Distance))
		{
			if (HitDistance)
			{
				*HitDistance = Distance;
			}
			return true;
		}
	}

	// Fallback for models/renderers without bone vertices: test the closed bind
	// OBB of the door and its child bones.
	for (auto& Bone : *K->LL_Bones())
	{
		const u16 TestBone = Bone.second;
		if (TestBone >= pcar->bones_bind_forms.size())
			continue;
		if (pcar->GetDoorBone(TestBone) != bone_id)
			continue;

		Fmatrix BoneForm;
		BoneForm.mul(pcar->XFORM(), pcar->bones_bind_forms[TestBone]);

		Fobb BoneOBB;
		BoneOBB.transform(K->LL_GetData(TestBone).obb, BoneForm);

		float Distance = dist_to_door_avlbl;
		if (BoneOBB.intersect(pos, RayDir, Distance))
		{
			if (HitDistance)
			{
				*HitDistance = Distance;
			}
			return true;
		}
	}

	return false;
}

namespace CarDoorExit
{
	enum class Blocker
	{
		None,
		Leaf,
		Other
	};

	class Clearance
	{
		struct Wall
		{
			Fvector Points[3];
		};
		xr_vector<Fobb> Chassis, Leaf, ExternalObjects;
		xr_vector<Wall> Walls;

		void AddShell(CPhysicsShell* Shell, const Fmatrix& WorldToExit, const Fbox& Search, bool External, const CPhysicsElement* OpenLeaf = nullptr)
		{
			if (!Shell || !Shell->isActive() || Shell->IsCollisionDisabled())
			{
				return;
			}
			for (u16 I = 0; I < Shell->get_ElementsNumber(); ++I)
			{
				const CPhysicsElement* Element = Shell->get_ElementByStoreOrder(I);
				if (!Element || !Element->isActive())
				{
					continue;
				}
				auto& Parts = External ? ExternalObjects : (Element == OpenLeaf ? Leaf : Chassis);
				for (u16 J = 0; J < Element->numberOfGeoms(); ++J)
				{
					Fmatrix World, Local;
					Fvector Size;
					Element->geometry(J)->get_Box(World, Size);
					Local.mul_43(WorldToExit, World);
					Fobb Bounds;
					Bounds.xform_set(Local);
					Bounds.m_halfsize.mul(Size, 0.5f);
					if (Bounds.intersectAABB(Search))
					{
						Parts.push_back(Bounds);
					}
				}
			}
		}

		static bool IntersectsActor(const xr_vector<Fobb>& Parts, const Fbox& Sweep, float Radius)
		{
			Fvector Center, Half;
			Sweep.get_CD(Center, Half);
			// Test the swept capsule spine against each box expanded by the radius.
			// A square corner alone should not catch on an angled leaf.
			const Fvector Spine(std::max(0.f, Half.x - Radius), std::max(0.f, Half.y - Radius), std::max(0.f, Half.z - Radius));
			for (const Fobb& Part : Parts)
			{
				if (Part.intersectAABB(Center, Half))
				{
					Fobb Expanded = Part;
					Expanded.m_halfsize.add(Radius);
					if (Expanded.intersectAABB(Center, Spine))
					{
						return true;
					}
				}
			}
			return false;
		}

	public:
		Clearance(CCar& Car, const CPhysicsElement* OpenLeaf, const Fmatrix& ExitToWorld, const Fbox& Search)
		{
			Fmatrix WorldToExit;
			WorldToExit.invert(ExitToWorld);
			AddShell(Car.PPhysicsShell(), WorldToExit, Search, false, OpenLeaf);
			Fbox WorldBounds;
			WorldBounds.xform(Search, ExitToWorld);
			CDB::COLLIDER Collider;
#ifdef IXRAY_TRACE
			if (g_TraceRecorder.HasChannel(Trace::ChannelCpu))
			{
				static_cast<CLevel&>(Car.OwningLevel()).CarTrace.OtherBoxes.fetch_add(1, std::memory_order_relaxed);
			}
#endif
			Collider.box_query(Car.OwningLevel().ObjectSpace, WorldBounds);
			for (const CDB::RESULT& Hit : Collider.r_vec())
			{
				const auto& Tri = Hit.model->get_tris()[Hit.tris_id];
				const auto& Flags = GMLib.GetMaterialByIdx(Tri.material)->Flags;
				if (Flags.test(SGameMtl::flPassable) && !Flags.test(SGameMtl::flActorObstacle))
				{
					continue;
				}
				Fmatrix ToExit;
				ToExit.mul_43(WorldToExit, Hit.ModelWorldTransform);
				auto& Points = Walls.emplace_back().Points;
				for (int I = 0; I < 3; ++I)
				{
					ToExit.transform_tiny(Points[I], Hit.model->get_verts()[Tri.verts[I]]);
				}
			}

			xr_vector<ISpatialShared> Nearby;
			if (Car.SpatialComponent && Car.SpatialComponent->space)
			{
				Car.SpatialComponent->space->q_box(Nearby, 0, ESPATIAL_TYPE::COLLIDEABLE, WorldBounds);
			}
			for (const auto& Spatial : Nearby)
			{
				CObject* Object = Spatial->dcast_CObject();
				if (!Object || Object == &Car || Object == Car.OwnerActor() || Object->H_Parent() || Object->getDestroy())
				{
					continue;
				}
				if (auto* Holder = Object->cast_physics_shell_holder())
				{
					AddShell(Holder->PPhysicsShell(), WorldToExit, Search, true);
				}
			}
		}

		Blocker Check(const Fbox& Body, float Radius, float SillOffset) const
		{
			Fbox Passage = Body;
			Passage.min.z = -Radius; // Sweep outwards from the sill (z = 0).
			if (IntersectsActor(Leaf, Passage, Radius))
			{
				return Blocker::Leaf;
			}
			// The chassis can fill the cab up to the sill; it must clear the destination.
			if (IntersectsActor(Chassis, Body, Radius))
			{
				return Blocker::Other;
			}
			// Beyond the jamb, include the strip back to the actual doorway. A clear
			// landing past the end of a wall does not make the doorway passable.
			Passage.min.x = std::min(Passage.min.x, SillOffset - Radius);
			Passage.max.x = std::max(Passage.max.x, SillOffset + Radius);
			for (const auto& Triangle : Walls)
			{
				if (Passage.intersectTri(Triangle.Points))
				{
					return Blocker::Other;
				}
			}
			return IntersectsActor(ExternalObjects, Passage, Radius) ? Blocker::Other : Blocker::None;
		}
	};

	static Fvector AboveDoor(CCar& Car, Fvector Center)
	{
		float Top = -flt_max;
		if (CPhysicsShell* Shell = Car.PPhysicsShell(); Shell && Shell->isActive())
		{
			for (u16 I = 0; I < Shell->get_ElementsNumber(); ++I)
			{
				const CPhysicsElement* Element = Shell->get_ElementByStoreOrder(I);
				if (Element && Element->isActive() && Element->numberOfGeoms())
				{
					float Lo, Hi;
					Element->get_Extensions(Fvector(0.f, 1.f, 0.f), 0.f, Lo, Hi);
					Top = std::max(Top, Hi);
				}
			}
		}
		if (Top == -flt_max && Car.Visual())
		{
			Fbox Bounds = Car.BoundingBox();
			if (Bounds.is_valid())
			{
				Top = Bounds.xform(Car.XFORM()).max.y;
			}
		}
		if (Top == -flt_max)
		{
			Top = Car.Position().y + Car.Radius();
		}
		Center.y = std::max(Center.y, Top) + 1.f;
		return Center;
	}
}

bool CCar::SDoor::GetClosedDoorWorld(Fmatrix& DoorWorld)
{
	if (pcar == nullptr || bone_id == BI_NONE)
		return false;

	IKinematics* K = PKinematics(pcar->Visual());
	if (!K || bone_id >= K->LL_BoneCount() || bone_id >= pcar->bones_bind_forms.size())
		return false;

	// Follow the cab, not the open leaf. Use the physics pose at which the
	// character will be created, even if the closed door has no live geometry.
	CPhysicsElement* Parent = joint ? joint->PFirst_element() : nullptr;
	if (CPhysicsShell* Shell = pcar->PPhysicsShell(); !joint && Shell && Shell->isActive() && Shell->PKinematics() == K)
	{
		Parent = Shell->get_PhysicsParrentElement(bone_id);
	}
	if (Parent && Parent->isActive() && Parent->m_SelfID < pcar->bones_bind_forms.size())
	{
		Parent->GetGlobalTransformDynamic(&DoorWorld);
		if (joint)
		{
			DoorWorld.mulB_43(closed_door_form_in_parent);
		}
		else
		{
			// A rigid door may be welded to a moving cab; it has no element of its own.
			Fmatrix InParent;
			InParent.invert(pcar->bones_bind_forms[Parent->m_SelfID]);
			DoorWorld.mulB_43(InParent.mulB_43(pcar->bones_bind_forms[bone_id]));
		}
	}
	else
	{
		DoorWorld.mul_43(pcar->XFORM(), joint ? closed_door_form_in_object : K->LL_GetTransform(bone_id));
	}

	return true;
}

Fvector CCar::SDoor::GetCollisionCenter()
{
	if (pcar == nullptr)
		return Fvector{ 0.f, 0.f, 0.f };

	Fmatrix DoorWorld;
	if (!GetClosedDoorWorld(DoorWorld))
		return pcar->Position();

	Fobb Local = ExitCollisionBounds;
	if (!CarDoorExit::HasFace(Local.m_halfsize) && !GetLocalDoorBounds(Local))
		return DoorWorld.c;

	Fobb World;
	World.transform(Local, DoorWorld);
	return World.m_translate;
}

void CCar::SDoor::GetExitPosition(Fvector& pos)
{
	if (pcar == nullptr)
	{
		pos.set(0.f, 0.f, 0.f);
		return;
	}

	Fmatrix DoorWorld;
	if (!GetClosedDoorWorld(DoorWorld))
	{
		pos = CarDoorExit::AboveDoor(*pcar, pcar->Position());
		return;
	}

	Fobb Local = ExitCollisionBounds;
	if (!CarDoorExit::HasFace(Local.m_halfsize) && !GetLocalDoorBounds(Local))
	{
		pos = CarDoorExit::AboveDoor(*pcar, DoorWorld.c);
		return;
	}
	Fobb Opening, Bind;
	Opening.transform(Local, DoorWorld);
	Bind.transform(Local, pcar->bones_bind_forms[bone_id]);
	const Fvector FromSeat = Bind.m_translate - pcar->CurrentSeatTransform().c;
	const Fvector& Half = Local.m_halfsize;
	int Thin = 0;
	for (int I = 1; I < 3; ++I)
	{
		if (Half[I] < Half[Thin] - EPS_L || (std::abs(Half[I] - Half[Thin]) <= EPS_L &&
			std::abs(Bind.m_rotate.row[I].dotproduct(FromSeat)) > std::abs(Bind.m_rotate.row[Thin].dotproduct(FromSeat))))
		{
			Thin = I;
		}
	}
	Fmatrix ExitToWorld = Fidentity;
	ExitToWorld.k = Opening.m_rotate.row[Thin];
	if (pcar->XFORM().j.y < 0.5f || std::abs(ExitToWorld.k.y) >= CarDoorTopExitNormalY)
	{
		pos = CarDoorExit::AboveDoor(*pcar, Opening.m_translate);
		return;
	}

	// Sign the plane in the closed bind pose: a moving cab carries its inside
	// with it. The front hinge of a cab-over truck says nothing about this side.
	float Side = Bind.m_rotate.row[Thin].dotproduct(FromSeat);
	if (fis_zero(Side, EPS_L))
	{
		Side = Bind.m_rotate.row[Thin].dotproduct(Bind.m_translate - pcar->bind_center);
	}
	ExitToWorld.k.y = 0.f;
	const float Horizontal = ExitToWorld.k.magnitude();
	if (Horizontal < EPS)
	{
		pos = CarDoorExit::AboveDoor(*pcar, Opening.m_translate);
		return;
	}
	ExitToWorld.k.div(Side < 0.f ? -Horizontal : Horizontal);
	ExitToWorld.i.crossproduct(ExitToWorld.j, ExitToWorld.k);
	int Up = (Thin + 1) % 3, Width = (Thin + 2) % 3;
	if (std::abs(Opening.m_rotate.row[Up].y) < std::abs(Opening.m_rotate.row[Width].y))
	{
		std::swap(Up, Width);
	}
	const Fvector& Vertical = Opening.m_rotate.row[Up];
	ExitToWorld.c.mad(Opening.m_translate, Vertical, Vertical.y > 0.f ? -Half[Up] : Half[Up]);
	Fvector ActorHalf(0.35f, 0.9f, 0.35f);
	if (CActor* Actor = pcar->OwnerActor())
	{
		Actor->character_physics_support()->movement()->Boxes()[0].getradius(ActorHalf);
	}
	const float Radius = std::min(ActorHalf.x, ActorHalf.z);
	constexpr float ExitSkin = 0.05f;
	const float First = Half[Thin] / Horizontal + Radius + ExitSkin;
	const float SillHalfWidth = Half[Width] * std::abs(Opening.m_rotate.row[Width].dotproduct(ExitToWorld.i));
	const float Along = std::min(SillHalfWidth, 1.5f * Radius);
	const CPhysicsElement* OpenLeaf = joint && state != closed ? joint->PSecond_element() : nullptr;
	float LatchOffset = 0.f;
	if (OpenLeaf && joint->bActive && OpenLeaf->isActive() && OpenLeaf->numberOfGeoms())
	{
		Fvector Anchor, Axis;
		joint->GetAnchorDynamic(Anchor);
		joint->GetAxisDirDynamic(0, Axis);
		Fvector FromHinge = Opening.m_translate - Anchor;
		FromHinge.mad(Axis, -FromHinge.dotproduct(Axis));
		const float TowardLatch = FromHinge.dotproduct(ExitToWorld.i);
		if (!fis_zero(TowardLatch, EPS_L))
		{
			// Use the selected leaf's free end, even for a rear-hinged or oblique door.
			float Lo, Hi;
			OpenLeaf->get_Extensions(ExitToWorld.i, ExitToWorld.c.dotproduct(ExitToWorld.i), Lo, Hi);
			const float Tip = TowardLatch < 0.f ? -Lo : Hi;
			LatchOffset = std::copysign(std::max(SillHalfWidth, Tip) + Radius + ExitSkin, TowardLatch);
		}
	}

	constexpr float FloorSkin = 0.01f;
	Fbox Search;
	Search.set(std::min(-Along, LatchOffset) - Radius, FloorSkin, -Radius, std::max(Along, LatchOffset) + Radius, 2.f * ActorHalf.y, First + 3.f * Radius);
	const CarDoorExit::Clearance Clearance(*pcar, OpenLeaf, ExitToWorld, Search);
	using CarDoorExit::Blocker;
	for (float Distance : {First, First + Radius, First + 2.f * Radius})
	{
		auto TryAt = [&](float Offset)
		{
			// Ignore mere floor contact at the sill. SetPosition takes the feet.
			Fbox Body;
			Body.set(Offset - Radius, FloorSkin, Distance - Radius, Offset + Radius, 2.f * ActorHalf.y, Distance + Radius);
			const Blocker Hit = Clearance.Check(Body, Radius, std::clamp(Offset, -SillHalfWidth, SillHalfWidth));
			if (Hit == Blocker::None)
			{
				ExitToWorld.transform_tiny(pos, Fvector(Offset, 0.f, Distance));
			}
			return Hit;
		};
		const Blocker Center = TryAt(0.f);
		if (Center == Blocker::None)
		{
			return;
		}
		if (Center == Blocker::Leaf && LatchOffset != 0.f)
		{
			// Walk along the sill away from the hinge until the actor fits past the
			// leaf. Bound the sample count for unusually wide openings.
			const float Reach = std::abs(LatchOffset);
			const float Step = std::max(0.5f * Radius, Reach / 8.f);
			for (float Travel = 0.f; Travel < Reach;)
			{
				Travel = std::min(Travel + Step, Reach);
				if (TryAt(std::copysign(Travel, LatchOffset)) == Blocker::None)
				{
					return;
				}
			}
			continue;
		}
		for (float Offset : {-0.5f * Along, 0.5f * Along, -Along, Along})
		{
			if (TryAt(Offset) == Blocker::None)
			{
				return;
			}
		}
	}
	pos = CarDoorExit::AboveDoor(*pcar, Opening.m_translate);
}

bool CCar::SDoor::TestPass(const Fvector& pos,const Fvector& dir)
{
	if(pcar->bones_bind_forms.empty())
		return false;
	if(!joint)
	{
		if (IKinematics* pKinematics = smart_cast<IKinematics*>(pcar->Visual()))
		{
			if(pcar->bones_bind_forms.size() > pKinematics->LL_BoneCount())
				return false;

			if(bone_id == BI_NONE || bone_id >= pKinematics->LL_BoneCount())
				return false;
		}
		// A rigid door with pickable collision must be aimed at directly: the
		// ray has to hit this door's pickable collision. Other car bones are
		// ignored so the hull cannot occlude the door from inside the cabin.
		// A door without pickable collision keeps the old visual-centre
		// 45-degree half-angle check.
		if (HasRigidPickableCollision(*pcar, *this))
			return RayHitsRigidDoorCollision(*pcar, *this, pos, dir);

		Fvector ToDoor;
		ToDoor.sub(GetWorldPosition(), pos);
		const float Distance = ToDoor.magnitude();
		if (Distance <= EPS)
			return true;

		Fvector LookDir = dir;
		if (!safe_normalize(LookDir))
			return false;

		return ToDoor.dotproduct(LookDir) >= CarDoorRigidAimCos * Distance;
	}
	float lo_ext,hi_ext;
	Fvector door_axis,door_pos,door_dir,closed_door_dir;

	if (joint && joint->bActive)
	{
		joint->GetAxisDirDynamic(0, door_axis);
		joint->GetAnchorDynamic(door_pos);
	}

	Fmatrix door_form,root_form;
	root_form.mul(pcar->m_root_transform,pcar->XFORM());
	if (joint && joint->bActive)
		joint->PSecond_element()->InterpolateGlobalTransform(&door_form);
	door_form.transform_dir(door_dir,door_dir_in_door);
//	closed_door_form.mul(closed_door_form_in_object,pcar->XFORM());
	closed_door_form_in_object.transform_dir(closed_door_dir,door_dir_in_door);
	pcar->XFORM().transform_dir(closed_door_dir);
	safe_normalize(door_axis);

	safe_normalize(door_dir);
	safe_normalize(closed_door_dir);

	Fvector closed_door_norm;

	closed_door_norm.crossproduct(door_axis,closed_door_dir);

	Fvector point_on_door,add,sub;
	add.set(dir);
	sub.sub(pos,door_pos);
	add.mul(-sub.dotproduct(closed_door_norm)/(dir.dotproduct(closed_door_norm)));
	
	if(add.dotproduct(dir)<0.f) return false;

	point_on_door.add(pos,add);

	float center_prg=door_pos.dotproduct(door_dir);
	if (joint && joint->bActive)
		joint->PSecond_element()->get_Extensions(door_dir,center_prg,lo_ext,hi_ext);

	float point_prg=point_on_door.dotproduct(closed_door_dir);
	center_prg=door_pos.dotproduct(closed_door_dir);
	if(!(center_prg+hi_ext>point_prg)||!(center_prg+lo_ext<point_prg)) return false;

	center_prg=door_axis.dotproduct(door_pos);
	if (joint && joint->bActive)
		joint->PSecond_element()->get_Extensions(door_axis,center_prg,lo_ext,hi_ext);

	if(!lamba_door)
	{
		point_prg=point_on_door.dotproduct(door_axis);
		if(!(center_prg+hi_ext>point_prg)||!(center_prg+lo_ext<point_prg)) return false;
	}

	return true;
}

bool CCar::SDoor::CanEnter(const Fvector& pos,const Fvector& dir,const Fvector& foot_pos)
{
	// Deviation from Cars-Ext: IsInArea() rejects the camera positions produced by the
	// IXRAY player controller, while TestPass() already validates the door approach.
	// Test the camera ray as well as the averaged body point: on a high vehicle the
	// doorway bottom is close to eye height, and the body point can fall under the
	// door while the crosshair still looks through the opening. The body point stays
	// for low cars and third-person views.
	const bool Enterable = state == opening || state == closing || state == opened || state == broken || !joint;
	if (!Enterable || pcar->GetTrunkBone() == bone_id || NoEntryExit)
		return false;

	// A rigid door with pickable collision is entered only when the camera ray
	// hits that collision. The body point must not bypass the aim check there.
	if (!joint && HasRigidPickableCollision(*pcar, *this))
		return TestPass(pos, dir);

	return TestPass(pos,dir) || TestPass(foot_pos,dir);
}

void CCar::SDoor::SaveNetState(NET_Packet& P)
{
	CSE_ALifeCar::SDoorState ds;
	ds.health=Health();
	ds.open_state=u8(state);
	ds.write(P);
}

void CCar::SDoor::RestoreNetState(const CSE_ALifeCar::SDoorState& a_state, bool fromSave)
{
	// Doors without a physics joint are invulnerable and always closed;
	// ignore a broken/opened state that may have been written by an older
	// build.
	if (joint == nullptr)
	{
		state = closed;
		return;
	}

	const eState lstate = eState(a_state.open_state);
	const u32 Now = Device.dwTimeGlobal;

	if (lstate == closed)
	{
		if (fromSave && no_deactivate)
		{
			// Old saves stored a deactivated closed leaf as a zero position and
			// quaternion: get_State() leaves inactive elements at their defaults.
			// In the latch scheme the leaf body is still alive, so applying that
			// state teleports it away from the car. Put the leaf back on its stop
			// before the load helpers build bounds from active elements and before
			// the hinge or fixed joint can react to the bad pose.
			Unlatch(EUnlatch::KeepPose);

			CPhysicsElement* Leaf = joint->PSecond_element();
			if (Leaf != nullptr && Leaf->isActive() && SnapLeafToClosedPose())
			{
				LatchMode = LatchPending;
				LatchPendingStart = Now;
				DeferredLatch = true;
				real_close_time = 0;
				PlaceInUpdate();
			}
			else
			{
				DeactivateLegacy();
			}
		}
		else
		{
			ClosingToClosed(false);
			Deactivate();
		}
	}
	else if (lstate == opening || lstate == opened || lstate == closing)
	{
		// A leaf that was pinned in this session must be released when the synced
		// state says it is not closed any more.
		Unlatch(EUnlatch::KeepPose);
		EnsureHingeActive();
		RequestAirResistance(default_lin_resist, default_ang_resist);
		if (CPhysicsElement* Leaf = joint->PSecond_element();
			Leaf != nullptr && Leaf->isActive())
		{
			Leaf->set_ApplyByGravity(TRUE);
		}

		// These runtime timers are not saved. Restart them after load so the
		// door receives the opening motor before the spring controller takes
		// over, instead of using a stale timestamp from the previous session.
		real_open_time = Now;
		real_close_time = 0;
		OpenStartTime = Now;
		OpenForceReleased = false;
		PlaceInUpdate();
		if (lstate == closing)
			ApplyTorque(torque, -a_vel);
		if (lstate == opening || lstate == opened)
			ApplyTorque(torque, a_vel);
	}

	state = lstate;
	RestoreHealth(a_state.health, a_state.MaxHealth, fromSave);
	RestoreEffect();
}

void CCar::SDoor::FinalizeRestoreAfterLoad()
{
	if (joint == nullptr)
	{
		state = closed;
		return;
	}

	if (state == closed)
	{
		if (no_deactivate)
		{
			if (LatchMode != LatchLegacy && joint->PSecond_element() != nullptr &&
				joint->PSecond_element()->isActive())
			{
				SnapLeafToClosedPose();
			}
			RequestAirResistance(0.0f, 0.0f);
			Deactivate();
		}
		else
		{
			DeactivateLegacy();
		}
		return;
	}

	if (state == opening || state == opened || state == closing)
	{
		Unlatch(EUnlatch::KeepPose);
		RebuildFromSavedOrientation();
	}
}

void CCar::SDoor::SetDefaultNetState()
{
	ClosingToClosed(false);
	Deactivate();
}

void CCar::LatchClosedDoors()
{
	for (auto& DoorEntry : m_doors)
	{
		SDoor& Door = DoorEntry.second;
		if (Door.state != SDoor::closed || !Door.no_deactivate)
			continue;

		Door.RetryLatch();
	}
}

void CCar::UnlatchDoorLatches()
{
	for (auto& DoorEntry : m_doors)
	{
		SDoor& Door = DoorEntry.second;
		if (Door.LatchJoint != nullptr || Door.LatchMode == SDoor::LatchPending ||
			Door.DeferredLatch || Door.DeferredUnlatch != SDoor::EUnlatch::None)
		{
			Door.Unlatch(SDoor::EUnlatch::KeepPose);
		}
	}
}

void CCar::ReleaseDoorLatches()
{
	for (auto& DoorEntry : m_doors)
	{
		DoorEntry.second.ReleaseLatch();
	}
}

void CCar::FlushDoorPhysics()
{
	PROF_EVENT("Car.FlushDoorPhysics");
	if (physics_world() == nullptr || physics_world()->Processing())
		return;

	for (auto& DoorEntry : m_doors)
	{
		DoorEntry.second.FlushDeferredPhysics();
	}
}

void CCar::NotificateDestroy(CPHDestroyableNotificate* dn)
{
	UnlatchDoorLatches();
	CPHDestroyable::NotificateDestroy(dn);
}

void CCar::SDoor::Break()
{
	// A rigid door cannot visually break, so keep its invariant even if a
	// caller reaches this method directly.
	if (!joint)
	{
		state = closed;
		return;
	}

	switch(state) {
	case closed:
		ClosedToOpening(false);
		break;
	case opened:
	case closing:
		RemoveFromUpdate();
	case opening:
		ApplyTorque(torque/10.f,0.f);
	}
	if (IsDoorPhysicsProcessing() || !joint || !joint->bActive)
		DeferredBreak = true;
	else
		ApplyBreakHingeNow();
	state=broken;
}

void CCar::SDoor::ApplyDamage(u16 level)
{
	// Non-physical doors are not damageable; this also covers a broken state
	// restored from an old save.
	if (joint == nullptr)
	{
		return;
	}

	inherited::ApplyDamage(level);
	switch(level)
	{
		case 1: Break();
	}
}

void CCar::SDoor::Repair()
{
	const bool was_broken = (state == broken);
	inherited::Repair();

	if (!joint)
	{
		state = closed;
		return;
	}

	if (was_broken)
	{
		if (IsDoorPhysicsProcessing() || !joint->bActive)
			DeferredRepair = true;
		else
			ApplyRepairHingeNow();
		ClosingToClosed(false);
		Deactivate();
	}
}

bool CCar::HasOpenNormalDoor() const
{
	for (const auto& DoorEntry : m_doors)
	{
		const SDoor& Door = DoorEntry.second;
		// A rigid door is always closed and cannot connect the cabin with the
		// outside, even if an old save left a non-closed state on it.
		if (Door.joint == nullptr)
			continue;
		if (Door.NoEntryExit)
			continue;

		if (Door.state != SDoor::closed)
			return true;
	}

	return false;
}

void CCar::CloseEnterableDoors()
{
	// Entering a car in third person closes every door the actor could use to
	// get in, not only the one he aimed at: several open leaves around the
	// cabin look broken once the actor is already inside.
	const u16 TrunkBone = GetTrunkBone();

	for (auto& DoorEntry : m_doors)
	{
		SDoor& Door = DoorEntry.second;

		// A rigid door has no leaf to animate and always stays closed.
		if (!Door.joint)
			continue;
		if (Door.bone_id == BI_NONE || Door.bone_id == TrunkBone)
			continue;
		if (Door.NoEntryExit || !CanOperateDoor(Door, true))
			continue;
		// Close() has no broken branch: a destroyed leaf is already out of the
		// way and must not be driven by a dead motor.
		if (Door.state == SDoor::closed || Door.state == SDoor::closing || Door.state == SDoor::broken)
			continue;

		Door.Close();
	}
}

u16 CCar::GetDoorBone(u16 id)
{
	IKinematics* K = PKinematics(Visual());
	if (!K)
		return BI_NONE;

	const u16 bone_count = K->LL_BoneCount();
	while (id != BI_NONE && id < bone_count)
	{
		if (m_doors.find(id) != m_doors.end())
			return id;

		id = K->LL_GetData(id).GetParentID();
	}

	return BI_NONE;
}

CCar::SDoor* CCar::Get_Door(u16 id, bool all)
{
	const u16 door_id = GetDoorBone(id);
	if (door_id == BI_NONE)
		return nullptr;

	auto i = m_doors.find(door_id);
	if (i == m_doors.end())
		return nullptr;

	if (all || i->second.joint)
		return &i->second;

	return nullptr;
}

bool CCar::is_Door(u16 id,xr_map<u16,SDoor>::iterator& i)
{
	const u16 door_id = GetDoorBone(id);
	if (door_id == BI_NONE)
	{
		i = m_doors.end();
		return false;
	}

	i = m_doors.find(door_id);
	if (i == m_doors.end())
	{
		return false;
	}

	return i->second.joint != nullptr;
}

bool CCar::is_Door(u16 id)
{
	return GetDoorBone(id) != BI_NONE;
}

bool CCar::IsDoorInSight(const Fvector& look_pos, const Fvector& look_dir)
{
	float distance = 0.f;
	const u16 bone = GetNearestBone(look_pos, look_dir, distance);
	(void)distance;

	SDoor* door = Get_Door(bone);
	return door != nullptr && door->bone_id != m_bone_trunk && door->IsDistOfSight(look_pos);
}

CCar::SDoor* CCar::FindInsideDoor(const Fvector& LookPos, const Fvector& LookDir)
{
	IKinematics* Kinematics = PKinematics(Visual());
	Fvector Direction = LookDir;
	if (!Kinematics || m_doors.empty() || !safe_normalize(Direction))
	{
		return nullptr;
	}

	// An open leaf can cross the ray even when its hinge is behind the camera.
	Kinematics->CalculateBones(TRUE);
	SDoor* Nearest = nullptr;
	float Range = Radius() * 2.f;
	const u16 BoneCount = Kinematics->LL_BoneCount();
	const auto Candidate = [this, Kinematics](u16 Bone) -> SDoor*
	{
		if (!Kinematics->LL_GetBoneVisible(Bone))
		{
			return nullptr;
		}

		// Resolve both mesh and collision children to their jointed door.
		SDoor* Door = Get_Door(Bone);
		return Door && Door->bone_id != m_bone_trunk ? Door : nullptr;
	};

	// Collect all hits so the cabin cannot occlude a door. The current leaf's
	// collision also covers gaps between a sloping window frame and the hinge.
	if (g_pGameLevel && collidable.model)
	{
		RQR.r_clear();
		collide::ray_defs Query(LookPos, Direction, Range, 0u, collide::rqtObject);
		if (g_pGameLevel->ObjectSpace.RayQuery(RQR, collidable.model, Query))
		{
			for (const collide::rq_result& Hit : RQR.results)
			{
				if (Hit.element < 0 || Hit.element >= BoneCount || !(Hit.range > 0.f && Hit.range < Range))
				{
					continue;
				}

				if (SDoor* Door = Candidate(u16(Hit.element)))
				{
					Nearest = Door;
					Range = Hit.range;
				}
			}
		}
	}

	// A closer mesh still wins, including glass outside the collision shape.
	for (u16 Bone = 0; Bone < BoneCount; ++Bone)
	{
		SDoor* Door = Candidate(Bone);
		if (!Door)
		{
			continue;
		}

		IKinematics::pick_result Hit;
		if (Kinematics->PickBone(XFORM(), Hit, Range, LookPos, Direction, Bone) && Hit.dist > 0.f && Hit.dist < Range)
		{
			Nearest = Door;
			Range = Hit.dist;
		}
	}

	return Nearest;
}

bool CCar::CanOperateDoor(const SDoor& Door, bool Inside) const
{
	if (Inside ? Door.NoOpenInside : Door.NoOpenOutside)
	{
		return false;
	}

	// A recursive chain moves as one unit. Another handle must not bypass a lock.
	if (Door.recursive_door)
	{
		for (const auto& Entry : m_doors_recurs)
		{
			const SDoor& Leaf = *Entry.second;
			if (Inside ? Leaf.NoOpenInside : Leaf.NoOpenOutside)
			{
				return false;
			}
		}
	}
	return true;
}

CCar::EDoorAction CCar::GetInsideDoorAction(const Fvector& look_pos, const Fvector& look_dir)
{
	// The in-cabin door path exists only for the seat occupant in the first
	// person. The gun camera and the third-person view use the exit path.
	if (!Owner() || !HasFirstCam() || IsGunnerActive())
		return EDoorAction::None;

	SDoor* door = FindInsideDoor(look_pos, look_dir);
	if (door == nullptr)
		return EDoorAction::None;

	// Recursive groups are handled by GetNearestDoor() on use only.
	if (door->recursive_door)
		return EDoorAction::None;

	if (!CanOperateDoor(*door, true))
		return EDoorAction::None;

	switch (door->state)
	{
	case SDoor::closed:
	case SDoor::closing:
		// A broken handle does not block the owner: Use() calls Open() from
		// inside regardless of broken_door_handle. A closed or closing leaf can
		// start opening only while its exclusive group is free.
		return door->CanStartOpening() ? EDoorAction::Open : EDoorAction::None;

	case SDoor::opened:
	case SDoor::opening:
		// Use() closes an open leaf and reverses an opening one.
		return EDoorAction::Close;

	case SDoor::broken:
	default:
		return EDoorAction::None;
	}
}

bool CCar::CanExitFromInside(const Fvector& look_pos, const Fvector& look_dir)
{
	// Mirror the first-person occupant branch of Use() up to Exit(). The hint
	// must stay read-only: GetNearestDoor() fires the trunk script and starts
	// recursive chains, while Exit() rewrites the pending exit pose.
	if (!Owner() || !HasFirstCam() || IsGunnerActive())
		return false;

	if (m_doors.empty())
		return true;

	// A locked leaf still consumes use. Recursive chains and broken
	// doors let the occupant fall through to Exit().
	SDoor* door = FindInsideDoor(look_pos, look_dir);
	if (door != nullptr && door->state != SDoor::broken && (!door->recursive_door || !CanOperateDoor(*door, true)))
		return false;

	return FindExitDoor(look_pos, look_dir) != nullptr;
}

bool CCar::GetOutsideDoorAction(const Fvector& look_pos, const Fvector& look_dir, EDoorAction& action)
{
	action = EDoorAction::None;

	// Keep the outside hint read-only and respect intervening bodywork.
	float distance = 0.f;
	const u16 bone = GetNearestBone(look_pos, look_dir, distance);
	(void)distance;

	// Unlike the inside hint, the outside hint must also see rigid doors:
	// they are entered through the opening even though they never open.
	SDoor* door = Get_Door(bone, true);
	if (door == nullptr || door->bone_id == m_bone_trunk)
		return false;

	// Out of reach is not a door hint: the push hint may take over instead.
	if (!door->IsDistOfSight(look_pos))
		return false;

	if (door->joint == nullptr)
	{
		// A rigid door has no open/close action. It is a normal entry door
		// when CanEnter() accepts the aim: a collision hit for a door with
		// pickable collision, or the old visual-centre cone otherwise.
		if (door->recursive_door || door->NoEntryExit)
			return false;
		if (GetEnterDoor(look_pos, look_dir, look_pos, door) != door)
			return false;

		action = EDoorAction::Enter;
		return true;
	}

	if (!CanOperateDoor(*door, false))
	{
		return true;
	}

	if (door->recursive_door)
	{
		// Any leaf toggles the whole chain: the first use opens it, the next
		// closes it in reverse order.
		action = (b_all_recurs_opened || AreRecursiveDoorsOpened()) ? EDoorAction::Close : EDoorAction::Open;
		return true;
	}

	switch (door->state)
	{
	case SDoor::closed:
	case SDoor::closing:
		// Without an owner Use() refuses a broken handle, and a closed or
		// closing leaf can start opening only while its group is free.
		if (door->broken_door_handle && !Owner())
			return true;
		if (door->CanStartOpening())
			action = EDoorAction::Open;
		return true;

	case SDoor::opened:
	case SDoor::opening:
		// Use() closes an open leaf and reverses an opening one.
		action = EDoorAction::Close;
		return true;

	case SDoor::broken:
	default:
		return true;
	}
}

void CCar::SwitchEngineDoors()
{
	VERIFY(!physics_world()->Processing());

	for (SEngineDoor& Door : engine_door)
	{
		Door.Update(b_engine_on, fixed_step);
	}
}

bool CCar::ScriptUseTrunk(u16 bone_id)
{
	if (!pSettings->section_exist("lost_alpha_cfg") || !pSettings->line_exist("lost_alpha_cfg", "on_use_trunk"))
		return false;

	luabind::functor<void>	lua_function;
	string256		fn;
	xr_strcpy(fn, pSettings->r_string("lost_alpha_cfg", "on_use_trunk"));
	if (!ai().script_engine().functor<void>(fn, lua_function))
	{
		Msg("! CCar: cannot find Lua function %s", fn);
		return false;
	}
	lua_function(ID());
	return true;
}

u16 CCar::GetNearestBone(Fvector look_pos, Fvector look_dir, float &range, bool trunk_test)
{
	range = 0.f;
	xr_map<float, u16> m_bones_ids_v;

	// The car collision model is one-sided, so a ray that starts inside the cabin does
	// not report the car itself. Bone picking is double-sided, so scan the bones directly
	// instead of requiring an initial collision hit (needed for first-person door use).
	PKinematics(Visual())->CalculateBones(TRUE);
	for (auto I = PKinematics(Visual())->LL_Bones()->begin(); I != PKinematics(Visual())->LL_Bones()->end(); ++I)
	{
		if(!PKinematics(Visual())->LL_GetBoneVisible(I->second))
			continue;

		Fmatrix bone_xform = PKinematics(Visual())->LL_GetTransform((*I).second);
		bone_xform.mulA_43(XFORM());

		float w	= bone_xform.c.x*Device.mFullTransform._14 + bone_xform.c.y*Device.mFullTransform._24 + bone_xform.c.z*Device.mFullTransform._34 + Device.mFullTransform._44;
		if (w<0) continue;

		IKinematics::pick_result res;
		if(PKinematics(Visual())->PickBone(XFORM(), res, Radius()*2, look_pos, look_dir, I->second))
		{
			Fvector collide_pos = Fvector(look_pos).add(Fvector(look_dir).mul(res.dist));

			Fvector diff_cam;
			diff_cam.sub(collide_pos, look_pos);
			if (!safe_normalize(diff_cam)) continue;
			if(diff_cam.similar(look_dir, EPS_L))
				m_bones_ids_v.insert(std::make_pair(look_pos.distance_to(collide_pos), I->second));
		}
	}
	if(trunk_test)
	{
		RQR.r_clear();
		collide::ray_defs	Q(look_pos, look_dir, Radius()*2, CDB::OPT_CULL,collide::rqtObject);  // CDB::OPT_ONLYFIRST CDB::OPT_ONLYNEAREST
		if (g_pGameLevel->ObjectSpace.RayQuery(RQR, collidable.model, Q))
		{
			for (auto I = RQR.results.begin(); I != RQR.results.end(); ++I)
			{
				Fvector collide_pos = Fvector(look_pos).add(Fvector(look_dir).mul(I->range));

				Fvector diff_cam;
				diff_cam.sub(collide_pos, look_pos);
				if (!safe_normalize(diff_cam)) continue;
				if(diff_cam.similar(look_dir, EPS_L) && m_bone_trunk == u16(I->element))
					m_bones_ids_v.insert(std::make_pair(look_pos.distance_to(collide_pos), u16(I->element)));
			}
		}
	}

	auto nearest_IT = std::min_element(m_bones_ids_v.begin(), m_bones_ids_v.end());
	if(nearest_IT == m_bones_ids_v.end())
		return BI_NONE;
	range = nearest_IT->first;
	return nearest_IT->second;
}

static bool drag_activated = false;

void drag_callback(void* ptr)
{
	const u16 CarId = static_cast<u16>(reinterpret_cast<size_t>(ptr));
	if (Device.Paused()) return;
	if (!g_pGameLevel) return;
	if (!g_pGameLevel->CurrentEntity()) return;
	if (!g_actor) return;

	Sleep(150);

	if (!g_pGameLevel || !g_pGameLevel->CurrentEntity() || !g_actor) return;
	CCar* pCar = smart_cast<CCar*>(Level().Objects.net_Find(CarId));
	if (!pCar || pCar->getDestroy()) return;

	drag_activated = true;
	pCar->b_event_drag_activated = true;
	drag_activated = false;
}

CCar::SDoor* CCar::GetNearestDoor(Fvector look_pos, Fvector look_dir, bool special)
{
	if(Owner() && active_camera->tag != EctFirstCam)
		return NULL;

	// Sprint + use is the outside "drag the car" shortcut. It must not run for
	// the local actor sitting in this car: the occupant still needs the door
	// toggle, and a NULL result there falls through to Exit() and throws the
	// actor out instead of closing the aimed door.
	const bool LocalActorInside = g_actor != nullptr && g_actor->GetCar() == this;
	if (!LocalActorInside && pInput->iGetAsyncKeyState(SDL_SCANCODE_LSHIFT))
	{
		if(!special)
		{
			collide::rq_result RQ;
			bool HasPick = Level().ObjectSpace.RayPick(look_pos, look_dir, 1.5f, collide::rqtObject, RQ, Level().CurrentControlEntity());
			if(HasPick && !RQ.IsStatic() && RQ.GetDynamic() == this)
			{
				if (!Owner() && m_pPhysicsShell && g_actor)
				{
					if(!drag_activated)
						thread_spawn(drag_callback,"drag_callback",0,reinterpret_cast<void*>(static_cast<size_t>(ID())));
				}
			}
		}
		return NULL;
	}

	const bool Inside = Owner() && !IsGunnerActive();
	SDoor* door = Inside ? FindInsideDoor(look_pos, look_dir) : nullptr;
	u16 door_bone_id = door ? door->bone_id : BI_NONE;
	if (!door && (!Inside || m_bone_trunk != BI_NONE))
	{
		// Outside use and the trunk still require the original full-car pick.
		float Distance = 0.f;
		const u16 Bone = GetNearestBone(look_pos, look_dir, Distance, true);
		door_bone_id = GetDoorBone(Bone);
		if (Inside && door_bone_id != m_bone_trunk)
		{
			return nullptr;
		}
		door = Get_Door(Bone, !Owner() && !special && door_bone_id != m_bone_trunk);
		if (door && !door->joint)
		{
			// A rigid doorway has no toggle, but its passage restriction still applies.
			return door;
		}
	}

	if(door)
	{
		if (!CanOperateDoor(*door, Owner() != nullptr))
		{
			return special ? nullptr : door;
		}
		if(door->recursive_door)
		{
			if(special)
			{
				if(!Owner())
					return door;
				else
					return NULL;
			}

			// Recursive doors are toggled by using any of them: the first use
			// opens the whole chain, the next one closes it in reverse order.
			const bool CloseDoors = b_all_recurs_opened || AreRecursiveDoorsOpened();
			b_start_open_recursive = !CloseDoors;
			b_start_close_recursive = CloseDoors;
			return NULL;
		}
		if (m_bone_trunk != BI_NONE && m_bone_trunk == door_bone_id)
		{
			if(special)
			{
				if(!Owner())
					return door;
				else
					return NULL;
			}
			ScriptUseTrunk(door_bone_id);
			return NULL;
		}
	}
	else
	{
		if((m_doors_recurs.empty() || (!b_start_close_recursive && b_all_recurs_opened)) && m_bone_trunk != BI_NONE && m_bone_trunk == door_bone_id)
		{
			if(special)
			{
				if(!Owner())
					return door;
				else
					return NULL;
			}
			ScriptUseTrunk(door_bone_id);
			return NULL;
		}
	}

	return door;
}

bool CCar::TryTrunk()
{
	return GetTrunkAction(Device.vCameraPosition, Device.vCameraDirection) != ETrunkAction::None;
}

CCar::ETrunkAction CCar::GetTrunkAction(const Fvector& LookPos, const Fvector& LookDir)
{
	if (m_bone_trunk == BI_NONE || Owner() || !IsGameTypeSingle())
	{
		return ETrunkAction::None;
	}

	// The trunk uses the same per-bone parameters as doors from the model ltx,
	// including use_distance from its [bone] section.
	float UseDistance = 2.f;
	auto DoorIt = m_doors.find(m_bone_trunk);
	float Distance = 0.f;
	const u16 Bone = GetNearestBone(LookPos, LookDir, Distance, true);
	const bool OnLid = GetDoorBone(Bone) == m_bone_trunk;
	if (DoorIt != m_doors.end())
	{
		SDoor& Trunk = DoorIt->second;
		UseDistance = Trunk.dist_to_door_avlbl;
		if (Trunk.joint)
		{
			// The actual moving leaf always wins over the virtual closed opening.
			// Inventory use must never swallow a close/reverse-opening action.
			if (OnLid && Distance <= UseDistance && Trunk.state != SDoor::broken)
			{
				if (!CanOperateDoor(Trunk, false))
				{
					return ETrunkAction::None;
				}
				if (Trunk.recursive_door)
				{
					return b_all_recurs_opened || AreRecursiveDoorsOpened() ? ETrunkAction::Close : ETrunkAction::Open;
				}
				if (Trunk.state == SDoor::closed || Trunk.state == SDoor::closing)
				{
					return Trunk.CanStartOpening() ? ETrunkAction::Open : ETrunkAction::None;
				}
				return ETrunkAction::Close;
			}
			if (Trunk.state != SDoor::opened && Trunk.state != SDoor::opening && Trunk.state != SDoor::broken)
			{
				return ETrunkAction::None;
			}
		}

		// A recursive trunk must not bypass the configured door sequence.
		// A jointed trunk is usable once the chain opened its lid; a rigid
		// trunk has no lid, so the completed chain itself marks it usable.
		if (Trunk.recursive_door)
		{
			const bool ChainOpened = Trunk.joint == nullptr
				? AreRecursiveDoorsOpened()
				: (Trunk.state == SDoor::opened || Trunk.state == SDoor::broken);
			if (!ChainOpened)
				return ETrunkAction::None;
		}
		if (Trunk.joint)
		{
			float OpeningDistance = UseDistance;
			// Reuse the finite closed-leaf mesh test used by passenger doors.
			// No skeleton transform or physical door state is changed by picking.
			const bool OpeningHit = Trunk.ExitAreaValid
				? Trunk.RayHitsClosedDoor(LookPos, LookDir, &OpeningDistance) && OpeningDistance <= UseDistance
				: Trunk.IsExitThroughDoor(LookPos, LookDir, &OpeningDistance);
			if (!OpeningHit)
			{
				return ETrunkAction::None;
			}
			// Do not offer inventory through nearer bodywork or another door.
			if (Bone != BI_NONE && !OnLid && Distance + EPS_L < OpeningDistance)
			{
				return ETrunkAction::None;
			}
			return ETrunkAction::Inventory;
		}
	}

	// Rigid trunks have no movable lid: keep their direct-bone inventory use.
	return OnLid && Distance <= UseDistance ? ETrunkAction::Inventory : ETrunkAction::None;
}

bool CCar::TryUsableBones()
{
	if (UsableBones.empty())
		return false;

	UsableBonesActive = BI_NONE;

	RQR.r_clear();
	collide::ray_defs Q(Device.vCameraPosition, Device.vCameraDirection, 3.f, CDB::OPT_CULL, collide::rqtObject);

	if (g_pGameLevel->ObjectSpace.RayQuery(RQR, collidable.model, Q))
	{
		collide::rq_results& R = RQR;
		const int Count = (int)R.results.size();

		for (int k = 0; k < Count; ++k)
		{
			collide::rq_result* I = R.results.data() + k;
			if (IsGameTypeSingle() && UsableBones.contains(I->element))
			{
				UsableBonesActive = I->element;
				return true;
			}
		}
	}

	return false;
}

bool CCar::DoorSwitch(u16 id)
{
	xr_map<u16,SDoor>::iterator i;
	if(is_Door(id,i)) 
	{
		return i->second.Switch();
	}
	else
	{
		return false;
	}
}

bool CCar::DoorClose(u16 id)
{

	xr_map<u16,SDoor>::iterator i;
	if(is_Door(id,i)) 
	{
		i->second.Close();
		return true;
	}
	else
	{
		return false;
	}
}

bool CCar::DoorOpen(u16 id)
{

	xr_map<u16,SDoor>::iterator i;
	if(is_Door(id,i)) 
	{
		return i->second.Open();
	}
	else
	{
		return false;
	}
}

bool CCar::AreRecursiveDoorsOpened() const
{
	if (m_doors_recurs.empty())
		return false;

	for (const auto& DoorEntry : m_doors_recurs)
	{
		const SDoor* Door = DoorEntry.second;
		// A rigid leaf has nothing to open and is always passable, so it
		// counts as opened and must not keep the chain from completing.
		if (!Door || (Door->joint != nullptr && Door->state != SDoor::opened))
			return false;
	}

	return true;
}

bool CCar::AreRecursiveDoorsClosed() const
{
	if (m_doors_recurs.empty())
		return false;

	for (const auto& DoorEntry : m_doors_recurs)
	{
		const SDoor* Door = DoorEntry.second;
		// A rigid leaf never leaves closed, so it already counts as closed.
		if (!Door || (Door->joint != nullptr && Door->state != SDoor::closed))
			return false;
	}

	return true;
}

void CCar::UpdateRecursiveDoors()
{
	if (b_start_open_recursive)
	{
		// Doors are processed in their configured order. Skipping already
		// opened doors guarantees that a later door is never opened before
		// all previous doors in the chain.
		for (int i = 0; i < (int)m_doors_recurs.size(); ++i)
		{
			auto curr_dit = m_doors_recurs.find(i);
			if (curr_dit == m_doors_recurs.end())
				continue;

			SDoor* Door = curr_dit->second;
			// A rigid leaf is already passable (it has no leaf to move) and
			// would never report opened, so skip it instead of stalling the
			// chain on it.
			if (!Door || Door->joint == nullptr || Door->state == SDoor::opened)
				continue;

			if (Door->state == SDoor::opening)
				break;

			if (Door->state == SDoor::broken)
			{
				b_start_open_recursive = false;
				break;
			}

			if (!Door->IsDistOfSight(Device.vCameraPosition) || !Door->IsLineOfSight())
			{
				b_start_open_recursive = false;
				break;
			}

			if (!Door->Open())
			{
				// The door cannot start opening because another door of its
				// exclusive group is open. Stop the chain instead of retrying
				// it every frame.
				b_start_open_recursive = false;
				break;
			}
			break;
		}

		if (AreRecursiveDoorsOpened())
		{
			ScriptUseTrunk(m_bone_trunk);
			b_start_open_recursive = false;
			b_all_recurs_opened = true;
		}
	}

	if (b_start_close_recursive)
	{
		// Reverse order: the last door closes first, then the previous one,
		// down to the first door of the chain.
		for (int i = (int)m_doors_recurs.size() - 1; i >= 0; --i)
		{
			auto curr_dit = m_doors_recurs.find(i);
			if (curr_dit == m_doors_recurs.end())
				continue;

			SDoor* Door = curr_dit->second;
			// A rigid leaf is always closed; there is nothing to move back.
			if (!Door || Door->joint == nullptr || Door->state == SDoor::closed)
				continue;

			if (Door->state == SDoor::closing)
				break;

			if (Door->state == SDoor::broken)
			{
				b_start_close_recursive = false;
				break;
			}

			if (!Door->IsDistOfSight(Device.vCameraPosition) || !Door->IsLineOfSight())
			{
				b_start_close_recursive = false;
				break;
			}

			Door->Close();
			break;
		}

		if (AreRecursiveDoorsClosed())
		{
			b_start_close_recursive = false;
			b_all_recurs_opened = false;
		}
	}
}

void CCar::UpdateDoorState()
{
	PROF_EVENT("Car.UpdateDoorState");
	//////////////////////////////////////////////////////////
	for (int k = 0; k < (int)m_doors_update.size(); ++k)
	{
		SDoor* D = m_doors_update[k];
		if (!D->update)
		{
			m_doors_update.erase(m_doors_update.begin() + k);
			--k;
		}
		else
		{
			D->Update();
		}
	}
	UpdateRecursiveDoors();
}

void CCar::DropTrunkContents()
{
	if (inventory().m_ruck.empty())
	{
		return;
	}

	Fvector drop_base = Position();
	if (IKinematics* kinematics = PKinematics(Visual()))
	{
		if (m_bone_trunk != BI_NONE && m_bone_trunk < kinematics->LL_BoneCount())
		{
			drop_base = TrunkBoneWorldPos();
		}
	}

	const TIItemContainer trunk_items = inventory().m_ruck;
	for (PIItem item : trunk_items)
	{
		if (item == nullptr || item->object().getDestroy())
			continue;

		Fvector drop_position = drop_base;
		drop_position.x += Random.randF(-0.5f, 0.5f);
		drop_position.y += 1.f;
		drop_position.z += Random.randF(-0.5f, 0.5f);

		// Detach the item on the server first. A direct CInventory::DropItem()
		// only updates the local object and leaves CSE_Abstract::ID_Parent
		// pointing to the car, so the server later rejects the item as a car child.
		if (OnServer() && Level().Server != nullptr)
		{
			NET_Packet dummy;
			Level().Server->Process_event_reject(dummy, BroadcastCID, Device.dwTimeGlobal, ID(), item->object_id(), false);
		}

		item->object().XFORM().c.set(drop_position);
		if (!inventory().DropItem(&item->object(), false, false))
		{
			continue;
		}

		// CPhysicItem::activate_physic_shell() uses the old parent's XFORM.
		// Move the freshly created shell to the intended drop position.
		Fmatrix drop_xform = item->object().XFORM();
		drop_xform.c.set(drop_position);
		item->object().XFORM().set(drop_xform);
		if (CPhysicsShell* shell = item->object().PPhysicsShell())
		{
			shell->SetGlTransformDynamic(drop_xform);
			shell->set_LinearVel(Fvector().set(0.f, 0.f, 0.f));
			shell->set_AngularVel(Fvector().set(0.f, 0.f, 0.f));
		}
		item->object().spatial_move();
	}
}

void CCar::ShowTrunk()
{
	if (CurrentGameUI())
	{
		CurrentGameUI()->StartCarBody(Actor(), this);
	}
}

void CCar::OpenTrunkBone()
{
	if(m_doors_recurs.empty())
		DoorOpen(m_bone_trunk);
}

void CCar::CloseTrunkBone()
{
	if(m_doors_recurs.empty())
		DoorClose(m_bone_trunk);
	else
	{
		if(m_pPhysicsShell)
			m_pPhysicsShell->Enable();

		b_start_close_recursive = true;
		b_start_open_recursive = false;
	}
}

Fvector CCar::TrunkBoneWorldPos()
{
	if (IKinematics* pKinematics = PKinematics(Visual()))
	{
		if(m_bone_trunk != BI_NONE && m_bone_trunk < pKinematics->LL_BoneCount())
		{
			Fmatrix BoneMatrix;
			Fmatrix BoneMatrixRes;
			Fobb BoneOBB = pKinematics->LL_GetBox(m_bone_trunk);
			BoneOBB.xform_get(BoneMatrix);
			BoneMatrixRes.mul(pKinematics->LL_GetTransform(m_bone_trunk), BoneMatrix);
			BoneMatrix.mul(XFORM(), BoneMatrixRes);
			return BoneMatrix.c;
		}
	}
	return Fvector(Device.vCameraPosition);
}

namespace CarEngineDoor
{
	constexpr float StopError = 0.002f;
	constexpr float SlowTime = 0.03f;

	float DriveSpeed(float Angle, float Target, float Speed, float Step, const xr_optional<float>& HeldAngle)
	{
		// Once locked, let the hinge correct any error. Restarting the motor
		// under a steady load makes the leaf repeatedly drop and lift.
		const float Delta = Target - Angle;
		if ((HeldAngle && *HeldAngle == Target) || std::abs(Delta) <= StopError)
		{
			return 0.f;
		}

		// The requested travel stays below the remaining distance even at 50 Hz.
		return std::clamp(Delta / (Step + SlowTime), -Speed, Speed);
	}

	// ODE reports a hinge angle in [-pi, pi]. A folded bus door can be
	// only two degrees from that cut. Select the turn nearest its travel.
	bool Wrapped(float Angle, float Low, float High, float& Stop)
	{
		const float Offset = Angle - (Low + High) * 0.5f;
		if (std::abs(Offset) <= PI)
		{
			return false;
		}
		Stop = Offset < 0.f ? High : Low;
		return true;
	}

	Fmatrix LeafPose(const Fmatrix& Parent, const Fmatrix& Bind, const Fvector& Axis, const Fvector& Anchor, float Rotation)
	{
		Fmatrix Turn;
		Turn.rotation(Axis, Rotation);
		Fvector RotatedAnchor;
		Turn.transform_dir(RotatedAnchor, Anchor);
		Turn.c.sub(Anchor, RotatedAnchor);
		Fmatrix Local, World;
		Local.mul_43(Turn, Bind);
		World.mul_43(Parent, Local);
		return World;
	}
}

bool CCar::SEngineDoor::Bind(CPhysicsJoint* Joint, const Fmatrix& CarWorld)
{
	if (!Joint || !Joint->bActive || !Joint->IsHingeJoint())
	{
		return false;
	}

	CPhysicsElement* Parent = Joint->PFirst_element();
	CPhysicsElement* Leaf = Joint->PSecond_element();
	if (!Parent || !Leaf || !Parent->HasBody() || !Leaf->HasBody())
	{
		return false;
	}

	// Capture the actual joint frames before saved body transforms are applied.
	Fmatrix ParentWorld, LeafWorld, InvParent, InvCar;
	Parent->GetGlobalTransformDynamic(&ParentWorld);
	Leaf->GetGlobalTransformDynamic(&LeafWorld);
	InvParent.invert(ParentWorld);
	InvCar.invert(CarWorld);
	BindInParent.mul_43(InvParent, LeafWorld);
	Fvector Axis, Anchor;
	Joint->GetAxisDirDynamic(0, Axis);
	Joint->GetAnchorDynamic(Anchor);
	InvParent.transform_dir(AxisInParent, Axis);
	InvParent.transform_tiny(AnchorInParent, Anchor);
	InvCar.transform_tiny(anchor_local, Anchor);
	if (!safe_normalize(AxisInParent))
	{
		return false;
	}

	BindAngle = Joint->GetAxisAngle(0);
	// Box3D stores native limits in the joint description. Save the original
	// travel before either backend receives a temporary pair of equal stops.
	NativeLow = Joint->GetNativeParam(CPhysicsJoint::EParam::LoStop, 0);
	NativeHigh = Joint->GetNativeParam(CPhysicsJoint::EParam::HiStop, 0);
	float Low = Parent->isFixed() ? -NativeHigh : NativeLow;
	float High = Parent->isFixed() ? -NativeLow : NativeHigh;
	// Leave room for rounding on models with a stop authored at exactly pi.
	constexpr float Edge = PI - 0.005f;
	Low = std::clamp(Low, -Edge, Edge);
	High = std::clamp(High, -Edge, Edge);
	OpenAngle = Low;
	ClosedAngle = High;
	if (std::abs(Low) <= std::abs(High))
	{
		std::swap(OpenAngle, ClosedAngle);
	}
	joint = Joint;
	joint->SetNativeParam(CPhysicsJoint::EParam::MaxForce, 0, 0.f);
	joint->SetNativeParam(CPhysicsJoint::EParam::Velocity, 0, 0.f);
	return true;
}

float CCar::SEngineDoor::Target(bool EngineOn) const
{
	return EngineOn != OpenWhenOff ? OpenAngle : ClosedAngle;
}

void CCar::SEngineDoor::Place(float Angle)
{
	if (!joint || !joint->bActive)
	{
		return;
	}
	CPhysicsElement* Parent = joint->PFirst_element();
	CPhysicsElement* Leaf = joint->PSecond_element();
	if (!Parent || !Leaf || !Parent->isActive() || !Leaf->isActive())
	{
		return;
	}

	Fmatrix ParentWorld;
	Parent->GetGlobalTransformDynamic(&ParentWorld);
	const Fmatrix World = CarEngineDoor::LeafPose(ParentWorld, BindInParent, AxisInParent, AnchorInParent, BindAngle - Angle);
	Leaf->SetTransform(World, mh_clear);
	Leaf->ResetInterpolation();
	Fvector Linear(0.f, 0.f, 0.f);
	Fvector Angular(0.f, 0.f, 0.f);
	if (Parent->isEnabled())
	{
		Parent->GetPointVel(Linear, Leaf->mass_Center());
		Parent->get_AngularVel(Angular);
	}
	Leaf->set_LinearVel(Linear);
	Leaf->set_AngularVel(Angular);
	if (Force > 0.f && Speed > 0.f)
	{
		SetDrive(Angle, 0.f);
	}
}

void CCar::SEngineDoor::SetDrive(float Goal, float Velocity)
{
	using Param = CPhysicsJoint::EParam;
	if (HeldAngle)
	{
		if (*HeldAngle == Goal)
		{
			return;
		}

		// Restore both stops before driving away or locking the opposite end.
		joint->SetNativeParam(Param::LoStop, 0, NativeLow);
		joint->SetNativeParam(Param::HiStop, 0, NativeHigh);
		HeldAngle.reset();
	}

	if (Velocity == 0.f)
	{
		// A single stop only blocks motion in one direction. Equal stops
		// hold the hinge from both sides with no motor torque or body wake.
		joint->SetNativeParam(Param::MaxForce, 0, 0.f);
		joint->SetNativeParam(Param::Velocity, 0, 0.f);
		const float Stop = joint->PFirst_element()->isFixed() ? -Goal : Goal;
		joint->SetNativeParam(Param::LoStop, 0, Stop);
		joint->SetNativeParam(Param::HiStop, 0, Stop);
		HeldAngle = Goal;
		return;
	}

	if (joint->GetNativeParam(Param::MaxForce, 0) != Force)
	{
		joint->SetNativeParam(Param::MaxForce, 0, Force);
	}
	joint->SetNativeParam(Param::Velocity, 0, Velocity);
	CPhysicsElement* Leaf = joint->PSecond_element();
	if (Leaf && !Leaf->isEnabled())
	{
		Leaf->Enable();
	}
}

void CCar::SEngineDoor::Update(bool EngineOn, float Step)
{
	if (!joint || !joint->bActive || !joint->PFirst_element() || Force <= 0.f || Speed <= 0.f || Step <= 0.f)
	{
		return;
	}

	const float Low = std::min(OpenAngle, ClosedAngle);
	const float High = std::max(OpenAngle, ClosedAngle);
	float Angle = joint->GetAxisAngle(0);
	float Stop;
	if (CarEngineDoor::Wrapped(Angle, Low, High, Stop))
	{
		// A violent impulse crossed the cut. Recover at the adjacent stop
		// before the next solve can push the hinge through its entire range.
		Place(Stop);
		Angle = Stop;
	}

	const float Goal = Target(EngineOn);
	SetDrive(Goal, CarEngineDoor::DriveSpeed(std::clamp(Angle, Low, High), Goal, Speed, Step, HeldAngle));
}

#ifdef IXRAY_UNIT_TEST
bool ValidateEngineDoorsForTest()
{
	using namespace CarEngineDoor;
	const float Fold = deg2rad(178.f);
	for (float Sign : { -1.f, 1.f })
	{
		const float Goal = Sign * Fold;
		const float Low = std::min(0.f, Goal);
		const float High = std::max(0.f, Goal);
		float Stop;
		if (Wrapped(Goal, Low, High, Stop) || !Wrapped(-Sign * deg2rad(179.f), Low, High, Stop) || Stop != Goal)
		{
			return false;
		}
		for (float Step : { 0.02f, 0.01f, 0.005f })
		{
			float Angle = 0.f;
			xr_optional<float> HeldAngle = 0.f;
			for (float Target : { Goal, 0.f })
			{
				for (int Index = 0; Index < 400; ++Index)
				{
					const float Speed = DriveSpeed(Angle, Target, 4.f, Step, HeldAngle);
					if (Speed == 0.f)
					{
						break;
					}
					if (std::abs(Speed) > 4.f || Speed * (Target - Angle) <= 0.f || std::abs(Speed * Step) > std::abs(Target - Angle))
					{
						return false;
					}
					HeldAngle.reset();
					Angle += Speed * Step;
				}
				if (std::abs(Angle - Target) > StopError)
				{
					return false;
				}

				// Loading or reaching either end must leave the drive off
				// even under a persistent load beyond the old restart threshold.
				HeldAngle = Target;
				for (float Drift : { -0.03f, -0.005f, 0.f, 0.005f, 0.03f })
				{
					if (DriveSpeed(Target + Drift, Target, 4.f, Step, HeldAngle) != 0.f)
					{
						return false;
					}
				}
			}
		}
	}

	// A folding leaf must keep its pivot coincident with the moving parent's.
	Fmatrix Parent, Bind;
	Parent.rotateY(0.7f);
	Parent.c.set(18.f, 3.f, -5.f);
	Bind.identity();
	Bind.c.set(0.1f, 0.f, -0.3f);
	const Fvector Pivot(0.04f, 0.f, -0.28f);
	const Fmatrix Leaf = LeafPose(Parent, Bind, Fvector(0.f, 1.f, 0.f), Pivot, Fold);
	Fvector ParentPivot, LeafPivot, Offset;
	Offset.sub(Pivot, Bind.c);
	Leaf.transform_tiny(LeafPivot, Offset);
	Parent.transform_tiny(ParentPivot, Pivot);
	return ParentPivot.similar(LeafPivot, 0.0001f);
}
#endif

CCar::SDoor* CCar::GetFallbackExitDoor()
{
	if (m_doors.empty())
		return nullptr;

	SDoor* Jointed = nullptr;
	SDoor* Rigid = nullptr;

	for (auto& DoorEntry : m_doors)
	{
		SDoor& Door = DoorEntry.second;
		if (DoorEntry.first == m_bone_trunk)
			continue;
		if (Door.NoEntryExit)
			continue;

		if (Door.joint != nullptr)
		{
			if (!Door.recursive_door)
				return &Door;
			if (Jointed == nullptr)
				Jointed = &Door;
		}
		else if (Rigid == nullptr)
		{
			Rigid = &Door;
		}
	}

	if (Jointed != nullptr)
		return Jointed;
	if (Rigid != nullptr)
		return Rigid;

	return nullptr;
}

void CCar::RecalculateExitPosition()
{
	if (m_doors.empty() || bones_bind_forms.empty())
	{
		m_exit_position.set(Position());
		return;
	}

	auto door = m_doors.find(m_exit_door_bone);
	if (door != m_doors.end())
	{
		door->second.GetExitPosition(m_exit_position);
		return;
	}

	if (SDoor* Fallback = GetFallbackExitDoor())
		Fallback->GetExitPosition(m_exit_position);
	else
		m_exit_position.set(Position());
}

CCar::SDoor* GNearestDoor(CCar* pcar, xr_map<u16,CCar::SDoor> &doors, bool SkipBusyGroups)
{
	if (!pcar || !g_actor)
		return nullptr;

	Fvector center;
	Actor()->Center(center);

	const u16 TrunkBone = pcar->GetTrunkBone();

	auto FindNearest = [&](bool Jointed) -> CCar::SDoor*
	{
		xr_map<float, CCar::SDoor*> Candidates;
		for (auto I = doors.begin(); I != doors.end(); ++I)
		{
			CCar::SDoor& Door = I->second;
			if (Door.bone_id == BI_NONE) continue;
			if (Door.bone_id == TrunkBone) continue;
			if (Door.NoEntryExit) continue;
			if ((Door.joint != nullptr) != Jointed) continue;
			if (Jointed && !pcar->CanOperateDoor(Door, true) && Door.state != CCar::SDoor::broken &&
				(Door.state != CCar::SDoor::opened || !Door.IsFullyOpen()))
			{
				continue;
			}
			if (Jointed && SkipBusyGroups &&
				(Door.state == CCar::SDoor::closed || Door.state == CCar::SDoor::closing) &&
				!Door.CanStartOpening())
				continue;
			Candidates.insert(std::make_pair(Door.GetClosedWorldPosition().distance_to(center), &Door));
		}

		if (Candidates.empty())
			return nullptr;
		return std::min_element(Candidates.begin(), Candidates.end())->second;
	};

	if (CCar::SDoor* Door = FindNearest(true))
		return Door;
	return FindNearest(false);
}

void CCar::fill_doors_map(const char* S,xr_map<u16,SDoor>& doors)
{
	IKinematics* pKinematics	=smart_cast<IKinematics*>(Visual());
	if (pKinematics == nullptr)
		return;

	string64					S1;
	int count =					_GetItemCount(S);
	for (int i=0 ;i<count; ++i) 
	{
		_GetItem					(S,i,S1);

		u16 bone_id	=				pKinematics->LL_BoneID(S1);
		if (bone_id == BI_NONE)
		{
			Msg("! CCar [%s]: door bone '%s' was not found in the visual", cNameSect_str(), S1);
			continue;
		}

		SDoor						door(this);
		door.bone_id=				bone_id;
		doors.insert				(std::make_pair(bone_id,door));
		if (bone_map.find(bone_id) == bone_map.end())
			bone_map.insert(std::make_pair(bone_id,physicsBone()));
	}
}

void CCar::LoadDoorDefinitions(CInifile* ini, IKinematics* pKinematics)
{
	if (ini->line_exist("car_definition", "doors"))
		fill_doors_map(ini->r_string("car_definition", "doors"), m_doors);

	if (ini->line_exist("car_definition", "trunk_bone"))
	{
		const char* TrunkBoneName = ini->r_string("car_definition", "trunk_bone");
		u16 bone_id = pKinematics->LL_BoneID(TrunkBoneName);
		// A config may reference a bone that is absent from the visual.
		// Never insert BI_NONE into m_doors: GNearestDoor would try to
		// read its visual box and crash on exit.
		if (bone_id != BI_NONE)
		{
			m_bone_trunk = bone_id;
			SDoor					door(this);
			door.bone_id = bone_id;
			m_doors.insert(std::make_pair(bone_id, door));
			if (bone_map.find(bone_id) == bone_map.end())
				bone_map.insert(std::make_pair(bone_id, physicsBone()));
		}
		else
		{
			m_bone_trunk = BI_NONE;
			Msg("! CCar [%s]: trunk bone '%s' was not found in the visual", cNameSect_str(), TrunkBoneName);
		}
	}

	if (ini->line_exist("car_definition", "doors_use_recursive"))
	{
		string128					S1;
		const char*						S_ = ini->r_string("car_definition", "doors_use_recursive");
		int count = _GetItemCount(S_);
		for (int i = 0; i < count; ++i)
		{
			_GetItem(S_, i, S1);
			if(SDoor* door = Get_Door(pKinematics->LL_BoneID(S1), true))
			{
				m_doors_recurs.insert(std::make_pair(i, door));
				door->recursive_door = true;
			}
		}
	}
}
