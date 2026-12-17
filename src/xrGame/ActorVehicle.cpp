#include "StdAfx.h"


#include "Actor.h"
#include "../xrEngine/CameraBase.h"

#include "ActorEffector.h"
#include "holder_custom.h"
#ifdef DEBUG
#include "PHDebug.h"
#endif
#include "alife_space.h"
#include "Hit.h"
#include "PHDestroyable.h"
#include "Vehicles/Car/Car.h"
#include "CustomDevice.h"
#include "Torch.h"
#include "../Include/xrRender/Kinematics.h"
//#include "PHShellSplitter.h"

#include "actor_anim_defs.h"
#include "game_object_space.h"
#include "CharacterPhysicsSupport.h"
#include "ik/IKLimbsController.h"
#include "Inventory.h"
#include "player_hud.h"

#include "pch_script.h"
#include "game_object_space.h"

extern bool need_restore_detector;
#include "script_game_object.h"
#include "../xrScripts/script_callback_ex.h"

namespace
{
	bool HasOmfExtension(const char* Path)
	{
		const size_t Length = xr_strlen(Path);
		return Length >= 4 && _stricmp(Path + Length - 4, ".omf") == 0;
	}

	void StripOmfExtension(char* Path)
	{
		const size_t Length = xr_strlen(Path);
		if (Length >= 4 && _stricmp(Path + Length - 4, ".omf") == 0)
			Path[Length - 4] = 0;
	}
}

void CActor::LoadVehicleAnimationSet(LPCSTR Path)
{
	if (Path == nullptr || Path[0] == 0)
		return;

	IKinematicsAnimated* V = Visual() != nullptr ? Visual()->dcast_PKinematicsAnimated() : nullptr;
	if (V == nullptr)
		return;

	string_path FullPath = {};
	const size_t PathLength = xr_strlen(Path);
	if (PathLength + 4 >= sizeof(FullPath))
	{
		Msg("! [CarAnim] path is too long: '%s'", Path);
		return;
	}

	xr_strcpy(FullPath, Path);
	if (!HasOmfExtension(FullPath))
		xr_strcat(FullPath, ".omf");

	string_path OmfPath = {};
	xr_strcpy(OmfPath, FullPath);
	StripOmfExtension(OmfPath);

	if (!FS.exist(_game_meshes_, FullPath) && !FS.exist("$level$", FullPath))
	{
		Msg("! [CarAnim] '%s' not found, using standard driver animations", FullPath);
		return;
	}

	for (u16 Slot = 0; Slot < V->LL_MotionsSlotCount(); ++Slot)
	{
		const char* SlotId = V->LL_MotionsSlot(Slot).id().c_str();
		if (SlotId == nullptr || xr_strlen(SlotId) >= sizeof(string_path))
			continue;

		string_path SlotPath = {};
		xr_strcpy(SlotPath, SlotId);
		StripOmfExtension(SlotPath);
		if (_stricmp(SlotPath, OmfPath) == 0)
			return;
	}

	const u16 OldCount = V->LL_MotionsSlotCount();
	V->append_motion_from_path(cNameSect().c_str(), OmfPath);
	if (V->LL_MotionsSlotCount() == OldCount)
	{
		Msg("! [CarAnim] failed to load '%s', using standard driver animations", FullPath);
		return;
	}

	if (m_vehicle_anims != nullptr)
		m_vehicle_anims->Create(V);

	Msg("* [CarAnim] loaded '%s'", FullPath);
}

void CActor::attach_Vehicle(CHolderCustom* vehicle)
{
	if (vehicle == nullptr)
	{
		return;
	}

	if (m_holder)
	{
		return;
	}

	CCar* car = vehicle->cast_car();
	if (car == nullptr)
	{
		return;
	}

	m_holder = vehicle;
	// A fresh attachment starts on the seat, never in a leftover gunner pose or
	// with a visual rotation from the previous car.
	m_vehicle_visual_rotation = 0.f;
	SetVehicleLookAngles(0.f, 0.f);
	SetVehicleLookArmYaw(0.f);
	LeaveGunnerPose();

	if (!m_holder->attach_Actor(this))
	{
		m_holder = nullptr;
		return;
	}

	character_physics_support()->movement()->DestroyCharacter();
	// The on-foot movement state is refreshed only by UpdatePlayerView(), which
	// does not run while the actor sits in a holder. A stale run or sprint
	// state would survive the boarding, and the HUD movement layers and the
	// weapon idle animation read it, so a drawn personal weapon would keep
	// bobbing inside the cabin. Clear the movement state and rebuild the HUD
	// idle right away.
	mstate_wishful = 0;
	mstate_real = 0;
	if (this == Level().CurrentViewEntity() && g_player_hud != nullptr)
	{
		g_player_hud->OnMovementChanged(ACTOR_DEFS::EMoveCommand(0));
	}
	m_holderID = car->ID();

	if (CCustomDevice* device = GetDevice(true))
	{
		if (!device->IsHidden() && !device->IsHiding())
		{
			need_restore_detector = true;
			device->HideDetector(true, true);
		}
	}

	if (PIItem torch_item = inventory().ItemFromSlot(TORCH_SLOT))
	{
		if (CTorch* torch = torch_item->cast_torch())
		{
			torch->Switch(false);
		}
	}

	CStepManager::on_animation_start(MotionID(), 0);

	// A save can attach straight to a turret. Prepare only the pose at the
	// actual destination, before the attach callback can observe the model.
	car->UpdateGunnerState();
	if (!InGunnerPose())
	{
		ReapplyVehicleVisual();
	}

	this->callback(GameObject::eAttachVehicle)(car->lua_game_object());
}

void CActor::InvalidateVehiclePose()
{
	VehiclePoseReady = false;
	setVisible(false);
	if (TIKLimbsController* IK = GetComponent<TIKLimbsController>())
	{
		IK->SetSuspended(true);
	}
}

void CActor::ReapplyVehicleVisual()
{
	CCar* car = GetCar();
	if (car == nullptr)
	{
		return;
	}

	InvalidateVehiclePose();
	IKinematicsAnimated* V = Visual() != nullptr ? Visual()->dcast_PKinematicsAnimated() : nullptr;
	if (!V || !m_anims || !m_vehicle_anims)
	{
		return;
	}

	IKinematics* pK = V->dcast_PKinematics();
	ResetCallbacks();

	// The rest headings belong to the previous skeleton and weapon clip; the
	// callbacks below measure them again before the aim correction uses them.
	VehicleLookChestRest = 0.f;
	VehicleLookHeadRest = 0.f;
	VehicleLookRestReady = false;

	const u16 HeadBone = pK->LL_BoneID("bip01_head");
	if (HeadBone != BI_NONE)
	{
		pK->LL_GetBoneInstance(HeadBone).set_callback(bctPhysics, VehicleHeadCallback, this);
	}

	// The aim correction is measured against the heading the clip actually
	// gives the chest, so the chest needs its own reading callback.
	const u16 ChestBone = pK->LL_BoneID("bip01_spine2");
	if (ChestBone != BI_NONE)
	{
		pK->LL_GetBoneInstance(ChestBone).set_callback(bctCustom, VehicleChestCallback, this);
	}

	// The passenger aim twist needs its own spine callback: ResetCallbacks()
	// removed the on-foot torso callbacks, and the head callback only covers
	// the part the chest cannot reach.
	const u16 SpineBone = pK->LL_BoneID("bip01_spine");
	if (SpineBone != BI_NONE)
	{
		pK->LL_GetBoneInstance(SpineBone).set_callback(bctCustom, VehicleSpineCallback, this);
	}

	// The arms turn on their own so the barrel can reach the crosshair while
	// the chest stays where the clip puts it. The clavicles carry the arms, so
	// the hands and the weapon move together instead of the weapon sliding
	// between still hands.
	const u16 LeftClavicle = pK->LL_BoneID("bip01_l_clavicle");
	if (LeftClavicle != BI_NONE)
	{
		pK->LL_GetBoneInstance(LeftClavicle).set_callback(bctCustom, VehicleArmCallback, this);
	}
	const u16 RightClavicle = pK->LL_BoneID("bip01_r_clavicle");
	if (RightClavicle != BI_NONE)
	{
		pK->LL_GetBoneInstance(RightClavicle).set_callback(bctCustom, VehicleArmCallback, this);
	}

	LoadVehicleAnimationSet(car->DriverCarAnimation());

	m_current_head.invalidate();
	m_current_legs.invalidate();
	m_current_torso.invalidate();
	m_current_vehicle_torso.invalidate();
	m_current_vehicle_torso_blend = nullptr;
	m_current_legs_blend = nullptr;
	m_current_torso_blend = nullptr;
	m_current_jump_blend = nullptr;

	if (InGunnerPose())
	{
		ApplyGunnerPose();
		if (TIKLimbsController* IK = GetComponent<TIKLimbsController>())
		{
			IK->SetSuspended(false);
		}
	}
	else if (!PlayVehicleSeatIdle(*car))
	{
		return;
	}
	VehiclePoseReady = true;
	car->ApplyDriverModelVisibility(car->HasFirstCam(), true);
}

void CActor::SetVehicleAnimationsEnabled(bool Enabled, bool FreshPose)
{
	IKinematicsAnimated* K = Visual() != nullptr ? Visual()->dcast_PKinematicsAnimated() : nullptr;
	const bool WasPaused = m_vehicle_anim_pause.Paused;
	CCar* Car = GetCar();
	if (!Enabled && K)
	{
		// On a camera switch, replace even a mid-turn blend with the neutral
		// seat pose. A fresh attachment has already selected these exact tracks.
		// Only the driver has steering cycles to reset; a passenger seat pose is
		// static, and replaying it would overwrite the active weapon torso with
		// the default passenger one.
		const bool SkipPassengerRebuild =
			VehiclePoseReady && Car != nullptr && !Car->IsDriverSeat() && Car->PersonalWeaponPoseWanted();
		if (!FreshPose && !WasPaused && Car != nullptr && !SkipPassengerRebuild)
		{
			VehiclePoseReady = PlayVehicleSeatIdle(*Car);
			K->LL_ResetInertialization();
		}
		if (K->GetUpdateTracksCalback() != &m_vehicle_anim_pause)
		{
			m_vehicle_anim_pause.Previous = K->GetUpdateTracksCalback();
			K->SetUpdateTracksCalback(&m_vehicle_anim_pause);
		}
		m_vehicle_anim_pause.Paused = true;
	}
	else
	{
		if (K && K->GetUpdateTracksCalback() == &m_vehicle_anim_pause)
		{
			K->SetUpdateTracksCalback(m_vehicle_anim_pause.Previous);
		}
		m_vehicle_anim_pause.Previous = nullptr;
		m_vehicle_anim_pause.Paused = false;
		if ((WasPaused || FreshPose) && VehiclePoseReady && !InGunnerPose() && Car && Car->IsDriverSeat())
		{
			if (Car->e_state_steer == CCar::right || Car->e_state_steer == CCar::left)
			{
				steer_Vehicle(Car->e_state_steer == CCar::right ? 1.f : -1.f, !FreshPose);
			}
		}
	}
	if (FreshPose && K)
	{
		K->LL_ResetInertialization();
	}
}

void CActor::RestoreFootPose()
{
	VehiclePoseReady = false;
	LeaveGunnerPose();
	m_vehicle_visual_rotation = 0.f;
	SetVehicleLookAngles(0.f, 0.f);
	SetVehicleLookArmYaw(0.f);
	SetVehicleAnimationsEnabled(true);
	TIKLimbsController* IK = GetComponent<TIKLimbsController>();
	if (IK)
	{
		IK->SetSuspended(true); // Drop any contacts on the turret as well.
	}
	IKinematicsAnimated* V = Visual() ? Visual()->dcast_PKinematicsAnimated() : nullptr;
	if (V && !getDestroy() && g_Alive())
	{
		SetCallbacks();
		V->PlayCycle(m_anims->m_normal.legs_idle, false);
		V->PlayCycle(m_anims->m_normal.m_torso_idle, false);
		V->PlayCycle(m_anims->m_normal.m_head_idle, false);
		V->LL_ResetInertialization();
	}
	if (IK && V)
	{
		IK->SetSuspended(false);
	}
}

void CActor::detach_Vehicle()
{
	if (m_holder == nullptr)
	{
		return;
	}

	CCar* car = m_holder->cast_car();
	if (car == nullptr)
	{
		return;
	}

	car->PPhysicsShell()->SplitterHolderDeactivate();

	m_holder->detach_Actor();

	const Fvector exit_pos = m_holder->ExitPosition();
	const Fvector exit_vel = m_holder->ExitVelocity();

	// The character is destroyed while the actor is attached, so create it only
	// at the exit point. Activating it before detaching created a body inside the
	// car and pushed the vehicle on the first exit after loading a save.
	Position().set(exit_pos);
	character_physics_support()->movement()->SetPosition(exit_pos);
	character_physics_support()->movement()->CreateCharacter();
	character_physics_support()->movement()->SetPosition(exit_pos);
	character_physics_support()->movement()->SetVelocity(exit_vel);
	character_physics_support()->movement()->ActivateBoxDynamic(0);

	car->PPhysicsShell()->SplitterHolderActivate();

	r_model_yaw = -m_holder->Camera()->yaw;
	r_torso.yaw = r_model_yaw;
	r_model_yaw_dest = r_model_yaw;
	m_holder = nullptr;
	cam_Set(eacFirstEye);
	m_holderID = ALife::INVALID_OBJECT_ID;

	this->callback(GameObject::eDetachVehicle)(car->lua_game_object());
}

bool CActor::use_Vehicle(CHolderCustom* object)
{
	CHolderCustom* vehicle = object;
	Fvector center;
	Center(center);
	if (m_holder)
	{
		if (!vehicle && m_holder->Use(Device.vCameraPosition, Device.vCameraDirection, center))
		{
			detach_Vehicle();
		}
		else
		{
			if (m_holder == vehicle)
			{
				if (m_holder && m_holder->Use(Device.vCameraPosition, Device.vCameraDirection, center))
				{
					detach_Vehicle();
				}
			}
		}
		return true;
	}
	else
	{
		if (vehicle != nullptr)
		{
			if (vehicle->Use(Device.vCameraPosition, Device.vCameraDirection, center))
			{
				if (pCamBobbing)
				{
					Cameras().RemoveCamEffector(eCEBobbing);
					pCamBobbing = nullptr;
				}

				attach_Vehicle(vehicle);
			}
			else if (CCar* car = vehicle->cast_car())
			{
				this->callback(GameObject::eUseVehicle)(car->lua_game_object());
			}

			return true;
		}
		return false;
	}
}

void CActor::on_requested_spawn(CObject* object)
{
	// The client spawn manager drops the callback after invoking it, so the
	// actor must not try to remove it again during level unload.
	m_holder_id = ALife::INVALID_OBJECT_ID;

	CCar* car = object != nullptr ? object->cast_car() : nullptr;
	if (car == nullptr)
	{
		return;
	}

	attach_Vehicle(car);
	if (m_holder != car)
	{
		return;
	}

	// While attached, the torso yaw is relative to the occupied seat frame:
	// the car and seat transforms already provide the world heading, and
	// VehicleHeadCallback applies the torso as a bone-space offset. Writing the
	// car world yaw here rotated the head sideways after loading a save. The
	// saved camera direction is restored by the car camera update itself.
	Fvector xyz;
	car->XFORM().getXYZi(xyz);
	r_model_yaw = xyz.y;
	r_model_yaw_dest = r_model_yaw;
	r_model_yaw_delta = 0.f;
	r_torso.yaw = 0.f;
}
