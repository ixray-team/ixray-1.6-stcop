#include "StdAfx.h"
#pragma hdrstop
#ifdef DEBUG
#include "ode_include.h"
#include "../xrEngine/StatGraph.h"
#include "PHDebug.h"
#endif
#include "alife_space.h"
#include "Hit.h"
#include "PHDestroyable.h"
#include "Vehicles/Car/Car.h"
#include "Actor.h"
#include "cameralook.h"
#include "CameraFirstEye.h"
#include "script_entity_action.h"
#include "../xrEngine/xr_level_controller.h"
#include "../../Include/xrRender/Kinematics.h"
#include "Level.h"
#include "Vehicles/Car/CarWeapon.h"
#include "../xrEngine/xr_input.h"

// Transport actions form their own group and take precedence over pedestrian
// actions, so a key bound in agTransport cannot trigger an action from the
// default group inside a car (and the other way around).
static int CarInputAction(int cmd)
{
	const EGameActions TransportAction = get_binded_action(cmd, agTransport);
	if (TransportAction != kNOTBINDED)
		return TransportAction;

	if (is_binded(kWPN_FUNC, cmd))
		return kWPN_FUNC;
	if (is_binded(kWPN_NEXT, cmd))
		return kWPN_NEXT;
	if (is_binded(kWPN_FIREMODE_NEXT, cmd))
		return kWPN_FIREMODE_NEXT;

	return get_binded_action(cmd);
}

namespace
{
	bool IsPedalAction(int Action)
	{
		return Action == kFWD || Action == kBACK || Action == kBRAKE;
	}

	bool HandleCarDevicePress(CActor* Driver, int Key, int Action)
	{
		if (!Driver)
		{
			return false;
		}

		if (Action == kCLEARGASMASK)
		{
			Driver->ClearMask();
			return true;
		}

		// Night vision belongs to the radial menu group. Never override a driving key.
		if (Action == kNIGHT_VISION || (Action == kNOTBINDED && is_binded(kNIGHT_VISION, Key)))
		{
			Driver->SwitchNightVision();
			return true;
		}
		return false;
	}
}

static bool IsActionKeyHeld(EGameActions Action)
{
	if (pInput == nullptr)
	{
		return false;
	}

	const int Key0 = get_action_dik(Action, 0);
	const int Key1 = get_action_dik(Action, 1);
	const bool ControllerMode = pInput->GetControllerMode();

	auto IsDown = [ControllerMode](int Dik)
	{
		if (Dik == 0)
		{
			return false;
		}
		return ControllerMode ? pInput->iGetAsyncGamepadKeyState(Dik) : pInput->iGetAsyncKeyState(Dik);
	};

	return IsDown(Key0) || IsDown(Key1);
}

bool CCar::DriverControlsRestricted() const
{
	const CActor* Driver = OwnerActor();
	return IsDriverSeat() && Driver && (Driver->HasVehicleHudAnimation() ||
		(PersonalWeaponRestrictDriverControls && PersonalWeaponPoseWanted()));
}

bool CCar::DriverActionBlocked(int Action) const
{
	if (!DriverControlsRestricted())
	{
		return false;
	}

	switch (Action)
	{
	case kENGINE:
	case kTRANSMISSION_UP:
	case kTRANSMISSION_DOWN:
	case kBOOST:
	case kSIGNAL:
	case kDROP:
	case kTORCH:
	case kL_STRAFE:
	case kR_STRAFE:
		return true;
	default:
		return false;
	}
}

void CCar::UpdateDriverControlRestrictions()
{
	const bool Restricted = DriverControlsRestricted();
	if (Restricted && !DriverControlsWereRestricted)
	{
		// Do not release either pedal: that can select reverse or cancel braking.
		SetSteeringInput(false, false);
		TrackSteering = 0.f;
		m_steer_boost = 0.f;
		b_nitro_engage = false;
		b_auto_transmission_stop = false;
		m_car_sound->Horn(false);
	}
	DriverControlsWereRestricted = Restricted;
}

void CCar::PanFifthCamera(float Horizontal, float Vertical)
{
	Fvector Target;
	XFORM().transform_tiny(Target, bind_center);
	const float Speed = std::clamp(Target.distance_to(active_camera->Position()) / 10.f, 3.f, 15.f);
	active_camera->vPosition.mad(active_camera->Right(), -Horizontal * Speed);
	active_camera->vPosition.mad(active_camera->Up(), Vertical * Speed);
}

void	CCar::OnMouseMove(int dx, int dy)
{
	if (!IsMyCar() && !g_dedicated_server)					return;
	if(active_camera->tag == EctSecondCam || active_camera->tag == EctThridCam)
		m_camera_last_mmove_time = Device.dwTimeGlobal;
	auto CWPB = OwnerActor() && OwnerActor()->HasVehicleHudAnimation() ? m_car_weapons.end() : m_car_weapons.begin();
	for(;CWPB!=m_car_weapons.end();++CWPB)
	{
		if((*CWPB)->IsActive())
		{
			if(active_camera->tag == EctFirstCam)
			{
				if((*CWPB)->CameraEnabled())
				{
					(*CWPB)->OnMouseMove(dx, dy);
					return;
				}
			}
			else
				m_pPhysicsShell->Enable();
		}
	}
	CCameraBase* C	= active_camera;
	float scale		= (C->f_fov/g_fov)*psMouseSens * psMouseSensScale/50.f;
	if (C->tag == EctFiveCam)
	{
		PanFifthCamera(float(dx) * scale, float(dy) * (psMouseInvert ? -0.75f : 0.75f) * scale);
		return;
	}
	if (dx){
		float d		= float(dx)*scale;
		C->Move((d<0)?kLEFT:kRIGHT, std::abs(d));
	}
	if (dy){
		float d		= ((psMouseInvert)?-1:1)*float(dy)*scale*3.f/4.f;
		C->Move((d>0)?kUP:kDOWN, std::abs(d));
	}
}

void CCar::ZoomCamera(int cmd, float step, ECarZoomMode mode)
{
	if (active_camera->tag == EctFirstCam)
	{
		return;
	}

	if (active_camera->tag == EctFiveCam)
	{
		Fvector Target;
		XFORM().transform_tiny(Target, bind_center);
		const Fvector Offset = Target - active_camera->Position();
		const float Distance = Offset.magnitude();
		const float Travel = cmd == kCAM_ZOOM_IN ? std::min(step, std::max(0.f, Distance - Device.fViewportNear)) : -step;
		if (Distance > EPS_L)
		{
			active_camera->vPosition.mad(Offset, Travel / Distance);
		}
		else if (Travel < 0.f)
		{
			active_camera->vPosition.mad(active_camera->vDirection, Travel);
		}
		return;
	}

	if (mode == ECarZoomMode::FixedStep)
	{
		active_camera->Move(cmd, step);
	}
	else
	{
		active_camera->Move(cmd);
	}
}

void CCar::OnMouseWheel(int direction)
{
	if ((!IsMyCar() && !g_dedicated_server) || (OwnerActor() && OwnerActor()->HasVehicleHudAnimation()))
	{
		return;
	}

	// A wheel notch is a fixed slice of the configured zoom speed, so it does
	// not depend on the frame rate. The keyboard keeps the continuous
	// rot_speed.z * dt path.
	constexpr float WheelZoomSeconds = 0.05f;
	float WheelStep = active_camera->rot_speed.z * WheelZoomSeconds;
	if (WheelStep <= 0.f)
	{
		WheelStep = 0.5f;
	}

	const int cmd = direction > 0 ? kCAM_ZOOM_IN : kCAM_ZOOM_OUT;
	ZoomCamera(cmd, WheelStep, ECarZoomMode::FixedStep);
}
#include"../xrEngine/xr_input.h"
void CCar::OnKeyboardPress(int cmd)
{
	if (!IsMyCar() && !g_dedicated_server)								return;
	UpdateDriverControlRestrictions();
	const int InputAction = CarInputAction(cmd);
	CActor* Driver = OwnerActor();
	if (DriverActionBlocked(InputAction) ||
		(Driver && Driver->HasVehicleHudAnimation() && !IsPedalAction(InputAction) && InputAction != kDETECTOR) ||
		HandleCarDevicePress(Driver, cmd, InputAction))
	{
		return;
	}

	// The passenger seat keeps the turret and camera controls, but the car
	// itself is driven only from the driver seat.
	if (!IsDriverSeat())
	{
		switch (InputAction)
		{
			case kENGINE:
			case kBRAKE:
			case kTRANSMISSION_UP:
			case kTRANSMISSION_DOWN:
			case kBOOST:
			case kSIGNAL:
			case kFWD:
			case kBACK:
			case kR_STRAFE:
			case kL_STRAFE:
			case kDROP:
			case kTORCH:
				return;
			default:
				break;
		}
	}

	switch (InputAction)
	{
		case kCAM_1:	OnCameraChange(EctFirstCam);	break;
		case kCAM_2:	OnCameraChange(EctSecondCam);	break;
		case kWPN_ZOOM:
		{
			if (!PersonalWeaponPoseWanted())
			{
				m_camera_aim_held = true;
			}
		}break;
		case kCAM_3:
		{
			if (active_camera->tag == EctThridCam)
				OnCameraChange(EctFourthCam);
			else if (FifthCameraEnabled && active_camera->tag == EctFourthCam)
				OnCameraChange(EctFiveCam);
			else
				OnCameraChange(EctThridCam);
		}break;
		case kWPN_NEXT:
		{
			if (GetWeaponActive() && GetWeaponActive()->GetCurrGun())
				GetWeaponActive()->GetCurrGun()->SwitchAmmoType();
		}break;
		case kWPN_FIREMODE_PREV:
		{
			if (GetWeaponActive() && GetWeaponActive()->GetCurrGun())
				GetWeaponActive()->GetCurrGun()->OnPrevFireMode();
		}break;
		case kWPN_FIREMODE_NEXT:
		{
			if (GetWeaponActive() && GetWeaponActive()->GetCurrGun())
				GetWeaponActive()->GetCurrGun()->OnNextFireMode();
		}break;
		case kWPN_1:
		case kWPN_2:
		case kWPN_3:
		case kWPN_4:
		case kWPN_5:
		case kWPN_6:
		case kWPN_7:
		{
			// A personal weapon claims its slot hotkey. Pressing the same key
			// again leaves the seat for a turret; without a turret the normal
			// inventory action holsters the weapon. With no personal weapon in
			// that slot the key keeps selecting the mounted turret.
			if (!HandlePersonalWeaponHotkey(InputAction) && InputAction <= kWPN_6)
			{
				SelectTurret(InputAction - kWPN_1);
			}
		}break;
		case kWPN_FIRE:
			{
				auto CWPB = m_car_weapons.begin();
				for(;CWPB!=m_car_weapons.end();++CWPB)
					if((*CWPB)->IsActive())
						(*CWPB)->Action(CCarTurret::eWpnFire, 1);
			}break;
		case kWPN_FUNC:
			{
				auto CWPB = m_car_weapons.begin();
				for(;CWPB!=m_car_weapons.end();++CWPB)
					if((*CWPB)->IsActive())
						(*CWPB)->SetGunCircle();
			}break;
	};
	auto CWPB = m_car_weapons.begin();
	for(;CWPB!=m_car_weapons.end();++CWPB)
		if((*CWPB)->IsActive() && !(*CWPB)->CombinedInput())
			return;


	switch (InputAction)
	{
		case kENGINE:			SwitchEngine();							break;
		case kBRAKE:			PressBreaks();							break;
		case kTRANSMISSION_UP:
			b_auto_transmission_stop = true;
			TransmissionUp();
			break;
		case kTRANSMISSION_DOWN:
			b_auto_transmission_stop = true;
			TransmissionDown();
			break;
		case kBOOST:			b_nitro_engage = true;					break;
		case kSIGNAL:			m_car_sound->Horn(true);				break;
		case kFWD:				PressForward();							break;
		case kBACK:				PressBack();							break;
		case kR_STRAFE:			SetSteeringInput(lsp, true);	break;
		case kL_STRAFE:			SetSteeringInput(true, rsp);	break;
		case kDROP:				m_car_sound->Horn(true);				break;
		case kTORCH:
		{
			ToggleLights();

			if(OwnerActor() && m_torch_usage)
				OwnerActor()->UseTorch();
		}break;
		case kDETECTOR:			ToggleDetectorInCar();					break;
		case kUSE:		            				 break;
	};

	if (OnClient() && Owner())
	{
		NET_Packet P;
		CGameObject::u_EventGen(P, GE_GAME_EVENT, Owner()->ID());
		P.w_u16(GAME_EVENT_MP_CAR_INPUT);
		P << ID();
		P.w_u8(cmd);
		P.w_u8(true);
		CGameObject::u_EventSend(P);
	}
}

void	CCar::OnKeyboardRelease(int cmd)
{
	if (!IsMyCar() && !g_dedicated_server)								return;
	switch (CarInputAction(cmd))	
	{
		case kTRANSMISSION_UP:
		case kTRANSMISSION_DOWN:	b_auto_transmission_stop = false; break;
		case kWPN_ZOOM:	m_camera_aim_held = false; break;
		case kBOOST:	b_nitro_engage = false; break;
		case kSIGNAL:	m_car_sound->Horn(false); break;
		case kBRAKE:	ReleaseBreaks();			break;
		case kFWD:		ReleaseForward();			break;
		case kBACK:		ReleaseBack();				break;
		case kL_STRAFE:	SetSteeringInput(false, rsp);	break;
		case kR_STRAFE:	SetSteeringInput(lsp, false);	break;
		case kDROP: m_car_sound->Horn(false); break;
		case kWPN_FIRE:
		{
			auto CWPB = m_car_weapons.begin();
			for(;CWPB!=m_car_weapons.end();++CWPB)
				if((*CWPB)->IsActive())
					(*CWPB)->Action(CCarTurret::eWpnFire, 0);
		}break;
	};

	if (OnClient() && Owner())
	{
		NET_Packet P;
		CGameObject::u_EventGen(P, GE_GAME_EVENT, Owner()->ID());
		P.w_u16(GAME_EVENT_MP_CAR_INPUT);
		P << ID();
		P.w_u8(cmd);
		P.w_u8(false);
		CGameObject::u_EventSend(P);
	}
}
void	CCar::OnKeyboardHold(int cmd)
{
	if (!IsMyCar() && !g_dedicated_server)
	{
		return;
	}
	UpdateDriverControlRestrictions();
	const int Action = CarInputAction(cmd);
	if (DriverActionBlocked(Action))
	{
		return;
	}
	if (!IsPedalAction(Action) && OwnerActor() && OwnerActor()->HasVehicleHudAnimation())
	{
		if (active_camera->tag != EctFiveCam && (Action == kUP || Action == kDOWN || Action == kLEFT || Action == kRIGHT))
		{
			active_camera->Move(Action);
		}
		return;
	}

	if (!IsDriverSeat())
	{
		switch (Action)
		{
			case kBOOST:
			case kSIGNAL:
			case kBACK:
			case kR_STRAFE:
			case kL_STRAFE:
			case kDROP:
				return;
			default:
				break;
		}
	}

	auto CWPB = m_car_weapons.begin();
	for(;CWPB!=m_car_weapons.end();++CWPB)
		if((*CWPB)->IsActive() && !(*CWPB)->CombinedInput())
			return;
	// Reset once per frame, not on every held key. KeyboardUpdate sends hold
	// for all pressed keys, so resetting here for every call meant that a
	// later key (for example kFWD) cleared the boost set by steering.
	if (m_steer_boost_frame != Device.dwFrame)
	{
		m_steer_boost_frame = Device.dwFrame;
		m_steer_boost = 0.f;
	}
	float steer_boost = 0.f;
	const bool LeftHeld = IsActionKeyHeld(kL_STRAFE);
	const bool RightHeld = IsActionKeyHeld(kR_STRAFE);
	const bool SteerInputConflict = LeftHeld && RightHeld;
	// Recover a lost press or opposite release only on a local steering hold.
	// Keep seat, turret and input routing checks above this point.
	if ((Action == kL_STRAFE || Action == kR_STRAFE) && !g_dedicated_server &&
		pInput && !pInput->GetControllerMode() && (LeftHeld || RightHeld) &&
		(lsp != LeftHeld || rsp != RightHeld))
	{
		PROF_MESSAGE("Car.SteeringInputRecovered");
		SetSteeringInput(LeftHeld, RightHeld);
	}
	float boost_left = 1.f;
	float boost_right = 1.f;
	float boost_speed = 1.f - GetSpeedKmH() * 0.002f;
	clamp(boost_speed, 0.5f, 1.f);

	// Both yaw assists assume every tire can transmit the extra yaw. A broken
	// (punctured) wheel removes that assumption, so they stay off until the
	// wheel is repaired.
	const bool Pivot = IsTrackPivot();
	const bool SteerBoostAllowed = !Pivot && !HasBrokenWheel();

	if (GetSpeedKmH() > m_steer_speed_boost_threshold)
	{
		if (m_steer_speed_boost && !b_burnout && SteerBoostAllowed)
		{
			const float LongitudinalSpeed = GetVelocity().dotproduct(XFORM().k);
			// Reverse turns the hull in the opposite direction for the same
			// steering input. Flip yaw rate into travel space so both directions
			// use the same turn/counter-turn feedback and compensation. The pedal
			// is only a fallback at standstill.
			const bool ReverseMotion = LongitudinalSpeed < 0.f || (LongitudinalSpeed == 0.f && bkp && !fwp);
			const float TurnRate = GetAVelocity().dotproduct(XFORM().j) * (ReverseMotion ? -1.f : 1.f);
			if (LongitudinalSpeed != 0.f || fwp || bkp)
			{
				if (TurnRate > 0.f)
				{
					boost_left = 1.f + m_steer_counter_turn_factor * TurnRate; //counter twist
					boost_right = 1.f - m_steer_turn_factor * TurnRate;
				}
				else
				{
					boost_left = 1.f + m_steer_turn_factor * TurnRate;
					boost_right = 1.f - m_steer_counter_turn_factor * TurnRate; //counter twist
				}
			}


			if (boost_left < 0.f)
			{
				boost_left = boost_left * m_steer_turn_compensation + m_steer_turn_delta;
				clamp(boost_left, boost_left, 0.f);
			}
			if (boost_right < 0.f)
			{
				boost_right = boost_right * m_steer_turn_compensation + m_steer_turn_delta;
				clamp(boost_right, boost_right, 0.f);
			}

			float speed = (GetSpeedKmH() - 20.f) * 0.005f;
			clamp(speed, 0.f, m_steer_turn_compensation_max);
			clamp(boost_left, -speed, boost_left);
			clamp(boost_right, -speed, boost_right);

			if (ReverseMotion)
			{
				boost_left *= -0.5f;
				boost_right *= -0.5f;
			}
		}
	}
	else
	{
		if (m_steer_spin_boost && b_burnout && SteerBoostAllowed)
		{
			boost_left -= GetSpeedKmH() * 0.1f;
			boost_right -= GetSpeedKmH() * 0.1f;
		}
	}


	float boost_brake = GetSpeedKmH() * 0.01f;
	float brake = 0.f;

	constexpr float FifthMoveSpeed = 7.f;
	switch (Action)
	{
		case kBOOST: b_nitro_engage = true; break;
		case kSIGNAL: m_car_sound->Horn(true); break;
		case kBACK: if (OwnerActor() && b_engine_on) brake = boost_brake * (m_brake_boost * Device.fTimeDelta);	break;
		case kR_STRAFE:	if (!SteerInputConflict && OwnerActor() && b_engine_on && SteerBoostAllowed && (m_steer_speed_boost || m_steer_spin_boost)) { steer_boost = boost_speed * boost_right * Device.fTimeDelta; m_steer_boost = steer_boost; } break;
		case kL_STRAFE:	if (!SteerInputConflict && OwnerActor() && b_engine_on && SteerBoostAllowed && (m_steer_speed_boost || m_steer_spin_boost)) { steer_boost = boost_speed * boost_left * -(Device.fTimeDelta); m_steer_boost = steer_boost; } break;
		case kDROP: m_car_sound->Horn(true); break;
		case kCAM_ZOOM_IN:
			ZoomCamera(kCAM_ZOOM_IN, active_camera->rot_speed.z * Device.fTimeDelta, ECarZoomMode::Continuous);
			break;
		case kCAM_ZOOM_OUT:
			ZoomCamera(kCAM_ZOOM_OUT, active_camera->rot_speed.z * Device.fTimeDelta, ECarZoomMode::Continuous);
			break;
		case kUP:
		case kDOWN:
		case kLEFT:
		case kRIGHT:
		{
			if (active_camera->tag != EctFiveCam)
			{
				active_camera->Move(Action);
			}
			else if (Action == kUP || Action == kDOWN)
			{
				ZoomCamera(Action == kUP ? kCAM_ZOOM_IN : kCAM_ZOOM_OUT, FifthMoveSpeed * Device.fTimeDelta, ECarZoomMode::Continuous);
			}
			else
			{
				const float Direction = Action == kRIGHT ? 1.f : -1.f;
				active_camera->vPosition.mad(active_camera->Right(), Direction * FifthMoveSpeed * Device.fTimeDelta);
			}
		}break;
	}

	if (m_pPhysicsShell && m_pPhysicsShell->isActive())
	{
		m_pPhysicsShell->Enable();

		if (!Pivot && m_pPhysicsShell->get_ElementByStoreOrder(0) && mb_traction)
		{
			if (GetSpeedKmH() > m_steer_speed_boost_threshold)
			{
				if (m_steer_speed_boost && !b_burnout && SteerBoostAllowed)
				{
					Fvector angular_velocity = GetAvelAxes(0);
					angular_velocity.y += steer_boost * m_steer_speed_boost;
					SetAvelAxes(0, angular_velocity);
				}
			}
			else
			{
				if (m_steer_spin_boost && b_burnout && SteerBoostAllowed)
				{
					Fvector angular_velocity = GetAvelAxes(0);
					angular_velocity.y += steer_boost * m_steer_spin_boost;
					SetAvelAxes(0, angular_velocity);
				}
			}

			// slip_sliding_threshold = 0 disables the slide state, not the brake
			// boost: without a threshold there is nothing to compare against.
			if (m_brake_boost && m_pPhysicsShell->get_ElementByStoreOrder(0) && mb_traction && b_breaks && !b_burnout && (m_slip_sliding_threshold <= 0.f || m_current_slip_sliding < m_slip_sliding_threshold))
			{
				Fvector linear_velocity = GetLvelAxes(0);
				linear_velocity.z -= brake;
				SetLvelAxes(0, linear_velocity);
			}
		}
	}
}

void CCar::ReleaseInput(bool ReleaseHandbrake)
{
	if (!IsMyCar() && !g_dedicated_server) return;
	// Cancel both pedals together. Releasing forward with the brake pedal
	// still held would select reverse during a seat change.
	if (b_breaks)
	{
		StopBreaking();
	}
	Unclutch();
	NeutralDrive();
	ResetKeys();
	b_burnout = false;
	b_nitro_engage = false;
	SteerIdle();
	// Losing control of the vehicle must cancel even a slow steering return.
	TrackSteering = 0.f;
	m_car_sound->Horn(false);
	if (ReleaseHandbrake)
		ReleaseBreaks();
	UpdateSteerAnimation();
}

void CCar::SelectTurret(int Index)
{
	if (Index < 0 || Index >= int(m_car_weapons.size()))
		return;

	bool WasOnTurret = false;
	for (CCarTurret* CWPB : m_car_weapons)
	{
		if (CWPB->IsActive())
			WasOnTurret = true;
	}

	for (CCarTurret* CWPB : m_car_weapons)
	{
		if (CWPB != m_car_weapons[Index] && CWPB->IsActive())
			CWPB->Action(CCarTurret::eWpnActivate, 0);
	}

	CCarTurret* Selected = m_car_weapons[Index];
	Selected->Action(CCarTurret::eWpnActivate, !Selected->IsActive());

	if (!Selected->CombinedInput())
		ReleaseInput(false);

	bool IsOnTurret = false;
	for (CCarTurret* CWPB : m_car_weapons)
	{
		if (CWPB->IsActive())
			IsOnTurret = true;
	}

	// Remember the last turret the actor actually used. It is the first choice
	// when a weapon hotkey asks for the turret again.
	if (IsOnTurret)
	{
		LastTurretIndex = u16(Index);
	}

	// Entering or leaving a turret changes whether personal weapons are
	// allowed, so re-apply the slot block right away instead of waiting for
	// the next update.
	ApplyWeaponPolicy();

	// Mirror leaving the car: going from the driver seat to a turret puts the
	// car on the handbrake unless sprint is held. Returning to the driver seat
	// releases it; switching between turrets keeps the current brake state.
	if (!WasOnTurret && IsOnTurret)
	{
		if (IsSprintHeld())
			ReleaseBreaks();
		else
			PressBreaks();
	}
	else if (WasOnTurret && !IsOnTurret)
	{
		ReleaseBreaks();
	}
}

bool CCar::bfAssignMovement(CScriptEntityAction *tpEntityAction)
{
	if (tpEntityAction->m_tMovementAction.m_bCompleted)
		return(false);

	u32		l_tInput = tpEntityAction->m_tMovementAction.m_tInputKeys;

	vfProcessInputKey(kFWD		,	!!(l_tInput & CScriptMovementAction::eInputKeyForward		));
	vfProcessInputKey(kBACK		,	!!(l_tInput & CScriptMovementAction::eInputKeyBack		));
	vfProcessInputKey(kL_STRAFE	,	!!(l_tInput & CScriptMovementAction::eInputKeyLeft		));
	vfProcessInputKey(kR_STRAFE	,	!!(l_tInput & CScriptMovementAction::eInputKeyRight		));
	vfProcessInputKey(kACCEL	,	!!(l_tInput & CScriptMovementAction::eInputKeyShiftUp		));
	vfProcessInputKey(kCROUCH	,	!!(l_tInput & CScriptMovementAction::eInputKeyShiftDown	));
	vfProcessInputKey(kJUMP		,	!!(l_tInput & CScriptMovementAction::eInputKeyBreaks		));
	if (!!(l_tInput & CScriptMovementAction::eInputKeyEngineOn))	StartEngine();
	if (!!(l_tInput & CScriptMovementAction::eInputKeyEngineOff)) StopEngine();

	//if (_abs(tpEntityAction->m_tMovementAction.m_fSpeed) > EPS_L)
		//m_current_rpm = _abs(tpEntityAction->m_tMovementAction.m_fSpeed*m_current_gear_ratio);

	return	(true);
}

bool CCar::bfAssignObject(CScriptEntityAction *tpEntityAction)
{
	CScriptObjectAction	&l_tObjectAction = tpEntityAction->m_tObjectAction;
	if (l_tObjectAction.m_bCompleted || !xr_strlen(l_tObjectAction.m_caBoneName))
		return((l_tObjectAction.m_bCompleted = true) == false);

	s16	l_sBoneID = smart_cast<IKinematics*>(Visual())->LL_BoneID(l_tObjectAction.m_caBoneName);
	if (is_Door(l_sBoneID)) {
		switch(l_tObjectAction.m_tGoalType) {
			case MonsterSpace::eObjectActionActivate : {
				if (!DoorOpen(l_sBoneID))
					return((l_tObjectAction.m_bCompleted = true) == false);
				break;
			}
			case MonsterSpace::eObjectActionDeactivate : {
				if (!DoorClose(l_sBoneID))
					return((l_tObjectAction.m_bCompleted = true) == false);
				break;
			}
			case MonsterSpace::eObjectActionUse : {
				if (!DoorSwitch(l_sBoneID))
					return((l_tObjectAction.m_bCompleted = true) == false);
				break;
			}
			default : 
				return	((l_tObjectAction.m_bCompleted = true) == false);
		}
		return		(false);
	}
	SCarLight* light=NULL;
	if (m_lights.findLight(l_sBoneID,light)) {
		switch(l_tObjectAction.m_tGoalType) {
			case MonsterSpace::eObjectActionActivate : {
				light->TurnOn();
				return		((l_tObjectAction.m_bCompleted = true) == false);
			}
			case MonsterSpace::eObjectActionDeactivate : {
				light->TurnOff();
				return		((l_tObjectAction.m_bCompleted = true) == false);
			}
			case MonsterSpace::eObjectActionUse : {
				light->Switch();
				return		((l_tObjectAction.m_bCompleted = true) == false);
			}
			default : 
				return	((l_tObjectAction.m_bCompleted = true) == false);
		}
	
	}
	
	return			(false);
}

void CCar::vfProcessInputKey	(int iCommand, bool bPressed)
{
	if (bPressed)
		OnKeyboardPress			(iCommand);
	else
		OnKeyboardRelease		(iCommand);
}

void CCar::Action(u16 id, u32 flags)
{
	if(m_car_weapons.size())m_car_weapons[0]->Action(id,flags);
}
void CCar::SetParam(int id, Fvector2 val)
{
	if(m_car_weapons.size())m_car_weapons[0]->SetParam(id,val);
}
void CCar::SetParam			(int id, Fvector val)
{
	if(m_car_weapons.size())m_car_weapons[0]->SetParam(id,val);
}
bool CCar::WpnCanHit()
{
	if(m_car_weapons.size()) return m_car_weapons[0]->AllowFire();
	return false;
}

float CCar::FireDirDiff()
{
	if(m_car_weapons.size()) return m_car_weapons[0]->FireDirDiff();
	return 0.0f;
}
#include "script_game_object.h"
#include "Vehicles/Car/car_memory.h"
#include "visual_memory_manager.h"

bool CCar::isObjectVisible			(CScriptGameObject* O_)
{
	if(m_memory)
	{
		return m_memory->visual().visible_now(&O_->object());
	}else
	{

		if(!O_)
		{
			Msg("Attempt to call CCar::isObjectVisible method wihth passed NULL parameter");
			return false;
		}
		CObject* O = &O_->object();
		Fvector dir_to_object;
		Fvector to_point;
		O->Center(to_point);
		
		Fvector				from_point;
		Center				(from_point);

		if(HasWeapon())
			from_point.y		= XFORM().c.y + m_car_weapons[0]->_height();

		dir_to_object.sub(to_point,from_point).normalize_safe();
		float ray_length = from_point.distance_to(to_point);


#ifdef IXRAY_TRACE
		if (g_TraceRecorder.HasChannel(Trace::ChannelCpu))
		{
			Level().CarTrace.OtherRays.fetch_add(1, std::memory_order_relaxed);
		}
#endif
		BOOL res = Level().ObjectSpace.RayTest(from_point, dir_to_object, ray_length, collide::rqtStatic, NULL, NULL);
		return (0==res);
	}
}

bool CCar::HasWeapon()
{
	return !!m_car_weapons.size();
}

bool CCar::HasWeaponActive()
{
	bool wp_active = false;
	auto CWPB = m_car_weapons.begin();
	for(;CWPB!=m_car_weapons.end();++CWPB)
		if((*CWPB)->IsActive() && (*CWPB)->GetGunsSize())
			wp_active = true;

	return wp_active;
}

CCarTurret *CCar::GetWeaponActive()
{
	auto CWPB = m_car_weapons.begin();
	for(;CWPB!=m_car_weapons.end();++CWPB)
		if((*CWPB)->IsActive() && (*CWPB)->GetGunsSize())
			return (*CWPB);

	return NULL;
}

float CCar::HasWeaponActiveDisp()
{
	float disp = 0.0f;
	auto CWPB = m_car_weapons.begin();
	for(;CWPB!=m_car_weapons.end();++CWPB)
		if((*CWPB)->IsActive())
			disp = (*CWPB)->GetDispersion();

	return disp;
}

Fvector CCar::CurrentVel()
{
	Fvector lin_vel;
	m_pPhysicsShell->get_LinearVel(lin_vel);

	return lin_vel;
}
void CCar::OnGamepadAxisMove(int id, Fvector2 value)
{
	if (!IsMyCar() || (id == 0 && OwnerActor() && OwnerActor()->HasVehicleHudAnimation()))
	{
		return;
	}

	if (id == 0)
	{
		UpdateDriverControlRestrictions();
		if (DriverControlsRestricted())
		{
			return;
		}
		// A stick can change sign without a sampled zero in between.
		if (!fis_zero(value.x))
		{
			SetSteeringInput(value.x < 0.f, value.x > 0.f);
		}
		else if (pInput->GetControllerMode())
		{
			SetSteeringInput(false, false);
		}
	}
	else if (id == 1)
	{
		CCameraBase* C = active_camera;
		float scale = (C->f_fov / g_fov) * psGamepadSens * Device.fTimeDelta * psMouseSensScale;
		if (C->tag == EctFiveCam)
		{
			PanFifthCamera(value.x * scale * 8.f, value.y * scale * (psGamepadInvert ? -6.f : 6.f));
			return;
		}
		if (value.x)
		{
			float d = value.x * scale * 8;
			C->Move((d < 0) ? kLEFT : kRIGHT, std::abs(d));
		}

		if (value.y)
		{
			float d = (psGamepadInvert ? -1 : 1) * value.y * scale * 3.f / 4.f;
			d *= 8;
			C->Move((d > 0) ? kUP : kDOWN, std::abs(d));
		}
	}
	else if (id == 2 && IsDriverSeat())
	{
		if (!fis_zero(value.x))
			PressBack();
		else if (pInput->GetControllerMode())
			ReleaseBack();

		if (!fis_zero(value.y))
			PressForward();
		else if (pInput->GetControllerMode())
			ReleaseForward();
	}
}

void CCar::OnGyroscopeMove(Fvector3 value)
{
	if (!IsMyCar())
	{
		return;
	}

	CCameraBase* C = active_camera;
	float scale = (C->f_fov / g_fov) * Device.fTimeDelta * psMouseSensScale;
	if (C->tag == EctFiveCam)
	{
		PanFifthCamera(value.y * scale * (psGyroscopeInvertY ? 1.f : -1.f), value.x * scale * (psGyroscopeInvertX ? 1.f : -1.f));
		return;
	}
	if (value.x)
	{
		float d = (psGyroscopeInvertX ? -1 : 1) * value.x * scale;
		C->Move((d < 0) ? kUP : kDOWN, std::abs(d));
	}

	if (value.y)
	{
		float d = (psGyroscopeInvertY ? -1 : 1) * value.y * scale;
		C->Move((d > 0) ? kLEFT : kRIGHT, std::abs(d));
	}
}

void CCar::OnGamepadKeyPress(int id)
{
	if (!IsMyCar() && !g_dedicated_server)
		return;
	UpdateDriverControlRestrictions();
	const int InputAction = CarInputAction(id);
	CActor* Driver = OwnerActor();
	if (DriverActionBlocked(InputAction) ||
		(Driver && Driver->HasVehicleHudAnimation() && !(IsDriverSeat() && IsPedalAction(InputAction))) ||
		HandleCarDevicePress(Driver, id, InputAction))
	{
		return;
	}

	switch (InputAction)
	{
	case kENGINE:			SwitchEngine();		break;
	case kBRAKE:			PressBreaks();		break;
	case kTRANSMISSION_UP:
		b_auto_transmission_stop = true;
		TransmissionUp();
		break;
	case kTRANSMISSION_DOWN:
		b_auto_transmission_stop = true;
		TransmissionDown();
		break;
	case kBOOST:			b_nitro_engage = true;	break;
	case kSIGNAL:			m_car_sound->Horn(true);	break;
	case kCAM_2:
		if (active_camera->tag != EctSecondCam)
			OnCameraChange(EctSecondCam);
		else
			OnCameraChange(EctFirstCam);
		break;
	case kWPN_ZOOM:
		if (!PersonalWeaponPoseWanted())
		{
			m_camera_aim_held = true;
		}
		break;
	case kTORCH:	ToggleLights();	break;
	case kUSE:		break;
	};

	if (OnClient() && Owner())
	{
		NET_Packet P;
		CGameObject::u_EventGen(P, GE_GAME_EVENT, Owner()->ID());
		P.w_u16(GAME_EVENT_MP_CAR_INPUT);
		P << ID();
		P.w_u8(get_binded_action(id));
		P.w_u8(true);
		CGameObject::u_EventSend(P);
	}
}

void CCar::OnGamepadKeyRelease(int id)
{
	if (!IsMyCar() && !g_dedicated_server)
		return;

	switch (CarInputAction(id))
	{
	case kTRANSMISSION_UP:
	case kTRANSMISSION_DOWN:	b_auto_transmission_stop = false; break;
	case kWPN_ZOOM:	m_camera_aim_held = false; break;
	case kBOOST:	b_nitro_engage = false;	break;
	case kSIGNAL:	m_car_sound->Horn(false);	break;
	case kBRAKE:	ReleaseBreaks();	break;
	};

	if (OnClient() && Owner())
	{
		NET_Packet P;
		CGameObject::u_EventGen(P, GE_GAME_EVENT, Owner()->ID());
		P.w_u16(GAME_EVENT_MP_CAR_INPUT);
		P << ID();
		P.w_u8(id);
		P.w_u8(false);
		CGameObject::u_EventSend(P);
	}
}
