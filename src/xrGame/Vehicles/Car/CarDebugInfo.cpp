#include "StdAfx.h"
#include "Vehicles/Car/Car.h"
#include "Vehicles/Car/CarWeapon.h"
#include "../xrUI/ui_base.h"
#include "../xrEngine/GameFont.h"
#include "../xrEngine/GameMtlLib.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrPhysics/ODE/PHElement.h"

namespace
{
	// Relative tolerance around the current gear's maximum wheel speed.
	constexpr float CarWheelMaxSpeedTolerance = 0.01f;
}

void CCar::DrawCarInfo()
{
	if (!m_pPhysicsShell || !OwnerActor())
		return;

	CGameFont* Font = UI().Font().pFontStat;
	if (!Font)
		return;

	Fvector AngularVelocity;
	m_pPhysicsShell->get_AngularVel(AngularVelocity);

	string64 SpeedLine;
	xr_sprintf(SpeedLine, "speed, %f km/hour", GetSpeedKmH());

	const float StatsFontHeight = Font->GetHeight();
	const xr_scope_exit RestoreFontHeight([Font, StatsFontHeight] { Font->SetHeight(StatsFontHeight); });
	Font->SetHeight(StatsFontHeight / 1.5f);

	Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	Font->OutSet(Device.TargetHeight / 2, 30);
	Font->SetAligment(CGameFont::alLeft);
	const u16 CarDamageLevel = DamageLevel();
	if (CarDamageLevel >= 2)
		Font->SetColor(color_rgba(255, 0, 0, 255));
	else if (CarDamageLevel == 1)
		Font->SetColor(color_rgba(255, 255, 0, 255));
	Font->OutNext("Health:            [%3.2f]", GetfHealth());
	Font->SetColor(Battery.CanStart() ? color_rgba(255, 255, 255, 255) : color_rgba(255, 0, 0, 255));
	Font->OutNext("Battery:           [%.2f%%]", Battery.GetCharge() * 100.f);
	Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	Font->OutNext("Mass:              [%3.2f]", m_pPhysicsShell->getMass());
	Font->OutNext("Interior volume:   [%3.2f]", m_interior_volume);
	Font->OutNext("Active car volume: [%3.2f]", psSoundCarFactor);
	Font->OutNext("Open cabin door:   [%s]", HasOpenNormalDoor() ? "yes" : "no");
	Font->OutNext("Body surface:      [%s]", m_body_surface_material ? m_body_surface_material->m_Name.c_str() : "none");
	Font->OutNext("Body friction:     [%3.2f]", m_body_surface_friction);
	Font->OutNext("Body flotation:    [%3.2f]", m_body_surface_flotation);
	Font->OutNext("Vel magnitude:     [%3.2f]", GetVelocityM());
	Font->OutNext("Vel:               [%3.2f]", GetVelocity().dotproduct(XFORM().k));
	Font->OutNext("Accel magnitude:   [%3.2f]", m_acceleration);
	Font->OutNext("Ang speed:         [%3.2f]", GetAVelocity().dotproduct(XFORM().j));
	Font->OutNext("Ang magnitude:     [%3.2f]", AngularVelocity.magnitude());
	Font->OutNext(SpeedLine);
	if (IsTransmissionSwitching())
		Font->SetColor(color_rgba(255, 0, 0, 255));
	Font->OutNext("Transmission num:  [%d]", int(m_current_transmission_num));
	Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	Font->OutNext("Gear ratio:        [%3.2f]", m_current_gear_ratio);
	Font->OutNext("Power:             [%3.2f]", m_current_engine_power / (0.8f * 1000.f));
	Font->OutNext("Rpm:               [%3.2f]", m_current_rpm / (1.f / 60.f * 2.f * M_PI));
	Font->OutNext("Min[%f] Current[%f] Max[%f]", m_min_rpm, m_current_rpm, m_max_rpm);
	Font->OutNext("Wheel torque:      [%3.2f]", RefWheelCurTorque());
	Font->OutNext("Wheels drive rate: [%3.2f]", DriveWheelsMeanAngleRate());
	Font->OutNext("Engine torque:     [%3.2f]", EngineCurTorque());
	Font->OutNext("Fuel:              [%3.2f]", m_fuel);
	Font->OutNext("Fuel consumption:  [%3.4f]", m_fuel_consumption_current);
	Font->OutNext("Fuel consumption/hour: [%3.2f]", 3600.f * m_fuel_consumption_current);
	Font->OutNext("Fuel consumption/100km:[%3.2f]", 100.f * 3600.f * m_fuel_consumption_current / (GetSpeedKmH() + EPS));
	Font->OutNext("curr_slip_sliding:          %f", m_current_slip_sliding);
	Font->OutNext("handbrake_rpm_clutch_factor:%f", m_current_rpm_brp_n);
	const float SteerDisplayDt = Device.fTimeDelta > EPS ? Device.fTimeDelta : 1.f;
	const float RawSteerBoost = (m_steer_boost_frame == Device.dwFrame) ? m_steer_boost : 0.f;
	const bool SteerBoostsEnabled = !HasBrokenWheel();
	const bool SteerBoostAboveThreshold = GetSpeedKmH() > m_steer_speed_boost_threshold;
	const float SteerBoostDisplay = (SteerBoostAboveThreshold && m_steer_speed_boost && !b_burnout && SteerBoostsEnabled)
		? RawSteerBoost * m_steer_speed_boost / SteerDisplayDt
		: 0.f;
	const float SpinBoostDisplay = (!SteerBoostAboveThreshold && m_steer_spin_boost && b_burnout && SteerBoostsEnabled)
		? RawSteerBoost * m_steer_spin_boost / SteerDisplayDt
		: 0.f;

	Font->OutNext("steer_boost:                %f", SteerBoostDisplay);
	Font->OutNext("spin_boost:                 %f", SpinBoostDisplay);
	if (TrackTurnAssist && TrackDrive)
	{
		Font->OutNext("tracks L/R (m/s): %.2f / %.2f", TracksSynchronized ? TrackSpeeds[0] : 0.f, TracksSynchronized ? TrackSpeeds[1] : 0.f);
		Font->OutNext("yaw actual/target (rad/s): %.2f / %.2f", GetAVelocity().dotproduct(XFORM().j), TrackTargetYaw);
		Font->OutNext("track assist (Nm): %.1f", TrackAssistTorque);
	}
	LPCSTR TransmissionStageName = "Drive";
	switch (m_transmission_stage)
	{
		case ETransmissionStage::Drive:			break;
		case ETransmissionStage::SwitchUp:		TransmissionStageName = "SwitchUp";		break;
		case ETransmissionStage::SwitchDown:	TransmissionStageName = "SwitchDown";	break;
	}
	Font->OutNext("trans stage:                %s", TransmissionStageName);
	Font->OutNext("downforce:                  %f", m_current_downforce);
	if (mb_traction)
	{
		Font->SetColor(color_rgba(255, 0, 0, 255));
		Font->OutNext("Surface traction");
		Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	}

	LPCSTR StateName = "None";
	switch (e_state_drive)
	{
		case drive:		StateName = "Drive";	break;
		case neutral:	StateName = "Neutral";			break;
	}

	Font->SetColor(color_rgba(255, 255, 0, 255));
	Font->OutNext("ENGINE STATE: %s", StateName);
	Font->OutNext("STEER STATE: %s  L=%d R=%d  %s", SteerStateName(), int(lsp), int(rsp),
		m_pPhysicsShell->isEnabled() ? "Awake" : "Sleeping");
	if (b_engine_on)
	{
		Font->SetColor(color_rgba(0, 255, 0, 255));
		Font->OutNext("ENGINE ON");
	}
	if (b_starting)
	{
		Font->SetColor(color_rgba(255, 0, 0, 255));
		Font->OutNext("STARTER");
		Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	}

	Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	Font->OutNext("engine_drive:        %f", m_engine_drive);
	Font->OutNext("engine_state_scale:  %f / %f", m_engine_state_scale, m_engine_state_scale_last);
	Font->OutNext("fwp=%d bkp=%d brp=%d b_breaks=%d", int(fwp), int(bkp), int(brp), int(b_breaks));

	Font->SetColor(color_rgba(0, 255, 255, 255));
	const auto DumpPlayingSound = [Font](LPCSTR Name, ref_sound& Sound)
	{
		if (!Sound._p || !Sound.is_playing())
			return;

		const CSound_params Params = Sound._p->get_params();
		Font->OutNext("%s: volume [%3.2f] freq [%3.2f]", Name, Params.volume, Params.freq);
	};

	if (m_car_sound)
	{
		DumpPlayingSound("snd_engine", m_car_sound->snd_engine);
		DumpPlayingSound("snd_engine_start", m_car_sound->snd_engine_start);
		DumpPlayingSound("snd_engine_stop", m_car_sound->snd_engine_stop);
		DumpPlayingSound("snd_gas", m_car_sound->snd_gas);
		DumpPlayingSound("snd_brake_release", m_car_sound->snd_brake_release);
		DumpPlayingSound("snd_valve", m_car_sound->snd_valve);
		DumpPlayingSound("snd_turbo", m_car_sound->snd_turbo);
		DumpPlayingSound("snd_limiter", m_car_sound->snd_limiter);
		DumpPlayingSound("snd_idle", m_car_sound->snd_idle);
		DumpPlayingSound("snd_engine_decel", m_car_sound->snd_engine_decel);
		DumpPlayingSound("snd_engine_heavy", m_car_sound->snd_engine_heavy);
		DumpPlayingSound("snd_blower", m_car_sound->snd_blower);
		DumpPlayingSound("snd_nitro", m_car_sound->snd_nitro);
		DumpPlayingSound("snd_nitro_start", m_car_sound->snd_nitro_start);
		DumpPlayingSound("snd_nitro_stop", m_car_sound->snd_nitro_stop);
		DumpPlayingSound("snd_whine", m_car_sound->snd_whine);
		DumpPlayingSound("snd_whine_reverse", m_car_sound->snd_whine_reverse);
		DumpPlayingSound("snd_horn", m_car_sound->snd_horn);
		DumpPlayingSound("snd_pop", m_car_sound->snd_pop);
		DumpPlayingSound("snd_fire", m_car_sound->snd_fire);

		for (u32 Index = 0; Index < (u32)m_car_sound->snd_transmission.size(); ++Index)
		{
			string64 Name;
			xr_sprintf(Name, "snd_transmission[%u]", Index);
			DumpPlayingSound(Name, m_car_sound->snd_transmission[Index]);
		}

		for (u32 Index = 0; Index < (u32)m_car_sound->snd_suspension.size(); ++Index)
		{
			string64 Name;
			xr_sprintf(Name, "snd_suspension[%u]", Index);
			DumpPlayingSound(Name, m_car_sound->snd_suspension[Index]);
		}

		for (u32 Index = 0; Index < (u32)m_car_sound->snd_lights.size(); ++Index)
		{
			string64 Name;
			xr_sprintf(Name, "snd_lights[%u]", Index);
			DumpPlayingSound(Name, m_car_sound->snd_lights[Index]);
		}
	}

	for (auto& DoorPair : m_doors)
	{
		DumpPlayingSound("snd_door_close", DoorPair.second.snd_door_close);
		DumpPlayingSound("snd_door_open", DoorPair.second.snd_door_open);
	}

	if (IKinematics* SoundWheelKinematics = PKinematics(Visual()))
	{
		for (auto& WheelEntry : m_wheels_map)
		{
			SWheel& SoundWheel = WheelEntry.second;
			LPCSTR BoneName = SoundWheelKinematics->LL_BoneName_dbg(SoundWheel.bone_id);
			if (!BoneName)
				BoneName = "wheel";
			string64 SoundName;
			xr_sprintf(SoundName, "%s.tire_drive", BoneName);
			DumpPlayingSound(SoundName, SoundWheel.tire_drive);
			xr_sprintf(SoundName, "%s.tire_drive_damaged", BoneName);
			DumpPlayingSound(SoundName, SoundWheel.tire_drive_damaged);
		}
	}
	DumpPlayingSound("snd_tire_pop", m_tire_sound_pop);

	IKinematics* WheelKinematics = PKinematics(Visual());
	if (WheelKinematics)
	{
		u32 ActiveWheelIndex = 0;
		for (auto& WheelEntry : m_wheels_map)
		{
			SWheel& Wheel = WheelEntry.second;
			if (!Wheel.joint || !Wheel.joint->bActive)
				continue;

			if (ActiveWheelIndex % 2 == 0)
				Font->OutSet(Device.TargetHeight * (1.f + 0.25f * float(ActiveWheelIndex / 2)), 30.f);
			++ActiveWheelIndex;

			Font->SetColor(color_rgba(255, 0, 255, 255));
			Font->OutNext("[%s]", WheelKinematics->LL_BoneName_dbg(Wheel.bone_id));

			LPCSTR WheelStateName = "None";
			switch (Wheel.wheel_state)
			{
				case wheel_idle:	WheelStateName = "Idle";	break;
				case wheel_limit:	WheelStateName = "Limit";	break;
				case wheel_left:	WheelStateName = "Left";	break;
				case wheel_right:	WheelStateName = "Right";	break;
				case wheel_drive:	WheelStateName = "Drive";	break;
				case wheel_brake:	WheelStateName = "Brake";	break;
			}
			Font->SetColor(color_rgba(255, 255, 0, 255));
			const char* SteerMode = "";
			for (const SWheelSteer& Steering : m_steering_wheels)
			{
				if (Steering.pwheel != &Wheel)
				{
					continue;
				}

				if (Steering.Center == SWheelSteer::CenterState::Held)
				{
					SteerMode = " / Center held";
				}
				else if (Steering.HeldSteer != wheel_idle)
				{
					SteerMode = " / Full lock";
				}
				else
				{
					SteerMode = e_state_steer == idle ? " / Returning" : " / Steering";
				}
				break;
			}
			Font->OutNext("WHEEL STATE: %s%s", WheelStateName, SteerMode);

			const u16 WheelDamageLevel = Wheel.GetDamageLevel();
			if (WheelDamageLevel >= 2)
				Font->SetColor(color_rgba(255, 0, 0, 255));
			else if (WheelDamageLevel == 1)
				Font->SetColor(color_rgba(255, 255, 0, 255));
			else
				Font->SetColor(color_rgba(0, 255, 0, 255));
			if (Wheel.GetMaxHealth() > 0.f)
				Font->OutNext("health:                   %3.2f / %3.2f", Wheel.GetHealth(), Wheel.GetMaxHealth());
			else
				Font->OutNext("health:                   %3.2f / %3.2f (indestructible)", Wheel.GetHealth(), Wheel.GetMaxHealth());
			Font->SetColor(color_rgba(0, 255, 0, 255));

			auto BoneIt = bone_map.find(Wheel.bone_id);
			if (BoneIt != bone_map.end() && BoneIt->second.element)
			{
				CPhysicsElement* Element = BoneIt->second.element;
				Font->OutNext("wheel_gravity:            %s", Element->get_ApplyByGravity() ? "on" : "off");
				Fvector LinearVelocity;
				Element->get_LinearVel(LinearVelocity);
				Font->OutNext("global_linear_velocity:   %f", LinearVelocity.magnitude());
				Fvector AngularVelocityWheel;
				Element->get_AngularVel(AngularVelocityWheel);
				Font->OutNext("global_angular_velocity:  %f", AngularVelocityWheel.magnitude());
			}

			CPhysicsJoint* Joint = Wheel.joint;
			if (!Joint->HasNativeJoint())
			{
				continue;
			}
			Font->OutNext("torque_by_engine:         %f", Wheel.EngineTorque);
			Font->OutNext("applied_torque_limit:     %f", Joint->GetNativeParam(CPhysicsJoint::EParam::MaxForce, 1));
			Font->OutNext("diff_power:               %f", Wheel.wheel_diff_power);
			Font->OutNext("diff_slip:                %f", Wheel.collision_params.diff_slip);
			Font->OutNext("velocity_by_engine_max:   %f", Joint->GetNativeParam(CPhysicsJoint::EParam::Velocity, 1));
			const float WheelSpeed = Joint->GetAxisAngleRate(1);
			const float WheelGearFactor = Wheel.RadiusRatio(m_ref_radius);
			const float GearMaxWheelSpeed = fabsf(RefWheelMaxSpeed() / WheelGearFactor * Wheel.wheel_vel_factor);
			if (GearMaxWheelSpeed > EPS)
			{
				const float Tolerance = GearMaxWheelSpeed * CarWheelMaxSpeedTolerance;
				if (fabsf(WheelSpeed) > GearMaxWheelSpeed + Tolerance)
					Font->SetColor(color_rgba(255, 0, 0, 255));
				else if (fabsf(WheelSpeed) >= GearMaxWheelSpeed - Tolerance)
					Font->SetColor(color_rgba(255, 165, 0, 255));
			}
			Font->OutNext("velocity_current:         %f", WheelSpeed);
			Font->SetColor(color_rgba(0, 255, 0, 255));
			if (Wheel.max_control_velocity > 0.f)
				Font->OutNext("velocity_maximum:         %f", Wheel.max_control_velocity);

			Font->OutNext("steering_angle:           %f", Joint->GetAxisAngle(0));
			Font->OutNext("steering_velocity:        %f", Joint->GetAxisAngleRate(0));
			Font->OutNext("steering_velocity_max:    %f", Joint->GetNativeParam(CPhysicsJoint::EParam::Velocity, 0));
			Font->OutNext("steering_torque:          %f", Joint->GetNativeParam(CPhysicsJoint::EParam::MaxForce, 0));
			Fvector SteerAxis, SpinAxis;
			Joint->GetAxisDirDynamic(0, SteerAxis);
			Joint->GetAxisDirDynamic(1, SpinAxis);
			float Travel;
			if (Wheel.joint->GetSuspensionTravel(Travel))
			{
				Font->OutNext("suspension_travel:        %+.3f m (free %.3f m, bump %.3f m)", Wheel.GetDroopAxisSign() * Travel, Wheel.SuspensionFreeDroop, Wheel.SuspensionBumpLimit);
			}
			Font->OutNext("steering_axis_dot:        %f",
				SteerAxis.dotproduct(SpinAxis));
			Font->OutNext("steering_axis_play:       %f", Wheel.GetAxisPlay());
			Font->OutNext("steering_limit_lo:        %f", Joint->GetNativeParam(CPhysicsJoint::EParam::LoStop, 0));
			Font->OutNext("steering_limit_hi:        %f", Joint->GetNativeParam(CPhysicsJoint::EParam::HiStop, 0));
			Font->OutNext("breaking_torque:          %f", Wheel.BrakeTorque);

			if (m_break_abs)
			{
				if (Wheel.collision_params.breaking_abs && b_breaks)
					Font->SetColor(color_rgba(255, 0, 0, 255));
				else
					Font->SetColor(color_rgba(0, 255, 0, 255));
				Font->OutNext("ABS");
				Font->SetColor(color_rgba(0, 255, 0, 255));
			}

			if (!Wheel.collision_params.traction)
				Font->SetColor(color_rgba(255, 0, 0, 255));
			Font->OutNext("traction");
			Font->SetColor(color_rgba(0, 255, 0, 255));

			if (Wheel.collision_params.buxe)
				Font->SetColor(color_rgba(255, 0, 0, 255));
			if (Wheel.collision_params.breaking)
				Font->SetColor(color_rgba(255, 255, 0, 255));
			if (Wheel.collision_params.slide)
				Font->SetColor(color_rgba(0, 0, 255, 255));

			LPCSTR SurfaceMaterialName = Wheel.collision_params.surface_material ? Wheel.collision_params.surface_material->m_Name.c_str() : "none";
			Font->OutNext("surface_material:         %s", SurfaceMaterialName);
			Font->OutNext("surface_friction:         %f", Wheel.collision_params.surface_friction);
			Font->OutNext("surface_flotation:        %f", Wheel.collision_params.surface_flotation);
			Font->OutNext("mu_factor:                %f", Wheel.collision_params.mu_factor);
			Font->OutNext("wheel_in_water:           [%s]", Wheel.InWater ? "yes" : "no");
			Font->OutNext("friction_rain_factor:     %f", Wheel.collision_params.friction_rain_factor);
			Font->OutNext("friction_nitro_factor:    %f", Wheel.collision_params.friction_nitro_factor);
			Font->OutNext("friction_slip_factor:     %f", Wheel.collision_params.friction_slip_factor);
			Font->OutNext("friction2_slip_factor:    %f", Wheel.collision_params.friction2_slip_factor);
			Font->OutNext("current_friction_factor:  %f", Wheel.collision_params.current_friction_factor);
			Font->OutNext("current_friction2_factor: %f", Wheel.collision_params.current_friction2_factor);

			Font->SetColor(color_rgba(0, 255, 0, 255));
			float SpringFactor, DampingFactor;
			Wheel.joint->GetJointSDfactors(SpringFactor, DampingFactor);
			Font->OutNext("wheel_spring_factor:      %f", SpringFactor);
			Font->OutNext("wheel_damping_factor:     %f", DampingFactor);
		}
	}
}

void	CCar::OnHUDDraw				(CCustomHUD* /**hud/**/)
{
#ifdef DEBUG
	Fvector velocity;
	m_pPhysicsShell->get_LinearVel(velocity);
	UI().Font().pFontStat->SetColor		(0xffffffff);
	UI().Font().pFontStat->OutSet		(120,530);
	UI().Font().pFontStat->OutNext		("Position:      [%3.2f, %3.2f, %3.2f]",VPUSH(Position()));
	UI().Font().pFontStat->OutNext		("Velocity:      [%3.2f]",velocity.magnitude());

#endif
	RenderDriverLegs();
}
