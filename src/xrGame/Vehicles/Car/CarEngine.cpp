#include "StdAfx.h"
#include "Vehicles/Car/Car.h"
#include "Actor.h"
#include "../xrPhysics/IPHWorld.h"

extern bool rs_car_god;
extern bool rs_car_auto_transmission;

namespace
{
	constexpr u32 StarterWatchdogMargin = 250;
	constexpr u32 EngineStartStallGraceMs = 2000;
	// Keep a negative acceleration spike visible to the frame-rate camera
	// update instead of letting the next physics step overwrite it.
	constexpr float ForwardDecelerationHoldTime = 0.05f;
	// Ordinary driving/suspension noise must not enter the collision hold and
	// suppress the positive acceleration FOV effect.
	constexpr float ForwardDecelerationHoldThreshold = -100.f;
}

void CCar::LoadEngineDefinitions(CInifile* ini)
{
	if (ini->line_exist("car_definition", "engine_power"))
	{
		m_max_power = ini->r_float("car_definition", "engine_power");
		m_max_power *= (0.8f * 1000.f);
	}
	if (ini->line_exist("car_definition", "engine_power_reverse_factor"))
	{
		m_power_reverse_factor = ini->r_float("car_definition", "engine_power_reverse_factor");
	}

	if (ini->line_exist("car_definition", "max_engine_rpm"))
	{
		m_max_rpm = ini->r_float("car_definition", "max_engine_rpm");
		m_max_rpm *= (1.f / 60.f * 2.f * M_PI);
	}

	if (ini->line_exist("car_definition", "idling_engine_rpm"))
	{
		m_min_rpm = ini->r_float("car_definition", "idling_engine_rpm");
		m_min_rpm *= (1.f / 60.f * 2.f * M_PI);
	}

	m_start_probability = ini->read_if_exists<float>("car_definition", "start_probability", m_start_probability);
	clamp(m_start_probability, 0.f, 1.f);

	if (ini->line_exist("car_definition", "max_power_rpm"))
	{
		m_power_rpm = ini->r_float("car_definition", "max_power_rpm");
		m_power_rpm *= (1.f / 60.f * 2.f * M_PI);
	}

	if (ini->line_exist("car_definition", "max_torque_rpm"))
	{
		m_torque_rpm = ini->r_float("car_definition", "max_torque_rpm");
		m_torque_rpm *= (1.f / 60.f * 2.f * M_PI);
	}

	if (ini->line_exist("car_definition", "sound_rpm"))
	{
		m_sound_rpm = ini->r_float("car_definition", "sound_rpm");
		m_sound_rpm *= (1.f / 60.f * 2.f * M_PI);
	}

	m_power_increment_factor = ini->read_if_exists<float>("car_definition", "power_increment_factor", m_power_increment_factor);
	m_power_decrement_factor = ini->read_if_exists<float>("car_definition", "power_decrement_factor", m_power_decrement_factor);
	m_rpm_increment_factor = ini->read_if_exists<float>("car_definition", "rpm_increment_factor", m_rpm_increment_factor);
	m_rpm_decrement_factor = ini->read_if_exists<float>("car_definition", "rpm_decrement_factor", m_rpm_decrement_factor);
	m_rpm_start_factor = ini->read_if_exists<float>("car_definition", "rpm_start_factor", m_rpm_start_factor);
	if (!std::isfinite(m_rpm_start_factor))
		m_rpm_start_factor = 1.05f;
	clamp(m_rpm_start_factor, 1.f, 10.f);
	m_rpm_brp_increment_factor = ini->read_if_exists<float>("car_definition", "rpm_brp_increment_factor", m_rpm_brp_increment_factor);
	m_rpm_brp_decrement_factor = ini->read_if_exists<float>("car_definition", "rpm_brp_decrement_factor", m_rpm_brp_decrement_factor);

	m_power_neutral_factor = ini->read_if_exists<float>("car_definition", "power_neutral_factor", m_power_neutral_factor);
	clamp(m_power_neutral_factor, 0.0f, 1.0f);

	m_nitro = ini->read_if_exists<bool>("car_definition", "nitro", m_nitro);
	m_nitro_power_factor = ini->read_if_exists<float>("car_definition", "nitro_power_factor", m_nitro_power_factor);
	m_nitro_fuel_factor = ini->read_if_exists<float>("car_definition", "nitro_fuel_factor", m_nitro_fuel_factor);
	m_nitro_friction_factor = ini->read_if_exists<float>("car_definition", "nitro_friction_factor", m_nitro_friction_factor);
	m_nitro_wheelie_boost = ini->read_if_exists<float>("car_definition", "nitro_wheelie_boost", m_nitro_wheelie_boost);
	m_wheelie_boost = ini->read_if_exists<float>("car_definition", "wheelie_boost", m_wheelie_boost);
	m_nitro_wheelie_friction_brp_factor = ini->read_if_exists<float>("car_definition", "nitro_wheelie_friction_brp_factor", m_nitro_wheelie_friction_brp_factor);
	m_nitro_particle_scale = ini->read_if_exists<float>("car_definition", "nitro_particle_scale", m_nitro_particle_scale);
	b_nitro_particles_enabled = ini->read_if_exists<bool>("car_definition", "nitro_particles_enabled", b_nitro_particles_enabled);
}

void CCar::StartEngine()
{
	if (GetfHealth() <= 0.f)
	{
		b_engine_on = false;
		b_starting = false;
		return;
	}

	if (b_engine_on)
		return;

	if (b_starting)
	{
		// A retry is allowed only after the current starter sequence has
		// finished. Otherwise a stale b_starting left by a failed start would
		// block every further attempt.
		if (Device.dwTimeGlobal - m_dwStartTime <= m_car_sound->engine_start_delay + StarterWatchdogMargin)
			return;

		b_starting = false;
	}

	// Cranking spends power even when fuel or engine condition prevents ignition.
	if (!Battery.TryStart())
	{
		NotifyBatteryLow();
		return;
	}

	const bool HasFuel = m_fuel >= EPS;
	bool StartSuccessful = HasFuel;
	if (StartSuccessful && OwnerActor())
	{
		const float StartChance = EngineStartSuccessChance();
		StartSuccessful = StartChance > 0.f && Random.randF(0.f, 1.f) < StartChance;
	}

	PlayExhausts();
	m_car_sound->Start();

	b_engine_on = StartSuccessful;
	m_current_rpm = 0.f;
	m_current_engine_power = 0.f;
	m_current_rpm_brp_n = 1.f;
	Starter();
	SyncServerRuntimeState();
	SwitchEngineDoors();
}

void CCar::RestoreEngineAndLights(bool EngineOn, bool LightsOn)
{
	const bool EngineWasOn = b_engine_on;

	if (EngineOn && GetfHealth() > 0.f)
	{
		if (!b_engine_on)
		{
			m_current_rpm = m_min_rpm;
			m_current_engine_power = 0.f;
			m_current_rpm_brp_n = 1.f;
		}

		// The sound scales belong to the live engine state. A car restored
		// from a save must start from the idle scale instead of inheriting a
		// value from an earlier spawn of the same object or from a state that
		// arrived before the client chunk.
		m_engine_drive = 0.f;
		m_engine_state_scale = 0.f;
		m_engine_state_scale_last = 0.f;
		m_idle_state_scale = 0.f;
		m_idle_state_scale_last = 0.f;
		m_engine_rpm_scale = 0.f;
		m_engine_idle_volume_scale = 1.f;

		// UpdateExhausts retries stopped emitters while the engine is running,
		// including when particle playback was suspended during loading.
		b_engine_on = true;
		b_starting = false;
		if (!EngineWasOn)
			m_dwStartTime = Device.dwTimeGlobal;

		// Always (re)enter the drive sound state. SCarSound::Init() resets
		// eCarSound to sndOff when the car is spawned, so the reset can happen
		// after this restore depending on the spawn/serialization order.
		if (m_car_sound != nullptr)
			m_car_sound->Drive();
	}
	else if (b_engine_on || b_starting)
	{
		StopEngine();
	}

	if ((LightsOn && HasElectricalPower()) != m_lights.IsOn())
		m_lights.SwitchHeadLights();

	SyncServerRuntimeState();

	// A late client chunk can change the target. Never teleport a live leaf.
	if (EngineWasOn != b_engine_on && b_engine_on)
	{
		SwitchEngineDoors();
	}
}

float CCar::EngineStartSuccessChance() const
{
	float StartChance = m_start_probability;
	clamp(StartChance, 0.f, 1.f);

	if (m_levels_num == 0 || m_max_health <= EPS)
		return StartChance;

	const auto LevelChance = [this](u16 Level)
	{
		return DamageLevelToHealth(Level) / m_max_health;
	};

	if (m_damage_particles.IsPlaying2())
	{
		float Chance = LevelChance(2);
		clamp(Chance, 0.f, 1.f);
		return StartChance * Chance;
	}
	if (m_damage_particles.IsPlaying1())
	{
		float Chance = LevelChance(1);
		clamp(Chance, 0.f, 1.f);
		return StartChance * Chance;
	}

	return StartChance;
}

void CCar::StopEngine()
{
	if (!b_engine_on && !b_starting)
		return;

	b_starting = false;
	AscCall(ascSndStall);
	AscCall(ascExhoustStop);
	NeutralDrive();
	b_engine_on=false;
	UpdatePower();
	m_current_rpm=0.f;
	SyncServerRuntimeState();
	SwitchEngineDoors();
}

bool CCar::IsEngineStartupProtected() const
{
	return b_engine_on && Device.dwTimeGlobal - m_dwStartTime < EngineStartStallGraceMs;
}

void CCar::Stall()
{
	b_starting = false;
	AscCall(ascSndStall);
	AscCall(ascExhoustStop);
	NeutralDrive();
	b_engine_on=false;
	UpdatePower();
	m_current_rpm=0.f;
	SyncServerRuntimeState();
	SwitchEngineDoors();
}

void CCar::SwitchEngine()
{
	if(b_engine_on || b_starting) StopEngine();
	else			StartEngine();
}

void CCar::Clutch()
{
	b_clutch=true;
}

void CCar::Unclutch()
{
	b_clutch=false;
}

void CCar::Starter()
{
	b_starting=true;
	m_dwStartTime=Device.dwTimeGlobal;
}

void CCar::UpdatePower()
{
	const auto UpdateDiffLockOverpower = [this]()
	{
		m_diff_lock_overpower = 0.f;
		if (m_diff_lock_power <= 0.f)
			return;
		for (const auto& WheelDrive : m_driving_wheels)
		{
			m_diff_lock_overpower += WheelDrive.pwheel->wheel_diff_power;
		}
	};

	// Both pedals cancel the longitudinal input, not the ordinary neutral drag.
	if (IsPedalCoast() && (e_state_drive != neutral || b_clutch || b_breaks || b_burnout || fwpbkp))
	{
		CoastWithBothPedals();
	}

	if (Device.dwTimeGlobal - m_hit_engine_time < 1000)
	{
		for (auto& i : m_driving_wheels)
		{
			i.UpdatePower();
		}
		UpdateDiffLockOverpower();
		return;
	}

	if (b_starting && Device.dwTimeGlobal - m_dwStartTime > m_car_sound->engine_start_delay)
	{
		b_starting = false;
		if (b_engine_on)
		{
			m_fuel -= 1000.f * m_fuel_consumption;
			if (b_clutch && fwp != bkp)
			{
				Drive();
			}
		}
	}

	if (b_engine_on && Device.dwTimeGlobal - m_dwStartTime > m_car_sound->engine_start_delay)
	{
		const auto UpdateAutomaticTransmission = [this](bool AllowUpshift, bool AllowDownshift)
		{
			const CActor* Driver = OwnerActor();
			if (!Driver || !IsDriverSeat() || !rs_car_auto_transmission || b_auto_transmission_stop ||
				!mb_traction || m_gear_ratious.empty() || IsTransmissionSwitching() ||
				Driver->HasVehicleHudAnimation() || PersonalWeaponActive())
			{
				return;
			}

			const float SignedSpeed = GetVelocity().dotproduct(XFORM().k);
			if (AllowUpshift && SignedSpeed < -0.1f)
				return;

			if (AllowDownshift && m_current_rpm < m_gear_ratious[CurrentTransmission()][1])
				TransmissionDown();
			if (AllowUpshift && m_current_rpm > m_gear_ratious[CurrentTransmission()][2])
			{
				// The smallest driven wheel reaches the target RPM at the lowest road speed.
				float RadiusFactor = 1.f;
				for (const auto& WheelDrive : m_driving_wheels)
				{
					if (WheelDrive.pwheel->IsBroken())
					{
						RadiusFactor = std::min(RadiusFactor, WheelDrive.pwheel->broken_radius_factor);
					}
				}
				if (GetSpeedKmH() > m_gear_ratious[CurrentTransmission()][3] * RadiusFactor)
				{
					TransmissionUp();
				}
			}
		};

		if (brp)
		{
			if ((fwp || bkp) && e_state_drive != neutral)
			{
				m_current_rpm += (100.f * m_rpm_increment_factor *  m_rpm_brp_increment_factor) * fixed_step * FixedStepCompensation;
				m_current_rpm_brp_n += 0.2f * fixed_step * FixedStepCompensation;
			}
			else
			{
				m_current_rpm = ((1.f - (0.1f * m_rpm_decrement_factor * m_rpm_brp_decrement_factor) * fixed_step * FixedStepCompensation) * m_current_rpm + (0.1f * m_rpm_decrement_factor * m_rpm_brp_decrement_factor) * fixed_step * FixedStepCompensation * m_min_rpm);
				m_current_rpm_brp_n -= m_current_rpm_brp_decrease * 0.01f * (m_current_rpm_brp_n_max - 1.f) * fixed_step * FixedStepCompensation * m_current_rpm_brp_n_max;
			}
			clamp(m_current_rpm, m_min_rpm, m_max_rpm);
			clamp(m_current_rpm_brp_n, 1.f, m_current_rpm_brp_n_max);
			constexpr float HandbrakeDownshiftSpeedKmH = 2.f;
			if (!b_cvt_transmission && GetSpeedKmH() < HandbrakeDownshiftSpeedKmH)
				UpdateAutomaticTransmission(false, true);
		}
		else
		{
			const bool Pivot = IsTrackPivot();
			if (!b_awd && bkp && fwp && !IsPedalCoast() && !Pivot && GetSpeedKmH() < 5.f)
				m_current_rpm_brp_n += 0.2f * fixed_step * FixedStepCompensation;
			else
				m_current_rpm_brp_n -= m_current_rpm_brp_decrease * 0.01f * (m_current_rpm_brp_n_max - 1.f) * fixed_step * FixedStepCompensation * m_current_rpm_brp_n_max;
			clamp(m_current_rpm_brp_n, 1.f, m_current_rpm_brp_n_max);
			m_current_rpm = EngineDriveSpeed();
			if (!Pivot && !b_cvt_transmission)
				UpdateAutomaticTransmission(true, true);
			else if (!Pivot && !m_gear_ratious.empty())
			{
				float rpm = m_power_rpm;
				if (e_state_drive != drive)
					rpm = m_torque_rpm;

				const float WheelRate = fabsf(DriveWheelsMeanAngleRate());
				if (WheelRate > 0.f)
				{
					m_current_gear_ratio = rpm / WheelRate;
				}
				const size_t HighGearIndex = m_gear_ratious.size() > 2 ? 2 : m_gear_ratious.size() - 1;
				const size_t LowGearIndex = m_gear_ratious.size() > 1 ? 1 : 0;
				clamp(m_current_gear_ratio, m_gear_ratious[HighGearIndex][0], m_gear_ratious[LowGearIndex][0]);
				if (!CurrentTransmission())
					m_current_gear_ratio = -m_current_gear_ratio;
			}
			for (auto& WheelDrive : m_driving_wheels)
			{
				WheelDrive.UpdatePower();
			}
		}
		UpdateDiffLockOverpower();
		m_current_engine_power = EnginePower();
	}
	else
	{
		if (e_state_drive == neutral)
		{
			m_current_rpm = EngineDriveSpeed();
			m_current_engine_power = EnginePower();
			for (auto& i : m_driving_wheels)
			{
				i.UpdatePower();
			}
			UpdateDiffLockOverpower();
			
		}
	}
}

void CCar::InitParabola()
{

	m_a=expf((m_power_rpm - m_torque_rpm)/(2.f*m_power_rpm))*m_max_power/m_power_rpm;
	m_b=m_torque_rpm;
	m_c=_sqrt(2.f*m_power_rpm*(m_power_rpm - m_torque_rpm));
}

float CCar::Parabola(float rpm)
{
	float ex=(rpm-m_b)/m_c;
	float value=m_a*expf(-ex*ex)*rpm;
	if(value<0.f) return 0.f;
	if(e_state_drive == neutral)
		value *= m_power_neutral_factor;
	else
	{
		value *= m_current_rpm_brp_n;
		if (m_transmission_switch_delay > 0.f && m_current_rpm > 0.f && IsTransmissionSwitching() && !m_gear_switch_reverse)
		{
			value *= m_transmission_switch_power_factor;
		}
	}

	if (m_power_reverse_factor && m_current_transmission_num == 0)
		value *= m_power_reverse_factor;

	if (m_diff_lock_power > 0.f && !m_driving_wheels.empty() && m_diff_lock_overpower > float(m_driving_wheels.size()))
		value *= 1.f / (m_diff_lock_overpower / float(m_driving_wheels.size()));

	if (m_nitro_engage)
		value *= m_nitro_power_factor;

	if (GetfHealth() < 2.f / 3.f)
	{
		value *= 0.9f;
		if (GetfHealth() < 1.f / 3.f)
			value *= 0.85f;
	}
	return value;
}

#ifdef DEBUG_DRAW
float g_CarEnginePowerFactor = 1.f;
#endif

float CCar::EnginePower()
{
	float value = Parabola(m_current_rpm);
#ifdef DEBUG_DRAW
	value *= g_CarEnginePowerFactor;
#endif
	if (value > m_current_engine_power)
		return value * m_power_increment_factor * fixed_step * FixedStepCompensation + m_current_engine_power * (1.f - m_power_increment_factor * fixed_step * FixedStepCompensation);
	else
		return value * m_power_decrement_factor * fixed_step * FixedStepCompensation + m_current_engine_power * (1.f - m_power_decrement_factor * fixed_step * FixedStepCompensation);
}

float CCar::DriveWheelsMeanAngleRate()
{
	if (m_driving_wheels.empty())
		return 0.f;

	// Follow the average of all driving wheels, including both belt sides
	// when track steering shifts speed between them.
	const bool Pivot = IsTrackPivot();
	float drive_speed = 0.f;
	for (auto& WheelDrive : m_driving_wheels)
	{
		const float Rate = WheelDrive.ASpeed();
		drive_speed += Pivot ? std::abs(Rate) : Rate;
	}
	if (Pivot && m_current_gear_ratio < 0.f)
	{
		// EngineRpmFromWheels multiplies by the signed transmission ratio.
		drive_speed = -drive_speed;
	}
	return drive_speed / m_driving_wheels.size();
}

float CCar::EngineDriveSpeed()
{
	const bool Coast = IsPedalCoast();
	float calc_rpm = EngineRpmFromWheels();

	if(calc_rpm<m_min_rpm)
		calc_rpm=m_min_rpm;

	if (!Coast && (fwp || bkp) && calc_rpm < m_min_rpm * m_rpm_start_factor)
		calc_rpm = m_min_rpm * m_rpm_start_factor;

	if (calc_rpm > m_current_rpm)
		return	(1.f - m_rpm_increment_factor * fixed_step * FixedStepCompensation) * m_current_rpm + m_rpm_increment_factor * fixed_step * FixedStepCompensation * calc_rpm;
	else
		return	(1.f - m_rpm_decrement_factor * fixed_step * FixedStepCompensation) * m_current_rpm + m_rpm_decrement_factor * fixed_step * FixedStepCompensation * calc_rpm;

}

void CCar::UpdateEngineAndBrakes(float step)
{
	PROF_EVENT("Car.UpdateEngineAndBrakes");
	if (m_repairing)Revert();
	// Debug telemetry is accumulated per physics step. A hinge2 joint has a
	// single motor for the drive axis, so engine and brake torque are two
	// requests for the same dParamFMax2 and only one of them stays applied.
	for (auto& Wheel : m_wheels_map)
	{
		Wheel.second.EngineTorque = 0.f;
		Wheel.second.BrakeTorque = 0.f;
	}
	UpdateFuel(step);
	if (TrackDrive)
	{
		PrepareTrackPivot(step);
	}
	UpdatePower();

	const Fvector Velocity = GetVelocity();
	m_acceleration = (Velocity.magnitude() - m_last_velocity) / fixed_step;
	const float InstantForwardAcceleration =
		(Velocity.dotproduct(XFORM().k) - LastForwardVelocity) / fixed_step;
	ForwardAcceleration = InstantForwardAcceleration;

	const float PhysicsStep = step > EPS ? step : fixed_step;
	ForwardDecelerationHold *= expf(-PhysicsStep / ForwardDecelerationHoldTime);
	if (InstantForwardAcceleration < ForwardDecelerationHoldThreshold &&
		InstantForwardAcceleration < ForwardDecelerationHold)
	{
		ForwardDecelerationHold = InstantForwardAcceleration;
	}

	if (m_nitro)
	{
		if (b_nitro_engage && e_state_drive == drive && Device.fTimeGlobal - m_nitro_engage_time > 1.f && !b_starting)
		{
			if (!m_nitro_engage)
			{
				PlaySoundEvent(SoundEventNitroStart);
			}
			m_nitro_engage = 1;
		}
		else
		{
			if (m_nitro_engage)
			{
				PlaySoundEvent(SoundEventNitroStop);
			}
			m_nitro_engage = 0;
		}
	}
	const bool PedalCoast = IsPedalCoast();
	if (fwp && bkp && !PedalCoast)
	{
		fwpbkp = true;
		if (IsTrackPivot())
		{
			ApplyTrackPivot(Velocity.dotproduct(XFORM().k));
		}
		else if (!HasCombinedPedals())
		{
			Burnout();
		}
	}
	else if ((fwp || bkp) && !PedalCoast)
	{
		UpdateBackForward();
	}
	else
	{
		fwpbkp = false;
		if (b_breaks)
		{
			StopBreaking();
		}
	}

	if (brp)
		HandBreak();

	// Sample the wheels only after the handbrake has been re-applied. A key
	// release can clear BrakeTorque between two steps, so the render side must
	// not poll the wheels itself or the effects blink for one frame.
	m_brake_effects_active = HasBrakingWheels();

	if (m_brake_effects_active)
		break_start_dt += step;
	else
		break_start_dt = 0.f;
	clamp(break_start_dt, 0.0f, 1.0f);
}

void CCar::UpdateEngineShake()
{
	if (m_engine_shake_boost && mb_traction && b_engine_on && brp && !b_starting)
	{
		float gas = 1.f;
		if (e_state_drive != drive)
			gas = 0.f;
		float twist = sqrtf(m_engine_rpm_scale) * gas;
		float spd = 1.5f - GetSpeedKmH() * 0.15f;
		clamp(spd, 0.f, 1.f);
		if (m_pPhysicsShell && m_pPhysicsShell->isActive())
		{
			if (m_pPhysicsShell->get_ElementByStoreOrder(0))
			{
				float rotate = twist * spd * m_engine_shake_boost;
				Fvector angular_velocity = GetAvelAxes(0);
				angular_velocity.z -= rotate * fixed_step * FixedStepCompensation;
				SetAvelAxes(0, angular_velocity);
			}
		}
	}
}

float	CCar::RefWheelMaxSpeed()
{
	if (fabsf(m_current_gear_ratio) < EPS || m_gear_ratious.empty())
		return 0.f;

	if (!b_cvt_transmission)
		return m_max_rpm / m_current_gear_ratio;

	const size_t ReferenceGear = m_gear_ratious.size() > 2 ? 2 : m_gear_ratious.size() - 1;
	return ((m_max_rpm / m_current_gear_ratio) * fabsf(m_current_gear_ratio)) / m_gear_ratious[ReferenceGear][0];
}

float	CCar::RefWheelMaxSpeedByLastGear()
{
	if(m_gear_ratious.size())
		return m_max_rpm/m_gear_ratious[m_gear_ratious.size()-1][0];

	return 1.0f;
}

float	CCar::EngineBrakeTorque()
{
	if (m_power_rpm <= EPS || m_max_rpm <= EPS)
		return 0.f;

	const float Rpm = std::max(m_current_rpm, m_min_rpm);
	const float BrakeRpm = std::min(Rpm, m_max_rpm);
	const float BaseRpm = std::min(BrakeRpm, m_power_rpm);
	if (BaseRpm <= EPS)
		return 0.f;

	const float BaseTorque = Parabola(BaseRpm) / BaseRpm;
	const float RpmFactor = std::max(1.f, BrakeRpm / m_power_rpm);
	return BaseTorque * RpmFactor;
}

float	CCar:: EngineCurTorque()
{
	if (e_state_drive == neutral && b_engine_on)
		return EngineBrakeTorque();

	return m_current_rpm > EPS ? m_current_engine_power / m_current_rpm : 0.f;
}

float	CCar:: RefWheelCurTorque()
{
	return EngineCurTorque()*((m_current_gear_ratio<0.f) ? -m_current_gear_ratio : m_current_gear_ratio);
}

void CCar::KillEngine()
{
	StopEngine();
}

void CCar::HitEngine(CObject* obj, float scale)
{
	const bool EngineDamageAllowed = b_engine_on && !rs_car_god && !IsEngineStartupProtected();

	if (EngineDamageAllowed)
	{
		m_hit_engine_time = Device.dwTimeGlobal;
		m_current_engine_power -= m_current_engine_power/2.f;
		m_current_rpm -= m_current_rpm/3.f;
		if (m_current_rpm < m_min_rpm)
			KillEngine();
	}
	if (m_pPhysicsShell)
	{
		Fvector dir;
		dir.sub(Position(), obj->Position());
		if (!safe_normalize(dir)) return;
		m_pPhysicsShell->applyImpulse(dir, (1000.f +  0.25f * m_pPhysicsShell->getMass()) * scale);
	}
}

void CCar::UpdateStarterWatchdog()
{
	if (b_starting && Device.dwTimeGlobal - m_dwStartTime > m_car_sound->engine_start_delay + StarterWatchdogMargin)
	{
		b_starting = false;
		if (!b_engine_on)
		{
			AscCall(ascSndStall);
			AscCall(ascExhoustStop);
		}
	}
}

void CCar::UpdateEngineSoundState()
{
	PROF_EVENT("Car.UpdateEngineSoundState");
	const bool ReverseGearShift = IsTransmissionSwitching() && m_gear_switch_reverse;
	if ((m_transmission_stage == ETransmissionStage::SwitchDown && GetSpeedKmH() > 10.f) ||
		(e_state_drive == drive && ((!IsTransmissionSwitching() || b_transmission_switch_drive || ReverseGearShift) || brp)))
	{
		if (e_state_drive == drive)
		{
			if (m_engine_valve == 0 && Device.fTimeGlobal - m_engine_idle_time < 3.f * Device.fTimeDelta && m_transmission_switch_time + m_transmission_switch_delay + 3.f * Device.fTimeDelta < Device.fTimeGlobal) // anti-spam disables valve sound
				m_car_sound->snd_valve.set_volume(0.f);

			m_engine_valve = 1;
		}

		m_engine_drive = 1.f;
		m_engine_idle_time = Device.fTimeGlobal;
	}
	else
	{
		if (m_engine_valve_switch)
		{
			if (m_car_sound->snd_valve._p && m_engine_valve == 1 && (!(fwp && bkp) || IsPedalCoast()))
				m_car_sound->Valve();
			m_engine_valve = 0;
		}
		m_engine_drive = 0.f;
		m_valve_time = Device.fTimeGlobal;
	}
	if (e_state_drive != drive)
	{
		if (!m_engine_valve_switch)
		{
			if (m_car_sound->snd_valve._p && m_engine_valve == 1 && (!(fwp && bkp) || IsPedalCoast()))
				m_car_sound->Valve();
			m_engine_valve = 0;
		}
		m_engine_drive_time = Device.fTimeGlobal;
	}

	float car_rpm = m_current_rpm;
	if (car_rpm < m_min_rpm)
		car_rpm = m_min_rpm;
	const float RpmRange = m_max_rpm - m_min_rpm;
	m_engine_rpm_scale = RpmRange > EPS ? 1.f - (m_max_rpm - car_rpm) / RpmRange : 0.f; // 0-1 rpm
	clamp(m_engine_rpm_scale, 0.f, 1.f);

	if (m_pending_sound_events != 0)
	{
		const u8 Events = m_pending_sound_events;
		m_pending_sound_events = 0;
		RunSoundEvents(Events);
	}

	if (Device.fTimeGlobal > m_transmission_switch_time + 0.4f * m_transmission_switch_delay && !m_transmission_sound_played)
	{
		m_car_sound->TransmissionSwitch();
		m_transmission_sound_played = true;
	}

	m_car_sound->Update();
	m_car_sound->Whine();
	if (!IsTransmissionSwitching() && m_pop_time + 0.15f < Device.fTimeGlobal && ((m_pop && e_state_drive == neutral && m_current_rpm > m_power_rpm * 0.8f && b_engine_on && !b_starting) || (m_pop && !m_pop_single && m_current_rpm >= m_max_rpm - (m_max_rpm * 0.02f) && e_state_drive == drive && m_transmission_stage == ETransmissionStage::Drive)))
	{
		if (Random.randF(EPS, 1.f) <= m_pop_probability && !m_pop_played)
		{
			PlayExhaustsPop();
			m_car_sound->PopSound();
			if (m_pop_single)
				m_pop_played = true;
		}
		m_pop_time = Device.fTimeGlobal;
	}
	else
		if (m_pop_time + 0.15f < Device.fTimeGlobal)
			m_pop_played = false;
}

void CCar::PlaySoundEvent(u8 Events)
{
	// Sounds and particles must not start inside the physics step. Queue them
	// for UpdateEngineSoundState(), which runs on the next frame update.
	if (physics_world() != nullptr && physics_world()->Processing())
	{
		m_pending_sound_events |= Events;
		return;
	}
	RunSoundEvents(Events);
}

void CCar::RunSoundEvents(u8 Events)
{
	if (Events & SoundEventGas)
		m_car_sound->Gas();
	if (Events & SoundEventNitroStart)
	{
		m_car_sound->NitroStart();
		if (b_nitro_particles_enabled)
			PlayExhaustsNitro();
	}
	if (Events & SoundEventNitroStop)
	{
		m_car_sound->NitroStop();
		if (b_nitro_particles_enabled)
			StopExhaustsNitro();
	}
	if (Events & SoundEventBrakeRelease)
		m_car_sound->BrakeRelease();
	if (Events & SoundEventSuspension)
		m_car_sound->Suspension();
}
