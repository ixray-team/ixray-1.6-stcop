#include "StdAfx.h"
#include "Vehicles/Car/CarDashboard.h"
#include "Vehicles/Car/CarVisualInterpolation.h"
#include "Level.h"
#include "../Include/xrRender/Kinematics.h"

struct SGaugeKey
{
	const char* Key;
	u8 Type;
};
void CCarDashboard::BindBone(IKinematics& Kinematics, CInifile& Ini, const char* Section, u16 BoneId)
{
	static constexpr SGaugeKey Keys[] =
		{
			{"speedometer", u8(EGauge::Speedometer)},
			{"tachometer", u8(EGauge::Tachometer)},
			{"fuel", u8(EGauge::Fuel)},
			{"temp", u8(EGauge::Temperature)},
			{"gauge", u8(EGauge::Generic)},
			{"tire_pressure", u8(EGauge::TirePressure)},
			{"fan", u8(EGauge::Fan)},
			{"pressure", u8(EGauge::Pressure)},
			{"battery", u8(EGauge::Battery)},
			{"brakes_pressure", u8(EGauge::BrakesPressure)},
			{"brakes_pressure_apply", u8(EGauge::BrakesPressureApply)},
			{"blower", u8(EGauge::Blower)},
			{"engine", u8(EGauge::Engine)},
			{"gear", u8(EGauge::Gear)},
			{"clock_seconds", u8(EGauge::ClockSeconds)},
			{"clock_minutes", u8(EGauge::ClockMinutes)},
			{"clock_hours", u8(EGauge::ClockHours)},
		};

	for (const SGaugeKey& Key : Keys)
	{
		if (!Ini.line_exist(Section, Key.Key))
		{
			continue;
		}

		const EGauge Type = EGauge(Key.Type);
		Bindings.push_back(xr_make_unique<SBinding>(SBinding{this, Type}));
		Bones.push_back(BoneId);
		Kinematics.LL_GetBoneInstance(BoneId).set_callback(bctCustom, GaugeCallback, Bindings.back().get());
		ReadConfig(Type, Ini, Section);
		Poses[size_t(Type)].Active = true;
	}
}

void CCarDashboard::CollectGearBones(xr_vector<u16>& Result) const
{
	for (size_t Index = 0; Index < Bindings.size(); ++Index)
	{
		if (Bindings[Index]->Type == EGauge::Gear)
		{
			Result.push_back(Bones[Index]);
		}
	}
}

void CCarDashboard::Unbind(IKinematics* Kinematics)
{
	if (Kinematics != nullptr)
	{
		for (u16 BoneId : Bones)
		{
			if (BoneId != BI_NONE)
			{
				Kinematics->LL_GetBoneInstance(BoneId).reset_callback();
			}
		}
	}

	Bindings.clear();
	Bones.clear();
	for (SGaugePose& Pose : Poses)
	{
		Pose.Active = false;
		Pose.Valid = false;
	}
	LastUpdateFrame = u32(-1);
}

void CCarDashboard::ReadConfig(EGauge Type, CInifile& Ini, const char* Section)
{
	const auto Read = [&Ini, Section](const char* Key, auto& Value)
	{
		Value = Ini.read_if_exists<std::remove_reference_t<decltype(Value)>>(Section, Key, Value);
	};

	switch (Type)
	{
		case EGauge::Speedometer:
			Read("speedometer_factor", Speedometer.Factor);
			Read("speedometer_max_speed", Speedometer.MaxSpeed);
			Read("speedometer_min_speed", Speedometer.MinSpeed);
			Read("speedometer_offset", Speedometer.Offset);
			break;
		case EGauge::Tachometer:
			Read("tachometer_factor", Tachometer.Factor);
			Read("tachometer_min_rpm", Tachometer.MinRpm);
			break;
		case EGauge::Fuel:
			Read("fuel_angle", Fuel.Angle);
			Read("fuel_offset", Fuel.Offset);
			break;
		case EGauge::Temperature:
			Read("temp_angle", Temperature.Angle);
			Read("temp_offset", Temperature.Offset);
			break;
		case EGauge::Generic:
			Read("gauge_angle", Generic.Angle);
			break;
		case EGauge::TirePressure:
			Read("tire_pressure_min_angle", TirePressure.MinAngle);
			Read("tire_pressure_max_angle", TirePressure.MaxAngle);
			break;
		case EGauge::Fan:
			Read("fan_speed", Fan.Speed);
			Read("fan_engine", Fan.FollowEngine);
			break;
		case EGauge::Pressure:
			Read("pressure_max_angle", Pressure.MaxAngle);
			Read("pressure_idle_angle", Pressure.IdleAngle);
			Read("pressure_factor", Pressure.Factor);
			Read("pressure_offset", Pressure.Offset);
			break;
		case EGauge::Battery:
			Read("battery_factor", Battery.Factor);
			Read("battery_angle", Battery.Angle);
			break;
		case EGauge::BrakesPressure:
			Read("brakes_pressure_factor", Brakes.PressureFactor);
			Read("brakes_pressure_max_angle", Brakes.PressureMaxAngle);
			break;
		case EGauge::BrakesPressureApply:
			Read("brakes_pressure_apply_angle", Brakes.ApplyAngle);
			break;
		case EGauge::Blower:
			Read("blower_angle", Blower.Angle);
			break;
		case EGauge::Engine:
			Read("engine_angle", Engine.Angle);
			Read("engine_speed", Engine.Speed);
			break;
		case EGauge::Gear:
			Read("gear_manual", GearLever.Manual);
			Read("gear_speed", GearLever.Speed);
			Read("gear_delay", GearLever.Delay);
			clamp(GearLever.Delay, 0.f, 2.f);
			Read("gear_park_angle_x", GearLever.ParkAngleX);
			Read("gear_drive_angle_x", GearLever.DriveAngleX);
			Read("gear_reverse_angle_x", GearLever.ReverseAngleX);
			Read("gear_left_angle", GearLever.LeftAngle);
			Read("gear_middle_angle", GearLever.MiddleAngle);
			Read("gear_right_angle", GearLever.RightAngle);
			break;
		case EGauge::ClockSeconds:
			Read("clock_seconds_offset", Clock.SecondsOffset);
			Read("clock_seconds_real", Clock.RealSeconds);
			break;
		case EGauge::ClockMinutes:
			Read("clock_minutes_offset", Clock.MinutesOffset);
			break;
		case EGauge::ClockHours:
			Read("clock_hours_offset", Clock.HoursOffset);
			break;
	}
}

void __stdcall CCarDashboard::GaugeCallback(CBoneInstance* Bone)
{
	const SBinding* Binding = static_cast<const SBinding*>(Bone->callback_param());
	if (Binding == nullptr || Binding->Owner == nullptr)
	{
		return;
	}

	const SGaugePose& Pose = Binding->Owner->Poses[size_t(Binding->Type)];
	if (Pose.Valid)
	{
		Bone->mTransform.mulB_43(Pose.Transform);
	}
}

void CCarDashboard::Update(u32 Frame, float StepSeconds)
{
	if (LastUpdateFrame == Frame)
	{
		return;
	}
	LastUpdateFrame = Frame;
	DeltaSeconds = std::max(0.f, StepSeconds);
	// One state and one result per instrument type, even if several bones
	// display it or the skeleton is evaluated repeatedly in the same frame.
	for (size_t Index = 0; Index < size_t(EGauge::Count); ++Index)
	{
		SGaugePose& Pose = Poses[Index];
		if (Pose.Active)
		{
			Pose.Valid = Evaluate(EGauge(Index), Pose.Transform);
		}
	}
}

bool CCarDashboard::Evaluate(EGauge Type, Fmatrix& Result)
{
	switch (Type)
	{
		case EGauge::Speedometer: return UpdateSpeedometer(Result);
		case EGauge::Tachometer: return UpdateTachometer(Result);
		case EGauge::Fuel: return UpdateFuel(Result);
		case EGauge::Temperature: return UpdateTemperature(Result);
		case EGauge::Battery: return UpdateBattery(Result);
		case EGauge::Generic: return UpdateGeneric(Result);
		case EGauge::TirePressure: return UpdateTirePressure(Result);
		case EGauge::Fan: return UpdateFan(Result);
		case EGauge::Blower: return UpdateBlower(Result);
		case EGauge::Pressure: return UpdatePressure(Result);
		case EGauge::BrakesPressure: return UpdateBrakesPressure(Result);
		case EGauge::BrakesPressureApply: return UpdateBrakesPressureApply(Result);
		case EGauge::Engine: return UpdateEngine(Result);
		case EGauge::Gear: return UpdateGear(Result);
		case EGauge::ClockSeconds: return UpdateClockSeconds(Result);
		case EGauge::ClockMinutes: return UpdateClockMinutes(Result);
		case EGauge::ClockHours: return UpdateClockHours(Result);
		case EGauge::Count: return false;
	}

	return false;
}

bool CCarDashboard::UpdateSpeedometer(Fmatrix& Result)
{
	if (!Telemetry.HasDriveWheels)
	{
		return false;
	}

	const float Factor = fabsf(Speedometer.Factor);
	float Speed = -Speedometer.MinSpeed * Factor + Telemetry.DriveWheelsSpeed * 3.6f * Factor;
	clamp(Speed, 0.f, Speedometer.MaxSpeed * Factor);

	Speedometer.Current = CarVisualInterpolation::Approach(Speedometer.Current, Speed, 6.f, DeltaSeconds);

	if (Speedometer.Factor < 0.f)
	{
		Result.rotateZ(deg2rad(Speedometer.Offset) + Speedometer.Current / 30.f);
	}
	else
	{
		Result.rotateZ(-deg2rad(Speedometer.Offset) - Speedometer.Current / 30.f);
	}

	return true;
}

bool CCarDashboard::UpdateTachometer(Fmatrix& Result)
{
	float CurrentRpm = Telemetry.Rpm - (Tachometer.MinRpm * 0.105f);
	clamp(CurrentRpm, 0.f, CurrentRpm);
	float Target = (CurrentRpm / Telemetry.MaxRpm) * 3.f * fabsf(Tachometer.Factor) * Telemetry.EngineGaugeScale;
	if (!Telemetry.EngineOn)
	{
		Target = 0.f;
	}

	Tachometer.Current = CarVisualInterpolation::Approach(Tachometer.Current, Target, 15.f, DeltaSeconds);

	if (Tachometer.Factor < 0.f)
	{
		Result.rotateZ(Tachometer.Current);
	}
	else
	{
		Result.rotateZ(-Tachometer.Current);
	}

	return true;
}

bool CCarDashboard::UpdateFuel(Fmatrix& Result)
{
	float Target = Telemetry.FuelRatio + deg2rad(Fuel.Offset);
	if (!Telemetry.EngineOn)
	{
		Target = 0.f;
	}

	if (Fuel.Current < Target)
	{
		Fuel.Current = CarVisualInterpolation::Approach(Fuel.Current, Target, 0.9f, DeltaSeconds);
	}
	else
	{
		Fuel.Current = CarVisualInterpolation::Approach(Fuel.Current, Target, 3.f, DeltaSeconds);
	}

	Result.rotateZ(-Fuel.Current * deg2rad(Fuel.Angle));

	return true;
}

bool CCarDashboard::UpdateTemperature(Fmatrix& Result)
{
	float Target = 0.f;
	float Speed = 1.f;
	if (Telemetry.EngineOn)
	{
		Target = 1.f;
		if (Telemetry.Drive)
		{
			Target = 1.2f;
			Speed = 1.2f;
		}
		float CarSpeed = Telemetry.SpeedKmh;
		clamp(CarSpeed, 0.f, 80.f);
		Target = Target - (CarSpeed / 260.f);

		Temperature.OffsetCurrent = CarVisualInterpolation::Approach(Temperature.OffsetCurrent, deg2rad(Temperature.Offset), 0.9f, DeltaSeconds);
		Temperature.Current = CarVisualInterpolation::Approach(Temperature.Current, 1.f, 0.9f, DeltaSeconds);
	}
	else
	{
		Temperature.OffsetCurrent = CarVisualInterpolation::Approach(Temperature.OffsetCurrent, 0.f, 3.f, DeltaSeconds);
		Temperature.Current = CarVisualInterpolation::Approach(Temperature.Current, 0.f, 3.f, DeltaSeconds);
	}

	Temperature.Value = CarVisualInterpolation::Approach(Temperature.Value, deg2rad(Temperature.Angle) * Target, 0.006f * Speed, DeltaSeconds);

	Result.rotateZ(-Temperature.Value * Temperature.Current - Temperature.OffsetCurrent);

	return true;
}

bool CCarDashboard::UpdateBattery(Fmatrix& Result)
{
	const float Rpm = (1.f + (Telemetry.Rpm - Telemetry.MinRpm) / (Telemetry.MaxRpm - Telemetry.MinRpm) * Battery.Factor);
	float Angle = fabsf(Battery.Angle) * Rpm;
	if (!Telemetry.EngineOn)
	{
		Angle = 0.f;
	}

	if (Battery.Current < Angle)
	{
		Battery.Current = CarVisualInterpolation::Approach(Battery.Current, deg2rad(Angle), 0.9f, DeltaSeconds);
	}
	else
	{
		Battery.Current = CarVisualInterpolation::Approach(Battery.Current, deg2rad(Angle), 3.f, DeltaSeconds);
	}

	if (Battery.Angle < 0.f)
	{
		Result.rotateZ(Battery.Current);
	}
	else
	{
		Result.rotateZ(-Battery.Current);
	}

	return true;
}

bool CCarDashboard::UpdateTirePressure(Fmatrix& Result)
{
	float Angle = 0.f;
	if (Telemetry.EngineOn && Telemetry.WheelCount != 0)
	{
		const float Ratio = float(std::min(Telemetry.IntactWheelCount, Telemetry.WheelCount)) / float(Telemetry.WheelCount);
		Angle = deg2rad(std::lerp(TirePressure.MinAngle, TirePressure.MaxAngle, Ratio));
	}

	// Signed angles support both needle directions and reversed scales.
	const float Rate = std::abs(Angle) > std::abs(TirePressure.Current) ? 0.9f : 3.f;
	TirePressure.Current = CarVisualInterpolation::Approach(TirePressure.Current, Angle, Rate, DeltaSeconds);
	Result.rotateZ(-TirePressure.Current);
	return true;
}

bool CCarDashboard::UpdateGeneric(Fmatrix& Result)
{
	float Angle = fabsf(Generic.Angle);
	if (!Telemetry.EngineOn)
	{
		Angle = 0.f;
	}

	if (Generic.Current < Angle)
	{
		Generic.Current = CarVisualInterpolation::Approach(Generic.Current, deg2rad(Angle), 0.9f, DeltaSeconds);
	}
	else
	{
		Generic.Current = CarVisualInterpolation::Approach(Generic.Current, deg2rad(Angle), 3.f, DeltaSeconds);
	}

	if (Generic.Angle < 0.f)
	{
		Result.rotateZ(Generic.Current);
	}
	else
	{
		Result.rotateZ(-Generic.Current);
	}

	return true;
}

bool CCarDashboard::UpdateFan(Fmatrix& Result)
{
	float Rpm = Telemetry.Rpm;
	clamp(Rpm, Telemetry.MinRpm, Rpm);

	if (Telemetry.EngineOn)
	{
		Fan.SpeedCurrent += 0.6f * fabsf(Fan.Speed) * DeltaSeconds;
	}
	else
	{
		Fan.SpeedCurrent -= 0.6f * fabsf(Fan.Speed) * DeltaSeconds;
	}
	clamp(Fan.SpeedCurrent, 0.f, fabsf(Fan.Speed));

	if (!Fan.FollowEngine)
	{
		Fan.Rotation = Fan.Rotation + Fan.SpeedCurrent * 3.f * DeltaSeconds;
	}
	else
	{
		Fan.Rotation = Fan.Rotation + Fan.SpeedCurrent * 3.f * DeltaSeconds * (Rpm / Telemetry.MaxRpm);
	}

	if (Fan.Speed < 0.f)
	{
		Result.rotateZ(-Fan.Rotation);
	}
	else
	{
		Result.rotateZ(Fan.Rotation);
	}

	return true;
}

bool CCarDashboard::UpdateBlower(Fmatrix& Result)
{
	float Angle = fabsf(Blower.Angle);
	if (!Telemetry.Drive)
	{
		Angle = 0.f;
	}
	else if (Telemetry.TransmissionSwitching)
	{
		Angle = fabsf(Blower.Angle) * 0.3f;
	}

	float Speed = 0.3f;
	if (Telemetry.TransmissionSwitching)
	{
		Speed *= 0.5f;
	}

	if (Blower.Current < Angle)
	{
		Blower.Current = CarVisualInterpolation::Approach(Blower.Current, deg2rad(Angle), Speed * 30.f, DeltaSeconds);
	}
	else
	{
		Blower.Current = CarVisualInterpolation::Approach(Blower.Current, deg2rad(Angle), 1.5f * Speed * 30.f, DeltaSeconds);
	}

	if (Blower.Angle < 0.f)
	{
		Result.rotateX(Blower.Current);
	}
	else
	{
		Result.rotateX(-Blower.Current);
	}

	return true;
}

bool CCarDashboard::UpdatePressure(Fmatrix& Result)
{
	const float RpmRange = Telemetry.MaxRpm - Telemetry.MinRpm;
	float Rpm = Telemetry.Rpm - Telemetry.MinRpm;
	clamp(Rpm, 0.f, RpmRange);
	const float Load = Rpm / RpmRange + (Telemetry.Drive ? 0.1f : 0.f);
	const float Reading = deg2rad(Pressure.IdleAngle) + Load * fabsf(Pressure.Factor);
	const float Target = deg2rad(Pressure.Offset) + Reading * Telemetry.EngineGaugeScale;

	if (Telemetry.EngineOn)
	{
		Pressure.Current = CarVisualInterpolation::Approach(Pressure.Current, 1.f, 0.9f, DeltaSeconds);
	}
	else
	{
		Pressure.Current = CarVisualInterpolation::Approach(Pressure.Current, 0.f, 3.f, DeltaSeconds);
	}

	Pressure.Value = CarVisualInterpolation::Approach(Pressure.Value, Target, 1.5f, DeltaSeconds);
	clamp(Pressure.Value, Pressure.Value, deg2rad(Pressure.MaxAngle + Pressure.Offset));

	if (Pressure.Factor < 0.f)
	{
		Result.rotateZ(Pressure.Current * Pressure.Value);
	}
	else
	{
		Result.rotateZ(-Pressure.Current * Pressure.Value);
	}

	return true;
}

bool CCarDashboard::UpdateBrakesPressure(Fmatrix& Result)
{
	float Angle = fabsf(Brakes.PressureMaxAngle);
	if (!Telemetry.EngineOn)
	{
		Angle = 0.f;
	}

	if (Brakes.PressureCurrent < Angle)
	{
		Brakes.PressureCurrent = CarVisualInterpolation::Approach(Brakes.PressureCurrent, deg2rad(Angle), 0.9f, DeltaSeconds);
	}
	else
	{
		Brakes.PressureCurrent = CarVisualInterpolation::Approach(Brakes.PressureCurrent, deg2rad(Angle), 3.f, DeltaSeconds);
	}

	if (Telemetry.EngineOn)
	{
		if (Telemetry.Brakes && Telemetry.BrakeElapsed < Telemetry.BrakeTime && Telemetry.BrakeTime > 0.f)
		{
			Brakes.Pressure = CarVisualInterpolation::Approach(Brakes.Pressure, Brakes.PressureFactor, 0.3f / Telemetry.BrakeTime, DeltaSeconds);
		}
		else
		{
			Brakes.Pressure = CarVisualInterpolation::Approach(Brakes.Pressure, 1.f, 0.09f, DeltaSeconds);
		}
	}
	else
	{
		Brakes.Pressure = CarVisualInterpolation::Approach(Brakes.Pressure, 0.f, 0.05f, DeltaSeconds);
	}

	if (Brakes.PressureMaxAngle < 0.f)
	{
		Result.rotateZ(Brakes.PressureCurrent * Brakes.Pressure);
	}
	else
	{
		Result.rotateZ(-Brakes.PressureCurrent * Brakes.Pressure);
	}

	return true;
}

bool CCarDashboard::UpdateBrakesPressureApply(Fmatrix& Result)
{
	const float Angle = fabsf(Brakes.ApplyAngle);
	float Press = 1.f;
	if (!Telemetry.EngineOn || !Telemetry.Brakes)
	{
		Press = 0.f;
	}
	else if (Telemetry.BrakeTime > 0.f)
	{
		Press = Telemetry.BrakeElapsed / Telemetry.BrakeTime;
	}

	clamp(Press, 0.f, 1.f);
	Brakes.ApplyCurrent = CarVisualInterpolation::Approach(Brakes.ApplyCurrent, Press, 3.f, DeltaSeconds);

	if (Brakes.ApplyAngle < 0.f)
	{
		Result.rotateZ(deg2rad(Angle) * Brakes.Pressure * Brakes.ApplyCurrent);
	}
	else
	{
		Result.rotateZ(-deg2rad(Angle) * Brakes.Pressure * Brakes.ApplyCurrent);
	}

	return true;
}

bool CCarDashboard::UpdateEngine(Fmatrix& Result)
{
	float Rpm = 0.f;
	float Twist = 0.f;
	float Gas = 1.25f;
	if (!Telemetry.Drive || Telemetry.TransmissionSwitching)
	{
		Gas = 1.f;
	}

	if (!Telemetry.EngineOn)
	{
		Engine.Current = 0.f;
	}
	else
	{
		Rpm = 1.2f * Gas * ((Telemetry.Rpm - Telemetry.MinRpm) / (Telemetry.MaxRpm - Telemetry.MinRpm));
		Twist = Rpm;
		clamp(Twist, 0.f, 1.f);
		clamp(Rpm, 0.f, 1.f);

		// The needle shakes between -1 and 1; the shake gets faster with rpm.
		const float Step = Engine.Speed * (10.f + 50.f * Rpm) * Gas * DeltaSeconds;
		if (!Engine.Stage)
		{
			Engine.Current += Step;
			if (Engine.Current >= 1.f)
			{
				Engine.Current = 1.f;
				Engine.Stage = true;
			}
		}
		else
		{
			Engine.Current -= Step;
			if (Engine.Current <= -1.f)
			{
				Engine.Current = -1.f;
				Engine.Stage = false;
			}
		}
	}

	Result.rotateZ(-(Engine.Current * (1.f - Rpm) * deg2rad(Engine.Angle) * Gas + (Twist * deg2rad(Engine.Angle)) * Gas));

	return true;
}

bool CCarDashboard::UpdateGear(Fmatrix& Result)
{
	float AngleX = GearLever.ParkAngleX;
	float AngleZ = GearLever.MiddleAngle;
	if (Telemetry.HasDriver)
	{
		const size_t Gear = Telemetry.Gear;

		// The lever starts moving GearDelay seconds after the gear change.
		// The hand code moves to the lever immediately; the lever itself
		// stays still during this window.
		if (GearLever.LastGear != static_cast<size_t>(-1) &&
			(GearLever.LastGear != Gear || (Telemetry.TransmissionSwitching && !GearLever.WasSwitching)))
		{
			GearLever.ChangeTime = Device.fTimeGlobal;
		}
		GearLever.LastGear = Gear;
		GearLever.WasSwitching = Telemetry.TransmissionSwitching;

		const bool WaitDelay =
			GearLever.Delay > 0.f &&
			GearLever.ChangeTime >= 0.f &&
			Device.fTimeGlobal < GearLever.ChangeTime + GearLever.Delay;

		if (!GearLever.Manual)
		{
			// The automatic lever moves only along X; keep its gate at the
			// current position so the H-pattern does not delay the shift.
			AngleZ = GearLever.CurrentAngleZ;
			AngleX = (Gear == 0) ? GearLever.ReverseAngleX : GearLever.DriveAngleX;
		}
		else
		{
			float FinalAngleX;
			if (Gear == 0)
			{
				FinalAngleX = GearLever.ReverseAngleX;
			}
			else
			{
				FinalAngleX = (Gear % 2 == 1) ? GearLever.DriveAngleX : GearLever.ReverseAngleX;
			}

			float FinalAngleZ;
			if (Gear == 0 || Gear > 4)
			{
				FinalAngleZ = GearLever.RightAngle;
			}
			else if (Gear < 3)
			{
				FinalAngleZ = GearLever.LeftAngle;
			}
			else
			{
				FinalAngleZ = GearLever.MiddleAngle;
			}

			if (Telemetry.TransmissionSwitching)
			{
				// Pull out of the current slot to the neutral line, then slide
				// sideways into the target gate. A same-gate shift keeps its side.
				AngleX = GearLever.ParkAngleX;
				AngleZ = FinalAngleZ;
			}
			else
			{
				AngleX = FinalAngleX;
				AngleZ = FinalAngleZ;
			}
		}

		if (WaitDelay)
		{
			AngleX = GearLever.CurrentAngleX;
			AngleZ = GearLever.CurrentAngleZ;
		}
		else
		{
			float Delay = Telemetry.TransmissionSwitchDelay;
			if (Delay > 0.f)
			{
				// Leaving the current slot goes along X first and only then sideways.
				// Entering the target slot is the opposite: the lever aligns with the
				// target gate before it is pushed in, so a gate change never enters
				// the slot through the middle gate.
				clamp(Delay, 0.f, 1.f);
				const float Speed = (50.f + 150.f * (1.f - Delay)) * GearLever.Speed * DeltaSeconds;

				const auto MoveTowards = [](float& Value, float Target, float Step)
				{
					if (Value < Target)
					{
						Value = clampr(Value + Step, Value, Target);
					}
					else if (Value > Target)
					{
						Value = clampr(Value - Step, Target, Value);
					}
				};

				// H-pattern: leave the current slot along the neutral line, slide
				// sideways into the target gate, then push into the target slot.
				// The slot is entered only while the gate is already aligned;
				// otherwise the lever would start entering, be pulled back out and
				// twitch between the neutral line and the gear every frame.
				if (GearLever.CurrentAngleZ != AngleZ)
				{
					if (GearLever.CurrentAngleX != GearLever.ParkAngleX)
					{
						MoveTowards(GearLever.CurrentAngleX, GearLever.ParkAngleX, Speed);
					}
					else
					{
						// Sideways travel between the left/middle/right gates is
						// twice as fast as travel along X between the drive slots.
						MoveTowards(GearLever.CurrentAngleZ, AngleZ, Speed * 2.f);
					}
				}
				else if (GearLever.CurrentAngleX != AngleX)
				{
					MoveTowards(GearLever.CurrentAngleX, AngleX, Speed);
				}

				AngleX = GearLever.CurrentAngleX;
				AngleZ = GearLever.CurrentAngleZ;
			}
		}
	}

	Result.rotateX(deg2rad(AngleX));
	if (GearLever.Manual)
	{
		Fmatrix Side;
		Side.rotateZ(deg2rad(AngleZ));
		Result.mulA_43(Side);
	}

	return true;
}

bool CCarDashboard::UpdateClockSeconds(Fmatrix& Result)
{
	float Seconds = Level().GetGameDayTimeSec();
	if (Clock.RealSeconds)
	{
		Seconds /= Level().GetGameTimeFactor();
	}

	Result.rotateZ(deg2rad(Clock.SecondsOffset * 6.f) - deg2rad(Seconds * 6.f));

	return true;
}

bool CCarDashboard::UpdateClockMinutes(Fmatrix& Result)
{
	Result.rotateZ(deg2rad(Clock.MinutesOffset * 6.f) - deg2rad(Level().GetGameDayTimeSec() / 10.f));

	return true;
}

bool CCarDashboard::UpdateClockHours(Fmatrix& Result)
{
	Result.rotateZ(deg2rad(Clock.HoursOffset * 30.f) - deg2rad(Level().GetGameDayTimeSec() / 120.f));

	return true;
}

#ifdef IXRAY_UNIT_TEST
bool ValidateCarDashboardForTest()
{
	// Exercise the real instrument evaluation, including its signed bone pose.
	const auto CheckTirePressure = [](float MinAngle, float MaxAngle, size_t Intact, size_t Total, bool EngineOn, float Expected)
	{
		CCarDashboard Gauge;
		Gauge.TirePressure.MinAngle = MinAngle;
		Gauge.TirePressure.MaxAngle = MaxAngle;
		Gauge.Telemetry.IntactWheelCount = Intact;
		Gauge.Telemetry.WheelCount = Total;
		Gauge.Telemetry.EngineOn = EngineOn;
		Gauge.DeltaSeconds = 60.f;
		// Starting away from zero also tests the off/no-wheel return path.
		Gauge.TirePressure.Current = deg2rad(35.f);
		Fmatrix Pose, ExpectedPose;
		ExpectedPose.rotateZ(-deg2rad(Expected));
		return Gauge.Evaluate(CCarDashboard::EGauge::TirePressure, Pose) &&
			std::abs(Gauge.TirePressure.Current - deg2rad(Expected)) < EPS_S &&
			Pose.i.similar(ExpectedPose.i) && Pose.j.similar(ExpectedPose.j);
	};
	for (size_t Intact = 0; Intact <= 4; ++Intact)
	{
		if (!CheckTirePressure(20.f, 100.f, Intact, 4, true, 20.f + 20.f * float(Intact)))
		{
			Msg("! [selftest] tire pressure disagrees with the intact wheel ratio");
			return false;
		}
	}
	if (!CheckTirePressure(0.f, -100.f, 3, 4, true, -75.f) ||
		!CheckTirePressure(100.f, 20.f, 3, 4, true, 40.f) ||
		!CheckTirePressure(-40.f, 40.f, 1, 4, true, -20.f) ||
		!CheckTirePressure(20.f, 100.f, 4, 4, false, 0.f) ||
		!CheckTirePressure(20.f, 100.f, 0, 4, false, 0.f) ||
		!CheckTirePressure(20.f, 100.f, 0, 0, true, 0.f) ||
		!CheckTirePressure(20.f, 100.f, 5, 4, true, 100.f))
	{
		Msg("! [selftest] tire pressure signed scale, engine-off or empty-wheel handling failed");
		return false;
	}

	CCarDashboard TireDashboard;
	TireDashboard.Poses[size_t(CCarDashboard::EGauge::TirePressure)].Active = true;
	TireDashboard.TirePressure.MaxAngle = 100.f;
	SCarTelemetry TireTelemetry;
	TireTelemetry.EngineOn = true;
	TireTelemetry.WheelCount = 4;
	TireTelemetry.IntactWheelCount = 4;
	TireDashboard.SetTelemetry(TireTelemetry);
	TireDashboard.Update(1, 0.1f);
	const float StartupAngle = TireDashboard.TirePressure.Current;
	TireDashboard.Update(1, 60.f);
	if (!(StartupAngle > 0.f && StartupAngle < deg2rad(100.f)) || TireDashboard.TirePressure.Current != StartupAngle)
	{
		Msg("! [selftest] tire pressure startup is not smooth or advanced twice in one frame");
		return false;
	}
	TireDashboard.Update(2, 60.f);
	TireTelemetry.IntactWheelCount = 0;
	TireDashboard.SetTelemetry(TireTelemetry);
	TireDashboard.Update(3, 0.1f);
	const float DamagedAngle = TireDashboard.TirePressure.Current;
	TireDashboard.Update(4, 0.f);
	if (!(DamagedAngle > 0.f && DamagedAngle < deg2rad(100.f)) || TireDashboard.TirePressure.Current != DamagedAngle)
	{
		Msg("! [selftest] tire pressure damage transition or pause handling failed");
		return false;
	}
	TireTelemetry.IntactWheelCount = 4;
	TireDashboard.SetTelemetry(TireTelemetry);
	TireDashboard.Update(5, 0.1f);
	const float RepairedAngle = TireDashboard.TirePressure.Current;
	TireTelemetry.EngineOn = false;
	TireDashboard.SetTelemetry(TireTelemetry);
	TireDashboard.Update(6, 0.1f);
	if (!(RepairedAngle > DamagedAngle && RepairedAngle < deg2rad(100.f)) ||
		!(TireDashboard.TirePressure.Current > 0.f && TireDashboard.TirePressure.Current < RepairedAngle))
	{
		Msg("! [selftest] tire pressure repair or shutdown transition failed");
		return false;
	}

	CCarDashboard Dashboard;
	using EGauge = CCarDashboard::EGauge;
	for (const EGauge Type : {EGauge::Speedometer, EGauge::Tachometer, EGauge::Fan, EGauge::Gear})
	{
		Dashboard.Poses[size_t(Type)].Active = true;
	}
	SCarTelemetry Telemetry;
	Telemetry.HasDriveWheels = true;
	Telemetry.DriveWheelsSpeed = 10.f;
	Telemetry.Rpm = 2000.f;
	Telemetry.MaxRpm = 6000.f;
	Telemetry.EngineOn = true;
	Telemetry.HasDriver = true;
	Telemetry.Gear = 1;
	Telemetry.TransmissionSwitchDelay = 0.5f;
	Dashboard.SetTelemetry(Telemetry);
	Dashboard.GearLever.Manual = true;
	Dashboard.GearLever.CurrentAngleX = -5.f;
	Dashboard.Update(100, 0.01f);

	const float Speed = Dashboard.Speedometer.Current;
	const float Rpm = Dashboard.Tachometer.Current;
	const float Rotation = Dashboard.Fan.Rotation;
	const float LeverX = Dashboard.GearLever.CurrentAngleX;
	const float LeverZ = Dashboard.GearLever.CurrentAngleZ;
	Dashboard.Update(100, 0.5f);
	if (Dashboard.Speedometer.Current != Speed || Dashboard.Tachometer.Current != Rpm ||
		Dashboard.Fan.Rotation != Rotation || Dashboard.GearLever.CurrentAngleX != LeverX || Dashboard.GearLever.CurrentAngleZ != LeverZ)
	{
		Msg("! [selftest] dashboard advanced twice in one visual frame");
		return false;
	}

	// Two bones of the same type and repeated skeleton passes must read one pose.
	CCarDashboard::SBinding Binding{&Dashboard, EGauge::Speedometer};
	for (int Pass = 0; Pass < 4; ++Pass)
	{
		CBoneInstance Bone;
		Bone.mTransform.identity();
		Bone.set_callback(bctCustom, CCarDashboard::GaugeCallback, &Binding);
		CCarDashboard::GaugeCallback(&Bone);
		const Fmatrix& Expected = Dashboard.Poses[size_t(EGauge::Speedometer)].Transform;
		if (!Bone.mTransform.i.similar(Expected.i) || !Bone.mTransform.j.similar(Expected.j) ||
			Dashboard.Speedometer.Current != Speed || Dashboard.Fan.Rotation != Rotation)
		{
			Msg("! [selftest] a dashboard callback changed state or disagreed with another gauge bone");
			return false;
		}
	}

	Fmatrix ExpectedLever, Pitch;
	ExpectedLever.rotateZ(deg2rad(LeverZ));
	Pitch.rotateX(deg2rad(LeverX));
	ExpectedLever.mulB_43(Pitch);
	const Fmatrix& Lever = Dashboard.Poses[size_t(EGauge::Gear)].Transform;
	if (!Lever.i.similar(ExpectedLever.i) || !Lever.j.similar(ExpectedLever.j) || !Lever.k.similar(ExpectedLever.k))
	{
		Msg("! [selftest] caching the gear pose changed its yaw/pitch composition");
		return false;
	}

	Dashboard.Update(101, 0.f);
	if (Dashboard.Speedometer.Current != Speed || Dashboard.Tachometer.Current != Rpm ||
		Dashboard.Fan.Rotation != Rotation || Dashboard.GearLever.CurrentAngleX != LeverX || Dashboard.GearLever.CurrentAngleZ != LeverZ)
	{
		Msg("! [selftest] paused dashboard animation advanced");
		return false;
	}
	Dashboard.Update(102, 0.01f);
	if (Dashboard.Speedometer.Current <= Speed || Dashboard.Fan.Rotation <= Rotation)
	{
		Msg("! [selftest] dashboard did not resume on the next visual frame");
		return false;
	}
	Dashboard.Unbind(nullptr);
	for (const auto& Pose : Dashboard.Poses)
	{
		if (Pose.Active || Pose.Valid)
		{
			Msg("! [selftest] unbinding retained a dashboard visual pose");
			return false;
		}
	}
	return true;
}
#endif
