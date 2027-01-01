#include "StdAfx.h"

#ifdef IXRAY_UNIT_TEST
#include "Vehicles/Car/CarDashboard.h"
#include "Level.h"
#include "../Include/xrRender/Kinematics.h"

bool ValidateCarDashboardForTest()
{
	using EGauge = CCarDashboard::EGauge;
	// GAZ-24 scales, plus the optional offsets for the other needles.
	char Config[] =
		"[needles]\n"
		"speedometer_offset = -3.4\ntachometer_offset = 7\n"
		"fuel_angle = 66\nfuel_offset = -31\n"
		"temp_angle = 45\ntemp_offset = -50\n"
		"pressure_max_angle = 96\npressure_idle_angle = 17\npressure_factor = 1.3\npressure_offset = -50\n"
		"battery_angle = 48\nbattery_offset = 13\ngauge_offset = 9\n"
		"tire_pressure_offset = -8\nbrakes_pressure_offset = 6\nbrakes_pressure_apply_offset = -4\n"
		"[ammeter]\nbattery_angle = -5\nbattery_factor = 1\nbattery_offset = 13\n"
		"[voltmeter]\nbattery_angle = -5\nbattery_factor = 1\nbattery_offset = 13\nbattery_voltmeter = true\n";
	IReader Reader(Config, sizeof(Config) - 1);
	CInifile Ini(&Reader, nullptr);
	CCarDashboard Needles;
	for (const EGauge Type : {EGauge::Speedometer, EGauge::Tachometer, EGauge::Fuel, EGauge::Temperature,
			 EGauge::Pressure, EGauge::Battery, EGauge::Generic, EGauge::TirePressure, EGauge::BrakesPressure, EGauge::BrakesPressureApply})
	{
		Needles.ReadConfig(Type, Ini, "needles");
		Needles.Poses[size_t(Type)].Active = true;
	}
	const auto AtAngle = [&Needles](EGauge Type, float Degrees)
	{
		const auto& Pose = Needles.Poses[size_t(Type)];
		Fmatrix Expected;
		Expected.rotateZ(-deg2rad(Degrees));
		return Pose.Valid && Pose.Transform.i.similar(Expected.i) && Pose.Transform.j.similar(Expected.j);
	};
	Needles.Telemetry.HasDriveWheels = true;
	Needles.Telemetry.FuelRatio = 0.5f;
	Needles.Update(1, 0.f);
	if (!AtAngle(EGauge::Speedometer, -3.4f) || !AtAngle(EGauge::Tachometer, 7.f) ||
		!AtAngle(EGauge::Fuel, -31.f) || !AtAngle(EGauge::Temperature, -50.f) || !AtAngle(EGauge::Pressure, -50.f) ||
		!AtAngle(EGauge::Battery, 13.f) || !AtAngle(EGauge::Generic, 9.f) || !AtAngle(EGauge::TirePressure, -8.f) ||
		!AtAngle(EGauge::BrakesPressure, 6.f) || !AtAngle(EGauge::BrakesPressureApply, -4.f))
	{
		Msg("! [selftest] dashboard offsets missing from the first engine-off pose");
		return false;
	}
	Needles.Telemetry.EngineOn = true;
	Needles.Update(2, 3600.f);
	if (!AtAngle(EGauge::Fuel, 2.f) || !AtAngle(EGauge::Temperature, -5.f) ||
		!AtAngle(EGauge::Pressure, -33.f) || !AtAngle(EGauge::Battery, 61.f))
	{
		Msg("! [selftest] dashboard deflections must start at the calibrated zero");
		return false;
	}
	Needles.Telemetry.EngineGaugeScale = 10.f;
	Needles.Telemetry.FuelRatio = 1.f;
	Needles.Update(3, 60.f);
	if (!AtAngle(EGauge::Pressure, 46.f) || !AtAngle(EGauge::Fuel, 35.f))
	{
		Msg("! [selftest] dashboard offsets changed the pressure limit or fuel sweep");
		return false;
	}
	Needles.Telemetry.EngineOn = false;
	Needles.Update(4, 60.f);
	if (!AtAngle(EGauge::Fuel, -31.f) || !AtAngle(EGauge::Temperature, -50.f) ||
		!AtAngle(EGauge::Pressure, -50.f) || !AtAngle(EGauge::Battery, 13.f))
	{
		Msg("! [selftest] dashboard lost its calibrated zero after shutdown");
		return false;
	}
	Needles.Telemetry.HasDriver = true;
	Needles.Telemetry.BatteryCharge = 0.5f;
	Needles.Telemetry.LightsOn = true;
	Needles.Telemetry.BatteryCurrentRatio = -0.5f;
	Needles.Update(5, 0.1f);
	if (!(Needles.Battery.Current < 0.f && Needles.Battery.Current > -deg2rad(24.f)))
	{
		Msg("! [selftest] headlights must smoothly reverse the battery needle");
		return false;
	}
	Needles.Update(6, 60.f);
	if (!AtAngle(EGauge::Battery, -11.f))
	{
		Msg("! [selftest] battery discharge reversed the offset instead of the deflection");
		return false;
	}
	Needles.Telemetry.LightsOn = false;
	Needles.Telemetry.BatteryCurrentRatio = 0.f;
	Needles.Update(7, 60.f);
	if (!AtAngle(EGauge::Battery, 13.f))
	{
		Msg("! [selftest] battery needle did not return to zero with the driver seated");
		return false;
	}

	// Check both modes on the same GAZ-24 scale, including the default without battery_voltmeter.
	const auto CheckBattery = [&Ini](float Charge, bool Running, bool Lights, bool Starting, float Current,
		float AmmeterDegrees, float VoltmeterDegrees)
	{
		CCarDashboard Gauge;
		Gauge.Telemetry.MinRpm = 10.f;
		Gauge.Telemetry.MaxRpm = 90.f;
		Gauge.Telemetry.Rpm = 50.f;
		Gauge.Telemetry.EngineOn = Running;
		Gauge.Telemetry.LightsOn = Lights;
		Gauge.Telemetry.Starting = Starting;
		Gauge.Telemetry.BatteryCharge = Charge;
		Gauge.Telemetry.BatteryCurrentRatio = Current;
		Gauge.DeltaSeconds = 60.f;
		for (const bool Voltmeter : {true, false})
		{
			Gauge.ReadConfig(EGauge::Battery, Ini, Voltmeter ? "voltmeter" : "ammeter");
			const float Expected = Voltmeter ? VoltmeterDegrees : AmmeterDegrees;
			Fmatrix Pose, ExpectedPose;
			ExpectedPose.rotateZ(-deg2rad(13.f + Expected));
			if (!Gauge.Evaluate(EGauge::Battery, Pose) || !Pose.i.similar(ExpectedPose.i) || !Pose.j.similar(ExpectedPose.j))
			{
				return false;
			}
		}
		if (Charge < 0.f && Running)
		{
			// Returning from half revs to idle must cover over half the 7.5 to 5 degree drop in 250 ms.
			Gauge.Telemetry.Rpm = Gauge.Telemetry.MinRpm;
			Gauge.DeltaSeconds = 0.25f;
			Fmatrix Pose;
			if (!Gauge.Evaluate(EGauge::Battery, Pose) || !(Gauge.Battery.Current > deg2rad(5.f) && Gauge.Battery.Current < deg2rad(6.25f)))
			{
				return false;
			}
		}
		return true;
	};
	if (!CheckBattery(-1.f, false, true, false, 0.f, 0.f, 0.f) ||
		!CheckBattery(-1.f, true, false, false, 0.f, -7.5f, -7.5f) ||
		!CheckBattery(0.7f, false, false, false, 0.f, 0.f, 0.f) ||
		!CheckBattery(0.7f, false, true, false, -0.4f, 4.f, -3.5f) ||
		!CheckBattery(0.2f, false, true, false, -0.4f, 4.f, -1.f) ||
		!CheckBattery(0.68f, false, false, true, 0.f, 10.f, -1.19f) ||
		!CheckBattery(0.68f, true, false, true, 0.f, 10.f, -1.19f) ||
		!CheckBattery(0.7f, true, false, false, 0.5f, -2.2f, -5.25f) ||
		!CheckBattery(0.7f, true, true, false, 0.1f, -0.44f, -3.85f) ||
		!CheckBattery(0.7f, true, true, false, 0.6f, -2.64f, -5.6f) ||
		!CheckBattery(0.7f, true, true, false, -0.2f, 2.f, -3.5f) ||
		!CheckBattery(0.7f, true, false, false, 1.f, -4.4f, -7.f) ||
		!CheckBattery(0.f, true, false, false, 1.f, -10.f, 0.f) ||
		!CheckBattery(1.f, true, false, false, 1.f, -2.f, -10.f))
	{
		Msg("! [selftest] battery gauge disagrees with starter, charge or generator");
		return false;
	}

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
