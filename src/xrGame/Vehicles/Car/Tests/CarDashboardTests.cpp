#include "StdAfx.h"

#ifdef IXRAY_UNIT_TEST
#include "Vehicles/Car/CarDashboard.h"
#include "Level.h"
#include "../Include/xrRender/Kinematics.h"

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
