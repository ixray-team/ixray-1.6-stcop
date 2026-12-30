#include "StdAfx.h"
#include "Level.h"
#include "Vehicles/Car/Car.h"
#include <algorithm>
#include <array>
#include <cmath>

namespace CarTrackPivot
{
	float Speed(float FirstGear, float Factor, float Delta)
	{
		return std::isfinite(FirstGear) && FirstGear > EPS ? std::min(FirstGear, 0.5f * (Factor * FirstGear + Delta)) : 0.f;
	}

	float Smooth(float Value)
	{
		const float T = std::clamp(Value, 0.f, 1.f);
		return T * T * (3.f - 2.f * T);
	}

	struct Command
	{
		float Belt[2] = {};
		float Brake = 0.f;
		float TorqueBias = 0.f;
	};

	Command Targets(float Input, float Limit, float ForwardSpeed)
	{
		Command Result;
		if (Input == 0.f || Limit <= EPS)
		{
			return Result;
		}

		// In reverse the other side must slow down to turn the nose the same way.
		const float Motion = ForwardSpeed / Limit;
		const float AlongTurn = Input > 0.f ? Motion : -Motion;
		Result.Belt[0] = Input * Limit * (1.f - Smooth(-AlongTurn));
		Result.Belt[1] = -Input * Limit * (1.f - Smooth(AlongTurn));
		// Release the unilateral brake completely before asking a belt to reverse.
		Result.Brake = (Motion < 0.f ? -Input : Input) * Smooth(std::abs(Motion) - 1.f);
		// Keep a net braking effort while the hull is still translating.
		// Equal opposing motor torques can otherwise sustain straight crawling
		// when ground friction prevents yaw, even with counter-rotating targets.
		Result.TorqueBias = (Motion < 0.f ? -Input : Input) * Smooth(std::abs(Motion));
		return Result;
	}

	float TorqueScale(float Available, float Share, float Bias)
	{
		// Reduce the outside motor throughout the rolling-to-pivot transition,
		// independently of the service brake, which releases before reversal.
		return Available > EPS ? Share / Available * (1.f + 0.5f * std::min(Bias, 0.f)) : 0.f;
	}
}

void CCar::InitTrackDrive()
{
	TrackSpins.clear();
	TrackSpins.reserve(m_driving_wheels.size());
	// Each physical wheel must contribute exactly once to the belt inertia.
	for (auto It = m_driving_wheels.begin(); It != m_driving_wheels.end(); ++It)
	{
		if (std::any_of(m_driving_wheels.begin(), It, [&](const SWheelDrive& Other) { return Other.pwheel == It->pwheel; }))
		{
			Msg("! [car_tracks] Duplicate driving wheel on %s, disabling track_drive", cNameVisual().c_str());
			TrackDrive = false;
			return;
		}
	}
	float SideX[2]{};
	u32 SideCount[2]{};
	for (auto& Wheel : m_driving_wheels)
	{
		for (const SWheelBreak& Brake : m_breaking_wheels)
		{
			if (Brake.pwheel == Wheel.pwheel)
			{
				Wheel.TrackHoldTorque = 100000.f * Brake.break_torque;
				break;
			}
		}
		// The belt moves pitch * shoes per revolution. The pitch circle for
		// the pins is slightly larger than this effective rolling radius.
		const Fvector& Position = bones_bind_forms[Wheel.pwheel->bone_id].c;
		if (Wheel.TrackSide != 0.f)
		{
			const u32 Side = Wheel.TrackSide < 0.f ? 0 : 1;
			SideX[Side] += Position.x;
			++SideCount[Side];
		}
		for (const auto& Track : VisualTracks)
		{
			if (Track->BonesPerTurn <= 0.)
			{
				continue;
			}
			const bool Direct = Track->Drive == Wheel.pwheel->bone_id;
			if (!Direct)
			{
				// A model may have only one rendered belt. Match only the
				// reflected sprocket, never a roller on the same side.
				Fvector Mirror = bones_bind_forms[Track->Drive].c;
				Mirror.x = -Mirror.x;
				if (VisualTracks.size() != 1 || Position.x * Mirror.x <= 0.f || Position.distance_to_sqr(Mirror) > 0.01f * 0.01f)
				{
					continue;
				}
			}
			Wheel.SprocketRadius = float(Track->Pitch * Track->BonesPerTurn / (2. * PI));
			if (Direct)
			{
				break;
			}
		}
		if (Wheel.SprocketRadius > EPS && m_ref_radius > EPS)
		{
			Wheel.gear_factor = Wheel.SprocketRadius / m_ref_radius;
			Wheel.pwheel->max_control_velocity = std::abs(Wheel.ASpeedMaximum());
		}
	}
	TrackGauge = SideCount[0] && SideCount[1] ? SideX[1] / SideCount[1] - SideX[0] / SideCount[0] : 0.f;
	if (TrackGauge > EPS_L && m_gear_ratious.size() > 1 && m_gear_ratious[1][0] > EPS)
	{
		const float FirstGear = m_max_rpm * m_ref_radius / m_gear_ratious[1][0];
		TrackPivotSpeed = CarTrackPivot::Speed(FirstGear, TrackTurnFactor, TrackTurnSpeedDelta);
	}
}

void CCar::ApplyTrackPivot(float ForwardSpeed)
{
	StartBreaking();
	for (const auto& Brake : m_breaking_wheels)
	{
		if (!Brake.pwheel->drive_wheel)
		{
			// A preceding straight burnout may have locked an undriven wheel.
			Brake.pwheel->Neutral();
		}
	}

	const auto Command = CarTrackPivot::Targets(TrackPivotInput, TrackPivotSpeed, ForwardSpeed);
	// Split the existing torque budget equally at the reference axle, retaining
	// each side's wheel ratios and differential weights even on asymmetric tracks.
	float Torque[2]{};
	for (const auto& Wheel : m_driving_wheels)
	{
		if (Wheel.TrackSide != 0.f && Wheel.gear_factor > EPS)
		{
			Torque[Wheel.TrackSide < 0.f ? 0 : 1] += Wheel.pwheel->EngineTorque / Wheel.gear_factor;
		}
	}
	const float Share = 0.5f * (Torque[0] + Torque[1]) * std::abs(TrackPivotInput);
	const float Scale[2] = {
		CarTrackPivot::TorqueScale(Torque[0], Share, -Command.TorqueBias),
		CarTrackPivot::TorqueScale(Torque[1], Share, Command.TorqueBias)
	};
	for (const auto& Wheel : m_driving_wheels)
	{
		SWheel& Roller = *Wheel.pwheel;
		const float Radius = Wheel.BeltRadius();
		if (Wheel.TrackSide == 0.f || !(Radius > EPS) || !(Wheel.gear_factor > EPS))
		{
			Roller.Neutral();
			continue;
		}

		const u32 Side = Wheel.TrackSide < 0.f ? 0 : 1;
		const float Brake = Command.Brake * Wheel.TrackSide;
		Roller.EngineTorque *= Scale[Side];
		Roller.BrakeTorque = Wheel.TrackHoldTorque * std::max(Brake, 0.f);
		Roller.ApplyDriveAxisVelTorque(Wheel.pos_fvd * Command.Belt[Side] / Radius, Roller.EngineTorque + Roller.BrakeTorque);
	}
}

float CCar::TrackBrakeFraction(float Input, float Factor, float Delta, float OuterSpeed)
{
	const float Proportional = Input * Factor;
	if (Delta <= 0.f || Input == 0.f)
	{
		return Proportional;
	}
	// Apply steering to both terms before saturating, including at a standing start.
	const float Speed = std::abs(OuterSpeed);
	const float Reduction = std::abs(Input) * Delta;
	if (Reduction >= Speed * (1.f - std::abs(Proportional)))
	{
		return std::copysign(1.f, Input);
	}
	return Proportional + Input * Delta / Speed;
}

bool CCar::SolveTrackDrive(xr_vector<STrackSpin>& Spins, const Fmatrix& InverseInertia, Fvector& Reaction, float (&Speeds)[2], float Input, float Factor, float Delta, float SteeringScale)
{
	// An axial impulse changes the wheel's spin by impulse / inertia.
	// Each massless belt has zero net linear impulse: sum(impulse / r) = 0.
	struct SideData
	{
		float Mass = 0.f;
		float Momentum = 0.f;
		Fvector AxisSum{0.f, 0.f, 0.f};
	};
	SideData Sides[2];
	for (const auto& Spin : Spins)
	{
		auto& Side = Sides[Spin.Side];
		const float Weight = Spin.Inertia / Spin.Radius;
		Side.Mass += Weight / Spin.Radius;
		Side.Momentum += Weight * Spin.Rate;
		Side.AxisSum.mad(Spin.Axis, Weight);
	}
	for (u32 I = 0; I < 2; ++I)
	{
		if (!(Sides[I].Mass > EPS_S))
		{
			return false;
		}
		Sides[I].AxisSum.mul(1.f / Sides[I].Mass);
		Speeds[I] = Sides[I].Momentum / Sides[I].Mass;
	}

	// Solve the three components of the common chassis reaction together.
	// Eliminating both belt speeds leaves (Id + invI * K) * deltaW = invI * J.
	// K is the sum of the inertia-weighted outer products of the centred axes.
	Fmatrix K;
	K.identity();
	K.i.set(0.f, 0.f, 0.f);
	K.j.set(0.f, 0.f, 0.f);
	K.k.set(0.f, 0.f, 0.f);
	Fvector Impulse{0.f, 0.f, 0.f};
	for (const auto& Spin : Spins)
	{
		Fvector Axis;
		Axis.mad(Spin.Axis, Sides[Spin.Side].AxisSum, -1.f / Spin.Radius);
		K.i.mad(Axis, Spin.Inertia * Axis.x);
		K.j.mad(Axis, Spin.Inertia * Axis.y);
		K.k.mad(Axis, Spin.Inertia * Axis.z);
		Impulse.mad(Spin.Axis, Spin.Inertia * (Spin.Rate - Speeds[Spin.Side] / Spin.Radius));
	}

	InverseInertia.transform_dir(K.i);
	InverseInertia.transform_dir(K.j);
	InverseInertia.transform_dir(K.k);
	K.i.x += 1.f;
	K.j.y += 1.f;
	K.k.z += 1.f;
	Fmatrix Inverse;
	if (!Inverse.invert_b(K))
	{
		return false;
	}
	InverseInertia.transform_dir(Reaction, Impulse);
	Inverse.transform_dir(Reaction);
	for (u32 I = 0; I < 2; ++I)
	{
		Speeds[I] -= Sides[I].AxisSum.dotproduct(Reaction);
	}
	// Fade after saturation so the absolute speed delta cannot lock a belt near rest.
	const float SteeringBrake = TrackBrakeFraction(Input, Factor, Delta, Speeds[Input > 0.f ? 0 : 1]) * SteeringScale;
	if (SteeringBrake != 0.f)
	{
		const u32 Inner = SteeringBrake > 0.f ? 1 : 0;
		const u32 Outer = 1 - Inner;
		const float Limit = std::abs(Speeds[Outer]) * (1.f - std::abs(SteeringBrake));
		if (std::abs(Speeds[Inner]) > Limit)
		{
			// A unilateral brake impulse removes excess belt speed even when
			// the drive motors cannot overcome the ground contacts. Reuse the
			// chassis solve so the opposite angular impulse reaches the hull
			// and the outside belt remains free of any applied brake impulse.
			const SideData& Side = Sides[Inner];
			Fvector Response;
			InverseInertia.transform_dir(Response, Side.AxisSum);
			Inverse.transform_dir(Response);
			const float InverseMass = 1.f / Side.Mass + Side.AxisSum.dotproduct(Response);
			if (!(InverseMass > 0.f))
			{
				return false;
			}
			const float Target = std::copysign(Limit, Speeds[Inner]);
			const float BrakeImpulse = (Speeds[Inner] - Target) / InverseMass;
			Reaction.mad(Response, BrakeImpulse);
			Speeds[Outer] -= Sides[Outer].AxisSum.dotproduct(Response) * BrakeImpulse;
			Speeds[Inner] = Target;
		}
	}
	if (!_valid(Reaction) || !_valid(Speeds[0]) || !_valid(Speeds[1]))
	{
		return false;
	}
	for (auto& Spin : Spins)
	{
		const float AxialImpulse = Spin.Inertia * (Speeds[Spin.Side] / Spin.Radius - Spin.Rate + Spin.Axis.dotproduct(Reaction));
		Spin.Angular.mad(Spin.Response, AxialImpulse);
		if (!_valid(Spin.Angular))
		{
			return false;
		}
	}
	return true;
}

namespace
{
	constexpr float TrackSlipAllowance = 0.5f; // m/s

	float TrackBrakeBlend(float Speed)
	{
		return std::min(std::abs(Speed) / TrackSlipAllowance, 1.f);
	}

	float TrackBrakingDifference(float Measured, float Speed, float Input)
	{
		// A slipping outside belt or a steering reversal must not boost the old turn.
		return Measured * Speed * Input > 0.f ? Measured * TrackBrakeBlend(Speed) : 0.f;
	}

	float TrackPivotDifference(float Measured, float ForwardSpeed, float Input, float Limit, bool Powered)
	{
		// Static friction can hold both belts still while the hull keeps rolling.
		// Introduce launch assistance as soon as the targets counter-rotate, not
		// only below a separate hull-speed threshold that can leave a dead zone.
		const auto Command = CarTrackPivot::Targets(Input, Limit, ForwardSpeed);
		const float ReverseSpeed = std::min(std::abs(Command.Belt[0]), std::abs(Command.Belt[1]));
		const float Launch = Powered ? 2.f * std::min(TrackSlipAllowance * std::abs(Input), ReverseSpeed) : 0.f;
		// Bound the allowance per belt and never help the previous turn.
		const float Actual = Measured * Input > 0.f ? std::abs(Measured) : 0.f;
		return std::copysign(std::min(std::max(Launch, Actual), 2.f * Limit * std::abs(Input)), Input);
	}

	float TrackLaunchDifference(float Measured, float GroundSpeed, float Input, float Factor, float Delta, bool Reverse)
	{
		// Static friction can hold both belts at zero. Request only the speed
		// difference available within the remaining low-speed slip allowance.
		const float Available = std::max(0.f, TrackSlipAllowance - std::abs(GroundSpeed));
		const float Request = (Reverse ? -Input : Input) * std::min(Available, Available * Factor + Delta);
		// Fade the launch contribution as real belt motion takes over, even
		// when the vehicle is still rolling in the opposite direction.
		const float Missing = std::max(0.f, std::abs(Request) - std::abs(Measured));
		return Measured + std::copysign(Missing, Request);
	}

	float TrackYawImpulse(float Target, float Current, float InverseInertia, float Response, float TorqueLimit, float Step)
	{
		// Only help a turn. A faster natural yaw must not trigger a counter-steer.
		const float Error = Target - Current;
		if (Target * Error <= 0.f || InverseInertia <= 0.f || TorqueLimit <= 0.f)
		{
			return 0.f;
		}
		const float Desired = Error * -std::expm1(-Response * Step) / InverseInertia;
		return std::clamp(Desired, -TorqueLimit * Step, TorqueLimit * Step);
	}
}

float CCar::TrackServiceBrakeBias()
{
	const float Input = TrackBrakeInput();
	if (!TracksSynchronized || Input == 0.f)
	{
		return 0.f;
	}
	// Brakes are set before the next belt solve. Use the last synchronized
	// outer speed for the drive ratio, but chassis speed for the fade to rest.
	const float Outer = TrackSpeeds[Input > 0.f ? 0 : 1];
	return TrackBrakeFraction(Input, TrackTurnFactor, TrackTurnSpeedDelta, Outer) * TrackBrakeBlend(GetVelocity().dotproduct(XFORM().k));
}

void CCar::AssistTrackTurn(CPhysicsElement& Chassis, Fvector& Angular, float Brake, float Step)
{
	const u64 CurrentStep = physics_world()->StepsNum();
	float Grip[2]{};
	u32 Supports[2]{};
	for (const auto& Wheel : m_driving_wheels)
	{
		const auto& Contact = Wheel.pwheel->collision_params;
		if (Wheel.TrackSide != 0.f && Contact.TrackGripStep == CurrentStep)
		{
			const u32 Side = Wheel.TrackSide < 0.f ? 0 : 1;
			Grip[Side] += Contact.TrackGrip;
			++Supports[Side];
		}
	}
	if (!Supports[0] || !Supports[1])
	{
		return;
	}

	// Assume equal load per supporting roller. The weaker side limits the force couple.
	const float Load = m_pPhysicsShell->getMass() * EffectiveGravity() / (Supports[0] + Supports[1]);
	const float Limit = std::min(Grip[0], Grip[1]) * Load * TrackGauge * TrackTurnTorqueFactor;
	const Fvector Up = XFORM().j;
	const float Rate = Angular.dotproduct(Up);
	// A spinning outer belt can outrun the chassis. Do not use that excess
	// speed to amplify yaw. Allow some slip when starting from rest.
	Fvector Velocity;
	Chassis.get_LinearVel(Velocity);
	const float OuterSpeed = TrackSpeeds[Brake > 0.f ? 0 : 1];
	const float GroundSpeed = Velocity.dotproduct(XFORM().k) + std::copysign(0.5f * TrackGauge, Brake) * Rate;
	const float RollingSpeed = std::max(0.f, GroundSpeed * std::copysign(1.f, OuterSpeed)) + TrackSlipAllowance;
	const float RollingFraction = RollingSpeed / std::max(RollingSpeed, std::abs(OuterSpeed));
	float Difference = TrackSpeeds[0] - TrackSpeeds[1];
	if (IsTrackPivot())
	{
		Difference = TrackPivotDifference(Difference, Velocity.dotproduct(XFORM().k), TrackPivotInput, TrackPivotSpeed, RefWheelCurTorque() > EPS);
	}
	else if (b_breaks)
	{
		Difference = TrackBrakingDifference(Difference, Velocity.dotproduct(XFORM().k), Brake);
	}
	else if (std::abs(GroundSpeed) < TrackSlipAllowance && e_state_drive == drive && b_clutch && (fwp != bkp) && RefWheelCurTorque() > EPS)
	{
		Difference = TrackLaunchDifference(Difference, GroundSpeed, Brake, TrackTurnFactor, TrackTurnSpeedDelta, m_current_transmission_num == 0);
	}
	TrackTargetYaw = Difference * TrackTurnEfficiency * RollingFraction / TrackGauge;
	const Fvector Response = Chassis.AngularImpulseResponse(Up);
	const float Impulse = TrackYawImpulse(TrackTargetYaw, Rate, Up.dotproduct(Response), TrackTurnResponse, Limit, Step);
	if (std::isfinite(Impulse) && Impulse != 0.f)
	{
		TrackAssistTorque = Impulse / Step;
		Angular.mad(Response, Impulse);
	}
}

#if defined(IXRAY_UNIT_TEST)
bool ValidateTrackDriveForTest()
{
	const float PivotLimit = CarTrackPivot::Speed(3.54f / 3.6f, 0.f, 6.f / 3.6f);
	if (CarTrackPivot::TorqueScale(0.f, 100.f, 0.f) != 0.f ||
		std::abs(80.f * CarTrackPivot::TorqueScale(80.f, 100.f, 0.f) - 100.f) > EPS_L ||
		std::abs(120.f * CarTrackPivot::TorqueScale(120.f, 100.f, 0.f) - 100.f) > EPS_L ||
		CarTrackPivot::TorqueScale(100.f, 100.f, -1.f) != 0.5f)
	{
		return false;
	}
	if (std::abs(PivotLimit - 3.f / 3.6f) > EPS || CarTrackPivot::Speed(2.f, 0.5f, 0.f) != 0.5f ||
		CarTrackPivot::Speed(2.f, 1.f, 10.f) != 2.f || CarTrackPivot::Speed(2.f, 0.f, 0.f) != 0.f ||
		CarTrackPivot::Speed(0.f, 1.f, 6.f) != 0.f)
	{
		return false;
	}
	for (const float Side : {-1.f, 1.f})
	{
		const u32 Inside = Side > 0.f ? 1 : 0;
		const u32 Outside = 1 - Inside;
		const auto Rest = CarTrackPivot::Targets(Side, PivotLimit, 0.f);
		const auto Half = CarTrackPivot::Targets(Side, PivotLimit, 0.5f * PivotLimit);
		const auto Back = CarTrackPivot::Targets(Side, PivotLimit, -0.5f * PivotLimit);
		const auto Fast = CarTrackPivot::Targets(Side, PivotLimit, 4.f);
		const auto FastBack = CarTrackPivot::Targets(Side, PivotLimit, -4.f);
		if (Rest.Brake != 0.f || Rest.TorqueBias != 0.f || Rest.Belt[Inside] != -PivotLimit || Rest.Belt[Outside] != PivotLimit ||
			Half.Brake != 0.f || std::abs(Half.Belt[Inside] + 0.5f * PivotLimit) > EPS || Half.Belt[Outside] != PivotLimit ||
			Back.Brake != 0.f || std::abs(Back.Belt[Outside] - 0.5f * PivotLimit) > EPS || Back.Belt[Inside] != -PivotLimit ||
			Fast.Brake != Side || Fast.Belt[Inside] != 0.f || FastBack.Brake != -Side || FastBack.Belt[Outside] != 0.f ||
			TrackPivotDifference(-Side, 4.f, Side, PivotLimit, true) != 0.f ||
			TrackPivotDifference(0.f, 0.f, Side, PivotLimit, true) * Side <= 0.f ||
			TrackPivotDifference(0.f, 0.f, Side, PivotLimit, false) != 0.f)
		{
			Msg("! [selftest] track pivot direction=%g", Side);
			return false;
		}
		if (TrackBrakingDifference(Side, 3.f, Side) != Side || TrackBrakingDifference(-Side, -3.f, Side) != -Side ||
			TrackBrakingDifference(Side, 3.f, -Side) != 0.f || TrackBrakingDifference(Side, 0.f, Side) != 0.f ||
			TrackBrakingDifference(Side, TrackSlipAllowance * 0.5f, Side) != Side * 0.5f)
		{
			return false;
		}
		// Locked belts must receive a continuous launch request throughout the
		// counter-rotation range, including above the old 0.5 m/s cutoff.
		for (const float Limit : {0.25f, PivotLimit, 2.f})
		{
			for (const float Amount : {0.25f, 1.f})
			{
				for (const float Motion : {-1.f, 1.f})
				{
					const float Input = Side * Amount;
					float Previous = 2.f * std::min(TrackSlipAllowance, Limit) * Amount;
					for (int I = 0; I <= 16; ++I)
					{
						const float Speed = Motion * Limit * float(I) / 16.f;
						const auto Command = CarTrackPivot::Targets(Input, Limit, Speed);
						// Model a hull rolling straight with both belts at hull speed.
						// Even if yaw is held by friction, the motor requests must
						// still brake translation rather than cancel each other.
						const float LeftTorque = 80.f * CarTrackPivot::TorqueScale(80.f, 100.f * Amount, -Command.TorqueBias);
						const float RightTorque = 120.f * CarTrackPivot::TorqueScale(120.f, 100.f * Amount, Command.TorqueBias);
						const float Net = std::copysign(LeftTorque, Command.Belt[0] - Speed) +
							std::copysign(RightTorque, Command.Belt[1] - Speed);
						if ((I == 0 && std::abs(Net) > EPS_L) || (I > 0 && Net * Motion >= 0.f))
						{
							Msg("! [selftest] track pivot crawl input=%g limit=%g speed=%g net=%g", Input, Limit, Speed, Net);
							return false;
						}
						const float Difference = TrackPivotDifference(0.f, Speed, Input, Limit, true) * Side;
						if (!std::isfinite(Difference) || Difference < 0.f || Difference > Previous + EPS ||
							(I < 16 && Difference <= 0.f) || (I == 16 && Difference > EPS) ||
							TrackPivotDifference(0.f, Speed, Input, Limit, false) != 0.f)
						{
							Msg("! [selftest] track pivot transition side=%g input=%g limit=%g speed=%g", Side, Input, Limit, Speed);
							return false;
						}
						Previous = Difference;
					}
				}
			}
		}
	}
	const float Launch = TrackLaunchDifference(0.f, 0.f, 1.f, 0.f, 6.f / 3.6f, false);
	if (Launch <= 0.f || TrackLaunchDifference(0.f, 0.f, 1.f, 0.f, 6.f / 3.6f, true) != -Launch ||
		TrackLaunchDifference(0.f, 0.f, -0.5f, 1.f, 0.f, false) != -0.5f * Launch ||
		TrackLaunchDifference(0.4f, 0.3f, 1.f, 1.f, 0.f, false) != 0.4f ||
		TrackLaunchDifference(0.f, -1.f, 1.f, 1.f, 0.f, true) != 0.f)
	{
		return false;
	}
	const auto Assist = [](float Target, float Current, float Step)
	{
		return TrackYawImpulse(Target, Current, 0.5f, 4.f, 10.f, Step);
	};
	const float Half = Assist(1.f, 0.f, 0.01f);
	if (Half <= 0.f || Assist(-1.f, 0.f, 0.01f) != -Half || Assist(1.f, 1.1f, 0.01f) != 0.f ||
		Assist(0.f, -1.f, 0.01f) != 0.f || std::abs(Assist(10.f, 0.f, 0.01f) - 0.1f) > EPS ||
		std::abs(Half + Assist(1.f, Half * 0.5f, 0.01f) - Assist(1.f, 0.f, 0.02f)) > EPS)
	{
		return false;
	}
	const auto MakeSpin = [](u32 Side, float Radius, float Inertia, float Rate, Fvector Axis)
	{
		CCar::STrackSpin Spin{};
		Spin.Side = Side;
		Spin.Radius = Radius;
		Spin.Inertia = Inertia;
		Spin.Rate = Rate;
		Spin.Axis = Axis;
		Spin.Response.mul(Axis, 1.f / Inertia);
		Spin.Angular.mul(Axis, Rate);
		return Spin;
	};
	const Fvector Axle{1.f, 0.f, 0.f};
	xr_vector<CCar::STrackSpin> Wheels;
	Wheels.push_back(MakeSpin(0, 0.5f, 1.f, 4.f, Axle));
	Wheels.push_back(MakeSpin(0, 0.25f, 0.5f, 20.f, Axle));
	Wheels.push_back(MakeSpin(1, 0.5f, 1.f, -6.f, Axle));
	Wheels.push_back(MakeSpin(1, 0.25f, 0.5f, -12.f, Axle));
	auto Spins = Wheels;
	Fmatrix Inverse;
	Inverse.identity();
	Inverse.i.x = Inverse.j.y = Inverse.k.z = 0.f;
	Fvector Reaction;
	float Speeds[2];
	// With the chassis fixed the left speeds 2 and 5 have weights 4 and 8.
	if (!CCar::SolveTrackDrive(Spins, Inverse, Reaction, Speeds, 0.f) ||
		std::abs(Speeds[0] - 4.f) > EPS || std::abs(Speeds[1] + 3.f) > EPS)
	{
		return false;
	}

	// Brake either side, including reverse. A slower inside belt must
	// not be accelerated up to the cap by the brake.
	const auto CheckBrake = [&](float Brake, float Left, float Right, float Factor = 1.f, float Delta = 0.f, float Scale = 1.f)
	{
		Spins = Wheels;
		return CCar::SolveTrackDrive(Spins, Inverse, Reaction, Speeds, Brake, Factor, Delta, Scale) &&
			std::abs(Speeds[0] - Left) < EPS && std::abs(Speeds[1] - Right) < EPS;
	};
	if (!CheckBrake(CarTrackPivot::Targets(1.f, PivotLimit, 4.f).Brake, 4.f, 0.f) ||
		!CheckBrake(CarTrackPivot::Targets(1.f, PivotLimit, -4.f).Brake, 0.f, -3.f) ||
		!CheckBrake(CarTrackPivot::Targets(1.f, PivotLimit, 0.f).Brake, 4.f, -3.f))
	{
		return false;
	}
	// Preserve the turn through brake take-up, then release even a saturated speed delta at rest.
	if (!CheckBrake(0.5f, 4.f, -2.f, 1.f, 0.f, TrackBrakeBlend(3.f)) ||
		!CheckBrake(1.f, 4.f, -2.f, 0.f, 6.f, TrackBrakeBlend(0.25f)) ||
		!CheckBrake(1.f, 4.f, -3.f, 0.f, 6.f, TrackBrakeBlend(0.f)) ||
		!CheckBrake(0.1f, 4.f, -3.f) || !CheckBrake(0.5f, 4.f, -2.f) ||
		!CheckBrake(-0.5f, 1.5f, -3.f) || !CheckBrake(1.f, 4.f, 0.f) || !CheckBrake(-1.f, 0.f, -3.f) ||
		!CheckBrake(-1.f, 4.f, -3.f, 0.f, 0.f) || !CheckBrake(-1.f, 2.f, -3.f, 0.f, 1.f) ||
		!CheckBrake(1.f, 4.f, -2.f, 0.25f, 1.f) || !CheckBrake(0.5f, 4.f, -1.5f, 0.5f, 3.f) ||
		!CheckBrake(-0.25f, 1.5f, -3.f, 0.f, 6.f) || !CheckBrake(-0.5f, 0.f, -3.f, 0.f, 6.f) ||
		!CheckBrake(-1.f, 0.f, -3.f, 0.5f, 2.f) || CCar::TrackBrakeFraction(-1.f, 0.f, 1.f, 0.f) != -1.f)
	{
		return false;
	}

	// A free chassis and a tilted roller must conserve angular momentum.
	Wheels[1] = MakeSpin(0, 0.25f, 0.5f, 20.f, {0.8f, 0.6f, 0.f});
	Inverse.i.x = 0.1f;
	Inverse.j.y = 0.05f;
	Inverse.k.z = 0.025f;
	for (const float Brake : {0.f, 0.7f, -1.f})
	{
		Spins = Wheels;
		if (!CCar::SolveTrackDrive(Spins, Inverse, Reaction, Speeds, Brake))
		{
			return false;
		}
		Fvector Balance{10.f * Reaction.x, 20.f * Reaction.y, 40.f * Reaction.z};
		float EnergyChange = Reaction.dotproduct(Balance);
		for (size_t I = 0; I < Spins.size(); ++I)
		{
			const auto& Spin = Spins[I];
			const float Rate = Spin.Axis.dotproduct(Spin.Angular) - Spin.Axis.dotproduct(Reaction);
			if (std::abs(Rate * Spin.Radius - Speeds[Spin.Side]) > EPS)
			{
				return false;
			}
			Balance.mad(Spin.Angular, Spin.Inertia).mad(Wheels[I].Angular, -Spin.Inertia);
			EnergyChange += Spin.Inertia * (Spin.Angular.square_magnitude() - Wheels[I].Angular.square_magnitude());
		}
		if (Balance.square_magnitude() >= EPS * EPS || EnergyChange >= 0.f)
		{
			return false;
		}
	}
	return true;
}
#endif

bool CCar::SynchronizeTracks(float Step)
{
	if (!m_pPhysicsShell || !m_pPhysicsShell->isEnabled() || Step <= 0.f)
	{
		return false;
	}

	TrackSpins.clear();
	CPhysicsElement* Chassis = nullptr;
	Fvector ChassisAngular{0.f, 0.f, 0.f};
	for (const auto& Wheel : m_driving_wheels)
	{
		CPhysicsJoint* Joint = Wheel.pwheel->joint;
		if (Wheel.TrackSide == 0.f || !Joint || !Joint->bActive || !Joint->HasNativeJoint() || !Joint->IsWheelJoint())
		{
			continue;
		}
		CPhysicsElement* Parent = Joint->PFirst_element();
		CPhysicsElement* Element = Joint->PSecond_element();
		if (!Parent || !Parent->HasBody() || !Element || !Element->HasBody() || !Element->isEnabled() || Element->isFixed())
		{
			continue;
		}
		if (!Chassis)
		{
			Chassis = Parent;
			Chassis->get_AngularVel(ChassisAngular);
		}
		if (Parent != Chassis)
		{
			return false;
		}

		STrackSpin Spin{};
		Spin.Element = Element;
		Spin.Side = Wheel.TrackSide < 0.f ? 0 : 1;
		Spin.Radius = Wheel.BeltRadius();
		Joint->GetAxisDirDynamic(1, Spin.Axis);
		if (!(Spin.Radius > EPS) || !safe_normalize(Spin.Axis))
		{
			return false;
		}
		// GetAxisAngleRate uses parent minus wheel. Orient the physical
		// wheel axis so positive relative spin always drives the car forward.
		Spin.Axis.mul(-Wheel.pos_fvd);
		Element->get_AngularVel(Spin.Angular);
		Spin.Rate = Spin.Axis.dotproduct(Spin.Angular) - Spin.Axis.dotproduct(ChassisAngular);
		Spin.Response = Element->AngularImpulseResponse(Spin.Axis);
		const float InverseSpinInertia = Spin.Axis.dotproduct(Spin.Response);
		if (!(InverseSpinInertia > EPS_S))
		{
			return false;
		}
		Spin.Inertia = 1.f / InverseSpinInertia;
		TrackSpins.push_back(Spin);
	}
	if (!Chassis || !Chassis->isEnabled())
	{
		return false;
	}
	Fmatrix InverseInertia;
	InverseInertia.identity();
	InverseInertia.i = Chassis->AngularImpulseResponse({1.f, 0.f, 0.f});
	InverseInertia.j = Chassis->AngularImpulseResponse({0.f, 1.f, 0.f});
	InverseInertia.k = Chassis->AngularImpulseResponse({0.f, 0.f, 1.f});
	Fvector Reaction;
	const bool Pivot = IsTrackPivot();
	const float ForwardSpeed = Pivot ? GetVelocity().dotproduct(XFORM().k) : 0.f;
	const float Brake = Pivot ? CarTrackPivot::Targets(TrackPivotInput, TrackPivotSpeed, ForwardSpeed).Brake : TrackBrakeInput();
	// Keep the turn while service pressure builds. The unilateral limit only
	// removes excess speed left after the wheel brakes have acted.
	const float SteeringScale = !Pivot && b_breaks && Brake != 0.f ? TrackBrakeBlend(GetVelocity().dotproduct(XFORM().k)) : 1.f;
	if (!SolveTrackDrive(TrackSpins, InverseInertia, Reaction, TrackSpeeds, Brake, Pivot ? 1.f : TrackTurnFactor, Pivot ? 0.f : TrackTurnSpeedDelta, SteeringScale))
	{
		return false;
	}

	// PhDataUpdate follows integration. Correct the spin already accumulated
	// this step as well, or unloaded rollers keep gaining phase under power.
	for (const auto& Spin : TrackSpins)
	{
		Spin.Element->set_AngularVel(Spin.Angular);
		const float Correction = Step * (TrackSpeeds[Spin.Side] / Spin.Radius - Spin.Rate);
		if (std::abs(Correction) > EPS_S)
		{
			Spin.Element->RotateBody(Spin.Axis, Correction);
		}
	}
	ChassisAngular.add(Reaction);
	// During counter-rotation the unilateral brake is off but the force couple
	// still acts. Select the outside belt according to the direction of travel.
	const float AssistSide = Pivot ? (ForwardSpeed < 0.f ? -TrackPivotInput : TrackPivotInput) : Brake;
	if (TrackTurnAssist && AssistSide != 0.f && TrackGauge > EPS_L)
	{
		AssistTrackTurn(*Chassis, ChassisAngular, AssistSide, Step);
	}
	Chassis->set_AngularVel(ChassisAngular);
	return true;
}

void CCar::BindTracks(IKinematics& Model, CInifile& Ini)
{
	if (!Ini.line_exist("car_definition", "tracks"))
	{
		return;
	}

	const char* Sections = Ini.r_string("car_definition", "tracks");
	const int Count = Sections ? _GetItemCount(Sections) : 0;
	for (int Index = 0; Index < Count; ++Index)
	{
		string128 Section;
		_GetItem(Sections, Index, Section);
		if (!Ini.section_exist(Section) || !Ini.line_exist(Section, "drive_wheel") || !Ini.line_exist(Section, "wheels"))
		{
			Msg("! [car_tracks] Missing track definition, drive_wheel or wheels in [%s]", Section);
			continue;
		}

		auto Track = xr_make_unique<SVisualTrack>();
		Track->Model = &Model;
		Track->Root = Model.LL_BoneID(Section);
		const char* DriveName = Ini.r_string(Section, "drive_wheel");
		Track->Drive = DriveName ? Model.LL_BoneID(DriveName) : BI_NONE;
		Track->Offset = Ini.read_if_exists<float>(Section, "offset", 0.f);
		const s32 Teeth = Ini.read_if_exists<s32>(Section, "drive_teeth", 0);
		const s32 PerBone = Ini.read_if_exists<s32>(Section, "links_per_bone", 1);
		const float Phase = Ini.read_if_exists<float>(Section, "drive_phase", 0.f);
		if (!_valid(Track->Offset) || !_valid(Phase) || PerBone < 1 || (Teeth != 0 && Teeth <= 2. * PerBone))
		{
			Msg("! [car_tracks] Invalid pitch, phase or offset in [%s]", Section);
			continue;
		}

		// Track bones are visual only. Never replace a physics or instrument callback.
		const auto Available = [&](u16 Id)
		{
			return Id < bones_bind_forms.size() && Model.LL_GetData(Id).shape.type == SBoneShape::stNone &&
				!Model.LL_GetBoneInstance(Id).callback();
		};
		if (!Available(Track->Root))
		{
			Msg("! [car_tracks] Invalid or occupied root [%s]", Section);
			continue;
		}

		const char* Names = Ini.r_string(Section, "wheels");
		const int WheelCount = Names ? _GetItemCount(Names) : 0;
		for (int W = 0; W < WheelCount; ++W)
		{
			string128 Name;
			_GetItem(Names, W, Name);
			const u16 Id = Model.LL_BoneID(Name);
			auto It = m_wheels_map.find(Id);
			const bool Sprocket = Teeth > 0 && Id == Track->Drive;
			if (It == m_wheels_map.end() || (!Sprocket && !(It->second.radius + Track->Offset > EPS_L)))
			{
				Msg("! [car_tracks] Invalid wheel or offset [%s] %s", Section, Name);
				Track->Rollers.clear();
				break;
			}
			const auto& Shape = Model.LL_GetData(Id).shape;
			Fvector Center{0.f, 0.f, 0.f};
			if (Shape.type == SBoneShape::stCylinder)
			{
				Center = Shape.cylinder.m_center;
			}
			else if (Shape.type == SBoneShape::stSphere)
			{
				Center = Shape.sphere.P;
			}
			Track->Rollers.push_back({&It->second, Center, Fvector{0.f, 0.f, 0.f}, 0.f});
		}
		const auto DriveIt = std::find_if(Track->Rollers.begin(), Track->Rollers.end(),
			[&](const SVisualTrack::Roller& Item) { return Item.Wheel->bone_id == Track->Drive; });
		if (Track->Rollers.size() < 2 || DriveIt == Track->Rollers.end())
		{
			Msg("! [car_tracks] Need at least two wheels including drive_wheel in [%s]", Section);
			continue;
		}
		Track->DriveIndex = size_t(DriveIt - Track->Rollers.begin());

		// The OGF order can differ from the pin order. Each numbered child starts
		// at the trailing pin of a link authored along model +Z, teeth towards +Y.
		const size_t LinkCount = Model.LL_GetData(Track->Root).children.size();
		Track->Links.reserve(LinkCount);
		for (u32 LinkIndex = 0; LinkIndex < LinkCount; ++LinkIndex)
		{
			string256 Name;
			xr_sprintf(Name, "%s_%u", Section, LinkIndex + 1);
			const u16 Id = Model.LL_BoneID(Name);
			if (!Available(Id) || Model.LL_GetData(Id).GetParentID() != Track->Root)
			{
				break;
			}
			Fmatrix Rotation = bones_bind_forms[Id];
			Rotation.c.set(0.f, 0.f, 0.f);
			Track->Links.push_back({Id, Rotation, bones_bind_forms[Id]});
		}
		if (LinkCount < 3 || Track->Links.size() != LinkCount)
		{
			Msg("! [car_tracks] Expected free numbered children %s_1 through %s_%u", Section, Section, u32(LinkCount));
			continue;
		}

		const Fvector& First = bones_bind_forms[Track->Links.front().Bone].c;
		const Fvector& Last = bones_bind_forms[Track->Links.back().Bone].c;
		Track->Lateral = First.x;
		Track->Pitch = (Last.z - First.z) / float(LinkCount - 1);
		bool Straight = _valid(Track->Pitch) && Track->Pitch > EPS_L;
		for (size_t I = 0; Straight && I < LinkCount; ++I)
		{
			Fvector Expected = First;
			Expected.z += float(I) * Track->Pitch;
			Straight = Expected.distance_to_sqr(bones_bind_forms[Track->Links[I].Bone].c) < 0.002f * 0.002f;
		}
		if (!Straight)
		{
			Msg("! [car_tracks] Expected a straight strip with uniform pitch in ascending +Z order in [%s]", Section);
			continue;
		}

		const Fmatrix& Bind = bones_bind_forms[Track->Drive];
		Track->BindI = Bind.i;
		Track->BindJ = Bind.j;
		if (Teeth > 0)
		{
			const float ShoePitch = Track->Pitch / float(PerBone);
			Track->ToothRadius = ShoePitch / (2.f * std::sin(PI / float(Teeth)));
			Track->BonesPerTurn = double(Teeth) / PerBone;
			Track->BoneAngle = float(2. * PI / Track->BonesPerTurn);
			Track->Travel = std::fmod(double(Phase) * Teeth / (360. * PerBone), double(LinkCount));

			float MeanZ = 0.f;
			for (const auto& Item : Track->Rollers)
			{
				MeanZ += bones_bind_forms[Item.Wheel->bone_id].c.z;
			}
			Track->DriveSide = Bind.c.z < MeanZ / float(Track->Rollers.size()) ? -1.f : 1.f;
		}
		Track->Freedom.resize(LinkCount, 1.f);
		Track->Pins.resize(LinkCount);
		Track->NextPins.resize(LinkCount);
		Model.LL_GetBoneInstance(Track->Root).set_callback(bctCustom, SVisualTrack::UpdateRoot, Track.get());
		for (auto& Link : Track->Links)
		{
			Model.LL_GetBoneInstance(Link.Bone).set_callback(bctCustom, SVisualTrack::UpdateLink, &Link, true);
		}
		VisualTracks.push_back(std::move(Track));
	}
}

void CCar::UnbindTracks(IKinematics* Model)
{
	if (Model)
	{
		const auto Reset = [Model](u16 Id, const void* Param)
		{
			if (Id < Model->LL_BoneCount() && Model->LL_GetBoneInstance(Id).callback_param() == Param)
			{
				Model->LL_GetBoneInstance(Id).reset_callback();
			}
		};
		for (const auto& Track : VisualTracks)
		{
			Reset(Track->Root, Track.get());
			for (const auto& Link : Track->Links)
			{
				Reset(Link.Bone, &Link);
			}
		}
	}
	VisualTracks.clear();
}

void _BCL CCar::SVisualTrack::UpdateRoot(CBoneInstance* Bone)
{
	static_cast<SVisualTrack*>(Bone->callback_param())->Update();
}

void _BCL CCar::SVisualTrack::UpdateLink(CBoneInstance* Bone)
{
	Bone->mTransform.set(static_cast<Link*>(Bone->callback_param())->Pose);
}

void CCar::SVisualTrack::Update()
{
	// Use the interpolated wheel pose, not render delta time. Extra bone passes
	// at the same pose cannot advance the belt, and reversing changes its sign.
	bool Dirty = Path.empty();
	float DriveRadius = 0.f;
	for (Roller& Item : Rollers)
	{
		const Fmatrix& Pose = Model->LL_GetTransform(Item.Wheel->bone_id);
		Fvector Center;
		Pose.transform_tiny(Center, Item.LocalCenter);
		Center.x = 0.f;
		const float Radius = Item.Wheel->bone_id == Drive && ToothRadius > 0.f ? ToothRadius : std::max(EPS_L, Item.Wheel->radius + Offset);
		if (Item.Center.distance_to_sqr(Center) > 0.00025f * 0.00025f || Item.Radius != Radius)
		{
			Item.Center = Center;
			Item.Radius = Radius;
			Dirty = true;
		}
		if (Item.Wheel->bone_id == Drive)
		{
			DriveRadius = Item.Wheel->radius;
		}
	}

	const Fmatrix& WheelPose = Model->LL_GetTransform(Drive);
	const float Sin = (BindI.y * WheelPose.i.z - BindI.z * WheelPose.i.y) +
		(BindJ.y * WheelPose.j.z - BindJ.z * WheelPose.j.y);
	const float Cos = (BindI.y * WheelPose.i.y + BindI.z * WheelPose.i.z) +
		(BindJ.y * WheelPose.j.y + BindJ.z * WheelPose.j.z);
	const double Turns = std::atan2(Sin, Cos) / (2. * PI);
	const double Delta = std::remainder(Turns - PreviousTurns, 1.);
	PreviousTurns = Turns;
	if (!Dirty && Delta == 0.)
	{
		return;
	}
	if (Dirty)
	{
		RebuildPath();
		if (ToothRadius > 0.f)
		{
			FindDriveWrap();
		}
	}
	if (Distances.empty() || !(Distances.back() > EPS_L))
	{
		return;
	}
	// Travel is measured in authored bone intervals. A toothed sprocket
	// advances one shoe per tooth regardless of suspension travel or stretch.
	const double Count = double(Links.size());
	const double Advance = Delta * (BonesPerTurn > 0. ? BonesPerTurn : 2. * PI * DriveRadius * Count / Distances.back());
	Travel = std::fmod(Travel - Advance, Count);
	PlaceLinks();
}

void CCar::SVisualTrack::RebuildPath()
{
	PROF_EVENT("Car.TrackRebuildPath");
	// Lower hull of all wheels, including the end wheels. A raised road wheel
	// can lose contact with the belt instead of pulling it off the ground.
	static const auto UnitCircle = []
	{
		std::array<Fvector, 48> Points;
		for (size_t I = 0; I < Points.size(); ++I)
		{
			const float Angle = 2.f * PI * float(I) / float(Points.size());
			Points[I].set(0.f, std::sin(Angle), std::cos(Angle));
		}
		return Points;
	}();
	Samples.clear();
	Samples.reserve(Rollers.size() * UnitCircle.size());
	for (const Roller& Item : Rollers)
	{
		for (const Fvector& Unit : UnitCircle)
		{
			Fvector Point;
			Point.mad(Item.Center, Unit, Item.Radius);
			Samples.push_back(Point);
		}
	}
	std::sort(Samples.begin(), Samples.end(), [](const Fvector& A, const Fvector& B)
	{
		return A.z == B.z ? A.y < B.y : A.z < B.z;
	});

	// In (z, y - sag*z*z) space a hanging parabola is a straight line.
	// Its upper hull finds the actual contact points even if a roller is
	// below the taut span. The expanded cross product avoids large squares.
	const auto Push = [this](const Fvector& P, float Sag)
	{
		while (Hull.size() >= 2)
		{
			const Fvector& A = Hull[Hull.size() - 2];
			const Fvector& B = Hull.back();
			const float AB = B.z - A.z;
			const float BP = P.z - B.z;
			if (AB * (P.y - B.y) - BP * (B.y - A.y) > Sag * AB * BP * (P.z - A.z))
			{
				break;
			}
			Hull.pop_back();
		}
		Hull.push_back(P);
	};

	Hull.clear();
	for (const Fvector& Sample : Samples)
	{
		Push(Sample, 0.f);
	}
	Path.assign(Hull.begin(), Hull.end());
	Distances.resize(Path.size());
	Distances[0] = 0.f;
	for (size_t I = 1; I < Path.size(); ++I)
	{
		Distances[I] = Distances[I - 1] + Path[I].distance_to(Path[I - 1]);
	}

	const auto BuildReturn = [this, &Push, LowerCount = Path.size()](float Sag)
	{
		Hull.clear();
		for (auto It = Samples.rbegin(); It != Samples.rend(); ++It)
		{
			Push(*It, Sag);
		}
		Path.resize(LowerCount);
		Distances.resize(LowerCount);
		for (size_t I = 1; I < Hull.size(); ++I)
		{
			const Fvector& A = Hull[I - 1];
			const Fvector& B = Hull[I];
			const float Span = B.z - A.z;
			const int Parts = Sag > 0.f ? std::clamp(int(std::ceil(std::abs(Span) * 24.f)), 1, 128) : 1;
			for (int Part = 1; Part <= Parts; ++Part)
			{
				const float T = float(Part) / float(Parts);
				Fvector Point;
				Point.lerp(A, B, T);
				Point.y -= Sag * Span * Span * T * (1.f - T);
				const float Length = Path.back().distance_to(Point);
				if (Length > EPS_S)
				{
					Path.push_back(Point);
					Distances.push_back(Distances.back() + Length);
				}
			}
		}
		return Distances.back();
	};

	const float RestLength = Pitch * float(Links.size());
	if (BuildReturn(0.f) < RestLength)
	{
		// Cap the curvature for a strip too long to fit between the rollers.
		float Low = 0.f;
		float High = 2.f / Pitch;
		for (int Iteration = 0; Iteration < 12; ++Iteration)
		{
			const float Mid = (Low + High) * 0.5f;
			const float Length = BuildReturn(Mid);
			if (std::abs(Length - RestLength) < 0.0005f)
			{
				break;
			}
			if (Length < RestLength)
			{
				Low = Mid;
			}
			else
			{
				High = Mid;
			}
		}
	}
}

void CCar::SVisualTrack::FindDriveWrap()
{
	// Locate the continuous arc around the outward extremity of the sprocket.
	// Path repeats its first vertex, so the rear arc crosses the array seam.
	WrapStart = WrapEnd = WrapDistance = 0.f;
	FreeLength = Distances.back();
	const Fvector& Center = Rollers[DriveIndex].Center;
	const size_t N = Path.size() - 1;
	const auto OnCircle = [&](size_t I)
	{
		return std::abs(Path[I].distance_to(Center) - ToothRadius) < 0.0001f;
	};
	size_t Anchor = 0;
	for (size_t I = 1; I < N; ++I)
	{
		if (DriveSide * Path[I].z > DriveSide * Path[Anchor].z)
		{
			Anchor = I;
		}
	}
	if (!OnCircle(Anchor))
	{
		return;
	}

	size_t First = Anchor;
	size_t Last = Anchor;
	while ((First + N - 1) % N != Last && OnCircle((First + N - 1) % N))
	{
		First = (First + N - 1) % N;
	}
	while ((Last + 1) % N != First && OnCircle((Last + 1) % N))
	{
		Last = (Last + 1) % N;
	}
	if (First == Last)
	{
		return;
	}
	const auto Arc = [&](size_t I)
	{
		return std::atan2(DriveSide * (Path[I].y - Center.y), DriveSide * (Path[I].z - Center.z)) / BoneAngle;
	};
	const float Start = Arc(First);
	const float End = Arc(Last);
	if (Start <= 0.f && End >= 0.f && End - Start < float(Links.size()))
	{
		WrapStart = Start;
		WrapEnd = End;
		WrapDistance = Distances[Last];
		FreeLength = Distances[First] - Distances[Last];
		if (FreeLength < 0.f)
		{
			FreeLength += Distances.back();
		}
	}
}

void CCar::SVisualTrack::PlaceLinks()
{
	PROF_EVENT("Car.TrackPlaceLinks");
	const size_t Count = Links.size();
	const float Length = Distances.back();
	const float Wrap = WrapEnd - WrapStart;
	const float FreeCount = float(Count) - Wrap;
	const float Spacing = (Wrap > 0.f ? FreeLength : Length) / FreeCount;
	for (size_t I = 0; I < Count; ++I)
	{
		// Measure from the last engaged pin towards the free run. Keep the
		// angular pitch fixed on the sprocket and absorb all slack elsewhere.
		double Position = std::fmod(Travel + double(I) - WrapEnd, double(Count));
		if (Position < 0.)
		{
			Position += double(Count);
		}
		const float S = float(Position);
		if (Wrap > 0.f && S >= FreeCount)
		{
			const float Angle = (S - FreeCount + WrapStart) * BoneAngle;
			Pins[I] = Rollers[DriveIndex].Center;
			Pins[I].y += DriveSide * ToothRadius * std::sin(Angle);
			Pins[I].z += DriveSide * ToothRadius * std::cos(Angle);
			Freedom[I] = 0.f;
			continue;
		}
		// Fade the relaxation in over one bone at both tangencies.
		Freedom[I] = Wrap > 0.f ? std::min({1.f, S, FreeCount - S}) : 1.f;
		const float Distance = std::fmod(WrapDistance + S * Spacing, Length);
		const auto Next = std::upper_bound(Distances.begin(), Distances.end(), Distance);
		const size_t Index = size_t(Next - Distances.begin());
		const float T = (Distance - Distances[Index - 1]) / (Distances[Index] - Distances[Index - 1]);
		Pins[I].lerp(Path[Index - 1], Path[Index], T);
	}

	// A straight chord between two samples cuts through the wheel on tight
	// turns. Relax shared pins against both the pitch and the actual circles.
	// Apply both neighbours' corrections at once so the first pin behaves
	// exactly like every other pin. Finish by resolving wheel contact alone.
	const float DriveChord = ToothRadius * std::cos(BoneAngle * 0.5f);
	constexpr int PitchPasses = 12;
	for (int Pass = 0; Pass < PitchPasses + 2; ++Pass)
	{
		NextPins = Pins;
		for (size_t I = 0; I < Count; ++I)
		{
			const size_t J = (I + 1) % Count;
			// Neither endpoint can move on the engaged part of the sprocket.
			if (Freedom[I] == 0.f && Freedom[J] == 0.f)
			{
				continue;
			}
			Fvector A = Pins[I];
			Fvector B = Pins[J];
			Fvector Edge;
			if (Pass < PitchPasses)
			{
				Edge.sub(B, A);
				const float Size = Edge.magnitude();
				if (Size > EPS_L)
				{
					const float Adjustment = 0.5f * (Size - Spacing) / Size;
					A.mad(Edge, Adjustment);
					B.mad(Edge, -Adjustment);
				}
			}
			for (const Roller& Item : Rollers)
			{
				// The chord between two engaged pins lies inside the pitch circle.
				const float Radius = Item.Wheel->bone_id == Drive && Wrap > 0.f ? DriveChord : Item.Radius;
				if (Item.Center.z < std::min(A.z, B.z) - Radius || Item.Center.z > std::max(A.z, B.z) + Radius ||
					Item.Center.y < std::min(A.y, B.y) - Radius || Item.Center.y > std::max(A.y, B.y) + Radius)
				{
					continue;
				}
				Edge.sub(B, A);
				Fvector Delta;
				Delta.sub(A, Item.Center);
				const float T = std::clamp(-Delta.dotproduct(Edge) / std::max(Edge.square_magnitude(), EPS_S), 0.f, 1.f);
				Delta.mad(Edge, T);
				const float Squared = Delta.square_magnitude();
				if (Squared >= Radius * Radius || Squared <= EPS_S * EPS_S)
				{
					continue;
				}
				const float U = 1.f - T;
				const float Correction = (Radius / std::sqrt(Squared) - 1.f) / (U * U + T * T);
				A.mad(Delta, U * Correction);
				B.mad(Delta, T * Correction);
			}
			NextPins[I].mad(A.sub(Pins[I]), 0.65f * Freedom[I]);
			NextPins[J].mad(B.sub(Pins[J]), 0.65f * Freedom[J]);
		}
		Pins.swap(NextPins);
	}

	for (size_t I = 0; I < Count; ++I)
	{
		Fmatrix Frame;
		Frame.identity();
		Frame.c.set(Pins[I]);
		Frame.c.x = Lateral;
		Frame.k.sub(Pins[(I + 1) % Count], Pins[I]);
		const float Size = Frame.k.magnitude();
		if (Size <= EPS_L)
		{
			continue;
		}
		Frame.j.set(0.f, Frame.k.z / Size, -Frame.k.y / Size);
		// Only stretch in the travel direction. Both ends land on shared pins.
		Frame.k.mul(1.f / Pitch);
		Links[I].Pose.mul_43(Frame, Links[I].BindRotation);
	}
}
