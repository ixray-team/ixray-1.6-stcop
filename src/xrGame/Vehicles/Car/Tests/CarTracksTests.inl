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
