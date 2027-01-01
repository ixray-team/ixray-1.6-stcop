bool ValidateTrackSteeringForTest()
{
	using namespace CarTrackSteering;
	for (const float Side : {-1.f, 1.f})
	{
		for (const float Amount : {0.f, 0.25f, 0.5f, 0.7f, 1.f})
		{
			const float Inner = DriveTorque(100.f, Side, Side * Amount);
			const float Outer = DriveTorque(100.f, -Side, Side * Amount);
			// Equivalent expressions may round differently after reassociation.
			constexpr float TorqueTolerance = 2.f * 200.f * std::numeric_limits<float>::epsilon();
			if (std::abs(ServiceTorque(100.f, Side, Side * Amount) - Outer) > TorqueTolerance ||
				std::abs(ServiceTorque(100.f, -Side, Side * Amount) - Inner) > TorqueTolerance ||
				ServiceTorque(100.f, 0.f, Side * Amount) != 100.f ||
				std::abs(Inner - (100.f - 100.f * Amount)) > TorqueTolerance ||
				std::abs(Outer - (100.f + 100.f * Amount)) > TorqueTolerance ||
				DriveTorque(100.f, 0.f, Side * Amount) != 100.f)
			{
				Msg("! [selftest] track torque side=%g amount=%g inner=%.9g outer=%.9g", Side, Amount, Inner, Outer);
				return false;
			}
		}
	}
	for (const int Frequency : { 50, 100, 150 })
	{
		const float Step = 1.f / float(Frequency);
		for (const float Side : { -1.f, 1.f })
		{
			const float Held = Side * 0.75f;
			const float Entry = PivotEntry(Held, Side, 5.f, 1.f);
			if (Entry != Held || PivotEntry(Held, Side, -5.f, 1.f) != Held ||
				PivotEntry(Held, Side, 0.f, 1.f) != 0.f || PivotEntry(Held, -Side, 5.f, 1.f) != 0.f ||
				Advance(Entry, Side, Step, 1.5f) * Side < std::abs(Held))
			{
				Msg("! [selftest] track pivot entry hz=%d side=%g", Frequency, Side);
				return false;
			}
		}
		float Input = 0.f;
		for (int I = 0; I < Frequency / 5; ++I)
		{
			Input = Advance(Input, 1.f, Step, 0.5f);
		}
		if (std::abs(Input - 0.1f) > EPS)
		{
			Msg("! [selftest] track advance hz=%d input=%.9g", Frequency, Input);
			return false;
		}
		// Reversing the command first unwinds the current side at the release rate.
		if (Advance(Input, -1.f, Step, 0.5f) != Advance(Input, 0.f, Step, 0.5f))
		{
			Msg("! [selftest] track reversal hz=%d input=%.9g", Frequency, Input);
			return false;
		}
		for (int I = 0; I < Frequency / 5 + 1; ++I)
		{
			Input = Advance(Input, 0.f, Step, 0.5f);
		}
		if (Input != 0.f)
		{
			Msg("! [selftest] track release hz=%d input=%.9g", Frequency, Input);
			return false;
		}
		// The brake reaches its hold state on the first step at or after 0.53 s.
		const int LockStep = (Frequency * 53 + 99) / 100;
		for (int I = 1; I <= LockStep; ++I)
		{
			Input = Advance(Input, -1.f, Step, 1.f / 0.53f);
			if ((Input == -1.f) != (I == LockStep))
			{
				Msg("! [selftest] track lock hz=%d step=%d input=%.9g", Frequency, I, Input);
				return false;
			}
		}
	}

	// At 8 m/s of geared wheel speed and 4 m/s on the outside, a full inside
	// request moves 6.8 m/s to the outside: 1.2 m/s inside and 14.8 m/s
	// outside for either hinge orientation, gear direction and radius.
	for (const float Sign : { -1.f, 1.f })
	{
		for (const float Radius : { 0.25f, 0.5f })
		{
			const float Normal = Sign * 8.f / Radius;
			const float Inner = MotorTarget(Normal, Radius, 1.f, 4.f, 0.7f);
			const float Outer = MotorTarget(Normal, Radius, -1.f, 4.f, 0.7f);
			if (std::abs(Inner * Radius - Sign * 1.2f) > EPS ||
				std::abs(Outer * Radius - Sign * 14.8f) > EPS ||
				std::abs(std::abs(Inner * Radius) + std::abs(Outer * Radius) - 16.f) > EPS ||
				std::abs(MotorTarget(Normal, Radius, 0.5f, 4.f, 0.7f) * Radius - Sign * 4.6f) > EPS ||
				std::abs(MotorTarget(Normal, Radius, -0.5f, 4.f, 0.7f) * Radius - Sign * 11.4f) > EPS ||
				std::abs(MotorTarget(Normal, Radius, 1.f, 2.f, 0.7f) * Radius - Sign * 0.6f) > EPS ||
				std::abs(MotorTarget(Normal, Radius, 1.f, 20.f, 0.5f) * Radius - Sign * 4.f) > EPS ||
				MotorTarget(Normal, Radius, 0.f, 4.f, 0.7f) != Normal ||
				MotorTarget(Normal, 0.f, 1.f, 4.f, 0.7f) != Normal ||
				MotorTarget(Normal, Radius, 1.f, 4.f, 0.f) != Normal ||
				MotorTarget(Normal, Radius, 1.f, 4.f, 1.f) != 0.f ||
				MotorTarget(Normal, Radius, 1.f, 0.f, 0.7f) != 0.f)
			{
				Msg("! [selftest] track target normal=%g inner=%.9g outer=%.9g", Normal, Inner, Outer);
				return false;
			}
			// The first step from rest must not transfer the entire motor target.
			for (const float Side : { -1.f, 1.f })
			{
				const float Input = Advance(0.f, Side, 0.01f, 0.5f);
				const float Target = MotorTarget(Normal, Radius, Input, 0.f, 1.f);
				if (std::abs(Target / Normal - (1.f - Input)) > EPS || Advance(Input, 0.f, 0.01f, 0.5f) != 0.f)
				{
					Msg("! [selftest] track start normal=%g input=%.9g target=%.9g", Normal, Input, Target);
					return false;
				}
			}
		}
	}
	return true;
}
