SELFTEST(vehicle_visual_interpolation, false)
{
	CarSteeringHistory History;
	SELFTEST_CHECK(History.Evaluate(0.5f) == 0.f, "an unsampled visual starts neutral");
	History.Reset(-0.5f, 10, 0.02f);
	History.Push(0.5f, 11, 0.02f);
	for (const float Factor : {0.f, 0.1f, 0.25f, 0.5f, 0.75f, 1.f})
	{
		const float Expected = Factor - 0.5f;
		SELFTEST_CHECK(fsimilar(History.Evaluate(Factor), Expected), "steering must interpolate on frames without a physics step");
		SELFTEST_CHECK(fsimilar(History.Evaluate(Factor), Expected), "repeated visual reads must not advance steering");
	}
	SELFTEST_CHECK(History.Evaluate(-1.f) == -0.5f && History.Evaluate(2.f) == 0.5f, "interpolation must not extrapolate");
	History.Push(0.75f, 11, 0.02f);
	SELFTEST_CHECK(History.Evaluate(0.f) == -0.5f && History.Evaluate(1.f) == 0.75f, "resampling one physics step must preserve the previous sample");
	History.Push(0.25f, 12, 0.02f);
	History.Push(-0.25f, 13, 0.02f);
	SELFTEST_CHECK(fsimilar(History.Evaluate(0.5f), 0.f), "multiple physics steps must retain only the last interval");
	History.Push(-0.4f, 20, 0.02f);
	SELFTEST_CHECK(History.Evaluate(0.f) == -0.4f && History.Evaluate(1.f) == -0.4f, "a sampling gap must not blend stale poses");
	History.Push(0.4f, 21, 0.01f);
	SELFTEST_CHECK(History.Evaluate(0.f) == 0.4f, "changing physics frequency must reset the sampling interval");
	History.Reset(0.1f, 21, 0.01f);
	SELFTEST_CHECK(History.Evaluate(0.f) == 0.1f && History.Evaluate(1.f) == 0.1f, "load and teleport must snap both samples");
	for (const int Fps : {30, 60, 144, 240})
	{
		float Value = 0.f;
		for (int Frame = 0; Frame < Fps; ++Frame)
		{
			Value = CarVisualInterpolation::Approach(Value, 1.f, 6.f, 1.f / float(Fps));
		}
		SELFTEST_CHECK(fsimilar(Value, CarVisualInterpolation::Approach(0.f, 1.f, 6.f, 1.f), EPS_L), "gauge damping must not depend on render frequency");
	}
	SELFTEST_CHECK(CarVisualInterpolation::Approach(0.3f, 1.f, 15.f, 0.f) == 0.3f, "a paused gauge must not move");
	SELFTEST_CHECK(CarVisualInterpolation::Approach(0.f, 1.f, 15.f, 2.f) <= 1.f, "a long frame must not overshoot");
	return true;
}
