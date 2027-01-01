bool ValidateEngineDoorsForTest()
{
	using namespace CarEngineDoor;
	const float Fold = deg2rad(178.f);
	for (float Sign : { -1.f, 1.f })
	{
		const float Goal = Sign * Fold;
		const float Low = std::min(0.f, Goal);
		const float High = std::max(0.f, Goal);
		float Stop;
		if (Wrapped(Goal, Low, High, Stop) || !Wrapped(-Sign * deg2rad(179.f), Low, High, Stop) || Stop != Goal)
		{
			return false;
		}
		for (float Step : { 0.02f, 0.01f, 0.005f })
		{
			float Angle = 0.f;
			xr_optional<float> HeldAngle = 0.f;
			for (float Target : { Goal, 0.f })
			{
				for (int Index = 0; Index < 400; ++Index)
				{
					const float Speed = DriveSpeed(Angle, Target, 4.f, Step, HeldAngle);
					if (Speed == 0.f)
					{
						break;
					}
					if (std::abs(Speed) > 4.f || Speed * (Target - Angle) <= 0.f || std::abs(Speed * Step) > std::abs(Target - Angle))
					{
						return false;
					}
					HeldAngle.reset();
					Angle += Speed * Step;
				}
				if (std::abs(Angle - Target) > StopError)
				{
					return false;
				}

				// Loading or reaching either end must leave the drive off
				// even under a persistent load beyond the old restart threshold.
				HeldAngle = Target;
				for (float Drift : { -0.03f, -0.005f, 0.f, 0.005f, 0.03f })
				{
					if (DriveSpeed(Target + Drift, Target, 4.f, Step, HeldAngle) != 0.f)
					{
						return false;
					}
				}
			}
		}
	}

	// A folding leaf must keep its pivot coincident with the moving parent's.
	Fmatrix Parent, Bind;
	Parent.rotateY(0.7f);
	Parent.c.set(18.f, 3.f, -5.f);
	Bind.identity();
	Bind.c.set(0.1f, 0.f, -0.3f);
	const Fvector Pivot(0.04f, 0.f, -0.28f);
	const Fmatrix Leaf = LeafPose(Parent, Bind, Fvector(0.f, 1.f, 0.f), Pivot, Fold);
	Fvector ParentPivot, LeafPivot, Offset;
	Offset.sub(Pivot, Bind.c);
	Leaf.transform_tiny(LeafPivot, Offset);
	Parent.transform_tiny(ParentPivot, Pivot);
	return ParentPivot.similar(LeafPivot, 0.0001f);
}
