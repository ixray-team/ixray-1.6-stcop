bool ValidateWheelContactForTest()
{
	const Fvector Axle(1.f, 0.f, 0.f);
	const Fvector Road(0.f, 1.f, 0.f);
	const Fvector Edge(0.f, 0.8f, -0.6f);
	const Fvector Wall(0.f, 0.f, -1.f);
	IKinematics::TireContacts Contacts{};
	float Depths[2] = { -1.f, -1.f };
	auto Select = [&](const Fvector& Normal, float Depth)
	{
		return SelectTirePlane(Contacts, Depths, Axle, Normal, Depth);
	};
	if (Select(Road, 0.02f) != 0 || Select(Wall, 0.01f) != 0 || Select(Axle, 0.1f) != -1)
	{
		return false;
	}
	Contacts.Planes[0].Normal = Road;
	Depths[0] = 0.02f;
	if (Select(Edge, 0.01f) != 1 || Select(Wall, 0.01f) != 1 ||
		Select({ 0.f, 0.995f, -0.099875f }, 0.01f) != -1 || Select(Road, 0.03f) != 0)
	{
		return false;
	}
	Contacts.Planes[1].Normal = Edge;
	Depths[1] = 0.01f;
	if (Select(Wall, 0.03f) != 1 || Select(Edge, 0.005f) != -1 || Select(Road, -0.01f) != -1)
	{
		return false;
	}

	const float Partial = LockedWheelGrip(20.f, 16.f, 1.f, 0.2f);
	if (!(Partial > 0.70f && Partial < 0.72f) ||
		std::abs(LockedWheelGrip(20.f, 0.f, 1.f, 0.4f) - 0.4f) > 1.e-5f ||
		LockedWheelGrip(20.f, 0.f, 0.8f, 1.f) != 0.8f ||
		LockedWheelGrip(20.f, 0.f, 1.f, 0.f) > 1.e-5f ||
		LockedWheelGrip(20.f, 16.f, 0.5f, 0.2f) != 0.5f ||
		LockedWheelGrip(20.f, 25.f, 1.f, 0.2f) != 1.f ||
		LockedWheelGrip(0.01f, 0.f, 1.f, 0.2f) != 1.f)
	{
		return false;
	}

	for (float Step : { 0.02f, 0.01f })
	{
		constexpr float Stiffness = 38400000.f;
		constexpr float Damping = 800000.f;
		dContact Base{};
		Base.surface.soft_cfm = 1.f / (Step * Stiffness + Damping);
		Base.surface.soft_erp = Step * Stiffness * Base.surface.soft_cfm;
		auto Scale = [&](float SpringFactor, float DampingFactor, bool Independent, bool Broken = false)
		{
			dContact Native = Base;
			CPHContact Contact(Native);
			ScaleWheelContact(Contact, SpringFactor, DampingFactor, Independent, Broken);
			return Native.surface;
		};

		// Different factors must change the two physical quantities independently.
		const auto Scaled = Scale(0.5f, 2.f, true);
		const float ExpectedCfm = 1.f / (Step * Stiffness * 0.5f + Damping * 2.f);
		const float ExpectedErp = Step * Stiffness * 0.5f * ExpectedCfm;
		if (!(std::abs(Scaled.soft_cfm / ExpectedCfm - 1.f) < 1.e-5f && std::abs(Scaled.soft_erp - ExpectedErp) < 1.e-5f))
		{
			return false;
		}

		for (float OldDamping : { 0.15f, 0.2f, 0.25f })
		{
			const auto Legacy = Scale(1.f, OldDamping, false);
			const float Factor = OldDamping * OldDamping;
			const auto Migrated = Scale(Factor, Factor, true);
			if (!(Legacy.soft_erp == Base.surface.soft_erp && std::abs(Migrated.soft_erp - Legacy.soft_erp) < 1.e-5f &&
				std::abs(Migrated.soft_cfm / Legacy.soft_cfm - 1.f) < 2.e-5f))
			{
				return false;
			}
		}
		for (bool Independent : { false, true })
		{
			const float SpringFactor = Independent ? 0.04f : 1.f;
			const float DampingFactor = Independent ? 0.04f : 0.2f;
			const auto Intact = Scale(SpringFactor, DampingFactor, Independent);
			const auto Broken = Scale(SpringFactor, DampingFactor, Independent, true);
			const float Ratio = Intact.soft_cfm / Broken.soft_cfm;
			const float SpringRatio = Ratio * Broken.soft_erp / Intact.soft_erp;
			const float DampingRatio = Ratio * (1.f - Broken.soft_erp) / (1.f - Intact.soft_erp);
			if (!(std::abs(SpringRatio - 10.f) < 1.e-4f && std::abs(DampingRatio - 1.f) < 1.e-4f))
			{
				return false;
			}
		}
		const auto Invalid = Scale(0.f, 0.f, true);
		if (Invalid.soft_cfm != Base.surface.soft_cfm || Invalid.soft_erp != Base.surface.soft_erp)
		{
			return false;
		}
	}
	return true;
}
