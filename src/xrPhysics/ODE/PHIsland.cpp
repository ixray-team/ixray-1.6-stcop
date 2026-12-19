#include "StdAfx.h"
#include "PHIsland.h"
#include "Physics.h"
#include "ph_valid_ode.h"

int CPHIsland::ExactIntegrationLimit() const
{
	// Eight wheels, two contacts each, doors and a turret can reach the
	// ordinary cutoff even at rest. Count all joints in the active island.
	constexpr int VehicleLimit = 48;
	return m_flags.HasVehicle() ? VehicleLimit : max_joint_allowed_for_exeact_integration;
}

bool CPHIsland::UsesExactIntegration() const
{
	return m_flags.is_exact_integration_prefeared() && nj < ExactIntegrationLimit();
}

#if defined(IXRAY_UNIT_TEST)
XRPHYSICS_API bool ValidateVehicleIntegrationForTest()
{
	CPHIsland Car{}, Other{}, Third{};
	Car.Init();
	Other.Init();
	Third.Init();
	Car.MarkVehicle();

	// Only the solver predicate sees synthetic counts. All lists remain
	// empty for the real merge and unmerge operations.
	const auto Check = [](CPHIsland& Island, int Count, bool Expected)
	{
		Island.nj = Count;
		const bool Exact = Island.UsesExactIntegration();
		Island.nj = 0;
		return Exact == Expected;
	};
	if (!Check(Car, 30, true) || !Check(Car, 31, true) || !Check(Car, 47, true) || !Check(Car, 48, false))
	{
		return false;
	}

	Other.Merge(&Car);
	Third.Merge(&Other);
	if (!Check(*Car.DActiveIsland(), 47, true) || !Check(Third, 48, false))
	{
		return false;
	}
	Third.Unmerge();
	Other.Unmerge();
	Car.Unmerge();
	if (!Check(Other, 1, false) || !Check(Third, 1, false) || !Check(Car, 31, true))
	{
		return false;
	}

	Other.SetPrefereExactIntegration();
	Other.Unmerge();
	Car.Merge(&Other);
	if (!Check(*Other.DActiveIsland(), 31, true))
	{
		return false;
	}
	Car.Unmerge();
	Other.Unmerge();
	return Check(Other, 29, true) && Check(Other, 30, false) && Check(Car, 47, true);
}
#endif

void CPHIsland::Step(dReal step)
{
	PROF_EVENT("Physics World Step");
	if (!m_flags.is_active())
		return;

	if (UsesExactIntegration())
		dWorldStep(DWorld(), fixed_step);
	else
		dWorldQuickStep(DWorld(), fixed_step);
}

void CPHIsland::Enable()
{
	if (!m_flags.is_active())
		return;

	for (dxBody* body = DWorld()->firstbody; body; body = (dxBody*)body->next)
	{
		body->flags &= ~dxBodyDisabled;
	}
}

void CPHIsland::Repair()
{
	if (!m_flags.is_active())
		return;

	dBodyID body;
	for (body = firstbody; body; body = (dxBody*)body->next)
	{
		if (!dV_valid(dBodyGetAngularVel(body)))
			dBodySetAngularVel(body, 0.f, 0.f, 0.f);

		if (!dV_valid(dBodyGetLinearVel(body)))
			dBodySetLinearVel(body, 0.f, 0.f, 0.f);

		if (!dV_valid(dBodyGetPosition(body)))
			dBodySetPosition(body, 0.f, 0.f, 0.f);

		if (!dQ_valid(dBodyGetQuaternion(body)))
		{
			dQuaternion q = { 1.f,0.f,0.f,0.f };
			dBodySetQuaternion(body, q);
		}
	}
}