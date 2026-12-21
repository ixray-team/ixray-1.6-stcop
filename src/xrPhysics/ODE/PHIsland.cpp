#include "StdAfx.h"
#include "PHIsland.h"
#include "../console_vars.h"
#include "Physics.h"
#include "ph_valid_ode.h"
#include "../../3rd-party/ode/ode/src/lcp.h"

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
#include <cstring>
#include <limits>

namespace
{
	template <int Size>
	struct LCPFixture
	{
		dReal Matrix[Size * dPAD(Size)] = {};
		dReal B[Size] = {};
		dReal Lo[Size] = {};
		dReal Hi[Size] = {};
		dReal X[Size] = {};
		dReal W[Size] = {};
		dLCPReport Report;

		dReal& At(int Row, int Column)
		{
			return Matrix[Row * dPAD(Size) + Column];
		}

		void Solve(int Nub = 0, int* Friction = nullptr)
		{
			dSolveLCPReported(Size, Matrix, X, B, W, Nub, Lo, Hi, Friction, Report);
		}
	};

	bool CheckTiedLimits(float Sign, bool Roundoff)
	{
		// Two independent rows hit the same stop. The second row either
		// lands exactly on it or goes one float beyond it (47/176 * 11).
		LCPFixture<3> Test;
		const float Slope = Roundoff ? 11.f : 1.f;
		const float Limit = Roundoff ? 3.f : 1.f;
		for (int Row = 0; Row < 2; ++Row)
		{
			Test.At(Row, Row) = 1.f;
			Test.At(2, Row) = -Sign * Slope;
			Test.B[Row] = Roundoff ? Sign / 16.f : 0.f;
			Test.Lo[Row] = -Limit;
			Test.Hi[Row] = Limit;
		}
		Test.At(2, 2) = 2.f * Slope * Slope + 1.f;
		Test.B[2] = Roundoff ? -0.375f : 2.f;
		Test.Hi[2] = dInfinity;
		Test.Solve();
		const float Expected = Roundoff ? 175.f / 648.f : 4.f / 3.f;
		const float Residual = Roundoff ? 43.f / 1296.f : 1.f / 3.f;
		return !Test.Report.Failure && Test.Report.ZeroPivots == 1 &&
			Test.Report.Command == (Sign > 0.f ? 6 : 5) && Test.Report.Corrections == (Roundoff ? 1 : 0) &&
			Test.X[0] == Sign * Limit && Test.X[1] == Sign * Limit && std::abs(Test.X[2] - Expected) < 1.e-5f &&
			std::abs(Test.W[0] + Sign * Residual) < 1.e-5f && std::abs(Test.W[1] + Sign * Residual) < 1.e-5f && Test.W[2] == 0.f;
	}
}

XRPHYSICS_API bool ValidateLCPForTest()
{
	// Nine distinct zero pivots are necessary before the first positive
	// step. The Schur complement is one and the exact solution is all ones.
	LCPFixture<10> Chain;
	for (int Row = 0; Row < 9; ++Row)
	{
		Chain.At(Row, Row) = 1.f;
		Chain.At(9, Row) = -1.f;
		Chain.Hi[Row] = dInfinity;
	}
	Chain.At(9, 9) = 10.f;
	Chain.B[9] = 1.f;
	Chain.Hi[9] = dInfinity;
	Chain.Solve();
	if (Chain.Report.Failure || Chain.Report.ZeroPivots != 9 || Chain.Report.Command != 4)
	{
		Msg("! [selftest] physics_lcp: distinct zero pivots");
		return false;
	}
	for (int Row = 0; Row < 10; ++Row)
	{
		if (Chain.X[Row] != 1.f || Chain.W[Row] != 0.f)
		{
			return false;
		}
	}
	for (float Sign : { -1.f, 1.f })
	{
		if (!CheckTiedLimits(Sign, false) || !CheckTiedLimits(Sign, true))
		{
			Msg("! [selftest] physics_lcp: tied limits sign=%g", Sign);
			return false;
		}

		// A zero diagonal still permits a finite step to either bound.
		LCPFixture<1> Bound;
		Bound.Lo[0] = -2.f;
		Bound.Hi[0] = 2.f;
		Bound.B[0] = Sign;
		Bound.Solve();
		if (Bound.Report.Failure || Bound.Report.ZeroDivisors != 1 || Bound.X[0] != 2.f * Sign || Bound.W[0] != -Sign)
		{
			return false;
		}
	}

	// Normal force 2, friction coefficient 1/2, tangential force capped at 1.
	LCPFixture<2> Contact;
	Contact.At(0, 0) = Contact.At(1, 1) = 1.f;
	Contact.B[0] = 2.f;
	Contact.B[1] = 3.f;
	Contact.Hi[0] = dInfinity;
	Contact.Lo[1] = -0.5f;
	Contact.Hi[1] = 0.5f;
	int Friction[] = { -1, 0 };
	Contact.Solve(0, Friction);
	if (Contact.Report.Failure || Contact.X[0] != 2.f || Contact.X[1] != 1.f || Contact.W[1] != -2.f)
	{
		return false;
	}

	// With no normal load an infinite friction coefficient still gives
	// zero tangential force. Exercise permutation of the friction row.
	LCPFixture<2> Unloaded;
	Unloaded.At(0, 0) = Unloaded.At(1, 1) = 1.f;
	Unloaded.B[0] = 3.f;
	Unloaded.B[1] = -1.f;
	Unloaded.Lo[0] = -dInfinity;
	Unloaded.Hi[0] = Unloaded.Hi[1] = dInfinity;
	int Reversed[] = { 1, -1 };
	Unloaded.Solve(0, Reversed);
	if (Unloaded.Report.Failure || Unloaded.X[0] != 0.f || Unloaded.X[1] != 0.f ||
		Unloaded.W[0] != -3.f || Unloaded.W[1] != 1.f)
	{
		return false;
	}

	LCPFixture<2> FreeRows;
	FreeRows.At(0, 0) = FreeRows.At(1, 1) = 2.f;
	FreeRows.At(1, 0) = 1.f;
	FreeRows.B[0] = 3.f;
	FreeRows.Lo[0] = FreeRows.Lo[1] = -dInfinity;
	FreeRows.Hi[0] = FreeRows.Hi[1] = dInfinity;
	FreeRows.Solve(2);
	if (FreeRows.Report.Failure || std::abs(FreeRows.X[0] - 2.f) > 1.e-5f ||
		std::abs(FreeRows.X[1] + 1.f) > 1.e-5f || FreeRows.W[0] != 0.f || FreeRows.W[1] != 0.f)
	{
		return false;
	}

	// Deliberately indefinite: the last row moves to 1, then the previous
	// row alternates between free and upper. Fail before the safety budget
	// and clear the last row even though it has already moved.
	LCPFixture<2> Cycle;
	Cycle.At(0, 0) = -1.f;
	Cycle.At(1, 0) = 1.f;
	Cycle.Lo[0] = -1.f;
	Cycle.Hi[0] = 1.f;
	Cycle.Hi[1] = dInfinity;
	Cycle.B[1] = 2.f;
	Cycle.Solve();
	if (!Cycle.Report.Failure || std::strcmp(Cycle.Report.Failure, "repeated zero-step basis") != 0 ||
		Cycle.Report.ZeroPivots > 4 || Cycle.X[1] != 0.f || Cycle.W[1] != 0.f)
	{
		Msg("! [selftest] physics_lcp: cycle or final row cleanup");
		return false;
	}

	for (float Diagonal : { -1.f, 0.f, std::numeric_limits<float>::quiet_NaN(), std::numeric_limits<float>::infinity() })
	{
		LCPFixture<1> Invalid;
		Invalid.At(0, 0) = Diagonal;
		Invalid.B[0] = 1.f;
		Invalid.Hi[0] = dInfinity;
		Invalid.Solve();
		if (!Invalid.Report.Failure || Invalid.X[0] != 0.f || Invalid.W[0] != 0.f)
		{
			return false;
		}
	}
	return true;
}

namespace
{
	class BumpLimitFixture
	{
		// Avoid dWorldCreate: this fork shares world settings with the live level.
		dxWorld World{};
		dBodyID Chassis = dBodyCreate(&World);
		dBodyID Wheel = dBodyCreate(&World);
		dJointID Joint = dJointCreateHinge2(&World, nullptr);

	public:
		BumpLimitFixture(float AxisSign, float Limit)
		{
			dBodySetGravityMode(Chassis, 0);
			dBodySetGravityMode(Wheel, 0);
			dJointAttach(Joint, Chassis, Wheel);
			dJointSetHinge2Anchor(Joint, 0, 0, 0);
			dJointSetHinge2Axis2(Joint, 0, 0, 1);
			dJointSetHinge2Axis1(Joint, 0, AxisSign, 0);
			// A soft suspension lets a single step cross the stop without it.
			dJointSetHinge2Param(Joint, dParamSuspensionCFM, 1.f);
			dJointSetHinge2Param(Joint, dParamSuspensionERP, 0.1f);
			dJointSetHinge2Param(Joint, dParamSuspensionFreeDroop, -AxisSign * 0.04f);
			if (Limit > 0.f)
			{
				dJointSetHinge2Param(Joint, dParamSuspensionBumpLimit, AxisSign * Limit);
			}
			// Exercise all seven rows, including both motors.
			dJointSetHinge2Param(Joint, dParamFMax, 1.f);
			dJointSetHinge2Param(Joint, dParamFMax2, 1.f);
		}

		~BumpLimitFixture()
		{
			dJointDestroy(Joint);
			dBodyDestroy(Wheel);
			dBodyDestroy(Chassis);
		}

		float Advance(float Position, float Speed, float Step, bool Quick)
		{
			dBodySetPosition(Wheel, 0, Position, 0);
			dBodySetLinearVel(Wheel, 0, Speed, 0);
			if (Quick)
			{
				dWorldQuickStep(&World, Step);
			}
			else
			{
				dWorldStep(&World, Step);
			}
			return dBodyGetPosition(Wheel)[1] - dBodyGetPosition(Chassis)[1];
		}
	};
}

XRPHYSICS_API bool ValidateSuspensionBumpLimitForTest()
{
	for (float Step : { 0.02f, 0.01f })
	{
		for (float Sign : { -1.f, 1.f })
		{
			for (bool Quick : { false, true })
			{
				const float Free = BumpLimitFixture(Sign, 0.f).Advance(0.23f, 5.f, Step, Quick);
				const float Stop = BumpLimitFixture(Sign, 0.25f).Advance(0.23f, 5.f, Step, Quick);
				const float Return = BumpLimitFixture(Sign, 0.25f).Advance(0.25f, -3.f, Step, Quick);
				const float Droop = BumpLimitFixture(Sign, 0.25f).Advance(-0.02f, -5.f, Step, Quick);
				const float Recovery = BumpLimitFixture(Sign, 0.25f).Advance(0.30f, 0.f, Step, Quick);
				if (!(Free > 0.26f && std::abs(Stop - 0.25f) < 0.001f && Return < 0.24f && Droop < -0.04f &&
					Recovery < 0.30f && Recovery >= 0.30f - Step - 0.001f))
				{
					Msg("! [selftest] physics_suspension_bump_limit: dt=%g sign=%g quick=%d free=%g stop=%g return=%g droop=%g recovery=%g",
						Step, Sign, int(Quick), Free, Stop, Return, Droop, Recovery);
					return false;
				}
			}
		}
	}
	return true;
}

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

namespace
{
	void LogLCPReport(const dLCPReport& Report, int Bodies, int Joints)
	{
		if (!Report.Failure && !Report.ZeroPivots && !Report.Corrections && !Report.ZeroDivisors)
		{
			return;
		}
		const int DebugLevel = ph_console::GetLCPDebug();
		if (DebugLevel == 0 || (DebugLevel == 1 && !Report.Failure))
		{
			return;
		}

		// Rate-limit each category independently, so common ties cannot hide
		// a rare failure. Counts refer to solves on this physics thread.
		static thread_local u32 Counts[4] = {};
		const int Kind = Report.Failure ? 0 : Report.Corrections ? 1 : Report.ZeroDivisors ? 2 : 3;
		const u32 Count = ++Counts[Kind];
		if (Count > 4 && (Count & (Count - 1)) != 0)
		{
			return;
		}
		const char* Category[] = { "failure", "roundoff", "zero-divisor", "zero-pivot" };
		Msg("%s [ph_lcp] %s count=%u reason=%s bodies=%d joints=%d n=%d row=%d blocker=%d cmd=%d s=%.8g zeros=%d corrected=%d divisors=%d",
			Report.Failure ? "!" : "*", Category[Kind], Count, Report.Failure ? Report.Failure : "ok",
			Bodies, Joints, Report.Rows, Report.Driver, Report.Blocker, Report.Command, Report.Step,
			Report.ZeroPivots, Report.Corrections, Report.ZeroDivisors);
	}
}

void CPHIsland::Step(dReal step)
{
	PROF_EVENT("Physics World Step");
	if (!m_flags.is_active())
		return;

	if (UsesExactIntegration())
	{
		// An island without constraint rows can skip the solver entirely.
		auto& Report = dLastLCPReport();
		Report = {};
		dWorldStep(DWorld(), fixed_step);
		LogLCPReport(Report, nb, nj);
	}
	else
	{
		dWorldQuickStep(DWorld(), fixed_step);
	}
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
