#include "StdAfx.h"
#if defined(IXRAY_UNIT_TEST)
#include "LevelSelfTests.h"

#include "../xrEngine/xr_ioc_cmd.h"
#include "../xrEngine/device.h"
#include "../Level.h"
#include "../xrPhysics/PHCollideValidator.h"
#include "../xrPhysics/PHItemList.h"
#include "../xrPhysics/IPHWorld.h"
#include "../xrEngine/xr_object.h"
#include "../xrEngine/Fmesh.h"
#include "../../Include/xrRender/RenderVisual.h"
#include "../../Include/xrRender/Kinematics.h"
#include "../Vehicles/Car/CarBulletGlass.h"
#include "../Vehicles/Car/CarVisualInterpolation.h"
#include "../WeaponAim.h"
#include "../Level_Bullet_Manager.h"
#include "../DamagableItem.h"
#include "../xrServerEntities/xrServer_Objects_ALife_All.h"

#include <algorithm>
#include <cmath>

// framework
// ---------------------------------------------------------------------------
namespace SelfTest
{

struct STestRecord
{
	const char*	Name;
	TestFn		Fn;
	bool		NeedsDeviceReady;
};

// Function-local static registry: no globals, and by xrGame DLL load time
// xrCore (memory, FS) is fully initialized.
static xr_vector<STestRecord>& TestRegistry()
{
	static xr_vector<STestRecord> Registry;
	return Registry;
}

void Register(const char* name, TestFn fn, bool needsDeviceReady)
{
	TestRegistry().push_back({ name, fn, needsDeviceReady });
}

struct SAutoRegister
{
	SAutoRegister(const char* name, TestFn fn, bool needsDeviceReady)
	{
		Register(name, fn, needsDeviceReady);
	}
};

int RunAll(bool includeDeviceTests, const char* onlyName)
{
	int Ran = 0;
	int Failed = 0;
	for (const STestRecord& Test : TestRegistry())
	{
		if (onlyName != nullptr && onlyName[0] != 0 && 0 != xr_strcmp(Test.Name, onlyName))
			continue;
		if (Test.NeedsDeviceReady && !includeDeviceTests)
			continue;

		++Ran;
		Msg("* [selftest] begin %s", Test.Name);
		xrLogger::FlushLog();
		const bool Ok = Test.Fn();
		Msg("* [selftest] %-24s: %s", Test.Name, Ok ? "pass" : "FAIL");
		xrLogger::FlushLog();
		if (!Ok)
			++Failed;
	}
	Msg("* [selftest] %d ran, %d failed, %d skipped", Ran, Failed, int(TestRegistry().size()) - Ran);
	return Failed;
}

bool StartupFlagPresent()
{
	return strstr(Core.Params, "-level_selftest") != nullptr;
}

void RunStartupTests()
{
	if (!StartupFlagPresent())
		return;

	Msg("* [selftest] -level_selftest on the command line, running startup tests");
	const int Failed = RunAll(Device.b_is_Ready);
	if (Failed)
		Msg("! [selftest] startup: %d test(s) FAILED", Failed);
	else
		Msg("* [selftest] startup: all tests passed");
}

} // namespace SelfTest

#define SELFTEST_CHECK(condition, ...) \
	do \
	{ \
		if (!(condition)) \
		{ \
			Msg("! [selftest] %s(%d): check failed: %s", __FILE__, __LINE__, #condition); \
			Msg("! [selftest] " __VA_ARGS__); \
			return false; \
		} \
	} while (0)

#define SELFTEST(TestName, NeedsDeviceReady) \
	static bool SelfTestFn_##TestName(); \
	static const SelfTest::SAutoRegister SelfTestReg_##TestName(#TestName, &SelfTestFn_##TestName, NeedsDeviceReady); \
	static bool SelfTestFn_##TestName()

SELFTEST(scope_view_frame_lifetime, false)
{
	CScopeViewState State;
	constexpr u32 Frame = 42;
	State.RequestView(15.0f, 1.0f, 0.0f, Frame);
	SELFTEST_CHECK(!State.IsViewRequested(Frame), "Unsupported renderer accepted a view");

	State.SetSupported(true);
	State.RequestView(15.0f, 0.75f, 0.0f, Frame);
	SELFTEST_CHECK(State.IsViewRequested(Frame) && State.GetFOV() == 15.0f && State.GetBlur(Frame) == 0.75f, "Lost current scope request");
	SELFTEST_CHECK(!State.GetViewProjection(Frame) && !State.GetHudTransform(Frame), "Unpublished transforms are visible");

	Fmatrix Transform;
	Transform.identity();
	State.SetHudTransform(Transform, Frame);
	State.PublishViewProjection(Transform, Frame);
	SELFTEST_CHECK(State.GetHudTransform(Frame) && State.GetViewProjection(Frame), "Missing current transforms");
	SELFTEST_CHECK(!State.IsViewRequested(Frame + 1) && State.GetBlur(Frame + 1) == 0.0f, "Request survived an idle frame");

	State.RequestView(20.0f, 1.0f, 0.0f, Frame + 1);
	SELFTEST_CHECK(!State.GetViewProjection(Frame + 1) && !State.GetHudTransform(Frame + 1), "Stale transforms crossed frame boundary");
	State.Enabled = false;
	SELFTEST_CHECK(!State.IsViewRequested(Frame + 1) && State.GetBlur(Frame + 1) == 0.0f, "Disabled view still active");
	State.Enabled = true;
	State.SetSupported(false);
	State.SetSupported(true);
	SELFTEST_CHECK(!State.IsViewRequested(Frame + 1), "Renderer reset revived an old request");
	State.RequestView(15.0f, 0.0f, 0.0f, Frame + 1);
	SELFTEST_CHECK(!State.IsViewRequested(Frame + 1), "Invisible lens requested another scene");
	return true;
}

bool ValidateEngineDoorsForTest();

SELFTEST(vehicle_engine_doors, true)
{
	return ValidateEngineDoorsForTest();
}

#include "../Vehicles/Car/Tests/CarModelTests.inl"

bool ValidateBodyImpactSurfacesForTest();

SELFTEST(vehicle_body_impact_surfaces, true)
{
	return ValidateBodyImpactSurfacesForTest();
}

bool ValidateCarBatteryForTest();

SELFTEST(vehicle_battery, true)
{
	return ValidateCarBatteryForTest();
}

bool ValidateCarParticlesForTest();

SELFTEST(vehicle_particle_fallbacks, true)
{
	return ValidateCarParticlesForTest();
}

bool ValidateBodyDentsForTest();

SELFTEST(vehicle_body_dents, true)
{
	return ValidateBodyDentsForTest();
}

bool ValidateTrackDriveForTest();

SELFTEST(physics_track_drive, true)
{
	return ValidateTrackDriveForTest();
}

bool ValidateTrackSteeringForTest();

SELFTEST(physics_track_steering, true)
{
	return ValidateTrackSteeringForTest();
}

#include "../Vehicles/Car/Tests/CarVisualInterpolationTests.inl"

bool ValidateCarDashboardForTest();

SELFTEST(vehicle_dashboard_visual_update, false)
{
	return ValidateCarDashboardForTest();
}

#ifndef IXRAY_PHYSICS_BOX3D
bool ValidateWheelContactForTest();

SELFTEST(physics_wheel_contact, true)
{
	return ValidateWheelContactForTest();
}

SELFTEST(physics_lcp, true)
{
	return ValidateLCPForTest();
}

SELFTEST(physics_vehicle_solver, true)
{
	return ValidateVehicleIntegrationForTest();
}

SELFTEST(physics_suspension_bump_limit, true)
{
	return ValidateSuspensionBumpLimitForTest();
}

SELFTEST(physics_flat_contacts, true)
{
	return ValidateFlatContactsForTest();
}

SELFTEST(physics_contact_history, true)
{
	return ValidateContactHistoryForTest();
}

SELFTEST(physics_recovery_energy, true)
{
	return ValidateRecoveryEnergyForTest();
}

SELFTEST(physics_friction_direction, true)
{
	return ValidateFrictionDirectionForTest();
}

#endif

#include "../Vehicles/Car/Tests/CarPartSaveTests.inl"

SELFTEST(physics_list_membership, false)
{
	struct SItem
	{
		DECLARE_PHLIST_ITEM(SItem);
		u32 Visits = 0;
	};
	SItem First;
	SItem Second;
	CPHItemList<SItem> Active;

	// Only the top object is awake. Each contact wakes the support below it.
	SItem Top;
	SItem Extra;
	Active.PushBack(&First);
	Active.PushBack(&Second);
	Active.PushBack(&Top);
	Active.Erase(&First);
	Active.Erase(&Second);
	Active.ForEachGrowing([&](SItem* Item)
	{
		++Item->Visits;
		if (Item == &Top)
		{
			Active.PushBack(&Second);
		}
		else if (Item == &Second)
		{
			Active.PushBack(&First);
		}
		else if (Item == &First)
		{
			Active.PushBack(&Extra);
		}
	});
	SELFTEST_CHECK(Top.Visits == 1 && Second.Visits == 1 && First.Visits == 1 && Extra.Visits == 1,
		"a collision pass must visit every woken support, including appends while draining earlier slots");

	Active.Erase(&First);
	Active.Erase(&Top);
	Active.Erase(&Extra);
	Active.ForEachGrowing([&](SItem* Item)
	{
		++Item->Visits;
		if (Item == &Second)
		{
			Active.PushBack(&Extra);
			Active.PushBack(&Top);
			Active.PushBack(&First);
			Active.Erase(&First);
		}
		else if (Item == &Top)
		{
			Active.PushBack(&First);
		}
	});
	SELFTEST_CHECK(First.Visits == 2 && Second.Visits == 2 && Top.Visits == 2 && Extra.Visits == 2,
		"both later slots and a reoccupied pending slot must be visited exactly once");
	return true;
}

// ---------------------------------------------------------------------------
// console commands
// ---------------------------------------------------------------------------
namespace SelfTest
{

class CCC_LevelSelfTest : public IConsole_Command
{
public:
	CCC_LevelSelfTest(const char* N) : IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
	}
	virtual void Execute(const char* args)
	{
		const int Failed = RunAll(true, args);
		if (Failed == 0)
			Msg("* level_selftest: all tests passed");
		else
			Msg("! level_selftest: %d test(s) FAILED", Failed);
	}
	virtual void Info(TInfo& I)
	{
		xr_strcpy(I, "run the engine self tests");
	}
};

void RegisterConsoleCommands()
{
	CMD1(CCC_LevelSelfTest, "level_selftest");
}

} // namespace SelfTest
#else
#include "StdAfx.h"
#include "LevelSelfTests.h"

namespace SelfTest
{
	void Register(const char*, TestFn, bool) {}
	int RunAll(bool, const char*) { return 0; }
	bool StartupFlagPresent() { return false; }
	void RunStartupTests() {}
	void RegisterConsoleCommands() {}
}
#endif
