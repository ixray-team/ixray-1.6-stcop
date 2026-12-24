#include "StdAfx.h"
#include "console_vars.h"

#include "PhysicsCommon.h"
#include <atomic>

namespace
{
	xr_atomic_bool g_CollisionFixes{ true };
	xr_atomic_bool g_FrictionFixes{ true };
#ifndef IXRAY_PHYSICS_BOX3D
	xrCriticalSection g_BoxQueryTestLock;
	ph_console::BoxQueryTestSettings g_BoxQueryTest;
#ifdef DEBUG_DRAW
	xr_atomic_s32 g_LCPDebug{ 1 };
#else
	xr_atomic_s32 g_LCPDebug{ 0 };
#endif
#endif
}

#ifndef IXRAY_PHYSICS_BOX3D
int ph_console::GetLCPDebug()
{
	return g_LCPDebug.load(std::memory_order_relaxed);
}

ph_console::BoxQueryTestSettings ph_console::GetBoxQueryTest()
{
	xrCriticalSectionGuard Guard(&g_BoxQueryTestLock);
	return g_BoxQueryTest;
}

void ph_console::SetBoxQueryTest(BoxQueryTestSettings Settings)
{
	xrCriticalSectionGuard Guard(&g_BoxQueryTestLock);
	Settings.Generation = g_BoxQueryTest.Generation + 1;
	g_BoxQueryTest = Settings;
}

void ph_console::SetLCPDebug(int Level)
{
	g_LCPDebug.store(Level, std::memory_order_relaxed);
}
#endif

bool ph_console::CollisionFixesEnabled()
{
	return g_CollisionFixes.load(std::memory_order_relaxed);
}

void ph_console::SetCollisionFixes(bool Enabled)
{
	g_CollisionFixes.store(Enabled, std::memory_order_relaxed);
}

bool ph_console::FrictionFixesEnabled()
{
	return g_FrictionFixes.load(std::memory_order_relaxed);
}

void ph_console::SetFrictionFixes(bool Enabled)
{
	g_FrictionFixes.store(Enabled, std::memory_order_relaxed);
}

bool	ph_console::g_bDebugDumpPhysicsStep		= 0;
float	ph_console::ph_tri_query_ex_aabb_rate	= 1.3f;
int		ph_console::ph_tri_clear_disable_count	= 10;

float	ph_console::phBreakCommonFactor			= 0.01f;
float	ph_console::phRigidBreakWeaponFactor	= 1.f;

float	ph_console::ph_step_time				=fixed_step;
