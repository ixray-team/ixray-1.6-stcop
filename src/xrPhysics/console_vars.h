#pragma once

struct XRPHYSICS_API ph_console
{
	static bool CollisionFixesEnabled();
	static void SetCollisionFixes(bool Enabled);
	static bool FrictionFixesEnabled();
	static void SetFrictionFixes(bool Enabled);
#ifndef IXRAY_PHYSICS_BOX3D
	static int GetLCPDebug();
	static void SetLCPDebug(int Level);
	struct BoxQueryTestSettings
	{
		int Mode = 0;
		int LogLimit = 100;
		Fvector Center{0.f, 0.f, 0.f};
		float Radius = 0.f;
		u64 Generation = 0;
	};
	static BoxQueryTestSettings GetBoxQueryTest();
	static void SetBoxQueryTest(BoxQueryTestSettings Settings);
#endif
	static bool		g_bDebugDumpPhysicsStep			;//= 0;
	static float	ph_tri_query_ex_aabb_rate		;//= 1.3f;
	static int		ph_tri_clear_disable_count		;//= 10;
	static float	phBreakCommonFactor				;//= 0.01f;
	static float	phRigidBreakWeaponFactor		;//= 1.f;
	static float	ph_step_time					;//=fixed_step;
};
