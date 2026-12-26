#pragma once

class CPhysicsShell;

struct XRPHYSICS_API ph_console
{
	static bool CollisionFixesEnabled();
	static void SetCollisionFixes(bool Enabled);
	static bool FrictionFixesEnabled();
	static void SetFrictionFixes(bool Enabled);
#ifndef IXRAY_PHYSICS_BOX3D
	static bool PenetrationRecoveryEnabled();
	static void SetPenetrationRecovery(bool Enabled);
	static int ResetPenetration(CPhysicsShell& Shell);
	static int GetLCPDebug();
#ifdef DEBUG_DRAW
	static int CarCollisionDebug();
	static void SetCarCollisionDebug(int Mode);
#endif
	static void SetLCPDebug(int Level);
#endif
	static bool		g_bDebugDumpPhysicsStep			;//= 0;
	static float	ph_tri_query_ex_aabb_rate		;//= 1.3f;
	static int		ph_tri_clear_disable_count		;//= 10;
	static float	phBreakCommonFactor				;//= 0.01f;
	static float	phRigidBreakWeaponFactor		;//= 1.f;
	static float	ph_step_time					;//=fixed_step;
};
