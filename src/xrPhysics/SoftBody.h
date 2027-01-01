#pragma once

// Prototype: soft bodies simulated next to ODE. ODE backend only.
#ifndef IXRAY_PHYSICS_BOX3D
#include "SoftBodySolver.h"

namespace SoftBodies
{
	// Mesh vertices are relative to Center.
	// Call outside of a physics step. Returns 0 when the world is not ready.
	XRPHYSICS_API u32 Spawn(const STetMesh& Mesh, const Fvector& Center, const SSoftBodyParams& Params);
	// Unknown IDs are ignored: the body may already be gone with the world.
	XRPHYSICS_API void Destroy(u32 ID);
	// World space vertices in the order of the spawned mesh, interpolated between physics steps.
	XRPHYSICS_API bool GetPose(u32 ID, xr_vector<Fvector>& Vertices);

	// The world is going away: drop everything without conditions.
	void Shutdown();
}
#endif
