#pragma once

class CEntityAlive;
class CPhysicsShell;
class IKinematics;
struct SRagdollImpact;

namespace CarCorpsePlacement
{
	struct SPlacement
	{
		Fvector Offset{};
		xr_optional<Fvector> LaunchVelocity;
	};

	SPlacement Calculate(const SRagdollImpact& Impact, const CEntityAlive& Victim, IKinematics& Pose);
	void ApplyLaunchVelocity(CPhysicsShell& Shell, const Fvector& Velocity);
}
