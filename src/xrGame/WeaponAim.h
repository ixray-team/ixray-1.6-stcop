#pragma once

#include "../xrCore/Collision/xr_collide_defs.h"

class CCar;
class IKinematics;
struct SPickParam;

// Keep the interaction pick on physical shapes while aiming through openings.
class CWeaponAimQuery
{
	collide::rq_results Results;
	xr_vector<CCar*> Cars;

public:
	float Trace(const Fvector& Start, const Fvector& Direction, float Range, CObject* Ignore, CCar* IgnoreCar = nullptr, SPickParam* Interaction = nullptr);
	static float LimitByMesh(IKinematics& Model, const Fmatrix& World, const Fvector& Start, const Fvector& Direction, float Range);
};
