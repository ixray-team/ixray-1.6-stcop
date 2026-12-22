#pragma once

#include "PhysicObject.h"
#include "../xrPhysics/PHContact.h"

struct SGameMtl;
class CWeapon;

class CShell : public CPhysicObject
{
	using inherited = CPhysicObject;

	static constexpr float max_spin = 30.f;
	
	CWeapon* source_weapon = nullptr;
	Fvector linear_velocity{};
	Fvector angular_velocity{};
	bool refresh_point = false;
	bool need_eject = false;
	bool hud_ejection = false;
#ifdef DEBUG_DRAW
	bool TrackEjection = false;
#endif
	Fvector hud_origin{};

public:
	// Without a follow target or impulse, the packet's direction field carries spin.
	static constexpr bool HasExplicitVelocities(ALife::_OBJECT_ID follow, float speed)
	{
		return follow == ALife::INVALID_OBJECT_ID && speed == 0.f;
	}

	virtual bool net_Spawn(CSE_Abstract* e) override;
	virtual void UpdateCL() override;
	void renderable_Render() override;

	virtual void PH_A_CrPr() override;
	virtual void PH_B_CrPr() override;
	void net_Relcase(CObject* O) override;
	void net_Destroy() override;

private:
	void Eject();

	static void ContactCallback(bool& do_collide, bool bo1, CPHContact& c, SGameMtl* material_1, SGameMtl* material_2);
};
