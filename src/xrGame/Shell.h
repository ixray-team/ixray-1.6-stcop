#pragma once

#include "PhysicObject.h"
#include "ode/contact.h"

struct SGameMtl;
class CWeapon;

class CShell : public CPhysicObject
{
	using inherited = CPhysicObject;

	static constexpr float MaxSpin = 30.f;

	CWeapon* SourceWeapon = nullptr;
	Fvector LinearVelocity{};
	Fvector AngularVelocity{};
	bool RefreshPoint = false;
	bool NeedEject = false;
	bool HudEjection = false;
	Fvector HudOrigin{};

public:
	// Without a follow target or impulse, the packet's direction field carries spin.
	static constexpr bool HasExplicitVelocities(ALife::_OBJECT_ID Follow, float Speed)
	{
		return Follow == ALife::INVALID_OBJECT_ID && Speed == 0.f;
	}

	virtual bool net_Spawn(CSE_Abstract* e) override;
	virtual void UpdateCL() override;
	void renderable_Render() override;

	virtual void PH_A_CrPr() override;
	virtual void PH_B_CrPr() override;
	void net_Relcase(CObject* O) override;
	void net_Destroy() override;

	// Casings ignore character collisions and must not invalidate AI routes as they bounce.
	bool is_ai_obstacle() const override
	{
		return false;
	}

private:
	void Eject();

	static void ContactCallback(bool& do_collide, bool bo1, dContact& c, SGameMtl* material_1, SGameMtl* material_2);
};
