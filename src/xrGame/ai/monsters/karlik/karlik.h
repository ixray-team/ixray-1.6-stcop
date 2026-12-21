#pragma once
#include "../basemonster/base_monster.h"
#include "../controlled_entity.h"
#include "../../../../xrScripts/script_export_space.h"

XREFLECT(LuaExport, Bases="CGameObject")
class CKarlik final : public CBaseMonster, public CControlledEntity<CKarlik>
{
	using inherited = CBaseMonster;
	using CControlled = CControlledEntity<CKarlik>;

public:
	XPROPERTY(LuaConstructor)
	CKarlik();
	virtual ~CKarlik() override;

	virtual void Load(const char* section) override;
	virtual void CheckSpecParams(u32 spec_params) override;
	virtual char* get_monster_class_name() override { return (char*)"karlik"; }

	float GetDeltaPower() const { return DeltaPower; }

private:
	float DeltaPower = 0.0f;
};
