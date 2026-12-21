#pragma once
#include "../basemonster/base_monster.h"
#include "../controlled_entity.h"
#include "../../../../xrScripts/script_export_space.h"

XREFLECT(LuaExport, Bases="CGameObject")
class CAI_SwampBeast final : public CBaseMonster, public CControlledEntity<CAI_SwampBeast>
{
	using inherited = CBaseMonster;
	using CControlled = CControlledEntity<CAI_SwampBeast>;

public:
	XPROPERTY(LuaConstructor)
	CAI_SwampBeast();
	virtual ~CAI_SwampBeast() override;

	virtual void Load(const char* section) override;
	virtual void CheckSpecParams(u32 spec_params) override;
	virtual bool ability_can_drag() override { return true; }
	virtual char* get_monster_class_name() override { return (char*)"swampbeast"; }
};
