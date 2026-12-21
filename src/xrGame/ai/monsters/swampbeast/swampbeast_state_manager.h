#pragma once
#include "../monster_state_manager.h"

class CAI_SwampBeast;

class CStateManagerSwampBeast : public CMonsterStateManager<CAI_SwampBeast>
{
	using inherited = CMonsterStateManager<CAI_SwampBeast>;

public:
	CStateManagerSwampBeast(CAI_SwampBeast* obj);
	virtual ~CStateManagerSwampBeast() override;

	virtual void execute() override;
	virtual void remove_links(CObject* object_) override { inherited::remove_links(object_); }
};
