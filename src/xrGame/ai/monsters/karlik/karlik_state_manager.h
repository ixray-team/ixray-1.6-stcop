#pragma once
#include "../monster_state_manager.h"

class CKarlik;

class CStateManagerKarlik : public CMonsterStateManager<CKarlik>
{
	using inherited = CMonsterStateManager<CKarlik>;

public:
	CStateManagerKarlik(CKarlik* obj);
	virtual ~CStateManagerKarlik() override;

	virtual void execute() override;
	virtual void remove_links(CObject* object_) override { inherited::remove_links(object_); }
};
