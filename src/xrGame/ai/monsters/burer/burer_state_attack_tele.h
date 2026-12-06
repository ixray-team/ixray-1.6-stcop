#pragma once
#include "../state.h"

class CEntityAlive;

template <typename Object>
class CStateBurerAttackTele : public CState<Object>
{
	using inherited = CState<Object>;

	xr_vector<CPhysicsShellHolder*> tele_objects;
	CPhysicsShellHolder* selected_object;
	xr_vector<ISpatialShared> m_nearest;

	u32 time_started;

	TTime m_last_grenade_scan;
	TTime m_anim_end_tick;
	TTime m_end_tick;
	float m_initial_health;
	
	enum
	{
		ACTION_TELE_STARTED,
		ACTION_TELE_CONTINUE,
		ACTION_TELE_FIRE,
		ACTION_WAIT_FIRE_END,
		ACTION_COMPLETED,
	} m_action;

public:
	CStateBurerAttackTele(Object* obj);

	virtual void initialize();
	virtual void execute();
	virtual void finalize();
	virtual void critical_finalize();
	virtual void remove_links(CObject* object_) { inherited::remove_links(object_); }

	virtual bool check_start_conditions();
	virtual bool check_completion();


private:
	static bool CanShootWeapon(CPhysicsShellHolder* Candidate);
	static bool HasClearThrowPath(CPhysicsShellHolder& Item, const CEntityAlive& Enemy, const Fvector& Target);

	// Поиск объектов для телекинеза
	void FindObjects();

	// выполнять состояние
	void ExecuteTeleContinue();
	void ExecuteTeleFire();

	// Проверка, есть ли хоть один объект под контролем
	bool IsActiveObjects();

	// Проверить, может ли стартовать телекинез
	bool CheckTeleStart();
	// Выбор подходящих объектов для телекинеза
	void SelectObjects();

	// internal for FindObjects
	void FindFreeObjects(xr_vector<ISpatialShared>& tpObjects, const Fvector& pos);

	void FireAllToEnemy();
	void deactivate();
};

#include "burer_state_attack_tele_inline.h"
