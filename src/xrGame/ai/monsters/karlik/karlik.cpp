#include "StdAfx.h"
#include "karlik.h"
#include "karlik_state_manager.h"
#include "../monster_velocity_space.h"
#include "../control_animation_base.h"
#include "../control_movement_base.h"

CKarlik::CKarlik()
{
	StateMan = new CStateManagerKarlik(this);

	CControlled::init_external(this);
}

CKarlik::~CKarlik()
{
	xr_delete(StateMan);
}

void CKarlik::Load(const char* section)
{
	inherited::Load(section);

	anim().AddReplacedAnim(&m_bDamaged, eAnimRun, eAnimRunDamaged);
	anim().AddReplacedAnim(&m_bDamaged, eAnimWalkFwd, eAnimWalkDamaged);

	anim().accel_load(section);
	anim().accel_chain_add(eAnimWalkFwd, eAnimRun);
	anim().accel_chain_add(eAnimWalkDamaged, eAnimRunDamaged);

	SVelocityParam& VelocityNone = move().get_velocity(MonsterMovement::eVelocityParameterIdle);
	SVelocityParam& VelocityTurn = move().get_velocity(MonsterMovement::eVelocityParameterStand);
	SVelocityParam& VelocityWalk = move().get_velocity(MonsterMovement::eVelocityParameterWalkNormal);
	SVelocityParam& VelocityRun = move().get_velocity(MonsterMovement::eVelocityParameterRunNormal);
	SVelocityParam& VelocityWalkDamaged = move().get_velocity(MonsterMovement::eVelocityParameterWalkDamaged);
	SVelocityParam& VelocityRunDamaged = move().get_velocity(MonsterMovement::eVelocityParameterRunDamaged);
	SVelocityParam& VelocitySteal = move().get_velocity(MonsterMovement::eVelocityParameterSteal);

	anim().AddAnim(eAnimStandIdle, "stand_idle_", -1, &VelocityNone, PS_STAND);
	anim().AddAnim(eAnimStandDamaged, "stand_idle_dmg_", -1, &VelocityNone, PS_STAND);
	anim().AddAnim(eAnimStandTurnLeft, "stand_turn_ls_", -1, &VelocityTurn, PS_STAND);
	anim().AddAnim(eAnimStandTurnRight, "stand_turn_rs_", -1, &VelocityTurn, PS_STAND);
	anim().AddAnim(eAnimWalkFwd, "stand_walk_fwd_", -1, &VelocityWalk, PS_STAND);
	anim().AddAnim(eAnimWalkDamaged, "stand_walk_fwd_dmg_", -1, &VelocityWalkDamaged, PS_STAND);
	anim().AddAnim(eAnimRun, "stand_run_", -1, &VelocityRun, PS_STAND);
	anim().AddAnim(eAnimRunDamaged, "stand_run_dmg_", -1, &VelocityRunDamaged, PS_STAND);
	anim().AddAnim(eAnimAttack, "stand_attack_", -1, &VelocityTurn, PS_STAND);
	anim().AddAnim(eAnimDie, "stand_die_", 0, &VelocityNone, PS_STAND);
	anim().AddAnim(eAnimCheckCorpse, "stand_check_corpse_", -1, &VelocityNone, PS_STAND);
	anim().AddAnim(eAnimSteal, "stand_crawl_", -1, &VelocitySteal, PS_STAND);
	anim().AddAnim(eAnimSitIdle, "sit_idle_", -1, &VelocityNone, PS_SIT);
	anim().AddAnim(eAnimSitStandUp, "sit_stand_up_", -1, &VelocityNone, PS_SIT);
	anim().AddAnim(eAnimStandSitDown, "stand_sit_down_", -1, &VelocityNone, PS_STAND);
	anim().AddAnim(eAnimLookAround, "stand_look_around_", -1, &VelocityNone, PS_STAND);
	anim().AddAnim(eAnimEat, "sit_eat_", -1, &VelocityNone, PS_SIT);

	anim().AddTransition(PS_STAND, PS_SIT, eAnimStandSitDown, false);
	anim().AddTransition(PS_SIT, PS_STAND, eAnimSitStandUp, false);

	anim().LinkAction(ACT_STAND_IDLE, eAnimStandIdle);
	anim().LinkAction(ACT_SIT_IDLE, eAnimSitIdle);
	anim().LinkAction(ACT_LIE_IDLE, eAnimSitIdle);
	anim().LinkAction(ACT_WALK_FWD, eAnimWalkFwd);
	anim().LinkAction(ACT_WALK_BKWD, eAnimWalkFwd);
	anim().LinkAction(ACT_RUN, eAnimRun);
	anim().LinkAction(ACT_EAT, eAnimEat);
	anim().LinkAction(ACT_SLEEP, eAnimSitIdle);
	anim().LinkAction(ACT_REST, eAnimSitIdle);
	anim().LinkAction(ACT_DRAG, eAnimStandIdle);
	anim().LinkAction(ACT_ATTACK, eAnimAttack);
	anim().LinkAction(ACT_STEAL, eAnimSteal);
	anim().LinkAction(ACT_LOOK_AROUND, eAnimLookAround);

	DeltaPower = pSettings->read_if_exists<float>(section, "MissPowerOnHit", 0.0f);

#ifdef DEBUG
	anim().accel_chain_test();
#endif

	PostLoad(section);
}

void CKarlik::CheckSpecParams(u32 spec_params)
{
	if ((spec_params & ASP_CHECK_CORPSE) == ASP_CHECK_CORPSE)
	{
		com_man().seq_run(anim().get_motion_id(eAnimCheckCorpse));
	}

	if ((spec_params & ASP_STAND_SCARED) == ASP_STAND_SCARED)
	{
		anim().SetCurAnim(eAnimLookAround);
		return;
	}
}
