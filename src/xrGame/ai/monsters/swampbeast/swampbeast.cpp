#include "StdAfx.h"
#include "swampbeast.h"
#include "swampbeast_state_manager.h"
#include "../monster_velocity_space.h"
#include "../control_animation_base.h"
#include "../control_movement_base.h"

CAI_SwampBeast::CAI_SwampBeast()
{
	StateMan = new CStateManagerSwampBeast(this);

	m_fEyeShiftYaw = PI / 6.0f;

	CControlled::init_external(this);
}

CAI_SwampBeast::~CAI_SwampBeast()
{
	xr_delete(StateMan);
}

void CAI_SwampBeast::Load(const char* section)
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
	SVelocityParam& VelocityDrag = move().get_velocity(MonsterMovement::eVelocityParameterDrag);

	anim().AddAnim(eAnimStandIdle, "stand_idle_", -1, &VelocityNone, PS_STAND);
	anim().AddAnim(eAnimStandTurnLeft, "stand_turn_ls_", -1, &VelocityTurn, PS_STAND);
	anim().AddAnim(eAnimStandTurnRight, "stand_turn_rs_", -1, &VelocityTurn, PS_STAND);

	anim().AddAnim(eAnimLieIdle, "lie_idle_", -1, &VelocityNone, PS_LIE);
	anim().AddAnim(eAnimSleep, "lie_idle_", -1, &VelocityNone, PS_LIE);

	anim().AddAnim(eAnimWalkFwd, "stand_walk_fwd_", -1, &VelocityWalk, PS_STAND);
	anim().AddAnim(eAnimWalkDamaged, "stand_walk_fwd_dmg_", -1, &VelocityWalkDamaged, PS_STAND);

	anim().AddAnim(eAnimRun, "stand_run_", -1, &VelocityRun, PS_STAND);
	anim().AddAnim(eAnimRunDamaged, "stand_run_dmg_", -1, &VelocityRunDamaged, PS_STAND);

	anim().AddAnim(eAnimAttack, "stand_attack_", -1, &VelocityTurn, PS_STAND);
	anim().AddAnim(eAnimAttackFromBack, "stand_attack_back_", -1, &VelocityNone, PS_STAND);
	anim().AddAnim(eAnimCheckCorpse, "stand_eat_", 1, &VelocityNone, PS_STAND);

	anim().AddAnim(eAnimEat, "stand_eat_", -1, &VelocityNone, PS_STAND);
	anim().AddAnim(eAnimDie, "stand_die_", -1, &VelocityNone, PS_STAND);

	anim().AddAnim(eAnimStandLieDown, "stand_lie_down_", -1, &VelocityNone, PS_STAND);
	anim().AddAnim(eAnimLieStandUp, "lie_stand_up_", -1, &VelocityNone, PS_LIE);

	anim().AddAnim(eAnimSteal, "stand_crawl_", -1, &VelocitySteal, PS_STAND);
	anim().AddAnim(eAnimDragCorpse, "stand_drag_", -1, &VelocityDrag, PS_STAND);

	anim().AddAnim(eAnimScared, "stand_scared_", -1, &VelocityNone, PS_STAND);
	anim().AddAnim(eAnimThreaten, "stand_threaten_", -1, &VelocityNone, PS_STAND);

	anim().AddTransition(PS_STAND, PS_LIE, eAnimStandLieDown, false);
	anim().AddTransition(PS_LIE, PS_STAND, eAnimLieStandUp, false, SKIP_IF_AGGRESSIVE);

	anim().LinkAction(ACT_STAND_IDLE, eAnimStandIdle);
	anim().LinkAction(ACT_SIT_IDLE, eAnimLieIdle);
	anim().LinkAction(ACT_LIE_IDLE, eAnimLieIdle);
	anim().LinkAction(ACT_WALK_FWD, eAnimWalkFwd);
	anim().LinkAction(ACT_WALK_BKWD, eAnimWalkFwd);
	anim().LinkAction(ACT_RUN, eAnimRun);
	anim().LinkAction(ACT_EAT, eAnimEat);
	anim().LinkAction(ACT_SLEEP, eAnimSleep);
	anim().LinkAction(ACT_REST, eAnimLieIdle);
	anim().LinkAction(ACT_DRAG, eAnimDragCorpse);
	anim().LinkAction(ACT_ATTACK, eAnimAttack);
	anim().LinkAction(ACT_STEAL, eAnimSteal);
	anim().LinkAction(ACT_LOOK_AROUND, eAnimScared);

#ifdef DEBUG
	anim().accel_chain_test();
#endif

	PostLoad(section);
}

void CAI_SwampBeast::CheckSpecParams(u32 spec_params)
{
	if ((spec_params & ASP_DRAG_CORPSE) == ASP_DRAG_CORPSE)
	{
		anim().SetCurAnim(eAnimDragCorpse);
	}

	if ((spec_params & ASP_CHECK_CORPSE) == ASP_CHECK_CORPSE)
	{
		com_man().seq_run(anim().get_motion_id(eAnimCheckCorpse));
	}

	if ((spec_params & ASP_BACK_ATTACK) == ASP_BACK_ATTACK)
	{
		com_man().seq_run(anim().get_motion_id(eAnimAttackFromBack));
	}

	if ((spec_params & ASP_THREATEN) == ASP_THREATEN)
	{
		anim().SetCurAnim(eAnimThreaten);
	}
}
