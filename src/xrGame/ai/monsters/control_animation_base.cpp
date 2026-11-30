#include "StdAfx.h"
#include "control_animation_base.h"
#include "../../../xrCore/Kernel/EngineExternal.h"
#include "control_direction_base.h"
#include "control_movement_base.h"
#include "basemonster/base_monster.h"
#include "../../PHMovementControl.h"
#include "anim_triple.h"
#include "../../../Include/xrRender/KinematicsAnimated.h"
#include "../../detail_path_manager.h"
#include "monster_velocity_space.h"
#include "monster_event_manager.h"
#include "control_jump.h"
#include "../../sound_player.h"
#include "../../../xrEngine/GameMtlLib.h"
#include "../../Actor.h"

// DEBUG purpose only
const char *dbg_action_name_table[] = {
	"ACT_STAND_IDLE",
		"ACT_SIT_IDLE",
		"ACT_LIE_IDLE",
		"ACT_WALK_FWD",
		"ACT_WALK_BKWD",
		"ACT_RUN",
		"ACT_EAT",
		"ACT_SLEEP",
		"ACT_REST",
		"ACT_DRAG",
		"ACT_ATTACK",
		"ACT_STEAL",
		"ACT_LOOK_AROUND",
		"ACT_JUMP"
};	

void   SCurrentAnimationInfo::set_motion (EMotionAnim new_motion)
{
	motion = new_motion;
}

CControlAnimationBase::CControlAnimationBase()
{
	m_override_animation		=	eAnimUndefined;
	m_override_animation_index	=	(u32)-1;

	init_anim_storage		();
}

CControlAnimationBase::~CControlAnimationBase()
{
	free_anim_storage		();
}

void CControlAnimationBase::reinit()
{
	inherited::reinit		();

	m_tAction				= ACT_STAND_IDLE;
	spec_params				= 0;

	fx_time_last_play		= 0;

	accel_init				();

	aa_time_last_attack		= 0;

	// обновить количество анимаций
	m_anim_motion_map.clear	();
	UpdateAnimCount			();
	ConfigureSearchInspection();

	// инициализация информации о текущей анимации
	m_cur_anim.set_motion			(eAnimStandIdle);
	m_cur_anim.index			= 0;
	m_cur_anim.time_started		= 0;
	m_cur_anim.speed._set_current	(-1.f);
	m_cur_anim.speed._set_target	(-1.f);
	m_cur_anim.blend			= 0;
	m_cur_anim.speed_change_vel	= 1.f;

	prev_motion					= cur_anim_info().get_motion(); 

	m_prev_character_velocity	= 0.01f;

	spec_anim					= eAnimUndefined;

	// test
	m_man->capture				(this, ControlCom::eControlAnimation);
	m_man->subscribe			(this, ControlCom::eventAnimationSignal);

	AA_reload					(pSettings->r_string(*(m_object->cNameSect()), "attack_params"));

	braking_mode				= false;

	m_state_attack				= false;
	m_override_animation		= eAnimUndefined;
	m_override_animation_index	= (u32)-1;
}

void CControlAnimationBase::on_start_control(ControlCom::EControlType type)
{
	switch (type) {
	case ControlCom::eControlAnimation: 
		m_man->subscribe	(this, ControlCom::eventAnimationEnd);	
		m_state_attack		= false;
		select_animation	();
		break;
	}
}

void CControlAnimationBase::on_stop_control	(ControlCom::EControlType type)
{
	switch (type) {
	case ControlCom::eControlAnimation: 
		m_man->unsubscribe	(this, ControlCom::eventAnimationEnd); 
		m_state_attack		= false;
		break;
	}
}

void CControlAnimationBase::on_event(ControlCom::EEventType type, ControlCom::IEventData *data)
{
	switch (type) {
	case ControlCom::eventAnimationEnd:
		if (m_object->IsEnemyInCar())
		{
			m_state_attack = false;
			if (m_tAction == ACT_ATTACK)
			{
				// A stationary car target would otherwise leave the monster
				// on the last attack frame. Restart the attack while the
				// action is still an attack; if the state switched to run,
				// update() selects the run motion instead.
				SetCurAnim(eAnimAttack);
				select_animation(true);
			}
			else if (cur_anim_info().get_motion() != eAnimAttack)
				select_animation(true);
		}
		else
		{
			// Preserve the original behaviour for non-car enemies.
			select_animation(true);
			m_state_attack = false;
		}
		break;
	case ControlCom::eventAnimationSignal:	
		{
			SAnimationSignalEventData *event_data = (SAnimationSignalEventData *)data;
			if (event_data->event_id == CControlAnimation::eAnimationHit) check_hit(event_data->motion,event_data->time_perc);	break;
		}
	}
}

float CControlAnimationBase::get_animation_length (EMotionAnim anim, u32 index) const
{
	MotionID	motion;
	float		length;
	bool		res						=	get_animation_info(anim, index, motion, length);
	R_ASSERT								(res);
	return									length;
}

bool CControlAnimationBase::get_animation_info (EMotionAnim anim, u32 index, MotionID& motion, float& length) const
{
	SAnimItem*				anim_it		=	m_anim_storage[anim];
	if ( !anim_it )
	{
		return								false;
	}

	char  index_string_buffer[128];
	string256 animation_name_buffer = {};
	if (anim_it->target_name[anim_it->target_name.size() - 1] == '_') {
		xr_strconcat(animation_name_buffer, anim_it->target_name.c_str(), _itoa(index, index_string_buffer, 10));
	}
	else {
		xr_strconcat(animation_name_buffer, anim_it->target_name.c_str());
	}

	IKinematicsAnimated*	animated	= m_object->Visual()->dcast_PKinematicsAnimated();
	if ( !animated )
	{
		return								false;
	}

	motion								=	animated->ID_Cycle_Safe(animation_name_buffer);

	length								=	animated->get_animation_length(motion);
	return									true;
}

float CControlAnimationBase::get_animation_hit_time (EMotionAnim anim, u32 index) const
{
	float const error_default_return_value	=	0.5f;
	float		animation_time;
	MotionID	motion;
	bool		res				=	get_animation_info (anim, index, motion, animation_time);
	VERIFY							(res);
	if ( !res )
	{
		return						error_default_return_value;
	}

	for ( AA_VECTOR::const_iterator it	=	m_attack_anims.begin(); 
									it	!=	m_attack_anims.end(); 
									++it )
	{
		if ( it->motion == motion )
		{
			return it->time * animation_time;
		}
	}

	VERIFY							( false );
	return							error_default_return_value;
}

u32 CControlAnimationBase::get_animation_variants_count (EMotionAnim anim) const
{
	SAnimItem *anim_it = m_anim_storage[anim];
	VERIFY(anim_it);
	return anim_it->count;
}

void CControlAnimationBase::select_animation(bool anim_end)
{
	// start new animation
	SControlAnimationData		*ctrl_data = (SControlAnimationData*)m_man->data(this, ControlCom::eControlAnimation); 
	if (!ctrl_data) return;

	if (m_state_attack && !anim_end) return;
	
	if (cur_anim_info().get_motion() == eAnimAttack) m_state_attack = true;
	else m_state_attack = false;

	
	// перекрыть все определения и установть анимацию
	m_object->ForceFinalAnimation();

	// получить элемент SAnimItem, соответствующий текущей анимации
	SAnimItem *anim_it = m_anim_storage[cur_anim_info().get_motion()];
	VERIFY(anim_it);

	// определить необходимый индекс
	int index;

	if ( m_override_animation == cur_anim_info().get_motion()
							&&
		 m_override_animation_index != (u32)-1 )
	{
		VERIFY							(anim_it->count != 0);
		VERIFY							(m_override_animation_index < anim_it->count);
		index						=	m_override_animation_index;
	}
	else if ( anim_it->spec_id != -1 ) 
	{
		index						=	anim_it->spec_id;
	}
	else 
	{
		VERIFY							(anim_it->count != 0);
		index						=	::Random.randI(anim_it->count);
	}

	// установить анимацию	
	string128	s1,s2;
	const char* animation_name_buffer;
	if (anim_it->target_name[anim_it->target_name.size() - 1] == '_') {
		animation_name_buffer = xr_strconcat(s2, *anim_it->target_name, itoa(index, s1, 10));
	}
	else {
		animation_name_buffer = anim_it->target_name.c_str();
	}
	MotionID	cur_anim		= m_object->Visual()->dcast_PKinematicsAnimated()->ID_Cycle_Safe(animation_name_buffer);
	if ( !cur_anim.valid() )
	{
		FATAL(s2);
	}

	// Setup Com
	ctrl_data->global.set_motion (cur_anim);
	ctrl_data->global.actual	= false;
	ctrl_data->set_speed		(m_cur_anim.speed._get_target());

	// Заполнить текущую анимацию
	string64	st,tmp;
	xr_strconcat(st,*anim_it->target_name,_itoa(index,tmp,10));
	//	xr_sprintf		(st, "%s%d", *anim_it->second.target_name, index);
	m_cur_anim.name				= st; 
	m_cur_anim.index			= u8(index);
	m_cur_anim.time_started		= Device.dwTimeGlobal;
	m_cur_anim.speed._set_current	(1.f);
	m_cur_anim.speed._set_target	(-1.f);
}

// проверить существует ли переход из анимации from в to
bool CControlAnimationBase::CheckTransition(EMotionAnim from, EMotionAnim to)
{
	if (!m_man->check_start_conditions(ControlCom::eControlSequencer)) return false;

	// поиск соответствующего перехода
	bool		b_activated	= false;
	EMotionAnim cur_from = from; 
	EPState		state_from	= GetState(cur_from);
	EPState		state_to	= GetState(to);

	TRANSITION_ANIM_VECTOR_IT I = m_tTransitions.begin();
	bool bVectEmpty = m_tTransitions.empty();

	while (!bVectEmpty) {		// вход в цикл, если вектор переходов не пустой

		bool from_is_good	= ((I->from.state_used) ? (I->from.state == state_from) : (I->from.anim == cur_from));
		bool target_is_good = ((I->target.state_used) ? (I->target.state == state_to) : (I->target.anim == to));

		if (from_is_good && target_is_good) {

			//if (I->skip_if_aggressive && m_object->m_bAggressive) return;

			// переход годится
			if (!b_activated) {
				m_object->com_man().seq_init();
			}

			m_object->com_man().seq_add(get_motion_id(I->anim_transition));
			b_activated	= true;	


			if (I->chain) {
				cur_from	= I->anim_transition;
				state_from	= GetState(cur_from);
				I = m_tTransitions.begin();			// начать сначала
				continue;
			} else break;
		}
		if (m_tTransitions.end() == ++I) break;
	}

	if (b_activated) {
		m_object->com_man().seq_switch		();
		return true;
	}

	return false;
}

void CControlAnimationBase::CheckReplacedAnim()
{
	for (REPLACED_ANIM_IT it=m_tReplacedAnims.begin(); m_tReplacedAnims.end()!=it ;++it) 
		if ((cur_anim_info().get_motion() == it->cur_anim) && (*(it->flag) == true)) { 
			cur_anim_info().set_motion (it->new_anim);
			return;
		}
}

SAAParam &CControlAnimationBase::AA_GetParams(const char* anim_name)
{
	// искать текущую анимацию в AA_VECTOR
	MotionID motion = m_object->Visual()->dcast_PKinematicsAnimated()->LL_MotionID(anim_name);

	for (AA_VECTOR_IT it = m_attack_anims.begin(); it != m_attack_anims.end(); it++) {
		if (it->motion == motion) return (*it);
	}
	
	VERIFY3(false, "Error! No animation in AA_VECTOR! Animation = ", anim_name);
	return (*(m_attack_anims.begin()));
}

SAAParam &CControlAnimationBase::AA_GetParams(MotionID motion, float time_perc)
{
	// искать текущую анимацию в AA_VECTOR
	for (AA_VECTOR_IT it = m_attack_anims.begin(); it != m_attack_anims.end(); it++) {
		if ((it->motion == motion) && (it->time == time_perc)) return (*it);
	}

	VERIFY2(false, "Error! No animation in AA_VECTOR! Animation = [UNKNOWN]");
	return (*(m_attack_anims.begin()));
}

EPState	CControlAnimationBase::GetState (EMotionAnim a)
{
	// найти анимацию 
	SAnimItem *item_it = m_anim_storage[a];
	VERIFY2(item_it, make_string<const char*>("animation not found in m_anim_storage!"));

	return item_it->pos_state;
}

#define FX_CAN_PLAY_MIN_INTERVAL	50

void CControlAnimationBase::FX_Play(EHitSide side, float amount)
{
	if (fx_time_last_play + FX_CAN_PLAY_MIN_INTERVAL > m_object->m_dwCurrentTime) return;

	SAnimItem *anim_it = m_anim_storage[cur_anim_info().get_motion()];
	VERIFY(anim_it);

	clamp(amount,0.f,1.f);

	shared_str	*p_str = 0;
	switch (side) {
		case eSideFront:	p_str = &anim_it->fxs.front;	break;
		case eSideBack:		p_str = &anim_it->fxs.back;	break;
		case eSideLeft:		p_str = &anim_it->fxs.left;	break;
		case eSideRight:	p_str = &anim_it->fxs.right;	break;
	}

	if (p_str && p_str->size()) 
	{
		if (anim_it->fxs.may_not_exist[side])
			m_object->Visual()->dcast_PKinematicsAnimated()->PlayFX_Safe(*(*p_str), amount);
		else
			m_object->Visual()->dcast_PKinematicsAnimated()->PlayFX(*(*p_str), amount);
	}

	fx_time_last_play = m_object->m_dwCurrentTime;
}

float CControlAnimationBase::GetAnimSpeed(EMotionAnim anim)
{
	SAnimItem *anim_it = m_anim_storage[anim];
	VERIFY(anim_it);

	CMotionDef			*def = get_motion_def(anim_it, 0);

	return				(def->Dequantize(def->speed));
}


bool CControlAnimationBase::IsTurningCurAnim()
{
	SAnimItem *item_it = m_anim_storage[cur_anim_info().get_motion()];
	VERIFY2(item_it, make_string<const char*>("animation not found in m_anim_storage!"));;

	if (!fis_zero(item_it->velocity.velocity.angular_real)) return true;
	return false;
}

bool CControlAnimationBase::IsStandCurAnim()
{
	SAnimItem *item_it = m_anim_storage[cur_anim_info().get_motion()];
	VERIFY2(item_it, make_string<const char*>("animation not found in m_anim_storage!"));;

	if (fis_zero(item_it->velocity.velocity.linear)) return true;
	return false;
}


EAction CControlAnimationBase::VelocityIndex2Action(u32 velocity_index)
{
	switch (velocity_index) {
		case MonsterMovement::eVelocityParameterStand:			return ACT_STAND_IDLE;
		case MonsterMovement::eVelocityParameterWalkNormal:		return ACT_WALK_FWD;
		case MonsterMovement::eVelocityParameterRunNormal:		return ACT_RUN;
		case MonsterMovement::eVelocityParameterWalkDamaged:	return ACT_WALK_FWD;
		case MonsterMovement::eVelocityParameterRunDamaged:		return ACT_RUN;
		case MonsterMovement::eVelocityParameterSteal:			return ACT_STEAL;
		case MonsterMovement::eVelocityParameterDrag:			return ACT_DRAG;
		case MonsterMovement::eVelocityParameterWalkSmelling:	return ACT_HOME_WALK_SMELLING;
		case MonsterMovement::eVelocityParameterWalkGrowl:		return ACT_HOME_WALK_GROWL;
			//jump
		//case MonsterMovement::eBloodsuckerVelocityParameterJumpGround:	return ACT_JUMP;
		case MonsterMovement::eVelocityParameterInvisible:		return ACT_RUN;
	}

	return m_object->CustomVelocityIndex2Action(velocity_index);
}

EAction CControlAnimationBase::GetActionFromPath()
{
	EAction action;

	u32 cur_point_velocity_index = m_object->movement().detail().path()[m_object->movement().detail().curr_travel_point_index()].velocity;
	action = VelocityIndex2Action(cur_point_velocity_index);

	u32 next_point_velocity_index = u32(-1);
	if (m_object->movement().detail().path().size() > m_object->movement().detail().curr_travel_point_index() + 1) 
		next_point_velocity_index = m_object->movement().detail().path()[m_object->movement().detail().curr_travel_point_index() + 1].velocity;

	if ((cur_point_velocity_index == MonsterMovement::eVelocityParameterStand) && (next_point_velocity_index != u32(-1))) {
		if (!m_object->control().direction().is_turning(deg(1))) 
			action = VelocityIndex2Action(next_point_velocity_index);
	}

	return action;
}



//////////////////////////////////////////////////////////////////////////
// Debug

const char* CControlAnimationBase::GetAnimationName(EMotionAnim anim)
{
	SAnimItem *item_it = m_anim_storage[anim];
	VERIFY2(item_it, make_string<const char*>("animation not found in m_anim_storage!"));;

	return *item_it->target_name;
}

const char* CControlAnimationBase::GetActionName(EAction action)
{
	return dbg_action_name_table[action];
}

///////////////////////////////////////////////////////////////////////////////////////

void CControlAnimationBase::ValidateAnimation()
{
	SAnimItem *item_it = m_anim_storage[cur_anim_info().get_motion()];

	bool is_moving_anim		= !fis_zero(item_it->velocity.velocity.linear);
	bool is_moving_on_path	= m_object->control().path_builder().is_moving_on_path();

	if (is_moving_on_path && is_moving_anim) {
		m_object->dir().use_path_direction(cur_anim_info().get_motion() == eAnimDragCorpse);
		return;
	}

	if (!is_moving_on_path && is_moving_anim) {
		cur_anim_info().set_motion(eAnimStandIdle);
		m_object->move().stop				();
		return;
	}

	if (is_moving_on_path && !is_moving_anim) {
		m_object->move().stop				();
		return;
	}

	if (!m_object->control().direction().is_turning() && 
		((cur_anim_info().get_motion() == eAnimStandTurnLeft) || 
		 (cur_anim_info().get_motion() == eAnimStandTurnRight))) {
		cur_anim_info().set_motion(eAnimStandIdle);
		return;
	}
}

///////////////////////////////////////////////////////////////////////////////////////
void CControlAnimationBase::UpdateAnimCount()
{
	IKinematicsAnimated *skel = m_object->Visual()->dcast_PKinematicsAnimated();
	xr_vector<u32> subjectsToDelete;

	for (ANIM_ITEM_VECTOR_IT it = m_anim_storage.begin(); it != m_anim_storage.end(); it++)	{
		if (!(*it))
		{
			continue;
		}

		// проверить, были ли уже загружены данные
		if ((*it)->count != 0)
		{
			continue;
		}

		string128	s, s_temp; 
		u8 count = 0;

		for (int i=0; ; ++i) {
			xr_strconcat(s_temp, *((*it)->target_name),_itoa(i,s,10));
			const char*		name	= s_temp;
			MotionID	id		= skel->ID_Cycle_Safe(name);

			if (id.valid())  {
				count++;
				AddAnimTranslation(id,name);
			}
			else break;
		}
		if (!count) {
			MotionID	id = skel->ID_Cycle_Safe(((*it)->target_name));
			if (id.valid()) {
				count++;
				AddAnimTranslation(id, *((*it)->target_name));
			}
		}

		if (count != 0)
		{
			(*it)->count = count;
		}
		else if ((*it)->target_may_not_exist)
		{
			subjectsToDelete.push_back(std::distance(m_anim_storage.begin(), it));
		}
		else {
			xr_sprintf(s, "Error! No animation: %s for monster %s", *((*it)->target_name), *m_object->cName());
			R_ASSERT2(count != 0, s);
		} 
	}
	for (u32 idx : subjectsToDelete)
	{
		xr_delete(m_anim_storage[idx]);
		while (true)
		{
			auto it = std::find_if(m_tReplacedAnims.begin(), m_tReplacedAnims.end(), [idx](const SReplacedAnim& ranim)
				{
					return ranim.cur_anim == idx || ranim.new_anim == idx;
				});
			if (it == m_tReplacedAnims.end())
				break;
			m_tReplacedAnims.erase(it);
		}
	}
}

void   CControlAnimationBase::SetCurAnim (EMotionAnim a)
{
	cur_anim_info().set_motion(a);
}

CMotionDef *CControlAnimationBase::get_motion_def(SAnimItem *it, u32 index)
{
	string128			s1,s2;
	IKinematicsAnimated	*skeleton_animated = m_object->Visual()->dcast_PKinematicsAnimated();
	const MotionID		&motion_id = skeleton_animated->ID_Cycle_Safe(xr_strconcat(s2,*it->target_name,_itoa(index,s1,10)));
	return				(skeleton_animated->LL_GetMotionDef(motion_id));
}

void CControlAnimationBase::AddAnimTranslation(const MotionID &motion, const char* str)
{
	m_anim_motion_map.insert(std::make_pair(motion, str));	
}
shared_str CControlAnimationBase::GetAnimTranslation(const MotionID &motion)
{
	shared_str				ret_value;

	ANIM_TO_MOTION_MAP_IT	anim_it = m_anim_motion_map.find(motion);
	if (anim_it != m_anim_motion_map.end()) ret_value = anim_it->second;

	return ret_value;
}

MotionID CControlAnimationBase::get_motion_id(EMotionAnim a, u32 index)
{
	// получить элемент SAnimItem, соответствующий текущей анимации
	SAnimItem *anim_it = m_anim_storage[a];
	VERIFY(anim_it);

	// определить необходимый индекс
	if (index == u32(-1)) {
		if (-1 != anim_it->spec_id) index = anim_it->spec_id;
		else {
			VERIFY(anim_it->count != 0);
			index = ::Random.randI(anim_it->count);
		}
	}

	string128			s1,s2;
	return				(m_object->Visual()->dcast_PKinematicsAnimated()->ID_Cycle_Safe(xr_strconcat(s2,*anim_it->target_name,_itoa(index,s1,10))));
}

void CControlAnimationBase::stop_now()
{
	m_object->move().stop			();
//	m_object->path().disable_path	();
}

void CControlAnimationBase::set_animation_speed()
{
	// Setup Com
	SControlAnimationData		*ctrl_data = (SControlAnimationData*)m_man->data(this, ControlCom::eControlAnimation); 
	if (!ctrl_data) return;
	ctrl_data->set_speed		(m_cur_anim.speed._get_target() );
}

class ray_query_param {
public:
	const CBaseMonster* m_holder;
	const CEntityAlive* m_enemy;
	const CObject* m_car;
	bool m_can_hit_enemy;

	IC ray_query_param(const CBaseMonster* holder, const CEntityAlive* enemy) {
		m_holder = holder;
		m_enemy = enemy;
		m_car = nullptr;
		m_can_hit_enemy = false;
	}
};

ICF static bool check_hit_trace_callback(const collide::rq_result& result, LPVOID params)
{
	ray_query_param* param = (ray_query_param*)params;
	if (!result.IsStatic())
	{
		const CBaseMonster* monster = const_cast<CObject*>(result.GetDynamic())->cast_base_monster();
		const CEntityAlive* entity_alive = const_cast<CObject*>(result.GetDynamic())->cast_entity_alive();
		if (monster == param->m_holder)
		{
			return true;
		}
		else if (param->m_car && result.GetDynamic() == param->m_car)
		{
			param->m_can_hit_enemy = true;
		}
		else if (entity_alive == param->m_enemy)
		{
			param->m_can_hit_enemy = true;
		}
	}
	else
	{
		auto& T = result.GetStatic()->get_tris()[result.element];
		if (GMLib.GetMaterialByIdx(T.material)->Flags.is(SGameMtl::flPassable))
		{
			return true;
		}
	}

	return false;
}

void CControlAnimationBase::check_hit(MotionID motion, float time_perc)
{
	if (!m_object->EnemyMan.get_enemy()) return;
	const CEntityAlive *enemy = m_object->EnemyMan.get_enemy();

	SAAParam &params		= AA_GetParams(motion,time_perc);
	
	m_object->sound().play	(MonsterSound::eMonsterSoundAttackHit);

	bool should_hit = true;
	bool skip_hit_trace = false;
	const bool enemy_in_car = m_object->IsEnemyInCar();
	Fvector attack_point;
	float attack_distance = 0.f;

	if (enemy_in_car)
	{
		// The actor inside the car is hit through the car body. Use the
		// nearest point of the car's oriented bounding box: a ray to the car
		// root reports a longer, oblique distance and makes attacks fail even
		// when the monster is already at the body.
		CObject* Car = m_object->GetEnemyCarObject();
		attack_point = m_object->GetEnemyAttackPosition();
		attack_distance = attack_point.distance_to(m_object->Position());

		if (params.dist <= EPS_L || attack_distance > params.dist)
			should_hit = false;
		else
		{
			// The distance to the car body and the field of hit already
			// validate the attack. The generic trace can stop on terrain or
			// on a vehicle helper collision before reaching the car itself,
			// so it must not reject a valid car hit.
			if (attack_distance <= EPS_L)
			{
				if (Car != nullptr)
					attack_point = Car->Position();
				if (attack_point.distance_to(m_object->Position()) <= EPS_L)
					attack_point.mad(m_object->Position(), m_object->Direction(), 1.f);
			}
			skip_hit_trace = true;
		}
	}
	else
	{
		attack_point = m_object->GetEnemyAttackPosition();
		Fvector attack_dir;
		attack_dir.sub(attack_point, m_object->Position());
		attack_distance = attack_dir.magnitude();
		if (attack_distance > params.dist || attack_distance < EPS_L)
			should_hit = false;
	}

	Fvector d;
	d.sub(attack_point, m_object->Position());

	// проверка на  Field-Of-Hit
	float my_h,my_p;
	float h,p;

	m_object->Direction().getHP(my_h,my_p);
	d.getHP(h,p);
	
	float from	= angle_normalize(my_h + params.foh.from_yaw);
	float to	= angle_normalize(my_h + params.foh.to_yaw);
	
	if (!is_angle_between(h, from, to)) 
		should_hit = false;

	from		= angle_normalize(my_p + params.foh.from_pitch);
	to			= angle_normalize(my_p + params.foh.to_pitch);

	if (!is_angle_between(p, from, to)) 
		should_hit = false;

	CEntityAlive* not_const_enemy = const_cast<CEntityAlive*>(enemy);
	const CActor* pA = not_const_enemy != nullptr ? not_const_enemy->cast_actor() : nullptr;
	CObject* Car = m_object->GetEnemyCarObject();
	if (should_hit && !skip_hit_trace && (pA || Car)) {
		Fvector C, enemy_center;
		m_object->Center(C);
		enemy->Center(enemy_center);
		Fvector dir;
		const Fvector& target = enemy_in_car ? attack_point : enemy_center;
		dir.sub(target, C);
		if (dir.magnitude() < EPS_L)
		{
			should_hit = false;
		}
		else
		{
			dir.normalize();
			collide::rq_results RQR;
			collide::ray_defs RD(C, dir, params.dist, CDB::OPT_CULL, collide::rqtBoth);
			ray_query_param params(m_object, enemy);
			params.m_car = Car;
			Level().ObjectSpace.RayQuery(RQR, RD, check_hit_trace_callback, &params, nullptr, m_object);
			should_hit = params.m_can_hit_enemy;
		}
	}

#ifndef MASTER_GOLD
	extern bool g_ai_monster_car_debug;
	if (enemy_in_car && g_ai_monster_car_debug)
	{
		Msg("~ [carhit] mon=%s hit=%d dist=%.2f params=%.2f",
			m_object->cNameSect().c_str(), should_hit ? 1 : 0, attack_distance, params.dist);
	}
#endif

	if (should_hit) 
		m_object->HitEntity(enemy, params.hit_power, params.impulse, params.impulse_dir);

	m_object->MeleeChecker.on_hit_attempt(should_hit);
}

void parse_anim_params(const char* val, SAAParam &anim) 
{
	auto ParseFloatLambda = [](const char* str, float& out)
	{
		char* end;
		out = std::strtof(str, &end);
		return (*end == ',') ? end + 1 : end;
	};

	const char* ptr = val;
	ptr = ParseFloatLambda(ptr, anim.time);
	ptr = ParseFloatLambda(ptr, anim.hit_power);
	ptr = ParseFloatLambda(ptr, anim.impulse);
	ptr = ParseFloatLambda(ptr, anim.impulse_dir.x);
	ptr = ParseFloatLambda(ptr, anim.impulse_dir.y);
	ptr = ParseFloatLambda(ptr, anim.impulse_dir.z);
	ptr = ParseFloatLambda(ptr, anim.foh.from_yaw);
	ptr = ParseFloatLambda(ptr, anim.foh.to_yaw);
	ptr = ParseFloatLambda(ptr, anim.foh.from_pitch);
	ptr = ParseFloatLambda(ptr, anim.foh.to_pitch);
	ParseFloatLambda(ptr, anim.dist);

	anim.impulse_dir.normalize();

	float clamp_val = PI_DIV_2 - EPS_L;
	clamp(anim.foh.from_yaw,	-clamp_val, clamp_val);
	clamp(anim.foh.to_yaw,		-clamp_val, clamp_val);
	clamp(anim.foh.from_pitch,	-clamp_val, clamp_val);
	clamp(anim.foh.to_pitch,	-clamp_val, clamp_val);

}

void CControlAnimationBase::AA_reload(const char* section)
{
	if (!pSettings->section_exist(section)) return;

	m_attack_anims.clear();

	SAAParam anim;
	const char* anim_name, * val;

	IKinematicsAnimated* skel_animated = m_object->Visual()->dcast_PKinematicsAnimated();

	for (u32 i = 0; pSettings->r_line(section, i, &anim_name, &val); ++i)
	{
		anim.motion = skel_animated->LL_MotionID(anim_name);
		if (!anim.motion.valid())	continue;

		// check if it is compound (if there is one item, mean it as a section)
		if (_GetItemCount(val) == 1) 
		{
			const char* compound_section = val;
			const char* unused_line_name;

			for (u32 k = 0; pSettings->r_line(compound_section, k, &unused_line_name, &val); ++k)
			{
				parse_anim_params(val, anim);

				m_attack_anims.push_back(anim);
				m_man->animation().add_anim_event(anim.motion, anim.time, CControlAnimation::eAnimationHit);
			}
		}
		else
		{
			parse_anim_params(val, anim);

			m_attack_anims.push_back(anim);
			m_man->animation().add_anim_event(anim.motion, anim.time, CControlAnimation::eAnimationHit);
		}
	}
}

void CControlAnimationBase::init_anim_storage()
{
	m_anim_storage.reserve(eAnimCount);
	for (u32 i=0; i<eAnimCount; i++)
		m_anim_storage.push_back((SAnimItem *)0);
}

void CControlAnimationBase::free_anim_storage()
{
	for (u32 i=0; i<eAnimCount; i++) {
		SAnimItem *item = m_anim_storage[i];
		if (item) {
			xr_delete			(item);
			m_anim_storage[i]	= 0;
		}
	}
}

void CControlAnimationBase::ConfigureSearchInspection()
{
	SearchInspectionAvailable = false;
	SearchInspectionAction = ACT_LOOK_AROUND;
	SearchInspectionDuration = 1000;
	if (!EngineExternal()[EEngineExternalMonstersLogic::EnableMonsterFactionEnemySharingIsolation] ||
		!m_object->Behavior.Enabled || !m_object->Behavior.Sniff || !m_object->Visual())
	{
		return;
	}
	IKinematicsAnimated* Skeleton = m_object->Visual()->dcast_PKinematicsAnimated();
	if (!Skeleton)
	{
		return;
	}
	const char* Configured = pSettings->read_if_exists<str_c>(*m_object->cNameSect(), "monster_search_animation", "auto");
	const bool Auto = !Configured[0] || xr_strcmp(Configured, "auto") == 0;
	const auto Walking = m_tMotions.find(ACT_HOME_WALK_SMELLING);
	if (Auto && Walking != m_tMotions.end() && u32(Walking->second.anim) < m_anim_storage.size())
	{
		const SAnimItem* Item = m_anim_storage[Walking->second.anim];
		if (Item && Item->count && Item->velocity.velocity.linear > EPS_L)
		{
			SearchInspectionAvailable = true;
			SearchInspectionAction = ACT_HOME_WALK_SMELLING;
			SearchInspectionDuration = 600;
			return;
		}
	}
	const char* Choices[] = {"stand_look_around_", "stand_check_corpse_", "stand_search_", "stand_smell_"};
	const char* Selected = nullptr;
	for (u32 Index = 0; Index < (Auto ? 4u : 1u); ++Index)
	{
		const char* Name = Auto ? Choices[Index] : Configured;
		string256 First;
		xr_strconcat(First, Name, "0");
		if (Skeleton->ID_Cycle_Safe(First).valid() || Skeleton->ID_Cycle_Safe(Name).valid())
		{
			Selected = Name;
			break;
		}
	}
	if (!Selected)
	{
		return;
	}
	// Reuse the normal interruptible look action, never a forced animation sequence.
	xr_delete(m_anim_storage[eAnimLookAround]);
	SVelocityParam Idle;
	AddAnim(eAnimLookAround, Selected, -1, &Idle, PS_STAND);
	m_tMotions.erase(ACT_LOOK_AROUND);
	LinkAction(ACT_LOOK_AROUND, eAnimLookAround);
	UpdateAnimCount();
	SearchInspectionAvailable = true;
	SearchInspectionDuration = u32(std::clamp(get_animation_length(eAnimLookAround, 0) * 1000.f, 1000.f, 5000.f));
}
