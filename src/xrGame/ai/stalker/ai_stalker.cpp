////////////////////////////////////////////////////////////////////////////
//	Module 		: ai_stalker.cpp
//	Created 	: 25.02.2003
//  Modified 	: 25.02.2003
//	Author		: Dmitriy Iassenev
//	Description : AI Behaviour for monster "Stalker"
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "pch_script.h"
#include "ai_stalker.h"
#include "../ai_monsters_misc.h"
#include "../../Weapon.h"
#include "../../Hit.h"
#include "../../PHDestroyable.h"
#include "../../CharacterPhysicsSupport.h"
#include "../../script_entity_action.h"
#include "../../game_level_cross_table.h"
#include "../../game_graph.h"
#include "../../Inventory.h"
#include "../../Artefact.h"
#include "../../PHMovementControl.h"
#include "../../../xrServerEntities/xrServer_Objects_ALife_Monsters.h"
#include "../../cover_evaluators.h"
#include "../../xrServer.h"
#include "../../Level.h"
#include "../../../xrEngine/xr_level_controller.h"
#include "../../../Include/xrRender/Kinematics.h"
#include "../../../xrServerEntities/character_info.h"
#include "../../Actor.h"
#include "../xrEngine/CameraBase.h"
#include "../../relation_registry.h"
#include "../../stalker_animation_manager.h"
#include "../../script_game_object.h"
#include "../../detail_path_manager.h"
#include "../../level_path_manager.h"
#include "../../cover_point.h"
#include "../../../xrPhysics/PHCharacterAvoidance.h"
#include "../../agent_manager.h"
#include "../../agent_corpse_manager.h"
#include "../../ObjectHandlerSpace.h"
#include "../../memory_manager.h"
#include "../../sight_manager.h"
#include "../../ai_object_location.h"
#include "../../stalker_movement_manager_smart_cover.h"
#include "../../EntityCondition.h"
#include "../../../xrScripts/script_engine.h"
#include "ai_stalker_impl.h"
#include "../../sound_player.h"
#include "../../stalker_sound_data.h"
#include "../../stalker_sound_data_visitor.h"
#include "ai_stalker_space.h"
#include "RbmkObjectHandlerPlanner.h"
#include "../../EffectorShot.h"
#include "../../visual_memory_manager.h"
#include "../../enemy_manager.h"
#include "../../../xrServerEntities/alife_human_brain.h"
#include "../../BoneProtections.h"
#include "../../stalker_animation_names.h"
#include "../../agent_member_manager.h"
#include "../../location_manager.h"
#include "smart_cover_animation_selector.h"
#include "smart_cover_animation_planner.h"
#include "smart_cover_planner_target_selector.h"
#include "Legacy/StalkerPlanner/stalker_planner.h"
#if USE_OLD_OBJECT_PLANNER
#include "Legacy/object_handler_planner.h"
#endif
#include "../../../xrEngine/string_table.h"

#ifdef DEBUG
#	include "../../alife_simulator.h"
#	include "../../alife_object_registry.h"
#	include "../../map_location.h"
#	include "../../map_manager.h"
#endif // DEBUG

using namespace StalkerSpace;

extern int g_AI_inactive_time;
xr_atomic_bool g_LogStalkerBehavior{false};

CAI_Stalker::CAI_Stalker			():
#if !USE_OLD_OBJECT_PLANNER
CObjectHandler(this),
#endif
	m_sniper_update_rate			(false),
	m_sniper_fire_mode				(false),
	m_take_items_enabled			(true),
	m_death_sound_enabled			(true)
{
	m_sound_user_data_visitor		= 0;
	m_movement_manager				= 0;
	m_group_behaviour				= true;
	m_boneHitProtection				= nullptr;
	m_power_fx_factor				= flt_max;
	m_wounded						= false;
#ifdef DEBUG
	m_debug_planner					= 0;
	m_dbg_hud_draw					= false;
#endif // DEBUG
	m_registered_in_combat_on_migration	= false;

	HeadLookOrientation.set(0.f, 0.f, 0.f);
	HeadLookTime = u32(-1);
	
	LoadCallbackGlobals(m_isUpdateBestWeapon, m_onUpdateBestWeaponName, "OnUpdateBestWeapon");
}

CAI_Stalker::~CAI_Stalker			()
{
	xr_delete						(m_pPhysics_support);
	xr_delete						(m_animation_manager);
	xr_delete						(m_brain);
	xr_delete						(m_sight_manager);
	xr_delete						(m_weapon_shot_effector);
	xr_delete						(m_sound_user_data_visitor);
}

void CAI_Stalker::reinit			()
{
	LastBehaviorLogTime = 0;
	CObjectHandler::reinit			(this);
	sight().reinit					();
	CCreature::reinit			();
	animation().reinit				();
//	movement().reinit				();

	if (g_Alive())
	{
		//загрузка спецевической звуковой схемы для сталкера согласно m_SpecificCharacter
		sound().sound_prefix			( //SpecificCharacter().sound_voice_prefix());
			READ_IF_EXISTS(pSettings, r_string, cNameSect().c_str(), "voice_prefix", SpecificCharacter().sound_voice_prefix())
		);
		
		LoadSounds						(*cNameSect());
	}

	m_pPhysics_support->in_Init		();
	
	m_best_item_to_kill				= 0;
	m_best_item_value				= 0.f;
	m_best_ammo						= 0;
	m_best_found_item_to_kill		= 0;
	m_best_found_ammo				= 0;
	m_item_actuality				= false;
	m_sell_info_actuality			= false;

	m_ce_close						= new CCoverEvaluatorCloseToEnemy(&movement().restrictions());
	m_ce_far						= new CCoverEvaluatorFarFromEnemy(&movement().restrictions());
	m_ce_best						= new CCoverEvaluatorBest(&movement().restrictions());
	m_ce_angle						= new CCoverEvaluatorAngle(&movement().restrictions());
	m_ce_safe						= new CCoverEvaluatorSafe(&movement().restrictions());
	m_ce_ambush						= new CCoverEvaluatorAmbush(&movement().restrictions());
	
	m_ce_close->set_inertia			(3000);
	m_ce_far->set_inertia			(3000);
	m_ce_best->set_inertia			(1000);
	m_ce_angle->set_inertia			(5000);
	m_ce_safe->set_inertia			(1000);
	m_ce_ambush->set_inertia		(3000);

	m_can_kill_enemy				= false;
	m_can_kill_member				= false;
	m_pick_distance					= 0.f;
	m_pick_frame_id					= 0;

	m_weapon_shot_random_seed		= s32(Level().timeServer_Async());

	m_best_cover					= 0;
	m_best_cover_actual				= false;
	m_best_cover_value				= flt_max;

	m_throw_actual					= false;
	m_computed_object_position		= Fvector().set(flt_max,flt_max,flt_max);
	m_computed_object_direction		= Fvector().set(flt_max,flt_max,flt_max);

	m_throw_target_position			= Fvector().set(flt_max,flt_max,flt_max);
	m_throw_ignore_object			= 0;

	m_throw_position				= Fvector().set(flt_max,flt_max,flt_max);
	m_throw_velocity				= Fvector().set(flt_max,flt_max,flt_max);

	m_throw_collide_position		= Fvector().set(flt_max,flt_max,flt_max);
	m_throw_enabled					= false;

	m_last_throw_time				= 0;

	m_can_throw_grenades			= true;
	m_throw_time_interval			= 20000;

	brain().CStalkerPlanner::m_storage.set_property	(StalkerDecisionSpace::eWorldPropertyCriticallyWounded,	false);

	{
		m_critical_wound_weights.clear	();
//		const char*							weights = pSettings->r_string(cNameSect(),"critical_wound_weights");
		const char*							weights = SpecificCharacter().critical_wound_weights();
		string16						temp;
		for (int i=0, n=_GetItemCount(weights); i<n; ++i)
			m_critical_wound_weights.push_back((float)atof(_GetItem(weights,i,temp)));
	}

	m_update_rotation_on_frame						= false;
}

void CAI_Stalker::LoadSounds		(const char* section)
{
	const char*							head_bone_name = pSettings->r_string(section,"bone_head");
	sound().add						(pSettings->r_string(section,"sound_death"),						100, SOUND_TYPE_MONSTER_DYING,		0, u32(eStalkerSoundMaskDie),						eStalkerSoundDie,						head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_anomaly_death"),				100, SOUND_TYPE_MONSTER_DYING,		0, u32(eStalkerSoundMaskDieInAnomaly),				eStalkerSoundDieInAnomaly,				head_bone_name, 0);
	sound().add						(pSettings->r_string(section,"sound_hit"),							100, SOUND_TYPE_MONSTER_INJURING,	1, u32(eStalkerSoundMaskInjuring),					eStalkerSoundInjuring,					head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_friendly_fire"),				100, SOUND_TYPE_MONSTER_INJURING,	1, u32(eStalkerSoundMaskInjuringByFriend),			eStalkerSoundInjuringByFriend,			head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_panic_human"),					100, SOUND_TYPE_MONSTER_TALKING,	2, u32(eStalkerSoundMaskPanicHuman),				eStalkerSoundPanicHuman,				head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_panic_monster"),				100, SOUND_TYPE_MONSTER_TALKING,	2, u32(eStalkerSoundMaskPanicMonster),				eStalkerSoundPanicMonster,				head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_grenade_alarm"),				100, SOUND_TYPE_MONSTER_TALKING,	3, u32(eStalkerSoundMaskGrenadeAlarm),				eStalkerSoundGrenadeAlarm,				head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_friendly_grenade_alarm"),		100, SOUND_TYPE_MONSTER_TALKING,	3, u32(eStalkerSoundMaskFriendlyGrenadeAlarm),		eStalkerSoundFriendlyGrenadeAlarm,		head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_tolls"),						100, SOUND_TYPE_MONSTER_TALKING,	4, u32(eStalkerSoundMaskTolls),						eStalkerSoundTolls,						head_bone_name, new CStalkerSoundData(this));
	if (pSettings->line_exist(section, "sound_wounded"))
	{
		sound().add(pSettings->r_string(section, "sound_wounded"), 100, SOUND_TYPE_MONSTER_TALKING, 4, u32(eStalkerSoundMaskWounded), eStalkerSoundWounded, head_bone_name, new CStalkerSoundData(this));
	}
	else
	{
		sound().add(pSettings->r_string(section, "sound_tolls"), 100, SOUND_TYPE_MONSTER_TALKING, 4, u32(eStalkerSoundMaskWounded), eStalkerSoundWounded, head_bone_name, new CStalkerSoundData(this));
	}
	sound().add						(pSettings->r_string(section,"sound_alarm"),						100, SOUND_TYPE_MONSTER_TALKING,	5, u32(eStalkerSoundMaskAlarm),						eStalkerSoundAlarm,						head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_attack_no_allies"),				100, SOUND_TYPE_MONSTER_TALKING,	5, u32(eStalkerSoundMaskAttackNoAllies),			eStalkerSoundAttackNoAllies,			head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_attack_allies_single_enemy"),	100, SOUND_TYPE_MONSTER_TALKING,	5, u32(eStalkerSoundMaskAttackAlliesSingleEnemy),	eStalkerSoundAttackAlliesSingleEnemy,	head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_attack_allies_several_enemies"),100, SOUND_TYPE_MONSTER_TALKING,	5, u32(eStalkerSoundMaskAttackAlliesSeveralEnemies),eStalkerSoundAttackAlliesSeveralEnemies,head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_backup"),						100, SOUND_TYPE_MONSTER_TALKING,	5, u32(eStalkerSoundMaskBackup),					eStalkerSoundBackup,					head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_detour"),						100, SOUND_TYPE_MONSTER_TALKING,	5, u32(eStalkerSoundMaskDetour),					eStalkerSoundDetour,					head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_search1_no_allies"),			100, SOUND_TYPE_MONSTER_TALKING,	5, u32(eStalkerSoundMaskSearch1NoAllies),			eStalkerSoundSearch1NoAllies,			head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_search1_with_allies"),			100, SOUND_TYPE_MONSTER_TALKING,	5, u32(eStalkerSoundMaskSearch1WithAllies),			eStalkerSoundSearch1WithAllies,			head_bone_name, new CStalkerSoundData(this));
	if (pSettings->line_exist(section, "sound_enemy_lost_no_allies"))
	{
		sound().add(pSettings->r_string(section, "sound_enemy_lost_no_allies"), 100, SOUND_TYPE_MONSTER_TALKING, 5, u32(eStalkerSoundMaskEnemyLostNoAllies), eStalkerSoundEnemyLostNoAllies, head_bone_name, new CStalkerSoundData(this));
	}
	else
	{
		sound().add(pSettings->r_string(section, "sound_search1_no_allies"), 100, SOUND_TYPE_MONSTER_TALKING, 5, u32(eStalkerSoundMaskEnemyLostNoAllies), eStalkerSoundEnemyLostNoAllies, head_bone_name, new CStalkerSoundData(this));
	}
	if (pSettings->line_exist(section, "sound_enemy_lost_with_allies"))
	{
		sound().add(pSettings->r_string(section, "sound_enemy_lost_with_allies"), 100, SOUND_TYPE_MONSTER_TALKING, 5, u32(eStalkerSoundMaskEnemyLostWithAllies), eStalkerSoundEnemyLostWithAllies, head_bone_name, new CStalkerSoundData(this));
	}
	else
	{
		sound().add(pSettings->r_string(section, "sound_search1_with_allies"), 100, SOUND_TYPE_MONSTER_TALKING, 5, u32(eStalkerSoundMaskEnemyLostWithAllies), eStalkerSoundEnemyLostWithAllies, head_bone_name, new CStalkerSoundData(this));
	}
	sound().add						(pSettings->r_string(section,"sound_humming"),						100, SOUND_TYPE_MONSTER_TALKING,	6, u32(eStalkerSoundMaskHumming),					eStalkerSoundHumming,					head_bone_name, 0);
	sound().add						(pSettings->r_string(section,"sound_need_backup"),					100, SOUND_TYPE_MONSTER_TALKING,	4, u32(eStalkerSoundMaskNeedBackup),				eStalkerSoundNeedBackup,				head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_running_in_danger"),			100, SOUND_TYPE_MONSTER_TALKING,	6, u32(eStalkerSoundMaskMovingInDanger),			eStalkerSoundRunningInDanger,			head_bone_name, new CStalkerSoundData(this));
//	sound().add						(pSettings->r_string(section,"sound_walking_in_danger"),			100, SOUND_TYPE_MONSTER_TALKING,	6, u32(eStalkerSoundMaskMovingInDanger),			eStalkerSoundWalkingInDanger,			head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_kill_wounded"),					100, SOUND_TYPE_MONSTER_TALKING,	5, u32(eStalkerSoundMaskKillWounded),				eStalkerSoundKillWounded,				head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_enemy_critically_wounded"),		100, SOUND_TYPE_MONSTER_TALKING,	4, u32(eStalkerSoundMaskEnemyCriticallyWounded),	eStalkerSoundEnemyCriticallyWounded,	head_bone_name, new CStalkerSoundData(this));
	sound().add						(pSettings->r_string(section,"sound_enemy_killed_or_wounded"),		100, SOUND_TYPE_MONSTER_TALKING,	4, u32(eStalkerSoundMaskEnemyKilledOrWounded),		eStalkerSoundEnemyKilledOrWounded,		head_bone_name, new CStalkerSoundData(this));
	sound().add						(READ_IF_EXISTS(pSettings, r_string, section, "sound_throw_grenade", pSettings->r_string(section, "sound_attack")),				100, SOUND_TYPE_MONSTER_TALKING,	5, u32(eStalkerSoundMaskKillWounded),				eStalkerSoundThrowGrenade,				head_bone_name, new CStalkerSoundData(this));
}

void CAI_Stalker::reload			(const char* section)
{
	brain().setup					(this);

	CCreature::reload			(section);
	if (!already_dead())
		CStepManager::reload		(section);

//	if (!already_dead())
		CObjectHandler::reload		(section);

	if (!already_dead())
		sight().reload				(section);

	if (!already_dead())
		movement().reload			(section);

	m_disp_walk_stand				= pSettings->r_float(section,"disp_walk_stand");
	m_disp_walk_crouch				= pSettings->r_float(section,"disp_walk_crouch");
	m_disp_run_stand				= pSettings->r_float(section,"disp_run_stand");
	m_disp_run_crouch				= pSettings->r_float(section,"disp_run_crouch");
	m_disp_stand_stand				= pSettings->r_float(section,"disp_stand_stand");
	m_disp_stand_crouch				= pSettings->r_float(section,"disp_stand_crouch");
	m_disp_stand_stand_zoom			= pSettings->r_float(section,"disp_stand_stand_zoom");
	m_disp_stand_crouch_zoom		= pSettings->r_float(section,"disp_stand_crouch_zoom");

	m_can_select_weapon				= true;

	const char* queue_sect				= READ_IF_EXISTS(pSettings, r_string, *cNameSect(),"fire_queue_section", "");
	if(xr_strcmp(queue_sect, "") && pSettings->section_exist(queue_sect))
	{
		m_pstl_min_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_min_queue_size_far", 1);
		m_pstl_max_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_max_queue_size_far", 1);
		m_pstl_min_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_min_queue_interval_far", 1000);
		m_pstl_max_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_max_queue_interval_far", 1250);

		m_pstl_min_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_min_queue_size_medium", 2);
		m_pstl_max_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_max_queue_size_medium", 4);
		m_pstl_min_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_min_queue_interval_medium", 750);
		m_pstl_max_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_max_queue_interval_medium", 1000);

		m_pstl_min_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_min_queue_size_close", 3);
		m_pstl_max_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_max_queue_size_close", 5);
		m_pstl_min_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_min_queue_interval_close", 500);
		m_pstl_max_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"pstl_max_queue_interval_close", 750);


		m_shtg_min_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_min_queue_size_far", 1);
		m_shtg_max_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_max_queue_size_far", 1);
		m_shtg_min_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_min_queue_interval_far", 1250);
		m_shtg_max_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_max_queue_interval_far", 1500);

		m_shtg_min_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_min_queue_size_medium", 1);
		m_shtg_max_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_max_queue_size_medium", 1);
		m_shtg_min_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_min_queue_interval_medium", 750);
		m_shtg_max_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_max_queue_interval_medium", 1250);

		m_shtg_min_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_min_queue_size_close", 1);
		m_shtg_max_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_max_queue_size_close", 1);
		m_shtg_min_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_min_queue_interval_close", 500);
		m_shtg_max_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"shtg_max_queue_interval_close", 1000);


		m_snp_min_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_min_queue_size_far", 1);
		m_snp_max_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_max_queue_size_far", 1);
		m_snp_min_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_min_queue_interval_far", 3000);
		m_snp_max_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_max_queue_interval_far", 4000);

		m_snp_min_queue_size_medium			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_min_queue_size_medium", 1);
		m_snp_max_queue_size_medium			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_max_queue_size_medium", 1);
		m_snp_min_queue_interval_medium		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_min_queue_interval_medium", 3000);
		m_snp_max_queue_interval_medium		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_max_queue_interval_medium", 4000);

		m_snp_min_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_min_queue_size_close", 1);
		m_snp_max_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_max_queue_size_close", 1);
		m_snp_min_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_min_queue_interval_close", 3000);
		m_snp_max_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"snp_max_queue_interval_close", 4000);


		m_mchg_min_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_min_queue_size_far", 1);
		m_mchg_max_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_max_queue_size_far", 6);
		m_mchg_min_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_min_queue_interval_far", 500);
		m_mchg_max_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_max_queue_interval_far", 1000);

		m_mchg_min_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_min_queue_size_medium", 4);
		m_mchg_max_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_max_queue_size_medium", 6);
		m_mchg_min_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_min_queue_interval_medium", 500);
		m_mchg_max_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_max_queue_interval_medium", 750);

		m_mchg_min_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_min_queue_size_close", 4);
		m_mchg_max_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_max_queue_size_close", 10);
		m_mchg_min_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_min_queue_interval_close", 300);
		m_mchg_max_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"mchg_max_queue_interval_close", 500);


		m_auto_min_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_min_queue_size_far", 1);
		m_auto_max_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_max_queue_size_far", 6);
		m_auto_min_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_min_queue_interval_far", 500);
		m_auto_max_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_max_queue_interval_far", 1000);

		m_auto_min_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_min_queue_size_medium", 4);
		m_auto_max_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_max_queue_size_medium", 6);
		m_auto_min_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_min_queue_interval_medium", 500);
		m_auto_max_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_max_queue_interval_medium", 750);

		m_auto_min_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_min_queue_size_close", 4);
		m_auto_max_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_max_queue_size_close", 10);
		m_auto_min_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_min_queue_interval_close", 300);
		m_auto_max_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,queue_sect,"auto_max_queue_interval_close", 500);


//		m_pstl_queue_fire_dist_close		= READ_IF_EXISTS(pSettings,r_float,queue_sect,"pstl_queue_fire_dist_close", 15.0f);
		m_pstl_queue_fire_dist_med			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"pstl_queue_fire_dist_med", 15.0f);
		m_pstl_queue_fire_dist_far			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"pstl_queue_fire_dist_far", 30.0f);
//		m_shtg_queue_fire_dist_close		= READ_IF_EXISTS(pSettings,r_float,queue_sect,"shtg_queue_fire_dist_close", 15.0f);
		m_shtg_queue_fire_dist_med			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"shtg_queue_fire_dist_med", 15.0f);
		m_shtg_queue_fire_dist_far			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"shtg_queue_fire_dist_far", 30.0f);
//		m_snp_queue_fire_dist_close			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"snp_queue_fire_dist_close", 15.0f);
		m_snp_queue_fire_dist_med			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"snp_queue_fire_dist_med", 15.0f);
		m_snp_queue_fire_dist_far			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"snp_queue_fire_dist_far", 30.0f);
//		m_mchg_queue_fire_dist_close			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"mchg_queue_fire_dist_close", 15.0f);
		m_mchg_queue_fire_dist_med			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"mchg_queue_fire_dist_med", 15.0f);
		m_mchg_queue_fire_dist_far			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"mchg_queue_fire_dist_far", 30.0f);
//		m_auto_queue_fire_dist_close		= READ_IF_EXISTS(pSettings,r_float,queue_sect,"auto_queue_fire_dist_close", 15.0f);
		m_auto_queue_fire_dist_med			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"auto_queue_fire_dist_med", 15.0f);
		m_auto_queue_fire_dist_far			= READ_IF_EXISTS(pSettings,r_float,queue_sect,"auto_queue_fire_dist_far", 30.0f);
	}
	else
	{
		m_pstl_min_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_min_queue_size_far", 1);
		m_pstl_max_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_max_queue_size_far", 1);
		m_pstl_min_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_min_queue_interval_far", 1000);
		m_pstl_max_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_max_queue_interval_far", 1250);

		m_pstl_min_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_min_queue_size_medium", 2);
		m_pstl_max_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_max_queue_size_medium", 4);
		m_pstl_min_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_min_queue_interval_medium", 750);
		m_pstl_max_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_max_queue_interval_medium", 1000);

		m_pstl_min_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_min_queue_size_close", 3);
		m_pstl_max_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_max_queue_size_close", 5);
		m_pstl_min_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_min_queue_interval_close", 500);
		m_pstl_max_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"pstl_max_queue_interval_close", 750);


		m_shtg_min_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_min_queue_size_far", 1);
		m_shtg_max_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_max_queue_size_far", 1);
		m_shtg_min_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_min_queue_interval_far", 1250);
		m_shtg_max_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_max_queue_interval_far", 1500);

		m_shtg_min_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_min_queue_size_medium", 1);
		m_shtg_max_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_max_queue_size_medium", 1);
		m_shtg_min_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_min_queue_interval_medium", 750);
		m_shtg_max_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_max_queue_interval_medium", 1250);

		m_shtg_min_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_min_queue_size_close", 1);
		m_shtg_max_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_max_queue_size_close", 1);
		m_shtg_min_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_min_queue_interval_close", 500);
		m_shtg_max_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"shtg_max_queue_interval_close", 1000);


		m_snp_min_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_min_queue_size_far", 1);
		m_snp_max_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_max_queue_size_far", 1);
		m_snp_min_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_min_queue_interval_far", 3000);
		m_snp_max_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_max_queue_interval_far", 4000);

		m_snp_min_queue_size_medium			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_min_queue_size_medium", 1);
		m_snp_max_queue_size_medium			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_max_queue_size_medium", 1);
		m_snp_min_queue_interval_medium		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_min_queue_interval_medium", 3000);
		m_snp_max_queue_interval_medium		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_max_queue_interval_medium", 4000);

		m_snp_min_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_min_queue_size_close", 1);
		m_snp_max_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_max_queue_size_close", 1);
		m_snp_min_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_min_queue_interval_close", 3000);
		m_snp_max_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"snp_max_queue_interval_close", 4000);

		m_mchg_min_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_min_queue_size_far", 1);
		m_mchg_max_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_max_queue_size_far", 6);
		m_mchg_min_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_min_queue_interval_far", 500);
		m_mchg_max_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_max_queue_interval_far", 1000);

		m_mchg_min_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_min_queue_size_medium", 4);
		m_mchg_max_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_max_queue_size_medium", 6);
		m_mchg_min_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_min_queue_interval_medium", 500);
		m_mchg_max_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_max_queue_interval_medium", 750);

		m_mchg_min_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_min_queue_size_close", 4);
		m_mchg_max_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_max_queue_size_close", 10);
		m_mchg_min_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_min_queue_interval_close", 300);
		m_mchg_max_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"mchg_max_queue_interval_close", 500);

		m_auto_min_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_min_queue_size_far", 1);
		m_auto_max_queue_size_far			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_max_queue_size_far", 6);
		m_auto_min_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_min_queue_interval_far", 500);
		m_auto_max_queue_interval_far		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_max_queue_interval_far", 1000);

		m_auto_min_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_min_queue_size_medium", 4);
		m_auto_max_queue_size_medium		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_max_queue_size_medium", 6);
		m_auto_min_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_min_queue_interval_medium", 500);
		m_auto_max_queue_interval_medium	= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_max_queue_interval_medium", 750);

		m_auto_min_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_min_queue_size_close", 4);
		m_auto_max_queue_size_close			= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_max_queue_size_close", 10);
		m_auto_min_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_min_queue_interval_close", 300);
		m_auto_max_queue_interval_close		= READ_IF_EXISTS(pSettings,r_u32,*cNameSect(),"auto_max_queue_interval_close", 500);

//		m_pstl_queue_fire_dist_close		= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"pstl_queue_fire_dist_close", 15.0f);
		m_pstl_queue_fire_dist_med			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"pstl_queue_fire_dist_med", 15.0f);
		m_pstl_queue_fire_dist_far			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"pstl_queue_fire_dist_far", 30.0f);
//		m_shtg_queue_fire_dist_close		= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"shtg_queue_fire_dist_close", 15.0f);
		m_shtg_queue_fire_dist_med			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"shtg_queue_fire_dist_med", 15.0f);
		m_shtg_queue_fire_dist_far			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"shtg_queue_fire_dist_far", 30.0f);
//		m_snp_queue_fire_dist_close			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"snp_queue_fire_dist_close", 15.0f);
		m_snp_queue_fire_dist_med			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"snp_queue_fire_dist_med", 15.0f);
		m_snp_queue_fire_dist_far			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"snp_queue_fire_dist_far", 30.0f);
//		m_mchg_queue_fire_dist_close			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"mchg_queue_fire_dist_close", 15.0f);
		m_mchg_queue_fire_dist_med			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"mchg_queue_fire_dist_med", 15.0f);
		m_mchg_queue_fire_dist_far			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"mchg_queue_fire_dist_far", 30.0f);
//		m_auto_queue_fire_dist_close		= READ_IF_EXISTS(pSettings,r_float,**cNameSect(),"auto_queue_fire_dist_close", 15.0f);
		m_auto_queue_fire_dist_med			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"auto_queue_fire_dist_med", 15.0f);
		m_auto_queue_fire_dist_far			= READ_IF_EXISTS(pSettings,r_float,*cNameSect(),"auto_queue_fire_dist_far", 30.0f);
	}
	m_power_fx_factor				= pSettings->r_float(section,"power_fx_factor");
}

void CAI_Stalker::Die				(CObject* who)
{
	SpatialComponent->type &= ~ESPATIAL_TYPE::STALKER_WOUNDED;
	SpatialComponent->type &= ~ESPATIAL_TYPE::STALKER_ALIVE;
	SpatialComponent->type |= ESPATIAL_TYPE::STALKER_DEAD;

	movement().on_death				( );

	notify_on_wounded_or_killed		(who);

	SelectAnimation					(XFORM().k,movement().detail().direction(),movement().speed());

	if(m_death_sound_enabled)
	{
		sound().set_sound_mask		((u32)eStalkerSoundMaskDie);
		if (is_special_killer(who))
			sound().play			(eStalkerSoundDieInAnomaly);
		else
			sound().play			(eStalkerSoundDie);
	}
#if USE_OLD_OBJECT_PLANNER
	m_hammer_is_clutched			= m_clutched_hammer_enabled && !CObjectHandler::planner().m_storage.property(ObjectHandlerSpace::eWorldPropertyStrapped) && !::Random.randI(0,2);
#else
	m_hammer_is_clutched			= m_clutched_hammer_enabled && m_planner->bStrapped && !::Random.randI(0,2);
#endif
	inherited::Die					(who);

	//запретить использование слотов в инвенторе
	inventory().SetSlotsUseful		(false);

	if (inventory().GetActiveSlot() == NO_ACTIVE_SLOT)
		return;

	CInventoryItem					*active_item = inventory().ActiveItem();
	if (!active_item)
		return;

	CWeapon							*weapon = active_item->cast_weapon();
	if (!weapon)
		return;

	if (OnServer())
	{
		for (PIItem Item : inventory().m_all)
		{
			auto& Object = Item->object();
			if (std::find(weapon->m_ammoTypes.begin(), weapon->m_ammoTypes.end(), Object.cNameSect()) == weapon->m_ammoTypes.end())
			{
				continue;
			}

			// The death callback can remove ammo before the client inventory processes its destroy events.
			if (Object.getDestroy() || Object.object_removed() || !Level().Server->ID_to_entity(Object.ID()))
			{
				continue;
			}

			NET_Packet Packet;
			u_EventGen(Packet, GE_DESTROY, Object.ID());
			u_EventSend(Packet);
		}
	}
}

void CAI_Stalker::Load				(const char* section)
{ 
	CCreature::Load			(section);
	CObjectHandler::Load			(section);
	sight().Load					(section);
	
	// skeleton physics
	m_pPhysics_support->in_Load		(section);

	m_can_select_items				= !!pSettings->r_bool(section,"can_select_items");
}

void CAI_Stalker::BoneCallback(CBoneInstance* HeadBone)
{
	CAI_Stalker* Object = static_cast<CAI_Stalker*>(HeadBone->callback_param());
	Object->LookAtActor(HeadBone);
	R_ASSERT2(_valid(HeadBone->mTransform), "CAI_Stalker::BoneCallback");
}

void CAI_Stalker::LookAtActor(CBoneInstance* HeadBone, float Weight)
{
	if (!EngineExternal()[EEngineExternalGame::EnableNPCLookAtActor] || !m_bHeadRotate || !g_Alive() || wounded() || !g_actor)
	{
		HeadLookOrientation.set(0.f, 0.f, 0.f);
		HeadLookTime = u32(-1);
		return;
	}

	// Bone calculations can be repeated or skip render frames.
	if (HeadLookTime != Device.dwTimeGlobal)
	{
		float DeltaTime = HeadLookTime == u32(-1) ? Device.fTimeDelta : float(Device.dwTimeGlobal - HeadLookTime) / 1000.f;
		clamp(DeltaTime, 0.f, 0.1f);
		HeadLookTime = Device.dwTimeGlobal;

		Fvector TargetOrientation = {0.f, 0.f, 0.f};
		if (Weight > 0.f && g_actor->Position().distance_to_sqr(Position()) <= 16.f && memory().visual().visible_right_now(g_actor))
		{
			Fvector ActorLookPosition = g_actor->cam_FirstEye()->Position();
			if (!g_actor->HUDview())
			{
				Fmatrix ActorHead;
				PKinematics(g_actor->Visual())->Bone_GetAnimPos(ActorHead, u16(g_actor->m_head), u8(-1), false);
				ActorHead.mulA_43(g_actor->XFORM());
				ActorLookPosition = ActorHead.c;
			}

			Fmatrix HeadTransform = HeadBone->mTransform;
			HeadTransform.mulA_43(XFORM());
			Fvector HeadPosition = HeadTransform.c;
			HeadPosition.mad(HeadTransform.i, .15f);
			Fvector Direction;
			Direction.sub(ActorLookPosition, HeadPosition);

			// Avoid a degenerate direction and a vertical orthonormal basis.
			if (Direction.x * Direction.x + Direction.z * Direction.z > EPS_S)
			{
				Direction.normalize();
				Fmatrix TargetTransform;
				TargetTransform.identity();
				TargetTransform.k.set(Direction);
				Fvector::generate_orthonormal_basis_normalized(TargetTransform.k, TargetTransform.i, TargetTransform.j);
				TargetTransform.j.invert();
				TargetTransform.mulA_43(HeadTransform.invert());

				Fvector Angles;
				TargetTransform.getHPB(Angles);
				if (_valid(Angles) && Angles.x > -0.75f && Angles.x < 0.7f && Angles.y > -1.f && Angles.y < 1.f && Angles.z > -0.4f && Angles.z < 0.4f)
				{
					TargetOrientation = Angles;
				}
			}
		}

		HeadLookOrientation.x = angle_inertion(HeadLookOrientation.x, TargetOrientation.x, angle_difference(HeadLookOrientation.x, TargetOrientation.x), PI_MUL_2, DeltaTime);
		HeadLookOrientation.y = angle_inertion(HeadLookOrientation.y, TargetOrientation.y, angle_difference(HeadLookOrientation.y, TargetOrientation.y), PI_MUL_2, DeltaTime);
		HeadLookOrientation.z = angle_inertion(HeadLookOrientation.z, TargetOrientation.z, angle_difference(HeadLookOrientation.z, TargetOrientation.z), PI_MUL_2, DeltaTime);
	}

	clamp(Weight, 0.f, 1.f);
	Fmatrix Correction;
	Correction.setHPB(HeadLookOrientation.x * Weight, HeadLookOrientation.y * Weight, HeadLookOrientation.z * Weight);
	HeadBone->mTransform.mulB_43(Correction);
}

bool CAI_Stalker::net_Spawn(CSE_Abstract* DC)
{
	CSE_Abstract					*e	= (CSE_Abstract*)(DC);
	CSE_ALifeHumanStalker			*tpHuman = smart_cast<CSE_ALifeHumanStalker*>(e);
	R_ASSERT						(tpHuman);


	//static bool first_time			= true;
	//if ( first_time ) {
	//	tpHuman->o_Position.z		-= 3.f;
	//	first_time					= false;
	//}

	m_group_behaviour				= !!tpHuman->m_flags.test(CSE_ALifeObject::flGroupBehaviour);

	if (!CObjectHandler::net_Spawn(DC) || !inherited::net_Spawn(DC))
		return						(false);
	
	set_money						(tpHuman->m_dwMoney, false);

	HeadLookOrientation.set(0.f, 0.f, 0.f);
	HeadLookTime = u32(-1);
	animation().reload				();

	movement().m_head.current.yaw	= movement().m_head.target.yaw = movement().m_body.current.yaw = movement().m_body.target.yaw	= angle_normalize_signed(-tpHuman->o_torso.yaw);
	movement().m_body.current.pitch	= movement().m_body.target.pitch	= 0;

	if (ai().game_graph().valid_vertex_id(tpHuman->m_tGraphID))
		ai_location().game_vertex		(tpHuman->m_tGraphID);

	if (ai().game_graph().valid_vertex_id(tpHuman->m_tNextGraphID) && movement().restrictions().accessible(ai().game_graph().vertex(tpHuman->m_tNextGraphID)->level_point()))
		movement().set_game_dest_vertex	(tpHuman->m_tNextGraphID);

	R_ASSERT2					(
		ai().get_game_graph() && 
		ai().get_level_graph() && 
		ai().get_cross_table() && 
		(ai().level_graph().level_id() != u8(-1)),
		"There is no AI-Map, level graph, cross table, or graph is not compiled into the game graph!"
	);

	setEnabled						(true);


	if (!Level().CurrentViewEntity())
		Level().SetEntity(this);

	if (!g_Alive())
		sound().set_sound_mask(u32(eStalkerSoundMaskDie));

	//загрузить иммунитеты из модельки сталкера
	IKinematics* pKinematics = PKinematics(Visual()); VERIFY(pKinematics);
	CInifile* ini = pKinematics->LL_UserData();
	if(ini)
	{
		if(ini->section_exist("immunities"))
		{
			const char* imm_sect = ini->r_string("immunities", "immunities_sect");
			conditions().LoadImmunities(imm_sect,pSettings);
		}

		if(ini->line_exist("bone_protection","bones_protection_sect")){
			m_boneHitProtection			= new SBoneProtections();
			m_boneHitProtection->reload	(ini->r_string("bone_protection","bones_protection_sect"), pKinematics );
		}
	}

	//вычислить иммунета в зависимости от ранга
	static float novice_rank_immunity			= pSettings->r_float("ranks_properties", "immunities_novice_k");
	static float expirienced_rank_immunity		= pSettings->r_float("ranks_properties", "immunities_experienced_k");

	static float novice_rank_visibility			= pSettings->r_float("ranks_properties", "visibility_novice_k");
	static float expirienced_rank_visibility	= pSettings->r_float("ranks_properties", "visibility_experienced_k");

	static float novice_rank_dispersion			= pSettings->r_float("ranks_properties", "dispersion_novice_k");
	static float expirienced_rank_dispersion	= pSettings->r_float("ranks_properties", "dispersion_experienced_k");

	
	s32 rank = Rank();
	clamp(rank, 0, 1000);
	float rank_k = float(rank)/1000.f;
	m_fRankImmunity = novice_rank_immunity + (expirienced_rank_immunity - novice_rank_immunity) * rank_k;
	m_fRankVisibility = novice_rank_visibility + (expirienced_rank_visibility - novice_rank_visibility) * rank_k;
	m_fRankDisperison = novice_rank_dispersion + (expirienced_rank_dispersion - novice_rank_dispersion) * rank_k;

	if (!fis_zero(SpecificCharacter().panic_threshold()))
		m_panic_threshold						= SpecificCharacter().panic_threshold();

	sight().setup					(CSightAction(SightManager::eSightTypeCurrentDirection));

#ifdef _DEBUG
	if (ai().get_alife() && !Level().MapManager().HasMapLocation("debug_stalker",ID())) {
		CMapLocation				*map_location = 
			Level().MapManager().AddMapLocation(
				"debug_stalker",
				ID()
			);

		map_location->SetHint		(cName());
	}
#endif // _DEBUG

	if(SpecificCharacter().terrain_sect().size())
	{
		movement().locations().Load(*SpecificCharacter().terrain_sect());
	}

	sight().update					();
	Exec_Look						(.001f);

	m_pPhysics_support->in_NetSpawn	(e);

	SpatialComponent->type |= ESPATIAL_TYPE::STALKER;

	if (GetfHealth()>0.f)
	{
		SpatialComponent->type |= ESPATIAL_TYPE::STALKER_ALIVE;
		if (wounded())
			SpatialComponent->type |= ESPATIAL_TYPE::STALKER_WOUNDED;
	}
	else
		SpatialComponent->type |= ESPATIAL_TYPE::STALKER_DEAD;

	return							(true);
}

void CAI_Stalker::net_Destroy()
{
	inherited::net_Destroy();
	CInventoryOwner::net_Destroy();
	m_pPhysics_support->in_NetDestroy();

	xr_delete(m_ce_close);
	xr_delete(m_ce_far);
	xr_delete(m_ce_best);
	xr_delete(m_ce_angle);
	xr_delete(m_ce_safe);
	xr_delete(m_ce_ambush);
	xr_delete(m_boneHitProtection);
}

void CAI_Stalker::update_object_handler	()
{
	if (!g_Alive() || !memory().visual().objectsPtr())
		return;

	PROF_EVENT("AI: [Stalker] Update Handler");

	try {
		try {
			CObjectHandler::update	();
		}
#if defined(DEBUG) && !defined(LUABIND_NO_EXCEPTIONS)
		catch (luabind::cast_failed &message) {
			Msg						("! Expression \"%s\" from luabind::object to %s",message.what(),message.info()->name());
			throw;
		}
#endif
		catch (std::exception &message) {
			Msg						("! Expression \"%s\"",message.what());
			throw;
		}
		catch(...) {
			throw;
		}
	}
	catch(...) {
		CObjectHandler::set_goal(eObjectActionIdle);
		CObjectHandler::update	();
	}
}

void CAI_Stalker::create_anim_mov_ctrl	( CBlend *b, Fmatrix *start_pose, bool local_animation  )
{
	inherited::create_anim_mov_ctrl	( b, start_pose, local_animation );
}

void CAI_Stalker::destroy_anim_mov_ctrl	()
{
	inherited::destroy_anim_mov_ctrl();

	if (!g_Alive())
		return;
	
	if (getDestroy())
		return;
	
	movement().m_head.current.yaw	= movement().m_body.current.yaw;
	movement().m_head.current.pitch	= movement().m_body.current.pitch;
	movement().m_head.target.yaw	= movement().m_body.current.yaw;
	movement().m_head.target.pitch	= movement().m_body.current.pitch;

	movement().cleanup_after_animation_selector();
	movement().update				(0);
}

void CAI_Stalker::UpdateCL()
{
	PROF_EVENT("stalker/client_update")
	VERIFY2(PPhysicsShell() || getEnabled(), *cName());


	if (g_Alive())
	{
		if (Remote() && !IsGameTypeSingle())
		{
			make_Interpolation();
		}

		if (OnServer())
		{
#if USE_OLD_OBJECT_PLANNER
			if (CObjectHandler::planner().initialized())
#else
			if (m_planner->GoapPlanner.GetCurrentAction())
#endif
				update_object_handler();
			// An equipped item can leave the client update list while its owner is still active.
			if (PIItem Active = inventory().ActiveItem())
			{
				CHudItem* Item = Active->cast_hud_item();
				if (Item && Item->GetState() != CHUDState::eIdle && Item->GetState() != CHUDState::eHidden)
				{
					Active->object().MakeMeCrow();
				}
			}
		}


		if ((movement().speed(character_physics_support()->movement()) > EPS_L) && (eMovementTypeStand != movement().movement_type()) && (eMentalStateDanger == movement().mental_state()))
		{
			if (
				(eBodyStateStand == movement().body_state())
				&&
				(eMovementTypeRun == movement().movement_type())
				) {
				sound().play(eStalkerSoundRunningInDanger);
			}
			else
			{
				//sound().play(eStalkerSoundWalkingInDanger);
			}
		}
	}


	inherited::UpdateCL();

	m_pPhysics_support->in_UpdateCL();

	if (g_Alive())
	{
		VERIFY(!m_pPhysicsShell);

		if (OnServer())
		{
			PROF_EVENT("sight_manager")
			try
			{
				sight().update();
			}
			catch (...)
			{
				sight().setup(CSightAction(SightManager::eSightTypeCurrentDirection));
				sight().update();
			}

			Exec_Look(Device.fTimeDelta); //Device.fTimeDelta
		}
		else
		{
			Exec_Look(client_update_fdelta());
		}

		CStepManager::update(false);

		if (weapon_shot_effector().IsActive())
		{
			PROF_EVENT("weapon_shot_effector")
			weapon_shot_effector().Update();
		}
	}

#ifdef DEBUG
	debug_text();
#endif
}

void CAI_Stalker ::PHHit				(SHit &H )
{
	m_pPhysics_support->in_Hit( H, false );
}

CPHDestroyable*		CAI_Stalker::		ph_destroyable	()						
{
	return smart_cast<CPHDestroyable*>(character_physics_support());
}

#include "../../enemy_manager.h"

void CAI_Stalker::shedule_Update(u32 DT)
{
	PROF_EVENT("CAI_Stalker::shedule_Update")
		VERIFY2(getEnabled() || PPhysicsShell(), *cName());

#if USE_OLD_OBJECT_PLANNER
	if (!CObjectHandler::planner().initialized())
#else
	if (!m_planner->GoapPlanner.GetCurrentAction() && OnServer())
#endif
	{
		update_object_handler();
	}

	// Queue shrink
	VERIFY(_valid(Position()));
	u32	dwTimeCL = Level().timeServer() - NET_Latency;
	if (NET.empty())
	{
		return;
	}

	while ((NET.size() > 2) && (NET[1].dwTimeStamp < dwTimeCL)) NET.pop_front();

	Fvector				vNewPosition = Position();
	VERIFY(_valid(Position()));
	// *** general stuff
	float dt = float(DT) / 1000.f;
	CScriptEntity::process_sound_callbacks();

	const auto CanUpdateAI = [this]()
	{
		return g_Alive() && memory().visual().objectsPtr() != nullptr;
	};

	if (CanUpdateAI())
	{
		animation().play_delayed_callbacks();
	}

	// Script callbacks can change squad membership before the AI update.
	if (CanUpdateAI())
	{
		agent_manager().update();
	}

	if (CanUpdateAI())
	{
		Exec_Visibility();
		update_can_kill_info();
		process_enemies();

		PROF_EVENT("update memory");
		memory().update(dt);
	}

	inherited::inherited::shedule_Update(DT);

	if (!Remote() && (!g_Alive() || CanUpdateAI()))
	{
		// here is monster AI call
		VERIFY(_valid(Position()));
		m_fTimeUpdateDelta = dt;
		Device.Statistic->AI_Think.Begin();
		if (GetScriptControl())
			ProcessScripts();
		else
#ifdef DEBUG
			if (Device.dwFrame > (spawn_time() + g_AI_inactive_time))
#endif
				Think();
		m_dwLastUpdateTime = Device.dwTimeGlobal;
		Device.Statistic->AI_Think.End();
		VERIFY(_valid(Position()));

		// Look and action streams
		float temp = conditions().health();
		net_update uNext;

		if (temp > 0)
		{
			Fvector C; float R;
			Center(C);
			R = Radius();
			feel_touch_update(C, R);

			uNext.dwTimeStamp = Level().timeServer();
			uNext.o_model = movement().m_body.current.yaw;
			uNext.o_torso = movement().m_head.current;
			uNext.p_pos = vNewPosition;
			uNext.fHealth = GetfHealth();
			NET.push_back(uNext);
		}
		else
		{
			uNext.dwTimeStamp = Level().timeServer();
			uNext.o_model = movement().m_body.current.yaw;
			uNext.o_torso = movement().m_head.current;
			uNext.p_pos = vNewPosition;
			uNext.fHealth = GetfHealth();
			NET.push_back(uNext);
		}
	}
	VERIFY(_valid(Position()));

	if (g_LogStalkerBehavior.load(std::memory_order_relaxed))
	{
		LogBehavior();
	}

	UpdateInventoryOwner(DT);

	{
		PROF_EVENT("physics");
		VERIFY(_valid(Position()));
		m_pPhysics_support->in_shedule_Update(DT);
		VERIFY(_valid(Position()));
	}
}

void CAI_Stalker::LogBehavior()
{
	constexpr u32 SampleInterval = 1000;
	constexpr float LogRadius = 100.f;
	const u32 Now = Device.dwTimeGlobal;
	if (Now - LastBehaviorLogTime < SampleInterval || !g_Alive() || Remote() || getDestroy())
	{
		return;
	}

	const auto* Observer = Level().CurrentControlEntity();
	if (!Observer || Position().distance_to_sqr(Observer->Position()) > _sqr(LogRadius))
	{
		return;
	}
	LastBehaviorLogTime = Now;

	constexpr u32 NoVertex = u32(-1);
	constexpr u16 NoObject = u16(-1);
	const bool HasScriptControl = GetScriptControl();
	const char* Script = HasScriptControl ? GetScriptControlName() : nullptr;
	const bool HasAction = !HasScriptControl && brain().initialized();
	const u32 Action = HasAction ? brain().current_action_id() : u32(-1);
	const auto* SubPlanner = HasAction ? smart_cast<CScriptActionPlannerAction*>(&brain().current_action()) : nullptr;
	const u32 SubAction = SubPlanner && SubPlanner->initialized() ? SubPlanner->current_action_id() : u32(-1);

	const auto* Enemy = memory().enemy().selected();
	auto* ServerObject = Level().Server ? Level().Server->ID_to_entity(ID()) : nullptr;
	const auto* ServerStalker = ServerObject ? ServerObject->cast_monster_abstract() : nullptr;
	const auto& Movement = movement();
	const auto& Detail = Movement.detail();
	auto* PhysicsMovement = character_physics_support()->movement();
	const u16 Contact = PhysicsMovement ? RecentAICharacterContact(PhysicsMovement->character()) : NoObject;

	Msg("[stalker_ai] t=%u map=%s npc=%s id=%u pos=(%.2f,%.2f,%.2f) team=%d squad=%d group=%d smart=%u "
		"action=%u subaction=%u script_control=%d script=%s last_ai_ms=%u enemy=%u visible=%d aim_enemy=%d aim_ally=%d "
		"cover=%u cover_actual=%d move=%u requested_move=%u speed=%.2f requested_speed=%.2f anim_control=%d contact=%u "
		"path_type=%u vertex=%u dest_vertex=%u dest_game_vertex=%u detail_dest=(%.2f,%.2f,%.2f) "
		"path_complete=%d path_pending=%d level_failed=%d detail_failed=%d detail_actual=%d detail_points=%zu",
		Now, Level().name().c_str(), cName().c_str(), static_cast<u32>(ID()), VPUSH(Position()), g_Team(), g_Squad(), g_Group(),
		static_cast<u32>(ServerStalker ? ServerStalker->m_smart_terrain_id : NoObject),
		Action, SubAction, HasScriptControl, Script ? Script : "-", Now - m_dwLastUpdateTime,
		static_cast<u32>(Enemy ? Enemy->ID() : NoObject), Enemy && memory().visual().visible_now(Enemy),
		m_can_kill_enemy, m_can_kill_member, m_best_cover ? m_best_cover->level_vertex_id() : NoVertex, m_best_cover_actual,
		static_cast<u32>(Movement.movement_type()), static_cast<u32>(Movement.target_movement_type()),
		Movement.speed(), Movement.old_desirable_speed(), animation_movement_controlled(), static_cast<u32>(Contact),
		static_cast<u32>(Movement.path_type()), ai_location().level_vertex_id(), Movement.level_dest_vertex_id(),
		static_cast<u32>(Movement.game_dest_vertex_id()), VPUSH(Detail.dest_position()), Movement.path_completed(),
		Movement.wait_for_distributed_computation(), Movement.level_path().failed(), Detail.failed(), Detail.actual(), Detail.path().size());
}

bool CAI_Stalker::is_ai_obstacle() const
{
	if (!g_Alive() || !m_movement_manager || animation_movement_controlled())
	{
		return false;
	}

	const auto& Movement = movement();
	return Movement.movement_type() == eMovementTypeStand &&
		Movement.target_movement_type() == eMovementTypeStand &&
		fis_zero(Movement.old_desirable_speed(), EPS_L);
}

float CAI_Stalker::Radius() const
{ 
	float R		= inherited::Radius();
	CWeapon* W	= inventory().ActiveItem() ? inventory().ActiveItem()->cast_weapon() : NULL;
	if (W) R	+= W->Radius();
	return R;
}

void CAI_Stalker::spawn_supplies	()
{
	inherited::spawn_supplies			();
	CObjectHandler::spawn_supplies	();
}

void CAI_Stalker::Think()
{
	u32 update_delta = Device.dwTimeGlobal - m_dwLastUpdateTime;

	try
	{
		PROF_EVENT("think/brain");
		brain().update(update_delta);
	}
	catch (...) {}

	if (!g_Alive())
		return;

	PROF_EVENT("think/movement");
	movement().update(update_delta);
}

void CAI_Stalker::SelectAnimation(const Fvector &view, const Fvector &move, float speed)
{
	if (!Device.Paused())
		animation().update();
}

const SRotation CAI_Stalker::Orientation	() const
{
	return		(movement().m_head.current);
}

const MonsterSpace::SBoneRotation &CAI_Stalker::head_orientation	() const
{
	return		(movement().head_orientation());
}

void CAI_Stalker::net_Relcase				(CObject*	 O)
{
	inherited::net_Relcase				(O);

	sight().remove_links				(O);
	movement().remove_links				(O);

	if (O == m_throw_ignore_object)
		m_throw_ignore_object = nullptr;

	ForgetBestItem						(O);

	if (!g_Alive())
		return;

	if (memory().visual().objectsPtr())
	{
		agent_manager().remove_links(O);
	}
	m_pPhysics_support->in_NetRelcase	(O);
}

void CAI_Stalker::ForgetBestItem(CObject* Object)
{
	CGameObject* GameObject = Object->cast_game_object();
	const CInventoryItem* Item = GameObject != nullptr ? GameObject->cast_inventory_item() : nullptr;
	if (Item == nullptr || (Item != m_best_item_to_kill && Item != m_best_ammo && Item != m_best_found_item_to_kill && Item != m_best_found_ammo))
	{
		return;
	}

	// Selection is not refreshed during trade or while scripts forbid it.
	m_best_item_to_kill = nullptr;
	m_best_ammo = nullptr;
	m_best_found_item_to_kill = nullptr;
	m_best_found_ammo = nullptr;
	m_best_item_value = 0.f;
	m_item_actuality = false;
}

CMovementManager *CAI_Stalker::create_movement_manager	()
{
	return	(m_movement_manager = new stalker_movement_manager_smart_cover(this));
}

CSound_UserDataVisitor *CAI_Stalker::create_sound_visitor		()
{
	return	(m_sound_user_data_visitor	= new CStalkerSoundDataVisitor(this));
}

CMemoryManager *CAI_Stalker::create_memory_manager		()
{
	return	(new CMemoryManager(this,create_sound_visitor()));
}

DLL_Pure *CAI_Stalker::_construct			()
{
	m_pPhysics_support					= new CCharacterPhysicsSupport(CCharacterPhysicsSupport::etStalker,this);
	CCreature::_construct			();
	CObjectHandler::_construct			();
	CStepManager::_construct			();

	
	m_actor_relation_flags.zero			();
	m_animation_manager					= new CStalkerAnimationManager(this);
	m_brain								= new CStalkerPlanner();
	m_sight_manager						= new CSightManager(this);
	m_weapon_shot_effector				= new CWeaponShotEffector();

	return								(this);
}

bool CAI_Stalker::use_center_to_aim		() const
{
	return								(!wounded() && (movement().body_state() != eBodyStateCrouch));
}

void CAI_Stalker::UpdateCamera			()
{
	float								new_range = eye_range, new_fov = eye_fov;
	Fvector								temp = eye_matrix.k;
	if (g_Alive()) {
		update_range_fov				(new_range, new_fov, memory().visual().current_state().m_max_view_distance*eye_range, eye_fov);
		if (weapon_shot_effector().IsActive())
			temp						= weapon_shot_effector_direction(temp);
	}

	g_pGameLevel->Cameras().Update		(eye_matrix.c,temp,eye_matrix.j,new_fov,.75f,new_range,0);
}

bool CAI_Stalker::can_attach			(const CInventoryItem *inventory_item) const
{
	if (already_dead())
		return							(false);

	return								(CObjectHandler::can_attach(inventory_item));
}

void CAI_Stalker::save (NET_Packet &packet)
{
	inherited::save			(packet);
	CInventoryOwner::save	(packet);
	brain().save			(packet);
	movement().SaveSmartCover(packet);
}

void CAI_Stalker::load (IReader &packet)		
{
	inherited::load			(packet);
	CInventoryOwner::load	(packet);
	brain().load			(packet);
	movement().LoadSmartCover(packet);
}

void CAI_Stalker::load_critical_wound_bones()
{
	fill_bones_body_parts			("head",		critical_wound_type_head);
	fill_bones_body_parts			("torso",		critical_wound_type_torso);
	fill_bones_body_parts			("hand_left",	critical_wound_type_hand_left);
	fill_bones_body_parts			("hand_right",	critical_wound_type_hand_right);
	fill_bones_body_parts			("leg_left",	critical_wound_type_leg_left);
	fill_bones_body_parts			("leg_right",	critical_wound_type_leg_right);
}

void CAI_Stalker::fill_bones_body_parts	(const char* bone_id, const ECriticalWoundType &wound_type)
{
	const char*					body_parts_section_id = pSettings->r_string(cNameSect(),"body_parts_section_id");
	VERIFY					(body_parts_section_id);

	const char*					body_part_section_id = pSettings->r_string(body_parts_section_id,bone_id);
	VERIFY					(body_part_section_id);

	IKinematics				*kinematics	= PKinematics(Visual());
	VERIFY					(kinematics);

	CInifile::Sect			&body_part_section = pSettings->r_section(body_part_section_id);
	CInifile::SectCIt		I = body_part_section.Data.begin();
	CInifile::SectCIt		E = body_part_section.Data.end();
	for ( ; I != E; ++I)
		m_bones_body_parts.insert	(
			std::make_pair(
				kinematics->LL_BoneID((*I).first),
				u32(wound_type)
			)
		);
}

void CAI_Stalker::on_before_change_team			()
{
	m_registered_in_combat_on_migration	= agent_manager().member().registered_in_combat(this);
}

void CAI_Stalker::on_after_change_team			()
{
	if (!m_registered_in_combat_on_migration)
		return;
		
	agent_manager().member().register_in_combat	(this);
}

float CAI_Stalker::shedule_Scale				()
{
	if (!sniper_update_rate())
		return				(inherited::shedule_Scale());

	return					(0.f);
}

void CAI_Stalker::aim_bone_id					(shared_str const &bone_id)
{
	m_aim_bone_id			= bone_id;
}

shared_str const &CAI_Stalker::aim_bone_id		() const
{
	return					(m_aim_bone_id);
}

void CAI_Stalker::aim_target					(Fvector &result, const CGameObject *object)
{
	VERIFY					(m_aim_bone_id.size());

	IKinematics* kinematics = PKinematics(object->Visual());
	VERIFY(kinematics);

	u16 bone_id = kinematics->LL_BoneID(*m_aim_bone_id);
	VERIFY2(bone_id != BI_NONE, make_string<const char*>("Cannot find bone %s", bone_id));

	kinematics->LL_GetBoneWorldPosition(bone_id, object->XFORM(), result);
}

bool CAI_Stalker::AlwaysTheCrow					()
{
	VERIFY					( character_physics_support	()	);
	return					(character_physics_support()->interactive_motion());
}

smart_cover::cover const* CAI_Stalker::get_current_smart_cover	( )
{
	if ( movement().current_params().cover_id() != movement().target_params().cover_id() )
		return				0;

	return					movement().current_params().cover();
}

smart_cover::loophole const* CAI_Stalker::get_current_loophole	( )
{
	if ( movement().current_params().cover_id() != movement().target_params().cover_id() )
		return				0;

	if ( movement().current_params().cover_loophole_id() != movement().target_params().cover_loophole_id() )
		return				0;

	return					movement().current_params().cover_loophole();
}

bool CAI_Stalker::can_fire_right_now							( )
{
	if (!ready_to_kill())
	{
		return false;
	}

	VERIFY(best_weapon());

	if (CWeapon* weapon = best_weapon() ? best_weapon()->cast_weapon() : nullptr)
	{
		return weapon->GetAmmoElapsed() + weapon->GetAmmoChamberElapsed() > 0;
	}

	return false;
}

bool CAI_Stalker::unlimited_ammo()
{
	return infinite_ammo() && g_Alive();
}

bool CAI_Stalker::infinite_fire()
{
	return false;
}

void CAI_Stalker::ResetBoneProtections(const char* imm_sect, const char* bone_sect)
{
	IKinematics* pKinematics = PKinematics(Visual());
	CInifile* ini = pKinematics->LL_UserData();
	if (ini)
	{
		if (imm_sect || ini->section_exist("immunities"))
		{
			imm_sect = imm_sect ? imm_sect : ini->r_string("immunities", "immunities_sect");
			conditions().LoadImmunities(imm_sect, pSettings);
		}

		if (bone_sect || ini->line_exist("bone_protection", "bones_protection_sect"))
		{
			bone_sect = ini->r_string("bone_protection", "bones_protection_sect");
			m_boneHitProtection->reload(bone_sect, pKinematics);
		}
	}
}

void CAI_Stalker::ChangeVisual(shared_str NewVisual)
{
	if (!NewVisual.size()) return;
	if (cNameVisual().size())
	{
		if (cNameVisual() == NewVisual) return;
	}

	cNameVisual_set(NewVisual);

	Visual()->dcast_PKinematics()->CalculateBones_Invalidate();
	Visual()->dcast_PKinematics()->CalculateBones(true);
};

