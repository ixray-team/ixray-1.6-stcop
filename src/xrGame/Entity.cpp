// Entity.cpp: implementation of the CEntity class.

//////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "Entity.h"
#include "Actor.h"
#include "CharacterPhysicsSupport.h"
#include "xrServer_Objects_ALife_Monsters.h"
#include "Entity.h"
#include "Level.h"
#include "seniority_hierarchy_holder.h"
#include "team_hierarchy_holder.h"
#include "squad_hierarchy_holder.h"
#include "group_hierarchy_holder.h"
#include "../Include/xrRender/Kinematics.h"
#include "monster_community.h"
#include "ai_space.h"
#include "alife_simulator.h"
#include "alife_time_manager.h"
#include "../xrScripts/script_callback_ex.h"
#include "../xrCore/Platform/OSCrash.h"

#define BODY_REMOVE_TIME		600000

//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////

CEntity::CEntity()
{
	m_registered_member		= false;
	LoadCallbackGlobals(m_isSkipKillActor, m_onSkipKillActor, "OnSkipKillActor");
}

CEntity::~CEntity()
{
}

CEntityConditionSimple *CEntity::create_entity_condition(CEntityConditionSimple* ec)
{
	if(!ec)
		m_entity_condition		= new CEntityConditionSimple();
	else
		m_entity_condition		= smart_cast<CEntityCondition*>(ec);
	
	return		m_entity_condition;
}

void CEntity::OnEvent		(NET_Packet& P, u16 type)
{
	inherited::OnEvent		(P,type);

	switch (type)
	{

	case GE_DIE:
		{
			ALife::_OBJECT_ID id;
			u32				cl;
			P >> id;
			P.r_u32			(cl);
			CObject			*who = Level().Objects.net_Find	(id);
			if (who && !IsGameTypeSingle())
			{
				if (this!=who)	/*if(bDebug) */ Msg( "%s killed by %s ...", cName().c_str(), who->cName().c_str() );
				else			/*if(bDebug) */ Msg( "%s dies himself ...", cName().c_str() );
			}
			Die				(who);
		}
		break;
	}
}

void CEntity::Die(CObject* who)
{
	if (!AlreadyDie()) set_death_time();
	set_ready_to_save();
	SetfHealth(-1.f);

	VERIFY(m_registered_member);
	m_registered_member = false;

	if (OnServer())
		Level().seniority_holder().team(g_Team()).squad(g_Squad()).group(g_Group()).unregister_member(this);
}

//обновление состояния
float CEntity::CalcCondition(float hit)
{

	// If Local() - perform some logic
	if (Local() && g_Alive()) {
		SetfHealth			(GetfHealth()-hit);
		SetfHealth			((GetfHealth()<-1000)?-1000:GetfHealth());
	}
	return hit;
}

void CEntity::Hit(SHit* pHDS)
{
	// *** process hit calculations
	// Calc impulse
	Fvector					vLocalDir;
	float					m = pHDS->dir.magnitude();
	VERIFY					(m>EPS);
	
	// convert impulse into local coordinate system
	Fmatrix					mInvXForm;
	mInvXForm.invert		(XFORM());
	mInvXForm.transform_dir	(vLocalDir,pHDS->dir);
	vLocalDir.invert		();

	// hit impulse
	if(pHDS->impulse) HitImpulse				(pHDS->impulse,pHDS->dir,vLocalDir); // @@@: WT
	
	// Calc amount (correct only on local player)
	float lost_health = CalcCondition(pHDS->damage());

	// Signal hit
	if(BI_NONE!=pHDS->bone())	HitSignal(lost_health,vLocalDir,pHDS->who,pHDS->boneID);

	// If Local() - perform some logic
	if (Local() && !g_Alive() && !AlreadyDie() && (m_killer_id == ALife::INVALID_OBJECT_ID)) {
		if (auto* Physics = character_physics_support())
		{
			Physics->RememberFatalCollisionHit(*pHDS);
		}
		KillEntity	(pHDS->whoID);
	}
	//must be last!!! @slipch
	inherited::Hit(pHDS);
}

void CEntity::Load		(const char* section)
{
	inherited::Load		(section);

	setVisible			(false);
	
	// Team params
	id_Team				= pSettings->read_if_exists<s32>(section,"team",-1);
	id_Squad			= pSettings->read_if_exists<s32>(section,"squad",-1);
	id_Group			= pSettings->read_if_exists<s32>(section,"group",-1);
	
#pragma todo("Jim to Dima: no specific figures or comments needed")	
	m_fMorale			= 66.f;

	//время убирания тела с уровня
	m_dwBodyRemoveTime	= pSettings->read_if_exists<u32>(section,"body_remove_time",BODY_REMOVE_TIME);
	//////////////////////////////////////
}

bool CEntity::net_Spawn		(CSE_Abstract* DC)
{
	PROF_EVENT("CEntity::net_Spawn");
	m_level_death_time		= 0;
	m_game_death_time		= 0;
	m_killer_id				= ALife::INVALID_OBJECT_ID;

	CSE_Abstract				*e	= (CSE_Abstract*)(DC);
	CSE_ALifeCreatureAbstract	*E	= smart_cast<CSE_ALifeCreatureAbstract*>(e);

	// Initialize variables
	if (E) {
		SetfHealth			(E->get_health());

		R_ASSERT2(!((E->get_killer_id() != ALife::INVALID_OBJECT_ID) && g_Alive()), make_string<const char*>("server entity [%s][%d] has an killer [%d] and not dead",
			E->name_replace(), E->ID, E->get_killer_id()));

		m_killer_id			= E->get_killer_id();
		if (m_killer_id == ID())
			m_killer_id		= ALife::INVALID_OBJECT_ID;
	}
	else
		SetfHealth			(1.0f);

	// load damage params
	if (!E) {
		// Car or trader only!!!!
		CSE_ALifeCar		*C	= smart_cast<CSE_ALifeCar*>(e);
		CSE_ALifeTrader		*T	= smart_cast<CSE_ALifeTrader*>(e);
		CSE_ALifeHelicopter	*H	= smart_cast<CSE_ALifeHelicopter*>(e);

		R_ASSERT2			(C||T||H,"Invalid entity (no inheritance from CSE_CreatureAbstract, CSE_ALifeItemCar and CSE_ALifeTrader and CSE_ALifeHelicopter)!");
		id_Team				= id_Squad = id_Group = 0;
	}
	else {
		id_Team				= E->g_team();
		id_Squad			= E->g_squad();
		id_Group			= E->g_group();

		CSE_ALifeMonsterBase	*monster	= smart_cast<CSE_ALifeMonsterBase*>(E);
		if (monster) {
			MONSTER_COMMUNITY		monster_community;
			monster_community.set	(pSettings->r_string(*cNameSect(), "species"));

			if(monster_community.team() != 255)
				id_Team = monster_community.team();
		}
	}

	if (g_Alive())
	{
		m_registered_member = true;
		Level().seniority_holder().team(g_Team()).squad(g_Squad()).group(g_Group()).register_member(this);
		++Level().seniority_holder().team(g_Team()).squad(g_Squad()).group(g_Group()).m_dwAliveCount;
	}

	if(!g_Alive())
	{
		m_level_death_time		= Device.dwTimeGlobal;
		m_game_death_time		= E->m_game_death_time;;
	}

	if (!inherited::net_Spawn(DC))
		return				(false);

//	SetfHealth			(E->fHealth);
	IKinematics* pKinematics = PKinematics(Visual());
	CInifile* ini = nullptr;

	if (pKinematics)
	{
		ini = pKinematics->LL_UserData();
	}
	
	if (ini)
	{
		if (ini->section_exist("damage_section"))
		{
			TDamageManager* DmgManager = GetComponent<TDamageManager>();
			DmgManager->reload(pSettings->r_string("damage_section", "damage"), ini);
		}

		TParticlesPlayer* PPlayer = GetOrCreateComponent<TParticlesPlayer>();
		PPlayer->LoadParticles(pKinematics);
	}
	return					true;
}

void CEntity::net_Destroy()
{
	if (m_registered_member) 
	{
		m_registered_member	= false;
		Level().seniority_holder().team(g_Team()).squad(g_Squad()).group(g_Group()).unregister_member(this);
	}

	inherited::net_Destroy	();

	set_ready_to_save		();
}

extern bool isGodMode();

void CEntity::KillEntity(ALife::_OBJECT_ID whoID, bool bypass_actor_check /*AVO: added for actor_before_death callback*/)
{
	CActor* ActorEntity = cast_actor();
	if (IsGameTypeSingle() && ActorEntity != nullptr && (bypass_actor_check != true))
	{
#ifndef MASTER_GOLD
		if (isGodMode())
		{
			luabind::functor<void> functor;
			R_ASSERT2(ai().script_engine().functor(m_onSkipKillActor, functor), "failed to get OnSkipKillActor functor");
			functor(ActorEntity, 0);
			return;
		}
#endif // MASTER_GOLD

		ActorEntity->RegisterPlayerDeath();
		ActorEntity->use_HolderEx(nullptr, true);
		ActorEntity->callback(GameObject::eActorBeforeDeath)(whoID);
		return;
	}

	if (whoID != ID()) {
#ifdef DEBUG
		if (m_killer_id != ALife::INVALID_OBJECT_ID) {
			Msg			("! Entity [%s][%s] already has killer with id %d, but new killer id arrived - %d",*cNameSect(),*cName(),m_killer_id,whoID);

			CObject		*old_killer = Level().Objects.net_Find(m_killer_id);
			Msg			("! Old killer is %s",old_killer ? *old_killer->cName() : "unknown");

			CObject		*new_killer = Level().Objects.net_Find(whoID);
			Msg			("! New killer is %s",new_killer ? *new_killer->cName() : "unknown");

			VERIFY		(m_killer_id == ALife::INVALID_OBJECT_ID);
		}
#endif
	}
	
	else 
	{
		if (m_killer_id != ALife::INVALID_OBJECT_ID)
			return;
	}
	
	m_killer_id			= whoID;

	set_death_time		();

	if (!getDestroy()){
		NET_Packet		P;
		u_EventGen		(P,GE_DIE,ID());
		P << whoID;
		P.w_u32			(0);
		if (OnServer())
			u_EventSend	(P, net_flags(true, true, false, true));
	}
};

void CEntity::reinit()
{
	inherited::reinit();
}

void CEntity::reload(const char* section)
{
	inherited::reload(section);

	TDamageManager* DmgManager = GetComponent<TDamageManager>();
	DmgManager->reload(section, "damage", pSettings);
}

void CEntity::set_death_time	()
{
	m_level_death_time	= Device.dwTimeGlobal;
	m_game_death_time	= ai().get_alife() ? ai().alife().time_manager().game_time() : Level().GetGameTime();
}

void CEntity::set_ready_to_save	()
{
}

DLL_Pure* CEntity::_construct()
{
	inherited::_construct();
	m_entity_condition = create_entity_condition(nullptr);
	TDamageManager& DmgManager = CreateComponent<TDamageManager>();
	DmgManager.m_object = this;

	return (this);
}

const u32 FORGET_KILLER_TIME = 180000;

void CEntity::shedule_Update	(u32 dt)
{
	inherited::shedule_Update	(dt);
	if (!getDestroy() && !g_Alive() && (m_killer_id != ALife::INVALID_OBJECT_ID)) {
		if (Device.dwTimeGlobal > m_level_death_time + FORGET_KILLER_TIME) {
			m_killer_id			= ALife::INVALID_OBJECT_ID;
			NET_Packet			P;
			u_EventGen			(P,GE_ASSIGN_KILLER,ID());
			P << ALife::INVALID_OBJECT_ID;
			if (IsGameTypeSingle())	u_EventSend			(P);
		}
	}
}

void CEntity::on_before_change_team	()
{
}

void CEntity::on_after_change_team	()
{
}

void CEntity::ChangeTeam(int team, int squad, int group)
{
	if ((team == g_Team()) && (squad == g_Squad()) && (group == g_Group())) return;

	if (!g_Alive())
	{
		Msg("! [entity-team] id=%u name='%s' team=%d squad=%d group=%d", ID(), cName().c_str(), team, squad, group);
#if USE_CXX_STACKTRACE
		Platform::WalkCxxStack([](const char* frame, void*) { Msg("* [entity-team] %s", frame); }, nullptr);
#endif
		return;
	}
	VERIFY					(m_registered_member);

	// remove from current team
	on_before_change_team	();
	Level().seniority_holder().team(g_Team()).squad(g_Squad()).group(g_Group()).unregister_member	(this);

	id_Team					= team;
	id_Squad				= squad;
	id_Group				= group;

	// add to new team
	Level().seniority_holder().team(g_Team()).squad(g_Squad()).group(g_Group()).register_member		(this);
	on_after_change_team	();
}
