////////////////////////////////////////////////////////////////////////////
//	Module 		: xrServer_Objects_ALife.h
//	Created 	: 19.09.2002
//  Modified 	: 04.06.2003
//	Author		: Oles Shyshkovtsov, Alexander Maksimchuk, Victor Reutskiy and Dmitriy Iassenev
//	Description : Server objects monsters for ALife simulator
////////////////////////////////////////////////////////////////////////////

#pragma once

#include "xrServer_Objects_ALife.h"
#include "xrServer_Objects_ALife_Items.h"
#include "../xrCore/Containers/associative_vector.h"
#include "alife_movement_manager_holder.h"
#include "../xrPhysics/net_physics_state.h"
#include "../xrGame/ai/stalker/ai_stalker_state_net.h"

class CALifeMonsterBrain;
class CALifeHumanBrain;
class CALifeOnlineOfflineGroupBrain;

xr_string TranslateName(const char* nameStr);

#pragma warning(push)
#pragma warning(disable:4005)

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeTraderAbstract, IPureStateUpdateObject)
	enum eTraderFlags {
		eTraderFlagInfiniteAmmo		= u32(1) << 0,
		eTraderFlagDummy			= u32(-1),
	};
//	float							m_fCumulativeItemMass;
//	int								m_iCumulativeItemVolume;
	u32								m_dwMoney;
	float							m_fMaxItemMass;
	Flags32							m_trader_flags;

	////////////////////////////////////////////////////
	//character profile info
#ifndef  AI_COMPILER
	shared_str						character_profile		();
	void							set_character_profile	(shared_str);
	shared_str						specific_character		();
	void							set_specific_character	(shared_str);
#endif

	s32		m_community_index;
	s32		m_reputation;
	s32			m_rank;
	xr_string						m_character_name;
	shared_str						m_icon_name;
	xr_string						m_character_name_raw;

	bool							m_deadbody_can_take;
	bool							m_deadbody_closed;

#ifdef XRGAME_EXPORTS
	//для работы с relation system
	ALife::_OBJECT_ID								object_id				() const;
	s32		Community				() const;
	const char*							CommunityName			() const;
	s32			Rank					();
	s32		Reputation				();
	void							SetRank					(s32 val);

#endif

	shared_str						m_sCharacterProfile;
	shared_str						m_SpecificCharacter;

	//буферный вектор проверенных персонажей
	xr_vector<shared_str> m_CheckedCharacters;
	xr_vector<shared_str> m_DefaultCharacters;

public:	
									CSE_ALifeTraderAbstract		(const char* caSection);
virtual ~CSE_ALifeTraderAbstract	() override;
	// we need this to prevent virtual inheritance :-(
	virtual CSE_Abstract			*base						() { return nullptr; }
	virtual const CSE_Abstract		*base						() const { return nullptr; }
	virtual CSE_Abstract			*init						();
	virtual CSE_Abstract			*cast_abstract				() {return 0;};
	virtual CSE_ALifeTraderAbstract	*cast_trader_abstract		() {return this;};
	// end of the virtual inheritance dependant code
			void 			OnChangeProfile				(PropValue* sender);

#ifdef XRGAME_EXPORTS
	virtual	void					add_online					(const bool &update_registries);
	virtual	void					add_offline					(const xr_vector<ALife::_OBJECT_ID> &saved_children, const bool &update_registries);
#if 0//def DEBUG
			bool					check_inventory_consistency	();
#endif
			void					vfInitInventory				();
	virtual void					spawn_supplies				();
#endif
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeTrader,CSE_ALifeDynamicObjectVisual,CSE_ALifeTraderAbstract)
									CSE_ALifeTrader			(const char* caSection);
virtual ~CSE_ALifeTrader		() override;
virtual bool					interactive				() const override;
virtual CSE_Abstract			*init					() override;
virtual CSE_Abstract			*base					() override;
virtual const CSE_Abstract		*base					() const override;
	virtual bool					natural_weapon			() const {return false;}
	virtual bool					natural_detector		() const {return false;}

#ifdef XRGAME_EXPORTS
			u32						dwfGetItemCost			(CSE_ALifeInventoryItem *tpALifeInventoryItem);
virtual void					spawn_supplies			() override;
virtual void					add_online				(const bool &update_registries) override;
virtual void					add_offline				(const xr_vector<ALife::_OBJECT_ID> &saved_children, const bool &update_registries) override;
#endif
#ifndef MASTER_GOLD
virtual bool					match_configuration		() const override;
#endif
virtual CSE_Abstract			*cast_abstract			() override {return this;};
virtual CSE_ALifeTraderAbstract	*cast_trader_abstract	() override {return this;};
virtual CSE_ALifeTrader			*cast_trader			() override {return this;};
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeAnomalyZone,CSE_ALifeSpaceRestrictor)
	f32								m_maxPower;
	ALife::EHitType					m_tHitType;
	u32								m_owner_id;
	u32								m_enabled_time;
	u32								m_disabled_time;
	u32								m_start_time_shift;

									CSE_ALifeAnomalyZone		(const char* caSection);
virtual ~CSE_ALifeAnomalyZone	() override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeAnomalousZone,CSE_ALifeAnomalyZone)
	CSE_ALifeItemWeapon				*m_tpCurrentBestWeapon;
	float							m_offline_interactive_radius;
	u32								m_artefact_position_offset;
	u16								m_artefact_spawn_count;

									CSE_ALifeAnomalousZone	(const char* caSection);
virtual ~CSE_ALifeAnomalousZone	() override;
virtual CSE_Abstract			*init					() override;
virtual CSE_Abstract			*base					() override;
virtual const CSE_Abstract		*base					() const override;
	virtual CSE_Abstract			*cast_abstract			() {return this;};
virtual CSE_ALifeAnomalousZone	*cast_anomalous_zone	() override {return this;};
	virtual u32						ef_anomaly_type			() const;
virtual u32						ef_weapon_type			() const override;
	virtual u32						ef_creature_type		() const;
#ifdef XRGAME_EXPORTS
			void					spawn_artefacts			();
virtual void					on_spawn				() override;
	virtual	CSE_ALifeItemWeapon		*tpfGetBestWeapon		(ALife::EHitType		&tHitType,				float &fHitPower);
	virtual	ALife::EMeetActionType	tfGetActionType			(CSE_ALifeSchedulable	*tpALifeSchedulable,	int iGroupIndex, bool bMutualDetection);
	virtual bool					bfActive				();
	virtual CSE_ALifeDynamicObject	*tpfGetBestDetector		();
virtual bool					keep_saved_data_anyway	() const override;
#endif
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeTorridZone,CSE_ALifeAnomalyZone,CSE_Motion)
									CSE_ALifeTorridZone		(const char* caSection);
virtual ~CSE_ALifeTorridZone	() override;
virtual CSE_Motion*		motion					() override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeZoneVisual,CSE_ALifeAnomalousZone,CSE_Visual)
shared_str attack_animation;
CSE_ALifeZoneVisual	(const char* caSection);
virtual ~CSE_ALifeZoneVisual	() override;
virtual CSE_Visual* 	visual					() override;
SERVER_ENTITY_DECLARE_END

//---------------------------------------------------------------------------------------------------------
//---------------------------------------------------------------------------------------------------------
//---------------------------------------------------------------------------------------------------------

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeCreatureAbstract,CSE_ALifeDynamicObjectVisual)
private:
	float							fHealth;
	ALife::_OBJECT_ID				m_killer_id;
public:
	u8								s_team;
	u8								s_squad;
	u8								s_group;
	
	float							m_fMorale;
	float							m_fAccuracy;
	float							m_fIntelligence;

	u32								timestamp;				// server(game) timestamp
	u8								flags;
	float							o_model;				// model yaw
	SRotation						o_torso;				// torso in world coords
	bool							m_bDeathIsProcessed;

	xr_vector<ALife::_OBJECT_ID>	m_dynamic_out_restrictions;
	xr_vector<ALife::_OBJECT_ID>	m_dynamic_in_restrictions;

	u32								m_ef_creature_type;
	u32								m_ef_weapon_type;
	u32								m_ef_detector_type;

	ALife::_TIME_ID					m_game_death_time;
									
									CSE_ALifeCreatureAbstract(const char* caSection);
virtual ~CSE_ALifeCreatureAbstract() override;
	virtual u8						g_team					();
	virtual u8						g_squad					();
	virtual u8						g_group					();
	
	IC		float					get_health				() const								{ return fHealth;}
	IC		ALife::_OBJECT_ID		get_killer_id			() const								{ return m_killer_id; }

	void							set_health				(float const health_value);
	void							set_killer_id			(ALife::_OBJECT_ID const killer_id);
	bool							assign_killer_id		(ALife::_OBJECT_ID const killer_id);

	IC		bool					g_Alive					() const								{ return (get_health() > 0.f);}
virtual bool					used_ai_locations		() const override;
virtual bool					can_switch_online		() const override;
virtual bool					can_switch_offline		() const override;
	virtual u32						ef_creature_type		() const;
virtual u32						ef_weapon_type			() const override;
virtual u32						ef_detector_type		() const override;
virtual CSE_ALifeCreatureAbstract	*cast_creature_abstract		() override {return this;};
#ifdef XRGAME_EXPORTS
	virtual	void					on_death				(CSE_Abstract *killer);
virtual void					on_spawn				() override;
#endif
#ifndef MASTER_GOLD
virtual bool					match_configuration		() const override;
#endif
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN3(CSE_ALifeMonsterAbstract,CSE_ALifeCreatureAbstract,CSE_ALifeSchedulable,CMovementManagerHolder)

	float								m_fMaxHealthValue;
	float								m_fRetreatThreshold;
	float								m_fEyeRange;
	float								m_fHitPower;
	ALife::EHitType						m_tHitType;
	shared_str							m_out_space_restrictors;
	shared_str							m_in_space_restrictors;
	FixedVector<float,ALife::eHitTypeMax>	m_fpImmunityFactors;

	ALife::_OBJECT_ID					m_smart_terrain_id;
	
	//---------------------------------------------------------
	// bool if monster under smart terrain and currently executes task
	// if monster on the way then (m_smart_terrain_id != 0xffff) && (!m_task_reached)
	bool								m_task_reached;		
	//---------------------------------------------------------

	int									m_rank;

	ALife::_TIME_ID						m_stay_after_death_time_interval;
public:
	ALife::_OBJECT_ID				m_group_id;

public:
									CSE_ALifeMonsterAbstract(const char*					caSection);
virtual ~CSE_ALifeMonsterAbstract() override;
	IC		float					g_MaxHealth				()	const									{ return m_fMaxHealthValue;	}
virtual CSE_Abstract			*init					() override;
virtual CSE_Abstract			*base					() override;
virtual const CSE_Abstract		*base					() const override;
virtual CSE_Abstract			*cast_abstract			() override {return this;};
virtual CSE_ALifeSchedulable	*cast_schedulable		() override {return this;};
virtual CSE_ALifeMonsterAbstract*cast_monster_abstract	() override {return this;};

	IC		CALifeMonsterBrain		&brain					() const {VERIFY(m_brain); return(*m_brain);}
	virtual CALifeMonsterBrain		*create_brain			();
virtual u32						ef_creature_type		() const override;
virtual u32						ef_weapon_type			() const override;
virtual u32						ef_detector_type		() const override;
	
	IC		int						Rank					(){return m_rank;}
	
#ifdef XRGAME_EXPORTS
			void					kill					();
			bool					has_detector			();
#endif // #ifdef XRGAME_EXPORTS

#ifndef XRGAME_EXPORTS
	virtual	void					update					()	{};
#else
virtual void					update					() override;
virtual CSE_ALifeItemWeapon		*tpfGetBestWeapon		(ALife::EHitType		&tHitType,				float	&fHitPower) override;
virtual ALife::EMeetActionType	tfGetActionType			(CSE_ALifeSchedulable	*tpALifeSchedulable,	int		iGroupIndex,	bool bMutualDetection) override;
virtual bool					bfActive				() override;
virtual CSE_ALifeDynamicObject	*tpfGetBestDetector		() override;
	virtual	void					vfDetachAll				(bool					bFictitious = false) {};
			void					vfCheckForPopulationChanges();
virtual void					add_online				(const bool &update_registries) override;
virtual void					add_offline				(const xr_vector<ALife::_OBJECT_ID> &saved_children, const bool &update_registries) override;
virtual void					on_register				() override;
virtual void					on_unregister			() override;
virtual Fvector					draw_level_position		() const override;
virtual bool					redundant				() const override;
virtual void					on_location_change		() const override;
virtual CSE_ALifeDynamicObject const&	get_object		() const override { return *this; }
virtual CSE_ALifeDynamicObject&			get_object		() override { return *this; }

#endif
virtual bool					need_update				(CSE_ALifeDynamicObject *object) override;

private:
	CALifeMonsterBrain				*m_brain;

public:
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN3(CSE_ALifeCreatureActor,CSE_ALifeCreatureAbstract,CSE_ALifeTraderAbstract,CSE_PHSkeleton)
	
	u16								mstate;
	Fvector							accel;
	Fvector							velocity;
//	float							fArmor;
	float							fRadiation;
	u8								weapon;
	bool							IsWaunded;
	///////////////////////////////////////////
	u16								m_u16NumItems;
	ALife::_OBJECT_ID				m_holderID;

	//using PH_STATES = xr_deque<SPHNetState>;
	//using PH_STATES_it = PH_STATES::iterator;

	SPHNetState						m_AliveState;
//	PH_STATES						m_DeadStates;

	// статический массив - 6 float(вектора пределов квантизации) + m_u16NumItems*(7 u8) (позиция и поворот кости)
	u8								m_BoneDataSize;
	char							m_DeadBodyData[1024];
	///////////////////////////////////////////
									CSE_ALifeCreatureActor	(const char* caSection);
virtual ~CSE_ALifeCreatureActor	() override;
virtual CSE_Abstract			*base					() override;
virtual const CSE_Abstract		*base					() const override;
virtual CSE_Abstract			*init					() override;
virtual void					load					(NET_Packet &tNetPacket) override;
virtual bool					can_save				()const override {return true;}
	virtual bool					natural_weapon			() const {return false;}
	virtual bool					natural_detector		() const {return false;}
#ifdef XRGAME_EXPORTS
virtual void					spawn_supplies			() override;
virtual void					add_online				(const bool &update_registries) override;
virtual void					add_offline				(const xr_vector<ALife::_OBJECT_ID> &saved_children, const bool &update_registries) override;
#endif
#ifndef MASTER_GOLD
virtual bool					match_configuration		() const override;
#endif
virtual CSE_Abstract			*cast_abstract			() override {return this;};
virtual CSE_ALifeTraderAbstract	*cast_trader_abstract	() override {return this;};
public:
virtual bool					Net_Relevant			() override;
virtual void SyncRead(NET_Packet& Packet) override;
virtual void SyncWrite(NET_Packet& Packet) override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeCreatureCrow,CSE_ALifeCreatureAbstract)
									CSE_ALifeCreatureCrow	(const char* caSection);
virtual ~CSE_ALifeCreatureCrow	() override;
virtual bool					used_ai_locations		() const override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeCreaturePhantom,CSE_ALifeCreatureAbstract)
									CSE_ALifeCreaturePhantom	(const char* caSection);
virtual ~CSE_ALifeCreaturePhantom	() override;
virtual bool					used_ai_locations			() const override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeMonsterRat,CSE_ALifeMonsterAbstract,CSE_ALifeInventoryItem)
	// Personal characteristics:
	float							fEyeFov;
	float							fEyeRange;
	float							fMinSpeed;
	float							fMaxSpeed;
	float							fAttackSpeed;
	float							fMaxPursuitRadius;
	float							fMaxHomeRadius;
	// morale
	float							fMoraleSuccessAttackQuant;
	float							fMoraleDeathQuant;
	float							fMoraleFearQuant;
	float							fMoraleRestoreQuant;
	u16								u16MoraleRestoreTimeInterval;
	float							fMoraleMinValue;
	float							fMoraleMaxValue;
	float							fMoraleNormalValue;
	// attack
	float							fHitPower;
	u16								u16HitInterval;
	float							fAttackDistance;
	float							fAttackAngle;
	float							fAttackSuccessProbability;

									CSE_ALifeMonsterRat	(const char* caSection);				// constructor for variable initialization
virtual ~CSE_ALifeMonsterRat() override;
virtual bool					bfUseful() override;
virtual CSE_Abstract			*init				() override;
virtual CSE_Abstract			*base				() override;
virtual const CSE_Abstract		*base				() const override;
virtual CSE_Abstract			*cast_abstract			() override {return this;};
virtual CSE_ALifeInventoryItem	*cast_inventory_item	() override {return this;};

SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeMonsterZombie,CSE_ALifeMonsterAbstract)
	// Personal characteristics:
	float							fEyeFov;
	float							fEyeRange;
	float							fMinSpeed;
	float							fMaxSpeed;
	float							fAttackSpeed;
	float							fMaxPursuitRadius;
	float							fMaxHomeRadius;
	// attack
	float							fHitPower;
	u16								u16HitInterval;
	float							fAttackDistance;
	float							fAttackAngle;

									CSE_ALifeMonsterZombie	(const char* caSection);				// constructor for variable initialization
virtual ~CSE_ALifeMonsterZombie	() override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeMonsterBase,CSE_ALifeMonsterAbstract,CSE_PHSkeleton)
	ALife::_OBJECT_ID m_spec_object_id;

	float f_health = 1.0f;
	u16 u_motion_idx = u16(-1);
	u16 u_motion_slot = u16(-1);
	net_physics_state* physics_state = nullptr;
	bool phSyncFlag = false;

	Flags8 m_flags;
	u8 m_custom_flags = 0;

	enum class eMonsterSound : u8
	{
		monster_sound_no = 0u,

		monster_sound_play,
		monster_sound_play_with_delay,
		monster_sound_dummy
	};
	enum sync_flags {
		fHasCustomSyncFlag = (1 << 5)
	};

	eMonsterSound m_snd_sync_flag = eMonsterSound::monster_sound_no;
	u32 m_snd_sync_sound_delay = 0;
	u8 m_snd_sync_sound = 0;

									CSE_ALifeMonsterBase	(const char* caSection);				// constructor for variable initialization
virtual ~CSE_ALifeMonsterBase	() override;
virtual void					load					(NET_Packet &tNetPacket) override;
virtual CSE_Abstract			*cast_abstract			() override {return this;}
#ifdef XRGAME_EXPORTS
virtual void					spawn_supplies			(const char*) override {}
virtual void					spawn_supplies			() override {}
#endif

virtual void SyncRead(NET_Packet& Packet) override;
virtual void SyncWrite(NET_Packet& Packet) override;

#ifdef XRGAME_EXPORTS
virtual void					on_spawn				() override;
virtual void					add_online				(const bool &update_registries) override;
virtual void					add_offline				(const xr_vector<ALife::_OBJECT_ID> &saved_children, const bool &update_registries) override;
#endif // XRGAME_EXPORTS
virtual bool Net_Relevant() override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifePsyDogPhantom,CSE_ALifeMonsterBase)
									CSE_ALifePsyDogPhantom	(const char* caSection);				// constructor for variable initialization
virtual ~CSE_ALifePsyDogPhantom	() override;
virtual CSE_Abstract			*cast_abstract			() override {return this;}
#ifdef XRGAME_EXPORTS
virtual bool					bfActive				() override {return false;}
#endif
SERVER_ENTITY_DECLARE_END

//-------------------------------
SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeHumanAbstract,CSE_ALifeTraderAbstract,CSE_ALifeMonsterAbstract)


public:
									CSE_ALifeHumanAbstract	(const char* caSection);
virtual ~CSE_ALifeHumanAbstract	() override;
virtual CSE_Abstract			*init					() override;
virtual CSE_Abstract			*base					() override;
virtual const CSE_Abstract		*base					() const override;
virtual CSE_Abstract			*cast_abstract			() override {return this;};
virtual CSE_ALifeTraderAbstract	*cast_trader_abstract	() override {return this;};
virtual CSE_ALifeHumanAbstract	*cast_human_abstract	() override {return this;};
virtual bool					natural_weapon			() const override {return false;}
virtual bool					natural_detector		() const override {return false;}
	IC		CALifeHumanBrain		&brain					() const {VERIFY(m_brain); return(*m_brain);}
virtual CALifeMonsterBrain		*create_brain			() override;

#ifdef XRGAME_EXPORTS
virtual void					update					() override;
virtual CSE_ALifeItemWeapon		*tpfGetBestWeapon		(ALife::EHitType &tHitType, float &fHitPower) override;
virtual bool					bfPerformAttack			() override;
virtual void					vfUpdateWeaponAmmo		() override;
virtual void					vfProcessItems			() override;
virtual void					vfAttachItems			(ALife::ETakeType tTakeType = ALife::eTakeTypeAll) override;
virtual ALife::EMeetActionType	tfGetActionType			(CSE_ALifeSchedulable *tpALifeSchedulable, int iGroupIndex, bool bMutualDetection) override;
virtual CSE_ALifeDynamicObject	*tpfGetBestDetector		() override;
virtual void					vfDetachAll				(bool bFictitious = false) override;
virtual void					spawn_supplies			() override;
virtual void					on_register				() override;
virtual void					on_unregister			() override;
virtual void					add_online				(const bool &update_registries) override;
virtual void					add_offline				(const xr_vector<ALife::_OBJECT_ID> &saved_children, const bool &update_registries) override;
#endif

private:
	CALifeHumanBrain				*m_brain;

SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeHumanStalker,CSE_ALifeHumanAbstract,CSE_PHSkeleton)
	shared_str						m_start_dialog;
#ifdef XRGAME_EXPORTS
	aistalker_state_net				m_state_mngr;
#endif
									CSE_ALifeHumanStalker	(const char* caSection);
virtual ~CSE_ALifeHumanStalker	() override;
virtual void					load					(NET_Packet &tNetPacket) override;
virtual bool					Net_Relevant() override;
virtual CSE_Abstract			*cast_abstract			() override {return this;}

virtual void SyncRead(NET_Packet& Packet) override;
virtual void SyncWrite(NET_Packet& Packet) override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN3(CSE_ALifeOnlineOfflineGroup,CSE_ALifeDynamicObject,CSE_ALifeSchedulable,CMovementManagerHolder)
public:
									CSE_ALifeOnlineOfflineGroup	(const char* caSection);
virtual ~CSE_ALifeOnlineOfflineGroup() override;
virtual CSE_Abstract			*base						() override;
virtual const CSE_Abstract		*base						() const override;
virtual CSE_Abstract			*init						() override;
virtual CSE_Abstract			*cast_abstract				() override {return this;};
virtual CSE_ALifeSchedulable	*cast_schedulable			() override {return this;};
virtual CSE_ALifeOnlineOfflineGroup	*cast_online_offline_group	() override {return this;};
#ifdef XRGAME_EXPORTS
	virtual CALifeSmartTerrainTask	*get_current_task			();
#endif // #ifdef XRGAME_EXPORTS

public:
	typedef CSE_ALifeMonsterAbstract						MEMBER;
	typedef associative_vector<ALife::_OBJECT_ID,MEMBER*>	MEMBERS;

private:
	MEMBERS							m_members;
	void STATE_SerializePerElem(ISaveObject& Object, std::pair<ALife::_OBJECT_ID, MEMBER*>& Value);

#ifdef XRGAME_EXPORTS

private:
	CALifeOnlineOfflineGroupBrain	*m_brain;

public:
	IC		CALifeOnlineOfflineGroupBrain	&brain	() const {VERIFY(m_brain); return(*m_brain);}

public:
virtual CSE_ALifeItemWeapon		*tpfGetBestWeapon		(ALife::EHitType &tHitType, float &fHitPower) override;
virtual ALife::EMeetActionType	tfGetActionType			(CSE_ALifeSchedulable *tpALifeSchedulable, int iGroupIndex, bool bMutualDetection) override;
virtual bool					bfActive				() override;
virtual CSE_ALifeDynamicObject	*tpfGetBestDetector		() override;
virtual void					update					() override;
virtual bool					need_update				(CSE_ALifeDynamicObject *object) override;
			void					register_member			(ALife::_OBJECT_ID member_id);
			void					unregister_member		(ALife::_OBJECT_ID member_id);
			void					notify_on_member_death	(MEMBER *member);
			MEMBER					*member					(ALife::_OBJECT_ID member_id, bool no_assert = false);
virtual void					on_before_register		() override;
			void					on_after_game_load		();
virtual bool					synchronize_location	() override;
virtual void					try_switch_online		() override;
virtual void					try_switch_offline		() override;
virtual void					switch_online			() override;
virtual void					switch_offline			() override;
virtual bool					redundant				() const override;
virtual void					on_location_change		() const override;
virtual CSE_ALifeDynamicObject const&	get_object		() const override { return *this; }
virtual CSE_ALifeDynamicObject&			get_object		() override { return *this; }
			ALife::_OBJECT_ID		commander_id			();	
			MEMBERS const&			squad_members			() const;
			int						get_squad_memberId(int index) const { return m_members.get_key_at(index); }
			MEMBER*					get_squad_member(int index) const { return m_members.get_value_at(index); }
			u32						npc_count				() const;
			void					clear_location_types	();
			void					add_location_type		(const char* mask);	
			void					force_change_position	(Fvector position);
virtual void					on_failed_switch_online	() override;	
#else
public:
	virtual void					update					() {};
#endif

SERVER_ENTITY_DECLARE_END

#pragma warning(pop)