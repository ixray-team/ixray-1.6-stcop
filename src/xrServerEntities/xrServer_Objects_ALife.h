////////////////////////////////////////////////////////////////////////////
//	Module 		: xrServer_Objects_ALife.h
//	Created 	: 19.09.2002
//  Modified 	: 04.06.2003
//	Author		: Oles Shyshkovtsov, Alexander Maksimchuk, Victor Reutskiy and Dmitriy Iassenev
//	Description : Server objects for ALife simulator
////////////////////////////////////////////////////////////////////////////

#ifndef xrServer_Objects_ALifeH
#define xrServer_Objects_ALifeH

#include "pch_script.h"
#include "xrServer_Objects.h"
#include "alife_space.h"
#include "game_graph_space.h"
#ifdef XRGAME_EXPORTS
#include "alife_smart_terrain_task.h"
#endif //#ifdef XRGAME_EXPORTS

#pragma warning(push)
#pragma warning(disable:4005)

#ifdef XRGAME_EXPORTS
	class CALifeSimulator;
	class CALifeSmartTerrainTask;
#endif

class CSE_ALifeItemWeapon;
class CSE_ALifeDynamicObject;
class CSE_ALifeObject;
struct ISE_AbstractLEOwner;
class CALifeMonsterAbstract;


struct  SFillPropData
{
	RTokenVec 						locations[4];
	RStringVec						level_ids;
	RTokenVec 						story_names;
	RTokenVec 						spawn_story_names;
	RStringVec						character_profiles;
	RStringVec						smart_covers;
	xr_map<shared_str, u32>			location_colors;
	xr_atomic_u32					counter;
	SFillPropData					();
	~SFillPropData					();
	void							load					();
	void							unload					();
	void							inc						();
	void							dec						();
};

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeSchedulable,IPureSchedulableObject)
	CSE_ALifeItemWeapon				*m_tpCurrentBestWeapon;
	CSE_ALifeDynamicObject			*m_tpBestDetector;
	u64								m_schedule_counter;

									CSE_ALifeSchedulable	(const char* caSection);
virtual ~CSE_ALifeSchedulable	() override;
	// we need this to prevent virtual inheritance :-(
	virtual CSE_Abstract			*base					() { return nullptr; }
	virtual const CSE_Abstract		*base					() const { return nullptr; }
	virtual CSE_Abstract			*init					();
	virtual CSE_ALifeSchedulable	*cast_schedulable		() {return this;};
	virtual CSE_Abstract			*cast_abstract			() {return 0;};
	// end of the virtual inheritance dependant code
	virtual bool					need_update				(CSE_ALifeDynamicObject *object);
	virtual u32						ef_creature_type		() const;
	virtual u32						ef_anomaly_type			() const;
	virtual u32						ef_weapon_type			() const;
	virtual u32						ef_detector_type		() const;
	virtual bool					natural_weapon			() const {return true;}
	virtual bool					natural_detector		() const {return true;}
#ifdef XRGAME_EXPORTS
	virtual	CSE_ALifeItemWeapon		*tpfGetBestWeapon		(ALife::EHitType		&tHitType,			float		&fHitPower) = 0;
	virtual bool					bfPerformAttack			()											{return(true);};
	virtual	void					vfUpdateWeaponAmmo		()											{};
	virtual	void					vfProcessItems			()											{};
	virtual	void					vfAttachItems			(ALife::ETakeType		tTakeType = ALife::eTakeTypeAll)		{};
	virtual	ALife::EMeetActionType	tfGetActionType			(CSE_ALifeSchedulable	*tpALifeSchedulable,int			iGroupIndex, bool bMutualDetection) = 0;
	virtual bool					bfActive				()															= 0;
	virtual CSE_ALifeDynamicObject	*tpfGetBestDetector		()															= 0;
#endif
};

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeGraphPoint,CSE_Abstract)
public:
	shared_str						m_caConnectionLevelName;
	shared_str						m_caConnectionPointName;
	u8								m_tLocations[GameGraph::LOCATION_TYPE_COUNT];

									CSE_ALifeGraphPoint	(const char* caSection);
virtual ~CSE_ALifeGraphPoint() override;
virtual bool					match_configuration	() const override { return false; }

#if !defined(XRGAME_EXPORTS)
	virtual void 			on_render				(CDUInterface* du, ISE_AbstractLEOwner* owner, bool bSelected, const Fmatrix& parent,int priority, bool strictB2F);
	void					ChangeColorEvent(PropValue*);
	Fcolor RenderColor;

#endif
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeObject,CSE_Abstract,CRandom)
	enum {
		flUseSwitches		= u32(1) << 0,
		flSwitchOnline		= u32(1) << 1,
		flSwitchOffline		= u32(1) << 2,
		flInteractive		= u32(1) << 3,
		flVisibleForAI		= u32(1) << 4,
		flUsefulForAI		= u32(1) << 5,
		flOfflineNoMove		= u32(1) << 6,
		flUsedAI_Locations	= u32(1) << 7,
		flGroupBehaviour	= u32(1) << 8,
		flCanSave			= u32(1) << 9,
		flVisibleForMap		= u32(1) << 10,
		flUseSmartTerrains	= u32(1) << 11,
		flCheckForSeparator	= u32(1) << 12,
	};

public:
	typedef CSE_Abstract inherited;
	GameGraph::_GRAPH_ID			m_tGraphID;
	float							m_fDistance;
	bool							m_bOnline;
	bool							m_bDirectControl;
	u32								m_tNodeID;
	flags32							m_flags;
	ALife::_STORY_ID				m_story_id;
	ALife::_SPAWN_STORY_ID			m_spawn_story_id;
	shared_str						m_script_story_ID;

#ifdef XRGAME_EXPORTS
	CALifeSimulator					*m_alife_simulator;
	shared_str						m_spawn_build;
#endif

									CSE_ALifeObject		(const char* caSection);
virtual ~CSE_ALifeObject	() override;
	virtual bool					used_ai_locations	() const;
	virtual bool					can_save			() const;
	virtual bool					can_switch_online	() const;
	virtual bool					can_switch_offline	() const;
	virtual bool					interactive			() const;
virtual CSE_ALifeObject			*cast_alife_object	() override {return this;}
			bool					move_offline		() const;
			void					can_switch_online	(bool value);
			void					can_switch_offline	(bool value);
			void					use_ai_locations	(bool value);
			void					interactive			(bool value);
			void					move_offline		(bool value);
			bool					visible_for_map		() const;
			void					visible_for_map		(bool value);
	virtual u32						ef_equipment_type	() const;
	virtual u32						ef_main_weapon_type	() const;
	virtual u32						ef_weapon_type		() const;
	virtual u32						ef_detector_type	() const;

#ifdef XRGAME_EXPORTS
private:
	virtual u32						getCountValueToSpawn(const char* spawnArgs);
	virtual float					parseFloatParameterValue(const char* spawnArgs, const char* parameterName, float defaultValue = 0.0f);
	virtual int						parseIntParameterValue(const char* spawnArgs, const char* parameterName, int defaultValue = 0);
	virtual bool					parseBoolParameterValue(const char* spawnArgs, const char* parameterName);
			shared_str				parseStringParameterValue(const char* spawnArgs, const char* parameterName);
	virtual CSE_Abstract*			setAddonFlagsIsWeapon(CSE_Abstract* E, const char* spawnArgs);
	virtual void					spawnAmmoForWeapon(const char* wpnSection, CSE_Abstract* E, int i_ammo_type, u32 countAmmoBoxesToSpawn);
	virtual void					setItemCondition(CSE_Abstract* E, float condition);
	virtual void					parseLoadouts(CInifile& ini, xr_vector <CInifile::Sect*>& m_loadouts);
	virtual void					processingSpawnFullRandomLoadout(CInifile& ini);
	virtual void					processingSpawnOnceRandomitemByRandomLoadout(CInifile& ini);
	virtual void					processingSpawnOnceRandomItemPerEachLoadouts(CInifile& ini);
	virtual void					processingVanillaSpawn(CInifile& ini);
#endif

public:
#ifdef XRGAME_EXPORTS
	virtual void					spawn_supplies		(const char*);
	virtual void					spawn_supplies		();
			void					spawn_build			(const char* build = nullptr);
			CALifeSimulator			&alife				() const;
	virtual Fvector					draw_level_position	() const;
	virtual	bool					keep_saved_data_anyway	() const;
#endif
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeGroupAbstract, IPureStateUpdateObject)
	ALife::OBJECT_VECTOR			m_tpMembers;
	bool							m_bCreateSpawnPositions;
	u16								m_wCount;
	ALife::_TIME_ID					m_tNextBirthTime;

									CSE_ALifeGroupAbstract	(const char* caSection);
virtual ~CSE_ALifeGroupAbstract	() override;
	virtual	CSE_Abstract			*init					();
	virtual CSE_Abstract			*base					() { return nullptr; }
	virtual const CSE_Abstract		*base					() const { return nullptr; }
	virtual CSE_ALifeGroupAbstract	*cast_group_abstract	() {return this;};
	virtual CSE_Abstract			*cast_abstract			() {return 0;};
#ifdef XRGAME_EXPORTS
	virtual	bool					synchronize_location	();
	virtual	void					try_switch_online		();
	virtual	void					try_switch_offline		();
	virtual	void					switch_online			();
	virtual	void					switch_offline			();
	virtual	bool					redundant				() const;
#endif
SERVER_ENTITY_DECLARE_END

template<class __A> class CSE_ALifeGroupTemplate : public __A, public CSE_ALifeGroupAbstract {
	typedef __A					inherited1;
	typedef CSE_ALifeGroupAbstract inherited2;
public:
									CSE_ALifeGroupTemplate(const char* caSection) : __A(pSettings->line_exist(caSection,"monster_section") ? pSettings->r_string(caSection,"monster_section") : caSection), CSE_ALifeGroupAbstract(caSection)
	{
	};

	virtual ~CSE_ALifeGroupTemplate() override = default;

	virtual void STATE_Read			(NET_Packet	&tNetPacket, u16 size) override
	{
		inherited1::STATE_Read		(tNetPacket,size);
		inherited2::STATE_Read		(tNetPacket,size);
	};

	virtual void STATE_Write		(NET_Packet	&tNetPacket) override
	{
		inherited1::STATE_Write		(tNetPacket);
		inherited2::STATE_Write		(tNetPacket);
	};

	virtual void UPDATE_Read		(NET_Packet	&tNetPacket) override
	{
		inherited1::UPDATE_Read		(tNetPacket);
		inherited2::UPDATE_Read		(tNetPacket);
	};

	virtual void UPDATE_Write		(NET_Packet	&tNetPacket) override
	{
		inherited1::UPDATE_Write	(tNetPacket);
		inherited2::UPDATE_Write	(tNetPacket);
	};

	virtual void STATE_Serialize(ISaveObject& Object) override
	{
		inherited1::STATE_Serialize(Object);
		inherited2::STATE_Serialize(Object);
	};

	virtual void UPDATE_Serialize(ISaveObject& Object) override
	{
		inherited1::UPDATE_Serialize(Object);
		inherited2::UPDATE_Serialize(Object);
	};

	virtual CSE_Abstract *init		() override
	{
		inherited1::init			();
		inherited2::init			();
		return						(base());
	}

	virtual CSE_Abstract *base		() override
	{
		return						(inherited1::base());
	}

	virtual const CSE_Abstract *base() const override
	{
		return						(inherited1::base());
	}

#ifndef XRGAME_EXPORTS
	virtual void		FillProps	(const char* pref, PropItemVec& items)
	{
   		inherited1::FillProps		(pref, items);
   		inherited2::FillProps		(pref, items);
	};	
#endif // #ifndef XRGAME_EXPORTS

	virtual CSE_Abstract			*cast_abstract			() override
	{
		return						(this);
	}

	virtual CSE_ALifeGroupAbstract	*cast_group_abstract	() override
	{
		return						(this);
	}

#ifdef XRGAME_EXPORTS
	virtual void					switch_online			() override
	{
		inherited2::switch_online	();
	}

	virtual void					switch_offline			() override
	{
		inherited2::switch_offline	();
	}

	virtual bool					synchronize_location	() override
	{
		return						(inherited2::synchronize_location());
	}

	virtual void					try_switch_online		() override
	{
		inherited2::try_switch_online	();
	}

	virtual void					try_switch_offline		() override
	{
		inherited2::try_switch_offline	();
	}

	virtual bool					redundant				() const override
	{
		return							(inherited2::redundant());
	}
#endif
};

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeDynamicObject,CSE_ALifeObject)
	ALife::_TIME_ID					m_tTimeID;
	u64								m_switch_counter;
	
									CSE_ALifeDynamicObject	(const char* caSection);
virtual ~CSE_ALifeDynamicObject	() override;
#ifdef XRGAME_EXPORTS
	virtual void					on_spawn				();
	virtual void					on_before_register		();
	virtual void					on_register				();
	virtual void					on_unregister			();
	virtual	bool					synchronize_location	();
	virtual	void					try_switch_online		();
	virtual	void					try_switch_offline		();
	virtual	void					switch_online			();
	virtual	void					switch_offline			();
	virtual	void					add_online				(const bool &update_registries);
	virtual	void					add_offline				(const xr_vector<ALife::_OBJECT_ID> &saved_children, const bool &update_registries);
	virtual	bool					redundant				() const;
			void					attach					(CSE_ALifeInventoryItem *tpALifeInventoryItem,	bool		bALifeRequest,	bool bAddChildren = true);
			void					detach					(CSE_ALifeInventoryItem *tpALifeInventoryItem,	ALife::OBJECT_IT	*I = 0,	bool bALifeRequest = true,	bool bRemoveChildren = true);
	virtual void					clear_client_data		();
	virtual void					on_failed_switch_online	();
#endif
virtual CSE_ALifeDynamicObject	*cast_alife_dynamic_object	() override {return this;}
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeDynamicObjectVisual,CSE_ALifeDynamicObject,CSE_Visual)
									CSE_ALifeDynamicObjectVisual(const char* caSection);
virtual ~CSE_ALifeDynamicObjectVisual() override;
virtual CSE_Visual* 	visual					() override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifePHSkeletonObject,CSE_ALifeDynamicObjectVisual,CSE_PHSkeleton)
									CSE_ALifePHSkeletonObject(const char* caSection);
virtual ~CSE_ALifePHSkeletonObject() override;
virtual bool					can_save				() const override;
virtual bool					used_ai_locations		() const override;
virtual void					load					(NET_Packet &tNetPacket) override;
virtual CSE_Abstract			*cast_abstract			() override {return this;}
public:
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeSpaceRestrictor,CSE_ALifeDynamicObject,CSE_Shape)
	u8								m_space_restrictor_type;

									CSE_ALifeSpaceRestrictor	(const char* caSection);
virtual ~CSE_ALifeSpaceRestrictor	() override;
virtual ISE_Shape*  	shape						() override;
virtual bool					can_switch_offline			() const override;
virtual bool					used_ai_locations			() const override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeDynamicWallmark,CSE_ALifeSpaceRestrictor)

	shared_str shader = "effects\\wallmark";
	shared_str texture = "";
	float h = 1.0f, w = 1.0f, r = 0.0f;

	CSE_ALifeDynamicWallmark(const char* caSection);
virtual ~CSE_ALifeDynamicWallmark	() override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeLevelChanger,CSE_ALifeSpaceRestrictor)
	GameGraph::_GRAPH_ID			m_tNextGraphID;
	u32								m_dwNextNodeID;
	Fvector							m_tNextPosition;
	Fvector							m_tAngles;
	shared_str						m_caLevelToChange;
	shared_str						m_caLevelPointToChange;
	bool							m_bSilentMode;
	LPSTR							destLeveName;

									CSE_ALifeLevelChanger		(const char* caSection);
virtual ~CSE_ALifeLevelChanger		() override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeSmartZone,CSE_ALifeSpaceRestrictor,CSE_ALifeSchedulable)
									CSE_ALifeSmartZone			(const char* caSection);
virtual ~CSE_ALifeSmartZone			() override;
virtual CSE_Abstract			*base						() override;
virtual const CSE_Abstract		*base						() const override;
virtual CSE_Abstract			*init						() override;
virtual CSE_Abstract			*cast_abstract				() override {return this;};
virtual CSE_ALifeSchedulable	*cast_schedulable			() override {return this;};
virtual void					update						() override;
	virtual float					detect_probability			();
	virtual void					smart_touch					(CSE_ALifeMonsterAbstract *monster);
virtual bool					used_ai_locations			() const override {return true;};
virtual CSE_ALifeSmartZone		*cast_smart_zone			() override {return this;};
#ifdef XRGAME_EXPORTS
virtual bool					bfActive					() override;
virtual CSE_ALifeItemWeapon		*tpfGetBestWeapon			(ALife::EHitType		&tHitType,			float		&fHitPower) override;
virtual CSE_ALifeDynamicObject	*tpfGetBestDetector			() override;
virtual ALife::EMeetActionType	tfGetActionType				(CSE_ALifeSchedulable	*tpALifeSchedulable,int			iGroupIndex, bool bMutualDetection) override;
	// additional functionality
	virtual bool					enabled						(CSE_ALifeMonsterAbstract *object) const {return false;};
	virtual float					suitable					(CSE_ALifeMonsterAbstract *object) const {return 0.f;};
	virtual void					register_npc				(CSE_ALifeMonsterAbstract *object) {};
	virtual void					unregister_npc				(CSE_ALifeMonsterAbstract *object) {};
	virtual	CALifeSmartTerrainTask	*task						(CSE_ALifeMonsterAbstract *object) {return 0;};
#endif
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeObjectPhysic,CSE_ALifeDynamicObjectVisual,CSE_PHSkeleton)
	u32 							type;
	f32 							mass;
    shared_str 						fixed_bones;
									CSE_ALifeObjectPhysic	(const char* caSection);
virtual ~CSE_ALifeObjectPhysic	() override;
virtual bool					used_ai_locations		() const override;
virtual bool					can_save				() const override;
virtual void					load					(NET_Packet &tNetPacket) override;
virtual CSE_Abstract			*cast_abstract			() override {return this;}
//	virtual	void					load					(IReader& r){inherited::load(r);}
//	using inherited::load(IReader&);
private:
					u32			m_freeze_time;
	static const	u32			m_freeze_delta_time;
#ifdef DEBUG	//only for testing interpolation
					u32			m_last_update_time;
	static const	u32			m_update_delta_time;
#endif
	static const	u32			random_limit;
					CRandom		m_relevent_random;

public:
	enum {
		inventory_item_state_enabled	= u8(1) << 0,
		inventory_item_angular_null		= u8(1) << 1,
		inventory_item_linear_null		= u8(1) << 2//,
		//animated						= u8(1) << 3
	};
	union mask_num_items {
		struct {
			u8	num_items : 5;
			u8	mask      : 3;
		};
		u8		common;
	};
	/////////// network ///////////////
	u8								m_u8NumItems;
	Flags8							m_State;
	bool prev_freezed = false;
	bool freezed = false;
	SPHNetState						State;

virtual bool					Net_Relevant			() override;

SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeObjectHangingLamp,CSE_ALifeDynamicObjectVisual,CSE_PHSkeleton)

    void  					OnChangeFlag	(PropValue* sender);
    enum{
        flPhysic					= (1<<0),
		flCastShadow				= (1<<1),
		flR1						= (1<<2),
		flR2						= (1<<3),
		flTypeSpot					= (1<<4),
        flPointAmbient				= (1<<5),
		flVolumetric				= (1<<6),
    };

    Flags16							flags;
// light color    
    u32								color;
    float							brightness;
    shared_str						color_animator;
// light texture    
	shared_str						light_texture;
// range
    float							range;
	float							m_virtual_size;
// bones&motions
	shared_str						light_ambient_bone;
	shared_str						light_main_bone;
    shared_str						fixed_bones;
// spot
	float							spot_cone_angle;
// ambient    
    float							m_ambient_radius;
    float							m_ambient_power;
	shared_str						m_ambient_texture;
//	volumetric
	float							m_volumetric_quality;
	float							m_volumetric_intensity;
	float							m_volumetric_distance;
// glow    
	shared_str						glow_texture;
	float							glow_radius;
// game
    float							m_health;

	bool IsInited = false;
	bool IsSpawnActive = true;
	
                                    CSE_ALifeObjectHangingLamp	(const char* caSection);
virtual ~CSE_ALifeObjectHangingLamp	() override;
virtual void					load						(NET_Packet &tNetPacket) override;
virtual bool					used_ai_locations			() const override;
virtual bool					match_configuration			() const override;
virtual bool			validate					() override;
#if !defined(XRGAME_EXPORTS)
	virtual void 			on_render					(CDUInterface* du, ISE_AbstractLEOwner* owner, bool bSelected, const Fmatrix& parent,int priority, bool strictB2F);
#endif // #ifndef XRGAME_EXPORTS
virtual CSE_Abstract			*cast_abstract				() override {return this;}
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeObjectProjector,CSE_ALifeDynamicObjectVisual)
									CSE_ALifeObjectProjector	(const char* caSection);
virtual ~CSE_ALifeObjectProjector	() override;
virtual bool					used_ai_locations	() const override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN3(CSE_ALifeHelicopter,CSE_ALifeDynamicObjectVisual,CSE_Motion,CSE_PHSkeleton)
	shared_str							engine_sound;
									CSE_ALifeHelicopter			(const char* caSection);
virtual ~CSE_ALifeHelicopter		() override;
virtual void					load						(NET_Packet &tNetPacket) override;
virtual bool					can_save					() const override;
virtual bool					used_ai_locations			() const override;
virtual CSE_Motion*		motion						() override;
virtual CSE_Abstract			*cast_abstract			() override {return this;}
virtual bool					Net_Relevant() override;

	// For new sync system
	Fvector PointPos;

virtual void SyncRead(NET_Packet& Packet) override;
virtual void SyncWrite(NET_Packet& Packet) override;

SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeCar,CSE_ALifeDynamicObjectVisual,CSE_PHSkeleton)
	struct SDoorState				
	{
		void read	(NET_Packet& P);
		void write   (NET_Packet& P);
		u8 open_state;
		float health;
		// Max health at save time. -1 means the state carries no maximum
		// (an old save or a network packet), so health is absolute.
		float MaxHealth = -1.f;
	};
	struct SWheelState				
	{
		void read	(NET_Packet& P);
		void write   (NET_Packet& P);
		float health;
		// Max health at save time. -1 means the state carries no maximum
		// (an old save or a network packet), so health is absolute.
		float MaxHealth = -1.f;
	};
	xr_vector<SDoorState>			door_states;
	xr_vector<SWheelState>			wheel_states;
	float							health;
	float							fuel;

	// The wire value is 0 for the driver and 1..MaxSeatIndex for passenger
	// seats. The server validates only this range: passenger bones are parsed
	// by the game client and an unavailable seat falls back to the driver.
	static constexpr u8				MaxSeatIndex = 6;

	u8 Engine;
	u8 Light;
	u8 Exploded;
	u8 ExplosionPending;
	float ExplosionTime;
	ALife::_OBJECT_ID Owner;
	u32 Transmission;
	u8 Seat;
	// 0 = no active turret, 1..N = turret index + 1. The game client maps it
	// to its own parsed turret list and never trusts the index blindly.
	u8 Turret;
	xr_vector<SPHNetState> StateVec;

									CSE_ALifeCar		(const char* caSection);
virtual ~CSE_ALifeCar		() override;
virtual bool					used_ai_locations	() const override;
virtual void					load				(NET_Packet &tNetPacket) override;
virtual bool					can_save			() const override;
virtual CSE_Abstract			*cast_abstract		() override {return this;}

#ifdef XRGAME_EXPORTS
virtual void					add_offline			(const xr_vector<ALife::_OBJECT_ID>& saved_children, const bool& update_registries) override;
virtual void					add_online			(const bool& update_registries) override;
#endif

	bool Net_Relevant() override;
virtual void SyncRead(NET_Packet& Packet) override;
virtual void SyncWrite(NET_Packet& Packet) override;

protected:
virtual void					data_load				(NET_Packet &tNetPacket) override;
virtual void					data_save				(NET_Packet &tNetPacket) override;
virtual void					data_serialize(ISaveObject& Object) override;
SERVER_ENTITY_DECLARE_END

ISaveObject& operator<<(ISaveObject& Object, CSE_ALifeCar::SDoorState& Value);
ISaveObject& operator<<(ISaveObject& Object, CSE_ALifeCar::SWheelState& Value);

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeObjectBreakable,CSE_ALifeDynamicObjectVisual)
    float							m_health;
									CSE_ALifeObjectBreakable	(const char* caSection);
virtual ~CSE_ALifeObjectBreakable	() override;
virtual bool					used_ai_locations	() const override;
virtual bool					can_switch_offline	() const override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN2(CSE_ALifeObjectClimable,CSE_Shape,CSE_ALifeDynamicObject)
CSE_ALifeObjectClimable	(const char* caSection);
shared_str						material;
virtual ~CSE_ALifeObjectClimable	() override;
virtual bool					used_ai_locations	() const override;
virtual bool					can_switch_offline	() const override;
virtual ISE_Shape*  	shape				() override;

#ifndef XRGAME_EXPORTS
virtual	void			set_additional_info	(void* info);
#endif

SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeMountedWeapon,CSE_ALifeDynamicObjectVisual)
									CSE_ALifeMountedWeapon	(const char* caSection);
virtual ~CSE_ALifeMountedWeapon	() override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeStationaryMgun,CSE_ALifeDynamicObjectVisual)
	bool							m_bWorking;
	Fvector							m_destEnemyDir;

									CSE_ALifeStationaryMgun	(const char* caSection);
virtual ~CSE_ALifeStationaryMgun	() override;
	
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeTeamBaseZone,CSE_ALifeSpaceRestrictor)
									CSE_ALifeTeamBaseZone	(const char* caSection);
virtual ~CSE_ALifeTeamBaseZone	() override;

	u8								m_team;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeTeamCaptureZone, CSE_ALifeSpaceRestrictor)
CSE_ALifeTeamCaptureZone(LPCSTR caSection);
virtual ~CSE_ALifeTeamCaptureZone() override;

u8								m_team;
shared_str						m_point_name;
SERVER_ENTITY_DECLARE_END


SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeInteractiveObject, CSE_ALifeDynamicObjectVisual)
bool				m_can_take;
bool				m_closed;
shared_str			m_tip_text;

CSE_ALifeInteractiveObject(const char* caSection);
virtual ~CSE_ALifeInteractiveObject() override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_Shell, CSE_ALifeObjectPhysic)
	ALife::_OBJECT_ID weapon_id;
	Fvector eject_dir;
	Fvector parent_vel;
	float eject_speed;
	float eject_dispersion_angle;

	CSE_Shell(const char* section);
virtual ~CSE_Shell() override;

virtual bool Spawn_Read(NET_Packet& tNetPacket) override;
virtual bool Spawn_ReadWithOptions(NET_Packet& tNetPacket, bool PromoteRuntimeVersion) override;
virtual void Spawn_Write(NET_Packet& tNetPacket, bool bLocal) override;
SERVER_ENTITY_DECLARE_END

SERVER_ENTITY_DECLARE_BEGIN(CSE_ALifeInventoryBox,CSE_ALifeDynamicObjectVisual)
	bool				m_can_take;
	bool				m_closed;
	shared_str			m_tip_text;

						CSE_ALifeInventoryBox	(const char* caSection);
virtual ~CSE_ALifeInventoryBox	() override;
#ifdef XRGAME_EXPORTS
virtual void		add_offline				(const xr_vector<ALife::_OBJECT_ID> &saved_children, const bool &update_registries) override;
virtual void		add_online				(const bool &update_registries) override;
#endif
SERVER_ENTITY_DECLARE_END

#pragma warning(pop)

#endif