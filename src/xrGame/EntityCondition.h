#pragma once
#include "PlayerAddiction.h"
#include <luabind/functor.hpp>

class CWound;
class NET_Packet;
class CEntityAlive;
class CLevel;

#include "hit_immunity.h"
#include "Hit.h"
#include "Level.h"
enum EBoostParams{
	eBoostHpRestore = 0,
	eBoostPowerRestore,
	eBoostRadiationRestore,
	eBoostBleedingRestore,
	eBoostMaxWeight,
	eBoostRadiationProtection,
	eBoostTelepaticProtection,
	eBoostChemicalBurnProtection,
	eBoostBurnImmunity,
	eBoostShockImmunity,
	eBoostRadiationImmunity,
	eBoostTelepaticImmunity,
	eBoostChemicalBurnImmunity,
	eBoostExplImmunity,
	eBoostStrikeImmunity,
	eBoostFireWoundImmunity,
	eBoostWoundImmunity,
	eBoostMaxCount,
};

static const char* ef_boosters_section_names[] =
{
	"boost_health_restore",
	"boost_power_restore",
	"boost_radiation_restore",
	"boost_bleeding_restore",
	"boost_max_weight",
	"boost_radiation_protection",
	"boost_telepat_protection",
	"boost_chemburn_protection",
	"boost_burn_immunity",
	"boost_shock_immunity",
	"boost_radiation_immunity",
	"boost_telepat_immunity",
	"boost_chemburn_immunity",
	"boost_explosion_immunity",
	"boost_strike_immunity",
	"boost_fire_wound_immunity",
	"boost_wound_immunity"
};

struct SBooster
{
	float fBoostTime = 0.0f;
	float fBoostMaxTime = 0.0f;
	float fBoostValue = 0.0f;
	EBoostParams m_type = eBoostMaxCount;
	SBooster() = default;
	~SBooster() = default;
	void Load(const shared_str& sect, EBoostParams type);
};

struct SMedicineInfluenceValues{
	float fHealth;
	float fPower;
	float fSatiety;
	float fThirst;
	float fSleepiness;
	float fRadiation;
	float fWoundsHeal;
	float fMaxPowerUp;
	float fAlcohol;
	float fIntoxication;
	float fTimeTotal;
	float fTimeCurrent;

	SMedicineInfluenceValues():fTimeCurrent(-1.0f){}
	bool InProcess (){return fTimeCurrent>0.0f;}
	void Load(const shared_str& sect);
};

class CEntityConditionSimple
{
	float					m_fHealth;
	float					m_fHealthMax;
public:
							CEntityConditionSimple	();
	virtual					~CEntityConditionSimple	();

	IC		 float				GetHealth				() const				{return m_fHealth;}
	IC		 void				SetHealth				( const float value ) 	{ m_fHealth = value; clamp(m_fHealth, 0.0f, m_fHealthMax);
	}
	IC		 float 				GetMaxHealth			() const				{return m_fHealthMax;}
	IC const float&				health					() const				{return	m_fHealth;}
	IC		 float&				max_health				()						{return	m_fHealthMax;}
};

class CEntityCondition: public CEntityConditionSimple, public CHitImmunity
{
private:
	struct ScriptHealthChange
	{
		u32 Token;
		float Delta;
		luabind::functor<void> Confirm;
	};

	xr_vector<ScriptHealthChange> ScriptHealthChanges;
	bool					m_use_limping_state;
	CEntityAlive			*m_object;

	static HitImmunity::HitTypeSVec m_GlobalWoundsFactorsForHitTypes;
	static HitImmunity::HitTypeSVec m_GlobalBleedingsFactorsForHitTypes;

	HitImmunity::HitTypeSVec m_WoundsFactorsForHitTypes = {};
	HitImmunity::HitTypeSVec m_BleedingsFactorsForHitTypes = {};

public:
							CEntityCondition		(CEntityAlive *object);
	virtual					~CEntityCondition		();

	virtual void			LoadCondition			(const char* section);
	virtual void			LoadTwoHitsDeathParams	(const char* section);
	virtual void			remove_links			(const CObject *object);

	virtual void			save					(NET_Packet &output_packet);
	virtual void			load					(IReader &input_packet);

	IC float				GetPower				() const			{return m_fPower;}	
	IC void					SetPower				(float val)			{ m_fPower = val; clamp(m_fPower, 0.f, m_fPowerMax); }
	IC float				GetRadiation			() const			{return m_fRadiation;}
	IC float				GetPsyHealth			() const			{return m_fPsyHealth;}

	IC float 				GetEntityMorale			() const			{return m_fEntityMorale;}

	IC float 				GetHealthLost			() const			{return m_fHealthLost;}

	virtual bool 			IsLimping				() const;

	void 					ChangeHealth			(const float value);
	bool QueueScriptHealthChange(u32 Token, float Delta, const luabind::functor<void>& Confirm);
	void 					ChangePower				(const float value);
	void 					ChangeRadiation			(const float value);
	void 					ChangePsyHealth			(const float value);

	IC void					MaxPower				()					{m_fPower = m_fPowerMax;};
	IC void					SetMaxPower				(const float val)	{m_fPowerMax = val; clamp(m_fPowerMax,0.1f,1.0f);};
	IC float				GetMaxPower				() const			{return m_fPowerMax;};

	void 					ChangeBleeding			(const float percent);
	void 					ChangeWoundsByType		(const float percent, ALife::EHitType type);

	void 					ChangeCircumspection	(const float value);
	void 					ChangeEntityMorale		(const float value);

	virtual CWound*			ConditionHit			(SHit* pHDS);
	//обновления состояния с течением времени
	virtual void			UpdateCondition			();
	void					UpdateWounds			();
	void					UpdateConditionTime		();
	IC void					SetConditionDeltaTime	(float DeltaTime) { m_fDeltaTime = DeltaTime; };

	
	//скорость потери крови из всех открытых ран 
	float					BleedingSpeed			(int hit_type_mask = -1);
	float BurningSpeed();

	CObject*				GetWhoHitLastTime		() {return m_pWho;}
	u16						GetWhoHitLastTimeID		() {return m_iWhoID;}

	CWound*					AddWound				(float hit_power, ALife::EHitType hit_type, u16 element);

	float					CorrectBleedingForHitType(ALife::EHitType hit_type, float bleeding);
	float					GetWoundComponentByHitType(CWound* wound, ALife::EHitType hit_type);
	void					SetWoundComponentByHitType(CWound* wound, float value, ALife::EHitType hit_type);
	float					CalcModifiedWoundTotalSize(CWound* wound, int hit_type_mask = -1);
	bool					ChangeBleedingForWound(CWound* wound, float percent, float min_wound_size, int hit_type_mask = -1);
	void					ChangeBleedingCustom(float percent, int hit_type_mask = -1);

	IC void 				SetCanBeHarmedState		(bool CanBeHarmed) 			{m_bCanBeHarmed = CanBeHarmed;}
	IC bool					CanBeHarmed				() const					{return OnServer() && m_bCanBeHarmed;};
	virtual bool			ApplyInfluence			(const SMedicineInfluenceValues& V, const shared_str& sect, bool use_sound = true);
	virtual bool			ApplyBooster			(const SBooster& B, const shared_str& sect, bool use_sound = true);
	void					ClearWounds();

	IC float				GetBoostRadiationImmunity() const {return m_fBoostRadiationImmunity;};

	typedef					xr_map<EBoostParams, SBooster> BOOSTER_MAP;
public:
	PLAYER_ADDICTION_BASE(Satiety);
	PLAYER_ADDICTION_BASE(Alcohol);
	PLAYER_ADDICTION_BASE(Thirst);
	PLAYER_ADDICTION_BASE(Sleepiness);
	PLAYER_ADDICTION_BASE(Intoxication);
	using WOUND_VECTOR = xr_vector<CWound*>;
	using WOUND_VECTOR_IT = WOUND_VECTOR::iterator;

	//изменение силы хита в зависимости от надетого костюма
	//(только для InventoryOwner)
	float					HitOutfitEffect(float hit_power, ALife::EHitType hit_type, u16 element, float ap, bool& add_wound, bool ApplyCondition = true);

protected:
	virtual bool CanCatchFire() const { return false; }
	virtual float GetBleedingDamageFactor() const { return 1.f; }
	void					UpdateHealth			();
	void					UpdatePower				();
	virtual void			UpdateRadiation			();
	void					UpdatePsyHealth			();

	void					UpdateEntityMorale		();

	//изменение потери сил в зависимости от надетого костюма
	float					HitPowerEffect			(float power_loss);
	
	//для подсчета состояния открытых ран,
	//запоминается кость куда был нанесен хит
	//и скорость потери крови из раны
	using WOUND_VECTOR = xr_vector<CWound*>;
	using WOUND_VECTOR_IT = WOUND_VECTOR::iterator;

	WOUND_VECTOR			m_WoundVector;
	//очистка массива ран
	

	//все величины от 0 до 1			
	float m_fPower;					//сила
	float m_fRadiation;				//доза радиактивного облучения
	float m_fPsyHealth;				//здоровье
	float m_fEntityMorale;			//мораль

	//максимальные величины
	//	float m_fSatietyMax;
	float m_fPowerMax;
	float m_fRadiationMax;
	float m_fPsyHealthMax;

	float m_fEntityMoraleMax;

	//величины изменения параметров на каждом обновлении
	float m_fDeltaHealth;
	float m_fDeltaPower;
	float m_fDeltaRadiation;
	float m_fDeltaPsyHealth;

	float m_fDeltaCircumspection;
	float m_fDeltaEntityMorale;

	struct SConditionChangeV
	{
		float			m_fV_Radiation;
		float			m_fV_PsyHealth;
		float			m_fV_Circumspection;
		float			m_fV_EntityMorale;
		float			m_fV_RadiationHealth;
		float			m_fV_Bleeding;
		float			m_fV_WoundIncarnation;
		float			m_fV_HealthRestore;
		void			load(const char* sect, const char* prefix);
	};
	
	SConditionChangeV m_change_v;

	float				m_fMinWoundSize;
	bool				m_bIsBleeding;		//есть кровотечение

public:
	//части хита, затрачиваемые на уменьшение здоровья и силы
	float				m_fHealthHitPart;
	float				m_fPowerHitPart;

	float				m_fBoostBurnImmunity;
	float				m_fBoostShockImmunity;
	float				m_fBoostRadiationImmunity;
	float 				m_fBoostTelepaticImmunity;
	float 				m_fBoostChemicalBurnImmunity;
	float 				m_fBoostExplImmunity;
	float 				m_fBoostStrikeImmunity;
	float 				m_fBoostFireWoundImmunity;
	float 				m_fBoostWoundImmunity;
	float 				m_fBoostRadiationProtection;
	float 				m_fBoostTelepaticProtection;
	float 				m_fBoostChemicalBurnProtection;

	float				m_fBoostHpRestore = 0.0f;
	float				m_fBoostPowerRestore = 0.0f;
	float				m_fBoostRadiationRestore = 0.0f;
	float				m_fBoostBleedingRestore = 0.0f;
	float				m_fBoostWeightAdd = 0.0f;

protected:
	//потеря здоровья от последнего хита
	float				m_fHealthLost;

	float				m_fKillHitTreshold;
	float				m_fLastChanceHealth;
	float				m_fInvulnerableTime;
	float				m_fInvulnerableTimeDelta;
	//для отслеживания времени 
	u64					m_iLastTimeCalled;
	float				m_fDeltaTime;
	//кто нанес последний хит
	CObject*			m_pWho;
	u16					m_iWhoID;

	//для передачи параметров из DamageManager
	float				m_fWoundBoneScale;

	float				m_limping_threshold;

	bool				m_bTimeValid;
	bool				m_bCanBeHarmed;
	BOOSTER_MAP			m_booster_influences;

public:
	float				m_fHitBoneScale;

	virtual void					reinit				();
	
	IC const	float				fdelta_time			() const 	{return		(m_fDeltaTime);			}
	IC const	WOUND_VECTOR&		wounds				() const	{return		(m_WoundVector);		}
	IC float&						radiation			()			{return		(m_fRadiation);			}
	IC float&						hit_bone_scale		()			{return		(m_fHitBoneScale);		}
	IC float&						wound_bone_scale	()			{return		(m_fWoundBoneScale);	}
	IC SConditionChangeV&			change_v			()			{return		(m_change_v);			}

};
