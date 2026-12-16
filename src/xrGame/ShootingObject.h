//////////////////////////////////////////////////////////////////////
// ShootingObject.h: интерфейс для семейства стреляющих объектов 
//					 (оружие и осколочные гранаты) 	
//					 обеспечивает набор хитов, звуков рикошетп
//////////////////////////////////////////////////////////////////////

#pragma once

#include "alife_space.h"
#include "../xrEngine/Render.h"
#include "anticheat_dumpable_object.h"
#include "../xrPhysics/DamageSource.h"
#include "WeaponsModifiers.h"

class CCartridge;
class CParticlesObject;
class IRender_Sector;

#define WEAPON_MATERIAL_NAME "objects\\bullet"

class CShootingObject : 
	public IAnticheatDumpable,
	public IDamageSource
{
protected:
	CShootingObject() = default;
	virtual ~CShootingObject() override;

	void	reload(const char* section) {};
	void	Load(const char* section);
	void LoadEffects(const char* Section);

private:
	float		m_air_resistance_factor = 1.0f;
//////////////////////////////////////////////////////////////////////////
// Fire Params
//////////////////////////////////////////////////////////////////////////
protected:
	const WeaponModifiers::WpnModifierType* OwnerWeaponModifiers = &WeaponModifiers::DefaultCoefficients;
	bool UseSinglePlayerHitPower = false;

	enum
	{
		eDefaultFire = 0,
		eSilencerFire = 1,
		eGlauncherFire = 2,
	} fire_mode = eDefaultFire;

	virtual void			LoadFireParams		(const char* section); 		//сила выстрела
	virtual bool			SendHitAllowed		(CObject* pUser);
	virtual void			FireBullet			(const Fvector& pos, 
        										const Fvector& dir, 
												float fire_disp,
												const CCartridge& cartridge,
												ALife::_OBJECT_ID parent_id,
												ALife::_OBJECT_ID weapon_id,
												bool send_hit);
	void					SetBulletSpeed(float new_speed) {m_fStartBulletSpeed = new_speed;}
	float					GetBulletSpeed()				{return m_fStartBulletSpeed;}

	virtual void			FireStart			();
	virtual void			FireEnd				();
public:
	IC bool					IsWorking			()	const	{return bWorking;}
	void SetWorking(bool status) { bWorking = status; }
	virtual bool			ParentMayHaveAimBullet()		{return false;}
	virtual bool			ParentIsActor()					{return false;}

	float getFireDistance(void) const { return fireDistance; }
	void setFireDistance(float value);
	float getFireDispersionBase(void) const { return fireDispersionBase; }
	void setFireDispersionBase(float value);
	float getStartBulletSpeed(void) const { return m_fStartBulletSpeed; }
	void setStartBulletSpeed(float value);
	float getRPM(void) const { return fOneShotTime; }
	void setRPM(float value);

	virtual float getHitImpulse() const { return fHitImpulse; }
	virtual void setHitImpulse(float value);
	virtual const Fvector4& getHitPower() const { return fvHitPower; }
	virtual void setHitPower(const Fvector4& vec);
	virtual const Fvector4& getHitPowerCritical() const { return fvHitPowerCritical; }
	virtual void setHitPowerCritical(const Fvector4& vec);
	void destroy_particles();

protected:
	// Weapon fires now
	bool					bWorking = false;

	float					fOneShotTime = 0.0f;
	float					fOneShotTimeSaved = 0.0f;
	Fvector4 fvHitPower = {0.0f, 0.0f, 0.0f, 0.0f};
	Fvector4 fvHitPowerCritical = {0.0f, 0.0f, 0.0f, 0.0f};
	float					fHitImpulse;

	//скорость вылета пули из ствола
	float					m_fStartBulletSpeed = 1000.0f;
	//максимальное расстояние стрельбы
	float					fireDistance;

	//рассеивание во время стрельбы
	float					fireDispersionBase;

	//счетчик времени, затрачиваемого на выстрел
	float					fShotTimeCounter = 0.0f;

	struct SilencerKoeffs // value *= koef;
	{
		float	hit_power;
		float	hit_impulse;
		float	bullet_speed;
		float	fire_dispersion;
		float	cam_dispersion;
		float	cam_disper_inc;
		float   attached_recoil;

		SilencerKoeffs() { Reset(); }
		IC void Reset()
		{
			hit_power       = 1.0f;
			hit_impulse     = 1.0f;
			bullet_speed    = 1.0f;
			fire_dispersion = 1.0f;
			cam_dispersion  = 1.0f;
			cam_disper_inc  = 1.0f;
			attached_recoil = 1.0f;
		}
	};// SilencerKoeffs
	SilencerKoeffs		m_silencer_koef;

public:
	SilencerKoeffs		cur_silencer_koef;

protected:
	Fcolor					light_base_color;
	float					light_base_range;
	Fcolor					light_build_color;
	float					light_build_range;
	ref_light				light_render = nullptr;
	float					light_var_color;
	float					light_var_range;
	float					light_lifetime;
	u32						light_frame;
	float					light_time;
	bool					m_bLightShotEnabled;
protected:
	void					Light_Start			();
	void					Light_Render		(const Fvector& P);

			void			LoadLights			(const char* section, const char* prefix);
			void			RenderLight			();
			void			UpdateEffects		();
			void			StopLight			();
	virtual bool			IsHudModeNow		() { return false; };
public:
	virtual const Fvector&	get_CurrentFirePoint(bool need_invalidate = false)	{ return zero_vel; };
	virtual const Fvector&	get_CurrentFirePoint2(bool need_invalidate = false) { return get_CurrentFirePoint(need_invalidate); };
	virtual const Fvector&	get_CurrentShellPoint(bool need_invalidate = false)	{ return get_CurrentFirePoint(need_invalidate); };
	virtual Fvector GetShellEjectionPoint(bool Invalidate = false)
	{
		return get_CurrentShellPoint(Invalidate);
	}
	virtual const Fmatrix&	get_ParticlesXFORM(bool need_invalidate = false)	{ return Fidentity; };

			void			StartFlameParticle();
			void			StartSmokeParticle(const Fvector& parent_vel);
			void			StartShellParticle(const Fvector& parent_vel);
			void			StartShellEjection(const Fvector& parent_vel, const shared_str& section);
			void			StartShellEjection(const Fvector& ParentVelocity, const shared_str& Section, const Fvector& Position, ALife::_OBJECT_ID FollowWeapon = ALife::INVALID_OBJECT_ID);
	Fvector					vLoadedShellPoint = zero_vel;
	float					m_fPredBulletTime = 0.0f;
	float					m_fTimeToAim = 0.0f;
	bool					m_bUseAimBullet = false;
protected:
	void StartShellEjection(const Fvector& ParentVelocity, const shared_str& Section, const Fvector& Position,
		ALife::_OBJECT_ID FollowWeapon, const Fvector& Direction, float Speed, float Dispersion);
	void SpawnShell(const Fvector& ParentVelocity, const shared_str& Section, const Fmatrix& Pose,
		ALife::_OBJECT_ID FollowWeapon, const Fvector& WorldDirection, float Speed, float Dispersion);
	float VfxSmokeScale = 1.0f;
	float VfxShootScale = 1.0f;

	shared_str m_sShellParticles;

	shared_str m_sSmokeParticles;
	shared_str m_sSmokeSilencerParticles;
	shared_str m_sSmokeGlauncherParticles;

	xr_hash_map<u8, shared_str> m_ShellMeshes;

	shared_str m_sShellBone;
	Fmatrix m_mShellBone;

	Fvector m_vShellDir;

	bool m_bSpawnShellOnLastShot;
	float m_fShellEjectionSpeed;
	float m_fShellEjectionDispersionAngle;
	float m_fShellTime;

	shared_str m_sFlameParticles;
	shared_str m_sFlameSilencerParticles;
	shared_str m_sFlameGlauncherParticles;

	xr_vector<xr_shared_ptr<CParticlesObject>> ShellParticles;
	xr_vector<xr_shared_ptr<CParticlesObject>> smoke_particles;
	xr_vector<xr_shared_ptr<CParticlesObject>> flame_particles;

	ALife::_OBJECT_ID initiator_id;

public:
	virtual void DumpActiveParams(shared_str const& section_name, CInifile& dst_ini) const override;

	void SetInitiator(ALife::_OBJECT_ID id) override { initiator_id = id; }
	ALife::_OBJECT_ID Initiator() override { return initiator_id; }
	IDamageSource* cast_IDamageSource() override { return this; }
};
