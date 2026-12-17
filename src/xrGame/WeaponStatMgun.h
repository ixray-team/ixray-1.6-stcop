#pragma once

#include "holder_custom.h"
#include "ShootingObject.h"
#include "PhysicsShellHolder.h"
#include "HudSound.h"
#include "../Include/xrRender/animation_motion.h"
class CCartridge;
class CCameraBase;

#define DESIRED_DIR 1

class CWeaponStatMgun final : public CPhysicsShellHolder, 
	public CHolderCustom,
	public CShootingObject
{
private:
	using inheritedPH = CPhysicsShellHolder;
	using inheritedHolder = CHolderCustom;
	using inheritedShooting = CShootingObject;

private:
	CCameraBase*			camera;
	// 
	static void		_BCL	BoneCallbackX		(CBoneInstance *B);
	static void		_BCL	BoneCallbackY		(CBoneInstance *B);
	void					SetBoneCallbacks	();
	void					ResetBoneCallbacks	();

	class GunnerPose
	{
		MotionID Aim[3][11];
		MotionID Attack[3];
		int Cell = -1;
		int Burst = 0;
		float Recoil = 0.f;
		bool Firing = false;
		u16 Waist = BI_NONE;
		u16 Hands[2] = {BI_NONE, BI_NONE};
		float Lean = 0.f;
		float Grip = 0.f;
		static void _BCL Tilt(CBoneInstance* Bone);

	public:
		IRenderVisual* Model = nullptr;
		Fmatrix Transform;
		bool Visible = false;

		~GunnerPose() { Reset(); }
		void Load(CActor& Actor);
		void Reset();
		void Update(const Fmatrix& Mount, const Fvector& Pivot, float Yaw, float Pitch, bool Shooting);
	};

	GunnerPose Gunner;
	bool FreeLook();
	CCameraBase* UpdateOperatorCamera();

	HUD_SOUND_COLLECTION_LAYERED m_sounds_layered;

//casts
public:
	virtual CHolderCustom*	cast_holder_custom	() override		{return this;}
	virtual CGameObject*	cast_game_object	() override		{return this;}
	virtual CPhysicsShellHolder* cast_physics_shell_holder() { return this; }

//general
public:
							CWeaponStatMgun		();
	virtual					~CWeaponStatMgun	();

	virtual void			Load				(const char* section);

	virtual bool			net_Spawn			(CSE_Abstract* DC);
	virtual void			net_Destroy			();
	virtual void			net_Export			(NET_Packet& P);	// export to server
	virtual void			net_Import			(NET_Packet& P);	// import from server

	virtual void			UpdateCL			();

	virtual	void			Hit					(SHit* pHDS);

//shooting
private:
	u16						m_rotate_x_bone, m_rotate_y_bone, m_fire_bone, m_camera_bone;
	float					m_tgt_x_rot, m_tgt_y_rot, m_cur_x_rot, m_cur_y_rot, m_bind_x_rot, m_bind_y_rot;
	Fvector					m_bind_x, m_bind_y;
	Fvector					m_fire_dir,m_fire_pos;

	Fmatrix					m_i_bind_x_xform, m_i_bind_y_xform, m_fire_bone_xform;
	Fvector2				m_lim_x_rot, m_lim_y_rot; //in bone space
	CCartridge*				m_Ammo;
	float					m_barrel_speed;
	Fvector2				m_dAngle;
	Fvector					m_destEnemyDir;
	bool					m_allow_fire;
	float					camRelaxSpeed;
	float					camMaxAngle;


	bool 					m_firing_disabled;
	bool					m_overheat_enabled;
	float 					m_overheat_value;
	float 					m_overheat_time_quant;
	float 					m_overheat_decr_quant;
	float 					m_overheat_threshold;
	shared_str				m_overheat_particles;
	xr_shared_ptr<CParticlesObject>		p_overheat;

	float					m_vibration_time = 0.1f;
	float					m_vibration_factor_left = 1.0f;
	float					m_vibration_factor_right = 1.0f;
protected:
	void					UpdateBarrelDir		();
	virtual const Fvector&	get_CurrentFirePoint();
	virtual const Fmatrix&	get_ParticlesXFORM	();

	virtual	void			FireStart			();
	virtual	void			FireEnd				();
	virtual	void			UpdateFire			();
	virtual	void			OnShot				();
			void			AddShotEffector		();
			void			RemoveShotEffector	();
			void			SetDesiredDir		(float h, float p);
	virtual bool			IsHudModeNow		(){return false;};

//HolderCustom
public:
	virtual bool			Use					(const Fvector& pos,const Fvector& dir,const Fvector& foot_pos) {return !Owner();};
	virtual void			OnGamepadAxisMove	(int id, Fvector2 value);
	virtual void			OnGyroscopeMove		(Fvector3 value);
	virtual void			OnMouseMove			(int x, int y);
	virtual void			OnGamepadKeyPress	(int id){};
	virtual void			OnGamepadKeyRelease	(int id){};
	virtual void			OnKeyboardPress		(int dik);
	virtual void			OnKeyboardRelease	(int dik);
	virtual void			OnKeyboardHold		(int dik);
	virtual CInventory*		GetInventory		()						{return NULL;};
	virtual void			cam_Update			(float dt, float fov=90.0f);

	virtual void			renderable_Render	();

	virtual bool			attach_Actor		(CGameObject* actor);
	virtual void			detach_Actor		();
	virtual bool			allowWeapon			()	const				{return false;};
	virtual bool			HUDView				()	const				{return true;};
	virtual Fvector			ExitPosition		()						{return Fvector().set(0.0f,0.0f,0.0f);};

	virtual CCameraBase*	Camera				()						{return camera;};

	virtual void			Action				(u16 id, u32 flags);
	virtual void			SetParam			(int id, Fvector2 val);
};
