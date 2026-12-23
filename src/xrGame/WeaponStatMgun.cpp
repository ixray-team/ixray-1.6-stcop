#include "StdAfx.h"
#include "WeaponStatMgun.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrPhysics/PhysicsShell.h"
#include "WeaponAmmo.h"
#include "object_broker.h"
#include "../xrSound/ai_sounds.h"
#include "Actor.h"
#include "ActorEffector.h"
#include "CameraFirstEye.h"
#include "game_object_space.h"
#include "Level.h"
#include "ParticlesObject.h"
#include "../Include/xrRender/KinematicsAnimated.h"

void 	CWeaponStatMgun::BoneCallbackX		(CBoneInstance *B)
{
	CWeaponStatMgun	*P = static_cast<CWeaponStatMgun*>(B->callback_param());
	Fmatrix rX;		rX.rotateX		(P->m_cur_x_rot);
	B->mTransform.mulB_43(rX);
}

void 	CWeaponStatMgun::BoneCallbackY		(CBoneInstance *B)
{
	CWeaponStatMgun	*P = static_cast<CWeaponStatMgun*>(B->callback_param());
	Fmatrix rY;		rY.rotateY		(P->m_cur_y_rot);
	B->mTransform.mulB_43(rY);
}

CWeaponStatMgun::CWeaponStatMgun()
{
	m_firing_disabled = false;
	m_Ammo		= new CCartridge();
	camera		= new CCameraFirstEye	(this, CCameraBase::flRelativeLink|CCameraBase::flPositionRigid|CCameraBase::flDirectionRigid); 
	camera->Load("mounted_weapon_cam");

	p_overheat = nullptr;
}

CWeaponStatMgun::~CWeaponStatMgun()
{
	delete_data(m_Ammo);
	xr_delete(camera);
}

void CWeaponStatMgun::SetBoneCallbacks()
{
	m_pPhysicsShell->EnabledCallbacks(false);

	IKinematics* pK = PKinematics(Visual());

	CBoneInstance& biX = pK->LL_GetBoneInstance(m_rotate_x_bone);
	biX.set_callback(bctCustom, BoneCallbackX, this);
	CBoneInstance& biY = pK->LL_GetBoneInstance(m_rotate_y_bone);
	biY.set_callback(bctCustom, BoneCallbackY, this);
}

void CWeaponStatMgun::ResetBoneCallbacks()
{
	IKinematics* pK = PKinematics(Visual());

	CBoneInstance& biX = pK->LL_GetBoneInstance(m_rotate_x_bone);
	biX.reset_callback();
	CBoneInstance& biY = pK->LL_GetBoneInstance(m_rotate_y_bone);
	biY.reset_callback();

	m_pPhysicsShell->EnabledCallbacks(true);
}

void CWeaponStatMgun::Load(const char* section)
{
	inheritedPH::Load(section);
	inheritedShooting::Load(section);

	m_sounds_layered.LoadSound(section, "snd_shoot", "sndShot", false, SOUND_TYPE_WEAPON_SHOOTING, st_Shooting);
	m_Ammo->Load(pSettings->r_string(section, "ammo_class"), 0);
	camMaxAngle = pSettings->r_float(section, "cam_max_angle");
	camMaxAngle = std::abs(deg2rad(camMaxAngle));
	camRelaxSpeed = pSettings->r_float(section, "cam_relax_speed");
	camRelaxSpeed = std::abs(deg2rad(camRelaxSpeed));

	m_overheat_enabled = !!READ_IF_EXISTS(pSettings, r_bool, section, "overheat_enabled", false);
	m_overheat_time_quant = READ_IF_EXISTS(pSettings, r_float, section, "overheat_time_quant", 0.025f);
	m_overheat_decr_quant = READ_IF_EXISTS(pSettings, r_float, section, "overheat_decr_quant", 0.002f);
	m_overheat_threshold = READ_IF_EXISTS(pSettings, r_float, section, "overheat_threshold", 110.f);
	m_overheat_particles = READ_IF_EXISTS(pSettings, r_string, section, "overheat_particles", "damage_fx\\burn_creatures00");

	m_bEnterLocked = !!READ_IF_EXISTS(pSettings, r_bool, section, "lock_enter", false);
	m_bExitLocked = !!READ_IF_EXISTS(pSettings, r_bool, section, "lock_exit", false);

	m_vibration_time = READ_IF_EXISTS(pSettings, r_float, section, "vibration_time", 0.1f);
	m_vibration_factor_left = READ_IF_EXISTS(pSettings, r_float, section, "vibration_factor_left", 1.0f);
	m_vibration_factor_right = READ_IF_EXISTS(pSettings, r_float, section, "vibration_factor_right", 1.0f);

	VERIFY(!fis_zero(camMaxAngle));
	VERIFY(!fis_zero(camRelaxSpeed));
}

bool CWeaponStatMgun::net_Spawn(CSE_Abstract* DC)
{
	if (!inheritedPH::net_Spawn(DC))
	{
		return false;
	}

	IKinematics* K = PKinematics(Visual());
	CInifile* pUserData = K->LL_UserData();

	R_ASSERT2(pUserData, "Empty WeaponStatMgun user data!");

	m_rotate_x_bone = K->LL_BoneID(pUserData->r_string("mounted_weapon_definition", "rotate_x_bone"));
	m_rotate_y_bone = K->LL_BoneID(pUserData->r_string("mounted_weapon_definition", "rotate_y_bone"));
	m_fire_bone = K->LL_BoneID(pUserData->r_string("mounted_weapon_definition", "fire_bone"));
	m_camera_bone = K->LL_BoneID(pUserData->r_string("mounted_weapon_definition", "camera_bone"));

	U16Vec fixed_bones;
	fixed_bones.push_back(K->LL_GetBoneRoot());
	PPhysicsShell() = P_build_Shell(this, false, fixed_bones);

	CBoneData& bdX = K->LL_GetData(m_rotate_x_bone); VERIFY(bdX.IK_data.type == jtJoint);
	m_lim_x_rot.set(bdX.IK_data.limits[0].limit.x, bdX.IK_data.limits[0].limit.y);
	CBoneData& bdY = K->LL_GetData(m_rotate_y_bone); VERIFY(bdY.IK_data.type == jtJoint);
	m_lim_y_rot.set(bdY.IK_data.limits[1].limit.x, bdY.IK_data.limits[1].limit.y);


	xr_vector<Fmatrix> matrices;
	K->LL_GetBindTransform(matrices);
	m_i_bind_x_xform.invert(matrices[m_rotate_x_bone]);
	m_i_bind_y_xform.invert(matrices[m_rotate_y_bone]);
	m_bind_x_rot = matrices[m_rotate_x_bone].k.getP();
	m_bind_y_rot = matrices[m_rotate_y_bone].k.getH();
	m_bind_x.set(matrices[m_rotate_x_bone].c);
	m_bind_y.set(matrices[m_rotate_y_bone].c);

	m_cur_x_rot = m_bind_x_rot;
	m_cur_y_rot = m_bind_y_rot;
	m_destEnemyDir.setHP(m_bind_y_rot, m_bind_x_rot);
	XFORM().transform_dir(m_destEnemyDir);

	processing_activate();
	setVisible(true);
	setEnabled(true);
	return true;
}

void CWeaponStatMgun::net_Destroy()
{
	Gunner.Reset();
	if (p_overheat)
	{
		if (p_overheat->IsPlaying())
			p_overheat->Stop(false);
		Particles::Details::Destroy(p_overheat);
	}
	inheritedPH::net_Destroy	();
	processing_deactivate		();
	CShootingObject::DestroyEffects();
}

void CWeaponStatMgun::net_Export(NET_Packet& P)	// export to server
{
	inheritedPH::net_Export			(P);
	P.w_u8							(IsWorking() ? 1 : 0);
	save_data						(m_destEnemyDir, P);
}

void CWeaponStatMgun::net_Import(NET_Packet& P)	// import from server
{
	inheritedPH::net_Import			(P);
	u8 state = P.r_u8();
	load_data						(m_destEnemyDir, P);

	if(true==IsWorking()&&!state)			FireEnd		();
	if(false==IsWorking()&&state)			FireStart	();

}

void CWeaponStatMgun::UpdateCL()
{
	inheritedPH::UpdateCL			();
	UpdateBarrelDir					();
	UpdateFire						();

	if(OwnerActor() && OwnerActor()->IsMyCamera()) 
	{
		cam_Update(Device.fTimeDelta, g_fov);
		OwnerActor()->Cameras().UpdateFromCamera(UpdateOperatorCamera());
		OwnerActor()->Cameras().ApplyDevice(Device.fViewportNear);
	}

}

//void CWeaponStatMgun::Hit(	float P, Fvector &dir,	CObject* who, 
//							s16 element,Fvector p_in_object_space, 
//							float impulse, ALife::EHitType hit_type)
void	CWeaponStatMgun::Hit(SHit* pHDS)
{
	if(nullptr==Owner())
//		inheritedPH::Hit(P,dir,who,element,p_in_object_space,impulse,hit_type);
		inheritedPH::Hit(pHDS);
}

void CWeaponStatMgun::UpdateBarrelDir()
{
	IKinematics* K		= Visual()->dcast_PKinematics();
	m_fire_bone_xform	= K->LL_GetTransform(m_fire_bone);

	m_fire_bone_xform.mulA_43		(XFORM());
	m_fire_pos.set					(0,0,0); 
	m_fire_bone_xform.transform_tiny(m_fire_pos);
	m_fire_dir.set					(0,0,1);
	m_fire_bone_xform.transform_dir	(m_fire_dir);

	m_allow_fire		= true;
	Fmatrix				XFi;
	XFi.invert			(XFORM());
	Fvector				dep;
	XFi.transform_dir	(dep,m_destEnemyDir);
	{// x angle
		m_i_bind_x_xform.transform_dir(dep); dep.normalize();
		m_tgt_x_rot		= angle_normalize_signed(m_bind_x_rot-dep.getP());
		float sv_x		= m_tgt_x_rot;
		
		clamp			(m_tgt_x_rot,-m_lim_x_rot.y,-m_lim_x_rot.x);
		if (!fsimilar(sv_x,m_tgt_x_rot,EPS_L)) m_allow_fire=false;
	}
	{// y angle
		m_i_bind_y_xform.transform_dir(dep); dep.normalize();
		m_tgt_y_rot		= angle_normalize_signed(m_bind_y_rot-dep.getH());
		float sv_y		= m_tgt_y_rot;
		clamp			(m_tgt_y_rot,-m_lim_y_rot.y,-m_lim_y_rot.x);
		if (!fsimilar(sv_y,m_tgt_y_rot,EPS_L)) m_allow_fire=false;
	}

	m_cur_x_rot		= angle_inertion_var(m_cur_x_rot,m_tgt_x_rot,0.5f,3.5f,PI_DIV_6,Device.fTimeDelta);
	m_cur_y_rot		= angle_inertion_var(m_cur_y_rot,m_tgt_y_rot,0.5f,3.5f,PI_DIV_6,Device.fTimeDelta);
}

void CWeaponStatMgun::cam_Update			(float dt, float fov)
{
	camera->f_fov					= 40.f;

	Fvector							P,Da;
	Da.set							(0,0,0);

	IKinematics* K					= Visual()->dcast_PKinematics();
	K->CalculateBones_Invalidate	();
	K->CalculateBones				(true);
	const Fmatrix& C				= K->LL_GetTransform(m_camera_bone);
	XFORM().transform_tiny			(P,C.c);

	Fvector d = C.k;
	XFORM().transform_dir			(d);
	Fvector2 des_cam_dir;

	d.getHP(des_cam_dir.x, des_cam_dir.y);
	des_cam_dir.mul(-1.0f);


	Camera()->yaw		= angle_inertion_var(Camera()->yaw,		des_cam_dir.x,	0.5f,	7.5f,	PI_DIV_6,	Device.fTimeDelta);
	Camera()->pitch		= angle_inertion_var(Camera()->pitch,	des_cam_dir.y,	0.5f,	7.5f,	PI_DIV_6,	Device.fTimeDelta);




	if(OwnerActor()){
		// rotate head
		OwnerActor()->Orientation().yaw			= -Camera()->yaw;
		OwnerActor()->Orientation().pitch		= -Camera()->pitch;
	}
	

	Camera()->Update							(P,Da);

}

void CWeaponStatMgun::renderable_Render	()
{
	inheritedPH::renderable_Render	();
	if (Gunner.Visible)
	{
		::Render->set_Transform(&Gunner.Transform);
		::Render->add_Visual(Gunner.Model);
		::Render->set_Transform(&XFORM());
	}

	RenderLight();
}

void CWeaponStatMgun::SetDesiredDir		(float h, float p)
{
	m_destEnemyDir.setHP				(h,p);
}

void CWeaponStatMgun::Action				(u16 id, u32 flags)
{
	inheritedHolder::Action(id,flags);
	switch (id){
		case kWPN_FIRE:{
			if(flags==CMD_START)	FireStart	();
			else					FireEnd		();
		}break;
	}
}

void CWeaponStatMgun::SetParam			(int id, Fvector2 val)
{
	inheritedHolder::SetParam(id, val);
	switch (id){
		case DESIRED_DIR:
			SetDesiredDir(val.x,val.y);
			break;
	}
}

bool CWeaponStatMgun::attach_Actor		(CGameObject* actor)
{
	if (Owner())
		return false;

	actor->setVisible(0);

	inheritedHolder::attach_Actor	(actor);
	if (IsGameTypeSingle() && OwnerActor() && PKinematics(Visual())->LL_BoneID("bone_actor") != BI_NONE)
	{
		Gunner.Load(*OwnerActor());
	}
	SetBoneCallbacks				();
	FireEnd							();
	return true;
}

void CWeaponStatMgun::detach_Actor		()
{
	Gunner.Reset();
	Owner()->setVisible(1);
	inheritedHolder::detach_Actor	();
	ResetBoneCallbacks				();
	FireEnd							();
}

// The operator is a separate pose of the current outfit. Keep the actor's
// collision, attached items and normal animation tracks untouched.
void CWeaponStatMgun::GunnerPose::Load(CActor& Actor)
{
	auto* Source = Actor.Visual() ? Actor.Visual()->dcast_PKinematicsAnimated() : nullptr;
	if (!Source || !Source->ID_Cycle_Safe("statmgun_default_center_aim"))
	{
		return;
	}

	Model = ::Render->model_Create(Actor.cNameVisual().c_str());
	auto* Skeleton = Model ? Model->dcast_PKinematicsAnimated() : nullptr;
	if (!Skeleton)
	{
		Reset();
		return;
	}

	static constexpr const char* Rows[] = {"default", "down", "up"};
	for (int Row = 0; Row < 3; ++Row)
	{
		for (int Column = -5; Column <= 5; ++Column)
		{
			string64 Name;
			if (Column == 0)
			{
				xr_sprintf(Name, "statmgun_%s_center_aim", Rows[Row]);
			}
			else
			{
				xr_sprintf(Name, "statmgun_%s_%c_%d_aim", Rows[Row], Column < 0 ? 'l' : 'r', std::abs(Column) * 9);
			}
			auto& Clip = Aim[Row][Column + 5];
			Clip = Skeleton->ID_Cycle_Safe(Name);
			if (!Clip)
			{
				Reset();
				return;
			}
		}
		string64 Name;
		xr_sprintf(Name, "statmgun_attack_%d", Row);
		Attack[Row] = Skeleton->ID_Cycle_Safe(Name);
	}
	auto* Bones = Skeleton->dcast_PKinematics();
	Bones->LL_SetBonesVisible(Source->dcast_PKinematics()->LL_GetBonesVisible());
	Waist = Bones->LL_BoneID("bip01_spine1");
	Hands[0] = Bones->LL_BoneID("bip01_l_hand");
	Hands[1] = Bones->LL_BoneID("bip01_r_hand");
	if (Waist != BI_NONE && Hands[0] != BI_NONE && Hands[1] != BI_NONE)
	{
		Bones->LL_GetBoneInstance(Waist).set_callback(bctCustom, Tilt, &Lean);
		for (const u16 Hand : Hands)
		{
			Bones->LL_GetBoneInstance(Hand).set_callback(bctCustom, Tilt, &Grip);
		}
	}
	else
	{
		Waist = BI_NONE;
	}
}

void CWeaponStatMgun::GunnerPose::Tilt(CBoneInstance* Bone)
{
	const float Angle = *static_cast<const float*>(Bone->callback_param());
	if (!fis_zero(Angle))
	{
		Fmatrix Rotation;
		Rotation.rotateX(Angle);
		const Fvector Position = Bone->mTransform.c;
		Bone->mTransform.mulA_43(Rotation);
		Bone->mTransform.c = Position;
	}
}

void CWeaponStatMgun::GunnerPose::Reset()
{
	if (Model)
	{
		if (Waist != BI_NONE)
		{
			auto* Bones = Model->dcast_PKinematics();
			Bones->LL_GetBoneInstance(Waist).reset_callback();
			for (const u16 Hand : Hands)
			{
				Bones->LL_GetBoneInstance(Hand).reset_callback();
			}
			Waist = BI_NONE;
		}
		::Render->model_Delete(Model);
	}
	Cell = -1;
	Visible = false;
	Recoil = 0.f;
	Firing = false;
}

void CWeaponStatMgun::GunnerPose::Update(const Fmatrix& Mount, const Fvector& Pivot, float Yaw, float Pitch, bool Shooting)
{
	// The authored pitch rows refer to the height of the stock, opposite
	// the muzzle. The eleven columns span 45 degrees either side of center.
	float Column = 5.f + rad2deg(angle_normalize_signed(Yaw)) / 9.f;
	clamp(Column, 0.f, 10.f);
	const int Left = std::min(iFloor(Column), 9);
	const int Row = Pitch < 0.f ? 1 : 2;
	const float Horizontal = Column - Left;
	const float Limit = deg2rad(Row == 1 ? -20.f : 15.f);
	const float Vertical = std::min(1.f, Pitch / Limit);
	// Outside the authored range the stock rises as the muzzle drops.
	// Lean at the waist and counter-rotate the wrists to follow the barrel.
	Lean = Vertical < 1.f ? 0.f : Limit - Pitch;
	Grip = -2.f * Lean;
	const float Weights[] = {(1.f - Horizontal) * (1.f - Vertical), Horizontal * (1.f - Vertical),
		(1.f - Horizontal) * Vertical, Horizontal * Vertical};
	auto* Skeleton = Model->dcast_PKinematicsAnimated();
	if (Cell != Row * 10 + Left)
	{
		Cell = Row * 10 + Left;
		const MotionID Clips[] = {Aim[0][Left], Aim[0][Left + 1], Aim[Row][Left], Aim[Row][Left + 1]};
		for (int Index = 0; Index < 4; ++Index)
		{
			Skeleton->LL_PlayCycle(BI_NONE, Clips[Index], Index != 0, 0.f, 0.f, 0.f, false, nullptr, nullptr);
		}
	}

	for (u16 Part = 0; Part < MAX_PARTS; ++Part)
	{
		int Index = 0;
		for (u32 I = 0; I < Skeleton->LL_PartBlendsCount(Part); ++I)
		{
			auto* Blend = Skeleton->LL_PartBlend(Part, I);
			if (Blend && Blend->channel == 0 && Index < 4)
			{
				Blend->set_accrue_state();
				Blend->blendAmount = Weights[Index++];
			}
		}
	}

	// Channel 2 adds the difference from frame zero to the current stance.
	constexpr u16 Channel = 2;
	if (Shooting && !Firing && Attack[Burst])
	{
		for (u16 Part = 0; Part < MAX_PARTS; ++Part)
		{
			Skeleton->LL_CloseCycle(Part, 1 << Channel);
		}
		Skeleton->LL_PlayCycle(BI_NONE, Attack[Burst], false, 0.f, 0.f, 1.f, false, nullptr, nullptr, Channel);
		Burst = (Burst + 1) % 3;
	}
	Firing = Shooting;
	Recoil = Shooting ? 1.f : std::max(0.f, Recoil - Device.fTimeDelta * 9.f);
	Skeleton->LL_SetChannelFactor(Channel, Recoil);
	Skeleton->UpdateTracks();
	auto* Bones = Skeleton->dcast_PKinematics();
	Bones->CalculateBones_Invalidate();
	Bones->CalculateBones(true);

	// Pivot in the operator clips is 85 cm ahead and 109.3 cm above the origin.
	Fmatrix Local;
	Local.rotateY(Yaw);
	float Offset = -0.85f;
	if (Waist != BI_NONE && !fis_zero(Lean))
	{
		// Match the reach of the two hands without lifting the feet.
		const float Center = (Bones->LL_GetTransform(Hands[0]).c.z + Bones->LL_GetTransform(Hands[1]).c.z) * 0.5f;
		const float Reach = -0.4685f * std::cos(Pitch) - 0.0235f * std::sin(Pitch);
		Offset += (Reach - Center - Offset) * std::min(1.f, std::abs(Lean) / deg2rad(4.f));
	}
	Local.c.set(Pivot).mad(Local.k, Offset);
	Local.c.y -= 1.093f;
	Transform.mul_43(Mount, Local);
}

bool CWeaponStatMgun::FreeLook()
{
	return Gunner.Model && OwnerActor() && OwnerActor()->active_cam() == eacFreeLook;
}

CCameraBase* CWeaponStatMgun::UpdateOperatorCamera()
{
	auto* Actor = OwnerActor();
	Gunner.Visible = false;
	if (!Gunner.Model || (Actor->active_cam() != eacLookAt && !FreeLook()))
	{
		return Camera();
	}

	auto* View = Actor->cam_Active();
	auto* Bones = Visual()->dcast_PKinematics();
	const auto& Barrel = Bones->LL_GetTransform(m_rotate_x_bone);
	const auto& Muzzle = Bones->LL_GetTransform(m_fire_bone);
	Fvector Pivot;
	XFORM().transform_tiny(Pivot, Barrel.c);
	Pivot.y += 0.06f;
	View->f_fov = Actor->active_cam() == eacLookAt ? std::max(60.f, g_fov) : g_fov;
	Fvector Direction;
	XFORM().transform_dir(Direction, Muzzle.k);
	Pivot.mad(Direction, -0.38f);
	if (!FreeLook())
	{
		View->yaw = -Direction.getH();
		View->pitch = -Direction.getP();
	}
	Fvector Noise = zero_vel;
	View->Update(Pivot, Noise, false);
	if (!FreeLook())
	{
		// Converge the shoulder view on the gun's line of fire.
		Fvector Target;
		XFORM().transform_tiny(Target, Muzzle.c);
		collide::rq_result Hit;
		const float Range = Level().ObjectSpace.RayPick(Target, Direction, 1000.f, collide::rqtBoth, Hit, this) ? Hit.range : 1000.f;
		Target.mad(Direction, std::max(1.f, Range));
		View->vDirection.sub(Target, View->vPosition).normalize_safe();
		View->vNormal.mad(View->vDirection, -View->vNormal.dotproduct(View->vDirection)).normalize_safe();
	}

	Gunner.Visible = View->vPosition.distance_to(Pivot) > 0.5f;
	if (Gunner.Visible)
	{
		Gunner.Update(XFORM(), Barrel.c, m_cur_y_rot, m_cur_x_rot, IsWorking());
	}
	return View;
}
