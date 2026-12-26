#include "StdAfx.h"
#include "Actor.h"
#include "ActorAnimation.h"
#include "HudItemAnimator.h"
#include "CustomDevice.h"
#include "clsid_game.h"
#include "actor_anim_defs.h"
#include "Weapon.h"
#include "WeaponKnife.h"
#include "Inventory.h"
#include "Missile.h"
#include "Level.h"
#ifdef DEBUG
#include "PHDebug.h"
#include "../../xrUI/ui_base.h"
#endif
#include "Hit.h"
#include "PHDestroyable.h"
#include "Car.h"
#include "../Include/xrRender/Kinematics.h"
#include "ai_object_location.h"
#include "game_cl_base.h"
#include "../xrEngine/motion.h"
#include "Artefact.h"
#include "ik/IKLimbsController.h"
#include "player_hud.h"

static const float y_spin0_factor		= 0.0f;
static const float y_spin1_factor		= 0.4f;
static const float y_shoulder_factor	= 0.4f;
static const float y_head_factor		= 0.2f;
static const float p_spin0_factor		= 0.0f;
static const float p_spin1_factor		= 0.2f;
static const float p_shoulder_factor	= 0.7f;
static const float p_head_factor		= 0.1f;
static const float r_spin0_factor		= 0.3f;
static const float r_spin1_factor		= 0.3f;
static const float r_shoulder_factor	= 0.2f;
static const float r_head_factor		= 0.2f;

CBlend	*PlayMotionByParts(IKinematicsAnimated* sa, MotionID motion_ID, bool bMixIn, PlayCallback Callback, LPVOID CallbackParam);

void  CActor::Spin0Callback(CBoneInstance* B)
{
	CActor*	A			= static_cast<CActor*>(B->callback_param());	VERIFY	(A);

	Fmatrix				spin;
	float				bone_yaw	= angle_normalize_signed(A->r_torso.yaw - A->r_model_yaw - A->r_model_yaw_delta)*y_spin0_factor;
	float				bone_pitch	= angle_normalize_signed(A->r_torso.pitch)*p_spin0_factor;
	float				bone_roll	= angle_normalize_signed(A->r_torso.roll)*r_spin0_factor;
	Fvector c			= B->mTransform.c;
	spin.setXYZ			(-bone_pitch,bone_yaw,bone_roll);
	B->mTransform.mulA_43(spin);
	B->mTransform.c		= c;
}
void  CActor::Spin1Callback(CBoneInstance* B)
{
	CActor*	A			= static_cast<CActor*>(B->callback_param());	VERIFY	(A);

	Fmatrix				spin;
	float				bone_yaw	= angle_normalize_signed(A->r_torso.yaw - A->r_model_yaw - A->r_model_yaw_delta)*y_spin1_factor;
	float				bone_pitch	= angle_normalize_signed(A->r_torso.pitch)*p_spin1_factor;
	float				bone_roll	= angle_normalize_signed(A->r_torso.roll)*r_spin1_factor;
	Fvector c			= B->mTransform.c;
	spin.setXYZ			(-bone_pitch,bone_yaw,bone_roll);
	B->mTransform.mulA_43(spin);
	B->mTransform.c		= c;
}
void CActor::WristCallback(CBoneInstance* Bone)
{
	const float Weight = static_cast<CActor*>(Bone->callback_param())->WorldGesture;
	if (Weight > 0.f)
	{
		Fmatrix Rotation;
		Rotation.setHPB(0.05f * Weight, -0.12f * Weight, 0.04f * Weight);
		Bone->mTransform.mulB_43(Rotation);
	}
}

void CActor::ThumbCallback(CBoneInstance* Bone)
{
	const float Weight = static_cast<CActor*>(Bone->callback_param())->WorldGesture;
	if (Weight > 0.f)
	{
		Fmatrix Rotation;
		Rotation.setHPB(-0.28f * Weight, 0.f, 0.42f * Weight);
		Bone->mTransform.mulB_43(Rotation);
	}
}

void  CActor::ShoulderCallback(CBoneInstance* B)
{
	CActor*	A			= static_cast<CActor*>(B->callback_param());	VERIFY	(A);
	Fmatrix				spin;
	float				bone_yaw	= angle_normalize_signed(A->r_torso.yaw - A->r_model_yaw - A->r_model_yaw_delta)*y_shoulder_factor;
	float				bone_pitch	= angle_normalize_signed(A->r_torso.pitch)*p_shoulder_factor;
	float				bone_roll	= angle_normalize_signed(A->r_torso.roll)*r_shoulder_factor;
	Fvector c			= B->mTransform.c;
	spin.setXYZ			(-bone_pitch,bone_yaw,bone_roll);
	B->mTransform.mulA_43(spin);
	B->mTransform.c		= c;
}

void CActor::LeftClavicleCallback(CBoneInstance* Bone)
{
	// Sampled poses may contain copies of bone instances.
	const auto* Actor = static_cast<CActor*>(Bone->callback_param());
	if (!Actor->m_anims || !Actor->m_anims->FlashlightGrip)
	{
		ClavicleCallback(Bone);
	}
}

void CActor::ClavicleCallback(CBoneInstance* Bone)
{
	auto* Actor = static_cast<CActor*>(Bone->callback_param());
	const float Angle = Actor->WorldAimRotation.magnitude();
	if (Angle <= EPS || Actor->WorldAimShoulder == BI_NONE)
	{
		return;
	}

	// Rotate both arms about one pivot without twisting the spine or the head.
	const auto& Pivot = Actor->Visual()->dcast_PKinematics()->LL_GetTransform(Actor->WorldAimShoulder).c;
	Fmatrix Rotation;
	Rotation.rotation(Fvector(Actor->WorldAimRotation).div(Angle), Angle);
	Bone->mTransform.c.sub(Pivot);
	Bone->mTransform.mulA_43(Rotation);
	Bone->mTransform.c.add(Pivot);
}

void  CActor::HeadCallback(CBoneInstance* B)
{
	CActor*	A			= static_cast<CActor*>(B->callback_param());	VERIFY	(A);
	Fmatrix				spin;
	float				bone_yaw	= angle_normalize_signed(A->r_torso.yaw - A->r_model_yaw - A->r_model_yaw_delta)*y_head_factor;
	float				bone_pitch	= angle_normalize_signed(A->r_torso.pitch)*p_head_factor;
	float				bone_roll	= angle_normalize_signed(A->r_torso.roll)*r_head_factor;
	Fvector c			= B->mTransform.c;
	spin.setXYZ			(-bone_pitch,bone_yaw,bone_roll);
	B->mTransform.mulA_43(spin);
	B->mTransform.c		= c;
}

void  CActor::VehicleHeadCallback(CBoneInstance* B)
{
	CActor*	A			= static_cast<CActor*>(B->callback_param());	VERIFY	(A);
	Fmatrix				spin;
	float				bone_yaw	= angle_normalize_signed(A->r_torso.yaw)*0.75f;
	float				bone_pitch	= angle_normalize_signed(A->r_torso.pitch)*0.75f;
	float				bone_roll	= angle_normalize_signed(A->r_torso.roll)*r_head_factor;
	Fvector c			= B->mTransform.c;
	spin.setHPB			(bone_yaw,bone_pitch,-bone_roll);
	B->mTransform.mulA_43(spin);
	B->mTransform.c		= c;
}

void STorsoWpn::Create(IKinematicsAnimated* K, const char* base0, const char* base1)
{
	char buf[128];
	if (!xr_strcmp(base1, "_0"))
	{
		if (xr_strcmp(base0, "norm"))
			moving[eIdle] = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_aim_1"));
		else
			moving[eIdle] = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_idle_1"));

		moving[eWalk]   = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_walk_1"));
		moving[eRun]    = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_run_1"));
		moving[eSprint] = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_escape_0"));
	}
	else 
	{
		moving[eIdle]   = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_aim_1"));
		moving[eWalk]   = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_aim_2"));
		moving[eRun]    = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_aim_3"));
		moving[eSprint] = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_escape_0"));
	}

	moving_safemode[eIdle] = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_idle_1"));
	moving_safemode[eWalk] = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_walk_1"));
	moving_safemode[eRun] = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_run_1"));
	moving_safemode[eSprint] = K->ID_Cycle_Safe(xr_strconcat(buf, base0, "_torso", base1, "_escape_0"));

	if (!moving_safemode[eIdle].valid())
	{
		moving_safemode[eIdle] = moving[eIdle];
	}

	if (!moving_safemode[eWalk].valid())
	{
		moving_safemode[eWalk] = moving[eWalk];
	}

	if (!moving_safemode[eRun].valid())
	{
		moving_safemode[eRun] = moving[eRun];
	}

	if (!moving_safemode[eSprint].valid())
	{
		moving_safemode[eSprint] = moving[eSprint];
	}

	zoom			= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_torso",base1,"_aim_0"));
	holster			= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_torso",base1,"_holster_0"));
	draw			= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_torso",base1,"_draw_0"));
	reload			= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_torso",base1,"_reload_0"));
	reload_1		= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_torso",base1,"_reload_1"));
	reload_2		= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_torso",base1,"_reload_2"));
	drop			= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_torso",base1,"_drop_0"));
	attack			= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_torso",base1,"_attack_1"));
	attack_zoom		= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_torso",base1,"_attack_0"));
	fire_idle		= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_torso",base1,"_attack_1"));
	fire_end		= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_torso",base1,"_attack_2"));
	all_attack_0	= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_all",base1,"_attack_0"));
	all_attack_1	= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_all",base1,"_attack_1"));
	all_attack_2	= K->ID_Cycle_Safe(xr_strconcat(buf,base0,"_all",base1,"_attack_2"));
}
void SAnimState::Create(IKinematicsAnimated* K, const char* base0, const char* base1)
{
	char			buf[128];
	legs_fwd		= K->ID_Cycle(xr_strconcat(buf,base0,base1,"_fwd_0"));
	legs_back		= K->ID_Cycle(xr_strconcat(buf,base0,base1,"_back_0"));
	legs_ls			= K->ID_Cycle(xr_strconcat(buf,base0,base1,"_ls_0"));
	legs_rs			= K->ID_Cycle(xr_strconcat(buf,base0,base1,"_rs_0"));
}


void SActorState::CreateClimb(IKinematicsAnimated* K)
{
	string128		buf,buf1;
	string16		base;
	
	//climb anims
	xr_strcpy(base,"cl");
	legs_idle		= K->ID_Cycle(xr_strconcat(buf,base,"_idle_1"));
	m_torso_idle	= K->ID_Cycle(xr_strconcat(buf,base,"_torso_0_aim_0"));
	m_walk.Create	(K,base,"_run");
	m_run.Create	(K,base,"_run");

	//norm anims
	xr_strcpy(base,"norm");
	legs_turn		= K->ID_Cycle(xr_strconcat(buf,base,"_turn"));
	death			= K->ID_Cycle(xr_strconcat(buf,base,"_death_0"));
	m_torso[0].Create(K,base,"_1");
	m_torso[1].Create(K,base,"_2");
	m_torso[2].Create(K,base,"_3");
	m_torso[3].Create(K,base,"_4");
	m_torso[4].Create(K,base,"_5");
	m_torso[5].Create(K,base,"_6");
	m_torso[6].Create(K,base,"_7");
	m_torso[7].Create(K,base,"_8");
	m_torso[8].Create(K,base,"_9");
	m_torso[9].Create(K,base,"_10");
	m_torso[10].Create(K,base,"_11");
	m_torso[11].Create(K,base,"_12");
	m_torso[12].Create(K,base,"_13");
	m_torso[13].Create(K, base, "_0");

	m_head_idle.invalidate();///K->ID_Cycle("head_idle_0");
	jump_begin		= K->ID_Cycle(xr_strconcat(buf,base,"_jump_begin"));
	jump_idle		= K->ID_Cycle(xr_strconcat(buf,base,"_jump_idle"));
	landing[0]		= K->ID_Cycle(xr_strconcat(buf,base,"_jump_end"));
	landing[1]		= K->ID_Cycle(xr_strconcat(buf,base,"_jump_end_1"));

	for (int k=0; k<12; ++k)
		m_damage[k]	= K->ID_FX(xr_strconcat(buf,base,"_damage_",_itoa(k,buf1,10)));
}


void SActorState::Create(IKinematicsAnimated* K, const char* base)
{
	string128		buf,buf1;
	legs_turn		= K->ID_Cycle(xr_strconcat(buf,base,"_turn"));
	legs_idle		= K->ID_Cycle(xr_strconcat(buf,base,"_idle_0"));
	death			= K->ID_Cycle(xr_strconcat(buf,base,"_death_0"));
	
	m_walk.Create	(K,base,"_walk");
	m_run.Create	(K,base,"_run");

	m_torso[0].Create(K,base,"_1");
	m_torso[1].Create(K,base,"_2");
	m_torso[2].Create(K,base,"_3");
	m_torso[3].Create(K,base,"_4");
	m_torso[4].Create(K,base,"_5");
	m_torso[5].Create(K,base,"_6");
	m_torso[6].Create(K,base,"_7");
	m_torso[7].Create(K,base,"_8");
	m_torso[8].Create(K,base,"_9");
	m_torso[9].Create(K,base,"_10");
	m_torso[10].Create(K,base,"_11");
	m_torso[11].Create(K,base,"_12");
	m_torso[12].Create(K,base,"_13");
	m_torso[13].Create(K, base, "_0");

	m_torso_idle	= K->ID_Cycle(xr_strconcat(buf,base,"_torso_0_aim_0"));
	m_head_idle		= K->ID_Cycle("head_idle_0");
	jump_begin		= K->ID_Cycle(xr_strconcat(buf,base,"_jump_begin"));
	jump_idle		= K->ID_Cycle(xr_strconcat(buf,base,"_jump_idle"));
	landing[0]		= K->ID_Cycle(xr_strconcat(buf,base,"_jump_end"));
	landing[1]		= K->ID_Cycle(xr_strconcat(buf,base,"_jump_end_1"));

	for (int k=0; k<12; ++k)
		m_damage[k]	= K->ID_FX(xr_strconcat(buf,base,"_damage_",_itoa(k,buf1,10)));
}

void SActorSprintState::Create(IKinematicsAnimated* K)
{
	//leg anims
	legs_fwd=K->ID_Cycle("norm_escape_00");
	legs_ls=K->ID_Cycle("norm_escape_ls_00");
	legs_rs=K->ID_Cycle("norm_escape_rs_00");

	legs_jump_fwd	=K->ID_Cycle_Safe("norm_escape_jump_00");
	legs_jump_ls	=K->ID_Cycle_Safe("norm_escape_ls_jump_00");
	legs_jump_rs	=K->ID_Cycle_Safe("norm_escape_rs_jump_00");
}

void SActorMotions::Create(IKinematicsAnimated* V)
{
	m_dead_stop				= V->ID_Cycle("norm_dead_stop_0");

	World.Load(V);
	m_normal.Create	(V,"norm");
	m_crouch.Create	(V,"cr");
	//m_climb.Create	(V,"cr");
	m_climb.CreateClimb(V);
	m_sprint.Create(V);
}

SActorVehicleAnims::SActorVehicleAnims() = default;
void SActorVehicleAnims::Create(IKinematicsAnimated* V)
{
	for(u16 i=0;TYPES_NUMBER>i;++i) m_vehicles_type_collections[i].Create(V,i);
}

SVehicleAnimCollection::SVehicleAnimCollection()
{
	for(u16 i=0;MAX_IDLES>i;++i) idles[i].invalidate();
	idles_num = 0;
	steer_left.invalidate();
	steer_right.invalidate();
}

void SVehicleAnimCollection::Create(IKinematicsAnimated* V,u16 num)
{
	steer_left = V->ID_Cycle_Safe("steering_torso_ls");
	steer_right = V->ID_Cycle_Safe("steering_torso_rs");
	idles[0] = V->ID_Cycle_Safe("steering_torso_idle");
	idles[1] = V->ID_Cycle_Safe("steering_legs_idle");
}

void CActor::steer_Vehicle(float angle)	
{
	CHolderCustom* holder = m_holder;
	if (holder == nullptr)
	{
		return;
	}

	CCar* car = holder->cast_car();
	u16 anim_type = car->DriverAnimationType();
	IKinematicsAnimated* ka = Visual()->dcast_PKinematicsAnimated();
	SVehicleAnimCollection& anims = m_vehicle_anims->m_vehicles_type_collections[anim_type];

	if (angle == 0.0f)
	{
		ka->PlayCycle(anims.idles[0]);
		ka->PlayCycle(anims.idles[1]);
	}
	else if (angle > 0.0f)
	{
		ka->PlayCycle(anims.steer_right);
	}
	else
	{
		ka->PlayCycle(anims.steer_left);
	}
}

WorldHandProp::~WorldHandProp()
{
	if (Model)
	{
		::Render->model_Delete(Model);
	}
}

void WorldHandProp::Update(const char* Section, float Phase)
{
	Visible = false;
	if (!Section || !*Section || g_dedicated_server)
	{
		return;
	}
	if (Profile != Section)
	{
		if (Model)
		{
			::Render->model_Delete(Model);
		}
		Profile = Section;
		if (!pSettings->section_exist(Section))
		{
			return;
		}
		const char* Name = READ_IF_EXISTS(pSettings, r_string, Section, "visual", nullptr);
		if (!Name || !*Name || !FS.exist("$game_meshes$", Name))
		{
			return;
		}
		Bone = pSettings->r_string(Section, "bone");
		const Fvector Rotation = pSettings->r_fvector3(Section, "orientation");
		Offset.setHPB(VPUSH(Fvector(Rotation).mul(PI / 180.f)));
		Offset.translate_over(pSettings->r_fvector3(Section, "position"));
		Window = pSettings->r_fvector2(Section, "window");
		Model = ::Render->model_Create(Name);
		if (READ_IF_EXISTS(pSettings, r_bool, "world_torso", "trace", false))
		{
			Msg("* [world_torso] prop %s %s", Section, Model ? Name : "missing");
		}
		if (Model && Model->dcast_PKinematicsAnimated())
		{
			auto* Animated = Model->dcast_PKinematicsAnimated();
			const MotionID Clip = Animated->ID_Cycle_Safe("use");
			if (Clip)
			{
				Animated->PlayCycle(Clip, false);
			}
		}
	}
	Visible = Model && Phase >= Window.x && Phase < Window.y;
	if (Visible)
	{
		if (auto* Animated = Model->dcast_PKinematicsAnimated())
		{
			Animated->UpdateTracks();
			if (auto* Blend = Animated->LL_PartBlend(0, 0))
			{
				Blend->speed = 0.f;
				Blend->SetPhase(Phase);
			}
		}
	}
}

IRenderVisual* WorldHandProp::Visual(CActor& Owner, Fmatrix& Transform) const
{
	if (!Visible || !Model || !Owner.g_Alive() || !Owner.Visual())
	{
		return nullptr;
	}
	auto* Skeleton = Owner.Visual()->dcast_PKinematics();
	const u16 Id = Skeleton ? Skeleton->LL_BoneID(Bone.c_str()) : BI_NONE;
	if (Id == BI_NONE)
	{
		return nullptr;
	}
	Fmatrix Hand;
	Skeleton->Bone_GetAnimPos(Hand, Id, u8(-1), false);
	Transform.mul_43(Hand, Offset);
	Transform.mulA_43(Owner.XFORM());
	return Model;
}

void legs_play_callback(CBlend* blend)
{
	CActor* object = (CActor*)blend->CallbackParam;
	VERIFY(object);

	object->m_current_legs.invalidate();
}

void CActor::g_SetSprintAnimation( u32 mstate_rl,MotionID &head,MotionID &torso,MotionID &legs)
{
	SActorSprintState& sprint			= m_anims->m_sprint;
	
	bool jump = (mstate_rl&mcFall)		||
				(mstate_rl&mcLanding)	||
				(mstate_rl&mcLanding2)	||
				(mstate_rl&mcJump)		;
	
	if		(mstate_rl & mcFwd)		
		legs = (jump && sprint.legs_jump_fwd.valid()) ? sprint.legs_jump_fwd	: sprint.legs_fwd;
	else if (mstate_rl & mcLStrafe) 
		legs = (jump && sprint.legs_jump_ls.valid()) ? sprint.legs_jump_ls		: sprint.legs_ls;
	else if (mstate_rl & mcRStrafe)	
		legs = (jump && sprint.legs_jump_rs.valid()) ? sprint.legs_jump_rs		: sprint.legs_rs;
}

CMotion* FindMotionKeys(MotionID motion_ID, IRenderVisual* V)
{
	IKinematicsAnimated* VA = V->dcast_PKinematicsAnimated();
	return (VA != nullptr && motion_ID.valid()) ? VA->LL_GetRootMotion(motion_ID) : 0;
}

#ifdef DEBUG
bool	g_ShowAnimationInfo = true;
#endif // DEBUG
const char* mov_state[] ={
	"idle",
	"walk",
	"run",
	"sprint",
};
void CActor::g_SetAnimation( u32 mstate_rl )
{
	WorldGesture = 0.f;
	if (m_anims)
	{
		m_anims->FlashlightGrip = false;
	}
	if (m_anims && (m_bAnimOverride || !g_Alive()))
	{
		m_anims->HandProp.Update(nullptr, 0.f);
	}
	if (m_bAnimOverride)
	{
		return;
	}

	if (!g_Alive()) {
		if (m_current_legs||m_current_torso){
			SActorState*				ST = 0;
			if (mstate_rl&mcCrouch)		ST = &m_anims->m_crouch;
			else						ST = &m_anims->m_normal;
			mstate_real					= 0;
			m_current_legs.invalidate	();
			m_current_torso.invalidate	();

			//smart_cast<IKinematicsAnimated*>(Visual())->PlayCycle(m_anims->m_dead_stop);
		}

		return;
	}
	STorsoWpn::eMovingState	moving_idx 		= STorsoWpn::eIdle;
	SActorState*					ST 		= 0;
	SAnimState*						AS 		= 0;
	
	if		(mstate_rl&mcCrouch)	
		ST 		= &m_anims->m_crouch;
	else if	(mstate_rl&mcClimb)		
		ST 		= &m_anims->m_climb;
	else							
		ST 		= &m_anims->m_normal;

	bool bAccelerated = isActorAccelerated(mstate_rl, IsZoomAimingMode());
	if ( bAccelerated )
	{
		AS							= &ST->m_run;
	}else{
		AS							= &ST->m_walk;
	}
	if(mstate_rl&mcAnyMove)
	{
		if( bAccelerated )
			moving_idx				= STorsoWpn::eRun;
		else
			moving_idx				= STorsoWpn::eWalk;
	}
	// анимации
	MotionID 						M_legs;
	MotionID 						M_torso;
	MotionID PairedTorso;
	bool PairedShot = false;
	bool RestartKnifeAttack = false;
	const CBlend* ModelBlend = nullptr;
	MotionID 						M_head;

	//если мы просто стоим на месте
	bool is_standing = false;

	CInventoryItem* _i = inventory().ActiveItem();

	// Legs
	if		(mstate_rl&mcLanding)	M_legs	= ST->landing[0];
	else if (mstate_rl&mcLanding2)	M_legs	= ST->landing[1];
	else if ((mstate_rl & mcTurn) && !(mstate_rl & mcClimb))
	{
		if ((!_i || IsSafemode()) && !(mstate_rl & mcCrouch))
		{
			M_legs = Visual()->dcast_PKinematicsAnimated()->ID_Cycle("norm_turn_right_1");
		}
		else
		{
			M_legs = ST->legs_turn;
		}
	}
	else if (mstate_rl & mcFall)
		M_legs	= ST->jump_idle;
	else if (mstate_rl&mcJump)		M_legs	= ST->jump_begin;
	else if (mstate_rl & mcFwd)
	{
		if ((!_i || IsSafemode()) && !(mstate_rl & mcCrouch) && !(mstate_rl & mcClimb))
		{
			if (bAccelerated) {
				M_legs = Visual()->dcast_PKinematicsAnimated()->ID_Cycle("norm_run_fwd_1");
			}
			else {
				M_legs = Visual()->dcast_PKinematicsAnimated()->ID_Cycle("norm_walk_fwd_1");
			}
		}
		else {
			M_legs = AS->legs_fwd;
		}
	}
	else if (mstate_rl & mcBack)
		M_legs	= AS->legs_back;
	else if (mstate_rl&mcLStrafe)	M_legs	= AS->legs_ls;
	else if (mstate_rl&mcRStrafe)	M_legs	= AS->legs_rs;
	else is_standing = true;

	if(g_player_hud && is_standing && IsFocused() && g_player_hud->m_legs_model) {
		is_standing = false;
	}

	if(mstate_rl&mcSprint)
	{
		g_SetSprintAnimation			(mstate_rl,M_head,M_torso,M_legs);
		moving_idx						= STorsoWpn::eSprint;
	}

	if (this == Level().CurrentViewEntity())
	{
		auto TestState = [&](u32 State)
		{
			return ((mstate_rl & State) != (mstate_old & State));
		};

		if (TestState(mcSprint) || TestState(mcAnyMove) || TestState(mcAccel) || TestState(mcCrouch))
		{
			g_player_hud->OnMovementChanged(ACTOR_DEFS::EMoveCommand(mstate_rl));
			HudAnimator()->OnMovementChanged();
		}
	};

	//-----------------------------------------------------------------------
	// Torso
	if (mstate_rl & mcClimb)
	{
		if (mstate_rl & mcFwd)
			M_torso = AS->legs_fwd;
		else if (mstate_rl & mcBack)
			M_torso = AS->legs_back;
		else if (mstate_rl & mcLStrafe)
			M_torso = AS->legs_ls;
		else if (mstate_rl & mcRStrafe)
			M_torso = AS->legs_rs;
		else
			M_torso = ST->m_torso_idle;
	}

	if (!M_torso)
	{
		if (_i != nullptr)
		{
			if (CHudItem* H = _i->cast_hud_item())
			{
				const u32 Slot = H->animation_slot();
				STorsoWpn* TW = &ST->m_torso[Slot && Slot <= _total_anim_slots_ ? Slot - 1 : _total_anim_slots_ - 1];
				if (!b_DropActivated && !fis_zero(f_DropPower))
				{
					M_torso = TW->drop;
					if (!M_torso)
					{
						Msg("! drop animation for %s", *(H->object().cName()));
						M_torso = ST->m_torso_idle;
					};
					m_bAnimTorsoPlayed = true;
				}
				else
				{
					if (!m_bAnimTorsoPlayed)
					{
						if (CWeapon* W = _i->cast_weapon())
						{
							bool K = inventory().GetActiveSlot() == KNIFE_SLOT;
							bool R3 = W->IsTriStateReload();

							if (auto* Knife = W->cast_weapon_knife())
							{
								switch (W->GetState())
								{
								case CWeapon::eIdle:
									M_torso = TW->moving[moving_idx];
									break;

								case CWeapon::eFire:
								case CWeapon::eFire2:
								{
									const bool Primary = W->GetState() == CWeapon::eFire;
									if (is_standing)
									{
										M_torso = M_legs = M_head = Primary ? TW->all_attack_0 : TW->all_attack_1;
									}
									else
									{
										M_torso = Primary ? TW->attack_zoom : TW->fire_idle;
									}
									// mm_unpend allows another strike before the knife returns to idle.
									RestartKnifeAttack = Knife->ConsumeWorldAttack() && !is_standing && M_torso.valid();
									break;
								}

								case CWeapon::eReload:
									M_torso = TW->reload;
									break;
								case CWeapon::eShowing:
									M_torso = TW->draw;
									break;
								case CWeapon::eHiding:
									M_torso = TW->holster;
									break;
								default:
									M_torso = TW->moving[moving_idx];
									break;
								}
							}
							else
							{
								// Slot activation precedes the show event by one frame.
								const bool Drawing = W->WorldAnimationSlot() && W->IsHidden() && W->GetNextState() == CWeapon::eShowing;
								switch (Drawing ? u8(CWeapon::eShowing) : W->GetState())
								{
								case CWeapon::eIdle:
								case CWeapon::eSafemodeSwitch:
									if (IsSafemode())
									{
										MotionID motion_safemode = TW->moving_safemode[moving_idx];
										M_torso = motion_safemode.valid() ? motion_safemode : TW->moving[moving_idx];
										M_head = ST->m_head_idle;
									}
									else
									{
										M_torso = W->IsZoomed() ? TW->zoom : TW->moving[moving_idx];
									}
									break;
								case CWeapon::eFire:
									M_torso = W->IsZoomed() ? TW->attack_zoom : TW->attack;
									break;
								case CWeapon::eFire2:
									M_torso = W->IsZoomed() ? TW->attack_zoom : TW->attack;
									break;
								case CWeapon::eReload:
									M_torso = TW->reload;
									if (R3)
									{
										if (!M_torso)
										{
											M_torso = TW->reload_1 ? TW->reload_1 : TW->reload_2;
										}
										const auto Stage = W->GetReloadState();
										if (Stage == CWeapon::eSubstateReloadInProcess && TW->reload_1)
										{
											M_torso = TW->reload_1;
										}
										else if (Stage == CWeapon::eSubstateReloadEnd && TW->reload_2)
										{
											M_torso = TW->reload_2;
										}
									}
									break;
								case CWeapon::eShowing:
									M_torso = TW->draw;
									break;
								case CWeapon::eHiding:
									M_torso = TW->holster;
									break;
								default:
									M_torso = TW->moving[moving_idx];
									break;
								}
							}
							M_torso = m_anims->World.SelectWeapon(M_torso, *W, ST == &m_anims->m_crouch, &ModelBlend);
							if (moving_idx == STorsoWpn::eRun && W->WorldAnimationSlot() && !IsSafemode())
							{
								M_legs = m_anims->World.WeaponRun(M_legs);
								M_torso = m_anims->World.WeaponRun(M_torso);
							}
							if (ModelBlend)
							{
								PairedTorso = M_torso;
								PairedShot = W->GetState() != CWeapon::eReload;
							}
							if (!M_torso && W->GetState() == CWeapon::eReload)
							{
								M_torso = TW->moving[moving_idx];
							}
							if (!M_torso)
							{
								M_torso = ST->m_torso[4].moving[moving_idx];
							}

						}
						else if (CMissile* M = _i->cast_missile())
						{
							if (is_standing)
							{
								switch (M->GetState())
								{
								case CMissile::eShowing:
									M_torso = TW->draw;
									break;
								case CMissile::eHiding:
									M_torso = TW->holster;
									break;
								case CMissile::eIdle:
									M_torso = TW->moving[moving_idx];
									break;
								case CMissile::eThrowStart:
									M_torso = M_legs = M_head = TW->all_attack_0;
									break;
								case CMissile::eReady:
									M_torso = M_legs = M_head = TW->all_attack_1;
									break;
								case CMissile::eThrow:
									M_torso = M_legs = M_head = TW->all_attack_2;
									break;
								case CMissile::eThrowEnd:
									M_torso = M_legs = M_head = TW->all_attack_2;
									break;
								default:
									M_torso = TW->draw;
									break;
								}
							}
							else
							{
								switch (M->GetState())
								{
								case CMissile::eShowing:
									M_torso = TW->draw;
									break;
								case CMissile::eHiding:
									M_torso = TW->holster;
									break;
								case CMissile::eIdle:
									M_torso = TW->moving[moving_idx];
									break;
								case CMissile::eThrowStart:
									M_torso = TW->attack_zoom;
									break;
								case CMissile::eReady:
									M_torso = TW->fire_idle;
									break;
								case CMissile::eThrow:
									M_torso = TW->fire_end;
									break;
								case CMissile::eThrowEnd:
									M_torso = TW->fire_end;
									break;
								default:
									M_torso = TW->draw;
									break;
								}
							}
						}
						else if (CArtefact* A = _i->cast_artefact())
						{
							switch (A->GetState())
							{
							case CArtefact::eIdle:
								M_torso = TW->moving[moving_idx];
								break;
							case CArtefact::eShowing:
								M_torso = TW->draw;
								break;
							case CArtefact::eHiding:
								M_torso = TW->holster;
								break;
							case CArtefact::eActivating:
								M_torso = TW->zoom;
								break;
							default:
								M_torso = TW->moving[moving_idx];
							}
						}
					}
				}
			}
		}
		else
		{
			STorsoWpn* TW = &ST->m_torso[13];

			if (!m_bAnimTorsoPlayed)
				M_torso = TW->moving[moving_idx];
		}
	}
	const char* Prop = nullptr;
	CHudItemAnimator* UsingItem = nullptr;
	const WorldTorso& World = m_anims->World;
	if (World.Enabled() && !(mstate_rl & mcClimb) && !m_bAnimTorsoPlayed && (!M_legs || M_torso != M_legs) && IsFocused())
	{
		const bool Crouched = ST == &m_anims->m_crouch;
		auto* Animator = HudAnimator()->CurrentAnimator();
		if (auto* Item = _i ? _i->cast_weapon() : nullptr; Item && !Animator)
		{
			WorldGesture = Item->WorldGestureWeight();
		}
		if (Animator && Animator == HudAnimator()->PdaAnimator())
		{
			auto* Pda = HudAnimator()->PdaAnimator();
			const char* Action = Pda->IsZoomed() ? "aim_0" : nullptr;
			if (Pda->GetState() == CHudStateAnimator::eShowing)
			{
				Action = "draw_0";
			}
			else if (Pda->GetState() == CHudStateAnimator::eHiding)
			{
				Action = "holster_0";
			}
			RestartKnifeAttack = false;
			M_torso = World.Select(M_torso, WorldTorso::Pda, Crouched, Action);
		}
		else if (Animator && Animator == HudAnimator()->ItemAnimator())
		{
			const auto Section = Animator->GetSection();
			if (Section.size() && pSettings->section_exist("world_torso_items") && pSettings->line_exist("world_torso_items", *Section))
			{
				const char* Action = pSettings->r_string("world_torso_items", *Section);
				MotionID ItemMotion = World.Select(MotionID(), WorldTorso::Item, Crouched, Action);
				if (!ItemMotion && Crouched)
				{
					ItemMotion = World.Select(MotionID(), WorldTorso::Item, false, Action);
				}
				if (ItemMotion)
				{
					RestartKnifeAttack = false;
					M_torso = ItemMotion;
					UsingItem = HudAnimator()->ItemAnimator();
					if (pSettings->section_exist("world_item_props"))
					{
						Prop = READ_IF_EXISTS(pSettings, r_string, "world_item_props", *Section, nullptr);
					}
				}
			}
		}
		else if (auto* DeviceItem = GetDevice(true); DeviceItem && !DeviceItem->IsHidden())
		{
			const bool Flashlight = DeviceItem->CLS_ID == CLSID_DEVICE_FLASHLIGHT;
			u32 Profile = WorldTorso::Detector;
			u32 LightProfile = WorldTorso::Flashlight;
			if (_i)
			{
				switch (inventory().GetActiveSlot())
				{
				case KNIFE_SLOT:
					Profile = WorldTorso::KnifeDetector;
					LightProfile = WorldTorso::KnifeFlashlight;
					break;
				case PISTOL_SLOT_NEW:
				case INV_SLOT_2:
					Profile = WorldTorso::PistolDetector;
					LightProfile = WorldTorso::PistolFlashlight;
					break;
				case BOLT_SLOT:
					Profile = WorldTorso::BoltDetector;
					LightProfile = WorldTorso::BoltFlashlight;
					break;
				default:
					Profile = LightProfile = WorldTorso::Count;
					break;
				}
			}
			const auto SelectDevice = [&](MotionID Base, const char* Name, bool* Dedicated = nullptr)
			{
				// Older motion banks only provide detector grips.
				const MotionID Shared = World.Select(Base, Profile, Crouched, Name);
				const MotionID Selected = Flashlight ? World.Select(Shared, LightProfile, Crouched, Name) : Shared;
				if (Dedicated)
				{
					*Dedicated = Selected != Shared;
				}
				return Selected;
			};
			const CHudItem* Active = _i ? _i->cast_hud_item() : nullptr;
			const char* Action = nullptr;
			if (DeviceItem->IsShowing() || DeviceItem->IsHiding())
			{
				RestartKnifeAttack = false;
				// Keep the combined clip when one hand finishes before the other.
				const bool Showing = DeviceItem->IsShowing();
				const char* Combined = Showing ? "drawall_0" : "holsterall_0";
				const MotionID Both = SelectDevice(MotionID(), Combined);
				const bool Together = Active && (Showing ? Active->IsShowing() : Active->IsHiding());
				Action = Showing ? "drawdevice_0" : "holsterdevice_0";
				if (Both && (Together || Both == m_current_torso))
				{
					Action = Combined;
				}
			}
			M_torso = SelectDevice(M_torso, Action, &m_anims->FlashlightGrip);
		}
		else if (!Animator && _i && pSettings->section_exist("world_gl_props"))
		{
			if (auto* Item = _i->cast_weapon(); Item && Item->IsGrenadeMode() && Item->GetState() == CWeapon::eReload)
			{
				const auto& Types = Item->getAmmoTypes(true);
				const u8 Index = Item->GetTargetAmmoType(true);
				if (Index < Types.size())
				{
					Prop = READ_IF_EXISTS(pSettings, r_string, "world_gl_props", *Types[Index], nullptr);
				}
			}
		}
		else if (!Animator && !_i && Crouched && moving_idx == STorsoWpn::eIdle)
		{
			M_torso = World.Select(M_torso, 0, Crouched, "idle_1");
		}
	}

	if (!M_legs)
	{
		if ((mstate_rl & mcCrouch) && !isActorAccelerated(mstate_rl, IsZoomAimingMode()))//!(mstate_rl&mcAccel))
		{
			M_legs = Visual()->dcast_PKinematicsAnimated()->ID_Cycle("cr_idle_1");
		}
		else if ((!_i || IsSafemode()) && !(mstate_rl & mcCrouch) && !(mstate_rl & mcClimb))
			M_legs = Visual()->dcast_PKinematicsAnimated()->ID_Cycle("norm_idle_1");
		else
			M_legs = ST->legs_idle; // norm_idle_0/ cl_idle_1
	}
	if (!M_head)
		M_head = ST->m_head_idle;

	if (!M_torso)
	{
		if (m_bAnimTorsoPlayed)		
			M_torso	= m_current_torso;
		else						
			M_torso = ST->m_torso_idle;
	}
	
	// есть анимация для всего - запустим / иначе запустим анимацию по частям
	if (m_current_torso != M_torso || RestartKnifeAttack)
	{
		World.TraceMotion("actor", M_torso);
		if (m_bAnimTorsoPlayed)
			m_current_torso_blend = Visual()->dcast_PKinematicsAnimated()->PlayCycle(M_torso, true, AnimTorsoPlayCallBack, this);
		else
		{
			// Paired shots start in the aim pose. Mixing over it attenuates the hand travel.
			const bool Mix = !PairedShot || PairedTorso != M_torso;
			m_current_torso_blend = Visual()->dcast_PKinematicsAnimated()->PlayCycle(M_torso, Mix);
		}

		m_current_torso = M_torso;
	}

	// Reach the final grip when the HUD switches to idle, including device variants.
	if (auto* Weapon = _i ? _i->cast_weapon() : nullptr; Weapon && Weapon->IsShowing() && Weapon->WorldAnimationSlot() &&
		Weapon->m_bStopAtEndAnimIsRunning && Weapon->m_startedMotionState == CWeapon::eShowing &&
		m_current_torso_blend && m_current_torso_blend->motionID == M_torso && World.IsDraw(M_torso))
	{
		const u32 Duration = Weapon->m_dwMotionEndTm - Weapon->m_dwMotionStartTm;
		if (Duration)
		{
			m_current_torso_blend->speed = 0.f;
			m_current_torso_blend->SetPhase(std::min(1.f, float(Device.dwTimeGlobal - Weapon->m_dwMotionStartTm) / float(Duration)));
		}
	}

	if (Prop && m_current_torso_blend && m_current_torso_blend->motionID == M_torso)
	{
		if (UsingItem)
		{
			m_current_torso_blend->SetPhase(UsingItem->WorldPhase());
		}
		m_anims->HandProp.Update(Prop, m_current_torso_blend->GetPhase());
	}
	else
	{
		m_anims->HandProp.Update(nullptr, 0.f);
	}

	// The model restarts each repetition even when the torso motion ID stays the same.
	if (ModelBlend && PairedTorso == M_torso && ModelBlend->GetEndTime() > 0.f)
	{
		// Sample both skeletons at the same engine time, including off-screen frames.
		Visual()->dcast_PKinematicsAnimated()->UpdateTracks();
		if (m_current_torso_blend && m_current_torso_blend->motionID == M_torso)
		{
			auto& Torso = *m_current_torso_blend;
			Torso.stop_at_end = ModelBlend->stop_at_end;
			if (PairedShot && ModelBlend->speed > EPS)
			{
				// Shot keys match in seconds. Some poses have an extra terminal hold.
				const float Elapsed = ModelBlend->GetPlaybackTime() / ModelBlend->speed;
				Torso.timeCurrent = std::min(Torso.GetEndTime(), Elapsed * Torso.speed);
			}
			else
			{
				Torso.speed = ModelBlend->speed * Torso.GetEndTime() / ModelBlend->GetEndTime();
				Torso.SetPhase(ModelBlend->GetPhase());
			}
		}
	}
	
	if (m_current_head != M_head)
	{
		if (M_head)
		{
			Visual()->dcast_PKinematicsAnimated()->PlayCycle(M_head);
		}

		m_current_head = M_head;
	}

	if (m_current_legs!=M_legs)
	{
		float pos					= 0.f;
		VERIFY						(!m_current_legs_blend || !fis_zero(m_current_legs_blend->timeTotal));
		if ((mstate_real&mcAnyMove)&&(mstate_old&mcAnyMove)&&m_current_legs_blend)
			pos						= fmod(m_current_legs_blend->timeCurrent,m_current_legs_blend->timeTotal)/m_current_legs_blend->timeTotal;


		IKinematicsAnimated* ka		= Visual()->dcast_PKinematicsAnimated();
		m_current_legs_blend		= PlayMotionByParts(ka, M_legs, true, legs_play_callback, this);
//		m_current_legs_blend		= smart_cast<IKinematicsAnimated*>(Visual())->PlayCycle(M_legs,true,legs_play_callback,this);


		if ((!(mstate_old&mcAnyMove))&&(mstate_real&mcAnyMove))
		{
			pos						= 0.5f;//0.5f*Random.randI(2);
		}
		if (m_current_legs_blend)
			m_current_legs_blend->timeCurrent = m_current_legs_blend->timeTotal*pos;

		m_current_legs				= M_legs;

		CStepManager::on_animation_start(M_legs, m_current_legs_blend);
	}



#ifdef DEBUG
	if(bDebug && g_ShowAnimationInfo)
	{
		UI().Font().pFontStat->OutSetI	(0,0);
		UI().Font().pFontStat->OutNext("[%s]",mov_state[moving_idx]);
		IKinematicsAnimated* KA = Visual()->dcast_PKinematicsAnimated();
		if(M_torso)
			UI().Font().pFontStat->OutNext("torso [%s]",KA->LL_MotionDefName_dbg(M_torso).first);
		if(M_head)
			UI().Font().pFontStat->OutNext("head [%s]",KA->LL_MotionDefName_dbg(M_head).first);
		if(M_legs)
			UI().Font().pFontStat->OutNext("legs [%s]",KA->LL_MotionDefName_dbg(M_legs).first);
	}
#endif

#ifdef DEBUG
	if ((Level().CurrentControlEntity() == this) && g_ShowAnimationInfo) {
		string128 buf;
		xr_strcpy(buf,"");
		if (isActorAccelerated(mstate_rl, IsZoomAimingMode()))		xr_strcat(buf,"Accel ");
		if (mstate_rl&mcCrouch)		xr_strcat(buf,"Crouch ");
		if (mstate_rl&mcFwd)		xr_strcat(buf,"Fwd ");
		if (mstate_rl&mcBack)		xr_strcat(buf,"Back ");
		if (mstate_rl&mcLStrafe)	xr_strcat(buf,"LStrafe ");
		if (mstate_rl&mcRStrafe)	xr_strcat(buf,"RStrafe ");
		if (mstate_rl&mcJump)		xr_strcat(buf,"Jump ");
		if (mstate_rl&mcFall)		xr_strcat(buf,"Fall ");
		if (mstate_rl&mcTurn)		xr_strcat(buf,"Turn ");
		if (mstate_rl&mcLanding)	xr_strcat(buf,"Landing ");
		if (mstate_rl&mcLLookout)	xr_strcat(buf,"LLookout ");
		if (mstate_rl&mcRLookout)	xr_strcat(buf,"RLookout ");
		if (m_bJumpKeyPressed)		xr_strcat(buf,"+Jumping ");
		UI().Font().pFontStat->OutNext	("MSTATE:     [%s]",buf);
/*
		switch (m_PhysicMovementControl->Environment())
		{
		case CPHMovementControl::peOnGround:	xr_strcpy(buf,"ground");			break;
		case CPHMovementControl::peInAir:		xr_strcpy(buf,"air");				break;
		case CPHMovementControl::peAtWall:		xr_strcpy(buf,"wall");				break;
		}
		UI().Font().pFontStat->OutNext	(buf);
		UI().Font().pFontStat->OutNext	("Accel     [%3.2f, %3.2f, %3.2f]",VPUSH(NET_SavedAccel));
		UI().Font().pFontStat->OutNext	("V         [%3.2f, %3.2f, %3.2f]",VPUSH(m_PhysicMovementControl->GetVelocity()));
		UI().Font().pFontStat->OutNext	("vertex ID   %d",ai_location().level_vertex_id());
		
		Game().m_WeaponUsageStatistic->Draw();
		*/
	};
#endif

	// Only locomotion shares a stride phase. Idle and zoom have their own lengths.
	if (World.Enabled() && (!(mstate_rl & mcAnyMove) || IsZoomAimingMode()))
	{
		return;
	}
	if (!m_current_torso_blend || m_current_torso_blend->motionID != m_current_torso)
	{
		return;
	}

	IKinematicsAnimated* skeleton_animated = Visual()->dcast_PKinematicsAnimated();

	CMotionDef				*motion0 = skeleton_animated->LL_GetMotionDef(m_current_torso);
	VERIFY					(motion0);
	if (!(motion0->flags & esmSyncPart))
		return;

	if (!m_current_legs_blend || m_current_legs_blend->motionID != m_current_legs)
	{
		return;
	}

	CMotionDef				*motion1 = skeleton_animated->LL_GetMotionDef(m_current_legs);
	VERIFY					(motion1);
	if (!(motion1->flags & esmSyncPart))
		return;


	m_current_torso_blend->SetPhase(m_current_legs_blend->GetPhase());
}
