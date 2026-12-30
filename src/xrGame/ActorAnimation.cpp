#include "StdAfx.h"
#include "Actor.h"
#include "ActorAnimation.h"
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
#include "Vehicles/Car/Car.h"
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

namespace
{
	float VehicleBoneHeading(const Fmatrix& Transform)
	{
		// The engine stores the basis in the matrix rows and points a bone's
		// forward axis along +Z, so the heading is the angle of the third row in
		// the model frame. It uses the same convention as the seat camera yaw.
		return angle_normalize_signed(atan2f(Transform._31, Transform._33));
	}
}

void  CActor::VehicleChestCallback(CBoneInstance* B)
{
	CActor*	A			= static_cast<CActor*>(B->callback_param());	VERIFY	(A);
	if (A->m_vehicle_anim_pause.Paused)
		return;

	// The spine callback has already appended its twist to this accumulated
	// matrix, so take the twist away to recover the heading the weapon clip
	// itself gives the chest. The standing aim clip turns the chest about 36
	// degrees left on the seated hips, and the aim correction must remove that
	// instead of chasing its own rotation.
	const float Heading = VehicleBoneHeading(B->mTransform) - angle_normalize_signed(A->VehicleLookBodyYaw);
	A->VehicleLookChestRest = angle_normalize_signed(Heading);
}

void  CActor::VehicleHeadCallback(CBoneInstance* B)
{
	CActor*	A			= static_cast<CActor*>(B->callback_param());	VERIFY	(A);
	if (A->m_vehicle_anim_pause.Paused)
		return;

	// Measured before the torso and head offsets below, and after the spine
	// twist: this is the heading the clip gives the head on top of the already
	// twisted chest. The chest is an ancestor, so one head pass also means both
	// rest angles describe the same skeleton build.
	const float RestHeading = VehicleBoneHeading(B->mTransform) - angle_normalize_signed(A->VehicleLookBodyYaw);
	A->VehicleLookHeadRest = angle_normalize_signed(RestHeading);
	A->VehicleLookRestReady = true;

	Fmatrix				spin;
	float				bone_yaw	= angle_normalize_signed(A->r_torso.yaw)*0.75f;
	float				bone_pitch	= angle_normalize_signed(A->r_torso.pitch)*0.75f;
	float				bone_roll	= angle_normalize_signed(A->r_torso.roll)*r_head_factor;
	Fvector c			= B->mTransform.c;
	spin.setHPB			(bone_yaw,bone_pitch,-bone_roll);
	B->mTransform.mulA_43(spin);
	B->mTransform.c		= c;

	// The body twist covers the arc the seated chest can reach. The head adds
	// the rest of the aim angle, so a passenger still looks at the crosshair
	// when the camera turns further than the body can.
	const float			LookYaw	= angle_normalize_signed(A->VehicleLookHeadYaw);
	if (fabsf(LookYaw) > EPS_S)
	{
		Fmatrix			Look;
		Look.identity();
		Look.rotateY(LookYaw);
		B->mTransform.mulA_43(Look);
		B->mTransform.c	= c;
	}
}

void  CActor::VehicleArmCallback(CBoneInstance* B)
{
	CActor*	A			= static_cast<CActor*>(B->callback_param());	VERIFY	(A);
	if (A->m_vehicle_anim_pause.Paused)
		return;

	// The seated aim clip holds the weapon slightly inboard of the chest, so
	// the chest can face the crosshair while the barrel does not. Turning the
	// body further would lean the whole passenger sideways, and turning the
	// weapon alone would leave it floating between unmoved hands. Both arms
	// turn around the shoulders instead: the hand bones move with them and the
	// weapon, whose transform is built from those hands, stays gripped.
	const float			LookYaw	= angle_normalize_signed(A->VehicleLookArmYaw);
	A->VehicleLookArmYawApplied = LookYaw;
	if (fabsf(LookYaw) < EPS_S)
		return;

	Fmatrix				Spin;
	Spin.identity();
	Spin.rotateY(LookYaw);
	Fvector c			= B->mTransform.c;
	B->mTransform.mulA_43(Spin);
	B->mTransform.c		= c;
}

void  CActor::VehicleSpineCallback(CBoneInstance* B)
{
	CActor*	A			= static_cast<CActor*>(B->callback_param());	VERIFY	(A);
	if (A->m_vehicle_anim_pause.Paused)
		return;

	// A passenger with a drawn personal weapon twists the upper body toward
	// the aiming camera. The seat legs and the pelvis stay untouched: only the
	// spine and everything above it turn. The weapon follows because its world
	// transform is built from the hand bones, which inherit this rotation.
	const float			LookYaw	= angle_normalize_signed(A->VehicleLookBodyYaw);
	if (fabsf(LookYaw) < EPS_S)
		return;

	Fmatrix				Spin;
	Spin.identity();
	Spin.rotateY(LookYaw);
	Fvector c			= B->mTransform.c;
	B->mTransform.mulA_43(Spin);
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

	m_normal.Create	(V,"norm");
	m_crouch.Create	(V,"cr");
	//m_climb.Create	(V,"cr");
	m_climb.CreateClimb(V);
	m_sprint.Create(V);
}

SActorVehicleAnims::SActorVehicleAnims() = default;
void SActorVehicleAnims::Create(IKinematicsAnimated* V)
{
	for(u16 i=0;TYPES_NUMBER>i;++i)
	{
		m_vehicles_type_collections[i].Create(V,i,false);
		m_vehicles_old_type_collections[i].Create(V,i,true);
	}

	// Passenger torsos are selected by the car through passenger_animation_type:
	// type N resolves to norm_torso_<N>_idle_0, and the optional variant picks
	// norm_torso_<N>_idle_<variant>. A missing cycle is not fatal:
	// PlayVehicleSeatIdle falls back to the standing torso idle.
	for (u16 i = 0; i < PASSENGER_TYPES_NUMBER; ++i)
	{
		string128 Name;
		for (u16 j = 0; j < PASSENGER_VARIANTS_NUMBER; ++j)
		{
			xr_sprintf(Name, "norm_torso_%u_idle_%u", u32(i), u32(j));
			m_passenger_torso_idle[i][j] = V->ID_Cycle_Safe(Name);
		}
	}
}

SVehicleAnimCollection::SVehicleAnimCollection()
{
	for(u16 i=0;MAX_IDLES>i;++i) idles[i].invalidate();
	idles_num = 0;
	idle_layers = 0;
	steer_left.invalidate();
	steer_right.invalidate();
}

void SVehicleAnimCollection::Create(IKinematicsAnimated* V,u16 num,bool old)
{
	string128 Name;

	idles_num = 0;
	idle_layers = 0;
	for (u16 i = 0; i < MAX_IDLES; ++i)
		idles[i].invalidate();
	steer_left.invalidate();
	steer_right.invalidate();

	if (!old)
	{
		// New set: partial torso/legs cycles. The actor plays all idle layers,
		// so the legs and torso are composed from separate motions. The face
		// bones live in the head partition and are not covered by either
		// cycle; without a head idle they have no active blend and collapse
		// to the head origin.
		idle_layers = 3;
		steer_left = V->ID_Cycle_Safe("steering_torso_ls");
		steer_right = V->ID_Cycle_Safe("steering_torso_rs");
		idles[0] = V->ID_Cycle_Safe("steering_torso_idle");
		idles[1] = V->ID_Cycle_Safe("steering_legs_idle");
		idles[2] = V->ID_Cycle_Safe("head_idle_0");
		if (idles[0].valid())
			++idles_num;
		if (idles[1].valid())
			++idles_num;
		if (idles[2].valid())
			++idles_num;
		return;
	}

	// Old set: full-body cycles selected by driver_animation_type. Only the
	// first idle is played, as in the LA source.
	idle_layers = 1;

	for (u16 i = 0; i < MAX_IDLES; ++i)
	{
		xr_sprintf(Name, "steering_idle_%u_%u", u32(num), u32(i));
		idles[i] = V->ID_Cycle_Safe(Name);
		if (!idles[i].valid())
		{
			if (i == 0)
			{
				idles[0] = V->ID_Cycle_Safe("steering_idle_0_0");
				if (idles[0].valid())
					++idles_num;
			}
			break;
		}
		++idles_num;
	}

	xr_sprintf(Name, "steering_idle_%u_ls", u32(num));
	steer_left = V->ID_Cycle_Safe(Name);
	if (!steer_left.valid())
		steer_left = V->ID_Cycle_Safe("steering_idle_0_ls");

	xr_sprintf(Name, "steering_idle_%u_rs", u32(num));
	steer_right = V->ID_Cycle_Safe(Name);
	if (!steer_right.valid())
		steer_right = V->ID_Cycle_Safe("steering_idle_0_rs");
}

bool SVehicleAnimCollection::PlayIdles(IKinematicsAnimated* K,bool mix_in) const
{
	if (!idle_layers || idles_num < idle_layers)
	{
		return false;
	}
	for (u16 i = 0; i < idle_layers; ++i)
	{
		if (!idles[i].valid() || !PlayMotionByParts(K, idles[i], mix_in, nullptr, nullptr))
		{
			return false;
		}
	}
	return true;
}

bool CActor::PlayVehicleSeatIdle(CCar& Car)
{
	IKinematicsAnimated* V = Visual()->dcast_PKinematicsAnimated();
	// A drawn personal weapon on the driver seat always uses the full-body
	// steering set, including its own steering cycles: the legs and the arms
	// stay seated, and no separate weapon torso is layered on top. The
	// configured layered set would expose the standing legs from the actor
	// animation set. The passenger keeps the layered seat legs and head; only
	// its torso is overlaid with the weapon animation.
	const bool Armed = Car.PersonalWeaponPoseWanted();
	const bool DriverArmed = Car.IsDriverSeat() && Armed;
	const u16 Type = DriverArmed ? Car.DriverGunAnimationType() : Car.DriverAnimationType();
	const bool Old = DriverArmed || Car.UseOldDriverAnimations();
	const SVehicleAnimCollection& Anims = m_vehicle_anims->GetCollection(Type, Old, !Car.IsDriverSeat());
	if (Anims.idle_layers == 1 || Car.IsDriverSeat())
	{
		if (Anims.PlayIdles(V, false))
		{
			return true;
		}

		// A weapon set without a usable full-body idle would leave the actor
		// without a seat pose, and the mount fails. Fall back to the normal
		// driver set so the car stays usable with a drawn weapon.
		if (DriverArmed)
		{
			const SVehicleAnimCollection& Fallback =
				m_vehicle_anims->GetCollection(Car.DriverAnimationType(), Car.UseOldDriverAnimations(), false);
			return Fallback.PlayIdles(V, false);
		}

		return false;
	}

	const MotionID Head = m_anims->m_normal.m_head_idle;

	// A passenger with a drawn personal weapon keeps the torso that
	// UpdateVehicleWeaponTorso owns. Playing the passenger torso idle here
	// would replace it on every seat rebuild (first/third person switch) and
	// leave the default seat animation instead of the weapon one. Only the
	// legs and the head are rebuilt; the weapon torso keeps playing.
	if (Armed)
	{
		return Anims.idles[1].valid() && Head.valid() &&
			PlayMotionByParts(V, Anims.idles[1], false, nullptr, nullptr) &&
			PlayMotionByParts(V, Head, false, nullptr, nullptr);
	}

	// The torso idle is selected per car: "N" is norm_torso_<N>_idle_0 and
	// "N, V" is norm_torso_<N>_idle_<V>. Not every type or variant exists for
	// every actor visual, so try the requested pair, then variant 0 of the
	// same type, then the standing torso idle so the seat pose does not
	// collapse.
	const u16 PassengerType = Car.PassengerAnimationType();
	const u16 PassengerVariant = Car.PassengerAnimationVariant();
	MotionID TorsoIdle = m_vehicle_anims->GetPassengerTorsoIdle(PassengerType, PassengerVariant);
	if (!TorsoIdle.valid() && PassengerVariant != 0)
		TorsoIdle = m_vehicle_anims->GetPassengerTorsoIdle(PassengerType, 0);
	if (!TorsoIdle.valid())
	{
		Car.ReportPassengerAnimMissing(PassengerType, PassengerVariant);
		TorsoIdle = m_anims->m_normal.m_torso_idle;
	}
	return Anims.idles[1].valid() && TorsoIdle.valid() && Head.valid() &&
		PlayMotionByParts(V, Anims.idles[1], false, nullptr, nullptr) &&
		PlayMotionByParts(V, TorsoIdle, false, nullptr, nullptr) &&
		PlayMotionByParts(V, Head, false, nullptr, nullptr);
}

void CActor::UpdateVehicleWeaponTorso(CCar& Car)
{
	IKinematicsAnimated* V = Visual() != nullptr ? Visual()->dcast_PKinematicsAnimated() : nullptr;
	if (V == nullptr || m_anims == nullptr || m_gunner_pose)
	{
		return;
	}

	// The driver with a weapon owns the whole body: PlayVehicleSeatIdle() and
	// steer_Vehicle() play a full-body steering set that already holds the
	// weapon. Layering a standing weapon torso over it would hide the seated
	// legs and make the driver switch away from steering.
	if (Car.IsDriverSeat())
	{
		m_current_vehicle_torso.invalidate();
		m_current_vehicle_torso_blend = nullptr;
		return;
	}

	PIItem Item = inventory().ActiveItem();
	CWeapon* Weapon = Item != nullptr ? Item->cast_weapon() : nullptr;
	if (!Car.PersonalWeaponPoseWanted() || Weapon == nullptr)
	{
		m_current_vehicle_torso.invalidate();
		m_current_vehicle_torso_blend = nullptr;
		return;
	}

	SActorState* State = &m_anims->m_normal;
	const u16 AnimationSlot = Weapon->animation_slot();
	STorsoWpn* TorsoSet = AnimationSlot >= 1 && AnimationSlot <= _total_anim_slots_ ?
		&State->m_torso[AnimationSlot - 1] : &State->m_torso[4];

	// The actor does not walk while seated, so the idle variant is the only
	// relevant moving state.
	constexpr u16 MovingIdx = STorsoWpn::eIdle;

	MotionID Torso;
	switch (Weapon->GetState())
	{
	case CWeapon::eFire:
	case CWeapon::eFire2:
		Torso = Weapon->IsZoomed() ? TorsoSet->attack_zoom : TorsoSet->attack;
		break;
	case CWeapon::eReload:
		if (Weapon->IsTriStateReload())
		{
			switch (Weapon->GetReloadState())
			{
			case CWeapon::eSubstateReloadBegin:
				Torso = TorsoSet->reload;
				break;
			case CWeapon::eSubstateReloadInProcess:
				Torso = TorsoSet->reload_1;
				break;
			case CWeapon::eSubstateReloadEnd:
				Torso = TorsoSet->reload_2;
				break;
			default:
				Torso = TorsoSet->reload;
				break;
			}
		}
		else
		{
			Torso = TorsoSet->reload;
		}
		break;
	case CWeapon::eShowing:
		Torso = TorsoSet->draw;
		break;
	case CWeapon::eHiding:
		Torso = TorsoSet->holster;
		break;
	case CWeapon::eIdle:
	case CWeapon::eSafemodeSwitch:
		if (IsSafemode())
		{
			Torso = TorsoSet->moving_safemode[MovingIdx].valid() ?
				TorsoSet->moving_safemode[MovingIdx] : TorsoSet->moving[MovingIdx];
		}
		else if (Weapon->IsZoomed() && TorsoSet->zoom.valid())
		{
			// The passenger keeps the outside camera while zoomed, so the aim
			// clip replaces the plain seat idle for the same reason it does on
			// foot: the crosshair stays on and the body has to match it.
			Torso = TorsoSet->zoom;
		}
		else
		{
			Torso = TorsoSet->moving[MovingIdx];
		}
		break;
	default:
		Torso = TorsoSet->moving[MovingIdx];
		break;
	}

	if (!Torso.valid())
	{
		Torso = State->m_torso[4].moving[MovingIdx].valid() ?
			State->m_torso[4].moving[MovingIdx] : State->m_torso_idle;
	}
	if (!Torso.valid())
	{
		return;
	}

	// The full-body seat cycle may have replaced the torso partition since the
	// last frame, so only skip when the tracked blend still owns this motion.
	// A closed cycle keeps its playing flag, but its state goes back to free;
	// without that check a stale blend would suppress the weapon torso after a
	// seat rebuild.
	if (Torso == m_current_vehicle_torso && m_current_vehicle_torso_blend != nullptr &&
		m_current_vehicle_torso_blend->playing && m_current_vehicle_torso_blend->motionID == Torso &&
		m_current_vehicle_torso_blend->blend_state() != CBlend::eFREE_SLOT)
	{
		return;
	}

	if (CBlend* Blend = PlayMotionByParts(V, Torso, true, nullptr, nullptr))
	{
		m_current_vehicle_torso = Torso;
		m_current_vehicle_torso_blend = Blend;
	}
}

void CActor::steer_Vehicle(float angle, bool MixIn)
{
	// On a turret the seat steering cycles must not replace the gunner pose.
	if (!VehiclePoseReady || m_gunner_pose || m_vehicle_anim_pause.Paused)
	{
		return;
	}

	CHolderCustom* holder = m_holder;
	if (holder == nullptr)
	{
		return;
	}

	CCar* car = holder->cast_car();
	if (car == nullptr || !car->IsDriverSeat())
	{
		return;
	}

	// With a personal weapon drawn the hands hold the weapon, not the wheel.
	// The armed full-body set still has its own steering cycles, so the driver
	// keeps turning with the weapon instead of freezing in the idle pose.
	const bool WeaponPose = car->PersonalWeaponPoseWanted();
	const u16 anim_type = WeaponPose ? car->DriverGunAnimationType() : car->DriverAnimationType();
	IKinematicsAnimated* ka = Visual()->dcast_PKinematicsAnimated();
	const SVehicleAnimCollection& anims =
		m_vehicle_anims->GetCollection(anim_type, WeaponPose || car->UseOldDriverAnimations());

	if (angle == 0.0f || !car->UsesDriverSteeringAnimation())
	{
		anims.PlayIdles(ka, MixIn);
	}
	else if (angle > 0.0f)
	{
		if (anims.steer_right.valid())
			ka->PlayCycle(anims.steer_right, MixIn);
	}
	else
	{
		if (anims.steer_left.valid())
			ka->PlayCycle(anims.steer_left, MixIn);
	}
}

void CActor::ApplyGunnerPose()
{
	IKinematicsAnimated* V = Visual() != nullptr ? Visual()->dcast_PKinematicsAnimated() : nullptr;
	if (V == nullptr)
	{
		return;
	}

	m_current_legs.invalidate();
	m_current_torso.invalidate();
	m_current_head.invalidate();
	m_current_legs_blend = nullptr;
	m_current_torso_blend = nullptr;
	m_current_jump_blend = nullptr;

	// Always build the standing pose first. The turret cycles listed in
	// gunner_anim are overlays: a torso-only cycle replaces just the torso
	// layer and keeps the standing legs and head, so the gunner stands instead
	// of keeping the driver seat pose.
	if (m_anims != nullptr)
	{
		// Play each layer only when the loaded animation set provides it; a
		// custom actor visual may lack one of the partial cycles.
		if (m_anims->m_normal.legs_idle.valid())
			V->PlayCycle(m_anims->m_normal.legs_idle, false);
		if (m_anims->m_normal.m_torso_idle.valid())
			V->PlayCycle(m_anims->m_normal.m_torso_idle, false);
		if (m_anims->m_normal.m_head_idle.valid())
			V->PlayCycle(m_anims->m_normal.m_head_idle, false);
	}

	if (m_gunner_anim.size() == 0)
	{
		return;
	}

	// gunner_anim is a comma-separated list of cycles. Every cycle closes only
	// its own bone partition, so legs, torso and head can be listed together in
	// any order; a full-body cycle replaces all previously played layers.
	const xr_vector<xr_string> CustomAnims = xr_string(m_gunner_anim.c_str()).Split(',');
	for (const xr_string& Entry : CustomAnims)
	{
		const xr_string Name = Entry.Trim();
		if (Name.empty())
		{
			continue;
		}

		const MotionID Custom = V->ID_Cycle_Safe(Name.c_str());
		if (Custom.valid())
		{
			V->PlayCycle(Custom, false);
		}
		else
		{
			// A typo in gunner_anim must not silently fall back to the standing
			// pose: report the cycle and the vehicle that asked for it.
			CCar* Car = m_holder != nullptr ? m_holder->cast_car() : nullptr;
			Msg("! [%s] gunner animation cycle '%s' from gunner_anim was not found",
				Car != nullptr ? Car->cNameSect_str() : "actor", Name.c_str());
		}
	}
}

void CActor::EnterGunnerPose(LPCSTR AnimName)
{
	m_gunner_pose = true;
	m_gunner_anim = AnimName != nullptr ? AnimName : "";
	SetVehicleLookAngles(0.f, 0.f);
	SetVehicleLookArmYaw(0.f);
	ReapplyVehicleVisual();
}

void CActor::LeaveGunnerPose()
{
	m_gunner_pose = false;
	m_gunner_anim = "";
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
	// A visual change can call this while the actor is sitting in a car.
	// In that case the steering idles and VehicleHeadCallback own the skeleton.
	if (m_bAnimOverride || (m_holder != nullptr && m_holder->cast_car() != nullptr))
		return;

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
				VERIFY(H->animation_slot() <= _total_anim_slots_);
				STorsoWpn* TW = &ST->m_torso[H->animation_slot() - 1];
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

							if (W->cast_weapon_knife() != nullptr)
							{
								switch (W->GetState())
								{
								case CWeapon::eIdle:
									M_torso = TW->moving[moving_idx];
									break;

								case CWeapon::eFire:
									if (is_standing)
										M_torso = M_legs = M_head = TW->all_attack_0;
									else
										M_torso = TW->attack_zoom;
									break;

								case CWeapon::eFire2:
									if (is_standing)
										M_torso = M_legs = M_head = TW->all_attack_1;
									else
										M_torso = TW->fire_idle;
									break;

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
								switch (W->GetState())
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
									if (!R3)
										M_torso = TW->reload;
									else
									{
										CWeapon::EWeaponSubStates sub_st = W->GetReloadState();
										switch (sub_st)
										{
										case CWeapon::eSubstateReloadBegin:
											M_torso = TW->reload;
											break;
										case CWeapon::eSubstateReloadInProcess:
											M_torso = TW->reload_1;
											break;
										case CWeapon::eSubstateReloadEnd:
											M_torso = TW->reload_2;
											break;
										default:
											M_torso = TW->reload;
											break;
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
							if (!M_torso)
								M_torso = ST->m_torso[4].moving[moving_idx];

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
	MotionID mid = Visual()->dcast_PKinematicsAnimated()->ID_Cycle("norm_idle_0");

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
	if (m_current_torso != M_torso)
	{
		if (m_bAnimTorsoPlayed)
			m_current_torso_blend = Visual()->dcast_PKinematicsAnimated()->PlayCycle(M_torso, true, AnimTorsoPlayCallBack, this);
		else
			m_current_torso_blend = Visual()->dcast_PKinematicsAnimated()->PlayCycle(M_torso);

		m_current_torso = M_torso;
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

	if (!m_current_torso_blend)
		return;

	IKinematicsAnimated* skeleton_animated = Visual()->dcast_PKinematicsAnimated();

	CMotionDef				*motion0 = skeleton_animated->LL_GetMotionDef(m_current_torso);
	VERIFY					(motion0);
	if (!(motion0->flags & esmSyncPart))
		return;

	if (!m_current_legs_blend)
		return;

	CMotionDef				*motion1 = skeleton_animated->LL_GetMotionDef(m_current_legs);
	VERIFY					(motion1);
	if (!(motion1->flags & esmSyncPart))
		return;


	m_current_torso_blend->timeCurrent	= m_current_legs_blend->timeCurrent/m_current_legs_blend->timeTotal*m_current_torso_blend->timeTotal;
}
