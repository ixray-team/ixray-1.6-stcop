#pragma once
#include "../xrEngine/CameraDefs.h"
#include "../Include/xrRender/Kinematics.h"
#include "../Include/xrRender/KinematicsAnimated.h"
#include "PlayerHudUtils.h"

class CActor;
class CWeapon;
class CObjectAnimator;
class IKinematics;
struct attachable_hud_item;

enum ECameraRigChannel
{
	crcMotion,
	crcAction,
	crcShot,
	crcMove,
	crcSprint,
	crcCount
};

struct SCameraRigParams
{
	float	blend_in[crcCount]	= { 0.12f, 0.08f, 0.f, 0.15f, 0.1f };
	float	blend_out[crcCount]	= { 0.25f, 0.15f, 0.08f, 0.3f, 0.2f };
	float	fov_stiffness		= 500.f, fov_damping = 45.f;
	float	shot_fov_kick		= 0.f, aim_fov_kick_scale = 0.5f;
	float	walk_fov			= 0.f, walk_fov_speed = 4.f, walk_fov_inertia = 0.35f, walk_fov_damping = 1.f, aim_walk_fov_scale = 0.f;
	Fvector	punch				= { 0.45f, 0.2f, 0.35f };
	float	punch_stiffness		= 220.f, punch_damping = 16.f, punch_hud_scale = 1.f, aim_punch_scale = 0.5f;
	Fvector	kick_pos			= { 0.f, 0.004f, -0.03f };
	Fvector	kick_rot			= { 1.6f, 0.4f, 0.8f };
	float	kick_stiffness		= 320.f, kick_damping = 22.f, aim_kick_scale = 0.3f;
	float	shot_trauma			= 0.04f, hit_trauma = 0.6f, explosion_trauma = 0.9f, trauma_decay = 1.4f;
	float	shake_frequency		= 17.f, shake_hud_scale = 0.35f;
	Fvector	shake_rot			= { 2.f, 2.f, 3.f };
	Fvector	shake_pos			= { 0.008f, 0.008f, 0.004f };
	float	land_min_speed		= 4.f, land_max_speed = 14.f, land_pitch = 2.5f, land_roll = 0.8f, land_height = 0.07f;
	float	land_trauma			= 0.3f, land_hud_scale = 1.6f, land_stiffness = 160.f, land_damping = 12.f;
	float	strafe_roll			= 0.4f, look_roll = 0.12f, roll_max = 3.f, aim_roll_scale = 0.3f, roll_stiffness = 90.f, roll_damping = 16.f;
	float	hud_ik_share		= 0.8f, turn_sway_smooth = 0.05f, aim_reload_blend = 0.25f, left_hand_ik_follow = 0.3f, shot_anim_blend = 0.1f;
	float	inertia_speed		= 1.3f, aim_reload_tail = 0.2f, shot_anim_tail = 0.3f;
	float	hud_inertialization	= 0.f;
	bool	anim_cubic			= true;
	float	aim_reload_motion	= 1.f, shot_anim_variation = 0.f, shot_anim_twist = 0.f, aim_shot_motion = 1.f, idle_fade = 0.f, draw_hide_blend = 0.25f, inertia_damping = 0.55f;
	float	additive_blend_in	= 0.f, additive_blend_out = 0.1f, left_hand_attach_blend = 0.f, left_hand_ik_blend = 0.25f, left_hand_finger_grip = 1.f;
	float	cam_shoot_variation	= 0.f, cam_shoot_speed_variation = 0.f;
	bool	cam_shoot_mirror	= false;
	float	aim_blend_inertia	= 0.f;
	float	sprint_pose_inertia	= 0.08f, safemode_damping = 0.6f, sprint_blend_in = 0.f, sprint_left_grip_range = 0.6f, sprint_left_cancel_return = 0.35f;
	Fvector	aim_reload_hud_offset_pos = { 0.f, 0.f, 0.f };
	Fvector	aim_reload_hud_offset_rot = { 0.f, 0.f, 0.f };
	Fvector	aim_reload_hud_push_pos = { 0.f, 0.f, 0.f };
	Fvector	aim_left_elbow_offset = { 0.f, 0.f, 0.f };
	float	aim_reload_zoom_out	= 0.f, aim_reload_fov_add = 0.f, aim_reload_pose_inertia = 0.15f, aim_reload_pose_inertia_out = 0.05f;
	Fvector	crouch_hud_offset_pos = { 0.f, 0.f, 0.f };
	Fvector	crouch_hud_offset_rot = { 0.f, 0.f, 0.f };
	Fvector	walk_hud_offset_pos = { 0.f, 0.f, 0.f };
	Fvector	walk_hud_offset_rot = { 0.f, 0.f, 0.f };
	Fvector	look_sway_pos		= { 0.004f, 0.003f, 0.002f };
	float	aim_sway_scale		= 0.2f, look_sway_inertia = 0.04f, look_sway_damping = 0.8f;
	Fvector	left_hand_sway_look	= { 0.f, 0.f, 0.f };
	Fvector	left_hand_sway_bob	= { 0.f, 0.f, 0.f };
	Fvector	left_hand_sway_jump	= { 0.f, 0.f, 0.f };
	Fvector	right_hand_sway_look = { 0.f, 0.f, 0.f };
	Fvector	right_hand_sway_jump = { 0.f, 0.f, 0.f };
	Fvector	left_hand_bob_pos	= { 1.f, 1.f, 1.f };
	Fvector	left_hand_bob_rot	= { 1.f, 1.f, 1.f };
	float	left_hand_follow_lag = 0.f, left_hand_follow_turn = 1.f, left_hand_follow_move_rot = 1.f;
	Fvector	left_hand_follow_move = { 1.f, 1.f, 1.f };
	float	hand_sway_inertia	= 0.08f, hand_sway_damping = 0.6f, aim_hand_sway_scale = 1.f;
	Fvector	turn_pivot_look		= { 0.f, 0.f, 0.f };
	float	turn_pivot_max		= 6.f, turn_pivot_inertia = 0.07f, turn_pivot_damping = 0.5f, aim_turn_pivot_scale = 0.3f, turn_pivot_grip_lag = 1.f;
	float	turn_pivot_lift		= 0.f, turn_pivot_lift_pos = 0.f, turn_pivot_lift_max = 0.01f, turn_pivot_lift_inertia = 0.08f, turn_pivot_lift_fall = 1.f, turn_tilt = 0.f, turn_tilt_max = 8.f;
	float	shot_fingers_chance	= 0.f, shot_fingers_delay = 0.2f, shot_fingers_blend = 0.08f, shot_fingers_blend_out = 0.3f, shot_fingers_burst_chance = 0.f, shot_fingers_max_chance = 1.f, shot_fingers_full_chance = 0.f;
	float	empty_shot_fingers	= 0.f, empty_shot_fingers_blend = 0.05f, empty_shot_trigger = 0.f;
	float	crouch_pose_inertia	= 0.25f, crouch_pose_inertia_out = -1.f, crouch_pose_delay = 0.f, walk_pose_delay = 5.f, walk_pose_inertia = 0.6f, walk_pose_inertia_out = 0.12f, carry_pose_damping = 0.8f;
	bool	bobbing				= false;
	float	bob_step_rate		= 1.8f, bob_ref_speed = 4.f, bob_max_weight = 1.5f;
	float	bob_crouch_scale	= 0.6f, bob_aim_scale = 0.15f;
	float	bob_sprint_rate		= 2.6f, bob_sprint_blend = 0.2f;
	Fvector	bob_sprint_cam_pos	= { 0.004f, 0.014f, 0.f };
	Fvector	bob_sprint_cam_rot	= { 0.6f, 0.3f, 0.8f };
	Fvector	bob_sprint_hud_pos	= { 0.018f, 0.012f, 0.005f };
	Fvector	bob_sprint_hud_rot	= { 2.f, 3.f, 5.f };
	float	bob_weight_inertia	= 0.15f, bob_rest_time = 0.1f;
	Fvector	bob_cam_pos			= { 0.003f, 0.012f, 0.f };
	Fvector	bob_cam_rot			= { 0.3f, 0.15f, 0.35f };
	float	bob_cam_hud_scale	= 0.f;
	Fvector	bob_hud_pos			= { 0.01f, 0.007f, 0.003f };
	Fvector	bob_hud_rot			= { 0.8f, 1.2f, 2.f };
	float	bob_hud_figure8		= 0.f, bob_hud_inertia = 0.06f, bob_hud_damping = 0.6f;
};

struct SCameraRigParam
{
	const char*	Group;
	const char*	Key;
	const char*	HudKey;
	float*		Value;
	bool*		Flag;
	u32			Count;
	bool		Degrees;
	float		Speed;
	float		Min = -flt_max;
	float		Max = flt_max;
};

class CCameraRig
{
	struct SLayer
	{
		CObjectAnimator*	anim		= nullptr;
		float				weight		= 0.f;
		ECameraRigChannel	channel		= crcMotion;
		bool				active		= false;
		bool				fade_out	= false;
		bool				hud_affect	= false;
		Fvector				scale_hpb	= { 1.f, 1.f, 1.f };
		Fvector				scale_pos	= { 1.f, 1.f, 1.f };
	};

	struct SSpring
	{
		Fvector				value		= {};
		Fvector				velocity	= {};
	};

	SLayer					Layers[12];
	SSpring					Punch, Kick, KickPos, Land, Roll, Fov, NaturalFov, LookSway, BobHudPos, BobHudHpb;
	Fvector					BobCamPos = {}, BobCamHpb = {};
	float					BobPhase = 0.f, BobWeight = 0.f, BobWeightVelocity = 0.f, BobSpeed = 0.f, BobSpeedVelocity = 0.f, BobSprint = 0.f, BobSprintVelocity = 0.f, BobAirTime = 0.f;
	Fvector					WorldPos = {}, WorldHpb = {}, HudCamPos = {}, HudCamHpb = {}, HudPos = {}, HudHpb = {};
	shared_str				WeaponSect;
	Fvector					WeaponPunch = {}, WeaponKickPos = {}, WeaponKickRot = {};
	float					WeaponTrauma = 0.f;
	float					WeaponFovKick = 0.f;
	float					WalkFov = 0.f, WalkFovVelocity = 0.f, WalkSpeed = 0.f, WalkSpeedVelocity = 0.f;
	float					Trauma = 0.f;
	Fvector					LookRate = {};
	float					LookAim = 0.f;
	u32						LookFrame = u32(-1);
	u32						UpdateFrame = u32(-1);
	bool					FovValid = false;

	void					FadeChannel		(ECameraRigChannel channel);
	void					UpdateLayers	(float dt, Fvector& pos, Fvector& hpb, Fvector& hud_pos, Fvector& hud_hpb);
	void					UpdateLookSway	(const attachable_hud_item* item);
	void					UpdateBobbing	(CActor* actor, const attachable_hud_item* item, float aim, float dt);
	float					UpdateWalkFov	(CActor* actor, const attachable_hud_item* item, float aim, float dt);

public:
							~CCameraRig		();

	static bool				Enabled			();
	static bool				BobbingEnabled	();
	static void				Reload			();
	static void				ReloadGroup		(const char* group);
	static const SCameraRigParams& Params	();
	static const SCameraRigParam* ParamList	(u32& count);
	static const SCameraRigParam* FindHudParam(const char* hud_key);
	static void				LoadParams		(SCameraRigParams& Params, const shared_str& Sect);
	static float*			Field			(SCameraRigParams& Params, const char* Key, u32& Count);
	static float			HudIkShare		();
	static float			TurnSwaySmooth	();
	static float			MassSpeed		(float mass);
	static float			HudInertialization();
	static bool				AnimCubic		();
	static bool				SpringSway		(Fvector& value, Fvector& velocity, const Fvector& target, float half_life, float damping);
	static float			LookHalfLife	(const attachable_hud_item* item);
	static float			LookDamping		(const attachable_hud_item* item);

	bool					PlayAnim		(const char* name, ECameraRigChannel channel, float speed, bool hud_affect, const Fvector& scale_hpb = { 1.f, 1.f, 1.f }, const Fvector& scale_pos = { 1.f, 1.f, 1.f });
	void					StopChannel		(ECameraRigChannel channel);
	void					SeekChannel		(ECameraRigChannel channel, float progress);
	void					PreviewAnim		(const char* name, ECameraRigChannel channel, float time, float speed);
	void					ResetWeaponCache();
	void					OnShot			(CWeapon* weapon);
	void					OnHit			(float power);
	void					OnExplosion		(float power);
	void					OnLand			(float speed);
	void					Update			(CActor* actor, float fov);
	float					GetNaturalFov	() const;
	void					Apply			(SCamEffectorInfo& world, SCamEffectorInfo& hud);
	void					ApplyHud		(Fmatrix& trans, const attachable_hud_item* item);
	const Fvector&			LookSwayOffset	() const { return LookSway.value; }
};
