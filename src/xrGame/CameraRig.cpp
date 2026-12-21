#include "StdAfx.h"
#include "CameraRig.h"
#include "Actor.h"
#include "Weapon.h"
#include "Inventory.h"
#include "CharacterPhysicsSupport.h"
#include "PHMovementControl.h"
#include "Level.h"
#include "player_hud.h"
#include "../xrEngine/CameraBase.h"
#include "../xrEngine/ObjectAnimator.h"
#include "../Include/xrRender/Kinematics.h"
#include "PlayerHudUtils.h"
#include "HudItem.h"
#include "ActorEffector.h"
#include "InertionData.h"
#include "WeaponBinoculars.h"
#include "WeaponPistol.h"
#include "../xrEngine/motion.h"

static SCameraRigParams	g_rig;
static int				g_rig_enabled = -1;
int						g_camera_rig = -1;

static const SCameraRigParam g_rig_params[] =
{
	{ "Arms and IK", "hud_ik_share", nullptr, &g_rig.hud_ik_share, nullptr, 1, false, 0.01f },
	{ "Arms and IK", "left_hand_ik_follow", nullptr, &g_rig.left_hand_ik_follow, nullptr, 1, false, 0.005f },
	{ "Arms and IK", "left_hand_ik_blend", "left_hand_ik_blend", &g_rig.left_hand_ik_blend, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Arms and IK", "left_hand_finger_grip", "left_hand_finger_grip", &g_rig.left_hand_finger_grip, nullptr, 1, false, 0.01f, 0.f, 1.f },
	{ "Arms and IK", "left_hand_attach_blend", "left_hand_attach_blend", &g_rig.left_hand_attach_blend, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Arms and IK", "aim_left_elbow_offset", "aim_left_elbow_offset", &g_rig.aim_left_elbow_offset.x, nullptr, 3, false, 0.001f },

	{ "Inertia and sway", "turn_sway_smooth", nullptr, &g_rig.turn_sway_smooth, nullptr, 1, false, 0.002f },
	{ "Inertia and sway", "inertia_speed", nullptr, &g_rig.inertia_speed, nullptr, 1, false, 0.01f },
	{ "Inertia and sway", "inertia_damping", "inertia_damping", &g_rig.inertia_damping, nullptr, 1, false, 0.01f },
	{ "Inertia and sway", "look_sway_pos", "look_sway_pos", &g_rig.look_sway_pos.x, nullptr, 3, false, 0.0005f },
	{ "Inertia and sway", "aim_sway_scale", "aim_sway_scale", &g_rig.aim_sway_scale, nullptr, 1, false, 0.01f, 0.f, flt_max },
	{ "Inertia and sway", "look_sway_inertia", "look_sway_inertia", &g_rig.look_sway_inertia, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Inertia and sway", "look_sway_damping", "look_sway_damping", &g_rig.look_sway_damping, nullptr, 1, false, 0.01f, 0.f, flt_max },

	{ "Animation transitions", "hud_inertialization", nullptr, &g_rig.hud_inertialization, nullptr, 1, false, 0.005f },
	{ "Animation transitions", "anim_cubic", nullptr, nullptr, &g_rig.anim_cubic, 0, false, 0.f },
	{ "Animation transitions", "idle_fade", "idle_fade", &g_rig.idle_fade, nullptr, 1, false, 0.005f },
	{ "Animation transitions", "draw_hide_blend", "draw_hide_blend", &g_rig.draw_hide_blend, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Animation transitions", "additive_blend_in", "additive_blend_in", &g_rig.additive_blend_in, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Animation transitions", "additive_blend_out", "additive_blend_out", &g_rig.additive_blend_out, nullptr, 1, false, 0.005f, 0.01f, flt_max },
	{ "Animation transitions", "aim_blend_inertia", "aim_blend_inertia", &g_rig.aim_blend_inertia, nullptr, 1, false, 0.005f, 0.f, flt_max },

	{ "Sprint and safemode", "sprint_pose_inertia", "sprint_pose_inertia", &g_rig.sprint_pose_inertia, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Sprint and safemode", "sprint_blend_in", "sprint_blend_in", &g_rig.sprint_blend_in, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Sprint and safemode", "sprint_left_grip_range", "sprint_left_grip_range", &g_rig.sprint_left_grip_range, nullptr, 1, false, 0.01f, 0.f, flt_max },
	{ "Sprint and safemode", "sprint_left_cancel_return", "sprint_left_cancel_return", &g_rig.sprint_left_cancel_return, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Sprint and safemode", "safemode_damping", "safemode_damping", &g_rig.safemode_damping, nullptr, 1, false, 0.01f },

	{ "Aim reload", "aim_reload_motion", "aim_reload_motion", &g_rig.aim_reload_motion, nullptr, 1, false, 0.01f },
	{ "Aim reload", "aim_reload_blend", nullptr, &g_rig.aim_reload_blend, nullptr, 1, false, 0.005f },
	{ "Aim reload", "aim_reload_tail", nullptr, &g_rig.aim_reload_tail, nullptr, 1, false, 0.005f },
	{ "Aim reload", "aim_reload_hud_offset_pos", "aim_reload_hud_offset_pos", &g_rig.aim_reload_hud_offset_pos.x, nullptr, 3, false, 0.0005f },
	{ "Aim reload", "aim_reload_hud_offset_rot", "aim_reload_hud_offset_rot", &g_rig.aim_reload_hud_offset_rot.x, nullptr, 3, false, 0.05f },
	{ "Aim reload", "aim_reload_zoom_out", "aim_reload_zoom_out", &g_rig.aim_reload_zoom_out, nullptr, 1, false, 0.01f, 0.f, 1.f },
	{ "Aim reload", "aim_reload_fov_add", "aim_reload_fov_add", &g_rig.aim_reload_fov_add, nullptr, 1, false, 0.1f, 0.f, flt_max },
	{ "Aim reload", "aim_reload_pose_inertia", "aim_reload_pose_inertia", &g_rig.aim_reload_pose_inertia, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Aim reload", "aim_reload_pose_inertia_out", "aim_reload_pose_inertia_out", &g_rig.aim_reload_pose_inertia_out, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Aim reload", "aim_reload_hud_push_pos", "aim_reload_hud_push_pos", &g_rig.aim_reload_hud_push_pos.x, nullptr, 3, false, 0.0005f },

	{ "Hand sway", "left_hand_sway_look", "left_hand_sway_look", &g_rig.left_hand_sway_look.x, nullptr, 3, false, 0.05f },
	{ "Hand sway", "left_hand_sway_bob", "left_hand_sway_bob", &g_rig.left_hand_sway_bob.x, nullptr, 3, false, 0.05f },
	{ "Hand sway", "left_hand_sway_jump", "left_hand_sway_jump", &g_rig.left_hand_sway_jump.x, nullptr, 3, false, 0.1f },
	{ "Hand sway", "right_hand_sway_look", "right_hand_sway_look", &g_rig.right_hand_sway_look.x, nullptr, 3, false, 0.05f },
	{ "Hand sway", "right_hand_sway_jump", "right_hand_sway_jump", &g_rig.right_hand_sway_jump.x, nullptr, 3, false, 0.1f },
	{ "Hand sway", "left_hand_follow_lag", "left_hand_follow_lag", &g_rig.left_hand_follow_lag, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Hand sway", "left_hand_follow_turn", "left_hand_follow_turn", &g_rig.left_hand_follow_turn, nullptr, 1, false, 0.01f, 0.f, 1.f },
	{ "Hand sway", "left_hand_follow_move", "left_hand_follow_move", &g_rig.left_hand_follow_move.x, nullptr, 3, false, 0.01f },
	{ "Hand sway", "left_hand_follow_move_rot", "left_hand_follow_move_rot", &g_rig.left_hand_follow_move_rot, nullptr, 1, false, 0.01f, 0.f, 1.f },
	{ "Hand sway", "left_hand_bob_pos", "left_hand_bob_pos", &g_rig.left_hand_bob_pos.x, nullptr, 3, false, 0.01f },
	{ "Hand sway", "left_hand_bob_rot", "left_hand_bob_rot", &g_rig.left_hand_bob_rot.x, nullptr, 3, false, 0.01f },
	{ "Hand sway", "hand_sway_inertia", "hand_sway_inertia", &g_rig.hand_sway_inertia, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Hand sway", "hand_sway_damping", "hand_sway_damping", &g_rig.hand_sway_damping, nullptr, 1, false, 0.01f, 0.f, flt_max },
	{ "Hand sway", "aim_hand_sway_scale", "aim_hand_sway_scale", &g_rig.aim_hand_sway_scale, nullptr, 1, false, 0.01f, 0.f, flt_max },

	{ "Weapon turn", "turn_pivot_look", "turn_pivot_look", &g_rig.turn_pivot_look.x, nullptr, 3, false, 0.05f },
	{ "Weapon turn", "turn_pivot_max", "turn_pivot_max", &g_rig.turn_pivot_max, nullptr, 1, false, 0.05f, 0.f, flt_max },
	{ "Weapon turn", "turn_pivot_inertia", "turn_pivot_inertia", &g_rig.turn_pivot_inertia, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Weapon turn", "turn_pivot_damping", "turn_pivot_damping", &g_rig.turn_pivot_damping, nullptr, 1, false, 0.01f, 0.f, flt_max },
	{ "Weapon turn", "aim_turn_pivot_scale", "aim_turn_pivot_scale", &g_rig.aim_turn_pivot_scale, nullptr, 1, false, 0.01f, 0.f, flt_max },
	{ "Weapon turn", "turn_pivot_grip_lag", "turn_pivot_grip_lag", &g_rig.turn_pivot_grip_lag, nullptr, 1, false, 0.01f, 0.f, 1.f },
	{ "Weapon turn", "turn_pivot_lift", "turn_pivot_lift", &g_rig.turn_pivot_lift, nullptr, 1, false, 0.05f },
	{ "Weapon turn", "turn_pivot_lift_pos", "turn_pivot_lift_pos", &g_rig.turn_pivot_lift_pos, nullptr, 1, false, 0.0005f },
	{ "Weapon turn", "turn_pivot_lift_max", "turn_pivot_lift_max", &g_rig.turn_pivot_lift_max, nullptr, 1, false, 0.0005f, 0.f, flt_max },
	{ "Weapon turn", "turn_pivot_lift_inertia", "turn_pivot_lift_inertia", &g_rig.turn_pivot_lift_inertia, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Weapon turn", "turn_pivot_lift_fall", "turn_pivot_lift_fall", &g_rig.turn_pivot_lift_fall, nullptr, 1, false, 0.05f, 1.f, flt_max },
	{ "Weapon turn", "turn_tilt", "turn_tilt", &g_rig.turn_tilt, nullptr, 1, false, 0.05f },
	{ "Weapon turn", "turn_tilt_max", "turn_tilt_max", &g_rig.turn_tilt_max, nullptr, 1, false, 0.05f, 0.f, flt_max },

	{ "Shot fingers", "shot_fingers_chance", nullptr, &g_rig.shot_fingers_chance, nullptr, 1, false, 0.01f },
	{ "Shot fingers", "shot_fingers_delay", nullptr, &g_rig.shot_fingers_delay, nullptr, 1, false, 0.005f },
	{ "Shot fingers", "shot_fingers_blend", nullptr, &g_rig.shot_fingers_blend, nullptr, 1, false, 0.005f },
	{ "Shot fingers", "shot_fingers_blend_out", nullptr, &g_rig.shot_fingers_blend_out, nullptr, 1, false, 0.005f },
	{ "Shot fingers", "shot_fingers_burst_chance", nullptr, &g_rig.shot_fingers_burst_chance, nullptr, 1, false, 0.005f },
	{ "Shot fingers", "shot_fingers_max_chance", nullptr, &g_rig.shot_fingers_max_chance, nullptr, 1, false, 0.01f },
	{ "Shot fingers", "shot_fingers_full_chance", nullptr, &g_rig.shot_fingers_full_chance, nullptr, 1, false, 0.01f },
	{ "Shot fingers", "empty_shot_fingers", nullptr, &g_rig.empty_shot_fingers, nullptr, 1, false, 0.01f, 0.f, 1.f },
	{ "Shot fingers", "empty_shot_fingers_blend", nullptr, &g_rig.empty_shot_fingers_blend, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Shot fingers", "empty_shot_trigger", nullptr, &g_rig.empty_shot_trigger, nullptr, 1, false, 0.01f, 0.f, 1.f },

	{ "Carry pose", "crouch_hud_offset_pos", "crouch_hud_offset_pos", &g_rig.crouch_hud_offset_pos.x, nullptr, 3, false, 0.0005f },
	{ "Carry pose", "crouch_hud_offset_rot", "crouch_hud_offset_rot", &g_rig.crouch_hud_offset_rot.x, nullptr, 3, false, 0.05f },
	{ "Carry pose", "crouch_pose_inertia", "crouch_pose_inertia", &g_rig.crouch_pose_inertia, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Carry pose", "crouch_pose_inertia_out", "crouch_pose_inertia_out", &g_rig.crouch_pose_inertia_out, nullptr, 1, false, 0.005f },
	{ "Carry pose", "crouch_pose_delay", "crouch_pose_delay", &g_rig.crouch_pose_delay, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Carry pose", "walk_hud_offset_pos", "walk_hud_offset_pos", &g_rig.walk_hud_offset_pos.x, nullptr, 3, false, 0.0005f },
	{ "Carry pose", "walk_hud_offset_rot", "walk_hud_offset_rot", &g_rig.walk_hud_offset_rot.x, nullptr, 3, false, 0.05f },
	{ "Carry pose", "walk_pose_delay", "walk_pose_delay", &g_rig.walk_pose_delay, nullptr, 1, false, 0.05f, 0.f, flt_max },
	{ "Carry pose", "walk_pose_inertia", "walk_pose_inertia", &g_rig.walk_pose_inertia, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Carry pose", "walk_pose_inertia_out", "walk_pose_inertia_out", &g_rig.walk_pose_inertia_out, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Carry pose", "carry_pose_damping", "carry_pose_damping", &g_rig.carry_pose_damping, nullptr, 1, false, 0.01f, 0.f, flt_max },

	{ "Shot animation", "shot_anim_variation", "shot_anim_variation", &g_rig.shot_anim_variation, nullptr, 1, false, 0.01f },
	{ "Shot animation", "shot_anim_twist", "shot_anim_twist", &g_rig.shot_anim_twist, nullptr, 1, false, 0.01f },
	{ "Shot animation", "shot_anim_blend", nullptr, &g_rig.shot_anim_blend, nullptr, 1, false, 0.005f },
	{ "Shot animation", "shot_anim_tail", nullptr, &g_rig.shot_anim_tail, nullptr, 1, false, 0.005f },
	{ "Shot animation", "aim_shot_motion", "aim_shot_motion", &g_rig.aim_shot_motion, nullptr, 1, false, 0.01f },

	{ "Walk FOV", "walk_fov", "walk_fov", &g_rig.walk_fov, nullptr, 1, false, 0.05f },
	{ "Walk FOV", "walk_fov_speed", "walk_fov_speed", &g_rig.walk_fov_speed, nullptr, 1, false, 0.05f, 0.1f, flt_max },
	{ "Walk FOV", "walk_fov_inertia", "walk_fov_inertia", &g_rig.walk_fov_inertia, nullptr, 1, false, 0.005f, 0.f, flt_max },
	{ "Walk FOV", "walk_fov_damping", "walk_fov_damping", &g_rig.walk_fov_damping, nullptr, 1, false, 0.01f, 0.f, flt_max },
	{ "Walk FOV", "aim_walk_fov_scale", "aim_walk_fov_scale", &g_rig.aim_walk_fov_scale, nullptr, 1, false, 0.01f, 0.f, 1.f },

	{ "Shot camera", "cam_shoot_variation", "cam_shoot_variation", &g_rig.cam_shoot_variation, nullptr, 1, false, 0.01f },
	{ "Shot camera", "cam_shoot_mirror", "cam_shoot_mirror", nullptr, &g_rig.cam_shoot_mirror, 0, false, 0.f },
	{ "Shot camera", "cam_shoot_speed_variation", "cam_shoot_speed_variation", &g_rig.cam_shoot_speed_variation, nullptr, 1, false, 0.005f },
	{ "Shot camera", "shot_fov_kick", "rig_fov_kick", &g_rig.shot_fov_kick, nullptr, 1, false, 0.05f },
	{ "Shot camera", "aim_fov_kick_scale", nullptr, &g_rig.aim_fov_kick_scale, nullptr, 1, false, 0.01f },
	{ "Shot camera", "fov_stiffness", nullptr, &g_rig.fov_stiffness, nullptr, 1, false, 1.f },
	{ "Shot camera", "fov_damping", nullptr, &g_rig.fov_damping, nullptr, 1, false, 0.1f },

	{ "Camera layers", "motion_blend_in", nullptr, &g_rig.blend_in[crcMotion], nullptr, 1, false, 0.005f },
	{ "Camera layers", "motion_blend_out", nullptr, &g_rig.blend_out[crcMotion], nullptr, 1, false, 0.005f },
	{ "Camera layers", "action_blend_in", nullptr, &g_rig.blend_in[crcAction], nullptr, 1, false, 0.005f },
	{ "Camera layers", "action_blend_out", nullptr, &g_rig.blend_out[crcAction], nullptr, 1, false, 0.005f },
	{ "Camera layers", "shot_blend_in", nullptr, &g_rig.blend_in[crcShot], nullptr, 1, false, 0.005f },
	{ "Camera layers", "shot_blend_out", nullptr, &g_rig.blend_out[crcShot], nullptr, 1, false, 0.005f },
	{ "Camera layers", "move_blend_in", nullptr, &g_rig.blend_in[crcMove], nullptr, 1, false, 0.005f },
	{ "Camera layers", "move_blend_out", nullptr, &g_rig.blend_out[crcMove], nullptr, 1, false, 0.005f },
	{ "Camera layers", "sprint_blend_in", nullptr, &g_rig.blend_in[crcSprint], nullptr, 1, false, 0.005f },
	{ "Camera layers", "sprint_blend_out", nullptr, &g_rig.blend_out[crcSprint], nullptr, 1, false, 0.005f },

	{ "Punch", "punch", "rig_punch", &g_rig.punch.x, nullptr, 3, true, 0.01f },
	{ "Punch", "punch_stiffness", nullptr, &g_rig.punch_stiffness, nullptr, 1, false, 1.f },
	{ "Punch", "punch_damping", nullptr, &g_rig.punch_damping, nullptr, 1, false, 0.1f },
	{ "Punch", "punch_hud_scale", nullptr, &g_rig.punch_hud_scale, nullptr, 1, false, 0.01f },
	{ "Punch", "aim_punch_scale", nullptr, &g_rig.aim_punch_scale, nullptr, 1, false, 0.01f },

	{ "Kick", "kick_pos", "rig_kick_pos", &g_rig.kick_pos.x, nullptr, 3, false, 0.0005f },
	{ "Kick", "kick_rot", "rig_kick_rot", &g_rig.kick_rot.x, nullptr, 3, true, 0.01f },
	{ "Kick", "kick_stiffness", nullptr, &g_rig.kick_stiffness, nullptr, 1, false, 1.f },
	{ "Kick", "kick_damping", nullptr, &g_rig.kick_damping, nullptr, 1, false, 0.1f },
	{ "Kick", "aim_kick_scale", nullptr, &g_rig.aim_kick_scale, nullptr, 1, false, 0.01f },

	{ "Shake", "shot_trauma", "rig_shot_trauma", &g_rig.shot_trauma, nullptr, 1, false, 0.005f },
	{ "Shake", "hit_trauma", nullptr, &g_rig.hit_trauma, nullptr, 1, false, 0.01f },
	{ "Shake", "explosion_trauma", nullptr, &g_rig.explosion_trauma, nullptr, 1, false, 0.01f },
	{ "Shake", "trauma_decay", nullptr, &g_rig.trauma_decay, nullptr, 1, false, 0.01f },
	{ "Shake", "shake_frequency", nullptr, &g_rig.shake_frequency, nullptr, 1, false, 0.1f },
	{ "Shake", "shake_hud_scale", nullptr, &g_rig.shake_hud_scale, nullptr, 1, false, 0.01f },
	{ "Shake", "shake_rot", nullptr, &g_rig.shake_rot.x, nullptr, 3, true, 0.01f },
	{ "Shake", "shake_pos", nullptr, &g_rig.shake_pos.x, nullptr, 3, false, 0.0005f },

	{ "Landing", "land_min_speed", nullptr, &g_rig.land_min_speed, nullptr, 1, false, 0.05f },
	{ "Landing", "land_max_speed", nullptr, &g_rig.land_max_speed, nullptr, 1, false, 0.05f },
	{ "Landing", "land_pitch", nullptr, &g_rig.land_pitch, nullptr, 1, true, 0.01f },
	{ "Landing", "land_roll", nullptr, &g_rig.land_roll, nullptr, 1, true, 0.01f },
	{ "Landing", "land_height", nullptr, &g_rig.land_height, nullptr, 1, false, 0.001f },
	{ "Landing", "land_trauma", nullptr, &g_rig.land_trauma, nullptr, 1, false, 0.01f },
	{ "Landing", "land_hud_scale", nullptr, &g_rig.land_hud_scale, nullptr, 1, false, 0.01f },
	{ "Landing", "land_stiffness", nullptr, &g_rig.land_stiffness, nullptr, 1, false, 1.f },
	{ "Landing", "land_damping", nullptr, &g_rig.land_damping, nullptr, 1, false, 0.1f },

	{ "Roll", "strafe_roll", nullptr, &g_rig.strafe_roll, nullptr, 1, true, 0.005f },
	{ "Roll", "look_roll", nullptr, &g_rig.look_roll, nullptr, 1, true, 0.005f },
	{ "Roll", "roll_max", nullptr, &g_rig.roll_max, nullptr, 1, true, 0.01f },
	{ "Roll", "aim_roll_scale", nullptr, &g_rig.aim_roll_scale, nullptr, 1, false, 0.01f },
	{ "Roll", "roll_stiffness", nullptr, &g_rig.roll_stiffness, nullptr, 1, false, 1.f },
	{ "Roll", "roll_damping", nullptr, &g_rig.roll_damping, nullptr, 1, false, 0.1f },

	{ "Bobbing", "bobbing", nullptr, nullptr, &g_rig.bobbing, 0, false, 0.f },
	{ "Bobbing", "bob_step_rate", nullptr, &g_rig.bob_step_rate, nullptr, 1, false, 0.01f },
	{ "Bobbing", "bob_ref_speed", nullptr, &g_rig.bob_ref_speed, nullptr, 1, false, 0.05f },
	{ "Bobbing", "bob_max_weight", nullptr, &g_rig.bob_max_weight, nullptr, 1, false, 0.01f },
	{ "Bobbing", "bob_sprint_rate", nullptr, &g_rig.bob_sprint_rate, nullptr, 1, false, 0.01f },
	{ "Bobbing", "bob_sprint_blend", nullptr, &g_rig.bob_sprint_blend, nullptr, 1, false, 0.005f },
	{ "Bobbing", "bob_sprint_cam_pos", nullptr, &g_rig.bob_sprint_cam_pos.x, nullptr, 3, false, 0.0005f },
	{ "Bobbing", "bob_sprint_cam_rot", nullptr, &g_rig.bob_sprint_cam_rot.x, nullptr, 3, true, 0.01f },
	{ "Bobbing", "bob_sprint_hud_pos", nullptr, &g_rig.bob_sprint_hud_pos.x, nullptr, 3, false, 0.0005f },
	{ "Bobbing", "bob_sprint_hud_rot", nullptr, &g_rig.bob_sprint_hud_rot.x, nullptr, 3, true, 0.01f },
	{ "Bobbing", "bob_crouch_scale", nullptr, &g_rig.bob_crouch_scale, nullptr, 1, false, 0.01f },
	{ "Bobbing", "bob_aim_scale", nullptr, &g_rig.bob_aim_scale, nullptr, 1, false, 0.01f },
	{ "Bobbing", "bob_weight_inertia", nullptr, &g_rig.bob_weight_inertia, nullptr, 1, false, 0.005f },
	{ "Bobbing", "bob_rest_time", nullptr, &g_rig.bob_rest_time, nullptr, 1, false, 0.005f },
	{ "Bobbing", "bob_cam_pos", nullptr, &g_rig.bob_cam_pos.x, nullptr, 3, false, 0.0005f },
	{ "Bobbing", "bob_cam_rot", nullptr, &g_rig.bob_cam_rot.x, nullptr, 3, true, 0.01f },
	{ "Bobbing", "bob_cam_hud_scale", nullptr, &g_rig.bob_cam_hud_scale, nullptr, 1, false, 0.01f },
	{ "Bobbing", "bob_hud_pos", nullptr, &g_rig.bob_hud_pos.x, nullptr, 3, false, 0.0005f },
	{ "Bobbing", "bob_hud_rot", nullptr, &g_rig.bob_hud_rot.x, nullptr, 3, true, 0.01f },
	{ "Bobbing", "bob_hud_figure8", nullptr, &g_rig.bob_hud_figure8, nullptr, 1, false, 0.01f },
	{ "Bobbing", "bob_hud_inertia", nullptr, &g_rig.bob_hud_inertia, nullptr, 1, false, 0.005f },
	{ "Bobbing", "bob_hud_damping", nullptr, &g_rig.bob_hud_damping, nullptr, 1, false, 0.01f },
};

extern float g_bobbing_factor;

static void* rig_field(SCameraRigParams& Params, const SCameraRigParam& It)
{
	const char* Field = It.Flag != nullptr ? (const char*)It.Flag : (const char*)It.Value;
	return (char*)&Params + (Field - (const char*)&g_rig);
}

static void rig_read_param(SCameraRigParams& Params, const SCameraRigParam& It, const char* Sect, const char* Key)
{
	void* Field = rig_field(Params, It);
	if (It.Flag != nullptr)
	{
		*(bool*)Field = pSettings->r_bool(Sect, Key);
	}
	else if (It.Count == 3)
	{
		*(Fvector*)Field = pSettings->r_fvector3(Sect, Key);
	}
	else
	{
		*(float*)Field = std::clamp(pSettings->r_float(Sect, Key), It.Min, It.Max);
	}
}

static void rig_load_param(const SCameraRigParam& it)
{
	static SCameraRigParams defaults;
	std::memcpy(rig_field(g_rig, it), rig_field(defaults, it), it.Flag != nullptr ? sizeof(bool) : sizeof(float) * it.Count);

	if (pSettings->line_exist("camera_rig", it.Key))
	{
		rig_read_param(g_rig, it, "camera_rig", it.Key);
	}

	for (u32 i = 0; it.Degrees && i < it.Count; i++)
	{
		it.Value[i] = deg2rad(it.Value[i]);
	}
}

void CCameraRig::Reload()
{
	g_rig = {};
	g_rig_enabled = 0;

	if (!pSettings->section_exist("camera_rig"))
	{
		return;
	}

	for (const SCameraRigParam& it : g_rig_params)
	{
		rig_load_param(it);
	}

	g_rig_enabled = pSettings->read_if_exists<bool>("camera_rig", "enabled", true);
}

void CCameraRig::ReloadGroup(const char* group)
{
	if (!pSettings->section_exist("camera_rig"))
	{
		return;
	}

	for (const SCameraRigParam& it : g_rig_params)
	{
		if (xr_strcmp(it.Group, group) == 0)
		{
			rig_load_param(it);
		}
	}
}

bool CCameraRig::Enabled()
{
	if (g_rig_enabled < 0)
	{
		Reload();
	}

	return g_camera_rig < 0 ? !!g_rig_enabled : !!g_camera_rig;
}

bool CCameraRig::BobbingEnabled()
{
	return Enabled() && g_rig.bobbing;
}

const SCameraRigParams& CCameraRig::Params()
{
	Enabled();
	return g_rig;
}

const SCameraRigParam* CCameraRig::ParamList(u32& count)
{
	count = u32(std::size(g_rig_params));
	return g_rig_params;
}

const SCameraRigParam* CCameraRig::FindHudParam(const char* hud_key)
{
	for (const SCameraRigParam& it : g_rig_params)
	{
		if (it.HudKey != nullptr && xr_strcmp(it.HudKey, hud_key) == 0)
		{
			return &it;
		}
	}

	return nullptr;
}

void CCameraRig::LoadParams(SCameraRigParams& Params, const shared_str& Sect)
{
	Params = CCameraRig::Params();
	for (const SCameraRigParam& It : g_rig_params)
	{
		if (It.HudKey != nullptr && xr_strcmp(It.HudKey, It.Key) == 0 && pSettings->line_exist(Sect, It.HudKey))
		{
			rig_read_param(Params, It, Sect.c_str(), It.HudKey);
		}
	}
}

float* CCameraRig::Field(SCameraRigParams& Params, const char* Key, u32& Count)
{
	const SCameraRigParam* It = FindHudParam(Key);
	Count = It != nullptr && It->Flag == nullptr ? It->Count : 0;
	return Count != 0 ? (float*)rig_field(Params, *It) : nullptr;
}

void CCameraRig::ResetWeaponCache()
{
	WeaponSect = nullptr;
}

CCameraRig::~CCameraRig()
{
	for (SLayer& layer : Layers)
	{
		xr_delete(layer.anim);
	}
}

void CCameraRig::FadeChannel(ECameraRigChannel channel)
{
	for (SLayer& layer : Layers)
	{
		if (layer.active && layer.channel == channel)
		{
			layer.fade_out = true;
		}
	}
}

void CCameraRig::StopChannel(ECameraRigChannel channel)
{
	FadeChannel(channel);
}

void CCameraRig::SeekChannel(ECameraRigChannel channel, float progress)
{
	for (SLayer& layer : Layers)
	{
		if (layer.anim == nullptr || !layer.active || layer.fade_out || layer.channel != channel)
		{
			continue;
		}

		const SAnimParams& params = layer.anim->anim_param();
		layer.anim->SetTime(params.min_t + std::clamp(progress, 0.f, 1.f) * (params.max_t - params.min_t));
	}
}

void CCameraRig::PreviewAnim(const char* name, ECameraRigChannel channel, float time, float speed)
{
	const auto find = [&]() -> SLayer*
	{
		SLayer* found = nullptr;
		for (SLayer& it : Layers)
		{
			if (it.anim == nullptr || it.channel != channel || xr_strcmp(it.anim->Name(), name) != 0)
			{
				continue;
			}

			if (found == nullptr || it.active && (!found->active || found->fade_out))
			{
				found = &it;
			}
		}

		return found;
	};

	SLayer* layer = find();
	if (layer == nullptr)
	{
		if (!PlayAnim(name, channel, speed, false))
		{
			return;
		}

		layer = find();
		if (layer == nullptr)
		{
			return;
		}
	}

	const SAnimParams& params = layer->anim->anim_param();
	if (time >= params.max_t - EPS_L)
	{
		if (layer->active)
		{
			layer->fade_out = true;
		}

		return;
	}

	if (!layer->active)
	{
		layer->active = true;
		layer->hud_affect = false;
		layer->scale_hpb.set(1.f, 1.f, 1.f);
		layer->scale_pos.set(1.f, 1.f, 1.f);
		layer->weight = g_rig.blend_in[channel] > 0.f ? 0.f : 1.f;
	}

	layer->anim->Speed() = speed;
	layer->anim->SetTime(std::max(time, params.min_t));
	layer->fade_out = false;
}

bool CCameraRig::PlayAnim(const char* name, ECameraRigChannel channel, float speed, bool hud_affect, const Fvector& scale_hpb, const Fvector& scale_pos)
{
	string_path path;
	if (!Enabled() || name == nullptr || !FS.exist(path, "$game_anims$", name))
	{
		return false;
	}

	for (const SLayer& layer : Layers)
	{
		if (channel == crcMove && layer.active && !layer.fade_out && layer.channel == channel && xr_strcmp(layer.anim->Name(), name) == 0)
		{
			return true;
		}
	}

	if (channel != crcShot)
	{
		FadeChannel(channel);
	}

	SLayer* slot = &Layers[0];
	for (SLayer& layer : Layers)
	{
		if (!layer.active)
		{
			slot = &layer;
			break;
		}

		if (layer.weight < slot->weight)
		{
			slot = &layer;
		}
	}

	if (slot->anim == nullptr)
	{
		slot->anim = new CObjectAnimator();
	}

	slot->anim->Load(name);
	slot->anim->Play(false);
	slot->anim->Speed() = speed;
	slot->channel = channel;
	slot->hud_affect = hud_affect;
	slot->scale_hpb = scale_hpb;
	slot->scale_pos = scale_pos;
	slot->active = true;
	slot->fade_out = false;
	slot->weight = g_rig.blend_in[channel] > 0.f ? 0.f : 1.f;
	return true;
}

void CCameraRig::OnHit(float power)
{
	Trauma = std::clamp(Trauma + power * g_rig.hit_trauma, 0.f, 1.f);
}

void CCameraRig::OnExplosion(float power)
{
	Trauma = std::clamp(Trauma + power * g_rig.explosion_trauma, 0.f, 1.f);
}

void CCameraRig::OnShot(CWeapon* weapon)
{
	if (!Enabled() || weapon == nullptr)
	{
		return;
	}

	const shared_str& sect = weapon->HudSection();
	if (WeaponSect != sect)
	{
		WeaponSect = sect;
		WeaponPunch = pSettings->line_exist(sect, "rig_punch") ? Fvector(pSettings->r_fvector3(sect, "rig_punch")).mul(PI / 180.f) : g_rig.punch;
		WeaponKickRot = pSettings->line_exist(sect, "rig_kick_rot") ? Fvector(pSettings->r_fvector3(sect, "rig_kick_rot")).mul(PI / 180.f) : g_rig.kick_rot;
		WeaponKickPos = pSettings->read_if_exists<Fvector3>(sect, "rig_kick_pos", g_rig.kick_pos);
		WeaponTrauma = pSettings->read_if_exists<float>(sect, "rig_shot_trauma", g_rig.shot_trauma);
		WeaponFovKick = pSettings->read_if_exists<float>(sect, "rig_fov_kick", g_rig.shot_fov_kick);
	}

	const float aim = weapon->GetAimFactor();
	const attachable_hud_item* hud_item = weapon->HudItemData();
	const float mass = hud_item != nullptr ? hud_item->HudMass : 1.f;
	const float kick = _sqrt(g_rig.kick_stiffness) * lerp(1.f, g_rig.aim_kick_scale, aim) / _sqrt(mass);
	Punch.velocity.mad(Fvector().set(WeaponPunch.y * ::Random.randFs(1.f), WeaponPunch.x, WeaponPunch.z * ::Random.randFs(1.f)), _sqrt(g_rig.punch_stiffness) * lerp(1.f, g_rig.aim_punch_scale, aim));
	Kick.velocity.mad(Fvector().set(WeaponKickRot.y * ::Random.randFs(1.f), WeaponKickRot.x, WeaponKickRot.z * ::Random.randFs(1.f)), kick);
	KickPos.velocity.mad(WeaponKickPos, kick);
	Trauma = std::clamp(Trauma + WeaponTrauma * lerp(1.f, g_rig.aim_kick_scale, aim), 0.f, 1.f);

	if (FovValid && !fis_zero(WeaponFovKick))
	{
		const float zoom = std::min(Fov.value.x / std::max(g_fov, 1.f), 1.f);
		const float FovImpulse = WeaponFovKick * lerp(1.f, g_rig.aim_fov_kick_scale, aim) * _sqrt(g_rig.fov_stiffness) * 2.71828f;
		Fov.velocity.x += FovImpulse * zoom;
		NaturalFov.velocity.x += FovImpulse;
	}
}

void CCameraRig::OnLand(float speed)
{
	if (!Enabled())
	{
		return;
	}

	const float power = std::clamp((speed - g_rig.land_min_speed) / std::max(g_rig.land_max_speed - g_rig.land_min_speed, EPS_L), 0.f, 1.f);
	Land.velocity.mad(Fvector().set(-g_rig.land_pitch, -g_rig.land_height, g_rig.land_roll * ::Random.randFs(1.f)), _sqrt(g_rig.land_stiffness) * power);
	Trauma = std::clamp(Trauma + g_rig.land_trauma * power, 0.f, 1.f);
}

static float rig_noise(float time, float seed)
{
	const auto hash = [seed](float x)
	{
		const float v = std::sin(x * 127.1f + seed * 311.7f) * 43758.5453f;
		return (v - floorf(v)) * 2.f - 1.f;
	};

	const float base = floorf(time);
	const float frac = time - base;
	return lerp(hash(base), hash(base + 1.f), frac * frac * (3.f - 2.f * frac));
}

void CCameraRig::UpdateLayers(float dt, Fvector& pos, Fvector& hpb, Fvector& hud_pos, Fvector& hud_hpb)
{
	for (SLayer& layer : Layers)
	{
		if (!layer.active)
		{
			continue;
		}

		const SAnimParams& params = layer.anim->anim_param();
		layer.fade_out |= params.t_current >= params.max_t;

		const float blend = layer.fade_out ? g_rig.blend_out[layer.channel] : g_rig.blend_in[layer.channel];
		layer.weight = std::clamp(blend > 0.f ? layer.weight + (layer.fade_out ? -dt : dt) / blend : (layer.fade_out ? 0.f : 1.f), 0.f, 1.f);
		if (layer.fade_out && layer.weight <= 0.f)
		{
			layer.active = false;
			continue;
		}

		layer.anim->Update(dt);

		const float weight = layer.weight * layer.weight * (3.f - 2.f * layer.weight);
		Fvector anim_hpb;
		layer.anim->XFORM().getHPB(anim_hpb);
		anim_hpb.mul(layer.scale_hpb);
		const Fvector anim_pos = Fvector().mul(layer.anim->XFORM().c, layer.scale_pos);
		hpb.mad(anim_hpb, weight);
		pos.mad(anim_pos, weight);

		if (layer.hud_affect)
		{
			hud_hpb.mad(anim_hpb, weight);
			hud_pos.mad(anim_pos, weight);
		}
	}
}

void CCameraRig::Update(CActor* actor, float fov)
{
	if (!Enabled())
	{
		return;
	}

	const float dt = Device.fTimeDelta;
	if (!FovValid)
	{
		Fov.value.set(fov, 0.f, 0.f);
		NaturalFov.value.set(g_fov, 0.f, 0.f);
		FovValid = true;
	}

	PIItem active_item = actor->inventory().ActiveItem();
	CHudItem* item = active_item != nullptr ? active_item->cast_hud_item() : nullptr;
	const float aim = item != nullptr ? item->GetAimFactor() : 0.f;

	Fvector pos = {}, hpb = {}, hud_pos = {}, hud_hpb = {};
	UpdateLayers(dt, pos, hpb, hud_pos, hud_hpb);
	const attachable_hud_item* hud_item = item != nullptr ? item->HudItemData() : nullptr;
	UpdateBobbing(actor, hud_item, aim, dt);
	const float NaturalWalkFov = UpdateWalkFov(actor, hud_item, aim, dt);
	const float walk_fov = NaturalWalkFov * std::min(fov / std::max(g_fov, 1.f), 1.f);

	const Fvector zero = {};
	Fov.value.spring_inertion(Fvector().set(fov + walk_fov, 0.f, 0.f), Fov.velocity, dt, g_rig.fov_stiffness, g_rig.fov_damping);
	NaturalFov.value.spring_inertion(Fvector().set(g_fov + NaturalWalkFov, 0.f, 0.f), NaturalFov.velocity, dt, g_rig.fov_stiffness, g_rig.fov_damping);
	Punch.value.spring_inertion(zero, Punch.velocity, dt, g_rig.punch_stiffness, g_rig.punch_damping);
	Kick.value.spring_inertion(zero, Kick.velocity, dt, g_rig.kick_stiffness, g_rig.kick_damping);
	KickPos.value.spring_inertion(zero, KickPos.velocity, dt, g_rig.kick_stiffness, g_rig.kick_damping);
	Land.value.spring_inertion(zero, Land.velocity, dt, g_rig.land_stiffness, g_rig.land_damping);

	CCameraBase* cam = actor->cam_FirstEye();
	Fvector right;
	right.crossproduct(cam->vNormal, cam->vDirection);
	const float lateral = actor->character_physics_support()->movement()->GetVelocity().dotproduct(right);
	const float roll = std::clamp(lateral * g_rig.strafe_roll - actor->fFPCamYawMagnitude * g_rig.look_roll, -g_rig.roll_max, g_rig.roll_max) * lerp(1.f, g_rig.aim_roll_scale, aim);
	Roll.value.spring_inertion(Fvector().set(0.f, 0.f, roll), Roll.velocity, dt, g_rig.roll_stiffness, g_rig.roll_damping);

	LookRate.x = std::clamp(actor->fFPCamYawMagnitude, -PI_MUL_2, PI_MUL_2);
	LookRate.y = std::clamp(actor->fFPCamPitchMagnitude, -PI_MUL_2, PI_MUL_2);
	LookRate.z = _sqrt(LookRate.x * LookRate.x + LookRate.y * LookRate.y);
	LookAim = aim;

	Trauma = std::max(Trauma - g_rig.trauma_decay * dt, 0.f);
	const float shake = Trauma * Trauma * std::min(Fov.value.x / std::max(g_fov, 1.f), 1.f);
	const float time = Device.fTimeGlobal * g_rig.shake_frequency;
	const Fvector shake_hpb = { rig_noise(time, 1.f) * g_rig.shake_rot.y * shake, rig_noise(time, 2.f) * g_rig.shake_rot.x * shake, rig_noise(time, 3.f) * g_rig.shake_rot.z * shake };
	const Fvector shake_pos = { rig_noise(time, 4.f) * g_rig.shake_pos.x * shake, rig_noise(time, 5.f) * g_rig.shake_pos.y * shake, rig_noise(time, 6.f) * g_rig.shake_pos.z * shake };
	const Fvector land_hpb = { 0.f, Land.value.x, Land.value.z };
	const Fvector land_pos = { 0.f, Land.value.y, 0.f };

	WorldHpb.add(hpb, Punch.value).add(Roll.value).add(shake_hpb).add(land_hpb).add(BobCamHpb);
	WorldPos.add(pos, shake_pos).add(land_pos).add(BobCamPos);
	HudCamHpb.mad(hud_hpb, Punch.value, g_rig.punch_hud_scale).add(Roll.value).mad(shake_hpb, g_rig.shake_hud_scale).add(land_hpb).mad(BobCamHpb, g_rig.bob_cam_hud_scale);
	HudCamPos.mad(hud_pos, shake_pos, g_rig.shake_hud_scale).add(land_pos).mad(BobCamPos, g_rig.bob_cam_hud_scale);
	HudHpb.mad(Kick.value, land_hpb, g_rig.land_hud_scale - 1.f).add(BobHudHpb.value);
	HudPos.mad(KickPos.value, land_pos, g_rig.land_hud_scale - 1.f).add(BobHudPos.value);
	UpdateFrame = Device.dwFrame;
}

float CCameraRig::GetNaturalFov() const
{
	return UpdateFrame == Device.dwFrame ? NaturalFov.value.x : g_fov;
}

static void rig_offset(SCamEffectorInfo& info, const Fvector& pos, const Fvector& hpb)
{
	Fmatrix base;
	base.identity();
	base.k = info.d;
	base.j = info.n;
	base.i.crossproduct(info.n, info.d);
	base.c = info.p;

	Fmatrix offset;
	offset.setHPB(hpb.x, hpb.y, hpb.z);
	offset.c = pos;

	Fmatrix result;
	result.mul_43(base, offset);
	info.d = result.k;
	info.n = result.j;
	info.r = result.i;
	info.p = result.c;
}

void CCameraRig::Apply(SCamEffectorInfo& world, SCamEffectorInfo& hud)
{
	if (UpdateFrame != Device.dwFrame)
	{
		return;
	}

	rig_offset(world, WorldPos, WorldHpb);
	rig_offset(hud, HudCamPos, HudCamHpb);
	world.fFov = Fov.value.x;
	hud.fFov = Fov.value.x;
}

static float rig_mass_factor(const attachable_hud_item* item)
{
	return powf(std::max(item != nullptr ? item->HudMass : 1.f, 0.1f), 0.25f);
}

void CCameraRig::UpdateLookSway(const attachable_hud_item* item)
{
	if (LookFrame == Device.dwFrame)
	{
		return;
	}

	LookFrame = Device.dwFrame;

	const Fvector& LookPos = item != nullptr ? item->Rig.look_sway_pos : g_rig.look_sway_pos;
	const float Scale = lerp(1.f, item != nullptr ? item->Rig.aim_sway_scale : g_rig.aim_sway_scale, LookAim);
	const Fvector Target = Fvector().set(LookRate.x * LookPos.x, -LookRate.y * LookPos.y, -LookRate.z * LookPos.z).mul(Scale);
	SpringSway(LookSway.value, LookSway.velocity, Target, LookHalfLife(item), LookDamping(item));
}

float CCameraRig::UpdateWalkFov(CActor* actor, const attachable_hud_item* item, float aim, float dt)
{
	const SCameraRigParams& Rig = item != nullptr ? item->Rig : g_rig;
	if (fis_zero(Rig.walk_fov) && fis_zero(WalkFov) && fis_zero(WalkFovVelocity))
	{
		WalkFov = 0.f;
		WalkFovVelocity = 0.f;
		WalkSpeed = 0.f;
		WalkSpeedVelocity = 0.f;
		return 0.f;
	}

	const Fvector Velocity = actor->character_physics_support()->movement()->GetVelocity();
	const float RawSpeed = _sqrt(Velocity.x * Velocity.x + Velocity.z * Velocity.z);
	HudSpring::Step(WalkSpeed, WalkSpeedVelocity, RawSpeed, 0.1f, 1.f, dt);

	const float Relative = std::clamp(WalkSpeed / std::max(Rig.walk_fov_speed, 0.1f), 0.f, 1.f);
	const float Target = Rig.walk_fov * Relative * (3.f - 2.f * Relative) * Relative * lerp(1.f, Rig.aim_walk_fov_scale, aim);
	HudSpring::Step(WalkFov, WalkFovVelocity, Target, Rig.walk_fov_inertia, Rig.walk_fov_damping, dt);
	return WalkFov;
}

void CCameraRig::UpdateBobbing(CActor* actor, const attachable_hud_item* item, float aim, float dt)
{
	BobCamPos.set(0.f, 0.f, 0.f);
	BobCamHpb.set(0.f, 0.f, 0.f);

	if (!g_rig.bobbing)
	{
		BobPhase = 0.f;
		BobWeight = 0.f;
		BobWeightVelocity = 0.f;
		BobSpeed = 0.f;
		BobSpeedVelocity = 0.f;
		BobSprint = 0.f;
		BobSprintVelocity = 0.f;
		BobAirTime = 0.f;
		BobHudPos = {};
		BobHudHpb = {};
		return;
	}

	CPHMovementControl* movement = actor->character_physics_support()->movement();
	const Fvector velocity = movement->GetVelocity();
	const u32 state = actor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal);
	const bool airborne = (state & (mcJump | mcFall)) != 0 || movement->Environment() == CPHMovementControl::peInAir;
	BobAirTime = airborne ? BobAirTime + dt : 0.f;
	const bool grounded = BobAirTime < 0.15f;

	const float raw_speed = (state & mcAnyMove) != 0 ? _sqrt(velocity.x * velocity.x + velocity.z * velocity.z) : 0.f;
	HudSpring::Step(BobSpeed, BobSpeedVelocity, raw_speed, 0.1f, 1.f, dt);
	const float speed = std::max(BobSpeed, 0.f);

	const bool moving = grounded && speed > 0.3f && g_rig.bob_ref_speed > 0.f;
	const float relative = moving ? std::min(speed / g_rig.bob_ref_speed, g_rig.bob_max_weight) : 0.f;

	HudSpring::Step(BobSprint, BobSprintVelocity, moving && (state & mcSprint) != 0 ? 1.f : 0.f, g_rig.bob_sprint_blend, 1.f, dt);
	const float sprint = std::clamp(BobSprint, 0.f, 1.f);

	float target = relative;
	if ((state & mcCrouch) != 0)
	{
		target *= g_rig.bob_crouch_scale;
	}

	target = moving ? lerp(target, 1.f, sprint) : 0.f;

	HudSpring::Step(BobWeight, BobWeightVelocity, target, g_rig.bob_weight_inertia, 1.f, dt);
	BobWeight = std::max(BobWeight, 0.f);

	if (moving)
	{
		BobPhase += lerp(g_rig.bob_step_rate * _sqrt(relative), g_rig.bob_sprint_rate, sprint) * PI * dt;
	}
	else
	{
		const float rest = std::round(BobPhase / PI) * PI;
		BobPhase += (rest - BobPhase) * HudBlend::Smooth(g_rig.bob_rest_time, dt);
	}

	if (BobPhase >= PI_MUL_2)
	{
		BobPhase -= PI_MUL_2;
	}

	const float weight = BobWeight * lerp(1.f, g_rig.bob_aim_scale, aim) * g_bobbing_factor;
	const float side = std::sin(BobPhase);
	const float dip = side * side;
	const float vertical = lerp(-dip, std::sin(2.f * BobPhase) * 0.5f, std::clamp(g_rig.bob_hud_figure8, 0.f, 1.f));

	const Fvector cam_pos = Fvector().lerp(g_rig.bob_cam_pos, g_rig.bob_sprint_cam_pos, sprint);
	const Fvector cam_rot = Fvector().lerp(g_rig.bob_cam_rot, g_rig.bob_sprint_cam_rot, sprint);
	const Fvector hud_pos_amp = Fvector().lerp(g_rig.bob_hud_pos, g_rig.bob_sprint_hud_pos, sprint);
	const Fvector hud_rot_amp = Fvector().lerp(g_rig.bob_hud_rot, g_rig.bob_sprint_hud_rot, sprint);

	BobCamPos.set(side * cam_pos.x, -dip * cam_pos.y, dip * cam_pos.z).mul(weight);
	BobCamHpb.set(side * cam_rot.y, -dip * cam_rot.x, side * cam_rot.z).mul(weight);

	const Fvector hud_pos = Fvector().set(side * hud_pos_amp.x, vertical * hud_pos_amp.y, dip * hud_pos_amp.z).mul(weight);
	const Fvector hud_hpb = Fvector().set(side * hud_rot_amp.y, vertical * hud_rot_amp.x, side * hud_rot_amp.z).mul(weight);
	const float half_life = g_rig.bob_hud_inertia * rig_mass_factor(item);
	HudSpring::Follow(BobHudPos.value, BobHudPos.velocity, hud_pos, half_life, g_rig.bob_hud_damping, dt);
	HudSpring::Follow(BobHudHpb.value, BobHudHpb.velocity, hud_hpb, half_life, g_rig.bob_hud_damping, dt);
}

float CCameraRig::LookHalfLife(const attachable_hud_item* item)
{
	return (item != nullptr ? item->Rig : g_rig).look_sway_inertia * rig_mass_factor(item);
}

float CCameraRig::LookDamping(const attachable_hud_item* item)
{
	return (item != nullptr ? item->Rig : g_rig).look_sway_damping;
}

void CCameraRig::ApplyHud(Fmatrix& trans, const attachable_hud_item* item)
{
	if (UpdateFrame != Device.dwFrame)
	{
		return;
	}

	UpdateLookSway(item);

	Fmatrix offset;
	offset.setHPB(HudHpb.x, HudHpb.y, HudHpb.z);
	offset.c.add(HudPos, LookSway.value);
	trans.mulB_43(offset);
}

float CCameraRig::HudIkShare()
{
	return Enabled() ? std::clamp(g_rig.hud_ik_share, 0.f, 1.f) : 0.f;
}

float CCameraRig::TurnSwaySmooth()
{
	return Enabled() ? g_rig.turn_sway_smooth : 0.f;
}

float CCameraRig::HudInertialization()
{
	return Enabled() ? g_rig.hud_inertialization : 0.f;
}

bool CCameraRig::AnimCubic()
{
	return Enabled() && g_rig.anim_cubic;
}

float CCameraRig::MassSpeed(float mass)
{
	return g_rig.inertia_speed / powf(std::max(mass, 0.1f), 0.25f);
}

bool CCameraRig::SpringSway(Fvector& value, Fvector& velocity, const Fvector& target, float half_life, float damping)
{
	if (!Enabled())
	{
		return false;
	}

	HudSpring::Follow(value, velocity, target, half_life, damping, Device.fTimeDelta);
	return true;
}

void attachable_hud_item::LoadRigParams()
{
	const shared_str& sect_name = m_sect_name;

	const auto load_bones = [&](const char* key, xr_vector<u16>& bones)
	{
		bones.clear();
		const char* list = pSettings->read_if_exists<str_c>(sect_name, key, nullptr);
		string128 bone_name;
		for (int i = 0, count = list != nullptr ? _GetItemCount(list) : 0; i < count; ++i)
		{
			const u16 bone = m_model->LL_BoneID(_GetItem(list, i, bone_name));
			if (bone != BI_NONE)
			{
				bones.push_back(bone);
			}
		}
	};

	load_bones("left_hand_item_bones", LeftHandItemBones);
	load_bones("right_hand_item_bones", RightHandItemBones);

	const char* pivot_bone = pSettings->read_if_exists<str_c>(sect_name, "turn_pivot_bone", pSettings->read_if_exists<str_c>("camera_rig", "turn_pivot_bone", "wpn_body"));
	TurnPivotBone = m_model_combined ? BI_NONE : m_model->LL_BoneID(pivot_bone);

	if (IKinematicsAnimated* animated = m_model->dcast_PKinematicsAnimated())
	{
		animated->LL_SetInertialization(CCameraRig::HudInertialization());
		animated->LL_SetSmoothBlend(CCameraRig::Enabled());
		animated->LL_SetCubicInterpolation(CCameraRig::AnimCubic());

		const char* exclude = pSettings->read_if_exists<str_c>(sect_name, "inertialization_exclude_bones", pSettings->read_if_exists<str_c>("camera_rig", "hud_inertialization_exclude_bones", nullptr));
		if (exclude != nullptr)
		{
			string128 bone_name;
			for (int i = 0, count = _GetItemCount(exclude); i < count; ++i)
			{
				const u16 bone = m_model->LL_BoneID(_GetItem(exclude, i, bone_name));
				if (bone != BI_NONE)
				{
					animated->LL_SetInertializationBone(bone, false);
				}
			}
		}
	}

	CCameraRig::LoadParams(Rig, sect_name);
}
