#include "StdAfx.h"
#include "pch_script.h"
#include "ParticlesObject.h"
#include "../xrPhysics/ODE/Physics.h"

#ifdef DEBUG
#	include "../xrEngine/StatGraph.h"
#	include "PHDebug.h"
#endif // DEBUG

#include "ai_space.h"
#include "alife_simulator.h"
#include "script_engine.h"
#include "Hit.h"
#include "PHDestroyable.h"
#include "Car.h"
#include "CameraRig.h"
#include "../Include/xrRender/RenderVisual.h"
#include "damage_manager.h"
#include "AnomalyZone.h"
#include "HUDManager.h"
#include "cameralook.h"
#include "CameraFirstEye.h"
#include "Actor.h"
#include "ActorEffector.h"
#include "CustomOutfit.h"
#include "player_hud.h"
#include "math.h"
#include "script_entity_action.h"
#include "Inventory.h"
#include "xrServer_Objects_ALife_Items.h"
#include "Level.h"
#include "xrMessages.h"
#include "ui/UIMainIngameWnd.h"
#include "CarWeapon.h"
#include "game_object_space.h"
#include "../xrEngine/GameMtlLib.h"
#include "../xrEngine/Render.h"
#include "../xrPhysics/ODE/PHActivationShape.h"
#include "../xrPhysics/IActivationShape.h"
#include "../xrPhysics/PHCollideValidator.h"
#include "CharacterPhysicsSupport.h"
#include "PHMovementControl.h"
#include "../xrPhysics/PhysicsCommon.h"
#include "ai/monsters/basemonster/base_monster.h"
#include "ai/stalker/ai_stalker.h"
#include "stalker_movement_manager_smart_cover.h"
#include "ai/monsters/control_movement_base.h"
#include "ai/monsters/monster_velocity_space.h"
#include "car_memory.h"

#include "UIGameSP.h"
#include "GamePersistent.h"
#include "actor_anim_defs.h"
#include "../Include/xrRender/particles_systems_library_interface.hpp"
#include "../xrPhysics/ODE/PHElement.h"
#include "../xrPhysics/ODE/PHShell.h"
#include "ExplosiveRocket.h"
#include "../xrEngine/xr_input.h"
#include "../xrEngine/xr_level_controller.h"
#include "../xrEngine/EnnumerateVertices.h"
#include <limits>
collide::rq_result GetPickResult(Fvector pos, Fvector dir, float range, CObject* ignore);

namespace
{
	// SoC and CoP/CS have different actor skeletons; their car animation OMFs
	// are not interchangeable. SoC reads a dedicated config key.
	bool IsSocGame()
	{
		return pSettings != nullptr
			&& pSettings->section_exist("script")
			&& pSettings->line_exist("script", "current_server_entity_version")
			&& pSettings->r_u16("script", "current_server_entity_version") == 7;
	}

	constexpr const char* DefaultExhaustParticles = "vehiclefx\\exhaust_1";
	constexpr u32 StarterWatchdogMargin = 250;
	constexpr u32 EngineStartStallGraceMs = 2000;
	constexpr u32 WaterParticleInterval = 100;
	constexpr u32 WaterParticleIntervalJitter = 50;
	constexpr float WaterParticleMinSpeed = 0.2f;
	constexpr float WaterParticleMinImmersion = 0.02f;
	constexpr float WaterParticleMaxDistance = 70.f;
	constexpr float WetRoadSoundMinFrictionLoss = 0.02f;
	// Do not wake a return bone for sub-milliradian joint noise.
	constexpr float ReturnBoneAngleEpsilon = 0.001f;
	// Minimum wheel-over-car speed difference for the low-speed slip state.
	// Solver noise alone must not set buxe while the wheel rolls with the car.
	constexpr float MinWheelSpinSpeed = 0.5f;
	// The physics interface does not expose an element's inertia, so the
	// default damping is derived from a nominal vehicle cabin inertia. This
	// keeps the return critically damped instead of oscillating, which an
	// explicit torque proportional to the spring stiffness would do at large
	// return_force values.
	constexpr float ReturnBoneNominalInertia = 56.f;
	// Saved wheel bodies can sit below their spawn pose by the suspension
	// travel. A larger offset means a damaged save, so the wheel falls back to
	// the spawn pose before the shell is enabled.
	constexpr float WheelLoadMaxSpawnDrift = 0.75f;
	// Prefix for the client-side car runtime state; an old save starts with
	// the fuel float instead, which cannot collide with this value.
	constexpr u32 CarRuntimeStateMagic = 0x43415253; // "CARS"
	// Prefix for the optional camera/turret tail of the client-side state. It
	// keeps saves made before this tail, and the script binder data that
	// follows the car state, from being mistaken for camera fields.
	constexpr u32 CarCameraStateMagic = 0x43414D53; // "CAMS"
	// Prefix for the optional occupied-seat tail that follows the camera tail.
	constexpr u32 CarSeatStateMagic = 0x43415354; // "CAST"

	// A small opposite roll does not need the start-assist brake; the engine
	// can pull through it. 0.5 km/h in m/s.
	constexpr float StartBrakeOppositeSpeed = 0.5f / 3.6f;

	// At this car speed the grass under the collision footprint is pressed
	// immediately; below it the visible press blends in linearly.
	constexpr float TrampleInstantSpeedKmH = 100.f;

	xr_token DriverAnimationSetToken[] =
	{
		{ "new", 0 },
		{ "old", 1 },
		{ nullptr, 0 }
	};

	bool TireSoundFileExists(const char* Name)
	{
		// Match the mixer's level override and optional .ogg extension. A
		// missing wet sample must select the dry source, not $no_sound.ogg.
		string_path BaseName, Path;
		xr_strcpy(BaseName, Name);
		xr_strlwr(BaseName);
		if (char* Extension = strext(BaseName))
		{
			*Extension = '\0';
		}
		return (FS.path_exist("$level$") && FS.exist(Path, "$level$", BaseName, ".ogg"))
			|| FS.exist(Path, _game_sounds_, BaseName, ".ogg");
	}

	bool ParticleEffectExists(const char* Name)
	{
		if (Name == nullptr || Name[0] == '\0')
		{
			return false;
		}

		if (g_dedicated_server)
		{
			return true;
		}

		if (g_pGamePersistent == nullptr || g_pGamePersistent->pEnvironment == nullptr
			|| !g_pGamePersistent->pEnvironment->m_pRender)
		{
			return false;
		}

		const xr_vector<shared_str>& Effects = g_pGamePersistent->pEnvironment->m_pRender->particles_systems_library().vec_all_particles();
		for (const shared_str& Effect : Effects)
		{
			if (xr_strcmp(Effect, Name) == 0)
			{
				return true;
			}
		}

		return false;
	}
}

ALife::_OBJECT_ID CCar::s_PendingUserDataReload = ALife::INVALID_OBJECT_ID;

void CCar::RequestUserDataReload(ALife::_OBJECT_ID objectId)
{
	s_PendingUserDataReload = objectId;
}

CCar::CCar()
{
	bone_map = BONE_P_MAP();
	m_memory		= NULL;
	m_driver_anim_type = 0;
	m_passenger_anim_type = 0;
	m_passenger_anim_variant = 0;
	m_passenger_anim_missing_reported = false;
	m_driver_anim_old = false;
	m_bone_trunk	= BI_NONE;
	active_camera	= NULL;

	saved_camera = EctFirstCam;

	camera[EctFirstCam] = new CCameraFirstEye(this, CCameraBase::flRelativeLink|CCameraBase::flPositionRigid);
	camera[EctFirstCam]->tag = EctFirstCam;
	camera[EctFirstCam]->Load("car_firsteye_cam");

	camera[EctSecondCam] = new CCameraLook(this);
	camera[EctSecondCam]->tag = EctSecondCam;
	camera[EctSecondCam]->Load("car_look_cam");

	camera[EctThridCam]	= new CCameraLook(this);
	camera[EctThridCam]->tag = EctThridCam;
	camera[EctThridCam]->Load("car_free_cam");

	camera[EctFourthCam] = new CCameraLook(this);
	camera[EctFourthCam]->tag = EctFourthCam;
	camera[EctFourthCam]->Load("car_free_cam");

	// The fifth camera holds a fixed world point and only turns to follow the
	// car, so it needs a direction-only camera instead of the orbit look one.
	// It is a development camera and is not created in Release/Shipping.
	camera[EctFiveCam] = nullptr;
	if constexpr (FifthCameraEnabled)
	{
		camera[EctFiveCam] = new CCameraFirstEye(this);
		camera[EctFiveCam]->tag = EctFiveCam;
		camera[EctFiveCam]->Load("car_free_cam");
	}

	OnCameraChange(EctFirstCam);

	m_repairing		=false;

	///////////////////////////////
	//////////////////////////////
	/////////////////////////////
	b_wheels_limited=false;
	b_engine_on=false;
	b_starting=false;
	e_state_steer=idle;
	e_state_drive=neutral;
	m_current_gear_ratio=dInfinity;
	rsp=false;lsp=false;fwp=false;bkp=false;brp=false;fwpbkp=false;
	///////////////////////////////
	//////////////////////////////
	/////////////////////////////
	m_exhaust_particles	= DefaultExhaustParticles;
	m_exhaust_particles_damaged = "";
	m_nitro_particles = "";
	m_pop_particles = "";
	renderable.pROS_IgnoreFoliage = true;
	m_car_sound			= new SCarSound(this);

	CarCameraDirection.set(0.f,0.f,0.f);

	inventory().SetSlotsUseful(false);
	m_doors_torque_factor = 2.f;
	m_doors_hold_factor = 1.f;
	m_doors_hold_at_speed = false;
	m_doors_vel_factor = 1.f;
	m_power_increment_factor = 0.5f;
	m_power_decrement_factor = 0.5f;
	m_rpm_increment_factor = 0.5f;
	m_rpm_decrement_factor = 0.5f;
	m_rpm_start_factor = 1.5f;
	m_rpm_brp_increment_factor = 1.f;
	m_rpm_brp_decrement_factor = 1.f;
	b_breaks = false;
	m_break_start = 0.f;
	m_handbreak_start = 0.f;
	m_break_time = 1.f;
	m_slip_start_time = 0.f;
	m_hit_engine_time = 0;

	b_exploded = false;
	b_awd = true;
	m_power_neutral_factor = 0.25f;
	m_steer_angle = 0.f;
	m_wheel_angle = 0.f;
	m_current_rpm = 0.f;
	m_current_rpm_brp_n = 1.f;
	m_current_engine_power = 0.f;
	m_camera_inertion_n = 0.9f;
	m_camera_inertion_k = 0.9f;
	m_camera_angle_factor = 1.f;
	break_start_dt = 0.0f;
	m_brake_effects_active = false;
	m_current_slip_sliding = 0.0f;
	m_vel_sliding_threshold = 5.0f; // km/h
	m_slip_sliding_threshold = 0.6f;
	m_camera_inert_x = 0.f;
	m_camera_inert_z = 0.f;
	m_steer_boost = 0.f;
	m_steer_boost_frame = 0;
	m_steer_turn_factor = 1.f;
	m_steer_counter_turn_factor = 0.5f;
	m_steer_turn_compensation = 0.5f;
	m_steer_turn_compensation_max = 0.3f;
	m_steer_turn_delta = 0.2f;

	m_transmission_switch_rpm = 0.f;
	m_transmission_stage = ETransmissionStage::Drive;
	m_gear_switch_reverse = false;
	m_transmission_switch_delay = 0.4f;
	m_transmission_switch_power_factor = 0.5f;
	m_transmission_switch_volume = 1.f;
	b_transmission_switch_drive = false;
	m_transmission_sound_played = true;
	// No click has played yet: keep the first one available from the start.
	m_transmission_sound_last_time = -1000.f;
	m_sound_state_after_switch = 0.f;

	m_limiter_volume = 0.f;
	m_transmission_switch_time = 0.f;
	m_transmission_switch_sound_time = 0.f;
	m_engine_valve = 0;
	m_engine_valve_switch = true;
	m_turbo_scale = 0.f;
	m_turbo_volume_scale = 1.f;
	m_turbo_scale_min = 0.2f;
	m_turbo_scale_max = 1.f;
	m_turbo_scale_speed = 1.5f;
	m_blower_rpm_scale = 0.9f;
	m_blower_scale_min = 0.3f;
	m_blower_volume_min = 0.3f;
	m_blower_sound_forward = 0.5f;
	m_blower_rpm_current = 0.f;
	m_blower_inertia = 0.1f;
	m_engine_idle_volume = 0.8f;
	m_engine_idle_volume_scale = 1.f;
	m_engine_rpm_scale = 0.f;
	m_idle_state_scale = 0.f;
	m_idle_state_scale_last = 0.f;
	m_engine_state_scale = 0.f;
	m_engine_state_scale_last = 0.f;
	m_engine_state_scale_min = 0.8f;
	m_engine_sound_scale = 1.0f;
	m_engine_sound_scale_absolute = 1.0f;
	m_decel_sound_boost = 1.f;
	m_heavy_sound_boost = 1.f;
	m_engine_sound_scale_max = 1.5f;
	m_engine_sound_scale_min = 0.5f;
	m_engine_sound_scale_factor = 1.0f;
	m_engine_volume_scale = 1.0f;
	m_sound_state_change_up = 3.f;
	m_sound_state_change_down = 2.5f;
	m_sound_idle_change_up = 25.f;
	m_sound_idle_change_down = 0.6f;
	m_sound_state_switch_factor = 3.f;
	m_sound_effect = 0.f;
	m_sound_switch_effect_type = 0;
	m_sound_switch_effect_power = 1.f;
	m_sound_switch_effect_speed = 1.f;
	m_sound_switch_effect_duration = 20.f;
	m_engine_decel_volume_scale = 0.f;
	m_power_reverse_factor = 0.f;
	m_sound = false;
	m_gas_volume_scale = 0.f;
	m_engine_drive = 0.f;
	m_engine_drive_time = 0.f;
	m_engine_idle_time = 0.f;
	m_engine_heavy = 0.f;
	m_engine_heavy_constant = 0.2f;
	m_engine_heavy_rpm = 0.2f;
	m_engine_heavy_switch = 0.f;
	m_valve_volume_scale = 0.f;
	m_valve_switch_volume = 0.8f;
	m_valve_time = 0.f;
	m_sound_rpm = 0.0f;
	m_wheels_spin_factor_start = 0.75f;
	m_wheels_spin_factor_stop = 0.8f;
	b_auto_transmission_stop = false;
	b_cvt_transmission = false;
	mb_traction = false;
	m_dwStartTime = 0;
	m_dwAttachTime = Device.dwTimeGlobal;
	m_grass_trample_position.set(0.f, 0.f, 0.f);
	m_grass_trample_forward.set(0.f, 0.f, 1.f);
	m_grass_trample_time = 0;
	m_friction_slip_factor = 1.f;
	m_friction2_slip_factor = 1.f;
	m_friction_spin_factor = 1.f;
	m_friction2_spin_factor = 1.f;
	m_friction_slip_speed = 0.005f;
	m_friction2_steering_wheels = 1.f;
	m_friction2_nonsteering_wheels = 1.f;
	m_friction2_brp_boost = 1.f;
	b_drift_boost = false;
	m_drift_start_boost = 0.f;
	m_drift_boost_time = 0.25f;
	m_steer_speed_boost = 0.f;
	m_steer_spin_boost = 0.f;
	m_brake_boost = 0.f;
	m_switch_shake_boost = 0.f;
	m_engine_shake_boost = 0.f;
	m_shake_stage = false;
	m_current_rpm_brp_n_max = 2.f;
	m_current_rpm_brp_decrease = 1.f;
	m_wheels_sound_delay = 0.1f;
	m_wheels_sound_timer = 0.f;
	m_collision_sound_time = 0;
	m_nitro = false;
	m_nitro_power_factor = 2.f;
	m_nitro_fuel_factor = 2.f;
	m_nitro_friction_factor = 1.f;
	m_nitro_wheelie_boost = 0.f;
	m_wheelie_boost = 0.f;
	m_nitro_wheelie_friction_brp_factor = 1.f;
	m_nitro_switch_boost = 0.7f;
	m_nitro_particle_scale = 1.f;
	b_nitro_particles_enabled = false;

	m_nitro_engage = false;
	b_nitro_engage = false;
	m_nitro_engage_time = 0.f;
	m_whine_speed = 50.f;
	m_whine_reverse_speed = 50.f;
	m_whine_sound_scale = 0.f;
	m_whine_exterior_volume = 0.9f;
	m_whine_volume_decrease = true;
	m_pop = false;
	m_pop_time = 0.f;
	m_pop_probability = 0.5f;
	m_pop_single = false;
	m_pop_played = false;
	m_steer_start_time = 0.f;
	m_break_abs = false;
	m_break_abs_power = 1.f;
	m_break_abs_individual = true;
	m_break_abs_threshold = 0.85f;
	b_burnout = false;
	m_steer_nonlinear = true;
	m_steer_invert = false;
	m_steer_threshold = 0.0002f;
	m_last_velocity = 0.f;
	m_last_avelocity = 0.f;
	m_acceleration = 0.f;
	m_camera_acceleration = 1.f;
	b_diff_lock = true;
	m_diff_lock_power = 1.f;
	m_diff_lock_power_min = 0.01f;
	m_diff_lock_speed = 10.f;
	m_diff_lock_overpower = 0.f;
	m_firsteye_panel = false;
	m_allow_inventory_control = false;
	m_allow_mutant_bite_in_car = false;
	m_poltergeist_can_lift = false;
	m_interior_volume = 0.7f;
	m_hit_stall_threshold = 1.f;
	m_start_probability = 1.f;
	m_hit_anomaly_scale = 1.f;
	m_hit_actor_scale = 1.f;
	m_trampoline_impulse_factor = 1.f;
	m_mutant_hit_impulse_factor = 1.f;
	m_burer_gravi_impulse_factor = 1.f;
	m_burer_gravi_damage_factor = 1.f;
	m_push_impulse_factor = 1.f;
	m_ram_crash_speed_min_lower = -1.f;
	m_ram_crash_speed_min_override = -1.f;
	m_ram_crash_speed_max_lower = -1.f;
	m_ram_crash_speed_max_override = -1.f;
	m_ram_push_scale = 1.5f;
	m_ram_max_push_speed = 25.f;
	m_ram_contact_memory = 150.f;
	m_ram_min_speed = 1.f;
	m_ram_separation_bias = 3.f;
	m_ram_mutant_push_speed = 0.5f;
	m_ram_mutant_slide_scale = 1.f;
	m_ram_mutant_slide_lock = 400.f;
	m_ram_mutant_slide_flip = 0.5f;
	m_ram_mutant_slide_confirm = 150.f;
	m_ram_mutant_slide_memory = 600.f;
	m_ram_start_push_speed = 0.5f;
	m_ram_corpse_speed_factor = 1.f;
	m_gigant_kick_impulse = -1.f;
	m_slide_geometry_step = u64(-1);
	m_slide_geometry_valid = false;
	m_car_weapon_slots = 99;
	m_downforce = 0.f;
	m_current_downforce = 0.f;
	b_start_open_recursive = false;
	b_start_close_recursive = false;
	b_all_recurs_opened = false;
	m_torch_usage = false;
	m_camera_last_mmove_time = Device.dwTimeGlobal + 3000;
	characters_scraper_shell = NULL;
	b_event_exit_car = false;
	m_exit_car_time = 0;
	m_exit_door_bone = BI_NONE;
	b_event_drag_activated = false;
#ifdef DEBUG
	InitDebug();
#endif
}

CCar::~CCar(void)
{
	for (int i=0; i<EctMaxCam; ++i)
		xr_delete(camera[i]);

	xr_delete			(m_car_sound);

	DestroyCharacterScraper();

	ClearExhausts		();

	ClearCarWeapons		();

	xr_delete			(m_memory);
}

void CCar::ClearCarWeapons()
{
	for (CCarTurret* Turret : m_car_weapons)
		xr_delete(Turret);

	m_car_weapons.clear();
}

void CCar::reinit		()
{
	CEntity::reinit			();
	CScriptEntity::reinit	();
	CInventoryOwner::reinit ();
	if(m_memory)
		m_memory->reinit	();
}

void CCar::reload		(LPCSTR section)
{
	CEntity::reload			(section);
	CInventoryOwner::reload (section);
	if(m_memory)
		m_memory->reload	(section);
	// fuel load
	m_fuel_tank = pSettings->read_if_exists<float>(section, "fuel_tank", 10.f);
	RepairAmount = pSettings->read_if_exists<float>(section, "repair_amount", 0.2f);
	clamp(RepairAmount, 0.f, 1.f);
	RepairItem = pSettings->read_if_exists<str_c>(section, "repair_item", "");
	RefuelItem = pSettings->read_if_exists<str_c>(section, "refuel_item", "");
	RefuelAmount = pSettings->read_if_exists<float>(section, "refuel_amount", -1.f);
	m_fuel_consumption = pSettings->read_if_exists<float>(section, "fuel_consumption", 0.0005f);
	m_fuel_speed_factor = pSettings->read_if_exists<float>(section, "fuel_speed_factor", 2.f);
	m_fuel_speed_optimal = pSettings->read_if_exists<float>(section, "fuel_speed_optimal", 50.f);
	clamp(m_fuel_speed_optimal, 1.f, m_fuel_speed_optimal);
	m_fuel_rpm_factor = pSettings->read_if_exists<float>(section, "fuel_rpm_factor", 1.f);
	m_fuel_gas_factor = pSettings->read_if_exists<float>(section, "fuel_gas_factor", 1.f);
	inventory().SetMaxWeight(pSettings->read_if_exists<float>(section, "trunk_capacity", 1000.f));
}

bool CCar::IsMyCar() const
{
	if (!Actor())
		return false;

	return Actor()->Holder() == this;
}

void CCar::save(NET_Packet& output_packet)
{
	SyncServerRuntimeState();
	inherited::save(output_packet);
	output_packet.w_u32(CarRuntimeStateMagic);
	output_packet.w_u8(b_engine_on ? 1 : 0);
	output_packet.w_u8(m_lights.IsOn() ? 1 : 0);
	save_data(m_fuel, output_packet);

	const bool ExplosionPending = m_zero_health_explosion_timer && CDelayedActionFuse::isActive();
	const float ExplosionTime = ExplosionPending ? CDelayedActionFuse::Time() : 0.f;
	output_packet.w_u8(ExplosionPending ? 1 : 0);
	save_data(ExplosionTime, output_packet);

	// The legacy client-data packet is the active save path (advanced
	// serialization is off), so the camera view has to live here as well as
	// in the CCar::Serialize chunk. Zoom and camera angles are not persisted.
	const u8 CameraView = u8(Owner() != nullptr && active_camera != nullptr ? active_camera->tag : saved_camera);
	u8 ActiveTurret = u8(-1);
	for (size_t Index = 0; Index < m_car_weapons.size() && Index < size_t(u8(-1)); ++Index)
	{
		if (m_car_weapons[Index] != nullptr && m_car_weapons[Index]->IsActive())
		{
			ActiveTurret = u8(Index);
			break;
		}
	}

	output_packet.w_u32(CarCameraStateMagic);
	output_packet.w_u8(CameraView);
	output_packet.w_u8(ActiveTurret);

	// The occupied seat is another optional tail. 0 means the driver seat,
	// 1..N are passenger seats; a parked car always writes the driver seat.
	output_packet.w_u32(CarSeatStateMagic);
	output_packet.w_u8(u8(m_current_seat + 1));
}

void CCar::load(IReader& input_packet)
{
	inherited::load(input_packet);

	const intptr_t Start = input_packet.tell();
	const bool HasRuntimeState = input_packet.elapsed() >= intptr_t(sizeof(u32)) &&
		input_packet.r_u32() == CarRuntimeStateMagic;
	if (HasRuntimeState)
	{
		m_saved_engine_on = input_packet.r_u8() != 0;
		m_saved_lights_on = input_packet.r_u8() != 0;
		m_has_saved_runtime_state = true;
	}
	else
	{
		// Save made before engine/light persistence: rewind to the fuel value.
		input_packet.seek(Start);
	}

	load_data(m_fuel, input_packet);

	if (input_packet.elapsed() >= intptr_t(sizeof(u8) + sizeof(float)))
	{
		m_saved_explosion_pending = input_packet.r_u8() != 0;
		load_data(m_saved_explosion_time, input_packet);
		m_has_saved_explosion_state = true;
	}

	// Camera view and active turret are an optional tail introduced after the
	// runtime state. The magic keeps older saves, whose following bytes belong
	// to the script binder, from being read as camera fields. Apply the view
	// immediately so the attach that follows net_Spawn starts from it.
	const intptr_t CameraStart = input_packet.tell();
	if (HasRuntimeState && input_packet.elapsed() >= intptr_t(sizeof(u32) + sizeof(u8) + sizeof(u8)) &&
		input_packet.r_u32() == CarCameraStateMagic)
	{
		const u8 CameraView = input_packet.r_u8();
		const u8 ActiveTurret = input_packet.r_u8();

		if (CameraView < EctMaxCam)
		{
			saved_camera = NormalizeCameraView(ECarCamType(CameraView));
			m_pending_camera_view = true;
		}

		// Turrets are created later in SpawnInitPhysics, so the index can only
		// be validated and applied once the driver is attached.
		if (ActiveTurret != u8(-1))
		{
			m_pending_turret_index = ActiveTurret;
		}
	}
	else
	{
		// Leave the stream at the script binder data.
		input_packet.seek(CameraStart);
	}

	// The occupied seat follows the camera tail. Validate it in attach_Actor:
	// the passenger seat list is parsed from the model user data and may not
	// be available yet. An old save simply keeps the driver seat.
	const intptr_t SeatStart = input_packet.tell();
	if (HasRuntimeState && input_packet.elapsed() >= intptr_t(sizeof(u32) + sizeof(u8)) &&
		input_packet.r_u32() == CarSeatStateMagic)
	{
		const u8 SavedSeat = input_packet.r_u8();
		m_pending_seat = s16(SavedSeat) - 1;
	}
	else
	{
		input_packet.seek(SeatStart);
	}
}

void CCar::Serialize(ISaveObject& Object)
{
	if (Object.IsSave())
		SyncServerRuntimeState();

	BEGIN_CHUNK(Object, "CCar::Serialize")
	{
		inherited::Serialize(Object);
		Object << m_fuel;

		// Keep the new fields in their own chunk so saves created before
		// engine/light persistence remain loadable.
		BEGIN_CHUNK(Object, "CCar::runtime_state")
		{
			u8 EngineOn = b_engine_on ? 1 : 0;
			u8 LightsOn = m_lights.IsOn() ? 1 : 0;
			Object << EngineOn << LightsOn;

			if (!Object.IsSave())
			{
				m_saved_engine_on = EngineOn != 0;
				m_saved_lights_on = LightsOn != 0;
				m_has_saved_runtime_state = true;
			}
		}

		BEGIN_CHUNK(Object, "CCar::driver_state")
		{
			// Keep the camera view across save/load. Zoom and the per-camera
			// angles are not persisted: only the selected view is restored.
			// An occupied car uses its live view; a parked car keeps the view
			// remembered from the last exit.
			u8 CameraView = u8(Owner() != nullptr && active_camera != nullptr ? active_camera->tag : saved_camera);
			u16 ActiveTurretIndex = u16(-1);
			for (size_t Index = 0; Index < m_car_weapons.size(); ++Index)
			{
				if (m_car_weapons[Index] != nullptr && m_car_weapons[Index]->IsActive())
				{
					ActiveTurretIndex = u16(Index);
					break;
				}
			}

			Object << CameraView << ActiveTurretIndex;

			if (!Object.IsSave())
			{
				if (CameraView < EctMaxCam)
					saved_camera = NormalizeCameraView(ECarCamType(CameraView));
				m_pending_turret_index = ActiveTurretIndex;
				m_pending_camera_view = true;
			}
		}

		BEGIN_CHUNK(Object, "CCar::explosion_state")
		{
			const bool ExplosionPending = m_zero_health_explosion_timer && CDelayedActionFuse::isActive();
			u8 Pending = ExplosionPending ? 1 : 0;
			float Remaining = ExplosionPending ? CDelayedActionFuse::Time() : 0.f;
			Object << Pending << Remaining;

			if (!Object.IsSave())
			{
				m_saved_explosion_pending = Pending != 0;
				m_saved_explosion_time = Remaining;
				m_has_saved_explosion_state = true;
			}
		}

		BEGIN_CHUNK(Object, "CCar::seat_state")
		{
			u8 Seat = u8(m_current_seat + 1);
			Object << Seat;

			if (!Object.IsSave())
			{
				m_pending_seat = s16(Seat) - 1;
			}
		}
	}
}

void CCar::cb_Steer			(CBoneInstance* B)
{
	CCar*	C			= static_cast<CCar*>(B->callback_param());
	Fmatrix m;

	m.rotateZ(C->m_steer_angle);

	B->mTransform.mulB_43	(m);

}

float rs_car_steer_factor = 1.f;
bool rs_car_god = false;
void CCar::cb_Steer_factor			(CBoneInstance* B)
{
	VERIFY2(fsimilar(DET(B->mTransform),1.f,DET_CHECK_EPS),"Bones receive returns 0 matrix");
	CCar*	C			= static_cast<CCar*>(B->callback_param());
	Fmatrix m;

	m.rotateZ(C->m_steer_angle * C->m_steer_factor * rs_car_steer_factor);

	B->mTransform.mulB_43	(m);
#ifdef DEBUG
	if( !fsimilar(DET(B->mTransform),1.f,DET_CHECK_EPS) ){
	
		Msg("RotatingZ angle=%f", C->m_steer_angle);
		VERIFY2(0,"Bones callback returns BAD!!! matrix");
	}
#endif
}

void CCar::cb_Suspension(CBoneInstance* B)
{
	Suspension_struct* C = static_cast<Suspension_struct*>(B->callback_param());
	Fmatrix m;
	if (!C->pcar) return;
	IKinematics* pKinematics = smart_cast<IKinematics*>(C->pcar->Visual());
	
	if (C->second_wheel != BI_NONE) // dependant suspension
	{
		u16 left_wheel_bone_id = C->first_wheel;
		u16 right_wheel_bone_id = C->second_wheel;
		if (left_wheel_bone_id == BI_NONE || left_wheel_bone_id >= pKinematics->LL_BoneCount()) return;
		if (right_wheel_bone_id == BI_NONE || right_wheel_bone_id >= pKinematics->LL_BoneCount()) return;

		Fmatrix left_transform = pKinematics->LL_GetTransform(left_wheel_bone_id);
		Fmatrix right_transform = pKinematics->LL_GetTransform(right_wheel_bone_id);
		if(_abs(left_transform.c.y) > C->pcar->Radius()) return;
		if(_abs(right_transform.c.y) > C->pcar->Radius()) return;
		if (C->steer)
		{
			Fvector dest_dir = Fvector().sub(right_transform.c, left_transform.c);
			safe_normalize(dest_dir);
			if (dest_dir.square_magnitude() < EPS_L)
				return;

			// Rotate the whole axle frame instead of assigning only the X axis.
			// The old code left J/K untouched, so the skinned axle became a
			// non-orthonormal (sheared) matrix and visibly stretched.
			const float i_scale = B->mTransform.i.magnitude();
			const float j_scale = B->mTransform.j.magnitude();
			const float k_scale = B->mTransform.k.magnitude();

			Fvector up = B->mTransform.j;
			up.mad(dest_dir, -dest_dir.dotproduct(up));
			if (up.square_magnitude() < EPS_L)
			{
				up = B->mTransform.k;
				up.mad(dest_dir, -dest_dir.dotproduct(up));
			}
			if (up.square_magnitude() < EPS_L)
				return;
			up.normalize();

			Fvector forward;
			forward.crossproduct(dest_dir, up);
			forward.normalize();

			B->mTransform.i.set(dest_dir).mul(i_scale);
			B->mTransform.j.set(up).mul(j_scale);
			B->mTransform.k.set(forward).mul(k_scale);
		}

		if (C->move)
		{

			float height = (0.5f * (left_transform.c.y + right_transform.c.y)) + C->suspension_offset;
			B->mTransform.c.y = height;
		}
	}
	else // independant suspension
	{
		u16 wheel_bone_id = C->first_wheel;
		if (C->steer)
		{
			Fmatrix m;
			BONE_P_PAIR_CIT wheel_joint = C->pcar->bone_map.find(wheel_bone_id);
			if (wheel_joint == C->pcar->bone_map.end()) return;
			float angle = dJointGetHinge2Angle1(wheel_joint->second.joint->GetDJoint());
			m.rotateZ(angle * C->steer_factor);

			B->mTransform.mulB_43(m);
		}
		if (C->move)
		{
			if (wheel_bone_id == BI_NONE || wheel_bone_id >= pKinematics->LL_BoneCount()) return;

			Fmatrix wheel_transform = pKinematics->LL_GetTransform(wheel_bone_id);
			if(_abs(wheel_transform.c.y) > C->pcar->Radius()) return;

			float height = wheel_transform.c.y + C->suspension_offset;
			B->mTransform.c.y = height;
		}
	}

}

// Core events
void	CCar::Load					( LPCSTR section )
{
	inherited::Load					(section);
	SpatialComponent->type |= ESPATIAL_TYPE::VISIBLEFORAI;
	SpatialComponent->type |= ESPATIAL_TYPE::REACTTOSOUND;

	inventory().m_pOwner = this;
	CInventoryOwner::Load(section);
}

void CCar::ApplyBindPositionAdd(IKinematics* K, const xr_vector<Fmatrix>& BindGlobals, u16 BoneID, const Fvector& Offset)
{
	if (!K || BoneID == BI_NONE)
		return;

	CBoneData& Bone = K->LL_GetData(BoneID);
	Fvector ParentOffset = Offset;

	// bind_transform is local to the parent bone. Config values are authored in
	// model space, so convert the offset by the inverse parent bind rotation.
	// This matters for steering wheels: their suspension parent can be rotated.
	const u16 ParentID = Bone.GetParentID();
	if (ParentID != BI_NONE && ParentID < BindGlobals.size())
	{
		const Fmatrix& Parent = BindGlobals[ParentID];
		ParentOffset.set(Offset.dotproduct(Parent.i), Offset.dotproduct(Parent.j), Offset.dotproduct(Parent.k));
	}

	Bone.bind_transform.c.add(ParentOffset);
}

void CCar::ApplyBindDirectionAdd(IKinematics* K, u16 BoneID, const Fvector& Angles)
{
	if (!K || BoneID == BI_NONE)
		return;

	CBoneData& Bone = K->LL_GetData(BoneID);
	const Fvector LastC = Bone.bind_transform.c;

	Fmatrix rX; rX.rotateX(Angles.x);
	Bone.bind_transform.mulB_43(rX);
	Fmatrix rY; rY.rotateY(Angles.y);
	Bone.bind_transform.mulB_43(rY);
	Fmatrix rZ; rZ.rotateZ(Angles.z);
	Bone.bind_transform.mulB_43(rZ);

	Bone.bind_transform.c.set(LastC);
}

bool	CCar::net_Spawn				(CSE_Abstract* DC)
{
#ifdef DEBUG
	InitDebug();
#endif
	CSE_Abstract					*e = (CSE_Abstract*)(DC);
	CSE_ALifeCar					*co=smart_cast<CSE_ALifeCar*>(e);
	bool							R = inherited::net_Spawn(DC);

	if (co != nullptr && co->ID == s_PendingUserDataReload)
	{
		s_PendingUserDataReload = ALife::INVALID_OBJECT_ID;
		if (IKinematics* pUserDataKinematics = smart_cast<IKinematics*>(Visual()))
		{
			pUserDataKinematics->ReloadUserData();
		}
	}

	PKinematics(Visual())->CalculateBones_Invalidate();
	PKinematics(Visual())->CalculateBones(TRUE);

	IKinematics* pKinematics = smart_cast<IKinematics*>(Visual());
	CInifile* ini = pKinematics->LL_UserData();

	xr_vector<Fmatrix> BindGlobals;
	pKinematics->LL_GetBindTransform(BindGlobals);

	for (auto& Bone : *pKinematics->LL_Bones())
	{
		LPCSTR b_name = Bone.first.c_str();
		if (ini->section_exist(b_name))
		{
			CBoneData& bd = pKinematics->LL_GetData(Bone.second);
			if (ini->line_exist(b_name, "bind_direction"))
			{
				Fvector last_c = bd.bind_transform.c;
				bd.bind_transform.setXYZ(ini->r_fvector3(b_name, "bind_direction"));
				bd.bind_transform.c.set(last_c);
			}

			if (ini->line_exist(b_name, "bind_direction_add"))
			{
				ApplyBindDirectionAdd(pKinematics, Bone.second, ini->r_fvector3(b_name, "bind_direction_add"));
			}

			if (ini->line_exist(b_name, "bind_position"))
			{
				bd.bind_transform.c.set(ini->r_fvector3(b_name, "bind_position"));
			}

			if (ini->line_exist(b_name, "bind_position_add"))
			{
				ApplyBindPositionAdd(pKinematics, BindGlobals, Bone.second, ini->r_fvector3(b_name, "bind_position_add"));
			}

			if (ini->line_exist(b_name, "bind_mass_pos"))
			{
				bd.center_of_mass.set(ini->r_fvector3(b_name, "bind_mass_pos"));
			}

			if (ini->line_exist(b_name, "bind_mass_pos_add"))
			{
				bd.center_of_mass.add(ini->r_fvector3(b_name, "bind_mass_pos_add"));
			}

			if (ini->line_exist(b_name, "bind_mass"))
			{
				bd.mass = ini->r_float(b_name, "bind_mass");
			}

			if (ini->line_exist(b_name, "bind_mass_add"))
			{
				bd.mass += ini->r_float(b_name, "bind_mass_add");
			}

			if (ini->line_exist(b_name, "bind_shape_type"))
			{
				bd.shape.type = SBoneShape::EShapeType(ini->r_u16(b_name, "bind_shape_type"));
			}
			switch (bd.shape.type)
			{
				case SBoneShape::stBox: 
				{
					if (ini->line_exist(b_name, "bind_shape_box_size"))
					{
						bd.shape.box.m_halfsize.set(ini->r_fvector3(b_name, "bind_shape_box_size"));
					}
					if (ini->line_exist(b_name, "bind_shape_box_size_add"))
					{
						bd.shape.box.m_halfsize.add(ini->r_fvector3(b_name, "bind_shape_box_size_add"));
					}
					if (ini->line_exist(b_name, "bind_shape_box_scale"))
					{
						bd.shape.box.m_halfsize.mul(ini->r_float(b_name, "bind_shape_box_scale"));
					}
					if (ini->line_exist(b_name, "bind_shape_box_pos"))
					{
						bd.shape.box.m_translate.set(ini->r_fvector3(b_name, "bind_shape_box_pos"));
					}
					if (ini->line_exist(b_name, "bind_shape_box_pos_add"))
					{
						bd.shape.box.m_translate.add(ini->r_fvector3(b_name, "bind_shape_box_pos_add"));
					}
					if (ini->line_exist(b_name, "bind_shape_box_dir"))
					{
						Fmatrix box_dir;
						box_dir.j = bd.shape.box.m_rotate.j;
						box_dir.i = bd.shape.box.m_rotate.i;
						box_dir.k = bd.shape.box.m_rotate.k;

						box_dir.setXYZ(ini->r_fvector3(b_name, "bind_shape_box_dir"));

						bd.shape.box.m_rotate.j = box_dir.j;
						bd.shape.box.m_rotate.i = box_dir.i;
						bd.shape.box.m_rotate.k = box_dir.k;
					}

					if (ini->line_exist(b_name, "bind_shape_box_dir_add"))
					{
						Fmatrix box_dir;
						box_dir.j = bd.shape.box.m_rotate.j;
						box_dir.i = bd.shape.box.m_rotate.i;
						box_dir.k = bd.shape.box.m_rotate.k;

						Fvector dir_add = ini->r_fvector3(b_name, "bind_shape_box_dir_add");

						box_dir.rotateX(dir_add.x);
						box_dir.rotateY(dir_add.y);
						box_dir.rotateZ(dir_add.z);

						bd.shape.box.m_rotate.j = box_dir.j;
						bd.shape.box.m_rotate.i = box_dir.i;
						bd.shape.box.m_rotate.k = box_dir.k;
					}
				}
				case SBoneShape::stSphere: 	
				{
					if (ini->line_exist(b_name, "bind_shape_sphere_radius"))
					{
						bd.shape.sphere.R = ini->r_float(b_name, "bind_shape_sphere_radius");
					}
					if (ini->line_exist(b_name, "bind_shape_sphere_radius_add"))
					{
						bd.shape.sphere.R += ini->r_float(b_name, "bind_shape_sphere_radius_add");
					}
					if (ini->line_exist(b_name, "bind_shape_sphere_pos"))
					{
						bd.shape.sphere.P.set(ini->r_fvector3(b_name, "bind_shape_sphere_pos"));
					}
					if (ini->line_exist(b_name, "bind_shape_sphere_pos_add"))
					{
						bd.shape.sphere.P.add(ini->r_fvector3(b_name, "bind_shape_sphere_pos_add"));
					}
				}
				case SBoneShape::stCylinder:
				{
					if (ini->line_exist(b_name, "bind_shape_cylinder_radius"))
					{
						bd.shape.cylinder.m_radius = ini->r_float(b_name, "bind_shape_cylinder_radius");
					}
					if (ini->line_exist(b_name, "bind_shape_cylinder_radius_add"))
					{
						bd.shape.cylinder.m_radius += ini->r_float(b_name, "bind_shape_cylinder_radius_add");
					}
					if (ini->line_exist(b_name, "bind_shape_cylinder_height"))
					{
						bd.shape.cylinder.m_height = ini->r_float(b_name, "bind_shape_cylinder_height");
					}
					if (ini->line_exist(b_name, "bind_shape_cylinder_height_add"))
					{
						bd.shape.cylinder.m_height += ini->r_float(b_name, "bind_shape_cylinder_height_add");
					}
					if (ini->line_exist(b_name, "bind_shape_cylinder_pos"))
					{
						bd.shape.cylinder.m_center.set(ini->r_fvector3(b_name, "bind_shape_cylinder_pos"));
					}
					if (ini->line_exist(b_name, "bind_shape_cylinder_pos_add"))
					{
						bd.shape.cylinder.m_center.add(ini->r_fvector3(b_name, "bind_shape_cylinder_pos_add"));
					}
					if (ini->line_exist(b_name, "bind_shape_cylinder_dir"))
					{
						bd.shape.cylinder.m_direction.set(ini->r_fvector3(b_name, "bind_shape_cylinder_dir"));
					}
					if (ini->line_exist(b_name, "bind_shape_cylinder_dir_add"))
					{
						bd.shape.cylinder.m_direction.add(ini->r_fvector3(b_name, "bind_shape_cylinder_dir_add"));
					}
				}
			};
		}
	}

	CPHSkeleton::Spawn(e);

	// The scraper is a separate shell that follows the car. Put it into the
	// same collision group as the car body, otherwise the two shells collide
	// with each other and the contact damage receiver treats every overlap as
	// a strike against the car. Characters and ragdolls stay in other groups,
	// so the scraper still pushes them away.
	if (characters_scraper_shell != nullptr && m_pPhysicsShell != nullptr)
	{
		CGID ScraperGroup;
		if (m_pPhysicsShell->IsGroupObject())
		{
			ScraperGroup = m_pPhysicsShell->GetCLGroup();
		}
		else
		{
			ScraperGroup = RegisterGroup();
			m_pPhysicsShell->RegisterToCLGroup(ScraperGroup);
		}
		characters_scraper_shell->RegisterToCLGroup(ScraperGroup);
	}

	setEnabled						(TRUE);
	setVisible						(TRUE);
	PKinematics(Visual())->CalculateBones_Invalidate();
	PKinematics(Visual())->CalculateBones(TRUE);
	SetfHealth						(co->health);
	m_fuel							= co->fuel;
	// A server runtime created after the owner event already knows the owner
	// from the entity; adopt it so the next shedule_Update() does not clear it.
	m_net_owner						= co->Owner;
	b_exploded						= co->Exploded != 0;
	if (!m_has_saved_explosion_state)
	{
		m_saved_explosion_pending	= co->ExplosionPending != 0;
		m_saved_explosion_time		= co->ExplosionTime;
		m_has_saved_explosion_state	= true;
	}
									
	CDamagableItem::RestoreEffect();

	if (ini)
	{
		if (ini->section_exist("destroyed"))
			CPHDestroyable::Load(ini, "destroyed");

		if (ini->section_exist("visual_memory_definition"))
		{
			m_memory = new car_memory(this);
			m_memory->reload(ini->r_string("visual_memory_definition", "section"));
		}
	}

	shedule.t_min = shedule.t_max = 1;
	CInventoryOwner::net_Spawn(DC);
	Engine.Sheduler.Register(this, TRUE);

	// An offline car has no game-object save data, so fall back to the engine
	// and light state stored on the ALife server object.
	if (!m_has_saved_runtime_state && co != nullptr && (co->Engine != 0 || co->Light != 0))
	{
		m_saved_engine_on = co->Engine != 0;
		m_saved_lights_on = co->Light != 0;
		m_has_saved_runtime_state = true;
	}

	if (m_has_saved_runtime_state)
	{
		m_has_saved_runtime_state = false;
		RestoreEngineAndLights(m_saved_engine_on, m_saved_lights_on);
	}

	if (m_zero_health_explosion_timer)
	{
		if (m_has_saved_explosion_state)
		{
			m_has_saved_explosion_state = false;
			RestoreExplosionState();
		}
		else if (GetfHealth() <= 0.f && !CDelayedActionFuse::isActive())
		{
			StartExplosionTimer();
		}
	}
	else if (GetfHealth() <= 0.f)
	{
		// Legacy mode: time_to_explosion is the old health-drain fuse, and a
		// dead car explodes immediately.
		CarExplode();
	}

	return							(CScriptEntity::net_Spawn(DC) && R);
	
}

void CCar::ActorObstacleCallback					(bool& do_colide,bool bo1,CPHContact& cphc,SGameMtl* material_1,SGameMtl* material_2)	
{
	dContact& c = cphc.Native();
	if(!do_colide)
	{
		if(material_1&&material_1->Flags.test(SGameMtl::flActorObstacle))do_colide=true;
		if(material_2&&material_2->Flags.test(SGameMtl::flActorObstacle))do_colide=true;
	}
}

void CCar::CollisionDetectionCallback					(bool& do_colide,bool bo1,CPHContact& cphc,SGameMtl* material_1,SGameMtl* material_2)	
{
	dContact& c = cphc.Native();
	dxGeomUserData *l_pUD1 = retrieveGeomUserData(c.geom.g1);
	dxGeomUserData *l_pUD2 = retrieveGeomUserData(c.geom.g2);
	
	if(!l_pUD1) return;
	if(!l_pUD2) return;

	CPhysicsShellHolder *Collided_object = NULL;
	CPhysicsShellHolder *ME = smart_cast<CPhysicsShellHolder*>(l_pUD1->ph_ref_object);
	CPhysicsShellHolder *WHO = smart_cast<CPhysicsShellHolder*>(l_pUD2->ph_ref_object);
	Collided_object = ME ? ME : WHO ? WHO : NULL;
	CGameObject* Collided_gobject = smart_cast<CGameObject*>(Collided_object);
	if(!Collided_object || !Collided_object->m_pPhysicsShell || !Collided_gobject || Collided_gobject->getDestroy() || Collided_gobject->cast_actor() || Collided_gobject->cast_car() || Collided_gobject->cast_inventory_item())
	{
		do_colide = false;
		return;
	}
}

void CCar::CarBodySurfaceCallback(bool& do_colide, bool bo1, CPHContact& cphc, SGameMtl* material_1, SGameMtl* material_2)
{
	// Wheels are handled by WheellCollisionCallback, where the surface friction
	// override is applied before the wheel-specific multipliers.
	if (cphc.HasObjectCallback(bo1, &CCar::SWheel::WheellCollisionCallback))
		return;

	CPhysicsShellHolder* Holder = smart_cast<CPhysicsShellHolder*>(cphc.GetObject(bo1));
	CCar* Car = Holder ? smart_cast<CCar*>(Holder) : nullptr;
	if (!Car || Car->getDestroy())
		return;

	// The car surface table describes static level surfaces only. Other cars,
	// characters and dynamic props keep their normal material behaviour.
	CPhysicsShellHolder* Other = smart_cast<CPhysicsShellHolder*>(cphc.GetObject(!bo1));
	if (Other != nullptr)
	{
		// Characters already produce their own footsteps/hit sounds. Feeding
		// their contacts into the car body impact table made small movable
		// parts such as engine doors rattle audibly when the actor touched them.
		if (do_colide && Other != Car && Other->cast_actor() == nullptr)
		{
			Fvector CarVelocity;
			Fvector OtherVelocity;
			Fvector RelativeVelocity;
			Car->PHGetLinearVell(CarVelocity);
			Other->PHGetLinearVell(OtherVelocity);
			RelativeVelocity.sub(CarVelocity, OtherVelocity);
			const float RelativeSpeed = _abs(RelativeVelocity.dotproduct(cphc.GetNormal()));

			SGameMtl* CarMaterial = bo1 ? material_1 : material_2;
			SGameMtl* OtherMaterial = bo1 ? material_2 : material_1;
			Car->PlayDynamicCollisionSound(CarMaterial, OtherMaterial, cphc.GetPosition(), RelativeSpeed);
		}
		return;
	}

	SGameMtl* SurfaceMaterial = bo1 ? material_2 : material_1;
	if (!SurfaceMaterial)
		return;

	Car->m_body_surface_material = SurfaceMaterial;
	Car->m_body_surface_friction = cphc.GetFriction();
	Car->m_body_surface_flotation = SurfaceMaterial->fFlotationFactor;

	// While a wheel is in the water, UpdateWaterDrag() applies the drag for
	// the whole car. Suppress the body water contact flotation so the body and
	// the wheels do not fight each other when the body touches the surface.
	if (SurfaceMaterial->Flags.test(SGameMtl::flLiquid) && Car->WheelsInWater)
	{
		Car->m_body_surface_flotation = 1.f;
		cphc.SetFlotation(bo1, SurfaceMaterial, 1.f);
		return;
	}

	const SSurfaceParams* Params = Car->FindSurfaceParams(SurfaceMaterial);
	if (!Params)
		return;

	if (Params->HasFriction)
	{
		Car->m_body_surface_friction = Params->Friction;
		cphc.SetFriction(Params->Friction);
	}

	if (Params->HasFlotation)
	{
		Car->m_body_surface_flotation = Params->Flotation;
		cphc.SetFlotation(bo1, SurfaceMaterial, Params->Flotation);
	}
}

void CCar::PrepareSlideGeometry()
{
	const u64 Step = physics_world()->StepsNum();
	if (m_slide_geometry_valid && m_slide_geometry_step == Step)
		return;

	m_slide_geometry_step = Step;
	m_slide_geometry_valid = false;

	Fbox Box = BoundingBox();
	if (!Box.is_valid())
		return;

	Box.get_CD(m_slide_box_center, m_slide_box_half);
	m_slide_box_half.x = std::max(m_slide_box_half.x, 0.25f);
	m_slide_box_half.z = std::max(m_slide_box_half.z, 0.25f);

	m_slide_inv_xform.invert(XFORM());
	XFORM().transform_dir(m_slide_axis_x, Fvector().set(1.f, 0.f, 0.f));
	XFORM().transform_dir(m_slide_axis_z, Fvector().set(0.f, 0.f, 1.f));
	m_slide_axis_x.y = 0.f;
	m_slide_axis_z.y = 0.f;
	m_slide_axis_x.normalize_safe();
	m_slide_axis_z.normalize_safe();
	m_slide_geometry_valid = true;
}

bool CCar::PrepareSlideGeomBox(const CODEGeom* Geom, const Fmatrix& Form, const Fvector& Size,
	Fmatrix& OutInv, Fvector& OutHalf, Fvector& OutAxisX, Fvector& OutAxisZ)
{
	if (Geom == nullptr)
		return false;

	const u64 Step = physics_world()->StepsNum();
	SSlideGeomBox* Entry = nullptr;
	for (SSlideGeomBox& Candidate : m_slide_geom_cache)
	{
		if (Candidate.Geom == Geom)
		{
			Entry = &Candidate;
			break;
		}
	}

	if (Entry == nullptr)
	{
		m_slide_geom_cache.push_back(SSlideGeomBox());
		Entry = &m_slide_geom_cache.back();
		Entry->Geom = Geom;
	}

	if (Entry->Step != Step || !Entry->Valid)
	{
		Entry->Step = Step;
		Entry->Valid = false;
		Entry->Form = Form;
		Entry->Inv.invert(Form);
		Entry->Half.set(Size.x * 0.5f, Size.y * 0.5f, Size.z * 0.5f);
		Entry->Half.x = std::max(Entry->Half.x, 0.05f);
		Entry->Half.y = std::max(Entry->Half.y, 0.05f);
		Entry->Half.z = std::max(Entry->Half.z, 0.05f);
		Entry->Valid = true;
	}

	if (!Entry->Valid)
		return false;

	OutInv = Entry->Inv;
	OutHalf = Entry->Half;
	OutAxisX = Entry->Form.i;
	OutAxisZ = Entry->Form.k;
	OutAxisX.y = 0.f;
	OutAxisZ.y = 0.f;
	OutAxisX.normalize_safe();
	OutAxisZ.normalize_safe();
	return true;
}

void CCar::CarRamCallback(bool& do_colide, bool bo1, CPHContact& cphc, SGameMtl* material_1, SGameMtl* material_2)
{
	if (!do_colide)
		return;

	CPhysicsShellHolder* A = smart_cast<CPhysicsShellHolder*>(cphc.GetObject(true));
	CPhysicsShellHolder* B = smart_cast<CPhysicsShellHolder*>(cphc.GetObject(false));

	CCar* Car = nullptr;
	CPhysicsShellHolder* Other = nullptr;
	if (A != nullptr && A->cast_car() != nullptr)
	{
		Car = static_cast<CCar*>(A);
		Other = B;
	}
	else if (B != nullptr && B->cast_car() != nullptr)
	{
		Car = static_cast<CCar*>(B);
		Other = A;
	}

	if (Car == nullptr || Other == nullptr || Car->m_pPhysicsShell == nullptr)
		return;

	if (Other->cast_actor() != nullptr || Other->cast_car() != nullptr || Other->cast_inventory_item() != nullptr)
		return;

	// Living characters (mutants and NPCs) use the additive ram push.
	// Dead ragdolls and non-character objects are left to physics.
	CEntityAlive* Alive = Other->cast_entity_alive();
	if (Alive == nullptr || !Alive->g_Alive() || Other->getDestroy())
		return;

	CCharacterPhysicsSupport* Support = Other->character_physics_support();
	if (Support == nullptr || Support->movement() == nullptr)
		return;

	CPHMovementControl* Movement = Support->movement();
	if (!Movement->CharacterExist())
		return;

	const bool car_is_first = (A != nullptr && A->cast_car() != nullptr);
	const bool wheel_contact = cphc.HasObjectCallback(car_is_first, &CCar::SWheel::WheellCollisionCallback);

	// The car's velocity at the actual contact point includes its angular
	// motion, so a sideways or spinning hit is calculated correctly.
	CPhysicsElement* CarElement = Car->m_pPhysicsShell->get_ElementByStoreOrder(0);
	if (CarElement == nullptr)
		return;

	Fvector CarVelocity;
	CarElement->GetPointVel(CarVelocity, cphc.GetPosition());

	// The contact normal may be either way. Orient it from the car to the
	// mutant, then cache the contact for the movement manager.
	Fvector Normal = cphc.GetNormal();
	Fvector ToMutant;
	ToMutant.sub(Other->Position(), cphc.GetPosition());
	if (Normal.dotproduct(ToMutant) < 0.f)
		Normal.invert();

	Normal.y = 0.f;
	if (Normal.magnitude() < EPS_L)
	{
		Normal = ToMutant;
		Normal.y = 0.f;
	}
	if (Normal.magnitude() < EPS_L)
		return;
	Normal.normalize_safe();

	// Contact points on the far side of a deep overlap can produce a normal
	// that points into the car. Prefer the stable car-centre-to-mutant
	// direction in that case, otherwise a single contact set can push the
	// mutant back and forth between opposite normals.
	Fvector CenterDirection;
	CenterDirection.sub(Other->Position(), Car->Position());
	CenterDirection.y = 0.f;
	if (CenterDirection.magnitude() > EPS_L)
	{
		CenterDirection.normalize_safe();
		if (Normal.dotproduct(CenterDirection) < 0.25f)
			Normal = CenterDirection;
	}

	// The car collision is a box. Pick the nearest local side and use the
	// other horizontal local axis as the slide direction. This is more stable
	// than deriving a tangent from a noisy corner/edge contact normal.
	Fvector SlideAxis;
	SlideAxis.set(0.f, 0.f, 0.f);
	float MinSlideSpeed = 0.f;
	float SideBias = 0.f;

	// Minimum desired speed for the forced slide. Mutants use their normal
	// run speed; NPCs use the free/stand/run forward value from their
	// movement_speeds section. slide_scale is applied later.
	if (CBaseMonster* Monster = Other->cast_base_monster())
	{
		const SVelocityParam& Run = Monster->move().get_velocity(MonsterMovement::eVelocityParameterRunNormal);
		MinSlideSpeed = Run.velocity.linear;
	}
	else if (CAI_Stalker* Stalker = smart_cast<CAI_Stalker*>(Other))
	{
		MinSlideSpeed = Stalker->movement().free_run_speed();
	}

	Fmatrix GeomForm;
	Fvector GeomSize;
	u16 GeomBone = u16(-1);
	const CODEGeom* Geom = nullptr;
	Fmatrix SlideInv;
	Fvector SlideCenter;
	Fvector SlideHalf;
	Fvector SlideAxisX;
	Fvector SlideAxisZ;
	bool SlideBoxValid = false;
	bool NearEnd = false;

	const bool HasGeomBox = !wheel_contact && cphc.GetGeometryBox(car_is_first, GeomForm, GeomSize, &GeomBone, &Geom);
	if (HasGeomBox && Car->PrepareSlideGeomBox(Geom, GeomForm, GeomSize, SlideInv, SlideHalf, SlideAxisX, SlideAxisZ))
	{
		SlideCenter.set(0.f, 0.f, 0.f);
		SlideBoxValid = true;
	}
	else
	{
		Car->PrepareSlideGeometry();
		if (Car->m_slide_geometry_valid)
		{
			SlideInv = Car->m_slide_inv_xform;
			SlideCenter = Car->m_slide_box_center;
			SlideHalf = Car->m_slide_box_half;
			SlideAxisX = Car->m_slide_axis_x;
			SlideAxisZ = Car->m_slide_axis_z;
			SlideBoxValid = true;
		}
	}

	if (SlideBoxValid)
	{
		Fvector Local;
		SlideInv.transform_tiny(Local, cphc.GetPosition());
		Local.sub(SlideCenter);

		const float DX = Local.x / SlideHalf.x;
		const float DZ = Local.z / SlideHalf.z;

		bool XFace;
		if (std::fabs(DX) >= std::fabs(DZ) * 1.1f)
		{
			XFace = true;
		}
		else if (std::fabs(DZ) >= std::fabs(DX) * 1.1f)
		{
			XFace = false;
		}
		else
		{
			XFace = std::fabs(Normal.dotproduct(SlideAxisX)) >= std::fabs(Normal.dotproduct(SlideAxisZ));
		}

		NearEnd = std::fabs(XFace ? DZ : DX) > 0.85f;

		Fvector LocalSlide;
		if (XFace)
		{
			// side face -> slide along car forward/back
			LocalSlide.set(0.f, 0.f, 1.f); 
		}
		else
		{
			// front/rear face -> slide sideways
			LocalSlide.set(1.f, 0.f, 0.f); 
		}

		SideBias = Local.dotproduct(LocalSlide);

		SlideAxis = XFace ? SlideAxisZ : SlideAxisX;
		if (SlideAxis.magnitude() > EPS_L)
		{
			SlideAxis.normalize_safe();
		}
		else
		{
			SlideAxis.set(0.f, 0.f, 0.f);
		}
	}

	bool HasParentCollision = false;
	if (GeomBone != u16(-1))
	{
		IKinematics* Kinematics = PKinematics(Car->Visual());
		if (Kinematics != nullptr && GeomBone < Kinematics->LL_BoneCount())
		{
			u16 ParentBone = Kinematics->LL_GetData(GeomBone).GetParentID();
			while (ParentBone != BI_NONE)
			{
				CPhysicsElement* ParentElement = Car->PPhysicsShell()->get_Element(ParentBone);
				if (ParentElement != nullptr && ParentElement->has_geoms())
				{
					HasParentCollision = true;
					break;
				}
				ParentBone = Kinematics->LL_GetData(ParentBone).GetParentID();
			}
		}
	}

	if (SlideAxis.magnitude() <= EPS_L)
	{
		SlideAxis.crossproduct(Normal, Fvector().set(0.f, 1.f, 0.f));
		SlideAxis.y = 0.f;
		if (SlideAxis.magnitude() > EPS_L)
		{
			SlideAxis.normalize_safe();
		}
		else
		{
			SlideAxis.set(0.f, 0.f, 0.f);
		}
	}

	float StartPushSpeed = 0.f;
	if (Car->b_engine_on && Car->e_state_drive == CCar::drive && (Car->fwp || Car->bkp))
	{
		Fvector DriveDirection = Car->XFORM().k;
		DriveDirection.y = 0.f;
		DriveDirection.normalize_safe();
		if (Car->CurrentTransmission() == 0)
			DriveDirection.invert(); // Transmission 0 is reverse.
		if (DriveDirection.dotproduct(Normal) > 0.1f)
			StartPushSpeed = Car->m_ram_start_push_speed;
	}

	if (!Movement->RamPushScaleResolved())
	{
		Movement->ResolveRamPushScale(Alive->RamPushType());
	}

	float RamPushScale = Car->m_ram_push_scale;
	const float CharacterRamPushScale = Movement->RamPushScaleOverride();
	if (CharacterRamPushScale >= 0.f)
		RamPushScale = CharacterRamPushScale;

	CPHMovementControl::SCarContactParams Contact{};
	Contact.normal = Normal;
	Contact.car_velocity = CarVelocity;
	Contact.slide_axis = SlideAxis;
	Contact.separation_bias = Car->m_ram_separation_bias;
	Contact.ram_scale = RamPushScale;
	Contact.mutant_push_speed = Car->m_ram_mutant_push_speed;
	Contact.min_car_speed = Car->m_ram_min_speed;
	Contact.max_push_speed = Car->m_ram_max_push_speed;
	Contact.slide_scale = Car->m_ram_mutant_slide_scale;
	Contact.min_slide_speed = MinSlideSpeed;
	Contact.side_bias = SideBias;
	Contact.start_push_speed = StartPushSpeed;
	Contact.slide_lock_ms = Car->m_ram_mutant_slide_lock;
	Contact.slide_flip = Car->m_ram_mutant_slide_flip;
	Contact.slide_confirm_ms = Car->m_ram_mutant_slide_confirm;
	Contact.slide_memory_ms = Car->m_ram_mutant_slide_memory;
	Contact.body_contact = !wheel_contact;
	Contact.depth = cphc.GetDepth();
	Contact.geom_bone = GeomBone;
	Contact.near_end = NearEnd;
	Contact.has_parent_collision = HasParentCollision;
	Contact.duration_ms = static_cast<u32>(Car->m_ram_contact_memory);
	Contact.car_name = Car->cName();
	Contact.car_owned_by_actor = Car->OwnerActor() != nullptr;
	Movement->SetCarContact(Contact);
}

void CCar::SpawnInitPhysics(CSE_Abstract* D)
{
	CSE_PHSkeleton* so = smart_cast<CSE_PHSkeleton*>(D);
	R_ASSERT(so);
	ParseDefinitions(); // parse ini filling in m_driving_wheels,m_steering_wheels,m_breaking_wheels
	LoadBoneMap();		// fill in bone_map
	CreateSkeleton(D);	// creates m_pPhysicsShell
	IKinematics* K = smart_cast<IKinematics*>(Visual());
	CInifile* ini = K->LL_UserData();
	K->CalculateBones_Invalidate(); // this need to call callbacks
	K->CalculateBones(TRUE);
	Init(); // inits m_driving_wheels,m_steering_wheels,m_breaking_wheels values using recieved in ParceDefinitions & from bone_map
	PPhysicsShell()->add_ObjectContactCallback(ActorObstacleCallback);
	PPhysicsShell()->add_ObjectContactCallback(CarBodySurfaceCallback);
	PPhysicsShell()->add_ObjectContactCallback(CarRamCallback);
	SetDefaultNetState(so);
	CPHUpdateObject::Activate();

	if (ini)
	{
		CreateCharacterScraper(K, ini);
		CreateCarTurrets(ini);
	}

	ApplyBonePhysicsParams(K, ini);

	if (!so->_flags.test(CSE_PHSkeleton::flSavedData))
	{
		SwitchEngineDoors();
	}
	else
	{
		for (SEngineDoor& Door : engine_door)
		{
			Door.Hold();
		}
	}

	BindGaugeAndSuspensionCallbacks(K, ini);

	NeutralDrive();
	PressBreaks();

	m_pPhysicsShell->Activate(XFORM(), 0, XFORM());

	UpdateDashboardTelemetry();
	smart_cast<IKinematics*>(Visual())->CalculateBones_Invalidate();
	smart_cast<IKinematics*>(Visual())->CalculateBones(TRUE);

	m_pPhysicsShell->applyForce({0.f, 0.f, 0.f}, 0.00001f);

	for (auto& Door : m_doors)
	{
		Door.second.BuildExitArea();
	}

	m_pPhysicsShell->GetGlobalTransformDynamic(&XFORM());
	StoreAllElementSpawnLocalTransforms();
}

void CCar::CreateCharacterScraper(IKinematics* K, CInifile* ini)
{
	if (!ini->line_exist("car_definition", "character_scraper"))
	{
		return;
	}

	characters_scraper_shell = P_create_Shell();
	CPhysicsElement* RootElement = P_create_Element();
	bool HasGeometry = false;

	for (auto& Bone : bone_map)
	{
		const u16 BoneId = Bone.first;
		if (BoneId >= bones_bind_forms.size())
		{
			continue;
		}

		Fobb BoneBox = K->LL_GetBox(BoneId);
		if (BoneBox.m_halfsize.magnitude() < EPS_L)
		{
			continue;
		}

		Fobb LocalBox;
		LocalBox.transform(BoneBox, bones_bind_forms[BoneId]);
		LocalBox.m_halfsize.add(0.05f);

		RootElement->add_Box(LocalBox);
		HasGeometry = true;
	}

	if (!HasGeometry)
	{
		Fobb FallbackBox;
		BoundingBox().get_CD(FallbackBox.m_translate, FallbackBox.m_halfsize);
		FallbackBox.m_halfsize.add(0.15f);
		FallbackBox.m_rotate.identity();
		RootElement->add_Box(FallbackBox);
	}

	characters_scraper_shell->add_Element(RootElement);

	characters_scraper_shell->SetIgnoreStatic();
	characters_scraper_shell->set_ApplyByGravity(FALSE);
	characters_scraper_shell->setMass(50.f);
	characters_scraper_shell->SetMaterial(K->LL_GetData(K->LL_GetBoneRoot()).game_mtl_idx);
	characters_scraper_shell->set_PhysicsRefObject(nullptr);
	characters_scraper_shell->add_ObjectContactCallback(CollisionDetectionCallback);
	characters_scraper_shell->SetPrefereExactIntegration();
	characters_scraper_shell->mXFORM.set(XFORM());
	characters_scraper_shell->Activate();
}

void CCar::CreateCarTurrets(CInifile* ini)
{
	if (ini->section_exist("mounted_weapon_definition"))
		m_car_weapons.push_back(new CCarTurret(this, "mounted_weapon_definition"));

	for (int i = 0; i < m_car_weapon_slots; ++i)
	{
		string128 MountedWeaponSect;
		xr_sprintf(MountedWeaponSect, "mounted_weapon_definition_%d", i);
		if (ini->section_exist(MountedWeaponSect))
			m_car_weapons.push_back(new CCarTurret(this, MountedWeaponSect));
	}
}

void CCar::ApplyBonePhysicsParams(IKinematics* K, CInifile* ini)
{
	for (auto& Bone : bone_map)
	{
		if (Bone.second.element)
		{
			LPCSTR b_name = K->LL_BoneName_dbg(Bone.second.element->m_SelfID);
			if (ini->section_exist(b_name))
			{
				if (ini->line_exist(b_name, "linear_factor") && ini->line_exist(b_name, "angular_factor"))
				{
					float linear_factor = default_k_l * ini->r_float(b_name, "linear_factor");
					float angular_factor = default_k_w * ini->r_float(b_name, "angular_factor");
					Bone.second.element->SetAirResistance(linear_factor, angular_factor);
				}
				if (ini->line_exist(b_name, "linear_limit") && ini->line_exist(b_name, "angular_limit"))
				{
					float linear_limit = default_l_limit * ini->r_float(b_name, "linear_limit");
					float angular_limit = default_w_limit * ini->r_float(b_name, "angular_limit");
					Bone.second.element->set_DynamicLimits(linear_limit, angular_limit);
				}
				if (ini->line_exist(b_name, "linear_scale") && ini->line_exist(b_name, "angular_scale"))
				{
					float linear_scale = 1.01f * ini->r_float(b_name, "linear_scale");
					float angular_scale = 1.01f * ini->r_float(b_name, "angular_scale");
					Bone.second.element->set_DynamicScales(linear_scale, angular_scale);
				}

				if (Bone.second.joint)
				{
					float velocity_ = 0.0f;
					float force_ = 0.0f;
					int axis_ = -1;
					if (ini->line_exist(b_name, "joint_vel"))
						velocity_ = ini->r_float(b_name, "joint_vel");
					if (ini->line_exist(b_name, "joint_force"))
						force_ = ini->r_float(b_name, "joint_force");
					if (ini->line_exist(b_name, "joint_axis"))
						axis_ = ini->r_s32(b_name, "joint_axis");

					if (ini->line_exist(b_name, "joint_vel") || ini->line_exist(b_name, "joint_force"))
					{
						if (ini->line_exist(b_name, "headlight_hideaway"))
							headlight_hideaways.push_back(SHeadlightHideaway(Bone.second.joint, velocity_, force_, axis_));
						else if (ini->line_exist(b_name, "engine_door"))
						{
							SEngineDoor Door(this, Bone.second.joint, velocity_, force_, axis_);
							Door.bone_id = Bone.first;
							Door.open_when_off = ini->read_if_exists<bool>(b_name, "engine_door_open_when_off", true);
							Door.closed_local = Bone.first < bones_bind_forms.size()
								? bones_bind_forms[Bone.first] : Fidentity;
							Fmatrix InvCar = XFORM();
							InvCar.invert();
							Fvector WorldAxis;
							Bone.second.joint->GetAxisDirDynamic(0, WorldAxis);
							InvCar.transform_dir(Door.axis_local, WorldAxis);
							Door.axis_local.normalize();
							Fvector WorldAnchor;
							Bone.second.joint->GetAnchorDynamic(WorldAnchor);
							InvCar.transform_tiny(Door.anchor_local, WorldAnchor);
							Door.bind_angle = dJointGetHingeAngle(Bone.second.joint->GetDJoint());

							float Lo = 0.f;
							float Hi = 0.f;
							Bone.second.joint->GetLimits(Lo, Hi, 0);
							if (_abs(Lo) > _abs(Hi))
							{
								Door.opened_angle = Lo;
								Door.closed_angle = Hi;
							}
							else
							{
								Door.opened_angle = Hi;
								Door.closed_angle = Lo;
							}
							engine_door.push_back(Door);
						}
						else
							Bone.second.joint->SetForceAndVelocity(force_, velocity_, axis_);
					}

					if (ini->line_exist(b_name, "return_force"))
					{
						const float ReturnForce = ini->r_float(b_name, "return_force");
						if (ReturnForce > 0.f)
						{
							const float DefaultDamping = 2.f * sqrtf(ReturnForce * ReturnBoneNominalInertia);
							const float ReturnDamping = ini->read_if_exists<float>(b_name, "return_damping", DefaultDamping);
							return_bones.push_back(SReturnBone(Bone.second.joint, Bone.second.element, ReturnForce, ReturnDamping));
						}
					}
				}
			}
		}
	}
}

void CCar::BindGaugeAndSuspensionCallbacks(IKinematics* K, CInifile* ini)
{
	for (auto& Bone : *K->LL_Bones())
	{
		const char* Section = Bone.first.c_str();
		if (!ini->section_exist(Section))
			continue;

		const u16 BoneId = Bone.second;
		Dashboard.BindBone(*K, *ini, Section, BoneId);
		if (ini->line_exist(Section, "suspension"))
			BindSuspension(Section, BoneId, K, ini);
	}
}

void CCar::UpdateDashboardTelemetry()
{
	if (Dashboard.Empty())
		return;

	SCarTelemetry Telemetry;
	Telemetry.HasDriveWheels = !m_driving_wheels.empty();
	if (Telemetry.HasDriveWheels)
	{
		float Speed = 0.f;
		for (auto& WheelDrive : m_driving_wheels)
			Speed += _abs(WheelDrive.ASpeed()) * WheelDrive.pwheel->radius;
		Telemetry.DriveWheelsSpeed = Speed / m_driving_wheels.size();
	}

	Telemetry.SpeedKmh = GetSpeedKmH();
	Telemetry.Rpm = m_current_rpm;
	Telemetry.MinRpm = m_min_rpm;
	Telemetry.MaxRpm = m_max_rpm;
	Telemetry.EngineGaugeScale = GetDriveFeedback().Pitch;
	Telemetry.FuelRatio = m_fuel / m_fuel_tank;
	Telemetry.BrakeElapsed = Device.fTimeGlobal - m_break_start;
	Telemetry.BrakeTime = m_break_time;
	Telemetry.TransmissionSwitchDelay = m_transmission_switch_delay;
	Telemetry.Gear = m_current_transmission_num;
	Telemetry.EngineOn = b_engine_on;
	Telemetry.Drive = e_state_drive == drive;
	Telemetry.TransmissionSwitching = IsTransmissionSwitching();
	// The brake flag alone is not enough: the burnout state sets it even on an
	// AWD car, where no non-driven wheel can lock. Require the actual brake
	// state cached by the physics step, as the stop lights do.
	Telemetry.Brakes = b_breaks && m_brake_effects_active;
	Telemetry.HasDriver = Owner() != nullptr && IsDriverSeat();
	Dashboard.SetTelemetry(Telemetry);
}

void CCar::BindSuspension(const char* Section, u16 BoneId, IKinematics* K, CInifile* ini)
{
	LPCSTR first_bone_name = ini->read_if_exists<str_c>(Section, "first_wheel", "BI_NONE");
	LPCSTR second_bone_name = ini->read_if_exists<str_c>(Section, "second_wheel", "BI_NONE");
	bool steer = ini->read_if_exists<bool>(Section, "steer", true);
	bool move = ini->read_if_exists<bool>(Section, "move", true);
	float suspension_offset = ini->read_if_exists<float>(Section, "suspension_offset", 0.f);
	float steer_factor = ini->read_if_exists<float>(Section, "steer_factor", 1.f);
	m_suspension_params.push_back(xr_make_unique<Suspension_struct>(this, K->LL_BoneID(first_bone_name), K->LL_BoneID(second_bone_name), suspension_offset, steer, move, steer_factor));
	m_suspension_bones.push_back(BoneId);
	K->LL_GetBoneInstance(BoneId).set_callback(bctCustom, cb_Suspension, m_suspension_params.back().get());
}

void	CCar::net_Destroy()
{
	VisualLightsReady = false;
	DashboardNeedleState = NeedleLight::Unbound;

	if (CActor* Driver = OwnerActor(); Driver != nullptr && !Driver->getDestroy())
	{
		// Destroying the local player's car must restore the hidden or frozen
		// driver state. Leave through the normal detach path while the car is
		// still intact, but only when the game UI is available: detach_Actor()
		// touches the car panel and is also called during level teardown.
		if (Driver == g_actor && CurrentGameUI() != nullptr)
		{
			Driver->detach_Vehicle();
		}
		else
		{
			RestoreDriverOnExit();
		}
	}

	SyncServerRuntimeState();
#ifdef DEBUG
	DBgClearPlots();
#endif
	IKinematics* pKinematics = smart_cast<IKinematics*>(Visual());
	if (pKinematics != nullptr)
	{
		auto ResetCallback = [pKinematics](u16 BoneId)
		{
			if (BoneId != BI_NONE)
				pKinematics->LL_GetBoneInstance(BoneId).reset_callback();
		};

		for (u16 BoneId : m_steers)
		{
			ResetCallback(BoneId);
		}
		Dashboard.Unbind(pKinematics);
		for (u16 BoneId : m_suspension_bones)
		{
			ResetCallback(BoneId);
		}

		for (const auto& Door : m_doors)
		{
			if (Door.first == BI_NONE || Door.first >= pKinematics->LL_BoneCount())
				continue;
			CBoneInstance& BI = pKinematics->LL_GetBoneInstance(Door.first);
			if (BI.callback_type() == bctCustom && BI.callback() == SDoor::ClosedBoneCallback)
				BI.reset_callback();
		}
	}
	Dashboard.Unbind(nullptr);
	m_suspension_params.clear();
	m_suspension_bones.clear();
	return_bones.clear();
	m_lights.TurnOffLights();
	m_stoplights.TurnOffLights();
	m_indoorlights.TurnOffLights();
	m_enginelights.TurnOffLights();
	m_reverselights.TurnOffLights();
	CScriptEntity::net_Destroy();
	inherited::net_Destroy();
	CExplosive::net_Destroy();
	CInventoryOwner::net_Destroy();
	if(m_pPhysicsShell)
	{
		m_pPhysicsShell->Deactivate();
		m_pPhysicsShell->ZeroCallbacks();
		xr_delete(m_pPhysicsShell);
	}
	const bool WasOwned = Owner() != nullptr;
	CHolderCustom::detach_Actor();
	if (WasOwned)
	{
		ResetCabinSound();
	}
	ClearExhausts();
	for (auto& i_w : m_wheels_map)
	{
		if (i_w.second.tire_drive._p)
			i_w.second.tire_drive.destroy();
		if (i_w.second.tire_drive_damaged._p)
			i_w.second.tire_drive_damaged.destroy();
	}
	DestroyDriverHands();
	m_wheels_map.clear();
	m_steering_wheels.clear();
	m_driving_wheels.clear();
	m_exhausts.clear();
	m_steers.clear();
	m_indoor_l_available_doors.clear();
	m_breaking_wheels.clear();
	engine_door.clear();
	headlight_hideaways.clear();
	for (auto& i_d : m_doors)
	{
		i_d.second.snd_door_open.destroy();
		i_d.second.snd_door_close.destroy();
	}
	m_doors_update.clear();
	m_doors_recurs.clear();
	m_doors.clear();
	m_gear_ratious.clear();
	ClearCarWeapons();
	if (m_car_sound != nullptr)
		m_car_sound->Destroy();
	CPHUpdateObject::Deactivate();
	CPHSkeleton::RespawnInit();
	m_damage_particles.Clear();
	CPHDestroyable::RespawnInit();
	CPHCollisionDamageReceiver::Clear();
	bone_map.clear();
	
	b_breaks = false;
	Engine.Sheduler.Unregister(this);
}

void CCar::DestroyCharacterScraper()
{
	if (!characters_scraper_shell)
		return;

	characters_scraper_shell->Deactivate();
	characters_scraper_shell->ZeroCallbacks();
	xr_delete(characters_scraper_shell);
	characters_scraper_shell = nullptr;
}

void CCar::net_Save(NET_Packet& P)
{
	inherited::net_Save(P);
	SaveNetState(P);
	P.w_float(m_fuel);
}

bool CCar::net_SaveRelevant()
{
	return TRUE;
}

void CCar::SaveNetState(NET_Packet& P)
{
	CPHSkeleton::SaveNetState	   (P);
	P.w_vec3(Position());
	Fvector Angle;
	XFORM().getXYZ(Angle);
	P.w_vec3(Angle);
	{
		P.w_u16(u16(m_doors.size()));
		for (auto& Door : m_doors)
		{
			Door.second.SaveNetState(P);
			// Matches CSE_ALifeCar::data_load: the client-save packet carries
			// the maximum after every state so the server entity stores it.
			if (g_SpawnWriteVersion >= SPAWN_VERSION_CAR_PART_MAX_HEALTH)
				P.w_float(Door.second.GetMaxHealth());
		}
	}

	{
		P.w_u16(u16(m_wheels_map.size()));
		for (auto& Wheel : m_wheels_map)
		{
			Wheel.second.SaveNetState(P);
			if (g_SpawnWriteVersion >= SPAWN_VERSION_CAR_PART_MAX_HEALTH)
				P.w_float(Wheel.second.GetMaxHealth());
		}
	}
	P.w_float(GetfHealth());
}

void CCar::RestoreNetState(CSE_PHSkeleton* po)
{
	if (!po->_flags.test(CSE_PHSkeleton::flSavedData))
	{
		return;
	}

	const bool SavedEnabled = po->_flags.test(CSE_PHSkeleton::flActive);

	const bool SavedShellApplied = po->saved_bones.bones.size() == size_t(PHGetSyncItemsNumber());

	const Fvector SavedMin = po->saved_bones.get_min();
	const Fvector SavedMax = po->saved_bones.get_max();
	Fvector SavedRange;
	SavedRange.sub(SavedMax, SavedMin);
	constexpr float MaxSaneSavedRange = 25.f;
	const bool SavedRangeSane =
		SavedRange.x <= MaxSaneSavedRange &&
		SavedRange.y <= MaxSaneSavedRange &&
		SavedRange.z <= MaxSaneSavedRange;
	if (!SavedRangeSane)
	{
		Msg("! [car-load] %s: degraded saved element range (%.1f, %.1f, %.1f); wheels reset, re-save the game",
			cName().c_str(),
			SavedRange.x,
			SavedRange.y,
			SavedRange.z);
	}

	CPHSkeleton::RestoreNetState(po);

	CSE_ALifeCar* co = smart_cast<CSE_ALifeCar*>(po);
	if (co != nullptr)
	{
		size_t DoorIndex = 0;
		for (auto& Door : m_doors)
		{
			if (DoorIndex >= co->door_states.size())
			{
				break;
			}
			Door.second.RestoreNetState(co->door_states[DoorIndex++], true);
		}

		size_t WheelIndex = 0;
		for (auto& Wheel : m_wheels_map)
		{
			if (WheelIndex >= co->wheel_states.size())
			{
				break;
			}
			Wheel.second.RestoreNetState(co->wheel_states[WheelIndex++], true);
		}
	}

	Fmatrix RestoredForm;
	PPhysicsShell()->GetGlobalTransformDynamic(&RestoredForm);
	XFORM().set(RestoredForm);

	const bool SavedWheelsTrusted = RestoreAllElementSpawnLocalTransforms(RestoredForm, SavedRangeSane);
	PPhysicsShell()->GetGlobalTransformDynamic(&RestoredForm);
	XFORM().set(RestoredForm);

	if (!SavedShellApplied || !SavedWheelsTrusted)
	{
		ResolveLoadPenetration();
	}

	if (SavedEnabled)
	{
		PPhysicsShell()->Enable();
	}
	else
	{
		PPhysicsShell()->Disable();
	}

	if (co != nullptr)
	{
		RestoreServerPose(co);
	}

	PPhysicsShell()->GetGlobalTransformDynamic(&RestoredForm);
	XFORM().set(RestoredForm);

	const bool EngineOn = m_has_saved_runtime_state ? m_saved_engine_on : b_engine_on;
	for (SEngineDoor& Door : engine_door)
	{
		Door.ApplyEngineDoorState(EngineOn);
	}

	for (auto& Door : m_doors)
	{
		if (Door.second.state != SDoor::closed && Door.second.state != SDoor::broken)
		{
			Door.second.RebuildFromSavedOrientation();
		}
	}

	PKinematics(Visual())->CalculateBones_Invalidate();
	PKinematics(Visual())->CalculateBones(TRUE);

	PKinematics(Visual())->CalculateBones_Invalidate();
	PKinematics(Visual())->CalculateBones(TRUE);
}

void CCar::SetDefaultNetState(CSE_PHSkeleton* po)
{
	if(po->_flags.test(CSE_PHSkeleton::flSavedData))return;
	for (auto& i : m_doors)
	{
		i.second.SetDefaultNetState();
	}
}

void CCar::shedule_Update(u32 dt)
{
	// The occupying client is authoritative for the car state in FreeMP. The
	// server has no actor attached, so it receives the values by event.
	if (OnClient())
		ReportServerState();

	if (Level().Server && !getDestroy() && !b_exploded)
	{
		if (CSE_Abstract* DC = Level().Server->ID_to_entity(ID()))
		{
			if (CSE_ALifeCar* secar = smart_cast<CSE_ALifeCar*>(DC))
			{
				Fvector xyz;
				XFORM().getXYZ(xyz);
				secar->o_Angle.set(xyz);
				secar->o_Position.set(Position());

				// The object broadcast reads the entity, not this runtime car.
				// Copy the seat (0 is the driver, 1..N passengers) so a local
				// seat change of the server-side owner reaches the clients.
				const s16 WireSeat = m_current_seat >= DriverSeat ? m_current_seat : DriverSeat;
				secar->Seat = u8(WireSeat + 1);

				const bool LocalActor = OwnerActor() != nullptr;
				secar->Owner = LocalActor ? OwnerActor()->ID() : m_net_owner;

				// The host drives this car itself, so its server-side runtime is
				// the authority. A car driven by a remote client keeps the values
				// applied from GAME_EVENT_MP_CAR_STATE.
				if (LocalActor)
				{
					secar->Engine = b_engine_on ? 1 : 0;
					secar->Light = m_lights.IsOn() ? 1 : 0;
					secar->Transmission = u32(m_current_transmission_num);
					secar->health = GetfHealth();
					secar->fuel = m_fuel;

					secar->door_states.clear();
					secar->door_states.reserve(m_doors.size());
					for (auto& Door : m_doors)
					{
						CSE_ALifeCar::SDoorState State;
						State.open_state = u8(Door.second.state);
						State.health = Door.second.GetHealth();
						State.MaxHealth = Door.second.GetMaxHealth();
						secar->door_states.push_back(State);
					}

					secar->wheel_states.clear();
					secar->wheel_states.reserve(m_wheels_map.size());
					for (auto& Wheel : m_wheels_map)
					{
						CSE_ALifeCar::SWheelState State;
						State.health = Wheel.second.GetHealth();
						State.MaxHealth = Wheel.second.GetMaxHealth();
						secar->wheel_states.push_back(State);
					}
				}
			}
		}
	}
	CInventoryOwner::UpdateInventoryOwner(dt);

	for (CCarTurret* CWPB : m_car_weapons)
	{
		CWPB->DropEmptyAmmoBoxes();
	}

	inherited::shedule_Update(dt);
	if (CPHDestroyable::Destroyed())
	{
		CPHDestroyable::SheduleUpdate(dt);
	}
	else
	{
		CPHSkeleton::Update(dt);
	}

	if (b_exploded)
	{
		DestroyCharacterScraper();
	}

	if (CDelayedActionFuse::isActive() && CDelayedActionFuse::Update(GetfHealth()))
	{
		CarExplode();
	}

	if (b_exploded && !m_explosion_flags.test(flExploding) && !getEnabled()) //! m_bExploding
	{
		setEnabled(TRUE);
	}
#ifdef DEBUG
	DbgSheduleUpdate();
#endif
}

void CCar::LoadDriverHands()
{
	CCarDriverHands::SLoadParams Params;
	if (OwnerActor() != nullptr && !m_steers.empty())
	{
		Params.CarSection = cNameSect_str();
		Params.CarKinematics = PKinematics(Visual());
		Params.DefaultSteerBone = m_steers.front();
	}

	DriverHands.Load(Params, CCarDriverHands::ResolveSection(OwnerActor()));
}

void CCar::DestroyDriverHands()
{
	DriverHands.Destroy();
}

void CCar::UpdateDriverHands()
{
	CActor* Driver = OwnerActor();
	if (Driver == nullptr || !IsDriverSeat() || !Driver->IsMyCamera() || !HUDView() || IsGunnerActive())
	{
		DriverHands.Hide();
		return;
	}

	// The hands model follows the player's equipped outfit. Reload it when
	// the player's HUD hands section changes while sitting in the car.
	if (CCarDriverHands::ResolveSection(Driver) != DriverHands.SourceSection())
		LoadDriverHands();

	CCarDriverHands::SFrameParams Params;
	Params.CarSection = cNameSect_str();
	Params.CarKinematics = PKinematics(Visual());
	Params.CarXform = XFORM();
	Params.SeatXform.mul_43(XFORM(), m_sits_transforms);
	Params.VisualRotation = m_driver_first_person_escape_rotation;
	Params.SteerAngle = m_steer_angle;

	const float EffectiveSwitchDelay = m_transmission_switch_delay * (m_nitro_engage ? m_nitro_switch_boost : 1.f);
	Params.TransmissionSwitching = IsTransmissionSwitching();
	Params.ReverseSwitching = m_gear_switch_reverse;
	// Keep the hand on the lever through the instrument's start delay as well,
	// otherwise a gear_delay longer than the switch would release the hand
	// before the lever has even started moving.
	Params.TransmissionSwitchEnd = m_transmission_switch_time + EffectiveSwitchDelay + Dashboard.GearDelay();
	DriverHands.Update(Params);
}

void CCar::RenderDriverHands()
{
	if (OwnerActor() == nullptr || !IsDriverSeat() || !OwnerActor()->IsMyCamera() || !HUDView() || IsGunnerActive())
		return;

	DriverHands.Render();
}

void CCar::UpdateDriverFirstPersonEscape()
{
	// The hands model follows the torso's seat-local yaw while the feet and grips stay anchored.
	float EscapeRotation = 0.f;
	CActor* Driver = OwnerActor();
	if (Driver != nullptr &&
		Driver->IsMyCamera() &&
		m_driver_first_person_escape_angle > 0.f &&
		HasFirstCam() &&
		!IsGunnerActive())
	{
		// Measure the camera in the model's local frame. The model turns about
		// its own vertical axis, so a local angle keeps the rotation and the
		// measured angle on the same axis even when the seat bone is not aligned
		// with the car body.
		Fmatrix ModelInverse = Driver->XFORM();
		ModelInverse.invert();

		Fvector LocalLook;
		ModelInverse.transform_dir(LocalLook, active_camera->vDirection);

		const float Yaw = atan2f(LocalLook.x, LocalLook.z);
		const float Threshold = deg2rad(m_driver_first_person_escape_angle);
		if (fabsf(Yaw) > Threshold)
		{
			// Turn in the same direction as the camera. Subtracting the
			// threshold instead of using the full yaw keeps the rotation
			// continuous when the camera crosses it.
			EscapeRotation = Yaw > 0.f ? Yaw - Threshold : Yaw + Threshold;
		}
	}

	m_driver_first_person_escape_rotation = EscapeRotation;
	if (Driver != nullptr)
	{
		Driver->SetVehicleVisualRotation(EscapeRotation);
	}
}

CCarTurret* CCar::FindActiveGunner()
{
	for (CCarTurret* Turret : m_car_weapons)
	{
		if (Turret != nullptr && Turret->IsActive() && Turret->HasGunnerPlace())
			return Turret;
	}
	return nullptr;
}

CCarTurret* CCar::FindActiveLookTurret()
{
	// The third-person look cameras orbit whichever turret the player is
	// using. A remote turret has no gunner_place_bone, so this search must not
	// go through the gunner state.
	for (CCarTurret* Turret : m_car_weapons)
	{
		if (Turret != nullptr && Turret->IsActive() && Turret->HasLookCameraPivot())
			return Turret;
	}
	return nullptr;
}

void CCar::ApplyPendingTurret()
{
	if (m_pending_turret_index == u16(-1))
		return;

	// Keep the pending index until the driver is actually attached, otherwise
	// a load that happens before the holder callback would lose it.
	if (OwnerActor() == nullptr)
		return;

	const u16 Index = m_pending_turret_index;
	m_pending_turret_index = u16(-1);

	// The turret active flag is runtime-only, so the saved turret is restored
	// here, once the driver is attached to this car.
	if (Index >= m_car_weapons.size())
		return;

	CCarTurret* Turret = m_car_weapons[Index];
	if (Turret != nullptr)
		Turret->Action(CCarTurret::eWpnActivate, 1);
}

void CCar::UpdateGunnerState()
{
	CActor* Driver = OwnerActor();
	ApplyPendingTurret();
	CCarTurret* NewGunner = Driver != nullptr ? FindActiveGunner() : nullptr;
	if (NewGunner && !NewGunner->UpdateGunnerPlace(Driver))
	{
		NewGunner = nullptr;
	}

	if (NewGunner == m_gunner_turret)
		return;

	m_gunner_turret = NewGunner;
	m_steer_anim_state = 0;
	if (Driver)
	{
		if (NewGunner)
		{
			Driver->EnterGunnerPose(NewGunner->GunnerAnimation());
		}
		else
		{
			Driver->XFORM().mul_43(XFORM(), CurrentSeatTransform());
			Driver->LeaveGunnerPose();
			Driver->ReapplyVehicleVisual();
		}
		UpdateInteriorSoundFactor(HasFirstCam());
	}
}

void CCar::UpdateEx			(float fov) 
{
	#ifdef DEBUG
	DbgUbdateCl();
	#endif

	if (m_pending_camera_view && Owner() != nullptr)
	{
		m_pending_camera_view = false;
		OnCameraChange(saved_camera);
	}

	VisualUpdate(fov);
	for (CCarTurret* Turret : m_car_weapons)
	{
		Turret->UpdateCL();
	}
	// Anchor to the interpolated car and this frame's turret bones before IK
	// can sample a standing pose. Continued rotation preserves planted feet.
	UpdateGunnerState();
	UpdateDriverFirstPersonEscape();
	if (!IsGunnerActive())
		UpdateSteerAnimation();
	UpdateDriverHands();
	for (CCarTurret* CWPB : m_car_weapons)
	{
		if(CWPB->IsActive() && OwnerActor())
		{
			if(active_camera->tag == EctFirstCam && CWPB->CameraEnabled() && OwnerActor()->IsMyCamera())
			{
				CWPB->cam_Update(fov);
				return;
			}
			CCameraBase* C = active_camera;
			collide::rq_result RQ = GetPickResult(C->Position(), C->Direction(), 1000.0f, this);
			Fvector target_position = Fvector(C->Position()).add(Fvector(C->Direction()).mul(RQ.range));
			CWPB->SetParam(CCarTurret::eWpnDesiredPos, target_position);
		}
	}
	if (OwnerActor() && OwnerActor()->IsMyCamera())
	{
		if (active_camera->tag == EctFiveCam)
		{
			// Keep the world position and only aim at the car centre. This turns
			// the fifth camera into a fixed tracking point; running the orbit
			// camera update would move it with the car instead.
			Fvector DestPos;
			XFORM().transform_tiny(DestPos, bind_center);

			Fvector DestDir;
			DestDir.sub(DestPos, active_camera->Position());
			safe_normalize(DestDir);

			active_camera->vDirection.set(DestDir);
			active_camera->vNormal.set(0.f, 1.f, 0.f);

			Level().Cameras().UpdateFromCamera(active_camera);
			Level().Cameras().ApplyDevice(Device.fViewportNear);
		}
		else
		{
			cam_Update(Device.fTimeDelta, fov);
		}
	}
}

CCameraBase* CCar::Camera()
{
	for (CCarTurret* CWPB : m_car_weapons)
	{
		if(CWPB->IsActive())
		{
			if(active_camera->tag == EctFirstCam && CWPB->CameraEnabled() && OwnerActor() && OwnerActor()->IsMyCamera())
				return CWPB->Camera();
		}
	}
	return active_camera;
}

bool CCar::AlwaysTheCrow()
{
	bool crow = !!OwnerActor();
	for (CCarTurret* CWPB : m_car_weapons)
	{
		if(CWPB->IsActive())
			crow = TRUE;
	}

	return crow;
}

void CCar::StampGrassTrample()
{
	if (m_pPhysicsShell == nullptr || !::Render->detail_trample_enabled())
		return;

	constexpr u32 ContactTimeout = 100;

	// A car without a recent wheel contact is airborne; the shell fallback
	// below is only for parked cars whose physics is disabled.
	if (m_pPhysicsShell->isEnabled() && Device.dwTimeGlobal - m_last_contact_time > ContactTimeout)
		return;

	// A moving car leaves a new footprint when it advances far enough or turns;
	// a stationary one is refreshed once per second so the grass stays pressed.
	const Fvector Position = XFORM().c;
	Fvector Forward = XFORM().k;
	Forward.y = 0.f;
	const float ForwardLength = Forward.magnitude();
	if (ForwardLength <= EPS)
		return;
	Forward.mul(1.f / ForwardLength);

	constexpr float TurnCosThreshold = 0.995f;
	constexpr u32 RefreshInterval = 1000;

	float InstantPress = GetSpeedKmH() / TrampleInstantSpeedKmH;
	clamp(InstantPress, 0.f, 1.f);

	// The faster the car, the shorter the gap between footprints; at the
	// instant speed the grass is already pressed when the mark is applied.
	const float MoveThreshold = 0.5f - 0.25f * InstantPress;
	const bool Moved = m_grass_trample_position.distance_to_sqr(Position) >= MoveThreshold * MoveThreshold;
	const bool Turned = m_grass_trample_forward.dotproduct(Forward) < TurnCosThreshold;
	const bool Refresh = Device.dwTimeGlobal - m_grass_trample_time >= RefreshInterval;
	if (!Moved && !Turned && !Refresh)
		return;

	auto CommitTrample = [&]()
	{
		m_grass_trample_position = Position;
		m_grass_trample_forward = Forward;
		m_grass_trample_time = Device.dwTimeGlobal;
	};

	Fvector Right = XFORM().i;
	Right.y = 0.f;
	const float RightLength = Right.magnitude();
	if (RightLength <= EPS)
		return;
	Right.mul(1.f / RightLength);

	// Only real ground contacts may press grass. The wheel contact points
	// define the footprint, so a tilted car on a slope does not press grass
	// beside it and an airborne car leaves no marks at all.
	const u64 CurrentStep = physics_world()->StepsNum();
	float MinAlong = flt_max;
	float MaxAlong = -flt_max;
	float MinAcross = flt_max;
	float MaxAcross = -flt_max;
	Fvector ContactSum;
	ContactSum.set(0.f, 0.f, 0.f);
	float WheelMargin = 0.f;
	u32 Contacts = 0;

	for (auto& WheelEntry : m_wheels_map)
	{
		SWheel& Wheel = WheelEntry.second;
		if (!Wheel.inited || !Wheel.joint || !Wheel.joint->bActive)
			continue;

		const SWheel::SWheelCollisionParams& Params = Wheel.collision_params;
		if (Device.dwTimeGlobal - Params.last_contact_time > ContactTimeout)
			continue;
		if (Params.contact_count == 0 || Params.contact_step + 2 < CurrentStep)
			continue;

		Fvector Contact = Params.contact_position;
		Contact.mul(1.f / float(Params.contact_count));
		if (!std::isfinite(Contact.x) || !std::isfinite(Contact.y) || !std::isfinite(Contact.z))
			continue;
		if (Contact.distance_to_sqr(Position) > 10.f * 10.f)
			continue;

		const float Along = Contact.dotproduct(Forward);
		const float Across = Contact.dotproduct(Right);
		MinAlong = std::min(MinAlong, Along);
		MaxAlong = std::max(MaxAlong, Along);
		MinAcross = std::min(MinAcross, Across);
		MaxAcross = std::max(MaxAcross, Across);
		ContactSum.add(Contact);
		WheelMargin = std::max(WheelMargin, Wheel.radius);
		++Contacts;
	}

	if (Contacts > 0)
	{
		Fvector Center = ContactSum;
		Center.mul(1.f / float(Contacts));

		// The wheel radius covers the tire and its contact patch; the
		// constant keeps the mark visible for small wheels.
		const float Margin = std::max(0.15f, WheelMargin * 0.35f);
		const float HalfWidth = (MaxAcross - MinAcross) * 0.5f + Margin;
		const float HalfLength = (MaxAlong - MinAlong) * 0.5f + Margin;
		if (std::isfinite(HalfWidth) && std::isfinite(HalfLength) && HalfWidth > EPS && HalfLength > EPS)
		{
			::Render->detail_trample_mark_box(Center.x, Center.y, Center.z,
				Forward.x, Forward.z, HalfWidth, HalfLength, 1.f, InstantPress);
			CommitTrample();
		}
		return;
	}

	// A parked car can have its physics shell deactivated. Use the visual
	// footprint then, but only when a downward probe finds ground close
	// enough: an airborne car must not press grass under itself.
	if (m_pPhysicsShell->isEnabled())
		return;

	Fbox Bounds = BoundingBox();
	if (!Bounds.is_valid())
	{
		CommitTrample();
		return;
	}

	Fvector Size;
	Fvector LocalCenter;
	Bounds.getsize(Size);
	Bounds.getcenter(LocalCenter);

	Fvector Center;
	XFORM().transform_tiny(Center, LocalCenter);

	const float ProbeRange = std::max(1.f, Size.y * 0.5f + 0.5f);
	const collide::rq_result Ground = GetPickResult(Center, Fvector().set(0.f, -1.f, 0.f), ProbeRange, this);
	if (Ground.element < 0 || !Ground.IsStatic())
	{
		CommitTrample();
		return;
	}

	Center.y -= Ground.range;
	if (Size.x > EPS && Size.z > EPS)
	{
		::Render->detail_trample_mark_box(Center.x, Center.y, Center.z,
			Forward.x, Forward.z, Size.x * 0.5f, Size.z * 0.5f, 1.f, InstantPress);
	}
	CommitTrample();
}

void CCar::ObjectProcessingDeactivate()
{
	// A sleeping shell no longer reports wheel contacts to end the skid.
	for (auto& WheelEntry : m_wheels_map)
	{
		WheelEntry.second.SkidSoundStartTime = -1.f;
	}
	// The shell reports that its bodies are disabled and the object may sleep.
	// No UpdateCL runs once that happens, so the render-side stop lights would
	// keep whatever state the last processed frame left. Persist the final
	// state here instead of trying to keep the whole car processing.
	RefreshStopLights();
	processing_deactivate();
}

void CCar::UpdateCL()
{
	UpdateDashboardTelemetry();
	UpdateDriverBoneHidePositions();

	if (m_has_saved_runtime_state)
	{
		m_has_saved_runtime_state = false;
		RestoreEngineAndLights(m_saved_engine_on, m_saved_lights_on);
	}

	if (m_has_saved_explosion_state)
	{
		m_has_saved_explosion_state = false;
		RestoreExplosionState();
	}

	if (b_starting &&
		Device.dwTimeGlobal - m_dwStartTime > m_car_sound->engine_start_delay + StarterWatchdogMargin)
	{
		b_starting = false;
	}

	if (m_steer_boost_frame != Device.dwFrame)
	{
		m_steer_boost = 0.f;
	}

	inherited::UpdateCL();
	CExplosive::UpdateCL();

	if (Device.dwTimeGlobal - m_last_server_state_sync >= 1000)
	{
		m_last_server_state_sync = Device.dwTimeGlobal;
		SyncServerRuntimeState();
	}

	if (m_restore_engine_effects_attempts > 0)
	{
		--m_restore_engine_effects_attempts;

		bool ExhaustsPlaying = true;
		for (auto& Exhaust : m_exhausts)
		{
			CParticlesObject* Active = Exhaust.GetActiveParticles();
			if (Active != nullptr && !Active->IsPlaying())
				ExhaustsPlaying = false;
		}

		if (!ExhaustsPlaying)
			PlayExhausts();
	}

	// Keep the selected exhaust variant alive and switch it when the car
	// crosses the damaged-health threshold, even while the actor is outside.
	if (b_engine_on)
	{
		for (auto& Exhaust : m_exhausts)
		{
			Exhaust.Refresh();
		}
	}

	// Exit must run outside the physics step: detach_Vehicle can recreate the
	// actor character, and destroying it during CPHWorld::Step asserts.
	if (b_event_exit_car)
	{
		if (!OwnerActor())
		{
			b_event_exit_car = false;
			m_exit_door_bone = BI_NONE;
		}
		else if (!Device.Paused() && Device.dwTimeGlobal >= m_exit_car_time)
		{
			// The car may still be settling right after a save is loaded. Recompute
			// the exit point from the current car transform so the actor is not
			// recreated at a stale position inside the vehicle.
			auto ExitDoor = m_doors.find(m_exit_door_bone);
			if (ExitDoor != m_doors.end())
				ExitDoor->second.GetExitPosition(m_exit_position);
			OwnerActor()->detach_Vehicle();
		}
	}

	if(!Owner())
	{
		for (CCarTurret* CWPB : m_car_weapons)
		{
			CWPB->UpdateCL();
		}
	}
	if(m_memory && !m_car_weapons.empty())
		m_memory->set_camera(m_car_weapons[0]->ViewCameraPos(), m_car_weapons[0]->ViewCameraDir(), m_car_weapons[0]->ViewCameraNorm());

	ASCUpdate			();
	if(m_pPhysicsShell)
	{
		int odcnt = 0;
		if (!m_indoor_l_available_doors.empty())
		{
			for (auto& i : m_doors)
			{
				// A rigid door is always closed and never opens the cabin.
				if (i.second.joint == nullptr)
					continue;
				if (i.second.state != SDoor::closed)
				{
					for (u16 IndoorDoorBone : m_indoor_l_available_doors)
					{
						if (IndoorDoorBone == i.second.bone_id)
							odcnt++;
					}
				}
			}
		}
		if(odcnt)
		{
			m_indoorlights.TurnOnLights();
		}
		else
			m_indoorlights.TurnOffLights();
		if(b_engine_on)
		{
			m_enginelights.TurnOnLights();
			RefreshStopLights();
			if(0 == CurrentTransmission())
				m_reverselights.TurnOnLights();
			else
				m_reverselights.TurnOffLights();

		}
		else
		{
			m_reverselights.TurnOffLights();
			m_stoplights.TurnOffLights();
			m_enginelights.TurnOffLights();
		}

		if (calc_bones_at_once)
		{
			Visual()->dcast_PKinematics()->CalculateBones(TRUE);
			calc_bones_at_once = false;
		}
	}
	if (OwnerActor() && OwnerActor()->inventory().GetActiveSlot() != NO_ACTIVE_SLOT)
		OwnerActor()->inventory().Activate(NO_ACTIVE_SLOT);
	if (b_exploded)DoExit();
	if(Owner()) return;
	VisualUpdate(90);

	if (GetScriptControl())
			ProcessScripts();
}
bool rs_car_info = false;
bool rs_car_unlimitedfuel = false;
bool rs_car_auto_transmission = true;
#if defined(DEBUG) || defined(DEBUG_DRAW)
bool rs_car_anti_gravity = true;
#endif

void CCar::DrawCarInfo()
{
	if (!m_pPhysicsShell || !OwnerActor())
		return;

	CGameFont* Font = UI().Font().pFontStat;
	if (!Font)
		return;

	Fvector AngularVelocity;
	m_pPhysicsShell->get_AngularVel(AngularVelocity);

	string64 SpeedLine;
	xr_sprintf(SpeedLine, "speed, %f km/hour", GetSpeedKmH());

	// Each queued line keeps its height; other overlays share this stats font.
	const float StatsFontHeight = Font->GetHeight();
	const xr_scope_exit RestoreFontHeight([Font, StatsFontHeight] { Font->SetHeight(StatsFontHeight); });
	Font->SetHeight(StatsFontHeight / 1.5f);

	Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	Font->OutSet(Device.TargetHeight / 2, 30);
	Font->SetAligment(CGameFont::alLeft);
	// Damage stage colors: the first stage is yellow, the second and the
	// destroyed car are red.
	const u16 CarDamageLevel = DamageLevel();
	if (CarDamageLevel >= 2)
		Font->SetColor(color_rgba(255, 0, 0, 255));
	else if (CarDamageLevel == 1)
		Font->SetColor(color_rgba(255, 255, 0, 255));
	Font->OutNext("Health:            [%3.2f]", GetfHealth());
	Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	Font->OutNext("Mass:              [%3.2f]", m_pPhysicsShell->getMass());
	Font->OutNext("Interior volume:   [%3.2f]", m_interior_volume);
	Font->OutNext("Active car volume: [%3.2f]", psSoundCarFactor);
	Font->OutNext("Open cabin door:   [%s]", HasOpenNormalDoor() ? "yes" : "no");
	Font->OutNext("Body surface:      [%s]", m_body_surface_material ? m_body_surface_material->m_Name.c_str() : "none");
	Font->OutNext("Body friction:     [%3.2f]", m_body_surface_friction);
	Font->OutNext("Body flotation:    [%3.2f]", m_body_surface_flotation);
	Font->OutNext("Vel magnitude:     [%3.2f]", GetVelocityM());
	Font->OutNext("Vel:               [%3.2f]", GetVelocity().dotproduct(XFORM().k));
	Font->OutNext("Accel magnitude:   [%3.2f]", m_acceleration);
	Font->OutNext("Ang speed:         [%3.2f]", GetAVelocity().dotproduct(XFORM().j));
	Font->OutNext("Ang magnitude:     [%3.2f]", AngularVelocity.magnitude());
	Font->OutNext(SpeedLine);
	if (IsTransmissionSwitching())
		Font->SetColor(color_rgba(255, 0, 0, 255));
	Font->OutNext("Transmission num:  [%d]", int(m_current_transmission_num));
	Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	Font->OutNext("Gear ratio:        [%3.2f]", m_current_gear_ratio);
	Font->OutNext("Power:             [%3.2f]", m_current_engine_power / (0.8f * 1000.f));
	Font->OutNext("Rpm:               [%3.2f]", m_current_rpm / (1.f / 60.f * 2.f * M_PI));
	Font->OutNext("Min[%f] Current[%f] Max[%f]", m_min_rpm, m_current_rpm, m_max_rpm);
	Font->OutNext("Wheel torque:      [%3.2f]", RefWheelCurTorque());
	Font->OutNext("Wheels drive rate: [%3.2f]", DriveWheelsMeanAngleRate());
	Font->OutNext("Engine torque:     [%3.2f]", EngineCurTorque());
	Font->OutNext("Fuel:              [%3.2f]", m_fuel);
	Font->OutNext("Fuel consumption:  [%3.4f]", m_fuel_consumption_current);
	Font->OutNext("Fuel consumption/hour: [%3.2f]", 3600.f * m_fuel_consumption_current);
	Font->OutNext("Fuel consumption/100km:[%3.2f]", 100.f * 3600.f * m_fuel_consumption_current / (GetSpeedKmH() + EPS));
	Font->OutNext("curr_slip_sliding:          %f", m_current_slip_sliding);
	Font->OutNext("handbrake_rpm_clutch_factor:%f", m_current_rpm_brp_n);
	const float SteerDisplayDt = Device.fTimeDelta > EPS ? Device.fTimeDelta : 1.f;
	const float RawSteerBoost = (m_steer_boost_frame == Device.dwFrame) ? m_steer_boost : 0.f;
	const bool SteerBoostsEnabled = !HasBrokenWheel();
	const float SteerBoostDisplay = (GetSpeedKmH() > 10.f && m_steer_speed_boost && !b_burnout && SteerBoostsEnabled)
		? RawSteerBoost * m_steer_speed_boost / SteerDisplayDt
		: 0.f;
	const float SpinBoostDisplay = (GetSpeedKmH() <= 10.f && m_steer_spin_boost && b_burnout && SteerBoostsEnabled)
		? RawSteerBoost * m_steer_spin_boost / SteerDisplayDt
		: 0.f;

	Font->OutNext("steer_boost:                %f", SteerBoostDisplay);
	Font->OutNext("spin_boost:                 %f", SpinBoostDisplay);
	LPCSTR TransmissionStageName = "Drive";
	switch (m_transmission_stage)
	{
		case ETransmissionStage::Drive:			break;
		case ETransmissionStage::SwitchUp:		TransmissionStageName = "SwitchUp";		break;
		case ETransmissionStage::SwitchDown:	TransmissionStageName = "SwitchDown";	break;
	}
	Font->OutNext("trans stage:                %s", TransmissionStageName);
	Font->OutNext("downforce:                  %f", m_current_downforce);
	if (mb_traction)
	{
		Font->SetColor(color_rgba(255, 0, 0, 255));
		Font->OutNext("Surface traction");
		Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	}

	LPCSTR StateName = "None";
	switch (e_state_drive)
	{
		case drive:		StateName = "Drive";	break;
		case neutral:	StateName = "Neutral";			break;
	}

	Font->SetColor(color_rgba(255, 255, 0, 255));
	Font->OutNext("ENGINE STATE: %s", StateName);
	if (b_engine_on)
	{
		Font->SetColor(color_rgba(0, 255, 0, 255));
		Font->OutNext("ENGINE ON");
	}
	if (b_starting)
	{
		Font->SetColor(color_rgba(255, 0, 0, 255));
		Font->OutNext("STARTER");
		Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	}

	Font->SetColor(color_rgba(0xff, 0xff, 0xff, 0xff));
	Font->OutNext("engine_drive:        %f", m_engine_drive);
	Font->OutNext("engine_state_scale:  %f / %f", m_engine_state_scale, m_engine_state_scale_last);
	Font->OutNext("fwp=%d bkp=%d brp=%d b_breaks=%d", int(fwp), int(bkp), int(brp), int(b_breaks));

	// Sounds the car is playing right now, in the same column as the rest of
	// the car info. The values are read back from the mixer, so the volume is
	// the one actually applied (the mixer limits it to 0..1).
	Font->SetColor(color_rgba(0, 255, 255, 255));
	const auto DumpPlayingSound = [Font](LPCSTR Name, ref_sound& Sound)
	{
		if (!Sound._p || !Sound.is_playing())
			return;

		const CSound_params Params = Sound._p->get_params();
		Font->OutNext("%s: volume [%3.2f] freq [%3.2f]", Name, Params.volume, Params.freq);
	};

	if (m_car_sound)
	{
		DumpPlayingSound("snd_engine", m_car_sound->snd_engine);
		DumpPlayingSound("snd_engine_start", m_car_sound->snd_engine_start);
		DumpPlayingSound("snd_engine_stop", m_car_sound->snd_engine_stop);
		DumpPlayingSound("snd_gas", m_car_sound->snd_gas);
		DumpPlayingSound("snd_brake_release", m_car_sound->snd_brake_release);
		DumpPlayingSound("snd_valve", m_car_sound->snd_valve);
		DumpPlayingSound("snd_turbo", m_car_sound->snd_turbo);
		DumpPlayingSound("snd_limiter", m_car_sound->snd_limiter);
		DumpPlayingSound("snd_idle", m_car_sound->snd_idle);
		DumpPlayingSound("snd_engine_decel", m_car_sound->snd_engine_decel);
		DumpPlayingSound("snd_engine_heavy", m_car_sound->snd_engine_heavy);
		DumpPlayingSound("snd_blower", m_car_sound->snd_blower);
		DumpPlayingSound("snd_nitro", m_car_sound->snd_nitro);
		DumpPlayingSound("snd_nitro_start", m_car_sound->snd_nitro_start);
		DumpPlayingSound("snd_nitro_stop", m_car_sound->snd_nitro_stop);
		DumpPlayingSound("snd_whine", m_car_sound->snd_whine);
		DumpPlayingSound("snd_whine_reverse", m_car_sound->snd_whine_reverse);
		DumpPlayingSound("snd_horn", m_car_sound->snd_horn);
		DumpPlayingSound("snd_pop", m_car_sound->snd_pop);
		DumpPlayingSound("snd_fire", m_car_sound->snd_fire);

		for (u32 Index = 0; Index < (u32)m_car_sound->snd_transmission.size(); ++Index)
		{
			string64 Name;
			xr_sprintf(Name, "snd_transmission[%u]", Index);
			DumpPlayingSound(Name, m_car_sound->snd_transmission[Index]);
		}
	}

	for (auto& DoorPair : m_doors)
	{
		DumpPlayingSound("snd_door_close", DoorPair.second.snd_door_close);
		DumpPlayingSound("snd_door_open", DoorPair.second.snd_door_open);
	}

	// Tire loops are cloned per wheel, so list the ones that are actually
	// playing and name them by wheel bone to tell them apart.
	if (IKinematics* SoundWheelKinematics = PKinematics(Visual()))
	{
		for (auto& WheelEntry : m_wheels_map)
		{
			SWheel& SoundWheel = WheelEntry.second;
			LPCSTR BoneName = SoundWheelKinematics->LL_BoneName_dbg(SoundWheel.bone_id);
			if (!BoneName)
				BoneName = "wheel";
			string64 SoundName;
			xr_sprintf(SoundName, "%s.tire_drive", BoneName);
			DumpPlayingSound(SoundName, SoundWheel.tire_drive);
			xr_sprintf(SoundName, "%s.tire_drive_damaged", BoneName);
			DumpPlayingSound(SoundName, SoundWheel.tire_drive_damaged);
		}
	}
	DumpPlayingSound("snd_tire_pop", m_tire_sound_pop);

	// Per-wheel telemetry, ported from the LA Cars-Ext DBG panel.
	IKinematics* WheelKinematics = PKinematics(Visual());
	if (WheelKinematics)
	{
		u32 ActiveWheelIndex = 0;
		for (auto& WheelEntry : m_wheels_map)
		{
			SWheel& Wheel = WheelEntry.second;
			if (!Wheel.joint || !Wheel.joint->bActive)
				continue;

			if (ActiveWheelIndex % 2 == 0)
				Font->OutSet(Device.TargetHeight * (1.f + 0.25f * float(ActiveWheelIndex / 2)), 30.f);
			++ActiveWheelIndex;

			Font->SetColor(color_rgba(255, 0, 255, 255));
			Font->OutNext("[%s]", WheelKinematics->LL_BoneName_dbg(Wheel.bone_id));

			LPCSTR WheelStateName = "None";
			switch (Wheel.wheel_state)
			{
				case wheel_idle:	WheelStateName = "Idle";	break;
				case wheel_limit:	WheelStateName = "Limit";	break;
				case wheel_left:	WheelStateName = "Left";	break;
				case wheel_right:	WheelStateName = "Right";	break;
				case wheel_drive:	WheelStateName = "Drive";	break;
				case wheel_brake:	WheelStateName = "Brake";	break;
			}
			Font->SetColor(color_rgba(255, 255, 0, 255));
			Font->OutNext("WHEEL STATE: %s", WheelStateName);

			// Same staging as the car: yellow at the first damage stage and
			// red at the second one (the fully broken wheel).
			const u16 WheelDamageLevel = Wheel.GetDamageLevel();
			if (WheelDamageLevel >= 2)
				Font->SetColor(color_rgba(255, 0, 0, 255));
			else if (WheelDamageLevel == 1)
				Font->SetColor(color_rgba(255, 255, 0, 255));
			else
				Font->SetColor(color_rgba(0, 255, 0, 255));
			if (Wheel.GetMaxHealth() > 0.f)
				Font->OutNext("health:                   %3.2f / %3.2f", Wheel.GetHealth(), Wheel.GetMaxHealth());
			else
				Font->OutNext("health:                   %3.2f / %3.2f (indestructible)", Wheel.GetHealth(), Wheel.GetMaxHealth());
			Font->SetColor(color_rgba(0, 255, 0, 255));

			auto BoneIt = bone_map.find(Wheel.bone_id);
			if (BoneIt != bone_map.end() && BoneIt->second.element)
			{
				CPhysicsElement* Element = BoneIt->second.element;
				Font->OutNext("wheel_gravity:            %s", Element->get_ApplyByGravity() ? "on" : "off");
				Fvector LinearVelocity;
				Element->get_LinearVel(LinearVelocity);
				Font->OutNext("global_linear_velocity:   %f", LinearVelocity.magnitude());
				Fvector AngularVelocityWheel;
				Element->get_AngularVel(AngularVelocityWheel);
				Font->OutNext("global_angular_velocity:  %f", AngularVelocityWheel.magnitude());
			}

			dJointID Joint = Wheel.joint->GetDJoint();
			if (!Joint)
			{
				continue;
			}
			Font->OutNext("torque_by_engine:         %f", Wheel.EngineTorque);
			Font->OutNext("applied_torque_limit:     %f", dJointGetHinge2Param(Joint, dParamFMax2));
			Font->OutNext("diff_power:               %f", Wheel.wheel_diff_power);
			Font->OutNext("diff_slip:                %f", Wheel.collision_params.diff_slip);
			Font->OutNext("velocity_by_engine_max:   %f", dJointGetHinge2Param(Joint, dParamVel2));
			Font->OutNext("velocity_current:         %f", dJointGetHinge2Angle2Rate(Joint));
			if (Wheel.max_control_velocity > 0.f)
				Font->OutNext("velocity_maximum:         %f", Wheel.max_control_velocity);

			Font->OutNext("steering_angle:           %f", dJointGetHinge2Angle1(Joint));
			Font->OutNext("steering_velocity:        %f", dJointGetHinge2Angle1Rate(Joint));
			Font->OutNext("steering_velocity_max:    %f", dJointGetHinge2Param(Joint, dParamVel));
			Font->OutNext("steering_torque:          %f", dJointGetHinge2Param(Joint, dParamFMax));
			dVector3 SteerAxis, SpinAxis;
			dJointGetHinge2Axis1(Joint, SteerAxis);
			dJointGetHinge2Axis2(Joint, SpinAxis);
			float Travel;
			if (Wheel.joint->GetSuspensionTravel(Travel))
			{
				Font->OutNext("suspension_travel:        %+.3f m (free %.3f m)", Wheel.GetDroopAxisSign() * Travel, Wheel.SuspensionFreeDroop);
			}
			Font->OutNext("steering_axis_dot:        %f",
				SteerAxis[0] * SpinAxis[0] + SteerAxis[1] * SpinAxis[1] + SteerAxis[2] * SpinAxis[2]);
			Font->OutNext("steering_axis_play:       %f", Wheel.GetAxisPlay());
			Font->OutNext("steering_limit_lo:        %f", dJointGetHinge2Param(Joint, dParamLoStop));
			Font->OutNext("steering_limit_hi:        %f", dJointGetHinge2Param(Joint, dParamHiStop));
			Font->OutNext("breaking_torque:          %f", Wheel.BrakeTorque);

			if (m_break_abs)
			{
				if (Wheel.collision_params.breaking_abs && b_breaks)
					Font->SetColor(color_rgba(255, 0, 0, 255));
				else
					Font->SetColor(color_rgba(0, 255, 0, 255));
				Font->OutNext("ABS");
				Font->SetColor(color_rgba(0, 255, 0, 255));
			}

			// Contact friction chain: material pair, then wheel, weather,
			// nitro and slip multipliers, then the value passed to ODE.
			if (!Wheel.collision_params.traction)
				Font->SetColor(color_rgba(255, 0, 0, 255));
			Font->OutNext("traction");
			Font->SetColor(color_rgba(0, 255, 0, 255));

			if (Wheel.collision_params.buxe)
				Font->SetColor(color_rgba(255, 0, 0, 255));
			if (Wheel.collision_params.breaking)
				Font->SetColor(color_rgba(255, 255, 0, 255));
			if (Wheel.collision_params.slide)
				Font->SetColor(color_rgba(0, 0, 255, 255));

			LPCSTR SurfaceMaterialName = Wheel.collision_params.surface_material ? Wheel.collision_params.surface_material->m_Name.c_str() : "none";
			Font->OutNext("surface_material:         %s", SurfaceMaterialName);
			Font->OutNext("surface_friction:         %f", Wheel.collision_params.surface_friction);
			Font->OutNext("surface_flotation:        %f", Wheel.collision_params.surface_flotation);
			Font->OutNext("mu_factor:                %f", Wheel.collision_params.mu_factor);
			Font->OutNext("wheel_in_water:           [%s]", Wheel.InWater ? "yes" : "no");
			Font->OutNext("friction_rain_factor:     %f", Wheel.collision_params.friction_rain_factor);
			Font->OutNext("friction_nitro_factor:    %f", Wheel.collision_params.friction_nitro_factor);
			Font->OutNext("friction_slip_factor:     %f", Wheel.collision_params.friction_slip_factor);
			Font->OutNext("friction2_slip_factor:    %f", Wheel.collision_params.friction2_slip_factor);
			Font->OutNext("current_friction_factor:  %f", Wheel.collision_params.current_friction_factor);
			Font->OutNext("current_friction2_factor: %f", Wheel.collision_params.current_friction2_factor);

			Font->SetColor(color_rgba(0, 255, 0, 255));
			float SpringFactor, DampingFactor;
			Wheel.joint->GetJointSDfactors(SpringFactor, DampingFactor);
			Font->OutNext("wheel_spring_factor:      %f", SpringFactor);
			Font->OutNext("wheel_damping_factor:     %f", DampingFactor);
		}
	}
}

 void CCar::VisualUpdate(float fov)
{
	m_pPhysicsShell->InterpolateGlobalTransform(&XFORM());
	UpdateInteriorSoundFactor(active_camera != nullptr && active_camera->tag == EctFirstCam);
	if (rs_car_info)
		DrawCarInfo();
	// Forward/reverse shifts keep the drive engine sound: the lever travels
	// through the reverse gate, but the engine is already pulling the wheels.
	const bool ReverseGearShift = IsTransmissionSwitching() && m_gear_switch_reverse;
	if ((m_transmission_stage == ETransmissionStage::SwitchDown && GetSpeedKmH() > 10.f) ||
		(e_state_drive == drive && ((!IsTransmissionSwitching() || b_transmission_switch_drive || ReverseGearShift) || brp)))
	{
		if (e_state_drive == drive)
		{
			if (m_engine_valve == 0 && Device.fTimeGlobal - m_engine_idle_time < 3.f * Device.fTimeDelta && m_transmission_switch_time + m_transmission_switch_delay + 3.f * Device.fTimeDelta < Device.fTimeGlobal) // anti-spam disables valve sound
				m_car_sound->snd_valve.set_volume(0.f);

			// valve resets to 1 so it can be triggered again
			m_engine_valve = 1;
		}

		m_engine_drive = 1.f;
		m_engine_idle_time = Device.fTimeGlobal;
	}
	else
	{
		//Msg("%f", Device.fTimeGlobal - m_engine_idle_time);
		if (m_engine_valve_switch)
		{
			if (m_car_sound->snd_valve._p && m_engine_valve == 1 && !(fwp && bkp))
				m_car_sound->Valve();
			m_engine_valve = 0;
		}
		m_engine_drive = 0.f;
		m_valve_time = Device.fTimeGlobal;
	}
	if (e_state_drive != drive)
	{
		if (!m_engine_valve_switch)
		{
			if (m_car_sound->snd_valve._p && m_engine_valve == 1 && !(fwp && bkp))
				m_car_sound->Valve();
			m_engine_valve = 0;
		}
		m_engine_drive_time = Device.fTimeGlobal;
	}

	float car_rpm = m_current_rpm;
	if (car_rpm < m_min_rpm)
		car_rpm = m_min_rpm;
	const float RpmRange = m_max_rpm - m_min_rpm;
	m_engine_rpm_scale = RpmRange > EPS ? 1.f - (m_max_rpm - car_rpm) / RpmRange : 0.f; // 0-1 rpm
	clamp(m_engine_rpm_scale, 0.f, 1.f);

	if (Device.fTimeGlobal > m_transmission_switch_time + 0.4f * m_transmission_switch_delay && !m_transmission_sound_played)
	{
		m_car_sound->TransmissionSwitch();
		m_transmission_sound_played = true;
	}

	m_car_sound->Update();
	m_car_sound->Whine();
	if (!IsTransmissionSwitching() && m_pop_time + 0.15f < Device.fTimeGlobal && ((m_pop && e_state_drive == neutral && m_current_rpm > m_power_rpm * 0.8f && b_engine_on && !b_starting) || (m_pop && !m_pop_single && m_current_rpm >= m_max_rpm - (m_max_rpm * 0.02f) && e_state_drive == drive && m_transmission_stage == ETransmissionStage::Drive)))
	{
		if (Random.randF(EPS, 1.f) <= m_pop_probability && !m_pop_played)
		{
			PlayExhaustsPop();
			m_car_sound->PopSound();
			if (m_pop_single)
				m_pop_played = true;
		}
		m_pop_time = Device.fTimeGlobal;
	}
	else
		if (m_pop_time + 0.15f < Device.fTimeGlobal)
			m_pop_played = false;
	if(Owner())
	{
		// On a turret the model is placed by CCarTurret::UpdateGunnerPlace
		// during the actor update, and the update order between the car and
		// the actor is not guaranteed. Writing the seat transform here would
		// pull the gunner back to the driver seat whenever the car updates
		// last, so the seat owns the body only outside the gunner state.
		if (!IsGunnerActive())
			Owner()->XFORM().mul_43	(XFORM(),CurrentSeatTransform());

		if(CurrentGameUI())//car panel ui
		{	
			if (active_camera->tag == EctFirstCam && m_firsteye_panel == false)
				CurrentGameUI()->UIMainIngameWnd->CarPanel().ShowPanel(false);
			else
				CurrentGameUI()->UIMainIngameWnd->CarPanel().ShowPanel(true);
			CurrentGameUI()->UIMainIngameWnd->CarPanel().Show(true);
			CurrentGameUI()->UIMainIngameWnd->CarPanel().SetCarHealth(GetfHealth()/* /100.f*/);
			CurrentGameUI()->UIMainIngameWnd->CarPanel().SetSpeed(GetVelocityM() * 3.6f / 115.f);
			if (b_engine_on)
				CurrentGameUI()->UIMainIngameWnd->CarPanel().SetRPM(m_current_rpm / m_max_rpm / 1.5f - m_min_rpm / m_max_rpm / 3.0f);
			else
				CurrentGameUI()->UIMainIngameWnd->CarPanel().SetRPM(0.f);
			CurrentGameUI()->UIMainIngameWnd->CarPanel().SetFuel(100.0f * (m_fuel / m_fuel_tank));
			CurrentGameUI()->UIMainIngameWnd->CarPanel().SetEngineLamp(b_engine_on);
			CurrentGameUI()->UIMainIngameWnd->CarPanel().SetLightLamp(m_lights.IsOn());
			if (CurrentTransmission() == 0)
				CurrentGameUI()->UIMainIngameWnd->CarPanel().SetGear("R");
			else
				CurrentGameUI()->UIMainIngameWnd->CarPanel().SetGear(std::to_string(CurrentTransmission()).c_str());
		}
	}

	UpdateExhausts	();
	m_lights.Update	();
	m_stoplights.Update	();
	m_indoorlights.Update	();
	m_reverselights.Update	();
	m_enginelights.Update	();
}

void CCar::renderable_Render()
{
	const NeedleLight State = DashboardNeedleState.load(std::memory_order_acquire);
	if (State != NeedleLight::Unbound)
	{
		if (IKinematics* Model = PKinematics(Visual()))
		{
			Model->SetSurfaceShaderSwitch(State == NeedleLight::Lit);
		}
	}
	inherited::renderable_Render();
	for (CCarTurret* CWPB : m_car_weapons)
	{
		CWPB->Render_internal();
	}

	RenderDriverHands();
}

float CCar::InterpolateStates(u32 element, SCarNetUpdate const& first, SCarNetUpdate const& last, SPHNetState& current)
{
	u32 CurTime = Device.dwTimeGlobal;

	const u32 denom = last.TimeStamp - first.TimeStamp;
	if (denom == 0)
	{
		const Fvector& pos2 = last.StateVec[element].position;
		current.position = pos2;
		current.quaternion = last.StateVec[element].quaternion;
		return 1.f;
	}

	float factor = float(CurTime - first.TimeStamp) / float(denom);
	float result = factor;
	clamp(factor, 0.f, 1.f);

	const Fvector& pos1 = first.StateVec[element].position;
	const Fvector& pos2 = last.StateVec[element].position;

	current.position.x = pos1.x + (factor * (pos2.x - pos1.x));
	current.position.y = pos1.y + (factor * (pos2.y - pos1.y));
	current.position.z = pos1.z + (factor * (pos2.z - pos1.z));

	current.quaternion.slerp(first.StateVec[element].quaternion, last.StateVec[element].quaternion, factor);
	return result;
}

void CCar::Interpolate()
{
	if (!getVisible() || !m_pPhysicsShell || m_CarNetUpdates.empty())
		return;

	if (m_CarNetUpdates.size() >= 2)
	{
		auto& first = m_CarNetUpdates.front();
		auto& last = m_CarNetUpdates.back();
		u32 elementsCnt = first.StateVec.size();

		for (u32 i = 0; i < elementsCnt; i++)
		{
			SPHNetState newState = m_CarNetUpdates.back().StateVec[i];
			float f = InterpolateStates(i, first, last, newState);

			if (f == 0)
				return;

			CPHSynchronize* pSyncObj = this->PHGetSyncItem(i);
			SPHNetState oldState;
			pSyncObj->get_State(oldState);

			newState.previous_position = oldState.position;
			newState.previous_quaternion = oldState.quaternion;
			pSyncObj->set_State(newState);
		}
	}

	m_pPhysicsShell->InterpolateGlobalTransform(&XFORM());
}

void CCar::SyncRead(NET_Packet& P)
{
	u8 flags = P.r_u8();
	std::bitset<8> BitsIn(flags);

	u8 engine = BitsIn.test(0);
	u8 light = BitsIn.test(1);

	ALife::_OBJECT_ID owner;
	P >> owner;
	m_current_transmission_num = P.r_u32();

	// 0 is the driver seat, 1..N are passenger seats. The game client
	// validates the index against its parsed seat list before applying it.
	const s16 RemoteSeat = s16(P.r_u8()) - 1;

	// State published by CSE_ALifeCar::SyncWrite(). The values are read on
	// every client to keep the packet aligned, but only a remote car applies
	// them: the occupying client keeps its own simulation.
	const float RemoteHealth = P.r_float();
	const float RemoteFuel = P.r_float();

	u16 RemoteDoorCount = P.r_u16();
	xr_vector<CSE_ALifeCar::SDoorState> RemoteDoors;
	RemoteDoors.reserve(RemoteDoorCount);
	for (u16 i = 0; i < RemoteDoorCount; i++)
	{
		CSE_ALifeCar::SDoorState State;
		State.open_state = P.r_u8();
		State.health = P.r_float();
		RemoteDoors.push_back(State);
	}

	u16 RemoteWheelCount = P.r_u16();
	xr_vector<CSE_ALifeCar::SWheelState> RemoteWheels;
	RemoteWheels.reserve(RemoteWheelCount);
	for (u16 i = 0; i < RemoteWheelCount; i++)
	{
		CSE_ALifeCar::SWheelState State;
		State.health = P.r_float();
		RemoteWheels.push_back(State);
	}

	if (owner != ALife::INVALID_OBJECT_ID)
	{
		if (!IsMyCar())
		{
			CObject* finded_object = Level().Objects.net_Find(owner);
			if (CActor* act = finded_object != nullptr ? finded_object->cast_actor() : nullptr)
			{
				// A new owner must not inherit the previous remote actor's
				// holder link. Detach through the actor so both sides are
				// cleared; the car-side detach alone left the old actor
				// pointing at a car that no longer owned it.
				if (CActor* OldOwner = OwnerActor(); OldOwner != nullptr && OldOwner != act)
					OldOwner->detach_Vehicle();

				// Recover a holder left behind by an older build or a lost
				// owner packet: the actor thinks it is in this car while the
				// car has already released it.
				if (act->GetCar() == this && OwnerActor() != act)
					act->detach_Vehicle();

				if (act->GetCar() != this)
				{
					// attach_Actor() consumes m_pending_seat and validates it
					// against the parsed passenger list, so the seat has to be
					// set before the actor is attached.
					m_pending_seat = RemoteSeat;
					act->attach_Vehicle(this);
				}
				else if (RemoteSeat != m_current_seat)
				{
					ApplySeat(RemoteSeat);
				}
			}
		}
	}
	else if (!IsMyCar())
	{
		if (CActor* OldOwner = OwnerActor())
		{
			// Let the actor clear its own holder pointer. The car-side detach alone
			// left a remote actor attached to a car that no longer owned it.
			OldOwner->detach_Vehicle();
		}
		else
		{
			// The car is empty. Keep it on the driver seat so the next entry does
			// not inherit a seat from an owner packet that was never delivered.
			m_current_seat = DriverSeat;
			m_pending_seat = DriverSeat;
		}
	}

	if (!IsMyCar())
	{
		bool e = !!engine;

		if (e != b_engine_on)
			SwitchEngine();

		bool l = !!light;

		if (l != m_lights.IsOn())
			m_lights.SwitchHeadLights();

		if (_abs(GetfHealth() - RemoteHealth) > 0.001f)
			SetfHealth(RemoteHealth);

		m_fuel = RemoteFuel;

		// RestoreNetState() rebuilds joints and damage effects, so apply it
		// only when the broadcast value actually changed. A size mismatch
		// means the model has a different door/wheel set; leave it alone.
		if (RemoteDoors.size() == m_doors.size())
		{
			size_t Index = 0;
			for (auto& Door : m_doors)
			{
				const CSE_ALifeCar::SDoorState& State = RemoteDoors[Index++];
				if (u8(Door.second.state) != State.open_state || _abs(Door.second.GetHealth() - State.health) > 0.001f)
					Door.second.RestoreNetState(State, false);
			}
		}

		if (RemoteWheels.size() == m_wheels_map.size())
		{
			size_t Index = 0;
			for (auto& Wheel : m_wheels_map)
			{
				const CSE_ALifeCar::SWheelState& State = RemoteWheels[Index++];
				if (_abs(Wheel.second.GetHealth() - State.health) > 0.001f)
					Wheel.second.RestoreNetState(State, false);
			}
		}
	}

	u16 cnt;
	P.r_u16(cnt);

	SCarNetUpdate update;
	update.TimeStamp = Device.dwTimeGlobal;

	for (int i = 0; i < cnt; i++)
	{
		SPHNetState state;

		P.r_vec3(state.position);
		P.r_float_q8(state.quaternion.x, -1.0, 1.0);
		P.r_float_q8(state.quaternion.y, -1.0, 1.0);
		P.r_float_q8(state.quaternion.z, -1.0, 1.0);
		P.r_float_q8(state.quaternion.w, -1.0, 1.0);

		update.StateVec.push_back(state);
	}

	if (!IsMyCar())
		m_CarNetUpdates.push_back(update);

	while (m_CarNetUpdates.size() > 2)
		m_CarNetUpdates.pop_front();
}

void CCar::SyncWrite(NET_Packet& P)
{
	std::bitset<8> BitsOut;
	BitsOut.set(0, b_engine_on);
	BitsOut.set(1, m_lights.IsOn());

	P.w_u8(static_cast<u8>(BitsOut.to_ulong()));

	if (OwnerActor())
		P << OwnerActor()->ID();
	else
		P << m_net_owner;

	P.w_u32((u32)m_current_transmission_num);

	// 0 is the driver seat, 1..N are passenger seats. A transient invalid
	// index is reported as the driver seat so the receiver always has a
	// usable value.
	const s16 WireSeat = m_current_seat >= DriverSeat ? m_current_seat : DriverSeat;
	P.w_u8(u8(WireSeat + 1));

	if (OnClient() || m_CarNetUpdates.empty())
	{
		P.w_u16(PHGetSyncItemsNumber());

		for (int i = 0; i < PHGetSyncItemsNumber(); i++)
		{
			auto item = PHGetSyncItem(i);

			SPHNetState State;
			item->get_State(State);

			P.w_vec3(State.position);
			P.w_float_q8(State.quaternion.x, -1.0, 1.0);
			P.w_float_q8(State.quaternion.y, -1.0, 1.0);
			P.w_float_q8(State.quaternion.z, -1.0, 1.0);
			P.w_float_q8(State.quaternion.w, -1.0, 1.0);
		}
	}
	else
	{
		auto& vec = m_CarNetUpdates.back().StateVec;
		P.w_u16(vec.size());

		for (int i = 0; i < vec.size(); i++)
		{
			SPHNetState State = vec[i];

			P.w_vec3(State.position);
			P.w_float_q8(State.quaternion.x, -1.0, 1.0);
			P.w_float_q8(State.quaternion.y, -1.0, 1.0);
			P.w_float_q8(State.quaternion.z, -1.0, 1.0);
			P.w_float_q8(State.quaternion.w, -1.0, 1.0);
		}
	}
}

void	CCar::net_Export			(NET_Packet& P)
{
	inherited::net_Export(P);
}

void	CCar::net_Import			(NET_Packet& P)
{
	inherited::net_Import(P);
}

void CCar::NotifyServerSeat()
{
	if (!OnClient() || !IsMyCar() || Owner() == nullptr)
		return;

	const s16 WireSeat = m_current_seat >= DriverSeat ? m_current_seat : DriverSeat;

	NET_Packet P;
	CGameObject::u_EventGen(P, GE_GAME_EVENT, Owner()->ID());
	P.w_u16(GAME_EVENT_MP_CAR_SEAT);
	P << ID();
	P.w_u8(u8(WireSeat + 1));
	CGameObject::u_EventSend(P);
}

void CCar::NotifyServerExit()
{
	if (!OnClient() || !IsMyCar() || Owner() == nullptr)
		return;

	NET_Packet P;
	CGameObject::u_EventGen(P, GE_GAME_EVENT, Owner()->ID());
	P.w_u16(GAME_EVENT_MP_CAR_SEAT);
	P << ID();
	P.w_u8(0xFF);
	CGameObject::u_EventSend(P);
}

void CCar::ReportServerState()
{
	if (!OnClient() || !IsMyCar() || Owner() == nullptr)
		return;

	if (Device.dwTimeGlobal < m_next_mp_state_time)
		return;

	m_next_mp_state_time = Device.dwTimeGlobal + 200;

	NET_Packet P;
	CGameObject::u_EventGen(P, GE_GAME_EVENT, Owner()->ID());
	P.w_u16(GAME_EVENT_MP_CAR_STATE);
	P << ID();

	const s16 WireSeat = m_current_seat >= DriverSeat ? m_current_seat : DriverSeat;
	P.w_u8(u8(WireSeat + 1));
	P.w_u8(b_engine_on ? 1 : 0);
	P.w_u8(m_lights.IsOn() ? 1 : 0);
	P.w_u32(u32(m_current_transmission_num));
	P.w_float(GetfHealth());
	P.w_float(m_fuel);

	P.w_u16(u16(m_doors.size()));
	for (auto& Door : m_doors)
	{
		P.w_u8(u8(Door.second.state));
		P.w_float(Door.second.GetHealth());
	}

	P.w_u16(u16(m_wheels_map.size()));
	for (auto& Wheel : m_wheels_map)
	{
		P.w_float(Wheel.second.GetHealth());
	}

	CGameObject::u_EventSend(P);
}

void CCar::ApplyReportedSeat(u8 WireSeat, ALife::_OBJECT_ID Owner)
{
	m_net_owner = Owner;

	// The server has no passenger bone list of its own, so the index is stored
	// as reported and only the wire range is checked. Every client validates
	// it against its own parsed seats in SyncRead()/ApplySeat().
	if (WireSeat == 0xFF)
	{
		m_current_seat = DriverSeat;
		m_pending_seat = DriverSeat;
	}
	else
	{
		if (WireSeat > CSE_ALifeCar::MaxSeatIndex)
			WireSeat = 0;

		m_current_seat = s16(WireSeat) - 1;
		m_pending_seat = m_current_seat;
	}

	// Publish the value to the entity right away so the next broadcast does not
	// wait for shedule_Update(). Both paths write the same value, so they cannot
	// drift apart.
	if (Level().Server != nullptr)
	{
		if (CSE_Abstract* Entity = Level().Server->ID_to_entity(ID()))
		{
			if (CSE_ALifeCar* CarEntity = smart_cast<CSE_ALifeCar*>(Entity))
			{
				CarEntity->Owner = Owner;
				CarEntity->Seat = WireSeat == 0xFF ? 0 : WireSeat;
			}
		}
	}
}

void CCar::ApplyReportedState(ALife::_OBJECT_ID Owner, const SCarMpState& State)
{
	m_net_owner = Owner;

	if (Level().Server == nullptr)
		return;

	CSE_Abstract* Entity = Level().Server->ID_to_entity(ID());
	CSE_ALifeCar* CarEntity = Entity != nullptr ? smart_cast<CSE_ALifeCar*>(Entity) : nullptr;
	if (CarEntity == nullptr)
		return;

	CarEntity->Owner = Owner;
	CarEntity->Engine = State.Engine ? 1 : 0;
	CarEntity->Light = State.Light ? 1 : 0;
	CarEntity->Transmission = State.Transmission;
	CarEntity->health = State.Health;
	CarEntity->fuel = State.Fuel;
	CarEntity->Seat = State.Seat > CSE_ALifeCar::MaxSeatIndex ? 0 : State.Seat;
	CarEntity->door_states = State.Doors;
	CarEntity->wheel_states = State.Wheels;

	// Keep the server runtime in step with the entity. The next shedule_Update()
	// only writes the owner for a remote car, so the stored seat has to be
	// copied here as well.
	m_current_seat = s16(CarEntity->Seat) - 1;
	m_pending_seat = m_current_seat;
}

void	CCar::OnHUDDraw				(CCustomHUD* /**hud/**/)
{
#ifdef DEBUG
	Fvector velocity;
	m_pPhysicsShell->get_LinearVel(velocity);
	UI().Font().pFontStat->SetColor		(0xffffffff);
	UI().Font().pFontStat->OutSet		(120,530);
	UI().Font().pFontStat->OutNext		("Position:      [%3.2f, %3.2f, %3.2f]",VPUSH(Position()));
	UI().Font().pFontStat->OutNext		("Velocity:      [%3.2f]",velocity.magnitude());

#endif
}

void CCar::HitFrom(CObject* who, float value, float impulse, const Fvector& dir, ALife::EHitType hit_type)
{
	if (getDestroy())
		return;

	NET_Packet packet;
	SHit hit;
	hit.GenHeader(GE_HIT, ID());
	hit.whoID = who != nullptr ? who->ID() : ID();
	hit.weaponID = who != nullptr ? who->ID() : ID();
	hit.dir = dir;
	hit.power = value;
	hit.boneID = BI_NONE;
	hit.p_in_bone_space.set(0.f, 0.f, 0.f);
	hit.impulse = impulse;
	hit.hit_type = hit_type;
	hit.Write_Packet(packet);
	u_EventSend(packet);
}

namespace
{
	float GetCarAttackerMass(CObject* who)
	{
		if (who == nullptr)
			return 0.f;

		CPhysicsShellHolder* Holder = who->cast_physics_shell_holder();
		if (Holder == nullptr)
			return 0.f;

		// A living creature keeps its mass in the movement controller; the
		// physics shell exists only for ragdolls and physical objects.
		if (CCharacterPhysicsSupport* Support = Holder->character_physics_support())
		{
			if (CPHMovementControl* Movement = Support->movement())
			{
				const float Mass = Movement->GetMass();
				if (Mass > 0.f)
					return Mass;
			}
		}

		return Holder->GetMass();
	}
}

void CCar::HitFromCreature(CObject* who, float value, float impulse, const Fvector& dir, ALife::EHitType hit_type)
{
	if (getDestroy())
		return;

	// Damage keeps using the regular hit event. The car has no single hit bone
	// for that event, so the physical reaction is applied separately below.
	HitFrom(who, value, 0.f, dir, hit_type);

	if (m_pPhysicsShell == nullptr || !m_pPhysicsShell->isActive())
		return;

	const float CarMass = m_pPhysicsShell->getMass();
	if (CarMass <= 0.f)
		return;

	// The attack impulse is tuned for the actor, while the monster body adds
	// momentum of its own. Convert both to momentum, cap the result and divide
	// by the car mass: a heavy truck moves much less than a light car.
	constexpr float ImpulseToMomentum = 8.f;  // kg*m/s per attack impulse unit
	constexpr float AttackerBodySpeed = 3.f;  // m/s, monster body momentum
	constexpr float MaxMomentum = 2400.f;     // kg*m/s, strongest melee hit
	constexpr float MaxSpeed = 3.f;           // m/s, guard for very light cars

	const float AttackerMass = GetCarAttackerMass(who);
	const float AttackImpulse = std::max(impulse, 0.f);
	const float Momentum = std::min(
		(AttackImpulse * ImpulseToMomentum + AttackerMass * AttackerBodySpeed) * m_mutant_hit_impulse_factor,
		MaxMomentum);
	if (Momentum <= 0.f)
		return;

	const float Speed = std::min(Momentum / CarMass, MaxSpeed);

	const Fvector Contact = GetNearestPoint(who != nullptr ? who->Position() : Position());
	ApplyPush(dir, Speed, Contact);
}

void CCar::ApplyPush(const Fvector& dir, float speed, const Fvector& world_point)
{
	if (getDestroy() || m_pPhysicsShell == nullptr || !m_pPhysicsShell->isActive())
		return;

	if (OwnerActor() && rs_car_god)
		return;

	if (speed <= 0.f)
		return;

	const float Mass = m_pPhysicsShell->getMass();
	if (Mass <= 0.f)
		return;

	Fvector PushDir = dir;
	PushDir.y *= GravityFactorImpulse();
	if (PushDir.magnitude() < EPS)
		return;
	PushDir.normalize();

	Fvector LocalPoint;
	Fmatrix Inv;
	Inv.invert(XFORM());
	Inv.transform_tiny(LocalPoint, world_point);

	// Apply the push at mid-body height. A bite at wheel level must not roll the
	// car over, while the horizontal offset still gives a realistic yaw.
	Fbox Box = BoundingBox();
	if (Box.is_valid())
	{
		LocalPoint.y = (Box.min.y + Box.max.y) * 0.5f;
	}

	// ODE expects the point in body space and the direction in world space.
	m_pPhysicsShell->applyImpulseTrace(LocalPoint, PushDir, speed * Mass);
}

void CCar::ApplyGigantKick(const Fvector& dir)
{
	if (getDestroy() || m_pPhysicsShell == nullptr || !m_pPhysicsShell->isActive())
		return;

	// The gigant ground kick is a physical reaction and intentionally ignores
	// rs_car_god, matching the legacy mass-scaled impulse.
	Fvector PushDir = dir;
	if (!safe_normalize(PushDir))
		return;

	// Fixed momentum: heavy cars receive less speed than light ones. A
	// negative configured value keeps the legacy mass-scaled impulse for
	// sections that do not define the new key.
	float Impulse = m_gigant_kick_impulse;
	if (Impulse < 0.f)
		Impulse = 20.f * m_pPhysicsShell->getMass();

	if (Impulse <= 0.f)
		return;

	if (!m_pPhysicsShell->isEnabled())
		m_pPhysicsShell->Enable();

	m_pPhysicsShell->applyImpulse(PushDir, Impulse);
}

void CCar::PushByActor(const Fvector& dir, const Fvector& world_point)
{
	constexpr float BaseImpulse = 750.f;

	const float Impulse = BaseImpulse * m_push_impulse_factor;
	if (Impulse <= 0.f || getDestroy() || m_pPhysicsShell == nullptr || !m_pPhysicsShell->isActive())
		return;

	Fvector PushDir = dir;
	if (!safe_normalize(PushDir))
		return;

	// Apply the impulse exactly at the point the player is aiming at and in
	// the view direction. This lets a hit on a door, fender or wheel produce
	// the corresponding torque instead of always pushing the mid-body.
	Fvector LocalPoint;
	Fmatrix Inv;
	Inv.invert(XFORM());
	Inv.transform_tiny(LocalPoint, world_point);

	if (!m_pPhysicsShell->isEnabled())
		m_pPhysicsShell->Enable();

	m_pPhysicsShell->applyImpulseTrace(LocalPoint, PushDir, Impulse);
}

//void CCar::Hit(float P,Fvector &dir,CObject * who,s16 element,Fvector p_in_object_space, float impulse, ALife::EHitType hit_type)
bool CCar::CollisionHitStartsCooldown(u16 bone_id, float power)
{
	// Wheel contacts have their own damage path and must not consume the
	// body-hit cooldown, otherwise a wheel hit can swallow a following body
	// impact.
	if (m_wheels_map.find(bone_id) != m_wheels_map.end())
		return false;

	if (power <= 0.f || getDestroy() || !g_Alive())
		return false;

	if (OwnerActor() && rs_car_god)
		return false;

	// The collision receiver sends eHitTypeStrike hits. If this car is immune
	// to strikes, no health is lost and the cooldown must not start.
	return GetHitImmunity(ALife::eHitTypeStrike) > 0.f;
}

void	CCar::Hit							(SHit* pHDS)
{
	if (OwnerActor() && rs_car_god)
		return;

	// Player melee must not be able to destroy a car with a knife or fists.
	// Bullets use fire_wound and are intentionally not affected by this scale.
	if (pHDS->who != nullptr && pHDS->who->cast_actor() != nullptr &&
		(pHDS->hit_type == ALife::eHitTypeWound || pHDS->hit_type == ALife::eHitTypeWound_2))
	{
		pHDS->power *= m_hit_actor_scale;
	}

	//if(CDelayedActionFuse::isActive()||Initiator()==u16(-1)&&HDS.hit_type==ALife::eHitTypeStrike)

	//if(HDS.who->ID()!=ID())
	WheelHit(pHDS->damage(),pHDS->bone(),pHDS->hit_type);
	DoorHit(pHDS->damage(),pHDS->bone(),pHDS->hit_type);
	float hitScale=1.f,woundScale=1.f;
	if(pHDS->hit_type!=ALife::eHitTypeStrike) if (TDamageManager* DmgManager = GetComponent<TDamageManager>()) DmgManager->HitScale(pHDS->bone(), hitScale, woundScale);
	pHDS->power *= GetHitImmunity(pHDS->hit_type) * hitScale;

	// LA: strong physical hits stall a running engine; anomaly zones use HitEngine instead.
	if (m_hit_stall_threshold && pHDS->damage() > m_hit_stall_threshold && b_engine_on &&
		!IsEngineStartupProtected() &&
		(pHDS->who == nullptr || !smart_cast<CAnomalyZone*>(pHDS->who)))
	{
		Stall();
	}

	inherited::Hit(pHDS);

	// CEntity::CalcCondition() sets health through CEntity::SetfHealth, which
	// bypasses the CCar override, so stall here as well.
	if (!b_exploded && GetfHealth() <= 0.f && b_engine_on)
		Stall();

	if (m_zero_health_explosion_timer)
	{
		if (GetfHealth() <= 0.f)
			StartExplosionTimer();
	}
	else if (!b_exploded && GetfHealth() > 0.f && !CDelayedActionFuse::isActive())
	{
		CDelayedActionFuse::CheckCondition(GetfHealth());
	}
	CDamagableItem::HitEffect();
	if(Owner()&&Owner()->ID()==Level().CurrentEntity()->ID())
		CurrentGameUI()->UIMainIngameWnd->CarPanel().SetCarHealth(GetfHealth()/* /100.f */);
}

void CCar::ChangeCondition	(float fDeltaCondition)	
{
	if (OwnerActor() && rs_car_god)
		return;

	CEntity::CalcCondition(-fDeltaCondition);
	CDamagableItem::HitEffect();
	UpdateDamageEffects();
	if (Local() && !g_Alive() && !AlreadyDie())
		KillEntity	(Initiator());
	if(Owner()&&Owner()->ID()==Level().CurrentEntity()->ID())
		CurrentGameUI()->UIMainIngameWnd->CarPanel().SetCarHealth(GetfHealth()/* /100.f */);
}
void CCar::PHHit(float P,Fvector &dir, CObject *who,s16 element,Fvector p_in_object_space, float impulse, ALife::EHitType hit_type)
{
	if(!m_pPhysicsShell)	return;

	if (OwnerActor() && rs_car_god)
		return;

	for (u16 SteerBone : m_steers)
	{
		if (SteerBone == element)
			return;
	}

	if (m_hit_stall_threshold && P > m_hit_stall_threshold && b_engine_on && !IsEngineStartupProtected() && (!who || (who && !smart_cast<CAnomalyZone*>(who))))
		Stall();

	if(CPHUpdateObject::IsActive())
	{
		Fvector vimpulse;vimpulse.set(dir);
		vimpulse.mul(impulse);
		vimpulse.y *=GravityFactorImpulse();
		float mag=vimpulse.magnitude();
		if(!fis_zero(mag))
		{
			 vimpulse.mul(1.f/mag);
			 m_pPhysicsShell->applyHit(p_in_object_space,vimpulse,mag,element,hit_type);
		}

		if (P >= 0.0011f && who)
		{
			IKinematics* K = PKinematics(Visual());
			IKinematics* K_who = PKinematics(who->Visual());
			if (K && K_who)
			{
				SGameMtlPair* mtl_pair = GMLib.GetMaterialPair(K_who->LL_GetData(K_who->LL_GetBoneRoot()).game_mtl_idx, K->LL_GetData(element).game_mtl_idx);
				if (mtl_pair)
				{
					Fvector collide_pos;
					collide_pos.set(XFORM().c);
					collide_pos.add(p_in_object_space);
					Fmatrix pos;
					pos.k.set(dir);
					Fvector::generate_orthonormal_basis(pos.k, pos.j, pos.i);
					pos.c.set(collide_pos);
					if (!mtl_pair->CollideSounds.empty())
					{
						ref_sound* pSound = &mtl_pair->CollideSounds[::Random.randI(0, mtl_pair->CollideSounds.size())];
						if (pSound && pSound->_p)
						{
							float volume = 0.5f+ P;
							float freq = ::Random.randF(0.9f, 1.1f);
							// Car impact sounds follow the same rule as the
							// engine and the doors: occluders must not muffle
							// the car's own sounds.
							pSound->play_no_feedback(0, sm_NoOCC, 0, &pos.c, &volume, &freq);
						}
					}
					if (P >= 0.011f)
					{
						if (!mtl_pair->CollideParticles.empty())
							Level().ph_commander().add_call(new CPHOnesCondition(), new CCarParticlesPlayCall(pos, zero_vel, *mtl_pair->CollideParticles[::Random.randI(0, mtl_pair->CollideParticles.size())]));
						else
							Level().ph_commander().add_call(new CPHOnesCondition(), new CCarParticlesPlayCall(pos, zero_vel, "phy_fx\\generic_body_dust_01"));
					}
				}
			}
		}
	} else
	{
		m_pPhysicsShell->applyHit(p_in_object_space,dir,impulse,element,hit_type);
	}
}

void CCar::ApplyDamage(u16 level)
{
	if (level == m_level_applied) return;

	const u16 OldLevel = m_level_applied;

	// Mark the level as applied before running the effects, like the original
	// car did. Starting the legacy fuse raises health back to the level 2
	// threshold and calls HitEffect() again; with the level still unapplied
	// that re-entered ApplyDamage(2) and restarted the check.
	CDamagableItem::ApplyDamage(level);

	if (level > OldLevel)
	{
		switch(level)
		{
			case 1: m_damage_particles.Play1(this);break;
			case 2:
				if (!m_zero_health_explosion_timer && !CDelayedActionFuse::isActive())
					CDelayedActionFuse::CheckCondition(GetfHealth());
				m_damage_particles.Play2(this);
				break;
			case 3:
				if (m_zero_health_explosion_timer)
					StartExplosionTimer();
				break;
		}
	}
	else
	{
		if (m_zero_health_explosion_timer)
		{
			if (level < 3)
				StopExplosionTimer();
		}
		else if (level < 2)
		{
			CDelayedActionFuse::Reset();
		}

		if (level < 2)
			m_damage_particles.Stop2(this);
		if (level < 1)
			m_damage_particles.Stop1(this);
	}
}

void CCar::UpdateDamageEffects()
{
	const u16 level = DamageLevel();
	if (level < m_level_applied)
	{
		ApplyDamage(level);
	}
}

void CCar::RepairDamageItems()
{
	for (auto& door : m_doors)
	{
		door.second.Repair();
	}
	for (auto& wheel : m_wheels_map)
	{
		wheel.second.Repair();
	}
}

bool CCar::HasDamagedParts()
{
	for (auto& door : m_doors)
	{
		if (door.second.IsDamaged())
			return true;
	}
	for (auto& wheel : m_wheels_map)
	{
		if (wheel.second.IsDamaged())
			return true;
	}
	return false;
}

bool CCar::RepairFromItem()
{
	bool Repaired = false;

	const float MaxHealth = GetMaxHealth();
	if (MaxHealth > 0.f)
	{
		// A burning car can have negative health after Die(). Repair from the
		// burning state must restore health from zero, otherwise one repair
		// item would leave the car below zero and consume the item for nothing.
		const float OldHealth = std::max(GetfHealth(), 0.f);
		if (OldHealth < MaxHealth)
		{
			float Fraction = RepairAmount;
			clamp(Fraction, 0.f, 1.f);
			const float Amount = MaxHealth * Fraction;
			if (Amount > 0.f)
			{
				float NewHealth = OldHealth + Amount;
				if (NewHealth > MaxHealth)
					NewHealth = MaxHealth;

				SetfHealth(NewHealth);
				Repaired = true;
			}
		}
	}

	// A repair item always restores doors and wheels completely, even when the
	// body health is only partially restored or is already full.
	if (HasDamagedParts())
	{
		RepairDamageItems();
		Repaired = true;
	}

	return Repaired;
}

float CCar::SetfHealth(float value)
{
	float result = CEntity::SetfHealth(value);

	// A destroyed engine cannot keep running. Stall before the explosion
	// timer starts so the car stops immediately at zero health.
	if (value <= 0.f && b_engine_on)
		Stall();

	if (m_car_sound)
	{
		if (value > 0.f)
			m_car_sound->StopFire();
		else
			m_car_sound->StartFire();
	}

	if (m_zero_health_explosion_timer)
	{
		if (value > 0.f)
			StopExplosionTimer();
		else
			StartExplosionTimer();
	}
	CDamagableItem::HitEffect();
	UpdateDamageEffects();
	return result;
}

void CCar::StartExplosionTimer(float time)
{
	if (b_exploded || !m_zero_health_explosion_timer)
		return;

	if (GetfHealth() <= 0.f && b_engine_on)
		Stall();

	if (time < 0.f)
	{
		if (CDelayedActionFuse::isActive())
			return;
		time = m_explosion_delay;
	}

	if (time <= 0.f)
	{
		CarExplode();
		return;
	}

	CDelayedActionFuse::Reset();
	CDelayedActionFuse::Initialize(time, 0.f);
	if (!CDelayedActionFuse::isInitialized())
	{
		CarExplode();
		return;
	}

	CDelayedActionFuse::CheckCondition(0.f);
	m_damage_particles.Play3(this);
	if (m_car_sound)
		m_car_sound->StartFire();
}

void CCar::StopExplosionTimer()
{
	CDelayedActionFuse::Reset();
	m_damage_particles.Stop3(this);
	if (m_car_sound)
		m_car_sound->StopFire();
}

void CCar::RestoreExplosionState()
{
	if (!m_zero_health_explosion_timer)
		return;

	if (m_saved_explosion_pending)
		StartExplosionTimer(m_saved_explosion_time);
	else if (GetfHealth() <= 0.f)
		StartExplosionTimer();
}

CCar::SDoor* CCar::GetFallbackExitDoor()
{
	if (m_doors.empty())
		return nullptr;

	SDoor* Jointed = nullptr;
	SDoor* Rigid = nullptr;

	for (auto& DoorEntry : m_doors)
	{
		SDoor& Door = DoorEntry.second;
		if (DoorEntry.first == m_bone_trunk)
			continue;
		if (Door.non_exitable)
			continue;

		if (Door.joint != nullptr)
		{
			if (!Door.recursive_door)
				return &Door;
			if (Jointed == nullptr)
				Jointed = &Door;
		}
		else if (Rigid == nullptr)
		{
			Rigid = &Door;
		}
	}

	if (Jointed != nullptr)
		return Jointed;
	if (Rigid != nullptr)
		return Rigid;

	// Every door is a trunk or non-exitable: keep the old map-order fallback.
	return &m_doors.begin()->second;
}

void CCar::RecalculateExitPosition()
{
	if (m_doors.empty() || bones_bind_forms.empty())
	{
		m_exit_position.set(Position());
		return;
	}

	auto door = m_doors.find(m_exit_door_bone);
	if (door != m_doors.end())
	{
		door->second.GetExitPosition(m_exit_position);
		return;
	}

	if (SDoor* Fallback = GetFallbackExitDoor())
		Fallback->GetExitPosition(m_exit_position);
	else
		m_exit_position.set(Position());
}

bool CCar::IsSprintHeld() const
{
	if (!pInput)
		return false;

	return
		Level().IR_GetKeyState(SDL_SCANCODE_LSHIFT) ||
		Level().IR_GetKeyState(SDL_SCANCODE_RSHIFT) ||
		(pInput->GetControllerMode() && pInput->iGetAsyncGamepadKeyState(get_action_dik(kSPRINT_TOGGLE)));
}

void CCar::detach_Actor()
{
	if(!Owner()) return;

	// The occupying client reports the exit before the holder is cleared. A
	// server-side detach (the listen host) drops its owner locally; exits of
	// remote clients are cleared by the GAME_EVENT_MP_CAR_SEAT handler.
	NotifyServerExit();
	if (OnServer())
		m_net_owner = ALife::INVALID_OBJECT_ID;

	const bool SprintHeld = IsSprintHeld();

	// The actor can be detached without a prior CCar::Exit() call (death,
	// forced exit, vehicle destruction). Recompute the point from the current
	// car transform, otherwise the body is moved to a stale exit position or
	// to the world origin.
	RestoreDriverOnExit();
	m_gunner_turret = nullptr;
	m_pending_turret_index = u16(-1);

	// A new attachment always starts from the driver seat unless the entry
	// selection or a save explicitly asked for a passenger seat.
	m_current_seat = DriverSeat;
	m_pending_seat = DriverSeat;

	DestroyDriverHands();
	ResetCabinSound();
	if (OwnerActor())
	{
		OwnerActor()->SetWeaponHideState(INV_STATE_BLOCK_ALL, false);
		}
	CHolderCustom::detach_Actor();
	PPhysicsShell()->remove_ObjectContactCallback(ActorObstacleCallback);
	NeutralDrive();
	Unclutch();
	ResetKeys();
	CurrentGameUI()->UIMainIngameWnd->CarPanel().Show(false);
	if (SprintHeld)
		ReleaseBreaks();
	else
		PressBreaks();
	for (CCarTurret* CWPB : m_car_weapons)
	{
		CWPB->Action(CCarTurret::eWpnActivate, 0);
	}

	processing_deactivate();
	saved_camera = ECarCamType(active_camera->tag);
#ifdef DEBUG
	DBgClearPlots();
#endif
	b_event_exit_car = false;
	m_exit_car_time = 0;
	m_exit_door_bone = BI_NONE;
}

bool CCar::attach_Actor(CGameObject* actor)
{
	b_event_exit_car = false;
	m_exit_car_time = 0;
	m_exit_door_bone = BI_NONE;
	m_dwAttachTime = Device.dwTimeGlobal;
	m_steer_anim_state = 0;
	m_gunner_turret = nullptr;
	if(CPHDestroyable::Destroyed()) return false;
	CHolderCustom::attach_Actor(actor);
	// A shift button released on foot never reaches the car. A new driver
	// must not inherit that hold, even if the old owner was forcibly detached.
	ResetKeys();
	OwnerActor()->InvalidateVehiclePose();

	// The seat is selected on entry (or restored from a save) and may point to
	// a passenger seat. The passenger list can be empty, so validate here
	// instead of at the call site.
	s16 Seat = m_pending_seat;
	if (Seat != DriverSeat && (Seat < 0 || Seat >= s16(m_passenger_seats.size())))
		Seat = DriverSeat;
	m_current_seat = Seat;
	m_pending_seat = DriverSeat;

	actor->XFORM().mul_43	(XFORM(), CurrentSeatTransform());
	OnCameraChange(saved_camera);
	m_pending_camera_view = false;
	PPhysicsShell()->Enable();
	PPhysicsShell()->add_ObjectContactCallback(ActorObstacleCallback);
	processing_activate();
	ReleaseBreaks();
	StopBreaking();
	OwnerActor()->SetWeaponHideState(INV_STATE_BLOCK_ALL, true);

	if (IsDriverSeat())
		LoadDriverHands();
	else
		DestroyDriverHands();

	// Report the entry seat chosen on this client. A remote attach that comes
	// from SyncRead() is not "my car" and must not echo the value back.
	NotifyServerSeat();

	return true;
}

void CCar::TeleportCarAndDriver(const Fvector& position)
{
	if (m_pPhysicsShell == nullptr || OwnerActor() == nullptr)
	{
		return;
	}

	// Teleporting is a camera operation, not an engine stop. Preserve the
	// current engine and drive state; zeroing the shell velocities below keeps
	// the car stationary at the destination. Keep the car orientation and move
	// it so the driver's seat lands at the requested camera position. Moving
	// the actor alone does not work: the car copies Owner()->XFORM() from its
	// seat transform every frame.
	Fvector SeatPosition;
	XFORM().transform_tiny(SeatPosition, CurrentSeatTransform().c);

	Fvector Delta;
	Delta.sub(position, SeatPosition);

	Fmatrix CarForm = XFORM();
	CarForm.c.add(Delta);

	if (!m_pPhysicsShell->isActive())
	{
		m_pPhysicsShell->Activate(XFORM(), 0, XFORM());
	}

	m_pPhysicsShell->Enable();
	m_pPhysicsShell->SetGlTransformDynamic(CarForm);
	m_pPhysicsShell->set_LinearVel(zero_vel);
	m_pPhysicsShell->set_AngularVel(zero_vel);

	Fmatrix CarWorld;
	m_pPhysicsShell->GetGlobalTransformDynamic(&CarWorld);
	XFORM().set(CarWorld);
	spatial_move();

	OwnerActor()->XFORM().mul_43(XFORM(), CurrentSeatTransform());

	if (characters_scraper_shell != nullptr)
	{
		characters_scraper_shell->SetTransform(XFORM(), mh_clear);
		characters_scraper_shell->set_LinearVel(zero_vel);
		characters_scraper_shell->set_AngularVel(zero_vel);
	}
}

bool CCar::Enter(const Fvector& pos,const Fvector& dir,const Fvector& foot_pos)
{
	Fvector enter_pos;
	enter_pos.add(pos,foot_pos);
	enter_pos.mul(0.5f);
	for(auto i=m_doors.begin();i!=m_doors.end();++i)
	{
		if(i->second.CanEnter(pos,dir,enter_pos) && i->second.IsDistOfSight(pos))
			return true;
	}
	return false;
}

bool CCar::Exit(const Fvector& pos,const Fvector& dir)
{
	SDoor* BestDoor = nullptr;
	float BestScore = -1.0e30f;

	Fvector LookDir = dir;
	LookDir.y = 0.f;
	const bool HasLookDir = safe_normalize(LookDir);

	for (auto& Door : m_doors)
	{
		if (!Door.second.CanExit(pos, dir))
			continue;

		// Prefer the door the player is actually looking through. Without this,
		// several open doors (for example a previously opened left door) make
		// Exit pick the first one in map order instead of the intended door.
		float Score = Door.second.TestPass(pos, dir) ? 2.f : 0.f;
		if (HasLookDir)
		{
			Fvector ToDoor = Door.second.GetWorldPosition();
			ToDoor.sub(pos);
			ToDoor.y = 0.f;
			if (safe_normalize(ToDoor))
				Score += ToDoor.dotproduct(LookDir);
		}

		if (!BestDoor || Score > BestScore)
		{
			BestDoor = &Door.second;
			BestScore = Score;
		}
	}

	if (!BestDoor)
		return false;

	// detach_Actor() recalculates the exit point from m_exit_door_bone.
	m_exit_door_bone = BestDoor->bone_id;
	BestDoor->GetExitPosition(m_exit_position);
	return true;

}

void CCar::DoExit()
{
	CActor* A=OwnerActor();
	if(A)
	{
		if (SDoor* ExitDoor = GetFallbackExitDoor())
			ExitDoor->GetExitPosition(m_exit_position);
		else
			m_exit_position.set(Position());
		A->detach_Vehicle();

		if (CurrentGameUI()->UIMainIngameWnd->CarPanel().IsShown())
			CurrentGameUI()->UIMainIngameWnd->CarPanel().Show(false);
	}
}
static void loadcamera(LPCSTR section, CInifile *ini, CCameraBase* cam)
{
	if(!ini->section_exist(section)) return;

	if(ini->line_exist(section,"rot_speed"))
		cam->rot_speed			= ini->r_fvector3(section,"rot_speed");
	if(ini->line_exist(section,"lim_yaw"))
		cam->lim_yaw			= ini->r_fvector2(section,"lim_yaw");
	if(ini->line_exist(section,"lim_pitch"))
		cam->lim_pitch			= ini->r_fvector2(section,"lim_pitch");

	CCameraLook *llcam = smart_cast<CCameraLook*>(cam);
	if (llcam)
	{
		if(ini->line_exist(section,"lim_zoom"))
		{
			llcam->SetZoomLimits(ini->r_fvector2(section,"lim_zoom"));
		}
	}

	cam->bClampPitch		= (0!=cam->lim_pitch[0])||(0!=cam->lim_pitch[1]);
	cam->bClampYaw			= (0!=cam->lim_yaw[0])||(0!=cam->lim_yaw[1]);

	if (cam->bClampPitch)	cam->pitch = (cam->lim_pitch[0]+cam->lim_pitch[1])*0.5f;
	if (cam->bClampYaw)		cam->yaw	  = (cam->lim_yaw[0]+cam->lim_yaw[1])*0.5f;
}
void CCar::ParseDefinitions()
{
	LoadSurfaceParams();
	LoadCollisionSounds();

	IKinematics* pKinematics = smart_cast<IKinematics*>(Visual());
	CInifile* ini = pKinematics->LL_UserData();
	if (ini)
	{
		LoadExplosionAndDriverDefinitions(ini, pKinematics);
		LoadPassengerDefinitions(ini, pKinematics);
		LoadHandlingAndCameraDefinitions(ini);
		LoadEngineDefinitions(ini);
		LoadSoundDefinitions(ini);
		LoadExhaustDefinitions(ini);
		LoadTransmissionDefinitions(ini);
		LoadVisualDefinitions(ini);
	}
}

void CCar::LoadSurfaceParams()
{
	m_surface_params.clear();

	if (!pSettings || !pSettings->line_exist(cNameSect_str(), "surface_params"))
		return;

	LPCSTR SectionName = pSettings->r_string(cNameSect_str(), "surface_params");
	if (!pSettings->section_exist(SectionName))
	{
		Msg("! [%s] surface_params section '%s' does not exist", cNameSect_str(), SectionName);
		return;
	}

	const CInifile::Sect& Section = pSettings->r_section(SectionName);
	for (const CInifile::Item& Item : Section.Data)
	{
		auto MaterialIt = GMLib.GetMaterialIt(Item.first.c_str());
		if (MaterialIt == GMLib.LastMaterial())
		{
			// The car pack is shared by several games, so a surface entry may
			// legitimately be absent from this game's gamemtl.xr.
#ifndef MASTER_GOLD
			Msg("~ [%s] skipping surface material '%s' from '%s' (not present in this game)", cNameSect_str(), Item.first.c_str(), SectionName);
#endif
			continue;
		}

		const Fvector2 Values = pSettings->r_fvector2(SectionName, Item.first.c_str());

		SSurfaceParams Params;
		Params.HasFriction = Values.x >= 0.f;
		Params.Friction = Params.HasFriction ? Values.x : 1.f;
		Params.HasFlotation = Values.y >= 0.f;
		Params.Flotation = Params.HasFlotation ? Values.y : 1.f;

		if (Params.HasFriction)
			clamp(Params.Friction, 0.f, 10.f);
		if (Params.HasFlotation)
			clamp(Params.Flotation, 0.f, 1.f);

		m_surface_params[(*MaterialIt)->ID] = Params;
	}
}

const CCar::SSurfaceParams* CCar::FindSurfaceParams(const SGameMtl* Material) const
{
	if (!Material)
		return nullptr;

	auto It = m_surface_params.find(Material->ID);
	return It == m_surface_params.end() ? nullptr : &It->second;
}

void CCar::LoadExplosionAndDriverDefinitions(CInifile* ini, IKinematics* pKinematics)
{
	if (ini->section_exist("explosion"))
		CExplosive::Load(ini, "explosion");

	m_sits_transforms.set(pKinematics->LL_GetTransform(pKinematics->LL_BoneID(ini->read_if_exists<str_c>("car_definition", "driver_place", pKinematics->LL_BoneName_dbg(pKinematics->LL_GetBoneRoot())))));

	Fmatrix	driver_xform_tune;
	Fvector driver_direction = (ini->read_if_exists<Fvector3>("car_definition", "driver_direction", Fvector().set(0.0f, 0.0f, 0.0f)));
	driver_xform_tune.setXYZ(deg2rad(driver_direction.x), deg2rad(driver_direction.y), deg2rad(driver_direction.z));
	driver_xform_tune.c.set(ini->read_if_exists<Fvector3>("car_definition", "driver_position", Fvector().set(0.0f, 0.0f, 0.0f)));
	m_sits_transforms.mulB_43(driver_xform_tune);

	FirstPersonSeatOffset.reset();
	// The release INI reader can leave missing components untouched.
	Fvector Offset{std::numeric_limits<float>::quiet_NaN()};
	if (ini->r_fvector3_nullable("car_definition", "camera_pos_firsteye_seat_offset", Offset) && _valid(Offset))
	{
		FirstPersonSeatOffset = Offset;
	}

	// Original vehicles use the single camera_pos key. Cars-Ext splits it
	// into first/look/free positions; keep the original key as fallback.
	const Fvector DefaultCameraPos = ini->read_if_exists<Fvector3>("car_definition", "camera_pos", Fvector().set(0.0f, 0.0f, 0.0f));
	m_camera_position[EctFirstCam] = ini->read_if_exists<Fvector3>("car_definition", "camera_pos_firsteye", DefaultCameraPos);
	m_camera_position[EctSecondCam] = ini->read_if_exists<Fvector3>("car_definition", "camera_pos_look", m_camera_position[EctFirstCam]);
	m_camera_position[EctThridCam] = ini->read_if_exists<Fvector3>("car_definition", "camera_pos_free", m_camera_position[EctSecondCam]);
	m_camera_position[EctFourthCam] = ini->read_if_exists<Fvector3>("car_definition", "camera_pos_free2", m_camera_position[EctThridCam]);

	m_camera_inertion_n = ini->read_if_exists<float>("car_definition", "camera_inertion_n", m_camera_inertion_n);
	m_camera_inertion_k = ini->read_if_exists<float>("car_definition", "camera_inertion_k", m_camera_inertion_k);
	m_camera_angle_factor = ini->read_if_exists<float>("car_definition", "camera_angle_factor", m_camera_angle_factor);
	clamp(m_camera_angle_factor, 0.1f, 2.f);
}

void CCar::LoadPassengerDefinitions(CInifile* ini, IKinematics* pKinematics)
{
	m_passenger_seats.clear();

	if (ini == nullptr || pKinematics == nullptr || !ini->section_exist("car_definition"))
		return;

	const CInifile::Sect& Section = ini->r_section("car_definition");
	xr_map<u32, SPassengerSeat> Seats;

	constexpr LPCSTR PlacePrefix = "passenger_place_";
	constexpr size_t PlacePrefixLength = 16;

	for (const CInifile::Item& Item : Section.Data)
	{
		LPCSTR Key = Item.first.c_str();
		if (Key == nullptr || _strnicmp(Key, PlacePrefix, PlacePrefixLength) != 0)
			continue;

		LPCSTR Suffix = Key + PlacePrefixLength;
		if (Suffix[0] == 0)
			continue;

		// Numbers may have gaps; anything after the prefix has to be a number.
		bool Numeric = true;
		for (LPCSTR Character = Suffix; *Character != 0; ++Character)
		{
			if (*Character < '0' || *Character > '9')
			{
				Numeric = false;
				break;
			}
		}
		if (!Numeric)
			continue;

		const u32 Number = u32(atoi(Suffix));
		if (Number == 0)
		{
			// The driver is the implicit seat zero; passenger keys are 1-based.
			Msg("! [%s] '%s': passenger seat numbers start at 1, ignored", cNameSect_str(), Key);
			continue;
		}

		if (Seats.size() >= MaxPassengerSeats)
		{
			Msg("! [%s] passenger seat limit is %u, '%s' ignored", cNameSect_str(), u32(MaxPassengerSeats), Key);
			continue;
		}

		const char* BoneName = Item.second.c_str();
		const u16 Bone = pKinematics->LL_BoneID(BoneName);
		if (Bone == BI_NONE)
		{
			Msg("! [%s] passenger seat '%s': bone '%s' not found", cNameSect_str(), Key, BoneName);
			continue;
		}

		SPassengerSeat& Seat = Seats[Number];
		Seat.BoneId = Bone;
		Seat.SeatTransform.set(pKinematics->LL_GetTransform(Bone));

		string64 LineName;
		xr_sprintf(LineName, "passenger_position_%u", Number);
		const Fvector Position = ini->read_if_exists<Fvector3>("car_definition", LineName, Fvector().set(0.f, 0.f, 0.f));
		xr_sprintf(LineName, "passenger_direction_%u", Number);
		const Fvector Direction = ini->read_if_exists<Fvector3>("car_definition", LineName, Fvector().set(0.f, 0.f, 0.f));

		Fmatrix SeatTune;
		SeatTune.setXYZ(deg2rad(Direction.x), deg2rad(Direction.y), deg2rad(Direction.z));
		SeatTune.c.set(Position);
		Seat.SeatTransform.mulB_43(SeatTune);

		Seat.CameraPosition = m_camera_position[EctFirstCam];
		if (!FirstPersonSeatOffset)
		{
			xr_sprintf(LineName, "camera_pos_firsteye_passenger_%u", Number);
			if (ini->line_exist("car_definition", LineName))
			{
				Seat.CameraPosition = ini->r_fvector3("car_definition", LineName);
			}
			else
			{
				Msg("~ [%s] '%s' is missing, using camera_pos_firsteye", cNameSect_str(), LineName);
			}
		}
	}

	// Keep the configured seat order, so a saved seat index stays valid when
	// the numbers have gaps.
	m_passenger_seats.reserve(Seats.size());
	for (const auto& Entry : Seats)
		m_passenger_seats.push_back(Entry.second);
}

const Fmatrix& CCar::CurrentSeatTransform() const
{
	if (m_current_seat >= 0 && m_current_seat < s16(m_passenger_seats.size()))
		return m_passenger_seats[size_t(m_current_seat)].SeatTransform;

	return m_sits_transforms;
}

Fvector CCar::CurrentFirstPersonCameraPosition() const
{
	if (FirstPersonSeatOffset)
	{
		// The tuned seat places the actor in car space; cam_Update applies the car's world transform.
		Fvector Position;
		CurrentSeatTransform().transform_tiny(Position, *FirstPersonSeatOffset);
		return Position;
	}

	if (m_current_seat >= 0 && m_current_seat < s16(m_passenger_seats.size()))
	{
		return m_passenger_seats[size_t(m_current_seat)].CameraPosition;
	}

	return m_camera_position[EctFirstCam];
}

s16 CCar::SelectEntrySeat(const Fvector& enter_pos)
{
	// The saved camera view belongs to the car, not to the player: a car left
	// in a third-person view always puts the next driver behind the wheel,
	// while a first-person car picks the seat nearest to the entry point.
	// attach_Actor restores saved_camera, so use it here as well.
	if (saved_camera != EctFirstCam || m_passenger_seats.empty())
		return DriverSeat;

	Fvector SeatPosition;
	XFORM().transform_tiny(SeatPosition, m_sits_transforms.c);
	float BestDistance = SeatPosition.distance_to(enter_pos);
	s16 BestSeat = DriverSeat;

	for (size_t Index = 0; Index < m_passenger_seats.size(); ++Index)
	{
		XFORM().transform_tiny(SeatPosition, m_passenger_seats[Index].SeatTransform.c);
		const float Distance = SeatPosition.distance_to(enter_pos);
		if (Distance < BestDistance)
		{
			BestDistance = Distance;
			BestSeat = s16(Index);
		}
	}

	return BestSeat;
}

s16 CCar::FindSeatSwitchTarget(const Fvector& look_pos, const Fvector& look_dir)
{
	if (active_camera == nullptr || active_camera->tag != EctFirstCam)
		return InvalidSeat;

	if (!HasPassengerSeats() || IsGunnerActive())
		return InvalidSeat;

	Fvector LookDir = look_dir;
	if (!safe_normalize(LookDir))
		return InvalidSeat;

	const float MinDot = cosf(SeatSwitchMaxAngle);
	s16 BestSeat = InvalidSeat;
	float BestDot = MinDot;
	float BestDistance = SeatSwitchMaxDistance;

	auto Consider = [&](s16 Seat, const Fvector& LocalPosition)
	{
		if (Seat == m_current_seat)
			return;

		Fvector SeatPosition;
		XFORM().transform_tiny(SeatPosition, LocalPosition);

		Fvector ToSeat;
		ToSeat.sub(SeatPosition, look_pos);
		const float Distance = ToSeat.magnitude();
		if (Distance <= EPS || Distance > SeatSwitchMaxDistance)
			return;

		const float Dot = ToSeat.dotproduct(LookDir) / Distance;
		if (Dot < MinDot)
			return;

		if (BestSeat == InvalidSeat || Dot > BestDot + EPS ||
			(fsimilar(Dot, BestDot, 0.001f) && Distance < BestDistance))
		{
			BestSeat = Seat;
			BestDot = Dot;
			BestDistance = Distance;
		}
	};

	Consider(DriverSeat, m_sits_transforms.c);
	for (size_t Index = 0; Index < m_passenger_seats.size(); ++Index)
		Consider(s16(Index), m_passenger_seats[Index].SeatTransform.c);

	return BestSeat;
}

bool CCar::SwitchSeat(s16 seat)
{
	CActor* Driver = OwnerActor();
	if (Driver == nullptr || IsGunnerActive())
		return false;

	if (seat == m_current_seat)
		return false;

	if (seat != DriverSeat && (seat < 0 || seat >= s16(m_passenger_seats.size())))
		return false;

	// A seat change cancels the current driving input, both when leaving the
	// driver seat and when returning to it.
	ReleaseInput();
	ApplySeat(seat);
	NotifyServerSeat();
	return true;
}

void CCar::ApplySeat(s16 seat)
{
	// The index also arrives from the network. The server has no passenger bone
	// list (no visuals on a dedicated server), so it only clamps the wire range
	// and stores the owner's index for the next SyncWrite. A client with an
	// attached actor validates the index against its own parsed list instead.
	if (seat < DriverSeat || seat >= s16(MaxPassengerSeats))
		seat = DriverSeat;
	else if (OwnerActor() != nullptr && seat != DriverSeat && seat >= s16(m_passenger_seats.size()))
		seat = DriverSeat;

	if (seat == m_current_seat)
		return;

	m_current_seat = seat;

	// The server carries the seat without an attached actor so the next
	// SyncWrite tells the other clients where the player sits. Only a real
	// actor needs its body and animation moved.
	CActor* Driver = OwnerActor();
	if (Driver == nullptr)
		return;

	m_steer_anim_state = 0;
	m_driver_first_person_escape_rotation = 0.f;
	Driver->SetVehicleVisualRotation(0.f);

	// The turret owns the body pose until it is released. Remember the seat:
	// UpdateGunnerState() places the actor on it after the turret.
	if (IsGunnerActive())
		return;

	Driver->XFORM().mul_43(XFORM(), CurrentSeatTransform());
	Driver->ReapplyVehicleVisual();
	if (seat == DriverSeat && Driver->IsMyCamera())
	{
		LoadDriverHands();
	}
	else
	{
		DestroyDriverHands();
	}
}

void CCar::LoadHandlingAndCameraDefinitions(CInifile* ini)
{
	m_current_rpm_brp_n_max = pSettings->read_if_exists<float>(cNameSect_str(), "handbrake_rpm_threshold", m_current_rpm_brp_n_max);
	m_current_rpm_brp_decrease = pSettings->read_if_exists<float>(cNameSect_str(), "handbrake_rpm_decrease", m_current_rpm_brp_decrease);
	m_slip_sliding_threshold = pSettings->read_if_exists<float>(cNameSect_str(), "slip_sliding_threshold", m_slip_sliding_threshold);
	// vel_sliding_threshold is configured in km/h and converted to m/s where
	// wheel and car speeds are compared.
	m_vel_sliding_threshold = pSettings->read_if_exists<float>(cNameSect_str(), "vel_sliding_threshold", m_vel_sliding_threshold);
	const float ConfiguredRainScale = pSettings->read_if_exists<float>(cNameSect_str(), "rain_friction_loss_scale", 1.f);
	RainFrictionLossScale = std::isfinite(ConfiguredRainScale) ? std::max(0.f, ConfiguredRainScale) : 1.f;
	m_friction_slip_factor = pSettings->read_if_exists<float>(cNameSect_str(), "friction_slip_factor", m_friction_slip_factor);
	m_friction2_slip_factor = pSettings->read_if_exists<float>(cNameSect_str(), "friction2_slip_factor", m_friction2_slip_factor);
	m_friction_spin_factor = pSettings->read_if_exists<float>(cNameSect_str(), "friction_spin_factor", m_friction_spin_factor);
	m_friction2_spin_factor = pSettings->read_if_exists<float>(cNameSect_str(), "friction2_spin_factor", m_friction2_spin_factor);
	m_friction_slip_speed = pSettings->read_if_exists<float>(cNameSect_str(), "friction_slip_speed", m_friction_slip_speed);
	m_friction2_steering_wheels = pSettings->read_if_exists<float>(cNameSect_str(), "friction2_steering_wheels", m_friction2_steering_wheels);
	m_friction2_nonsteering_wheels = pSettings->read_if_exists<float>(cNameSect_str(), "friction2_nonsteering_wheels", m_friction2_nonsteering_wheels);
	m_friction2_slip_factor = pSettings->read_if_exists<float>(cNameSect_str(), "friction2_slip_factor", m_friction2_slip_factor);
	m_friction2_brp_boost = pSettings->read_if_exists<float>(cNameSect_str(), "friction2_brp_boost", m_friction2_brp_boost);
	m_drift_start_boost = pSettings->read_if_exists<float>(cNameSect_str(), "drift_start_boost", m_drift_start_boost);
	m_drift_boost_time = pSettings->read_if_exists<float>(cNameSect_str(), "drift_boost_time", m_drift_boost_time);
	m_steer_spin_boost = pSettings->read_if_exists<float>(cNameSect_str(), "steer_spin_boost", m_steer_spin_boost);
	m_steer_speed_boost = pSettings->read_if_exists<float>(cNameSect_str(), "steer_speed_boost", m_steer_speed_boost);
	m_steer_turn_factor = pSettings->read_if_exists<float>(cNameSect_str(), "steer_turn_factor", m_steer_turn_factor);
	m_steer_counter_turn_factor = pSettings->read_if_exists<float>(cNameSect_str(), "steer_counter_turn_factor", m_steer_counter_turn_factor);
	m_steer_turn_compensation = pSettings->read_if_exists<float>(cNameSect_str(), "steer_turn_compensation", m_steer_turn_compensation);
	m_steer_turn_compensation_max = pSettings->read_if_exists<float>(cNameSect_str(), "steer_turn_compensation_max", m_steer_turn_compensation_max);
	m_steer_turn_delta = pSettings->read_if_exists<float>(cNameSect_str(), "steer_turn_delta", m_steer_turn_delta);
	m_brake_boost = pSettings->read_if_exists<float>(cNameSect_str(), "brake_boost", m_brake_boost);
	m_switch_shake_boost = pSettings->read_if_exists<float>(cNameSect_str(), "switch_shake_boost", m_switch_shake_boost);
	m_engine_shake_boost = pSettings->read_if_exists<float>(cNameSect_str(), "engine_shake_boost", m_engine_shake_boost);
	m_wheels_spin_factor_start = pSettings->read_if_exists<float>(cNameSect_str(), "wheels_spin_factor_start", m_wheels_spin_factor_start);
	m_wheels_spin_factor_stop = pSettings->read_if_exists<float>(cNameSect_str(), "wheels_spin_factor_stop", m_wheels_spin_factor_stop);
	m_wheels_sound_delay = pSettings->read_if_exists<float>(cNameSect_str(), "wheels_sound_delay", m_wheels_sound_delay);
	m_firsteye_panel = pSettings->read_if_exists<bool>(cNameSect_str(), "firsteye_panel", m_firsteye_panel);
	DriverHideFirstPerson = pSettings->read_if_exists<bool>(cNameSect_str(), "driver_hide_first_person", DriverHideFirstPerson);
	DriverHideHeadArmsFirstPerson = pSettings->read_if_exists<bool>(cNameSect_str(), "driver_hide_head_arms_first_person", DriverHideHeadArmsFirstPerson);
	m_driver_first_person_animations = pSettings->read_if_exists<bool>(cNameSect_str(), "driver_first_person_animations", m_driver_first_person_animations);
	// Camera yaw at which the visible first-person model starts turning with
	// the view. 0 keeps the feature off; 179 is the largest meaningful yaw.
	m_driver_first_person_escape_angle = pSettings->read_if_exists<float>(cNameSect_str(), "driver_first_person_escape_angle", 0.f);
	clamp(m_driver_first_person_escape_angle, 0.f, 179.f);
	// SoC and CoP/CS use different actor skeletons, so their car animation
	// OMFs are not interchangeable. SoC reads the dedicated key.
	m_driver_car_animation = pSettings->read_if_exists<str_c>(
		cNameSect_str(),
		IsSocGame() ? "driver_car_animation_soc" : "driver_car_animation",
		"");
	m_allow_inventory_control = pSettings->read_if_exists<bool>(cNameSect_str(), "allow_inventory_control", m_allow_inventory_control);
	m_allow_mutant_bite_in_car = pSettings->read_if_exists<bool>(cNameSect_str(), "allow_mutant_bite_in_car", m_allow_mutant_bite_in_car);
	m_poltergeist_can_lift = pSettings->read_if_exists<bool>(cNameSect_str(), "poltergeist_can_lift", m_poltergeist_can_lift);
	m_interior_volume = pSettings->read_if_exists<float>(cNameSect_str(), "interior_volume", m_interior_volume);
	m_hit_stall_threshold = pSettings->read_if_exists<float>(cNameSect_str(), "hit_stall_threshold", m_hit_stall_threshold);
	m_hit_anomaly_scale = pSettings->read_if_exists<float>(cNameSect_str(), "hit_anomaly_scale", m_hit_anomaly_scale);
	m_hit_actor_scale = pSettings->read_if_exists<float>(cNameSect_str(), "hit_actor_scale", m_hit_actor_scale);
	clamp(m_hit_actor_scale, 0.f, 1000.f);
	m_trampoline_impulse_factor = pSettings->read_if_exists<float>(cNameSect_str(), "trampoline_impulse_factor", m_trampoline_impulse_factor);
	clamp(m_trampoline_impulse_factor, 0.f, 1000.f);
	m_mutant_hit_impulse_factor = pSettings->read_if_exists<float>(cNameSect_str(), "mutant_hit_impulse_factor", m_mutant_hit_impulse_factor);
	clamp(m_mutant_hit_impulse_factor, 0.f, 5.f);
	m_burer_gravi_impulse_factor = pSettings->read_if_exists<float>(cNameSect_str(), "burer_gravi_impulse_factor", m_burer_gravi_impulse_factor);
	clamp(m_burer_gravi_impulse_factor, 0.f, 5.f);
	m_burer_gravi_damage_factor = pSettings->read_if_exists<float>(cNameSect_str(), "burer_gravi_damage_factor", m_burer_gravi_damage_factor);
	clamp(m_burer_gravi_damage_factor, 0.f, 100.f);
	m_push_impulse_factor = pSettings->read_if_exists<float>(cNameSect_str(), "push_impulse_factor", m_push_impulse_factor);
	clamp(m_push_impulse_factor, 0.f, 10.f);
	auto ReadCrashSpeed = [&](const char* key, float& value)
	{
		value = pSettings->read_if_exists<float>(cNameSect_str(), key, -1.f);
		if (value >= 0.f)
			clamp(value, 0.f, 1000.f);
		else
			value = -1.f;
	};

	ReadCrashSpeed("ram_crash_speed_min_lower", m_ram_crash_speed_min_lower);
	ReadCrashSpeed("ram_crash_speed_min_override", m_ram_crash_speed_min_override);
	ReadCrashSpeed("ram_crash_speed_max_lower", m_ram_crash_speed_max_lower);
	ReadCrashSpeed("ram_crash_speed_max_override", m_ram_crash_speed_max_override);

	if (m_ram_crash_speed_min_lower >= 0.f && m_ram_crash_speed_min_override >= 0.f)
		Msg("! [%s] ram_crash_speed_min_override overrides ram_crash_speed_min_lower", cNameSect_str());
	if (m_ram_crash_speed_max_lower >= 0.f && m_ram_crash_speed_max_override >= 0.f)
		Msg("! [%s] ram_crash_speed_max_override overrides ram_crash_speed_max_lower", cNameSect_str());

	m_ram_push_scale = pSettings->read_if_exists<float>(cNameSect_str(), "ram_push_scale", m_ram_push_scale);
	clamp(m_ram_push_scale, 0.f, 10.f);
	m_ram_max_push_speed = pSettings->read_if_exists<float>(cNameSect_str(), "ram_max_push_speed", m_ram_max_push_speed);
	clamp(m_ram_max_push_speed, 0.f, 100.f);
	m_ram_contact_memory = pSettings->read_if_exists<float>(cNameSect_str(), "ram_contact_memory", m_ram_contact_memory);
	clamp(m_ram_contact_memory, 0.f, 2000.f);
	m_ram_min_speed = pSettings->read_if_exists<float>(cNameSect_str(), "ram_min_speed", m_ram_min_speed);
	clamp(m_ram_min_speed, 0.f, 50.f);
	m_ram_separation_bias = pSettings->read_if_exists<float>(cNameSect_str(), "ram_separation_bias", m_ram_separation_bias);
	clamp(m_ram_separation_bias, 0.f, 15.f);
	m_ram_mutant_push_speed = pSettings->read_if_exists<float>(cNameSect_str(), "ram_mutant_push_speed", m_ram_mutant_push_speed);
	clamp(m_ram_mutant_push_speed, 0.f, 5.f);
	m_ram_mutant_slide_scale = pSettings->read_if_exists<float>(cNameSect_str(), "ram_mutant_slide_scale", m_ram_mutant_slide_scale);
	clamp(m_ram_mutant_slide_scale, 0.f, 1.f);

	m_ram_mutant_slide_lock = pSettings->read_if_exists<float>(cNameSect_str(), "ram_mutant_slide_lock", m_ram_mutant_slide_lock);
	clamp(m_ram_mutant_slide_lock, 0.f, 5000.f);
	m_ram_mutant_slide_flip = pSettings->read_if_exists<float>(cNameSect_str(), "ram_mutant_slide_flip", m_ram_mutant_slide_flip);
	clamp(m_ram_mutant_slide_flip, 0.f, 1.f);
	m_ram_mutant_slide_confirm = pSettings->read_if_exists<float>(cNameSect_str(), "ram_mutant_slide_confirm", m_ram_mutant_slide_confirm);
	clamp(m_ram_mutant_slide_confirm, 0.f, 2000.f);
	m_ram_mutant_slide_memory = pSettings->read_if_exists<float>(cNameSect_str(), "ram_mutant_slide_memory", m_ram_mutant_slide_memory);
	clamp(m_ram_mutant_slide_memory, 0.f, 5000.f);

	m_ram_start_push_speed = pSettings->read_if_exists<float>(cNameSect_str(), "ram_start_push_speed", m_ram_start_push_speed);
	clamp(m_ram_start_push_speed, 0.f, 5.f);

	RamCorpseTeleportFactor = std::max(0.f, pSettings->read_if_exists<float>(cNameSect_str(), "ram_corpse_teleport_factor", 1.f));

	// Multiplier of the full chassis speed at the damaging contact.
	m_ram_corpse_speed_factor = pSettings->read_if_exists<float>(cNameSect_str(), "ram_corpse_speed_factor", m_ram_corpse_speed_factor);
	clamp(m_ram_corpse_speed_factor, 0.f, 10.f);

	// Fixed momentum of the pseudogiant ground kick for this car, kg*m/s.
	// -1 keeps the legacy 20 * car_mass impulse, 0 disables the car push.
	m_gigant_kick_impulse = pSettings->read_if_exists<float>(cNameSect_str(), "gigant_kick_impulse", m_gigant_kick_impulse);
	if (m_gigant_kick_impulse >= 0.f)
		clamp(m_gigant_kick_impulse, 0.f, 200000.f);

	loadcamera("car_firsteye_cam", ini, camera[EctFirstCam]);
	loadcamera("car_look_cam", ini, camera[EctSecondCam]);
	m_roll_lock_second = ini->read_if_exists<bool>("car_look_cam", "roll_lock", false);
	loadcamera("car_free_cam", ini, camera[EctThridCam]);
	loadcamera("car_free_cam", ini, camera[EctFourthCam]);
}

void CCar::LoadEngineDefinitions(CInifile* ini)
{
	if (ini->line_exist("car_definition", "engine_power"))
	{
		m_max_power = ini->r_float("car_definition", "engine_power");
		m_max_power *= (0.8f * 1000.f);
	}
	if (ini->line_exist("car_definition", "engine_power_reverse_factor"))
	{
		m_power_reverse_factor = ini->r_float("car_definition", "engine_power_reverse_factor");
	}

	if (ini->line_exist("car_definition", "max_engine_rpm"))
	{
		m_max_rpm = ini->r_float("car_definition", "max_engine_rpm");
		m_max_rpm *= (1.f / 60.f * 2.f * M_PI);
	}

	if (ini->line_exist("car_definition", "idling_engine_rpm"))
	{
		m_min_rpm = ini->r_float("car_definition", "idling_engine_rpm");
		m_min_rpm *= (1.f / 60.f * 2.f * M_PI);
	}

	m_start_probability = ini->read_if_exists<float>("car_definition", "start_probability", m_start_probability);
	clamp(m_start_probability, 0.f, 1.f);

	if (ini->line_exist("car_definition", "max_power_rpm"))
	{
		m_power_rpm = ini->r_float("car_definition", "max_power_rpm");
		m_power_rpm *= (1.f / 60.f * 2.f * M_PI);
	}

	if (ini->line_exist("car_definition", "max_torque_rpm"))
	{
		m_torque_rpm = ini->r_float("car_definition", "max_torque_rpm");
		m_torque_rpm *= (1.f / 60.f * 2.f * M_PI);
	}

	if (ini->line_exist("car_definition", "sound_rpm"))
	{
		m_sound_rpm = ini->r_float("car_definition", "sound_rpm");
		m_sound_rpm *= (1.f / 60.f * 2.f * M_PI);
	}

	m_power_increment_factor = ini->read_if_exists<float>("car_definition", "power_increment_factor", m_power_increment_factor);
	m_power_decrement_factor = ini->read_if_exists<float>("car_definition", "power_decrement_factor", m_power_decrement_factor);
	m_rpm_increment_factor = ini->read_if_exists<float>("car_definition", "rpm_increment_factor", m_rpm_increment_factor);
	m_rpm_decrement_factor = ini->read_if_exists<float>("car_definition", "rpm_decrement_factor", m_rpm_decrement_factor);
	m_rpm_start_factor = ini->read_if_exists<float>("car_definition", "rpm_start_factor", m_rpm_start_factor);
	if (!std::isfinite(m_rpm_start_factor))
		m_rpm_start_factor = 1.05f;
	clamp(m_rpm_start_factor, 1.f, 10.f);
	m_rpm_brp_increment_factor = ini->read_if_exists<float>("car_definition", "rpm_brp_increment_factor", m_rpm_brp_increment_factor);
	m_rpm_brp_decrement_factor = ini->read_if_exists<float>("car_definition", "rpm_brp_decrement_factor", m_rpm_brp_decrement_factor);

	m_power_neutral_factor = ini->read_if_exists<float>("car_definition", "power_neutral_factor", m_power_neutral_factor);
	clamp(m_power_neutral_factor, 0.0f, 1.0f);

	m_nitro = ini->read_if_exists<bool>("car_definition", "nitro", m_nitro);
	m_nitro_power_factor = ini->read_if_exists<float>("car_definition", "nitro_power_factor", m_nitro_power_factor);
	m_nitro_fuel_factor = ini->read_if_exists<float>("car_definition", "nitro_fuel_factor", m_nitro_fuel_factor);
	m_nitro_friction_factor = ini->read_if_exists<float>("car_definition", "nitro_friction_factor", m_nitro_friction_factor);
	m_nitro_wheelie_boost = ini->read_if_exists<float>("car_definition", "nitro_wheelie_boost", m_nitro_wheelie_boost);
	m_wheelie_boost = ini->read_if_exists<float>("car_definition", "wheelie_boost", m_wheelie_boost);
	m_nitro_wheelie_friction_brp_factor = ini->read_if_exists<float>("car_definition", "nitro_wheelie_friction_brp_factor", m_nitro_wheelie_friction_brp_factor);
	m_nitro_particle_scale = ini->read_if_exists<float>("car_definition", "nitro_particle_scale", m_nitro_particle_scale);
	b_nitro_particles_enabled = ini->read_if_exists<bool>("car_definition", "nitro_particles_enabled", b_nitro_particles_enabled);
}

void CCar::LoadExhaustDefinitions(CInifile* ini)
{
	// read_if_exists returns the stock effect for a missing or empty
	// exhaust_particles value. A name that is not a loaded effect would assert
	// inside the renderer, so keep the fallback for a bad car config.
	const char* ExhaustParticles = ini->read_if_exists<str_c>("car_definition", "exhaust_particles", DefaultExhaustParticles);
	if (ExhaustParticles != nullptr && ExhaustParticles[0] != '\0' && ParticleEffectExists(ExhaustParticles))
	{
		m_exhaust_particles = ExhaustParticles;
	}
	else
	{
		if (ExhaustParticles != nullptr && ExhaustParticles[0] != '\0')
		{
			Msg("! CCar [%s]: exhaust_particles effect '%s' does not exist, using default '%s'",
				cNameSect().c_str(), ExhaustParticles, DefaultExhaustParticles);
		}

		if (ParticleEffectExists(DefaultExhaustParticles))
		{
			m_exhaust_particles = DefaultExhaustParticles;
		}
		else
		{
			Msg("! CCar [%s]: default exhaust_particles effect '%s' does not exist, exhaust disabled",
				cNameSect().c_str(), DefaultExhaustParticles);
			m_exhaust_particles = "";
		}
	}

	// Damaged exhaust is optional: without this key the engine keeps the normal
	// exhaust at any health. A bad name disables the damaged variant instead of
	// asserting inside the particle library.
	m_exhaust_particles_damaged = "";
	const char* DamagedExhaustParticles = ini->read_if_exists<str_c>("car_definition", "exhaust_particles_damaged", "");
	if (DamagedExhaustParticles != nullptr && DamagedExhaustParticles[0] != '\0')
	{
		if (ParticleEffectExists(DamagedExhaustParticles))
		{
			m_exhaust_particles_damaged = DamagedExhaustParticles;
		}
		else
		{
			Msg("! CCar [%s]: exhaust_particles_damaged effect '%s' does not exist, damaged exhaust disabled",
				cNameSect().c_str(), DamagedExhaustParticles);
		}
	}
	if (ini->line_exist("car_definition", "nitro_particles"))
		m_nitro_particles = ini->r_string("car_definition", "nitro_particles");
	if (ini->line_exist("car_definition", "pop_particles"))
	{
		m_pop = true;
		m_pop_particles = ini->r_string("car_definition", "pop_particles");
	}
	m_pop_probability = ini->read_if_exists<float>("car_definition", "pop_probability", m_pop_probability);
	m_pop_single = ini->read_if_exists<bool>("car_definition", "pop_single", m_pop_single);
}

void CCar::LoadTransmissionDefinitions(CInifile* ini)
{
	b_cvt_transmission = ini->read_if_exists<bool>("car_definition", "cvt_transmission", b_cvt_transmission);
	m_transmission_switch_delay = ini->read_if_exists<float>("car_definition", "transmission_switch_delay", m_transmission_switch_delay);
	m_transmission_switch_power_factor = ini->read_if_exists<float>("car_definition", "transmission_switch_power_factor", m_transmission_switch_power_factor);
	clamp(m_transmission_switch_power_factor, 0.f, 1.f);
	m_transmission_switch_volume = ini->read_if_exists<float>("car_definition", "transmission_switch_volume", m_transmission_switch_volume);
	if (!std::isfinite(m_transmission_switch_volume))
		m_transmission_switch_volume = 1.f;
	else
		clamp(m_transmission_switch_volume, 0.f, 4.f);
	b_transmission_switch_drive = ini->read_if_exists<bool>("car_definition", "transmission_switch_drive", b_transmission_switch_drive);

	InitParabola();

	m_axle_friction = ini->read_if_exists<float>("car_definition", "axle_friction", 1.0f);
	m_steering_speed = ini->read_if_exists<float>("car_definition", "steering_speed", 1.0f);

	if (ini->line_exist("car_definition", "break_time"))
		m_break_time = ini->r_float("car_definition", "break_time");

	m_break_abs = ini->read_if_exists<bool>("car_definition", "break_abs", m_break_abs);
	m_break_abs_power = ini->read_if_exists<float>("car_definition", "break_abs_power", m_break_abs_power);
	clamp(m_break_abs_power, 0.f, 1.f);
	m_break_abs_individual = ini->read_if_exists<bool>("car_definition", "break_abs_individual", m_break_abs_individual);
	m_break_abs_threshold = ini->read_if_exists<float>("car_definition", "break_abs_threshold", m_break_abs_threshold);
	m_steer_nonlinear = ini->read_if_exists<bool>("car_definition", "steer_nonlinear", m_steer_nonlinear);
	m_steer_invert = ini->read_if_exists<bool>("car_definition", "steer_invert", m_steer_invert);
	b_diff_lock = ini->read_if_exists<bool>("car_definition", "diff_lock", b_diff_lock);
	m_diff_lock_power = ini->read_if_exists<float>("car_definition", "diff_lock_power", m_diff_lock_power);
	m_diff_lock_power_min = ini->read_if_exists<float>("car_definition", "diff_lock_power_min", m_diff_lock_power_min);
	clamp(m_diff_lock_power_min, 0.f, 1.f);
	m_diff_lock_speed = ini->read_if_exists<float>("car_definition", "diff_lock_speed", m_diff_lock_speed);
	clamp(m_diff_lock_speed, 0.f, 1000.f);

	if (ini->section_exist("transmission_gear_ratio"))
	{
		float main_gear_ratio = ini->r_float("car_definition", "main_gear_ratio");

		m_gear_ratious.push_back(ini->r_fvector4("transmission_gear_ratio", "R"));
		m_gear_ratious[0][0] = -m_gear_ratious[0][0] * main_gear_ratio;
		string32 rat_num;
		for (int i = 1; true; ++i)
		{
			xr_sprintf(rat_num, "N%d", i);
			if (!ini->line_exist("transmission_gear_ratio", rat_num)) break;
			Fvector4 gear_rat = ini->r_fvector4("transmission_gear_ratio", rat_num);
			gear_rat[0] *= main_gear_ratio;
			gear_rat[1] *= (1.f / 60.f * 2.f * M_PI);
			gear_rat[2] *= (1.f / 60.f * 2.f * M_PI);
			m_gear_ratious.push_back(gear_rat);
		}
	}
	m_car_sound->Init();
}

void CCar::OnChangeVisual()
{
	// The model pool owns cleanup of the previous visual, which has already been released.
	DashboardNeedleState = NeedleLight::Unbound;
	inherited::OnChangeVisual();
	if (VisualLightsReady)
	{
		BindDashboardNeedleShader();
	}
}

void CCar::BindDashboardNeedleShader()
{
	if (g_dedicated_server)
	{
		return;
	}
	IKinematics* Model = PKinematics(Visual());
	if (!Model)
	{
		return;
	}
	if (DashboardNeedleState.exchange(NeedleLight::Unbound) != NeedleLight::Unbound)
	{
		Model->ClearSurfaceShaderSwitch();
	}

	constexpr const char* Key = "dashboard_needle_shader";
	const CInifile* Ini = Model->LL_UserData();
	const char* Value = Ini ? Ini->r_string_nullable("lights", Key) : nullptr;
	// Reject a third field even if it is empty.
	if (!Value || !*Value || _SetPos(Value, 2, ','))
	{
		return;
	}
	xr_string Source, Target;
	_GetItem(Value, 0, Source);
	if (Source.empty())
	{
		return;
	}
	_GetItem(Value, 1, Target);
	if (Target.empty())
	{
		Target = "models\\selflightl";
	}

	using Result = IKinematics::ShaderSwitchResult;
	switch (Model->BindSurfaceShaderSwitch(Source.c_str(), Target.c_str()))
	{
		case Result::Bound:
			PublishDashboardNeedleLight();
			break;
#ifndef MASTER_GOLD
		case Result::NoSurface:
			Msg("~ CCar [%s] %s: no OGF surface uses '%s'", cNameVisual().c_str(), Key, Source.c_str());
			break;
		case Result::MissingSource:
			Msg("~ CCar [%s] %s: daytime shader '%s' unavailable", cNameVisual().c_str(), Key, Source.c_str());
			break;
		case Result::MissingTarget:
			Msg("~ CCar [%s] %s: headlights-on shader '%s' unavailable", cNameVisual().c_str(), Key, Target.c_str());
			break;
#endif
		default:
			break;
	}
}

void CCar::PublishDashboardNeedleLight()
{
	DashboardNeedleState.store(m_lights.IsOn() ? NeedleLight::Lit : NeedleLight::Day, std::memory_order_release);
}

void CCar::SyncDashboardNeedleLight(const CCarLights& Group)
{
	if (&Group == &m_lights && DashboardNeedleState.load(std::memory_order_relaxed) != NeedleLight::Unbound)
	{
		PublishDashboardNeedleLight();
	}
}

void CCar::LoadVisualDefinitions(CInifile* ini)
{
	m_torch_usage = ini->read_if_exists<bool>("lights", "torchlight", m_torch_usage);

	m_lights.Init(this);
	m_lights.ParseDefinitions("headlights", CCarLights::flHeadLights);
	VisualLightsReady = true;
	BindDashboardNeedleShader();
	m_stoplights.Init(this);
	m_stoplights.ParseDefinitions("stoplights", CCarLights::flStopLights);
	m_indoorlights.Init(this);
	m_indoorlights.ParseDefinitions("indoorlights", CCarLights::flIndoorLights);
	m_reverselights.Init(this);
	m_reverselights.ParseDefinitions("reverselights", CCarLights::flReverseLights);
	m_enginelights.Init(this);
	m_enginelights.ParseDefinitions("enginelights", CCarLights::flEngineLights);
	if (ini->section_exist("animations") && ini->line_exist("animations", "driver_animation_type"))
	{
		const u16 DriverAnimType = ini->r_u16("animations", "driver_animation_type");
		if (DriverAnimType < SActorVehicleAnims::TYPES_NUMBER)
		{
			m_driver_anim_type = DriverAnimType;
		}
		else
		{
			m_driver_anim_type = 0;
			Msg("! CCar [%s]: driver_animation_type = %u does not exist, using default 0",
				cNameSect().c_str(), u32(DriverAnimType));
		}
	}

	if (ini->section_exist("animations") && ini->line_exist("animations", "passenger_animation_type"))
	{
		// The value is either "type" or "type, variant": type N resolves to
		// norm_torso_<N>_idle_<variant>. The single-number form is the old
		// config and means variant 0. Reading it with r_u16 would silently
		// drop everything after the comma, so the pair is parsed by hand.
		const char* Value = ini->r_string("animations", "passenger_animation_type");
		const char* Cursor = Value;

		auto SkipBlanks = [&Cursor]()
		{
			while (*Cursor == ' ' || *Cursor == '\t' || *Cursor == '\r')
				++Cursor;
		};
		auto ParseNumber = [&Cursor](u32& Out) -> bool
		{
			const char* Start = Cursor;
			u32 Result = 0;
			while (*Cursor >= '0' && *Cursor <= '9')
			{
				// Cap the accumulator so a malformed long value cannot wrap.
				if (Result <= 100000u)
					Result = Result * 10 + u32(*Cursor - '0');
				++Cursor;
			}
			Out = Result;
			return Cursor != Start;
		};

		u32 PassengerAnimType = 0;
		u32 PassengerAnimVariant = 0;

		SkipBlanks();
		bool Parsed = ParseNumber(PassengerAnimType);
		if (Parsed)
		{
			SkipBlanks();
			if (*Cursor == ',')
			{
				++Cursor;
				SkipBlanks();
				Parsed = ParseNumber(PassengerAnimVariant);
				SkipBlanks();
			}
		}

		m_passenger_anim_missing_reported = false;
		if (!Parsed || *Cursor != 0)
		{
			m_passenger_anim_type = 0;
			m_passenger_anim_variant = 0;
			Msg("! CCar [%s]: passenger_animation_type = \"%s\" is not \"type\" or \"type, variant\", using default 0, 0",
				cNameSect().c_str(), Value);
		}
		else if (PassengerAnimType < SActorVehicleAnims::PASSENGER_TYPES_NUMBER
			&& PassengerAnimVariant < SActorVehicleAnims::PASSENGER_VARIANTS_NUMBER)
		{
			m_passenger_anim_type = u16(PassengerAnimType);
			m_passenger_anim_variant = u16(PassengerAnimVariant);
		}
		else
		{
			m_passenger_anim_type = 0;
			m_passenger_anim_variant = 0;
			Msg("! CCar [%s]: passenger_animation_type = %u, %u does not exist, using default 0, 0",
				cNameSect().c_str(), PassengerAnimType, PassengerAnimVariant);
		}
	}

	if (ini->section_exist("animations") && ini->line_exist("animations", "driver_animation_set"))
	{
		// new: partial torso/legs cycles (IXRAY set).
		// old: type-specific full-body cycles (LA set).
		m_driver_anim_old = ini->r_token("animations", "driver_animation_set", DriverAnimationSetToken) != 0;
	}

	if (ini->section_exist("doors"))
	{
		m_doors_torque_factor = ini->read_if_exists<float>("doors", "open_torque_factor", m_doors_torque_factor);
		m_doors_hold_factor = ini->read_if_exists<float>("doors", "hold_torque_factor", m_doors_hold_factor);
		m_doors_hold_at_speed = ini->read_if_exists<bool>("doors", "hold_at_speed", m_doors_hold_at_speed);
		m_doors_vel_factor = ini->read_if_exists<float>("doors", "open_vel_factor", m_doors_vel_factor);
	}

	m_damage_particles.Init(this);

	// The stock IXRAY material pairs have no collide marks for
	// objects\car_wheel, so the Cars-Ext tire trails use their own
	// surface-specific wallmark arrays instead of relying on gamemtl.xr.
	if (pSettings->read_if_exists<bool>(cNameSect_str(), "tire_trails", true)
		&& m_tire_wallmarks_ground->empty())
	{
		m_tire_wallmarks_ground->AppendMark(pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_trail_wallmark_name", "wm\\wm_tire_trail_1"));
		m_tire_wallmarks_dirt->AppendMark(pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_trail_wallmark_name_dirt", "wm\\wm_tire_trail_dirt_1"));
		m_tire_wallmarks_grass->AppendMark(pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_trail_wallmark_name_grass", "wm\\wm_tire_trail_grass_1"));
	}

	// Tire slip particles are configured per surface. A missing surface key
	// falls back to tire_particle_name; if that is empty too, SWheel::Play()
	// keeps the material pair particles and the generic dust fallback.
	const char* TireParticle = pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_particle_name", "");
	m_tire_particle_ground = TireParticle;
	m_tire_particle_dirt = pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_particle_name_dirt", TireParticle);
	m_tire_particle_grass = pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_particle_name_grass", TireParticle);
	m_tire_particle_water = pSettings->read_if_exists<str_c>(cNameSect_str(), "tire_particle_name_water", TireParticle);

	// Wheel sounds are configured in vehicles.ltx and are opt-in: the engine
	// default for tire_sounds is false. Stock gamemtl.xr uses human footsteps
	// for objects\car_wheel, so configs that enable the sounds get the
	// dedicated LA wheel loops and skid sounds instead.
	if (pSettings->read_if_exists<bool>(cNameSect_str(), "tire_sounds", false))
	{
		auto LoadTireSound = [this](ref_sound& Sound, const char* Key, const char* DefaultName = nullptr)
		{
			if (Sound._p)
			{
				return;
			}
			const char* Name = pSettings->read_if_exists<str_c>(cNameSect_str(), Key, DefaultName);
			if (Name && *Name && (DefaultName || TireSoundFileExists(Name)))
			{
				Sound.create(Name, st_Effect, sg_SourceType);
			}
		};

		LoadTireSound(m_tire_sound_road, "tire_sound_road", "car\\wheel_road");
		LoadTireSound(TireSoundRoadWet, "tire_sound_road_wet");
		LoadTireSound(m_tire_sound_dirt, "tire_sound_dirt", "car\\wheel_dirt");
		LoadTireSound(m_tire_sound_grass, "tire_sound_grass", "car\\wheel_grass");
		LoadTireSound(m_tire_sound_water, "tire_sound_water", "car\\wheel_water");
		LoadTireSound(m_tire_skid_sound_road, "tire_skid_sound_road", "car\\handbrake");
		LoadTireSound(TireSkidSoundRoadWet, "tire_skid_sound_road_wet");
		LoadTireSound(m_tire_skid_sound_dirt, "tire_skid_sound_dirt", "car\\dirt_skid");
		LoadTireSound(m_tire_skid_sound_grass, "tire_skid_sound_grass", "car\\dirt_skid");
		LoadTireSound(m_tire_skid_sound_water, "tire_skid_sound_water", "car\\dirt_skid");

		// Broken-wheel audio uses the dedicated LA defaults; a mod can disable
		// either sound by setting the key to an empty value.
		LoadTireSound(m_tire_sound_damaged, "tire_sound_damaged", "car\\wheel_damaged");
		LoadTireSound(m_tire_sound_pop, "tire_sound_pop", "car\\wheel_pop");
	}
}
CCar::ETireSurface CCar::GetTireSurface(u16 m1_id, u16 m2_id)
{
	const SGameMtl* material1 = GMLib.GetMaterialByID(m1_id);
	const SGameMtl* material2 = GMLib.GetMaterialByID(m2_id);
	const SGameMtl* ground = material1;

	const bool material1_is_wheel = material1 && strstr(*material1->m_Name, "car_wheel");
	const bool material2_is_wheel = material2 && strstr(*material2->m_Name, "car_wheel");
	if (material1_is_wheel && !material2_is_wheel)
		ground = material2;
	else if (!material1_is_wheel && material2_is_wheel)
		ground = material1;

	if (ground)
	{
		LPCSTR name = *ground->m_Name;
		if (strstr(name, "water"))
			return TireSurfaceWater;
		if (strstr(name, "grass") || strstr(name, "bush"))
			return TireSurfaceGrass;
		if (strstr(name, "earth") || strstr(name, "dirt") || strstr(name, "sand") || strstr(name, "gravel"))
			return TireSurfaceDirt;
	}

	return TireSurfaceRoad;
}

IWallMarkArray* CCar::GetTireWallmarks(u16 m1_id, u16 m2_id)
{
	if (m_tire_wallmarks_ground->empty())
		return nullptr;

	switch (GetTireSurface(m1_id, m2_id))
	{
		case TireSurfaceGrass:	return &*m_tire_wallmarks_grass;
		case TireSurfaceDirt:	return &*m_tire_wallmarks_dirt;
		case TireSurfaceWater:	return nullptr;
		default:				return &*m_tire_wallmarks_ground;
	}
}

const char* CCar::GetTireParticle(u16 m1_id, u16 m2_id)
{
	switch (GetTireSurface(m1_id, m2_id))
	{
		case TireSurfaceGrass:	return m_tire_particle_grass.c_str();
		case TireSurfaceDirt:	return m_tire_particle_dirt.c_str();
		case TireSurfaceWater:	return m_tire_particle_water.c_str();
		default:				return m_tire_particle_ground.c_str();
	}
}

void CCar::LoadBoneMap()
{
	IKinematics* pKinematics = smart_cast<IKinematics*>(Visual());
	CInifile* ini = pKinematics->LL_UserData();
	if (ini)
	{
		if (ini->line_exist("car_definition", "driving_wheels"))
			fill_wheel_vector(ini->r_string("car_definition", "driving_wheels"), m_driving_wheels);
		if (ini->line_exist("car_definition", "steering_wheels"))
			fill_wheel_vector(ini->r_string("car_definition", "steering_wheels"), m_steering_wheels);
		if (ini->line_exist("car_definition", "breaking_wheels"))
			fill_wheel_vector(ini->r_string("car_definition", "breaking_wheels"), m_breaking_wheels);
		if (ini->line_exist("car_definition", "exhausts"))
			fill_exhaust_vector(ini->r_string("car_definition", "exhausts"), m_exhausts);
		if (ini->line_exist("car_definition", "doors"))
			fill_doors_map(ini->r_string("car_definition", "doors"), m_doors);

		if (ini->line_exist("car_definition", "trunk_bone"))
		{
			const char* TrunkBoneName = ini->r_string("car_definition", "trunk_bone");
			u16 bone_id = pKinematics->LL_BoneID(TrunkBoneName);
			// A config may reference a bone that is absent from the visual.
			// Never insert BI_NONE into m_doors: GNearestDoor would try to
			// read its visual box and crash on exit.
			if (bone_id != BI_NONE)
			{
				m_bone_trunk = bone_id;
				SDoor					door(this);
				door.bone_id = bone_id;
				m_doors.insert(std::make_pair(bone_id, door));
				if (bone_map.find(bone_id) == bone_map.end())
					bone_map.insert(std::make_pair(bone_id, physicsBone()));
			}
			else
			{
				m_bone_trunk = BI_NONE;
				Msg("! CCar [%s]: trunk bone '%s' was not found in the visual", cNameSect_str(), TrunkBoneName);
			}
		}

		if (ini->line_exist("car_definition", "doors_use_recursive"))
		{
			string128					S1;
			LPCSTR						S_ = ini->r_string("car_definition", "doors_use_recursive");
			int count = _GetItemCount(S_);
			for (int i = 0; i < count; ++i)
			{
				_GetItem(S_, i, S1);
				if(SDoor* door = Get_Door(pKinematics->LL_BoneID(S1), true))
				{
					m_doors_recurs.insert(std::make_pair(i, door));
					door->recursive_door = true;
				}
			}
		}
	}
	for (auto& Bone : *pKinematics->LL_Bones())
	{
		CBoneData &bd = pKinematics->LL_GetData( Bone.second );

		if (bd.shape.type != SBoneShape::stNone && !bd.shape.flags.test(SBoneShape::sfNoPhysics) && bone_map.find(Bone.second) == bone_map.end())
			bone_map.insert(std::make_pair(Bone.second, physicsBone()));
	}
}

void CCar::CreateSkeleton(CSE_Abstract	*po)
{

	if (!Visual()) return;
	IRenderVisual *pVis = Visual();
	IKinematics* pK = smart_cast<IKinematics*>(pVis);
	IKinematicsAnimated* pKA = smart_cast<IKinematicsAnimated*>(pVis);
	if(pKA)
	{
		pKA->PlayCycle		("idle");
		pK->CalculateBones	(TRUE);
	}

	m_pPhysicsShell		= P_build_Shell(this, false, &bone_map);
	m_pPhysicsShell->SetPrefereExactIntegration();
	ApplySpawnIniToPhysicShell(&po->spawn_ini(),m_pPhysicsShell,false);
	ApplySpawnIniToPhysicShell(pK->LL_UserData(),m_pPhysicsShell,false);
}

void CCar::Init()
{

	CPHCollisionDamageReceiver::Init();

	//get reference wheel radius
	IKinematics* pKinematics=smart_cast<IKinematics*>(Visual());
	CInifile* ini = pKinematics->LL_UserData();

	// Cars-Ext uses a much lower default than vanilla's 5.0. Keep the same
	// default for models that do not override collision_hit_threshold.
	SetCollisionHitThreshold(ini->read_if_exists<float>("car_definition", "collision_hit_threshold", 1.f));
	// A single impact can touch several collision geoms at once. Only the first
	// damaging hit is applied within this window.
	SetCollisionHitCooldown(ini->read_if_exists<float>("car_definition", "collision_hit_cooldown", 0.1f));

	pKinematics->LL_GetBindTransform(bones_bind_forms);
	xr_vector<Fvector> m_bind_poses;
	for (auto b_m = bones_bind_forms.begin(); b_m != bones_bind_forms.end(); ++b_m)
		m_bind_poses.push_back(b_m->c);
	bind_center.set(0.f, 0.f, 0.f);
	for (const Fvector& BindPos : m_bind_poses) bind_center.add(BindPos);
	if (!m_bind_poses.empty()) bind_center.div(float(m_bind_poses.size()));

	if(ini->section_exist("air_resistance"))
	{
		PPhysicsShell()->SetAirResistance(default_k_l*ini->r_float("air_resistance","linear_factor"),default_k_w*ini->r_float("air_resistance","angular_factor"));
		m_downforce = ini->read_if_exists<float>("air_resistance", "downforce", m_downforce);
	}
	PPhysicsShell()->set_DynamicScales(1.f, 1.f);
	SAllDDOParams disable_params;
	disable_params.Load(ini);
	m_pPhysicsShell->set_DisableParams(disable_params);

	if(ini->line_exist("car_definition","steer"))
	{
		string128					S1;
		LPCSTR						S_ = ini->r_string	("car_definition","steer");
		int count =					_GetItemCount(S_);
		for (int i=0 ;i<count; ++i) 
		{
			_GetItem					(S_,i,S1);
			m_steers.push_back(pKinematics->LL_BoneID(S1));
			u16 bone_id	=				m_steers.back();

			string128 steer_factor;
			xr_sprintf(steer_factor, "%s_factor", S1);
			if (ini->line_exist("car_definition", steer_factor))
			{
				m_steer_factor = ini->r_float("car_definition", steer_factor);
				pKinematics->LL_GetBoneInstance(bone_id).set_callback(bctCustom, cb_Steer_factor, this);
			}
			else
				pKinematics->LL_GetBoneInstance(bone_id).set_callback(bctCustom,cb_Steer,this);
		}
	}
	if (ini->line_exist("lights", "indoorlightdoors"))
	{
		string128					S1;
		LPCSTR						S_ = ini->r_string("lights", "indoorlightdoors");
		int count = _GetItemCount(S_);
		for (int i = 0; i < count; ++i)
		{
			_GetItem(S_, i, S1);
			m_indoor_l_available_doors.push_back(pKinematics->LL_BoneID(S1));
		}
	}
	m_steer_angle=0.f;
	m_ref_radius = ini->read_if_exists<float>("car_definition", "reference_radius", 1.f);
	b_exploded						=false;
	b_engine_on						=false;
	b_clutch						=false;
	b_starting						=false;

	auto root_elem = bone_map.find(pKinematics->LL_GetBoneRoot());
	if(root_elem != bone_map.end() && root_elem->second.element)
		m_root_transform.set(root_elem->second.element->mXFORM);
	else
		Msg("!!! %s bone_map[%s]", cNameVisual().c_str(), pKinematics->LL_BoneName_dbg(pKinematics->LL_GetBoneRoot()));

	m_current_transmission_num=0;
	CDamagableItem::Init(GetfHealth(),3);
	m_zero_health_explosion_timer = ini->read_if_exists<bool>("car_definition", "zero_health_explosion_timer", false);
	// Legacy configs never had an explicit default; keep the original 120 s
	// fuse length when time_to_explosion is missing. New-mode configs use an
	// immediate explosion in that case.
	m_explosion_delay = ini->read_if_exists<float>("car_definition", "time_to_explosion",
		m_zero_health_explosion_timer ? 0.f : 120.f);
	CDelayedActionFuse::Initialize(m_explosion_delay,
		m_zero_health_explosion_timer ? 0.f : CDamagableItem::DamageLevelToHealth(2));
	{
		for (auto& i : m_wheels_map)
		{
			i.second.Init();
			// Indestructible by default; [damage_items] opts a wheel into damage.
			i.second.CDamagableHealthItem::Init(0.f,2);
		}
	}

	{
		for (auto& i : m_driving_wheels)
		{
			i.Init();
		}
	}

	{
		for (auto& i : m_breaking_wheels)
		{
			i.Init();
		}
	}

	{
		for (auto& i : m_steering_wheels)
		{
			i.Init();
		}
	}

	{
		for (auto& i : m_exhausts)
		{
			i.Init();
		}
	}

	for (auto& i : m_wheels_map)
	{
		if (!i.second.WheelFlags.test(SWheel::eWheelType::wheel_drive))
			b_awd = false;
	}

	{
		for (auto& i : m_doors)
		{
			i.second.Init();
			// Indestructible by default; [damage_items] opts a door into damage.
			i.second.CDamagableHealthItem::Init(0.f,1);
		}
			
	}

	if(ini->section_exist("damage_items"))
	{
		CInifile::Sect& data		= ini->r_section("damage_items");
		for (CInifile::SectCIt		I=data.Data.begin(); I!=data.Data.end(); I++){
			const CInifile::Item& item	= *I;
			u16 index				= pKinematics->LL_BoneID(*item.first); 
			R_ASSERT3(index != BI_NONE, "Wrong bone name", *item.first);
			xr_map   <u16,SWheel>::iterator i=m_wheels_map.find(index);
			
			if(i!=m_wheels_map.end())
					i->second.CDamagableHealthItem::Init(float(atof(*item.second)),2);
			else 
			{
				xr_map   <u16,SDoor>::iterator i=m_doors.find(index);
				R_ASSERT3(i!=m_doors.end(),"only wheel and doors bones allowed for damage defs",*item.first);
				i->second.CDamagableHealthItem::Init(float(atof(*item.second)),1);
			}

		}
	}

	if(ini->section_exist("immunities"))
		LoadImmunities("immunities",ini);

	if (ini->line_exist("car_definition", "damage"))
		if (TDamageManager* DmgManager = GetComponent<TDamageManager>()) DmgManager->reload("car_definition","damage",ini);
	
	HandBreak();
	Transmission(1);
}

void CCar::Revert()
{
	m_pPhysicsShell->applyForce(0,1.5f*EffectiveGravity()*m_pPhysicsShell->getMass(),0);
}

void CCar::NeutralDrive()
{
	e_state_drive = neutral;
	if (fwp || bkp)
		m_current_engine_power = EnginePower();

	for (auto& i : m_wheels_map)
	{
		i.second.Neutral();
	}

	//if (m_car_sound->snd_valve._p && (m_engine_valve == 1) && ((Device.fTimeGlobal - m_engine_state_start_time) > 0.0f) && (Device.fTimeGlobal - (m_transmission_switch_time + m_transmission_switch_delay) > 0.0f))
}
void CCar::ReleaseHandBreak()
{
	for (auto& i : m_wheels_map)
	{
		i.second.Neutral();
	}
	if (e_state_drive == drive)
		Drive();
}
void CCar::Drive()
{
	//if (m_car_sound->snd_gas._p && (m_engine_valve == 0) && ((Device.fTimeGlobal - m_transmission_switch_time) > 0.0f) && m_engine_state_time > 0.0f)
	if(!b_clutch||!b_engine_on) return;
	for (auto& i : m_driving_wheels)
	{
		i.Drive();
	}
	//if (Device.fTimeGlobal < m_transmission_switch_time + m_transmission_switch_delay)
	e_state_drive = drive;
}

void CCar::SyncServerRuntimeState()
{
	if (!IsGameTypeSingle() || Level().Server == nullptr)
		return;

	if (CSE_Abstract* DC = Level().Server->ID_to_entity(ID()))
	{
		if (CSE_ALifeCar* Secar = smart_cast<CSE_ALifeCar*>(DC))
		{
			Secar->Engine = b_engine_on ? 1 : 0;
			Secar->Light = m_lights.IsOn() ? 1 : 0;
			Secar->Exploded = b_exploded ? 1 : 0;
			const bool ExplosionPending = m_zero_health_explosion_timer && CDelayedActionFuse::isActive();
			Secar->ExplosionPending = ExplosionPending ? 1 : 0;
			Secar->ExplosionTime = ExplosionPending ? CDelayedActionFuse::Time() : 0.f;
		}
	}
}

void CCar::StartEngine()
{
	if (GetfHealth() <= 0.f)
	{
		// A destroyed car cannot be started; the engine stays off even if
		// the script or the engine key asks for it.
		b_engine_on = false;
		b_starting = false;
		return;
	}

	if (b_engine_on)
		return;

	if (b_starting)
	{
		// A retry is allowed only after the current starter sequence has
		// finished. Otherwise a stale b_starting left by a failed start would
		// block every further attempt.
		if (Device.dwTimeGlobal - m_dwStartTime <= m_car_sound->engine_start_delay + StarterWatchdogMargin)
			return;

		b_starting = false;
	}

	const bool HasFuel = m_fuel >= EPS;
	bool StartSuccessful = HasFuel;
	if (StartSuccessful && OwnerActor())
	{
		const float StartChance = EngineStartSuccessChance();
		StartSuccessful = StartChance > 0.f && Random.randF(0.f, 1.f) < StartChance;
	}

	PlayExhausts();
	m_car_sound->Start();

	b_engine_on = StartSuccessful;
	m_current_rpm = 0.f;
	m_current_engine_power = 0.f;
	m_current_rpm_brp_n = 1.f;
	Starter();
	SyncServerRuntimeState();
	SwitchEngineDoors();
}

void CCar::RestoreEngineAndLights(bool EngineOn, bool LightsOn)
{
	// A restored runtime state supersedes any live start attempt.
	const bool EngineWasOn = b_engine_on;
	b_starting = false;

	if (EngineOn && GetfHealth() > 0.f)
	{
		// Resume a running engine without replaying the starter sequence.
		if (!b_engine_on)
		{
			m_current_rpm = m_min_rpm;
			m_current_engine_power = 0.f;
			m_current_rpm_brp_n = 1.f;
		}

		// The sound scales belong to the live engine state. A car restored
		// from a save must start from the idle scale instead of inheriting a
		// value from an earlier spawn of the same object or from a state that
		// arrived before the client chunk.
		m_engine_drive = 0.f;
		m_engine_state_scale = 0.f;
		m_engine_state_scale_last = 0.f;
		m_idle_state_scale = 0.f;
		m_idle_state_scale_last = 0.f;
		m_engine_rpm_scale = 0.f;
		m_engine_idle_volume_scale = 1.f;

		b_engine_on = true;
		b_starting = false;
		if (!EngineWasOn)
			m_dwStartTime = Device.dwTimeGlobal;

		// Always (re)enter the drive sound state. SCarSound::Init() resets
		// eCarSound to sndOff when the car is spawned, so the reset can happen
		// after this restore depending on the spawn/serialization order.
		if (m_car_sound != nullptr)
			m_car_sound->Drive();

		// The sound and particle subsystems can still be suspended while the
		// level is loading. Start the exhausts on the first game frames after
		// net_Spawn instead of dropping the Play() calls here.
		m_restore_engine_effects_attempts = 30;
	}
	else if (b_engine_on)
	{
		StopEngine();
	}

	if (LightsOn != m_lights.IsOn())
		m_lights.SwitchHeadLights();

	SyncServerRuntimeState();

	// The client state chunk can arrive after net_Spawn; make the engine-door
	// pose match the final engine state even in that case.
	for (SEngineDoor& Door : engine_door)
		Door.ApplyEngineDoorState(b_engine_on);
}

float CCar::EngineStartSuccessChance() const
{
	float StartChance = m_start_probability;
	clamp(StartChance, 0.f, 1.f);

	if (m_levels_num == 0 || m_max_health <= EPS)
		return StartChance;

	const auto LevelChance = [this](u16 Level)
	{
		return DamageLevelToHealth(Level) / m_max_health;
	};

	// The big smoke starts at the lower health threshold, so it must take
	// priority when both damage particle stages are active. The configured
	// start probability is multiplied by the damage-based chance.
	if (m_damage_particles.IsPlaying2())
	{
		float Chance = LevelChance(2);
		clamp(Chance, 0.f, 1.f);
		return StartChance * Chance;
	}
	if (m_damage_particles.IsPlaying1())
	{
		float Chance = LevelChance(1);
		clamp(Chance, 0.f, 1.f);
		return StartChance * Chance;
	}

	return StartChance;
}
void CCar::StopEngine()
{
	b_starting = false;
	if(!b_engine_on) return;
	AscCall(ascSndStall);
	AscCall(ascExhoustStop);
	NeutralDrive();//set zero speed
	b_engine_on=false;
	UpdatePower();//set engine friction;
	m_current_rpm=0.f;
	SyncServerRuntimeState();
	SwitchEngineDoors();
}

bool CCar::IsEngineStartupProtected() const
{
	return b_engine_on && Device.dwTimeGlobal - m_dwStartTime < EngineStartStallGraceMs;
}

void CCar::Stall()
{
	b_starting = false;
	AscCall(ascSndStall);
	AscCall(ascExhoustStop);
	NeutralDrive();//set zero speed
	b_engine_on=false;
	UpdatePower();//set engine friction;
	m_current_rpm=0.f;
	SyncServerRuntimeState();
	SwitchEngineDoors();
}

void CCar::SwitchEngine()
{
	if(b_engine_on) StopEngine();
	else			StartEngine();
}

void CCar::Clutch()
{
	b_clutch=true;
}

void CCar::Unclutch()
{
	b_clutch=false;
}

void CCar::Starter()
{
	b_starting=true;
	m_dwStartTime=Device.dwTimeGlobal;
}
void CCar::UpdatePower()
{
	const auto UpdateDiffLockOverpower = [this]()
	{
		m_diff_lock_overpower = 0.f;
		if (!b_diff_lock)
			return;
		for (const auto& WheelDrive : m_driving_wheels)
		{
			m_diff_lock_overpower += WheelDrive.pwheel->wheel_diff_power;
		}
	};

	if (Device.dwTimeGlobal - m_hit_engine_time < 1000)
	{
		for (auto& i : m_driving_wheels)
		{
			i.UpdatePower();
		}
		UpdateDiffLockOverpower();
		return;
	}

	// The starter ends at engine_sound_start_dellay. A direction held through
	// the start engages as soon as the engine is live, so the drive target is
	// written only from this point on.
	if (b_starting && Device.dwTimeGlobal - m_dwStartTime > m_car_sound->engine_start_delay)
	{
		b_starting = false;
		if (b_engine_on)
		{
			m_fuel -= 1000.f * m_fuel_consumption;
			if (b_clutch && fwp != bkp)
			{
				Drive();
			}
		}
	}

	if (b_engine_on && Device.dwTimeGlobal - m_dwStartTime > m_car_sound->engine_start_delay)
	{
		const auto UpdateAutomaticTransmission = [this](bool AllowUpshift, bool AllowDownshift)
		{
			// An empty car also reports DriverSeat after detach.
			if (OwnerActor() == nullptr || !IsDriverSeat() || !rs_car_auto_transmission || b_auto_transmission_stop ||
				!mb_traction || m_gear_ratious.empty() || IsTransmissionSwitching())
			{
				return;
			}

			// A car rolling backwards in a forward gear must not upshift as if
			// it were moving forward. Downshifts remain allowed.
			const float SignedSpeed = GetVelocity().dotproduct(XFORM().k);
			if (AllowUpshift && SignedSpeed < -0.1f)
				return;

			if (AllowDownshift && m_current_rpm < m_gear_ratious[CurrentTransmission()][1])
				TransmissionDown();
			if (AllowUpshift && m_current_rpm > m_gear_ratious[CurrentTransmission()][2] &&
				GetSpeedKmH() > m_gear_ratious[CurrentTransmission()][3])
				TransmissionUp();
		};

		if (brp)
		{
			if ((fwp || bkp) && e_state_drive != neutral)
			{
				m_current_rpm += (100.f * m_rpm_increment_factor *  m_rpm_brp_increment_factor) * fixed_step * FixedStepCompensation;
				m_current_rpm_brp_n += 0.2f * fixed_step * FixedStepCompensation;
			}
			else
			{
				m_current_rpm = ((1.f - (0.1f * m_rpm_decrement_factor * m_rpm_brp_decrement_factor) * fixed_step * FixedStepCompensation) * m_current_rpm + (0.1f * m_rpm_decrement_factor * m_rpm_brp_decrement_factor) * fixed_step * FixedStepCompensation * m_min_rpm);
				m_current_rpm_brp_n -= m_current_rpm_brp_decrease * 0.01f * (m_current_rpm_brp_n_max - 1.f) * fixed_step * FixedStepCompensation * m_current_rpm_brp_n_max;
			}
			clamp(m_current_rpm, m_min_rpm, m_max_rpm);
			clamp(m_current_rpm_brp_n, 1.f, m_current_rpm_brp_n_max);
			// Handbrake: downshift only, and only when the car is almost stopped.
			constexpr float HandbrakeDownshiftSpeedKmH = 2.f;
			if (!b_cvt_transmission && GetSpeedKmH() < HandbrakeDownshiftSpeedKmH)
				UpdateAutomaticTransmission(false, true);
		}
		else
		{
			if (!b_awd && bkp && fwp && GetSpeedKmH() < 5.f)
				m_current_rpm_brp_n += 0.2f * fixed_step * FixedStepCompensation;
			else
				m_current_rpm_brp_n -= m_current_rpm_brp_decrease * 0.01f * (m_current_rpm_brp_n_max - 1.f) * fixed_step * FixedStepCompensation * m_current_rpm_brp_n_max;
			clamp(m_current_rpm_brp_n, 1.f, m_current_rpm_brp_n_max);
			m_current_rpm = EngineDriveSpeed();
			if (!b_cvt_transmission)
				UpdateAutomaticTransmission(true, true);
			else if (!m_gear_ratious.empty())
			{
				float rpm = m_power_rpm;
				if (e_state_drive != drive)
					rpm = m_torque_rpm;

				if (DriveWheelsMeanAngleRate() != 0.f)
					m_current_gear_ratio = (rpm * m_ref_radius) / (fabsf(DriveWheelsMeanAngleRate()) * m_ref_radius);
				const size_t HighGearIndex = m_gear_ratious.size() > 2 ? 2 : m_gear_ratious.size() - 1;
				const size_t LowGearIndex = m_gear_ratious.size() > 1 ? 1 : 0;
				clamp(m_current_gear_ratio, m_gear_ratious[HighGearIndex][0], m_gear_ratious[LowGearIndex][0]);
				if (!CurrentTransmission())
					m_current_gear_ratio = -m_current_gear_ratio;
			}
			for (auto& WheelDrive : m_driving_wheels)
			{
				WheelDrive.UpdatePower();
			}
		}
		UpdateDiffLockOverpower();
		m_current_engine_power = EnginePower();
	}
	else
	{
		if (e_state_drive == neutral)
		{
			m_current_rpm = EngineDriveSpeed();
			m_current_engine_power = EnginePower();
			for (auto& i : m_driving_wheels)
			{
				i.UpdatePower();
			}
			UpdateDiffLockOverpower();
			
		}
	}
}

void CCar::SteerRight()
{
	m_steer_start_time = Device.fTimeGlobal;
	b_wheels_limited=true;  //no need to limit wheels when stiring
	for (auto& i : m_steering_wheels)
	{
		i.SteerRight();
	}
	e_state_steer=right;
}

void CCar::SteerLeft()
{
	m_steer_start_time = Device.fTimeGlobal;
	b_wheels_limited=true; //no need to limit wheels when stiring
	for (auto& i : m_steering_wheels)
	{
		i.SteerLeft();
	}
	e_state_steer=left;
}

void CCar::SteerIdle()
{
	m_steer_start_time = Device.fTimeGlobal;
	b_wheels_limited=false;
	for (auto& i : m_steering_wheels)
	{
		i.SteerIdle();
	}
	e_state_steer=idle;
}

void CCar::LimitWheels()
{
	if(b_wheels_limited) return;
	b_wheels_limited=true;
	for (auto& i : m_steering_wheels)
	{
		i.Limit();
	}
}

bool CCar::HasBrokenWheel() const
{
	for (const auto& WheelEntry : m_wheels_map)
	{
		if (WheelEntry.second.IsBroken())
			return true;
	}

	return false;
}
void CCar::HandBreak()
{
	float k = 1.f;
	float time = (Device.fTimeGlobal - m_break_start);
	if (!brp)
	{
		if (m_handbreak_start + 1.f < Device.fTimeGlobal)
			b_drift_boost = true;
		m_handbreak_start = Device.fTimeGlobal;
	}
	if (time < m_break_time)
	{
		k *= (time / m_break_time);
	}
	for (auto& i : m_breaking_wheels)
	{
		i.HandBreak(k);
	}
}

bool CCar::HasBrakingWheels() const
{
	// Brake effects follow the wheels that actually receive brake torque, not
	// the key combination. An AWD car with gas and brake has no non-driven
	// wheel to lock, so nothing brakes even though both pedals are held.
	for (const SWheelBreak& BrakeWheel : m_breaking_wheels)
	{
		if (BrakeWheel.pwheel && BrakeWheel.pwheel->BrakeTorque > 0.f)
			return true;
	}

	return false;
}

void CCar::RefreshStopLights()
{
	// A latched handbrake is a deliberate, lasting brake request: show it at
	// once instead of waiting out the anti-flicker delay, which a car that is
	// already settling on its suspension may never finish.
	const bool On = b_engine_on && m_brake_effects_active &&
		(break_start_dt >= 0.1f || brp);

	if (On)
		m_stoplights.TurnOnLights();
	else
		m_stoplights.TurnOffLights();
}

void CCar::StartBreaking()
{
	if(!b_breaks)
	{
		b_breaks = true;
		m_break_start = Device.fTimeGlobal;
		if (m_break_abs && m_break_abs_individual)
		{
			for (auto& i : m_breaking_wheels)
			{
				i.pwheel->collision_params.break_start = Device.fTimeGlobal;
			}
		}
	}
}
void CCar::StopBreaking()
{
	// break_start_dt accumulates only while a wheel actually has brake torque,
	// so it stays zero for an AWD car holding gas and brake, where the burnout
	// state brakes nothing. Use it to avoid a release sound after that state.
	const bool BrakesWereApplied = break_start_dt > 0.f;
	for (auto& i : m_wheels_map)
	{
		i.second.Neutral();
	}
	if (e_state_drive == drive)
		Drive();

	if (b_breaks && BrakesWereApplied && m_break_time > 0.f && b_engine_on && Device.fTimeGlobal - m_break_start > 0.05f)
		m_car_sound->BrakeRelease();
	b_breaks = false;
}
void CCar::PressRight()
{
	if(lsp)
		SteerIdle();
	else
		SteerRight();
	rsp = true;
}
void CCar::PressLeft()
{
	if(rsp)
		SteerIdle();
	else
		SteerLeft();
	lsp=true;
}
void CCar::PressForward()
{
	if (bkp)
	{
		Unclutch();
		NeutralDrive();
	}
	else
	{
		const float ForwardSpeed = GetVelocity().dotproduct(XFORM().k);
		if (ForwardSpeed < -StartBrakeOppositeSpeed)
		{
			Unclutch();
			NeutralDrive();
			StartBreaking();
		}
		else
		{
			DriveForward();
		}
	}

	fwp = true;
}
void CCar::PressBack()
{
	if (fwp)
	{
		Unclutch();
		NeutralDrive();
	}
	else
	{
		const float ForwardSpeed = GetVelocity().dotproduct(XFORM().k);
		if (ForwardSpeed > StartBrakeOppositeSpeed)
		{
			Unclutch();
			NeutralDrive();
			StartBreaking();
		}
		else
		{
			DriveBack();
		}
	}

	bkp = true;
}
void CCar::PressBreaks()
{
	/*
	if (!brp && Device.fTimeGlobal - m_handbreak_start > 1.f)
		if (m_pPhysicsShell && m_pPhysicsShell->isActive())
		{
			if (m_pPhysicsShell->get_ElementByStoreOrder(0))
			{
				Fvector angular_velocity = GetAvelAxes(0);

				float spd = GetSpeedKmH() * 0.01f;
				clamp(spd, 0.f, 1.f);
				spd = sinf(0.5f * PI * powf(spd, 0.5f));

				if (e_state_steer == right && angular_velocity.y > 0.f)
				{
					angular_velocity.y += m_drift_start_boost * spd;
					SetAvelAxes(0, angular_velocity);
				}
				if (e_state_steer == left && angular_velocity.y < 0.f)
				{
					angular_velocity.y -= m_drift_start_boost * spd;
					SetAvelAxes(0, angular_velocity);
				}
			}
		}
		*/
	HandBreak();
	brp = true;
	// HandBreak has already written the wheel torque, so the real brake state
	// is known now. Keep the render cache in step even if no physics step runs
	// before the car sleeps.
	m_brake_effects_active = HasBrakingWheels();
	RefreshStopLights();
}

void CCar::DriveBack()
{
	Clutch();
	// Forward to reverse is a normal shift: keep the switch delay so the gear
	// lever travels through neutral instead of snapping to the reverse gate.
	Transmission(0, ETransmissionStage::SwitchDown);
	Drive();
}
void CCar::DriveForward()
{
	Clutch();
	if (0 == CurrentTransmission()) Transmission(1, ETransmissionStage::SwitchUp);
	Drive();
}
void CCar::ReleaseRight()
{
	if(lsp)
		SteerLeft();
	else
		SteerIdle();
	rsp=false;
}
void CCar::ReleaseLeft()
{
	if(rsp)
		SteerRight();
	else
		SteerIdle();
	lsp=false;
}
void CCar::ReleaseForward()
{
	if(b_breaks && !fwpbkp)
	{
		StopBreaking();
	}
	if(bkp)
	{
		Clutch();
		Transmission(0, ETransmissionStage::SwitchDown);
		Drive();
	}
	else
	{
		Unclutch();
		NeutralDrive();
	}
	b_burnout = false;
	fwp = false;
}
void CCar::ReleaseBack()
{
	if(b_breaks && !fwpbkp)
	{
		StopBreaking();
	}
	if(fwp)
	{
		Clutch();
		if (0 == CurrentTransmission()) Transmission(1, ETransmissionStage::SwitchUp);
		Drive();
	}
	else
	{
		Unclutch();
		NeutralDrive();
	}
	b_burnout = false;
	bkp=false;
}

void CCar::ReleaseBreaks()
{
	// Clear the handbrake flag first: ReleaseHandBreak restores the drive
	// target, and Drive() must not suppress it anymore.
	brp=false;
	ReleaseHandBreak();
	m_brake_effects_active = HasBrakingWheels();
	RefreshStopLights();
}

void CCar::Transmission(size_t num, ETransmissionStage SwitchRequest)
{
	if (m_gear_ratious.empty())return;
	if(num<m_gear_ratious.size())
	{
		if (CurrentTransmission() != num)
		{
			const bool WasReverse = (CurrentTransmission() == 0);
			const bool IsReverse = (num == 0);

			// Every shift, including forward/reverse direction changes, must
			// start the sound interpolation from the current RPM instead of a
			// stale value left by the last automatic up/down shift.
			m_transmission_switch_rpm = m_current_rpm;
			m_transmission_switch_sound_time = Device.fTimeGlobal;

			m_transmission_sound_played = false;
			m_transmission_switch_time = Device.fTimeGlobal;

			if (SwitchRequest == ETransmissionStage::SwitchUp && m_transmission_stage == ETransmissionStage::Drive)
			{
				m_transmission_stage = ETransmissionStage::SwitchUp;
				if (m_pop && e_state_drive == drive && m_current_rpm > m_torque_rpm && b_engine_on && !m_pop_single)
				{
					PlayExhaustsPop();
					m_car_sound->PopSound();
				}
			}
			else if (SwitchRequest == ETransmissionStage::SwitchDown && m_transmission_stage == ETransmissionStage::Drive)
			{
				m_transmission_stage = ETransmissionStage::SwitchDown;
			}

			m_current_transmission_num = num;
			m_gear_switch_reverse = (WasReverse != IsReverse);
			m_current_gear_ratio = m_gear_ratious[num][0];
			Drive();

			if (e_state_drive == drive)
			{
				float rotate = m_switch_shake_boost * m_engine_rpm_scale;
				if (m_pPhysicsShell && m_pPhysicsShell->isActive())
				{
					if (m_pPhysicsShell->get_ElementByStoreOrder(0) && mb_traction)
					{
						Fvector angular_velocity = GetAvelAxes(0);
						angular_velocity.x += rotate;
						SetAvelAxes(0, angular_velocity);
					}
				}
			}
		}
		else if (!IsTransmissionSwitching())
			m_transmission_stage = ETransmissionStage::Drive;
	}

#ifdef DEBUG
#endif
}

void CCar::TransmissionUp()
{
	if (m_gear_ratious.empty())return;
	if(0==CurrentTransmission())return;
	if (b_cvt_transmission)return;
	size_t transmission=1+CurrentTransmission();
	size_t max_transmition_num=m_gear_ratious.size()-1;
	transmission>max_transmition_num ? transmission=max_transmition_num :transmission;
	Transmission(transmission, ETransmissionStage::SwitchUp);
}

void CCar::TransmissionDown()
{
	if (m_gear_ratious.empty())return;
	if(0==CurrentTransmission())return;
	if(b_cvt_transmission)return;
	size_t transmission=CurrentTransmission()-1;
	transmission < 1 ? transmission = 1 : transmission;
	Transmission(transmission, ETransmissionStage::SwitchDown);
}

void CCar::PhTune(float step)
{
#if defined(DEBUG) || defined(DEBUG_DRAW)
	if (!rs_car_anti_gravity)
		return;
#endif

	for(u16 i=PPhysicsShell()->get_ElementsNumber();i!=0;i--)	
	{
		CPhysicsElement* e=PPhysicsShell()->get_ElementByStoreOrder(i-1);
		if(e->isActive()&&e->isEnabled())e->applyForce( 0, e->getMass()*AntiGravityAccel(), 0 );
	}
}
float CCar::EffectiveGravity()
{
	float g= physics_world()->Gravity();
	if(CPHUpdateObject::IsActive())g*=0.5f;
	return g;
}
float CCar::AntiGravityAccel()
{
	return physics_world()->Gravity()-EffectiveGravity();
}
float CCar::GravityFactorImpulse()
{
	return _sqrt(EffectiveGravity()/physics_world()->Gravity());
}

void CCar::PlayExhausts()
{

	for (auto& i : m_exhausts)
	{
		i.Play();
	}
}

void CCar::PlayExhaustsNitro()
{
	for (auto& i : m_exhausts)
	{
		i.PlayNitro();
	}
}

void CCar::PlayExhaustsPop()
{
	for (auto& i : m_exhausts)
	{
		if (Random.randF(0.f, 1.f) < 0.9f)
			i.PlayPop();
	}
}

void CCar::StopExhausts()
{
	for (auto& i : m_exhausts)
	{
		i.Stop();
	}
}

void CCar::StopExhaustsNitro()
{
	for (auto& i : m_exhausts)
	{
		i.StopNitro();
	}
}

void CCar::UpdateExhausts()
{
	if(!b_engine_on) return;
	for (auto& i : m_exhausts)
	{
		i.Refresh();
		i.Update();
	}
}

void CCar::ClearExhausts()
{
	for (auto& i : m_exhausts)
	{
		i.Clear();
	}
}

CCar::SDoor* GNearestDoor(CCar* pcar, xr_map<u16,CCar::SDoor> &doors, bool SkipBusyGroups = false)
{
	if (!pcar || !g_actor)
		return nullptr;

	Fvector center;
	Actor()->Center(center);

	const u16 TrunkBone = pcar->GetTrunkBone();

	auto FindNearest = [&](bool Jointed) -> CCar::SDoor*
	{
		xr_map<float, CCar::SDoor*> Candidates;
		for (auto I = doors.begin(); I != doors.end(); ++I)
		{
			CCar::SDoor& Door = I->second;
			if (Door.bone_id == BI_NONE) continue;
			// The trunk is handled by TryTrunk() and must not steal a normal
			// door exit or the post-entry close.
			if (Door.bone_id == TrunkBone) continue;
			if (Door.non_enterable) continue;
			if (Door.non_exitable) continue;
			if ((Door.joint != nullptr) != Jointed) continue;
			// A rigid door never opens, so its group and state are irrelevant.
			// A jointed door that still has to open cannot be used while its
			// exclusive partner holds the group: try the next nearest door.
			if (Jointed && SkipBusyGroups &&
				(Door.state == CCar::SDoor::closed || Door.state == CCar::SDoor::closing) &&
				!Door.CanStartOpening())
				continue;
			Candidates.insert(std::make_pair(Door.GetClosedWorldPosition().distance_to(center), &Door));
		}

		if (Candidates.empty())
			return nullptr;
		return std::min_element(Candidates.begin(), Candidates.end())->second;
	};

	// Prefer a normal door that can actually open; a rigid door is the
	// fallback for cars whose doors have no physics joint.
	if (CCar::SDoor* Door = FindNearest(true))
		return Door;
	return FindNearest(false);
}

bool CCar::Use(const Fvector& pos,const Fvector& dir,const Fvector& foot_pos)
{
	if (!Owner())
	{
		if (TryUsableBones())
		{
			luabind::functor<bool> Callback;
			if (ai().script_engine().functor(UsableBones[UsableBonesActive].c_str(), Callback))
			{
				if (Callback(this))
					return false;
			}
		}

		if (TryTrunk())
		{
			auto DoorIt = m_doors.find(m_bone_trunk);
			if (DoorIt != m_doors.end())
			{
				SDoor& Trunk = DoorIt->second;
				// A rigid trunk has no lid and never leaves closed. Its inventory
				// is opened directly instead of going through the open/close state
				// machine, which cannot reach opened without a joint. The trunk
				// bone, its use_distance and a recursive chain are still honoured
				// by TryTrunk(), which gates this path.
				if (Trunk.joint == nullptr)
				{
					ShowTrunk();
				}
				else
				{
					switch (Trunk.state)
					{
						case SDoor::closed:
						case SDoor::closing:
							Trunk.Open();
							break;
						case SDoor::opened:
						case SDoor::broken:
						case SDoor::opening:
							// An upside-down car opens the trunk lid into the ground,
							// so the leaf never reaches opened_angle and the state
							// stays opening. The lid is already out of the way, so
							// the inventory must be usable from that state as well;
							// otherwise the trunk can be opened but never looted.
							if (CurrentGameUI())
								CurrentGameUI()->StartCarBody(Actor(), this);
							break;
						default:
							break;
					}
				}
			}
			return false;
		}
	}

	if(!Owner())
	{
		if(m_doors.empty())
		{
			RQR.r_clear			();
			collide::ray_defs	Q(pos, dir, Radius(), CDB::OPT_ONLYNEAREST, collide::rqtObject);  // CDB::OPT_ONLYFIRST CDB::OPT_ONLYNEAREST
			if (g_pGameLevel->ObjectSpace.RayQuery(RQR,collidable.model,Q))
			{
				for (auto I = RQR.results.begin(); I != RQR.results.end(); ++I)
				{
					if(I->range <= 1.5f)
					{
						Fvector EnterPoint;
						EnterPoint.add(pos, foot_pos);
						EnterPoint.mul(0.5f);
						m_pending_seat = SelectEntrySeat(EnterPoint);
						return true;
					}
				}
			}
		}
		// Aiming at the door itself toggles it (open/close) before the entry check.
		// Entering is done by aiming through the free space of the open doorway.
		// use_distance from the model ltx limits how far the door can be used.
		if (SDoor* Door = GetNearestDoor(pos, dir))
		{
			if (Door->IsDistOfSight(pos) && (!Door->non_exitable || Door->non_enterable))
			{
				Door->Use();
				if (Door->state != SDoor::broken)
					return false;
			}
		}
		if(Enter(pos,dir,foot_pos))
		{
			Fvector EnterPoint;
			EnterPoint.add(pos, foot_pos);
			EnterPoint.mul(0.5f);
			m_pending_seat = SelectEntrySeat(EnterPoint);

			if(active_camera->tag != EctFirstCam)
			{
				if(SDoor* LastDoor = GNearestDoor(this, m_doors))
				{
					if(LastDoor->state!=CCar::SDoor::closed)
						LastDoor->Close();
				}
			}
			return true;
		}
	}
	else
	{
		// A seat in the view cone is switched before any door is used. This is
		// first-person only, so a third-person player still uses the doors.
		if (HasPassengerSeats() && HasFirstCam())
		{
			const s16 TargetSeat = FindSeatSwitchTarget(pos, dir);
			if (TargetSeat != InvalidSeat)
			{
				SwitchSeat(TargetSeat);
				return false;
			}
		}

		if (m_doors.empty())
		{
			Fvector P;
			XFORM().transform_tiny(P, m_last_enter_position);
			m_exit_position.set(P);
			return true;
		}

		if (active_camera->tag != EctFirstCam)
		{
			if (SDoor* LastDoor = GNearestDoor(this, m_doors, true))
			{
				// A rigid door is passable as soon as the player aims through
				// it: it has no motor to start and no opening delay.
				const bool NeedsOpening = LastDoor->joint != nullptr &&
					(LastDoor->state != CCar::SDoor::opened || !LastDoor->IsFullyOpen());

				// GNearestDoor skipped the doors whose exclusive group is held
				// by another open door, so a retry that is still needed here can
				// start. A broken leaf is already out of the doorway and needs
				// no motor.
				if (NeedsOpening && !LastDoor->Reopen())
					return false;

				m_exit_door_bone = LastDoor->bone_id;
				LastDoor->GetExitPosition(m_exit_position);

				if (NeedsOpening)
				{
					b_event_exit_car = true;
					m_exit_car_time = Device.dwTimeGlobal + 400;
				}
				else
					OwnerActor()->detach_Vehicle();

				return false;
			}
		}
	}
	if(SDoor* Door = GetNearestDoor(pos, dir)) 
	{
		if ((Owner() && !Door->non_enterable) || (!Owner() && Door->IsDistOfSight(pos) && (!Door->non_exitable || Door->non_enterable)))
			Door->Use();

		if (Door->state != SDoor::broken)
			return false;
	}

	if(Owner())
		return Exit(pos,dir);

	return false;

}

void CCar::InitParabola()
{

	m_a=expf((m_power_rpm - m_torque_rpm)/(2.f*m_power_rpm))*m_max_power/m_power_rpm;
	m_b=m_torque_rpm;
	m_c=_sqrt(2.f*m_power_rpm*(m_power_rpm - m_torque_rpm));
}
float CCar::Parabola(float rpm)
{
	float ex=(rpm-m_b)/m_c;
	float value=m_a*expf(-ex*ex)*rpm;
	if(value<0.f) return 0.f;
	if(e_state_drive == neutral)
		value *= m_power_neutral_factor;
	else
	{
		value *= m_current_rpm_brp_n;
		if (m_transmission_switch_delay > 0.f && m_current_rpm > 0.f && IsTransmissionSwitching())
			value *= m_transmission_switch_power_factor;
	}
	//if (m_turbo_power && m_car_sound->snd_turbo._p)

	if (m_power_reverse_factor && m_current_transmission_num == 0)
		value *= m_power_reverse_factor;

	if (b_diff_lock && !m_driving_wheels.empty() && m_diff_lock_overpower > float(m_driving_wheels.size()))
		value *= 1.f / (m_diff_lock_overpower / float(m_driving_wheels.size()));

	if (m_nitro_engage)
		value *= m_nitro_power_factor;

	if (GetfHealth() < 2.f / 3.f)
	{
		value *= 0.9f;
		if (GetfHealth() < 1.f / 3.f)
			value *= 0.85f;
	}
	return value;
}

float CCar::EnginePower()
{

	float value;value = Parabola(m_current_rpm);
	if (value > m_current_engine_power)
		return value * m_power_increment_factor * fixed_step * FixedStepCompensation + m_current_engine_power * (1.f - m_power_increment_factor * fixed_step * FixedStepCompensation);
	else
		return value * m_power_decrement_factor * fixed_step * FixedStepCompensation + m_current_engine_power * (1.f - m_power_decrement_factor * fixed_step * FixedStepCompensation);
}
float CCar::DriveWheelsMeanAngleRate()
{
	if (m_driving_wheels.empty())
		return 0.f;

	float drive_speed = 0.f;
	for (auto& WheelDrive : m_driving_wheels)
	{
		drive_speed += WheelDrive.ASpeed();
	}
	return drive_speed / m_driving_wheels.size();
}
float CCar::EngineDriveSpeed()
{
	float calc_rpm = EngineRpmFromWheels();

	if(calc_rpm<m_min_rpm)
		calc_rpm=m_min_rpm;

	// A pressed throttle asks for slightly more than idle, so the car pulls
	// away with a bit of gas instead of starting exactly at idle. This only
	// raises the target of the smoothing below; it is not a hard clamp on
	// m_current_rpm.
	if ((fwp || bkp) && calc_rpm < m_min_rpm * m_rpm_start_factor)
		calc_rpm = m_min_rpm * m_rpm_start_factor;

	if (calc_rpm > m_current_rpm)
		return	(1.f - m_rpm_increment_factor * fixed_step * FixedStepCompensation) * m_current_rpm + m_rpm_increment_factor * fixed_step * FixedStepCompensation * calc_rpm;
	else
		return	(1.f - m_rpm_decrement_factor * fixed_step * FixedStepCompensation) * m_current_rpm + m_rpm_decrement_factor * fixed_step * FixedStepCompensation * calc_rpm;

	//else					  return 0.f;
}

void CCar::UpdateFuel(float time_delta)
{
	if(!b_engine_on || rs_car_unlimitedfuel) return;
	float rpm = 1.f + (m_fuel_rpm_factor * m_engine_rpm_scale);
	float speed = 1.f + powf((GetSpeedKmH() / m_fuel_speed_optimal), m_fuel_speed_factor);
	float gas = 1.f;
	if (e_state_drive == drive)
		gas = 1.f + 1.f * m_fuel_gas_factor;
	if (m_nitro_engage)
		gas *= m_nitro_fuel_factor;
	m_fuel_consumption_current = 50.f * m_fuel_consumption * gas * speed * rpm;

	m_fuel -= time_delta * m_fuel_consumption_current;

	if(m_fuel<EPS) StopEngine();
}

float CCar::AddFuel(float ammount)
{
	float free_space=m_fuel_tank-m_fuel;
	if(ammount < free_space)
	{
		m_fuel+=ammount;
		return ammount;
	}
	else
	{
		m_fuel=m_fuel_tank;
		return free_space;
	}
}

void CCar::Refuel()
{
	m_fuel = m_fuel_tank;
}

void CCar::ResetKeys()
{
	b_auto_transmission_stop = false;
	bkp=false;
	fwp=false;
	lsp=false;
	rsp=false;
	fwpbkp=false;
}

#undef   _USE_MATH_DEFINES

void CCar::OnEvent(NET_Packet& P, u16 type)
{
	inherited::OnEvent		(P,type);
	CExplosive::OnEvent		(P,type);

	if (type == GE_GRENADE_EXPLODE)
	{
		// CExplosive::OnEvent has already collected the blast objects by now.
		// Drop the trunk after that collection, so the items are not thrown away.
		DropTrunkContents();
	}

	// Trunk UI transfers arrive as GE_TRADE_BUY, while spawn/load uses
	// GE_OWNERSHIP_TAKE. Register ammo in both paths so turrets can use it.
	auto AppendAmmoToWeapons = [this](CObject* Object)
	{
		CWeaponAmmo* Ammo = smart_cast<CWeaponAmmo*>(Object);
		if (Ammo == nullptr)
		{
			return;
		}

		for (CCarTurret* Turret : m_car_weapons)
		{
			Turret->AppendAmmoToGuns(Ammo);
		}
	};

	u16 id;
	switch (type) 
	{
		case GE_TRADE_BUY:
			{
				P.r_u16(id);
				if (CObject* O = Level().Objects.net_Find(id))
				{
					CGameObject* GO = O->cast_game_object();
					CInventoryItem* pIItem = GO ? GO->cast_inventory_item() : nullptr;
					const bool hasCapacity = pIItem && (GetInventory()->CalcTotalWeight() + GetInventory()->CalcItemWeight(pIItem) <= GetInventory()->GetMaxWeight() + EPS_S);
					if (hasCapacity && GetInventory()->CanTakeItem(pIItem))
					{
						pIItem->m_ItemCurrPlace.type = eItemPlaceRuck;
						O->H_SetParent(this);
						AppendAmmoToWeapons(O);
						inventory().Take(GO, true, true);
					}
					else if (GO)
					{
						NET_Packet Reject;
						u_EventGen(Reject, GE_OWNERSHIP_REJECT, ID());
						Reject.w_u16(u16(GO->ID()));
						u_EventSend(Reject);
					}
				}
			}break;
		case GE_TRADE_SELL:
			{
				P.r_u16(id);
				if (CObject* O = Level().Objects.net_Find(id))
				{
					bool just_before_destroy = !P.r_eof() && P.r_u8();
					O->SetTmpPreDestroy(just_before_destroy);
					if (inventory().DropItem(O->cast_game_object(), just_before_destroy, true) && !O->getDestroy())
						O->H_SetParent(nullptr, just_before_destroy);
				}
			}break;
		case GE_OWNERSHIP_TAKE : 
			{
				P.r_u16(id);
				if(CObject* O	= Level().Objects.net_Find	(id))
				{
					if(smart_cast<CCustomRocket*>(O))
						CRocketLauncher::AttachRocket(id, this);
					else
					{
						CInventoryItem* Item = smart_cast<CInventoryItem*>(O);
						CGameObject* GameObject = smart_cast<CGameObject*>(O);
						if (Item != nullptr && GameObject != nullptr && GetInventory()->CanTakeItem(Item))
						{
							bool duringSpawn = !P.r_eof() && P.r_u8();
							O->H_SetParent(this);
							AppendAmmoToWeapons(O);
							inventory().Take(GameObject, false, false, duringSpawn);
						}
						else 
						{
							if (!O->H_Parent() || (this != O->H_Parent())) return;
							NET_Packet Reject;
							u_EventGen(Reject,GE_OWNERSHIP_REJECT,ID());
							Reject.w_u16(u16(O->ID()));
							u_EventSend(Reject);
						}
					}
				}
			}break;
		case GE_OWNERSHIP_REJECT : 
		case GE_LAUNCH_ROCKET : 
			{
				P.r_u16		(id);
				if(CObject* O	= Level().Objects.net_Find	(id))
				{
					if(smart_cast<CCustomRocket*>(O))
						CRocketLauncher::DetachRocket(id, !!(type==GE_LAUNCH_ROCKET));
					else
					{
						bool just_before_destroy		= !P.r_eof() && P.r_u8();
						O->SetTmpPreDestroy				(just_before_destroy);
						if (inventory().DropItem(smart_cast<CGameObject*>(O), false, false) && !O->getDestroy())
							O->H_SetParent(nullptr, just_before_destroy);
					}
				}
			}break;
	}
}

void CCar::ResetScriptData(void	*P)
{
	CScriptEntity::ResetScriptData(P);
}
void CCar::UpdateBackForward()
{
	if(b_breaks)
	{
		b_burnout = false;
		fwpbkp = false;
		float k=1.f;
		float time=(Device.fTimeGlobal-m_break_start);
		if(time<m_break_time)
		{
			k*=(time/m_break_time);
		}
		for (auto& i : m_breaking_wheels)
		{
				i.Break(k);
		}
		if((fwp && GetVelocity().dotproduct(Fvector(XFORM().k).invert())<EPS_L))// || (fwp && brp))
		{
			StopBreaking();
			DriveForward();
		}
		if(bkp && GetVelocity().dotproduct(XFORM().k)<EPS_L)// || (bkp && brp))
		{
			StopBreaking();
			DriveBack();
		}
	}
}

void CCar::Burnout()
{
	DriveForward();
	for (auto& i : m_breaking_wheels)
	{
		if (!i.pwheel->WheelFlags.test(SWheel::eWheelType::wheel_drive))
		{
			i.HandBreak(1.f);
		}
	b_breaks = true;
	}
	bool burn = false;
	for (auto& WheelDrive : m_driving_wheels)
	{
		if (WheelDrive.pwheel->collision_params.buxe)
		{
			burn = true;
		}
	}
	b_burnout = burn;
}

void CCar::PhDataUpdate(float step)
{
	UpdatePhDataObjects();
	UpdateEngineAndBrakes(step);
	UpdateDoorState();
	UpdateTransmissionState();
	UpdateSlipSliding();
	UpdateWheelieBoost();
	UpdateDriftBoost();
	UpdateEngineShake();
	UpdateSteeringWheels();
	StabilizeWheelAxes();

	const bool Slip = UpdateWheelPhysics();
	UpdateTraction(Slip);
	UpdateWaterDrag(step);
	UpdateReturnBones(step);

	// A car that is already almost at rest gets a small velocity decay. The
	// hinge-based suspension can keep a light car oscillating around its rest
	// position under a character's weight; damping that residual motion lets
	// the shell settle and disable normally. This is only needed while the
	// anti-gravity handling aid is active: with full weight the car settles
	// by itself.
	bool ApplyRestDamping = true;
#if defined(DEBUG) || defined(DEBUG_DRAW)
	ApplyRestDamping = rs_car_anti_gravity;
#endif

	if (ApplyRestDamping && m_pPhysicsShell && m_pPhysicsShell->isEnabled()
		&& GetVelocityM() < 0.2f && GetAVelocityM() < 0.2f)
	{
		if (CPhysicsElement* Root = m_pPhysicsShell->get_ElementByStoreOrder(0))
		{
			Fvector Vel;
			Root->get_LinearVel(Vel);
			Vel.y *= 0.9f;
			Root->set_LinearVel(Vel);

			Fvector AVel;
			Root->get_AngularVel(AVel);
			AVel.mul(0.9f);
			Root->set_AngularVel(AVel);
		}
	}
}

void CCar::UpdatePhDataObjects()
{
	if (!getDestroy() && !b_exploded && b_event_drag_activated)
	{
		if (!OwnerActor())
		{
			Fvector position_in_bone_space;
			Fmatrix m_inv;
			m_inv.invert(XFORM());
			m_inv.transform_tiny(position_in_bone_space, Device.vCameraPosition_saved);
			float impulse_factor = m_pPhysicsShell->getMass() * .5f + 100.f + g_actor->character_physics_support()->movement()->GetMass();
			m_pPhysicsShell->applyImpulseTrace(position_in_bone_space, Device.vCameraDirection_saved, impulse_factor);
		}
		b_event_drag_activated = false;
	}

	if (characters_scraper_shell)
	{
		if (Owner() != nullptr && !characters_scraper_shell->isEnabled())
			characters_scraper_shell->Enable();
		characters_scraper_shell->SetTransform(XFORM(), mh_clear);
		characters_scraper_shell->set_LinearVel(zero_vel);
		characters_scraper_shell->set_AngularVel(zero_vel);
		characters_scraper_shell->Update();
	}

	for (CCarTurret* CWPB : m_car_weapons)
	{
		CWPB->PhDataUpdate();
	}

	// Enabling an element calls CPHShell::EnableObject(), which wakes the
	// whole car. Only do it when the body is actually disabled, otherwise a
	// parked car with a character on it never gets a chance to settle.
	if (m_pPhysicsShell && m_pPhysicsShell->isEnabled())
	{
		for (auto& it : engine_door)
		{
			if (!it.joint || !it.joint->bActive) continue;

			float lo_limit, hi_limit;
			it.joint->GetLimits(lo_limit, hi_limit, 0);
			const float Angle = it.joint->GetAxisAngle(0);
			if (Angle > lo_limit && Angle < hi_limit)
			{
				CPhysicsElement* element = it.joint->PSecond_element();
				if (element && element->isActive() && !dBodyIsEnabled(element->get_body()))
					element->Enable();
			}
		}

		for (auto& it : headlight_hideaways)
		{
			if (!it.joint || !it.joint->bActive) continue;

			float lo_limit, hi_limit;
			it.joint->GetLimits(lo_limit, hi_limit, 0);
			const float Angle = it.joint->GetAxisAngle(0);
			if (Angle > lo_limit && Angle < hi_limit)
			{
				CPhysicsElement* element = it.joint->PSecond_element();
				if (element && element->isActive() && !dBodyIsEnabled(element->get_body()))
					element->Enable();
			}
		}
	}
}

void CCar::UpdateEngineAndBrakes(float step)
{
	if (m_repairing)Revert();
	// Debug telemetry is accumulated per physics step. A hinge2 joint has a
	// single motor for the drive axis, so engine and brake torque are two
	// requests for the same dParamFMax2 and only one of them stays applied.
	for (auto& Wheel : m_wheels_map)
	{
		Wheel.second.EngineTorque = 0.f;
		Wheel.second.BrakeTorque = 0.f;
	}
	UpdateFuel(step);
	UpdatePower();
	//if (GetVelocityM() > m_last_velocity)
	//else

	m_acceleration = (GetVelocityM() - m_last_velocity) / fixed_step;

	if (m_nitro)
	{
		if (b_nitro_engage && e_state_drive == drive && Device.fTimeGlobal - m_nitro_engage_time > 1.f && !b_starting)
		{
			if (!m_nitro_engage)
			{
				m_car_sound->NitroStart();
				if (b_nitro_particles_enabled)
					PlayExhaustsNitro();
			}
			m_nitro_engage = 1;
		}
		else
		{
			if (m_nitro_engage)
			{
				m_car_sound->NitroStop();
				if (b_nitro_particles_enabled)
					StopExhaustsNitro();
			}
			m_nitro_engage = 0;
		}
	}
	if (fwp && bkp)
	{
		fwpbkp = true;
		Burnout();
	}
	else
		if (fwp || bkp)
			UpdateBackForward();
		else
			b_breaks = false;

	if (brp)
		HandBreak();

	// Sample the wheels only after the handbrake has been re-applied. A key
	// release can clear BrakeTorque between two steps, so the render side must
	// not poll the wheels itself or the effects blink for one frame.
	m_brake_effects_active = HasBrakingWheels();

	if (m_brake_effects_active)
		break_start_dt += step;
	else
		break_start_dt = 0.f;
	clamp(break_start_dt, 0.0f, 1.0f);
}

void CCar::UpdateTransmissionState()
{
	// TRANS
	float delay = m_transmission_switch_delay;
	if (m_nitro_engage)
		delay *= m_nitro_switch_boost;
	if (Device.fTimeGlobal > m_transmission_switch_time + delay && IsTransmissionSwitching())
	{
		if (m_transmission_stage == ETransmissionStage::SwitchUp)
			m_sound_effect = 0.f;
		m_transmission_stage = ETransmissionStage::Drive;
		m_car_sound->Gas();
		if (e_state_drive == drive && m_sound_state_after_switch && Device.fTimeGlobal - m_engine_drive_time > 1.1f * delay)
		{
			m_engine_state_scale_last = std::max(m_engine_state_scale_last, m_sound_state_after_switch);
		}
	}
}

void CCar::UpdateSlipSliding()
{
	// The body sideslip angle is non-zero in any corner: the car rotates around
	// the turn centre while its velocity follows the trajectory. Sliding is
	// better measured at the non-steered wheels, which keep rolling along the
	// car's longitudinal axis until they lose lateral grip.
	const Fvector Velocity = GetVelocity();
	const float Speed = sqrtf(Velocity.x * Velocity.x + Velocity.z * Velocity.z);
	if (Speed < 1.f / 3.6f)
	{
		m_current_slip_sliding = 0.f;
		return;
	}

	float LateralSpeed = 0.f;
	u32 WheelCount = 0;
	for (auto& WheelEntry : m_wheels_map)
	{
		SWheel& Wheel = WheelEntry.second;
		if (!Wheel.joint || !Wheel.joint->bActive)
			continue;
		if (Wheel.WheelFlags.test(SWheel::eWheelType::wheel_steering))
			continue;

		CPhysicsElement* Element = Wheel.joint->PSecond_element();
		if (!Element || !Element->isActive())
			continue;

		Fvector WheelVelocity;
		Element->get_LinearVel(WheelVelocity);
		LateralSpeed += WheelVelocity.dotproduct(XFORM().i);
		++WheelCount;
	}

	float Slip = 0.f;
	if (WheelCount > 0)
	{
		Slip = fabsf(LateralSpeed / float(WheelCount)) / Speed;
	}
	else
	{
		// All wheels steer (four-wheel steering): the body slip is the only
		// available estimate.
		Slip = fabsf(Velocity.dotproduct(XFORM().i)) / Speed;
	}

	// Slip is the lateral-speed ratio of the non-steered axle, approximately
	// sin(slip angle). The threshold is expressed in the same units.
	clamp(Slip, 0.f, 3.f);
	m_current_slip_sliding = Slip;
}

void CCar::UpdateWheelieBoost()
{
	if (GetVelocity().dotproduct(XFORM().k) > 0.f && ((m_wheelie_boost && e_state_drive == drive && !b_starting) || (m_nitro_engage && m_nitro_wheelie_boost)) && !brp && !IsTransmissionSwitching() && !CurrentTransmission() == 0 && !fwpbkp && mb_traction)
	{
		float spd = GetSpeedKmH() / 100.f;
		float boost = m_wheelie_boost;
		if (m_nitro_engage)
		{
			boost = m_nitro_wheelie_boost;
			spd = spd / 2.f;
		}

		clamp(spd, 0.f, 1.f);
		spd = sqrtf(spd);

		float spin_time = (Device.fTimeGlobal - m_slip_start_time) - 0.3f;
		clamp(spin_time, 0.f, 1.f);
		float rotate = boost * fixed_step * (1.f - spd) * (1.f - spin_time);
		if (m_pPhysicsShell && m_pPhysicsShell->isActive())
		{
			if (m_pPhysicsShell->get_ElementByStoreOrder(0))
			{
				Fvector angular_velocity = GetAvelAxes(0);
				angular_velocity.x -= rotate;
				SetAvelAxes(0, angular_velocity);
			}
		}
	}
}

void CCar::UpdateDriftBoost()
{
	if (m_pPhysicsShell && m_pPhysicsShell->isActive() && OwnerActor() && m_drift_start_boost && brp && !b_starting)
		if (b_drift_boost && Device.fTimeGlobal - m_handbreak_start < m_drift_boost_time)
		{
			if (m_pPhysicsShell->get_ElementByStoreOrder(0))
			{
				Fvector angular_velocity = GetAvelAxes(0);

				float spd = GetSpeedKmH() * 0.01f;
				clamp(spd, 0.f, 1.f);
				spd = sinf(0.5f * PI * powf(spd, 0.5f));

				if (e_state_steer == right && angular_velocity.y > 0.f)
				{
					angular_velocity.y += m_drift_start_boost * spd * fixed_step;
					SetAvelAxes(0, angular_velocity);
				}
				if (e_state_steer == left && angular_velocity.y < 0.f)
				{
					angular_velocity.y -= m_drift_start_boost * spd * fixed_step;
					SetAvelAxes(0, angular_velocity);
				}
			}
		}
		else
			b_drift_boost = false;
	else
		b_drift_boost = false;
}

void CCar::UpdateEngineShake()
{
	if (m_engine_shake_boost && mb_traction && b_engine_on && brp && !b_starting)
	{
		float gas = 1.f;
		if (e_state_drive != drive)
			gas = 0.f;
		float twist = sqrtf(m_engine_rpm_scale) * gas;
		float spd = 1.5f - GetSpeedKmH() * 0.15f;
		clamp(spd, 0.f, 1.f);
		//if (!m_shake_stage)
		//	if (m_engine_current >= 1.f)
		//else
		//	if (m_engine_current <= -1.f)
		if (m_pPhysicsShell && m_pPhysicsShell->isActive())
		{
			if (m_pPhysicsShell->get_ElementByStoreOrder(0))
			{
				float rotate = twist * spd * m_engine_shake_boost;
				Fvector angular_velocity = GetAvelAxes(0);
				angular_velocity.z -= rotate * fixed_step * FixedStepCompensation;
				SetAvelAxes(0, angular_velocity);
			}
		}
	}
}

void CCar::UpdateReturnBones(float step)
{
	if (!m_pPhysicsShell || !m_pPhysicsShell->isActive() || step <= 0.f)
		return;

	if (return_bones.empty())
		return;

	// setTorque() overwrites the body torque and ODE keeps it until the next
	// setTorque() call. Always apply a value for every return element, even
	// zero, so torque from the previous step is not left running.
	xr_map<CPhysicsElement*, Fvector> Torques;

	for (SReturnBone& ReturnBone : return_bones)
	{
		CPhysicsJoint* Joint = ReturnBone.joint;
		CPhysicsElement* Element = ReturnBone.element;
		if (Element == nullptr)
			continue;

		auto It = Torques.find(Element);
		if (It == Torques.end())
		{
			Fvector Zero;
			Zero.set(0.f, 0.f, 0.f);
			It = Torques.insert(std::make_pair(Element, Zero)).first;
		}
		Fvector& Torque = It->second;

		if (Joint == nullptr || !Joint->bActive || !Element->isActive())
		{
			ReturnBone.has_previous_angle = false;
			continue;
		}

		// Hinge2 exposes the wheel spin rate instead of a second angle, sliders
		// return a linear position and balls report no angle at all.
		if (Joint->eType != CPhysicsJoint::hinge && Joint->eType != CPhysicsJoint::full_control)
			continue;

		// full_control always drives three AMotor axes even if the IK data
		// contains more limit entries; hinge has a single angular axis.
		const u16 AxisCount = Joint->eType == CPhysicsJoint::full_control ? 3 : 1;
		bool AllAnglesValid = true;
		for (u16 AxisNum = 0; AxisNum < AxisCount; ++AxisNum)
		{
			const float Angle = angle_normalize_signed(Joint->GetAxisAngle(AxisNum));
			if (!_valid(Angle))
			{
				AllAnglesValid = false;
				continue;
			}

			// dJointGetAMotorAngleRate is not implemented in ODE, so derive
			// the rate from the previous physics step instead.
			float Rate = 0.f;
			if (ReturnBone.has_previous_angle)
				Rate = angle_normalize_signed(Angle - ReturnBone.previous_angle[AxisNum]) / step;

			ReturnBone.previous_angle[AxisNum] = Angle;

			if (fabsf(Angle) < ReturnBoneAngleEpsilon && fabsf(Rate) < ReturnBoneAngleEpsilon)
				continue;

			Fvector Axis;
			Joint->GetAxisDirDynamic(AxisNum, Axis);
			// ODE measures hinge and AMotor angles opposite to the second
			// element rotation, so a positive torque about the axis pulls the
			// angle back to zero.
			Torque.mad(Axis, Angle * ReturnBone.force + Rate * ReturnBone.damping);
		}

		ReturnBone.has_previous_angle = AllAnglesValid;
	}

	// setTorqueNoWake() only writes the torque accumulator. Calling
	// CPHElement::setTorque() here would call EnableObject() every step, which
	// keeps the whole car awake and prevents it from going to disable.
	for (const auto& Pair : Torques)
	{
		if (Pair.first != nullptr)
		{
			Pair.first->setTorqueNoWake(Pair.second);
		}
	}
}

void CCar::UpdateSteeringWheels()
{
	for (auto& Wheel : m_steering_wheels)
	{
		Wheel.SyncJointParams();
	}

	if (e_state_steer == left)
	{
		for (auto& i : m_steering_wheels)
		{
			i.SteerLeft();
		}
	}
	if (e_state_steer == right)
	{
		for (auto& i : m_steering_wheels)
		{
			i.SteerRight();
		}
	}
	if (e_state_steer == idle)
	{
		for (auto& i : m_steering_wheels)
		{
			i.SteerIdle();
		}
	}

	if (!m_steering_wheels.empty())
	{
		const float SteerAngle = m_steering_wheels.begin()->GetSteerAngle();
		m_steer_angle = m_steer_angle + (SteerAngle - m_steer_angle) * 15.f * fixed_step;
		m_wheel_angle = SteerAngle;
		VERIFY(_valid(m_steer_angle));
		VERIFY(_valid(m_wheel_angle));
	}

	//for (; i_b != e_b; ++i_b)
	//	if (i_b->second.WheelFlags.test(SWheel::eWheelType::wheel_steering))
	//	else
	//	if (Device.dwTimeGlobal - i_b->second.collision_params.last_contact_time > 50)
	//if (steer_size > 0)
	//if (nonsteer_size > 0)
}

void CCar::StabilizeWheelAxes()
{
	for (auto& WheelEntry : m_wheels_map)
	{
		SWheel& Wheel = WheelEntry.second;
		if (!Wheel.inited || !Wheel.joint) continue;

		dBodyID Body = Wheel.joint->PSecond_element()->get_body();
		if (!Body) continue;

		dJointID Joint = Wheel.joint->GetDJoint();
		if (!Joint || dJointGetType(Joint) != dJointTypeHinge2) continue;

		// Keep the joint in sync with the wheel state every step. Damage,
		// repair and load already update it, but a re-created physics shell
		// may hand the wheel a fresh joint whose play still defaults to zero.
		Wheel.UpdateAxisPlay();

		// The one-sided stop in the joint owns the play band. Do not add a
		// second, position-only correction: dBodySetQuaternion changes the
		// orientation without the matching angular velocity, so the next step
		// sees the same tilt again and the wheel snaps at the band edge.
		if (Wheel.GetAxisPlay() > 0.f)
			continue;

		dVector3 Axis1, Axis2;
		dJointGetHinge2Axis1(Joint, Axis1);
		dJointGetHinge2Axis2(Joint, Axis2);

		const dReal Dot = Axis1[0] * Axis2[0] + Axis1[1] * Axis2[1] + Axis1[2] * Axis2[2];
		if (dFabs(Dot) < 1e-4f) continue;

		dVector3 Axis;
		dCROSS(Axis, =, Axis1, Axis2);
		if (dDOT(Axis, Axis) < 1e-12f) continue;
		dNormalize3(Axis);

		dReal DotClamped = Dot;
		clamp(DotClamped, -1.f, 1.f);
		dReal Angle = asinf(DotClamped);
		clamp(Angle, -0.2f, 0.2f);

		// The hinge row works at velocity level, so a fast-spinning wheel at
		// 50 Hz still ends the step with a small axle tilt. Project the spin
		// axis back onto the plane perpendicular to the steering axis before
		// the next step and before the HUD reads the joint. The correction is
		// around Axis1 x Axis2 and does not change the steering angle. This
		// path is only for wheels without play; the play band is owned by the
		// joint stop above.
		dQuaternion Correction, Result;
		dQFromAxisAndAngle(Correction, Axis[0], Axis[1], Axis[2], Angle);
		dQMultiply0(Result, Correction, dBodyGetQuaternion(Body));
		dBodySetQuaternion(Body, Result);
	}
}

void CCar::UpdateSteerAnimation()
{
	CActor* Driver = OwnerActor();
	if (Driver == nullptr || !IsDriverSeat())
		return;

	// Use the effective steering state, not the raw key events: this keeps the
	// animation in sync when both steering keys are pressed or one is released.
	// The idle transition is immediate, as in the original input-driven code.
	s8 NewState = 0;
	if (e_state_steer == right)
		NewState = 1;
	else if (e_state_steer == left)
		NewState = -1;

	if (NewState == m_steer_anim_state)
		return;

	m_steer_anim_state = NewState;
	Driver->steer_Vehicle(float(NewState));
}

bool CCar::UpdateWheelPhysics()
{
	bool Slip = false;

	if (OwnerActor())
		PKinematics(Visual())->CalculateBones(TRUE);

	const float BaseRainFrictionLoss = m_wheels_map.empty() ? 0.f : CalculateRainFrictionLoss();
	const float RainFrictionFactor = 1.f - clampr(BaseRainFrictionLoss * RainFrictionLossScale, 0.f, 1.f);
	// Wet road sounds follow the weather and shelter even when the tires keep full grip.
	UseWetRoadTireSounds = BaseRainFrictionLoss > WetRoadSoundMinFrictionLoss;

	for (auto& WheelEntry : m_wheels_map)
	{
		SWheel& Wheel = WheelEntry.second;

		if (Wheel.joint && Wheel.joint->bActive)
		{
			UpdateWheelSuspension(Wheel);
			UpdateWheelDownforce(Wheel);
		}

		UpdateWheelTireSound(Wheel);

		if (Wheel.joint && Wheel.joint->bActive)
		{
			Slip |= UpdateWheelTraction(Wheel);
		}

		UpdateWheelTractionTimeout(Wheel);
		UpdateWheelAirborneFriction(Wheel);
		Wheel.collision_params.friction_rain_factor = RainFrictionFactor;
	}

	return Slip;
}

void CCar::StoreAllElementSpawnLocalTransforms()
{
	if (m_pPhysicsShell == nullptr)
	{
		m_element_spawn_local.clear();
		return;
	}

	Fmatrix RootForm;
	m_pPhysicsShell->GetGlobalTransformDynamic(&RootForm);

	Fmatrix InvRoot;
	InvRoot.invert(RootForm);

	const u16 Count = m_pPhysicsShell->get_ElementsNumber();
	m_element_spawn_local.resize(Count);

	for (u16 i = 0; i < Count; ++i)
	{
		SElementSpawnLocalForm& Saved = m_element_spawn_local[i];
		Saved.valid = false;

		CPhysicsElement* Element = m_pPhysicsShell->get_ElementByStoreOrder(i);
		if (Element == nullptr || !Element->isActive())
			continue;

		Fmatrix BodyForm;
		Element->GetGlobalTransformDynamic(&BodyForm);
		Saved.form.mul_43(InvRoot, BodyForm);
		Saved.valid = true;
	}
}

bool CCar::RestoreAllElementSpawnLocalTransforms(const Fmatrix& RestoredForm, bool TrustSavedWheels)
{
	if (m_pPhysicsShell == nullptr)
		return false;

	const u16 Count = m_pPhysicsShell->get_ElementsNumber();
	const u16 SavedCount = (u16)m_element_spawn_local.size();

	// Doors must keep the element transform written to the save: an open door
	// should load open, not snap back to its spawn pose. The cab and other
	// parts are still normalised to the spawn pose below.
	auto IsDoorElement = [this](const CPhysicsElement* Element)
	{
		for (const auto& Door : m_doors)
		{
			if (Door.second.joint != nullptr && Door.second.joint->PSecond_element() == Element)
				return true;
		}
		for (const SEngineDoor& Door : engine_door)
		{
			if (Door.joint != nullptr && Door.joint->PSecond_element() == Element)
				return true;
		}
		return false;
	};

	// Wheels are sprung bodies: the saved element transform contains the
	// suspension compression and the steering angle. Resetting them to the
	// spawn pose would raise the chassis when the saved car is restored.
	auto FindWheel = [this](const CPhysicsElement* Element) -> const SWheel*
	{
		for (const auto& Wheel : m_wheels_map)
		{
			const auto Bone = bone_map.find(Wheel.second.bone_id);
			if (Bone != bone_map.end() && Bone->second.element == Element)
			{
				return &Wheel.second;
			}
		}
		return nullptr;
	};

	Fmatrix InvRestoredForm;
	InvRestoredForm.invert(RestoredForm);

	bool HasActiveWheel = false;
	bool AllWheelsTrusted = true;

	for (u16 i = 0; i < Count && i < SavedCount; ++i)
	{
		CPhysicsElement* Element = m_pPhysicsShell->get_ElementByStoreOrder(i);
		if (Element == nullptr || !Element->isActive())
			continue;

		const SWheel* Wheel = FindWheel(Element);
		if (Wheel)
			HasActiveWheel = true;

		const SElementSpawnLocalForm& Saved = m_element_spawn_local[i];
		if (!Saved.valid)
		{
			if (Wheel)
				AllWheelsTrusted = false;
			continue;
		}

		if (IsDoorElement(Element))
			continue;

		if (Wheel)
		{
			if (TrustSavedWheels)
			{
				Fmatrix BodyForm;
				Element->GetGlobalTransformDynamic(&BodyForm);

				Fmatrix Local;
				Local.mul_43(InvRestoredForm, BodyForm);

				const bool Valid =
					_valid(Local.c) && _valid(Local.i) && _valid(Local.j) && _valid(Local.k) &&
					Wheel->IsWithinSavedWheelTravel(Local.c, Saved.form.c, WheelLoadMaxSpawnDrift);

				if (Valid)
				{
					Element->ResetInterpolation();
					Element->set_LinearVel(zero_vel);
					Element->set_AngularVel(zero_vel);
					continue;
				}
			}

			AllWheelsTrusted = false;
		}

		Fmatrix Target;
		Target.mul_43(RestoredForm, Saved.form);

		Element->SetTransform(Target, mh_clear);
		Element->ResetInterpolation();
		Element->set_LinearVel(zero_vel);
		Element->set_AngularVel(zero_vel);
	}

	return HasActiveWheel && AllWheelsTrusted;
}

void CCar::ResolveLoadPenetration()
{
	if (m_pPhysicsShell == nullptr)
		return;

	Fbox LoadBounds = BoundingBox();

	// Build the load box from active physical elements. The visual BoundingBox
	// also includes deactivated doors and can extend below the real wheels.
	Fbox PhysicalBounds;
	PhysicalBounds.invalidate();
	{
		Fmatrix InvCar = XFORM();
		InvCar.invert();

		const u16 Count = m_pPhysicsShell->get_ElementsNumber();
		for (u16 i = 0; i < Count; ++i)
		{
			CPhysicsElement* Element = m_pPhysicsShell->get_ElementByStoreOrder(i);
			if (Element == nullptr || !Element->isActive() || Element->get_body() == nullptr)
				continue;

			Fvector ElementSize;
			Fvector ElementCenter;
			Element->get_Box(ElementSize, ElementCenter);

			Fobb ElementBox;
			ElementBox.m_rotate.set(Element->mXFORM);
			ElementBox.m_translate.set(ElementCenter);
			ElementBox.m_halfsize.mul(ElementSize, 0.5f);

			for (int ix = 0; ix < 2; ++ix)
			{
				for (int iy = 0; iy < 2; ++iy)
				{
					for (int iz = 0; iz < 2; ++iz)
					{
						Fvector Corner = ElementBox.m_translate;
						Corner.mad(ElementBox.m_rotate.i, ix ? ElementBox.m_halfsize.x : -ElementBox.m_halfsize.x);
						Corner.mad(ElementBox.m_rotate.j, iy ? ElementBox.m_halfsize.y : -ElementBox.m_halfsize.y);
						Corner.mad(ElementBox.m_rotate.k, iz ? ElementBox.m_halfsize.z : -ElementBox.m_halfsize.z);
						InvCar.transform_tiny(Corner);
						PhysicalBounds.modify(Corner);
					}
				}
			}
		}
	}

	if (PhysicalBounds.is_valid())
		LoadBounds = PhysicalBounds;
	if (!LoadBounds.is_valid())
		return;

	Fvector LocalCenter;
	Fvector LocalHalf;
	LoadBounds.get_CD(LocalCenter, LocalHalf);

	Fvector Size;
	Size.mul(LocalHalf, 2.f);

	Fvector Center;
	XFORM().transform_tiny(Center, LocalCenter);

	const bool MainCollision = !m_pPhysicsShell->IsCollisionDisabled();
	m_pPhysicsShell->DisableCollision();

	bool ScraperCollision = false;
	if (characters_scraper_shell != nullptr)
	{
		ScraperCollision = !characters_scraper_shell->IsCollisionDisabled();
		characters_scraper_shell->DisableCollision();
	}

	Fvector OutPos;
	ActivateShapePhysShellHolder(this, XFORM(), Size, Center, OutPos);

	if (MainCollision)
		m_pPhysicsShell->EnableCollision();
	if (ScraperCollision && characters_scraper_shell != nullptr)
		characters_scraper_shell->EnableCollision();

	Fvector Delta;
	Delta.sub(OutPos, Center);
	// Never drop the car: if the activation shape fell while the car was
	// loaded in the air, the saved pose is still the correct one.
	if (Delta.y < 0.f)
		Delta.y = 0.f;
	if (Delta.magnitude() < 0.001f)
		return;

	Fmatrix Shift;
	Shift.identity();
	Shift.c.set(Delta);
	m_pPhysicsShell->TransformPosition(Shift, mh_clear);

	Fmatrix RestoredForm;
	m_pPhysicsShell->GetGlobalTransformDynamic(&RestoredForm);
	XFORM().set(RestoredForm);
}

void CCar::RestoreServerPose(CSE_ALifeCar* Car)
{
	if (Car == nullptr || m_pPhysicsShell == nullptr)
		return;

	Fmatrix RestoredForm;
	m_pPhysicsShell->GetGlobalTransformDynamic(&RestoredForm);

	Fmatrix ServerForm;
	ServerForm.setXYZ(Car->o_Angle.x, Car->o_Angle.y, Car->o_Angle.z);
	ServerForm.c.set(Car->o_Position);

	// Normal loads keep the saved physics pose: the server position can lag
	// one frame behind. A level transition moves the holder server object to
	// the destination, which is far away from the old-level pose.
	constexpr float MaxPoseDistance = 3.f;
	constexpr float MinPoseDirection = 0.95f;
	if (RestoredForm.c.distance_to(ServerForm.c) <= MaxPoseDistance &&
		RestoredForm.k.dotproduct(ServerForm.k) >= MinPoseDirection)
	{
		return;
	}

	Fmatrix InvRestored;
	InvRestored.invert(RestoredForm);

	// get_box() walks every shell element, including deactivated doors whose
	// geometry may already be gone. Build the box from active elements only.
	Fbox ActiveBounds;
	ActiveBounds.invalidate();
	const u16 ElementCount = m_pPhysicsShell->get_ElementsNumber();
	for (u16 i = 0; i < ElementCount; ++i)
	{
		CPhysicsElement* Element = m_pPhysicsShell->get_ElementByStoreOrder(i);
		if (Element == nullptr || !Element->isActive() || Element->get_body() == nullptr)
			continue;

		Fvector ElementSize;
		Fvector ElementCenter;
		Element->get_Box(ElementSize, ElementCenter);

		Fobb ElementBox;
		ElementBox.m_rotate.set(Element->mXFORM);
		ElementBox.m_translate.set(ElementCenter);
		ElementBox.m_halfsize.mul(ElementSize, 0.5f);

		for (int ix = 0; ix < 2; ++ix)
		{
			for (int iy = 0; iy < 2; ++iy)
			{
				for (int iz = 0; iz < 2; ++iz)
				{
					Fvector Corner = ElementBox.m_translate;
					Corner.mad(ElementBox.m_rotate.i, ix ? ElementBox.m_halfsize.x : -ElementBox.m_halfsize.x);
					Corner.mad(ElementBox.m_rotate.j, iy ? ElementBox.m_halfsize.y : -ElementBox.m_halfsize.y);
					Corner.mad(ElementBox.m_rotate.k, iz ? ElementBox.m_halfsize.z : -ElementBox.m_halfsize.z);
					InvRestored.transform_tiny(Corner);
					ActiveBounds.modify(Corner);
				}
			}
		}
	}

	if (!ActiveBounds.is_valid())
		return;

	Fvector LocalCenter;
	Fvector LocalHalf;
	ActiveBounds.get_CD(LocalCenter, LocalHalf);

	Fvector Size;
	Size.mul(LocalHalf, 2.f);

	Fvector Center;
	RestoredForm.transform_tiny(Center, LocalCenter);

	Fmatrix ToServer;
	ToServer.mul(ServerForm, InvRestored);
	ToServer.transform_tiny(Center);

	const bool MainCollision = !m_pPhysicsShell->IsCollisionDisabled();
	m_pPhysicsShell->DisableCollision();

	bool ScraperCollision = false;
	if (characters_scraper_shell != nullptr)
	{
		ScraperCollision = !characters_scraper_shell->IsCollisionDisabled();
		characters_scraper_shell->DisableCollision();
	}

	Fvector ResolvedCenter;
	ActivateShapePhysShellHolder(this, ServerForm, Size, Center, ResolvedCenter);

	if (MainCollision)
		m_pPhysicsShell->EnableCollision();
	if (ScraperCollision && characters_scraper_shell != nullptr)
		characters_scraper_shell->EnableCollision();

	Fvector Delta;
	Delta.sub(ResolvedCenter, Center);
	ServerForm.c.add(Delta);

	ToServer.mul(ServerForm, InvRestored);
	m_pPhysicsShell->TransformPosition(ToServer, mh_clear);
	m_pPhysicsShell->GetGlobalTransformDynamic(&RestoredForm);
	XFORM().set(RestoredForm);
}

void CCar::UpdateWheelSuspension(SWheel& Wheel)
{
	float spring_ = Wheel.spring_factor_default;
	float damping_ = Wheel.damping_factor_default;
	const bool AutoDamping = Wheel.suspension_damping_factor < 0.f;

	if (Wheel.suspension_force_inc > 0.f)
	{
		const Fmatrix& BoneBindForm = bones_bind_forms[Wheel.bone_id];
		const Fmatrix& BoneForm = PKinematics(Visual())->LL_GetTransform(Wheel.bone_id);
		const float Distance = BoneBindForm.c.distance_to(BoneForm.c);

		float median = (spring_ + damping_) * 0.5f;

		if (Distance > Wheel.suspension_distance)
		{
			float spring_req = spring_ + (Distance - Wheel.suspension_distance) * (spring_ / median) * Wheel.suspension_spring_factor * Wheel.suspension_force_inc;
			float damping_req = damping_;
			if (!AutoDamping)
				damping_req = damping_ + (Distance - Wheel.suspension_distance) * (damping_ / median) * Wheel.suspension_damping_factor * Wheel.suspension_force_inc;

			if (Wheel.spring_last < spring_req)
			{
				spring_ = Wheel.suspension_inertia * Wheel.spring_last + (1.f - Wheel.suspension_inertia) * spring_req;
				if (!AutoDamping)
					damping_ = Wheel.suspension_inertia * Wheel.damping_last + (1.f - Wheel.suspension_inertia) * damping_req;
			}
			else
			{
				spring_ = spring_req;
				if (!AutoDamping)
					damping_ = damping_req;
			}

			if (AutoDamping && Wheel.spring_factor_default > EPS_L && spring_ > EPS_L)
			{
				// Keep the base damping ratio: zeta ~ k_d / sqrt(k_p), so
				// damping follows sqrt(spring), not spring.
				damping_ = Wheel.damping_factor_default * sqrtf(spring_ / Wheel.spring_factor_default);
			}
		}
		Wheel.spring_last = spring_;
		Wheel.damping_last = damping_;
	}
	else
	{
		Wheel.spring_last = Wheel.spring_factor_default;
		Wheel.damping_last = Wheel.damping_factor_default;
	}

	float SpringDampingScale = 1.f;
#if defined(DEBUG) || defined(DEBUG_DRAW)
	if (!rs_car_anti_gravity)
	{
		// With anti-gravity disabled the car is much heavier. Stiffen the
		// suspension in the same proportion to keep the wheels off the body.
		SpringDampingScale = 2.f;
	}
#endif

	if (Wheel.suspension_force_inc > 0.f)
	{
		Wheel.joint->SetJointSDfactors(spring_ * SpringDampingScale, damping_ * SpringDampingScale);
		Wheel.spring_damping_scale = SpringDampingScale;
	}
	else if (Wheel.spring_damping_scale != SpringDampingScale)
	{
		// Scale the current joint values instead of resetting them to the OGF
		// defaults, so wheel damage and other runtime joint changes survive
		// toggling the debug switch.
		float SpringFactor = 0.f;
		float DampingFactor = 0.f;
		Wheel.joint->GetJointSDfactors(SpringFactor, DampingFactor);

		const float Ratio = SpringDampingScale / Wheel.spring_damping_scale;
		Wheel.joint->SetJointSDfactors(SpringFactor * Ratio, DampingFactor * Ratio);
		Wheel.spring_damping_scale = SpringDampingScale;
	}
}

void CCar::UpdateWheelDownforce(SWheel& Wheel)
{
	if (m_downforce)
		if (GetSpeedKmH() > 1.f && GetVelocity().dotproduct(XFORM().k) > 0.f)
		{
			float speedcar = GetSpeedKmH() * 0.00002f * m_downforce;
			float direction_mult;
			Fvector diff_dir, diff_dir2, normalized_vel, side_dir, side_dir2;
			normalized_vel = Fvector(GetVelocity());
			safe_normalize(normalized_vel);
			side_dir = Fvector(XFORM().k);
			side_dir2 = Fvector(XFORM().k).invert();
			diff_dir.sub(side_dir, normalized_vel);
			diff_dir2.sub(side_dir2, normalized_vel);
			direction_mult = 0.5f * _abs(diff_dir.magnitude() - diff_dir2.magnitude());
			clamp(direction_mult, 0.f, 1.f);
			float air_mult = 1.5f - float(Device.dwTimeGlobal - Wheel.collision_params.last_contact_time) * 0.001f;
			clamp(air_mult, 0.f, 1.f);
			m_current_downforce = speedcar * air_mult * direction_mult;
			m_pPhysicsShell->applyImpulseTrace(bones_bind_forms[Wheel.bone_id].c, Fvector(XFORM().j).invert(), ((m_pPhysicsShell->getMass() / m_wheels_map.size()) * physics_world()->Gravity() * m_current_downforce) * fixed_step);
		}
		else
			m_current_downforce = 0.f;
}

bool CCar::UpdateWheelTraction(SWheel& Wheel)
{
	bool WheelSlip = false;
	// vel_sliding_threshold is configured in km/h; wheel speeds are m/s.
	const float SlidingThresholdMps = m_vel_sliding_threshold * (1.f / 3.6f);
	if (Wheel.joint && Wheel.joint->bActive)
	{
		CPhysicsElement* WheelElement = Wheel.joint->PSecond_element();
		if (WheelElement == nullptr)
		{
			Wheel.collision_params.diff_slip = 1.f;
			return WheelSlip;
		}

		// A sleeping car stops reporting contacts as well, so the traction flag
		// alone cannot tell a parked wheel from an airborne one.
		const bool WheelBodyEnabled = WheelElement->isEnabled();

		float wheel_speed = fabsf(Wheel.GetDriveAngleRate()) * Wheel.radius;
		Fvector wheel_lin_vel;
		WheelElement->get_LinearVel(wheel_lin_vel);
		float wheel_lin_speed = wheel_lin_vel.magnitude();

		float spd_dif = fabsf(wheel_speed - wheel_lin_speed) * 0.015f;
		clamp(spd_dif, 0.f, 1.f);
		spd_dif = sinf(0.5f * PI * powf(spd_dif, 0.5f));

		if (Wheel.collision_params.traction)
		{
			float threshold = 2.f;
			float wheels_spin_factor = m_wheels_spin_factor_start;

			if (Wheel.collision_params.buxe || Wheel.collision_params.breaking || Wheel.collision_params.slide)
			{
				threshold = 0.5f;
				wheels_spin_factor = m_wheels_spin_factor_stop;
				WheelSlip = true;
			}

			const bool DriveSteerWheel =
				e_state_drive == drive &&
				Wheel.WheelFlags.test(SWheel::eWheelType::wheel_drive) &&
				Wheel.WheelFlags.test(SWheel::eWheelType::wheel_steering);

			if (DriveSteerWheel)
				wheels_spin_factor *= 0.95f;

			// The diff slip share is measured from the threshold at which buxe
			// stops, not from the one at which it starts. The transfer then
			// fades to zero exactly when the wheel regains grip and the flag
			// clears, and there is no band where buxe is set but the
			// differential sees no slip at all.
			const float DiffSlipFactor = m_wheels_spin_factor_stop * (DriveSteerWheel ? 0.95f : 1.f);

			const bool DriveWheel = Wheel.WheelFlags.test(SWheel::eWheelType::wheel_drive);
			const bool SpeedOverThreshold = wheel_speed > threshold;
			const bool LinearUnderSpin = wheel_lin_speed < wheel_speed * wheels_spin_factor;
			const bool EnoughSpin = (wheel_speed - wheel_lin_speed) > MinWheelSpinSpeed;
			const bool DriveStateOk = e_state_drive == drive && DriveWheel;
			const bool SlipCondition = SpeedOverThreshold && LinearUnderSpin && EnoughSpin && DriveStateOk;

			if (SlipCondition) //_abs(Wheel.GetDriveAngleRate()) * Wheel.radius < GetVelocityM() * 0.6f
			{
				Wheel.collision_params.buxe = true;
				Wheel.collision_params.slide = false;
				Wheel.collision_params.breaking = false;
			}
			else
			{
				Wheel.collision_params.buxe = false;
				if ((wheel_lin_speed > SlidingThresholdMps && wheel_speed < wheel_lin_speed * wheels_spin_factor))
					Wheel.collision_params.breaking = true;
				else
				{
					Wheel.collision_params.breaking = false;
					if ((wheel_lin_speed >= SlidingThresholdMps) && (m_current_slip_sliding >= m_slip_sliding_threshold) && ((Wheel.wheel_state != wheel_left && Wheel.wheel_state != wheel_right && Wheel.wheel_state != wheel_limit)))
						Wheel.collision_params.slide = true;
					else
						Wheel.collision_params.slide = false;
				}
			}

			// ABS: a braking wheel spins slower than the car moves over ground.
			// The wheel type must be tested separately. Passing a bool into
			// test() would convert it to mask 1 and check the wheel bit, which
			// every wheel has, so the type check would silently disappear.
			const bool BrakeWheel = Wheel.WheelFlags.test(SWheel::eWheelType::wheel_breaking);
			const bool AbsSlip =
				wheel_lin_speed > SlidingThresholdMps &&
				wheel_speed < wheel_lin_speed * m_break_abs_threshold;
			Wheel.collision_params.breaking_abs = BrakeWheel && AbsSlip;

			// The differential needs a continuous input: a binary buxe flag
			// makes the transferred torque jump every time the slip condition
			// flickers. The slip share is 0 at the threshold where buxe stops
			// and approaches 1 as the wheel speed runs away from the ground
			// speed.
			if (Wheel.collision_params.buxe)
			{
				const float ReferenceSpeed = std::max(wheel_speed * DiffSlipFactor, EPS);
				float Slip = 1.f - wheel_lin_speed / ReferenceSpeed;
				clamp(Slip, 0.f, 1.f);
				Wheel.collision_params.diff_slip = Slip;
			}
			else
				Wheel.collision_params.diff_slip = 0.f;
		}
		else
		{
			Wheel.collision_params.buxe = false;
			Wheel.collision_params.slide = false;
			Wheel.collision_params.breaking = false;
			Wheel.collision_params.breaking_abs = false;
			// An airborne wheel wastes all torque applied to it.
			Wheel.collision_params.diff_slip = 1.f;
		}

		if ((Wheel.collision_params.buxe || (Wheel.collision_params.slide && e_state_drive == drive && Wheel.WheelFlags.test(SWheel::eWheelType::wheel_drive))) && (!m_nitro_engage || (m_nitro_engage && !m_nitro_wheelie_boost)))
		{
			Wheel.collision_params.friction_slip_factor = (1.f - m_friction_slip_speed * 5.f * fixed_step * FixedStepCompensation) * Wheel.collision_params.friction_slip_factor + m_friction_slip_speed * 5.f * fixed_step * FixedStepCompensation * (1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction_spin_factor));
			Wheel.collision_params.friction2_slip_factor = (1.f - m_friction_slip_speed * 5.f * fixed_step * FixedStepCompensation) * Wheel.collision_params.friction2_slip_factor + m_friction_slip_speed * 5.f * fixed_step * FixedStepCompensation * (1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction2_spin_factor));
			Wheel.collision_params.was_buxe = true;
			Wheel.collision_params.was_slide = false;
		}
		else if (Wheel.collision_params.breaking || Wheel.collision_params.slide)
		{
			Wheel.collision_params.friction_slip_factor = (1.f - m_friction_slip_speed * 5.f * fixed_step * FixedStepCompensation) * Wheel.collision_params.friction_slip_factor + m_friction_slip_speed * 5.f * fixed_step * FixedStepCompensation * (1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction_slip_factor));
			Wheel.collision_params.friction2_slip_factor = (1.f - m_friction_slip_speed * 5.f * fixed_step * FixedStepCompensation) * Wheel.collision_params.friction2_slip_factor + m_friction_slip_speed * 5.f * fixed_step * FixedStepCompensation * (1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction2_slip_factor));
			Wheel.collision_params.was_slide = true;
		}
		else if (!Wheel.collision_params.traction && WheelBodyEnabled)
		{
			// The wheel is airborne and has no contact friction. Move the
			// slip factors toward the same target as a wheel that rolls
			// slower than the car, so the wheel is already braced for
			// touchdown; the regular recovery below takes over on landing.
			// A disabled (sleeping) body is parked, not airborne, and keeps
			// its old recovery path.
			const float AirTarget = 1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction_slip_factor);
			const float AirTarget2 = 1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction2_slip_factor);
			const float AirAlpha = m_friction_slip_speed * 5.f * fixed_step * FixedStepCompensation;
			Wheel.collision_params.friction_slip_factor = (1.f - AirAlpha) * Wheel.collision_params.friction_slip_factor + AirAlpha * AirTarget;
			Wheel.collision_params.friction2_slip_factor = (1.f - AirAlpha) * Wheel.collision_params.friction2_slip_factor + AirAlpha * AirTarget2;
		}
		else
		{
			Wheel.collision_params.friction_slip_factor += m_friction_slip_speed * (1.f - (m_friction_spin_factor < m_friction_slip_factor ? m_friction_spin_factor : m_friction_slip_factor)) * fixed_step * 350.f;
			Wheel.collision_params.friction2_slip_factor += m_friction_slip_speed * (1.f - (m_friction2_spin_factor < m_friction2_slip_factor ? m_friction2_spin_factor : m_friction2_slip_factor)) * fixed_step * 350.f;
		}

		if (Wheel.collision_params.was_buxe == true && Wheel.collision_params.was_slide == true)
		{
			clamp(Wheel.collision_params.friction_slip_factor, 1.5f, 1.5f);
			clamp(Wheel.collision_params.friction2_slip_factor, 1.5f, 1.5f);
			Wheel.collision_params.was_buxe = false;
		}
		else
		{
			clamp(Wheel.collision_params.friction_slip_factor, Wheel.collision_params.friction_slip_factor, 1.f);
			clamp(Wheel.collision_params.friction2_slip_factor, Wheel.collision_params.friction2_slip_factor, 1.f);
			Wheel.collision_params.was_slide = false;
		}

		if (Wheel.WheelFlags.test(SWheel::eWheelType::wheel_drive) && m_nitro)
		{
			if (m_nitro_engage)
				if (m_nitro_wheelie_boost && !fwpbkp && !brp)
				{
					float spd_brp = (GetSpeedKmH() - 35.f) / 30.f;
					clamp(spd_brp, 0.f, 1.f);
					Wheel.collision_params.friction_nitro_factor = m_nitro_friction_factor * (1.f + (m_current_rpm_brp_n - 1.f) * (1.f - spd_brp) * m_nitro_wheelie_friction_brp_factor);
				}
				else
					Wheel.collision_params.friction_nitro_factor = m_nitro_friction_factor;
			else
			{
				Wheel.collision_params.friction_nitro_factor = 1.f;
			}
		}

	}
	return WheelSlip;
}

void CCar::UpdateWheelTractionTimeout(SWheel& Wheel)
{
	if (Device.dwTimeGlobal - Wheel.collision_params.last_contact_time > 50)
	{
		Wheel.collision_params.traction = false;
		// Do not keep stale slip state after the wheel leaves the ground: it
		// would retrigger skid sounds on landing.
		Wheel.SkidSoundStartTime = -1.f;
		Wheel.collision_params.buxe = false;
		Wheel.collision_params.breaking = false;
		Wheel.collision_params.breaking_abs = false;
		Wheel.collision_params.slide = false;
		Wheel.collision_params.diff_slip = 1.f;
	}
}

void CCar::UpdateWheelAirborneFriction(SWheel& Wheel)
{
	const bool Airborne = !Wheel.collision_params.traction;
	const bool DrivenWheelWithThrottle =
		e_state_drive == drive &&
		b_engine_on &&
		b_clutch &&
		Wheel.WheelFlags.test(SWheel::eWheelType::wheel_drive);

	// An airborne wheel has no contact friction. Apply the axle friction
	// explicitly so engine torque cannot spin it forever while it hangs
	// in the air. Braking already supplies a stronger wheel torque.
	// A driven wheel under throttle must keep the engine drive torque,
	// otherwise the wheels cannot spin in the air.
	if (Airborne && !b_breaks && !DrivenWheelWithThrottle)
	{
		Wheel.Neutral();
		Wheel.AirborneFriction = true;
	}
	else if (Airborne && DrivenWheelWithThrottle && !b_breaks)
	{
		// The wheel is driven again, so there is no neutral state to restore.
		Wheel.AirborneFriction = false;
	}
	else if (!Airborne && Wheel.AirborneFriction && !b_breaks)
	{
		// Neutral() left the motor target at zero. Restore it when the
		// wheel touches the ground again, otherwise it would be braked
		// until the next drive/transmission input.
		Wheel.AirborneFriction = false;
		if (e_state_drive == drive && Wheel.WheelFlags.test(SWheel::eWheelType::wheel_drive))
		{
			for (auto& D : m_driving_wheels)
			{
				if (D.pwheel == &Wheel)
				{
					D.Drive();
					break;
				}
			}
		}
	}
}

float CCar::CalculateRainFrictionLoss()
{
	float rain_friction = 0.f;
	if (g_pGamePersistent->Environment().CurrentEnv->rain_density > 0.f)
	{
		float rain_hemi = 1.f;
		rain_friction = 0.25f * g_pGamePersistent->Environment().CurrentEnv->rain_density;
		clamp(rain_friction, 0.f, 1.f);
		rain_friction = 0.25f * sinf(0.5f * PI * powf(rain_friction, 0.8f));
		rain_hemi = ROS()->get_luminocity_hemi() * 100.f;
		clamp(rain_hemi, 0.f, 1.f);
		rain_friction -= (1.f - (1.f + 0.65f * (rain_hemi - 1.f)));
		clamp(rain_friction, 0.f, 1.f);
	}
	return rain_friction;
}

void CCar::UpdateTraction(bool slip)
{
	if (mb_traction && Device.dwTimeGlobal - m_last_contact_time > 50)
		mb_traction = false;
	if (!slip)
		m_slip_start_time = Device.fTimeGlobal;

	m_last_velocity = GetVelocityM();
}

void CCar::UpdateWaterDrag(float step)
{
	WheelsInWater = false;
	m_water_material_idx = GAMEMTL_NONE_IDX;
	m_water_y = -flt_max;

	if (!m_pPhysicsShell || step <= 0.f || m_wheels_map.empty())
		return;

	const Fvector CarVelocity = GetVelocity();
	const float Speed = CarVelocity.magnitude();

	const float Mass = m_pPhysicsShell->getMass();
	if (Mass <= 0.f)
		return;

	if (Speed < EPS_L)
	{
		// A car can be stationary in deep water while the wheels are still
		// spinning. Keep the water probe and the surface splash active for
		// that case; drag itself will be zero below.
		bool WheelsSpinning = false;
		for (auto& WheelEntry : m_wheels_map)
		{
			SWheel& Wheel = WheelEntry.second;
			if (!Wheel.joint || !Wheel.joint->bActive)
				continue;

			const float Radius = Wheel.radius > 0.f ? Wheel.radius : 0.3f;
			if (std::abs(Wheel.GetDriveAngleRate()) * Radius > WaterParticleMinSpeed)
			{
				WheelsSpinning = true;
				break;
			}
		}

		// A car standing still in water still has to update the water material:
		// the actor condition reads it for injurious water while in the car.
		if (!WheelsSpinning && !OwnerActor())
			return;
	}

	collide::rq_results& Results = m_water_ray_results;
	const Fvector Down = { 0.f, -1.f, 0.f };
	float DragFactorSum = 0.f;
	float Flotation = 1.f;
	IKinematics* Kinematics = PKinematics(Visual());

	for (auto& WheelEntry : m_wheels_map)
	{
		SWheel& Wheel = WheelEntry.second;
		Wheel.InWater = false;
		if (!Wheel.joint || !Wheel.joint->bActive)
			continue;

		CPhysicsElement* Element = Wheel.joint->PSecond_element();
		if (!Element || !Element->isActive())
			continue;

		const Fvector Center = Element->XFORM().c;
		const float Radius = Wheel.radius > 0.f ? Wheel.radius : Element->getRadius();
		if (Radius <= 0.f)
			continue;

		// Find the first liquid triangle above the wheel. The probe starts
		// several metres above it so deep water is detected as well, and then
		// scans the hits instead of taking the nearest solid triangle (a bridge,
		// a rock or the bottom) for the water surface.
		const float ProbeUp = Radius + 4.f;
		const Fvector From(Center.x, Center.y + ProbeUp, Center.z);
		const float Range = ProbeUp + Radius + 0.5f;

		collide::ray_defs Ray(From, Down, Range, 0, collide::rqtStatic);
		Level().ObjectSpace.RayQuery(Results, Ray, nullptr, nullptr, nullptr, this);

		SGameMtl* WaterMaterial = nullptr;
		u16 WaterMaterialIdx = u16(-1);
		float WheelWaterY = -flt_max;
		for (auto It = Results.results.begin(); It != Results.results.end(); ++It)
		{
			if (!It->IsStatic() || It->element < 0)
				continue;

			const CDB::TRI& Tri = It->GetStatic()->tris[It->element];
			SGameMtl* Material = GMLib.GetMaterialByIdx(Tri.material);
			if (!Material || !Material->Flags.test(SGameMtl::flLiquid))
				continue;

			WheelWaterY = From.y - It->range;
			WaterMaterial = Material;
			WaterMaterialIdx = Tri.material;
			break;
		}

		if (!WaterMaterial)
			continue;

		const float Bottom = Center.y - Radius;
		float Immersion = (WheelWaterY - Bottom) / (2.f * Radius);
		if (Immersion < 0.f)
			continue;
		if (Immersion > 1.f)
			Immersion = 1.f;

		Wheel.InWater = true;

		if (m_water_material_idx == GAMEMTL_NONE_IDX)
		{
			m_water_material_idx = WaterMaterialIdx;
			m_water_y = WheelWaterY;
		}

		if (Speed > EPS_L)
			WheelsInWater = true;

		// A physics contact with the water surface only exists while a wheel
		// crosses it, so a car driving in water would otherwise splash only
		// on entry. Keep spawning the wheel/water collision effect while the
		// wheel is submerged and either the car or the wheel is moving.
		const float WheelSurfaceSpeed = std::abs(Wheel.GetDriveAngleRate()) * Radius;
		if ((Speed > WaterParticleMinSpeed || WheelSurfaceSpeed > WaterParticleMinSpeed)
			&& Immersion > WaterParticleMinImmersion
			&& Device.dwTimeGlobal >= Wheel.WaterParticleTime)
		{
			Wheel.WaterParticleTime = Device.dwTimeGlobal + WaterParticleInterval + ::Random.randI(0, WaterParticleIntervalJitter);

			const float DistanceSqr = Device.vCameraPosition.distance_to_sqr(Center);
			if (Kinematics && DistanceSqr < _sqr(WaterParticleMaxDistance))
			{
				const u16 WheelMaterialIdx = Kinematics->LL_GetData(Wheel.bone_id).game_mtl_idx;
				if (WheelMaterialIdx < GMLib.GetMaterials().size())
				{
					SGameMtlPair* MaterialPair = GMLib.GetMaterialPair(WheelMaterialIdx, WaterMaterialIdx);
					if (MaterialPair && !MaterialPair->CollideParticles.empty())
					{
						Fvector Velocity;
						Element->get_LinearVel(Velocity);

						Fmatrix ParticleXform = Element->XFORM();
						if (Velocity.magnitude() > EPS_L)
							ParticleXform.k = Fvector(Velocity).normalize().invert();

						ParticleXform.c.set(Center.x, WheelWaterY, Center.z);

						const float EffectSpeed = std::max(Speed, WheelSurfaceSpeed);
						const float ParticleScale = 0.7f + 0.3f * std::min(EffectSpeed / 10.f, 1.f);
						ParticleXform.i.mul(ParticleScale);
						ParticleXform.j.mul(ParticleScale);
						ParticleXform.k.mul(ParticleScale);

						const shared_str& ParticleName = MaterialPair->CollideParticles[::Random.randI(0, MaterialPair->CollideParticles.size())];
						Level().ph_commander().add_call(new CPHOnesCondition(), new CCarParticlesPlayCall(ParticleXform, Velocity, *ParticleName));
					}
				}
			}
		}

		// The drag factor follows the submerged part of the wheel: 0 when it
		// only touches the surface, 1 when it is fully submerged.
		DragFactorSum += Immersion;

		Flotation = WaterMaterial->fFlotationFactor;
		if (const SSurfaceParams* Params = FindSurfaceParams(WaterMaterial))
		{
			if (Params->HasFlotation)
				Flotation = Params->Flotation;
		}
	}

	if (DragFactorSum <= 0.f)
		return;

	clamp(Flotation, 0.f, 1.f);
	const float Recip = 1.f - Flotation;
	const float Effect = 10000.f * Recip * Recip * DragFactorSum;
	float Drag = Speed * Effect;
	const float MaxDrag = Mass / step;
	if (Drag > MaxDrag)
		Drag = MaxDrag;

	Fvector Force;
	Force.mul(CarVelocity, -Drag);
	m_pPhysicsShell->applyForce(Force.x, Force.y, Force.z);
}

bool CCar::UsedAI_Locations()
{
	return					(FALSE);
}

u16 CCar::DriverAnimationType()
{
	return m_driver_anim_type;
}

void CCar::ReportPassengerAnimMissing(u16 Type, u16 Variant)
{
	// The torso cycles live in the actor animation set, so a type can be valid
	// for the car config and still be absent for the current actor visual.
	// Report it once per car instead of on every seat/pose refresh.
	if (m_passenger_anim_missing_reported)
		return;

	m_passenger_anim_missing_reported = true;
	Msg("! CCar [%s]: passenger_animation_type = %u, %u has no norm_torso_%u_idle_%u, using norm_torso_0_aim_0",
		cNameSect().c_str(), u32(Type), u32(Variant), u32(Type), u32(Variant));
}

void CCar::OnAfterExplosion()
{
	DropTrunkContents();
}

void CCar::OnBeforeExplosion()
{
	setEnabled(FALSE);
}

void CCar::CarExplode()
{
	if (OwnerActor() && rs_car_god)
		return;

	if(b_exploded) return;

	m_fuel = 0.f;
	StopExplosionTimer();

	for (auto& i_w : m_wheels_map)
	{
		// Both tire loops belong to the wheel and must die with the car. The
		// damaged loop is restarted from Play()/UpdateSounds() and would
		// otherwise outlive the explosion as an endless screech.
		if (i_w.second.tire_drive._p)
			i_w.second.tire_drive.destroy();
		if (i_w.second.tire_drive_damaged._p)
			i_w.second.tire_drive_damaged.destroy();
	}
	CPHSkeleton::SetNotNeedSave();
	for (CCarTurret* CWPB : m_car_weapons)
	{
		CWPB->Action(CCarTurret::eWpnActivate, 0);
	}
	m_lights.TurnOffLights();
	m_stoplights.TurnOffLights();
	m_indoorlights.TurnOffLights();
	m_enginelights.TurnOffLights();
	m_reverselights.TurnOffLights();
	b_exploded=true;
	SyncServerRuntimeState();
	b_event_drag_activated = false;
	CExplosive::GenExplodeEvent(Position(),Fvector().set(0.f,1.f,0.f));
	if(CPHDestroyable::CanDestroy())
		CPHDestroyable::Destroy(ID(),"physic_destroyable_object");

	// The engine is gone. Clear its runtime state before the sound object is
	// destroyed: SCarSound::Update() re-enters the drive state while
	// b_engine_on is still set and would restart the loops that Destroy()
	// just released.
	b_engine_on = false;
	b_starting = false;
	m_current_rpm = 0.f;
	m_restore_engine_effects_attempts = 0;

	StopExhausts();
	StopExhaustsNitro();
	m_car_sound->Destroy();
	m_damage_particles.Stop1(this);
	m_damage_particles.Stop2(this);
}

template <class T> IC void CCar::fill_wheel_vector(LPCSTR S,xr_vector<T>& type_wheels)
{
	IKinematics* pKinematics	=smart_cast<IKinematics*>(Visual());
	string64					S1;
	int count =					_GetItemCount(S);
	for (int i=0 ;i<count; ++i) 
	{
		_GetItem					(S,i,S1);

		u16 bone_id	=				pKinematics->LL_BoneID(S1);

		type_wheels.push_back		(T());
		T& twheel				= type_wheels.back();

		if (bone_map.find(bone_id) == bone_map.end())
		{
			bone_map.insert(std::make_pair(bone_id,physicsBone()));

			SWheel& wheel			=	(m_wheels_map.insert(std::make_pair(bone_id,SWheel(this)))).first->second;
			wheel.bone_id			=	bone_id;
			twheel.pwheel			=	&wheel;
			wheel						.Load(S1);
			twheel						.Load(S1);
		}
		else
		{
			twheel.pwheel			=	&(m_wheels_map.find(bone_id))->second;
			twheel						.Load(S1);
		}
	}
}

IC void CCar::fill_exhaust_vector(LPCSTR S,xr_vector<SExhaust>& exhausts)
{
	IKinematics* pKinematics	=smart_cast<IKinematics*>(Visual());
	string64					S1;
	int count =					_GetItemCount(S);
	for (int i=0 ;i<count; ++i) 
	{
		_GetItem					(S,i,S1);

		u16 bone_id	=				pKinematics->LL_BoneID(S1);

		exhausts.push_back		(SExhaust(this));
		SExhaust& exhaust				= exhausts.back();
		exhaust.bone_id						= bone_id;
		if (bone_map.find(bone_id) == bone_map.end())
			bone_map.insert(std::make_pair(bone_id,physicsBone()));
	}
}

IC void CCar::fill_doors_map(LPCSTR S,xr_map<u16,SDoor>& doors)
{
	IKinematics* pKinematics	=smart_cast<IKinematics*>(Visual());
	if (pKinematics == nullptr)
		return;

	string64					S1;
	int count =					_GetItemCount(S);
	for (int i=0 ;i<count; ++i) 
	{
		_GetItem					(S,i,S1);

		u16 bone_id	=				pKinematics->LL_BoneID(S1);
		if (bone_id == BI_NONE)
		{
			Msg("! CCar [%s]: door bone '%s' was not found in the visual", cNameSect_str(), S1);
			continue;
		}

		SDoor						door(this);
		door.bone_id=				bone_id;
		doors.insert				(std::make_pair(bone_id,door));
		if (bone_map.find(bone_id) == bone_map.end())
			bone_map.insert(std::make_pair(bone_id,physicsBone()));
	}
}

DLL_Pure *CCar::_construct			()
{
	inherited::_construct		();
	CScriptEntity::_construct	();
	CInventoryOwner::_construct		();
	return						(this);
}

ALife::_OBJECT_ID CCar::Initiator()
{
	if(g_Alive() && Owner())
	{
		return Owner()->ID();
	}
	else return ID()	;
}

float	CCar::RefWheelMaxSpeed()
{
	if (fabsf(m_current_gear_ratio) < EPS || m_gear_ratious.empty())
		return 0.f;

	if (!b_cvt_transmission)
		return m_max_rpm / m_current_gear_ratio;

	const size_t ReferenceGear = m_gear_ratious.size() > 2 ? 2 : m_gear_ratious.size() - 1;
	return ((m_max_rpm / m_current_gear_ratio) * fabsf(m_current_gear_ratio)) / m_gear_ratious[ReferenceGear][0];
}

float	CCar::RefWheelMaxSpeedByLastGear()
{
	if(m_gear_ratious.size())
		return m_max_rpm/m_gear_ratious[m_gear_ratious.size()-1][0];

	return 1.0f;
}

float	CCar::EngineBrakeTorque()
{
	if (m_power_rpm <= EPS || m_max_rpm <= EPS)
		return 0.f;

	const float Rpm = std::max(m_current_rpm, m_min_rpm);
	const float BrakeRpm = std::min(Rpm, m_max_rpm);
	const float BaseRpm = std::min(BrakeRpm, m_power_rpm);
	if (BaseRpm <= EPS)
		return 0.f;

	// Engine braking must not follow the drive-power falloff above
	// max_power_rpm. Grow linearly up to max_engine_rpm, then hold the torque
	// reached there.
	const float BaseTorque = Parabola(BaseRpm) / BaseRpm;
	const float RpmFactor = std::max(1.f, BrakeRpm / m_power_rpm);
	return BaseTorque * RpmFactor;
}

float	CCar:: EngineCurTorque()
{
	if (e_state_drive == neutral && b_engine_on)
		return EngineBrakeTorque();

	return m_current_rpm > EPS ? m_current_engine_power / m_current_rpm : 0.f;
}
float	CCar:: RefWheelCurTorque()
{
	return EngineCurTorque()*((m_current_gear_ratio<0.f) ? -m_current_gear_ratio : m_current_gear_ratio);
}
void CCar::GetRayExplosionSourcePos(Fvector &pos)
{
	random_point_in_object_box(pos,this);
}
void CCar::net_Relcase(CObject* O)
{
	// The owning actor can be released before the car (for example on save
	// reload). Drop the stale owner while its object is still alive.
	CGameObject* Object = O != nullptr ? O->cast_game_object() : nullptr;
	if (Object != nullptr && Object == Owner())
	{
		CHolderCustom::detach_Actor();
	}

	CExplosive::net_Relcase(O);
	inherited::net_Relcase(O);
	if(m_memory)
		m_memory->remove_links(O);
}

void CCar::ASCUpdate()
{
	for(u16 i=0;i<cAsCallsnum;++i)
	{
		EAsyncCalls c=EAsyncCalls(1<<i);
		if(async_calls.test(u16(c)))ASCUpdate(c);
	}

}

void CCar::ASCUpdate(EAsyncCalls c)
{
	async_calls.set(u16(c),FALSE);
	switch(c) {
	case ascSndTransmission:m_car_sound->TransmissionSwitch();break;
	case ascSndStall:
		// Same race as the exhaust stop: an immediate restart must not be
		// muted by the stop request from the previous engine state. A start
		// attempt that is still running owns the sound state now; stopping it
		// here would move the state out of sndStarting and leave b_starting
		// set forever when the attempt failed.
		if (!b_engine_on && !b_starting)
			m_car_sound->Stop();
		break;
	case ascExhoustStop:
		// A restart can happen before the deferred stop is processed. Do not
		// kill the exhausts that the new start has already launched.
		if (!b_engine_on)
			StopExhausts();
		break;
	default: NODEFAULT;
	}
}

void CCar::AscCall(EAsyncCalls c)
{
	async_calls.set(u16(c),TRUE);
}

bool CCar::CanRemoveObject()
{
	if (CExplosive::IsExploded())
	{
		// Fallback for the case when OnAfterExplosion is skipped before removal.
		DropTrunkContents();
	}

	return CExplosive::IsExploded()&&!CExplosive::IsSoundPlaying();
}

void		CCar::SetExplodeTime				(u32 et)	
{
	CDelayedActionFuse::Initialize(float(et)/1000.f,
		m_zero_health_explosion_timer ? 0.f : CDamagableItem::DamageLevelToHealth(2));
}
u32			CCar::ExplodeTime					()			
{
	if(CDelayedActionFuse::isInitialized())
				return u32(CDelayedActionFuse::Time())*1000;
	else return 0;
}

void CCar::Die(CObject* who)
{
	inherited::Die(who);
	if (m_zero_health_explosion_timer)
	{
		StartExplosionTimer();
	}
	else
	{
		CarExplode();
	}
}

Fvector	CCar::		ExitVelocity				()
{
	CPhysicsShell		*P=PPhysicsShell();
	if(!P||!P->isActive())return Fvector().set(0,0,0);
	CPhysicsElement *E=P->get_ElementByStoreOrder(0);
	Fvector v=ExitPosition();
	dBodyGetPointVel(E->get_body(),v.x,v.y,v.z,cast_fp(v));
	return v;
}

Fvector CCar::GetNearestPoint(const Fvector& Point) const
{
	Fbox Box = BoundingBox();
	if (!Box.is_valid())
		return Position();

	Fmatrix Inv;
	Inv.invert(XFORM());

	Fvector Local;
	Inv.transform_tiny(Local, Point);

	Fvector Closest = Local;
	clamp(Closest.x, Box.min.x, Box.max.x);
	clamp(Closest.y, Box.min.y, Box.max.y);
	clamp(Closest.z, Box.min.z, Box.max.z);

	Fvector World;
	XFORM().transform_tiny(World, Closest);
	return World;
}

void CCar::KillEngine()
{
	// The startup grace is handled by the hit entry points. This is the
	// last-resort engine stop and must not silently ignore a request.
	StopEngine();
}

void CCar::HitEngine(CObject* obj, float scale)
{
	// Do not let an anomaly or a physical hit kill the engine during the first
	// two seconds after startup. The physics impulse still applies, only the
	// engine damage waits.
	const bool EngineDamageAllowed = b_engine_on && !rs_car_god && !IsEngineStartupProtected();

	if (EngineDamageAllowed)
	{
		m_hit_engine_time = Device.dwTimeGlobal;
		m_current_engine_power -= m_current_engine_power/2.f;
		m_current_rpm -= m_current_rpm/3.f;
		if (m_current_rpm < m_min_rpm)
			KillEngine();
	}
	if (m_pPhysicsShell)
	{
		Fvector dir;
		dir.sub(Position(), obj->Position());
		if (!safe_normalize(dir)) return;
		m_pPhysicsShell->applyImpulse(dir, (1000.f +  0.25f * m_pPhysicsShell->getMass()) * scale);
	}
}
void CCar::SHeadlightHideaway::Switch(bool hideaways_up)
{
	joint->SetForceAndVelocity(force, hideaways_up ? velocity : -velocity, axis_num);
}

Fvector CCar::GetAvelAxes(u16 elem_id)
{
	CPhysicsElement *elem = m_pPhysicsShell->get_ElementByStoreOrder(elem_id);
	dVector3 tmp;
	dBodyVectorFromWorld(elem->get_body(),elem->get_body()->avel[0], elem->get_body()->avel[1], elem->get_body()->avel[2], tmp);
    return *(Fvector*)tmp;
}
Fvector CCar::GetLvelAxes(u16 elem_id)
{
	CPhysicsElement *elem = m_pPhysicsShell->get_ElementByStoreOrder(elem_id);
	dVector3 tmp;
    dBodyVectorFromWorld(elem->get_body(),elem->get_body()->lvel[0], elem->get_body()->lvel[1], elem->get_body()->lvel[2], tmp);
    return *(Fvector*)tmp;
}

void CCar::SetAvelAxes(u16 elem_id, Fvector avel)
{
	CPhysicsElement *elem = m_pPhysicsShell->get_ElementByStoreOrder(elem_id);
	dVector3 tmp;
	dBodyVectorToWorld(elem->get_body(),avel.x, avel.y, avel.z, tmp);
	dBodySetAngularVel(elem->get_body(), tmp[0], tmp[1], tmp[2]);
}

void CCar::SetLvelAxes(u16 elem_id, Fvector lvel)
{
	CPhysicsElement *elem = m_pPhysicsShell->get_ElementByStoreOrder(elem_id);
	dVector3 tmp;
	dBodyVectorToWorld(elem->get_body(),lvel.x, lvel.y, lvel.z, tmp);
	dBodySetLinearVel(elem->get_body(), tmp[0], tmp[1], tmp[2]);
}
