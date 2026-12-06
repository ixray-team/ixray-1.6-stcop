#include "StdAfx.h"
#include "../../PhysicsShellHolder.h"
#include "telekinetic_object.h"

#include "CharacterPhysicsSupport.h"
#include "../../../xrPhysics/PhysicsShell.h"
#include "../../../xrPhysics/MathUtils.h"
#include "WeaponMagazined.h"
#include "Grenade.h"
#include "Shell.h"
#include "HUDManager.h"
#include "WeaponMagazinedWGrenade.h"
#include "../../Level.h"
#include "poltergeist/poltergeist.h"
#include "../../xrEngine/xr_ioc_cmd.h"
#include "../../Inventory.h"
#include "../../ActorCondition.h"

namespace
{
	struct STelekineticImpact
	{
		static const char* ECS_Name() { return "STelekineticImpact"; }

		float novice_hit_factor;
		float stalker_hit_factor;
		float veteran_hit_factor;
		float master_hit_factor;
	};
}

void SCollisionHitCallback::call(IPhysicsShellHolder* ph_shell, float min_collision_speed, float max_collision_speed, float& collision_speed, float& health_loss, ICollisionDamageInfo* di)
{
	health_loss = 0.f;
	object->set_collision_hit_callback(nullptr);
}

STelekineticObject::STelekineticObject(const STelekineticObjectParams& tele_params) : params(tele_params)
{
	STelekineticObject::switch_state(ETelekineticState::TS_RAISE);
	this->params.target_height = params.object->Position().y + this->params.target_height;
}

STelekineticObject::~STelekineticObject()
{
	stop_object_particles();
}

void STelekineticObject::set_sound(const ref_sound& snd_hold, const ref_sound& snd_throw)
{
	sound_hold.clone(snd_hold, st_Effect, sg_SourceType);
	sound_throw.clone(snd_throw, st_Effect, sg_SourceType);
}

void STelekineticObject::set_particle(shared_str& particles_sect)
{
	particle_sect = particles_sect;
}

void STelekineticObject::start_object_particles()
{
	if (HasStartedParticles || !params.object || !particle_sect.size())
	{
		return;
	}

	TParticlesPlayer* Player = params.object->GetOrCreateComponent<TParticlesPlayer>();
	Player->StartParticles(particle_sect, Fvector().set(0.0f, 0.1f, 0.0f), params.object->ID());
	HasStartedParticles = true;
}

void STelekineticObject::stop_object_particles()
{
	if (!HasStartedParticles)
	{
		return;
	}

	HasStartedParticles = false;
	if (params.object)
	{
		if (TParticlesPlayer* Player = params.object->GetComponent<TParticlesPlayer>())
		{
			Player->StopParticles(particle_sect, BI_NONE, true);
		}
	}
}

void STelekineticObject::raise_update()
{
	if (check_height() || check_raise_time_out())
	{
		prepare_keep();
	}
	else if (params.rotate_object)
	{
		rotate();
	}
}

void STelekineticObject::keep_update()
{
	if (keep_time_elapsed())
	{
		release();
	}
}

void STelekineticObject::throw_update()
{
	if (throw_time_elapsed())
	{
		release();
	}
}

void STelekineticObject::update_state()
{
	switch (get_state())
	{
		case ETelekineticState::TS_RAISE:
			raise_update();
			break;

		case ETelekineticState::TS_KEEP:
			keep_update();
			break;

		case ETelekineticState::TS_THROW:
			throw_update();
			break;

		case ETelekineticState::TS_NONE:
			break;
	}
}

void STelekineticObject::collision_callback(bool& do_colide, bool bo1, dContact& c, SGameMtl* material_1, SGameMtl* material_2)
{
	dxGeomUserData* self = bo1 ? PHRetrieveGeomUserData(c.geom.g1) : PHRetrieveGeomUserData(c.geom.g2);
	dxGeomUserData* damage_receiver = bo1 ? PHRetrieveGeomUserData(c.geom.g2) : PHRetrieveGeomUserData(c.geom.g1);

	if (self == nullptr || self->ph_ref_object == nullptr)
	{
		return;
	}

	CPhysicsShellHolder* ph_self_object = smart_cast<CPhysicsShellHolder*>(self->ph_ref_object);
	if (ph_self_object == nullptr || ph_self_object->m_pPhysicsShell == nullptr)
	{
		return;
	}

	ph_self_object->m_pPhysicsShell->remove_ObjectContactCallback(collision_callback);
	const auto* impact = ph_self_object->GetComponent<STelekineticImpact>();
	if (impact == nullptr)
	{
		return;
	}
	const auto hit = *impact;
	ph_self_object->DestroyComponent<STelekineticImpact>();

	CPhysicsShellHolder* ph_damage_receiver = damage_receiver ? smart_cast<CPhysicsShellHolder*>(damage_receiver->ph_ref_object) : nullptr;
	if (ph_damage_receiver == nullptr)
	{
		return;
	}

	CEntityAlive* entity_alive = ph_damage_receiver->cast_entity_alive();
	if (entity_alive == nullptr)
	{
		return;
	}

	CActor* actor = ph_damage_receiver->cast_actor();
	CAI_Stalker* ai_stalker = ph_damage_receiver->cast_stalker();

	if (do_colide && (actor && !GodMode() || ai_stalker) && (entity_alive->g_Alive() && (!entity_alive->cast_creature() || !entity_alive->cast_creature()->invulnerable())))
	{
		Fvector linear_vel;
		ph_self_object->PHGetLinearVell(linear_vel);

		float health_loss = 0.f;

		if (actor)
		{
			switch (g_SingleGameDifficulty)
			{
				case egdNovice:
					health_loss = hit.novice_hit_factor;
					break;

				case egdStalker:
					health_loss = hit.stalker_hit_factor;
					break;

				case egdVeteran:
					health_loss = hit.veteran_hit_factor;
					break;

				case egdMaster:
					health_loss = hit.master_hit_factor;
					break;
			}
		}
		else if (ai_stalker)
		{
			health_loss = hit.stalker_hit_factor;
		}

		health_loss *= entity_alive->conditions().GetMaxHealth();

		// Для тестов оно пока что не под экстерналом
		if (!GodMode())
		{
			const float stamina = Actor()->conditions().GetPower();

			bool need_kick_animator = false;

			PIItem active_item = Actor()->inventory().ActiveItem();
			CCustomDevice* device = Actor()->GetDevice();

			if (stamina > health_loss)
			{
				Actor()->conditions().SetPower(stamina - health_loss);
			}
			else if (active_item != nullptr || device != nullptr)
			{
				if (::Random.randF(0.0f, 1.0f) < health_loss - stamina)
				{
					if (active_item != nullptr)
					{
						u16 slot = active_item->BaseSlot();
						if (!Actor()->inventory().SlotIsPersistent(slot) && !Actor()->inventory().Action(kDROP, CMD_STOP))
						{
							Actor()->g_PerformDrop();
							need_kick_animator = true;
						}
					}

					if (device != nullptr)
					{
						device->SetDropManual(TRUE);
						need_kick_animator = true;
					}
				}
			}
			else
			{
				need_kick_animator = true;
			}

			if (need_kick_animator && !Actor()->HudAnimator()->IsAnyAnimatorActive())
			{
				auto GetAngleCos = [&](const Fvector& v1, const Fvector& v2)
				{
					return v1.dotproduct(v2) / (v1.magnitude() * v2.magnitude());
				};

				Fvector object_pos = Fvector().set(self->last_pos);
				Fvector damage_receiver_pos = Fvector().set(damage_receiver->last_pos);

				Fvector hit_dir;
				hit_dir.sub(damage_receiver_pos, object_pos);
				hit_dir.normalize();

				bool is_actor_see_monster = GetAngleCos(hit_dir, Device.vCameraDirection) < 0.0f;

				Actor()->inventory().SetActiveSlot(NO_ACTIVE_SLOT);

				const shared_str& front_kick_animator = Actor()->m_sFrontKickAnimator;
				const shared_str& back_kick_animator = Actor()->m_sBackKickAnimator;

				if (hit_dir.dotproduct(Device.vCameraDirection) < 0.0f)
				{
					if (front_kick_animator.size() > 0)
					{
						Actor()->HudAnimator()->ItemAnimator()->StartAnimator(front_kick_animator);
					}
				}
				else
				{
					if (back_kick_animator.size() > 0)
					{
						Actor()->HudAnimator()->ItemAnimator()->StartAnimator(back_kick_animator);
					}
				}
			}
		}

		SHit HDS = 
		{
			health_loss,
			linear_vel.GetNormalizedCopy(),
			ph_self_object,
			entity_alive->character_physics_support()->movement()->ContactBone(),
			ph_self_object->Position(),
			0.f,
			ALife::EHitType::eHitTypeStrike,
			0.0f,
			false
		};

		NET_Packet l_P;
		HDS.GenHeader(GE_HIT, entity_alive->ID());
		HDS.whoID = ph_self_object->ID();
		HDS.weaponID = ph_self_object->ID();
		HDS.Write_Packet(l_P);

		CEntityAlive::u_EventSend(l_P);
	}
}

void STelekineticObject::switch_state(ETelekineticState new_state)
{
	u32 current_time = time();

	switch (new_state)
	{
		case ETelekineticState::TS_RAISE:
			time_raise_started = current_time;
			break;
		case ETelekineticState::TS_KEEP:
			time_keep_started = current_time;
			break;
		case ETelekineticState::TS_THROW:
			time_throw_started = current_time;
			stop_object_particles();
			break;
		case ETelekineticState::TS_NONE:
			stop_object_particles();
			break;
	}

	state = new_state;
}

void STelekineticObject::raise(float ph_step)
{
	if (!params.object || !params.object->m_pPhysicsShell || !params.object->m_pPhysicsShell->isActive())
	{
		return;
	}

	ph_step *= params.strength;

	Fvector dir;
	dir.set(0.f, 1.f, 0.f);
	dir.mul(params.strength * params.strength);
	dir.mul(ph_step);

	if (OnServer() || smart_cast<CShell*>(params.object))
	{
		params.object->m_pPhysicsShell->get_ElementByStoreOrder(0)->applyGravityAccel(dir);
	}

	update_hold_sound();
}

void STelekineticObject::prepare_keep()
{
	switch_state(ETelekineticState::TS_KEEP);
	time_keep_updated = 0;
}

bool STelekineticObject::keep_time_elapsed() const
{
	return time_keep_started + params.time_to_keep < Device.dwTimeGlobal;
}

bool STelekineticObject::throw_time_elapsed() const
{
	return time_throw_started + DELAY_AFTER_THROW < time();
}

void STelekineticObject::perform_keep_object(float ph_step)
{
	if (!params.object || !params.object->m_pPhysicsShell || !params.object->m_pPhysicsShell->isActive())
	{
		return;
	}

	Fvector dir;
	float current_height = params.object->Position().y;

	if (current_height >= params.target_height)
	{
		dir.set(0.f, -1.f, 0.f);
	}
	
	if (current_height <= params.target_height)
	{
		dir.set(0.f, 1.f, 0.f);
	}

	dir.mul(5.f);

	if (OnServer() || smart_cast<CShell*>(params.object))
	{
		params.object->m_pPhysicsShell->get_ElementByStoreOrder(0)->applyGravityAccel(dir);
	}

	time_keep_updated = Device.dwTimeGlobal;
	update_hold_sound();
}

void STelekineticObject::release()
{
	if (params.object && params.object->m_pPhysicsShell)
	{
		Fvector random_dir;
		random_dir.random_dir();
		random_dir.normalize();

		params.object->m_pPhysicsShell->set_ApplyByGravity(true);

		if (OnServer() || smart_cast<CShell*>(params.object))
		{
			params.object->m_pPhysicsShell->applyImpulseTrace(params.object->Position(), random_dir, params.object->m_pPhysicsShell->getMass() * 2.f);
		}
	}

	switch_state(ETelekineticState::TS_NONE);
}

void STelekineticObject::throw_object_time(const Fvector& target, float time)
{
	switch_state(ETelekineticState::TS_THROW);

	if (!params.object || !params.object->m_pPhysicsShell || !params.object->m_pPhysicsShell->isActive())
	{
		return;
	}

	// включить гравитацию
	params.object->m_pPhysicsShell->set_ApplyByGravity(true);

	Fvector transference;
	transference.sub(target, params.object->Position());
	TransferenceToThrowVel(transference, time, params.object->EffectiveGravity());

	// Aphile: хак, задаём new SCollisionHitCallback, чтобы физика не считала урон от столкновения, 
	// а все рассчёт проходили в кастомном collide_callback.
	if (!smart_cast<CShell*>(params.object))
	{
		if (params.object->cast_physics_object())
		{
			params.object->set_collision_hit_callback(new SCollisionHitCallback(params.object));
		}
		*params.object->GetOrCreateComponent<STelekineticImpact>() = {
			params.novice_difficulty_object_hit_factor,
			params.stalker_difficulty_object_hit_factor,
			params.veteran_difficulty_object_hit_factor,
			params.master_difficulty_object_hit_factor,
		};
		params.object->m_pPhysicsShell->remove_ObjectContactCallback(collision_callback);
		params.object->m_pPhysicsShell->add_ObjectContactCallback(collision_callback);
	}

	params.object->m_pPhysicsShell->applyImpulseTrace(params.object->Position(), transference, params.object->m_pPhysicsShell->getMass());

	if (sound_throw.handle() && sound_hold.is_playing())
	{
		sound_hold.stop();
		sound_throw.play_at_pos(params.object, params.object->Position());
	}
}

void STelekineticObject::throw_object(const Fvector& target, float power)
{
	switch_state(ETelekineticState::TS_THROW);

	if (!params.object || !params.object->m_pPhysicsShell || !params.object->m_pPhysicsShell->isActive())
	{
		return;
	}

	// вычислить направление
	Fvector dir;
	dir.sub(target, params.object->Position());
	dir.normalize();

	// включить гравитацию
	params.object->m_pPhysicsShell->set_ApplyByGravity(true);

	if (OnServer())
	{
		for (u32 i = 0; i < params.object->m_pPhysicsShell->get_ElementsNumber(); i++)
		{
			params.object->m_pPhysicsShell->get_ElementByStoreOrder(static_cast<u16>(i))->applyImpulse(dir, power * 20.f * params.object->m_pPhysicsShell->getMass() / params.object->m_pPhysicsShell->Elements().size());
		}
	}
}

bool STelekineticObject::check_height() const
{
	return params.object ? params.object->Position().y > params.target_height : true;
}

bool STelekineticObject::check_raise_time_out() const
{
	if (time_raise_started + RAISE_MAX_TIME < Device.dwTimeGlobal)
	{
		return true;
	}
	return false;
}

void STelekineticObject::enable() const
{
	if (params.object->m_pPhysicsShell)
	{
		params.object->m_pPhysicsShell->Enable();
	}
}

void STelekineticObject::rotate() const
{
	if (!params.object || !params.object->m_pPhysicsShell || !params.object->m_pPhysicsShell->isActive())
	{
		return;
	}

	Fvector dir;
	dir.random_dir();
	dir.normalize();

	if (OnServer() || smart_cast<CShell*>(params.object))
	{
		params.object->m_pPhysicsShell->applyImpulse(dir, 2.5f * params.object->m_pPhysicsShell->getMass());
	}
}

void STelekineticObject::update_hold_sound()
{
	if (sound_hold.handle())
	{
		return;
	}

	if (sound_hold.is_playing())
	{
		sound_hold.set_position(params.object->Position());
	}
	else
	{
		sound_hold.play_at_pos(params.object, params.object->Position());
	}
}

// -------------------- WEAPON CONTROLLER --------------------

STelekineticWeaponObject::STelekineticWeaponObject(const STelekineticWeaponParams& weapon_params, const STelekineticObjectParams& tele_params) : 
	STelekineticObject(tele_params), weapon_params(weapon_params), weapon(smart_cast<CWeaponMagazined*>(tele_params.object))
{
	STelekineticWeaponObject::switch_state(ETelekineticState::TS_RAISE);
	InitialConditionWithoutShotWear = weapon ? weapon->GetCondition() + weapon->GetFiringWear() : 1.0;
}

void STelekineticWeaponObject::setup_local_weapon_things()
{
	const CEntityAlive* enemy = weapon_params.telekinetic_enemy->get_enemy();

	if (enemy == nullptr)
	{
		return;
	}

	if (weapon == nullptr)
	{
		return;
	}

	if (IsGameTypeSingle() == false)
	{
		return;
	}
	
	backup_weapon_fire_mode = weapon->GetQueueSize();
	weapon->SetInitiator(weapon_params.telekinetic_enemy->get_self()->ID());
	// WEAPON_ININITE_QUEUE (-1) = auto, 1 = single, 2 = burst
	weapon->SetQueueSize(WEAPON_ININITE_QUEUE); // чтобы пистолетам задать режим стрельбы auto
}

void STelekineticWeaponObject::restore_global_weapon_things()
{
	if (weapon == nullptr)
	{
		return;
	}
	weapon->SetInitiator(-1);
	weapon->SetQueueSize(backup_weapon_fire_mode);
}

#ifdef DEBUG_DRAW
void STelekineticWeaponObject::debug_draw()
{
	const CEntityAlive* enemy_ = weapon_params.telekinetic_enemy->get_enemy();
	if (!enemy_)
	{
		return;
	}

	Fvector enemy_pos = enemy_->Position();
	Fvector enemy_dir = enemy_pos - weapon->Position();

	float distance_to_enemy = enemy_dir.magnitude();

	shared_str state_text;

	switch (get_state())
	{
		case ETelekineticState::TS_RAISE:
			state_text = shared_str().printf("Raising %d ms", time() - time_raise_started);
			break;

		case ETelekineticState::TS_KEEP:
			state_text = shared_str().printf("Keeping %d ms", time_keep_started + params.time_to_keep - time());
			break;

		case ETelekineticState::TS_THROW:
			state_text = shared_str().printf("Throw %d ms", time_throw_started + DELAY_AFTER_THROW - time());
			break;

		case ETelekineticState::TS_NONE:
			state_text = "NONE";
			break;
	}

	shared_str queue_type;

	switch (weapon->GetQueueSize())
	{
		case WEAPON_ININITE_QUEUE:
			queue_type = "AUTO";
			break;

		case 0:
			queue_type = "SINGLE";
			break;

		case 1:
			queue_type = "BURST";
			break;
	}

	shared_str time_to_shoot_end;

	switch (weapon->IsWorking())
	{
		case true:
		{
			u32 shot_interval = static_cast<u32>(weapon->getRPM() * 1000.f);
			u32 shot_time = weapon_next_phase_time - weapon_phase_start_time;
			u32 doing_shoots = shot_time / shot_interval;

			time_to_shoot_end = shared_str().printf("Time to shoot end: %u, doing %u shots", weapon_next_phase_time - time(), doing_shoots);
		}
		break;

		case false:
			time_to_shoot_end = shared_str().printf("Time to start shoot: %u", weapon_next_phase_time - time());
			break;
	}

	shared_str main_text = shared_str().printf(
		"Ammo %d/%d | Distance to enemy: %.2f m | State: %s | Weapon dispersion: %.3f | Queue type: %s | %s",
		weapon->GetAmmoElapsed(),
		weapon->GetAmmoMagSize(),
		distance_to_enemy,
		state_text.c_str(),
		weapon->getFireDispersionBase(),
		queue_type.c_str(),
		time_to_shoot_end.c_str()
	);

	HUD().world_prims.append_text3d(weapon->Position(), main_text);
	HUD().world_prims.append_line(weapon->get_LastFP(), Fvector().mad(weapon->get_LastFP(), weapon->get_LastFD(), weapon_params.telekinetic_enemy->get_tele_distance()), color_rgba(0, 255, 0, 255));
}
#endif

bool STelekineticWeaponObject::CanUseWeapon(const CWeaponMagazined& Weapon)
{
	const bool GrenadeMode = Weapon.IsGrenadeMode();
	const int ChamberAmmo = GrenadeMode ? 0 : Weapon.GetAmmoChamberElapsed();
	return !Weapon.IsMisfire() && Weapon.GetCurrentElapsed(GrenadeMode) + ChamberAmmo > 0;
}

void STelekineticWeaponObject::update_auto_aim(float ph_step)
{
	if (!CanUseWeapon(*weapon))
	{
		return;
	}

	const CEntityAlive* enemy = weapon_params.telekinetic_enemy->get_enemy();

	if (enemy == nullptr)
	{
		return;
	}

	Fvector pos = smart_cast<CGameObject*>(weapon_params.telekinetic_enemy)->Position();
	float current_distance = enemy->Position().distance_to_sqr(pos);
	float max_tele_work_distance = _sqr(weapon_params.telekinetic_enemy->get_tele_distance());

	if (current_distance > max_tele_work_distance)
	{
		return;
	}

	auto* const physics_shell = weapon->m_pPhysicsShell;
	if (!physics_shell || !physics_shell->isActive())
	{
		return;
	}

	float angular_speed = 0.f;
	switch (g_SingleGameDifficulty)
	{
		case egdNovice:
			angular_speed = weapon_params.novice_difficulty_angular_speed;
			break;

		case egdStalker:
			angular_speed = weapon_params.stalker_difficulty_angular_speed;
			break;

		case egdVeteran:
			angular_speed = weapon_params.veteran_difficulty_angular_speed;
			break;

		case egdMaster:
			angular_speed = weapon_params.master_difficulty_angular_speed;
			break;

		case egdCount:
		case egd_force_u32:
			angular_speed = 0.f;
			break;
	}

	Fmatrix physics_transform;
	physics_shell->GetGlobalTransformDynamic(&physics_transform);
	Fvector fire_point;
	physics_transform.transform_tiny(fire_point, weapon->vLoadedFirePoint);

	Fvector target_dir = enemy->Center() - fire_point;
	target_dir.normalize_safe();
	Fvector current_dir = physics_transform.k;
	current_dir.normalize_safe();

	Fvector rotation_axis;
	rotation_axis.crossproduct(current_dir, target_dir);
	const float sin = rotation_axis.magnitude();
	const float cos = current_dir.dotproduct(target_dir);
	if (sin > EPS_S)
	{
		rotation_axis.mul(1.f / sin);
	}
	else if (cos < 0.f)
	{
		const Fvector temp = fabsf(current_dir.x) < .9f ? Fvector().set(1.f, 0.f, 0.f) : Fvector().set(0.f, 1.f, 0.f);
		rotation_axis.crossproduct(current_dir, temp).normalize_safe();
	}
	else
	{
		physics_shell->set_AngularVel(rotation_axis.set(0.f, 0.f, 0.f));
		return;
	}

	const float angle = atan2f(sin, cos);
	const float speed = std::min(deg2rad(angular_speed), angle / ph_step);
	physics_shell->set_AngularVel(rotation_axis.mul(speed));
}

bool STelekineticWeaponObject::can_shoot()
{
	const CEntityAlive* enemy_ = weapon_params.telekinetic_enemy->get_enemy();

	if (enemy_ == nullptr)
	{
		return false;
	}

	if (!weapon || !CanUseWeapon(*weapon))
	{
		return false;
	}

	if (!enemy_->g_Alive())
	{
		return false;
	}

	switch (g_SingleGameDifficulty)
	{
		case egdNovice:
		{
			if (!is_enemy_tracing(weapon_params.novice_difficulty_error_angle))
			{
				return false;
			}
		}
		break;

		case egdStalker:
		{
			if (!is_enemy_tracing(weapon_params.stalker_difficulty_error_angle))
			{
				return false;
			}
		}
		break;

		case egdVeteran:
		{
			if (!is_enemy_tracing(weapon_params.veteran_difficulty_error_angle))
			{
				return false;
			}
		}
		break;

		case egdMaster:
		{
			if (!is_enemy_tracing(weapon_params.master_difficulty_error_angle))
			{
				return false;
			}
		}
		break;
	}
	return true;
}

void STelekineticWeaponObject::try_shoot()
{
	if (u32 now = time(); now >= weapon_next_phase_time)
	{
		u32 shot_interval = static_cast<u32>(weapon->getRPM() * 1000.f);
		u32 mag_size_third = weapon->GetAmmoMagSize() / 3;
		mag_size_third = std::max(2u, mag_size_third);

		if (weapon->IsWorking())
		{
			const auto [min, max] = std::minmax(weapon_params.cooldown_min, weapon_params.cooldown_max);
			const u32 cooldown = min + static_cast<u32>(std::round(static_cast<double>(max - min) * Random.randF()));
			weapon_end_shooting(now + cooldown);
		}
		else
		{
			if (weapon->IsGrenadeMode())
			{
				weapon->cast_weapon_magazined_w_grenade()->state_Fire(Device.fTimeDelta);
				weapon_end_shooting();
				return;
			}
			u32 do_shots = Random.randI(1, mag_size_third);
			u32 end_shoot_time = time() + shot_interval * do_shots;
			weapon_start_shooting(end_shoot_time);
		}
	}
}

void STelekineticWeaponObject::weapon_start_shooting(u32 shoot_time)
{
	weapon_next_phase_time = shoot_time;
	weapon_phase_start_time = time();
	weapon->FireStart();
}

void STelekineticWeaponObject::weapon_end_shooting(u32 pause_time)
{
	weapon_phase_start_time = time();
	weapon_next_phase_time = pause_time;
	weapon->FireEnd();
}

bool STelekineticWeaponObject::is_enemy_tracing(float threshold)
{
	CEntityAlive* enemy = weapon_params.telekinetic_enemy->get_enemy();

	if (enemy == nullptr)
	{
		return false;
	}

	const Fvector& fire_pos = weapon->get_LastFP(true);

	Fvector dir_to_enemy;
	dir_to_enemy.sub(enemy->Center(), fire_pos);
	float dist = fire_pos.distance_to(enemy->Center());
	dir_to_enemy.normalize();
	collide::rq_result rq_result;
	Level().ObjectSpace.RayPick(
		fire_pos,
		dir_to_enemy,
		dist,
		collide::rqtBoth,
		rq_result,
		weapon
	);

	float dot = weapon->get_LastFD().dotproduct(dir_to_enemy);
	return rq_result.O == enemy && dot >= cosf(deg2rad(threshold));
}

void STelekineticWeaponObject::raise(float ph_step)
{
	inherited::raise(ph_step);
	if (weapon_params.AimWhileRaising)
	{
		update_auto_aim(ph_step);
	}
}

void STelekineticWeaponObject::perform_keep_object(float ph_step)
{
	inherited::perform_keep_object(ph_step);

	const double ConditionWithoutShotWear = weapon->GetCondition() + weapon->GetFiringWear();
	if (ConditionWithoutShotWear + EPS_S < InitialConditionWithoutShotWear)
	{
		release();
		return;
	}

	update_auto_aim(ph_step);

	if (!can_shoot())
	{
		weapon->FireEnd();
		return;
	}
	try_shoot();
}

bool STelekineticWeaponObject::can_be_thrown()
{
	return !CanUseWeapon(*weapon);
}

void STelekineticWeaponObject::release()
{
	inherited::release();
	weapon_end_shooting();
}

void STelekineticWeaponObject::switch_state(ETelekineticState new_state)
{
	inherited::switch_state(new_state);

	if (state == ETelekineticState::TS_RAISE)
	{
		weapon->SetCanTake(true);
		setup_local_weapon_things();
	}

	if (state == ETelekineticState::TS_THROW || new_state == ETelekineticState::TS_NONE)
	{
		weapon_end_shooting();
		restore_global_weapon_things();
	}
}

// -------------------- GRENADE CONTROLLER --------------------

STelekineticGrenadeObject::STelekineticGrenadeObject(ITelekineticEnemy* tele_enemy, const STelekineticObjectParams& tele_params) : 
	STelekineticObject(tele_params), telekinetic_enemy(tele_enemy), grenade(smart_cast<CGrenade*>(tele_params.object))
{
	STelekineticGrenadeObject::switch_state(ETelekineticState::TS_RAISE);
}

#ifdef DEBUG_DRAW
void STelekineticGrenadeObject::debug_draw()
{
	shared_str state_text;

	switch (get_state())
	{
		case ETelekineticState::TS_RAISE:
			state_text = shared_str().printf("Raising %d ms", time() - time_raise_started);
			break;

		case ETelekineticState::TS_KEEP:
			state_text = shared_str().printf("Keeping %d ms", time_keep_started + params.time_to_keep - time());
			break;

		case ETelekineticState::TS_THROW:
			state_text = shared_str().printf("Throw %d ms", time_throw_started + DELAY_AFTER_THROW - time());
			break;

		case ETelekineticState::TS_NONE:
			state_text = "NONE";
			break;
	}

	HUD().world_prims.append_text3d(grenade->Position(), state_text);
}
#endif

void STelekineticGrenadeObject::switch_state(ETelekineticState new_state)
{
	inherited::switch_state(new_state);
}

void STelekineticGrenadeObject::perform_keep_object(float ph_step)
{
	inherited::perform_keep_object(ph_step);

	const CEntityAlive* enemy = telekinetic_enemy->get_enemy();

	if (enemy == nullptr)
	{
		return;
	}

	if (grenade->destroy_time() == grenade_initial_time)
	{
		grenade->State(CGrenade::eThrowStart);
		grenade->set_destroy_time(time_to_explode);
	}
}

bool STelekineticGrenadeObject::can_be_thrown()
{
	u32 now = time();
	u32 explode_global_time = grenade->destroy_time();

	u32 activation_time = explode_global_time - time_to_explode;
	u32 elapsed_since_activation = now - activation_time;

	return elapsed_since_activation > throw_threshold;
}

bool STelekineticGrenadeObject::can_be_picked_up()
{
	if (grenade->destroy_time() != grenade_initial_time)
	{
		return false;
	}

	return true;
}
