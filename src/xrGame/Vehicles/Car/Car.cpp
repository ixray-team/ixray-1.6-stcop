#include "StdAfx.h"
#include "pch_script.h"
#include "ParticlesObject.h"
#include "../xrEngine/Rain.h"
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
#include "Vehicles/Car/Car.h"
#include "Vehicles/Car/CarUI3DManager.h"
#include "CameraRig.h"
#include "../Include/xrRender/RenderVisual.h"
#include "damage_manager.h"
#include "AnomalyZone.h"
#include "HUDManager.h"
#include "cameralook.h"
#include "CameraFirstEye.h"
#include "Actor.h"
#include "actor_memory.h"
#include "ActorEffector.h"
#include "CustomOutfit.h"
#include "player_hud.h"
#include "math.h"
#include "script_entity_action.h"
#include "Inventory.h"
#include "InventoryWeaponSlotLayout.h"
#include "Weapon.h"
#include "xrServer_Objects_ALife_Items.h"
#include "Level.h"
#include "xrMessages.h"
#include "ui/UIMainIngameWnd.h"
#include "Vehicles/Car/CarWeapon.h"
#include "game_object_space.h"
#include "../xrEngine/GameMtlLib.h"
#include "../xrEngine/Render.h"
#include "../xrPhysics/ODE/PHActivationShape.h"
#include "../xrPhysics/IActivationShape.h"
#include "../xrPhysics/PHCollideValidator.h"
#include "CharacterPhysicsSupport.h"
#include "physics_game.h"
#include "PHMovementControl.h"
#include "../xrPhysics/PhysicsCommon.h"
#include "ai/monsters/basemonster/base_monster.h"
#include "ai/stalker/ai_stalker.h"
#include "stalker_movement_manager_smart_cover.h"
#include "ai/monsters/control_movement_base.h"
#include "ai/monsters/monster_velocity_space.h"
#include "Vehicles/Car/car_memory.h"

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
#include "../xrCore/CharConv.h"
#include <algorithm>
#include <cmath>
#include <limits>
collide::rq_result GetPickResult(Fvector pos, Fvector dir, float range, CObject* ignore);

bool rs_car_info = false;
bool rs_car_auto_transmission = true;
#ifdef DEBUG_DRAW
bool rs_car_anti_gravity = true;
#endif
#ifndef MASTER_GOLD
float g_CarParticlesParentMotion = 0.8f;
#endif

float GetCarParticleParentMotion()
{
#ifndef MASTER_GOLD
	return g_CarParticlesParentMotion;
#else
	return 0.8f;
#endif
}

namespace
{
	// SoC and CoP/CS have different actor skeletons; their car animation OMFs
	// are not interchangeable. SoC reads a dedicated config key.
	bool IsSocGame()
	{
		return pSettings != nullptr && pSettings->section_exist("script")
			&& pSettings->line_exist("script", "current_server_entity_version") && pSettings->r_u16("script", "current_server_entity_version") == 7;
	}

	CCarDriverLegs::EMode ToDriverLegsMode(CCar::EDriverFirstPersonLegs Mode)
	{
		switch (Mode)
		{
		case CCar::EDriverFirstPersonLegs::None:
			return CCarDriverLegs::EMode::None;
		case CCar::EDriverFirstPersonLegs::On:
			return CCarDriverLegs::EMode::On;
		case CCar::EDriverFirstPersonLegs::Auto:
		default:
			return CCarDriverLegs::EMode::Auto;
		}
	}

	constexpr const char* DefaultExhaustParticles = "vehiclefx\\exhaust_1";
	constexpr float WetRoadMinFrictionLoss = 0.02f;
	constexpr float ReturnBoneAngleEpsilon = 0.001f;
	// Minimum wheel-over-car speed difference for the low-speed slip state. Solver noise alone must not set buxe while the wheel rolls with the car.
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
	// Prefix for the client-side car runtime state; an old save starts with the fuel float instead, which cannot collide with this value.
	constexpr u32 CarRuntimeStateMagic = 0x43415253; // "CARS"
	// Prefix for the optional camera/turret tail of the client-side state. It
	// keeps saves made before this tail, and the script binder data that
	// follows the car state, from being mistaken for camera fields.
	constexpr u32 CarCameraStateMagic = 0x43414D53; // "CAMS"
	// Prefix for the optional occupied-seat tail that follows the camera tail.
	constexpr u32 CarSeatStateMagic = 0x43415354; // "CAST"

	constexpr float StartBrakeOppositeSpeed = 0.5f / 3.6f;

	xr_token DriverAnimationSetToken[] =
	{
		{ "new", 0 },
		{ "old", 1 },
		{ nullptr, 0 }
	};

	xr_token PersonalWeaponPolicyToken[] =
	{
		{ "none", int(CCar::EPersonalWeaponPolicy::None) },
		{ "passenger", int(CCar::EPersonalWeaponPolicy::Passenger) },
		{ "passenger_and_driver", int(CCar::EPersonalWeaponPolicy::PassengerAndDriver) },
		{ nullptr, 0 }
	};

	xr_token PersonalWeaponClassToken[] =
	{
		{ "pistol", int(CCar::EPersonalWeaponClass::Pistol) },
		{ "firearm", int(CCar::EPersonalWeaponClass::Firearm) },
		{ "all", int(CCar::EPersonalWeaponClass::All) },
		{ nullptr, 0 }
	};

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

		PROF_EVENT("Car.ParticleEffectExists");
		return g_pGamePersistent->pEnvironment->m_pRender->particles_systems_library().HasParticle(Name);
	}
}

ALife::_OBJECT_ID CCar::s_PendingUserDataReload = ALife::INVALID_OBJECT_ID;

void CCar::RequestUserDataReload(ALife::_OBJECT_ID objectId)
{
	s_PendingUserDataReload = objectId;
}

CCar::CCar()
{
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

	camera[EctFiveCam] = nullptr;
	if constexpr (FifthCameraEnabled)
	{
		camera[EctFiveCam] = new CCameraFirstEye(this);
		camera[EctFiveCam]->tag = EctFiveCam;
		camera[EctFiveCam]->Load("car_free_cam");
	}

	OnCameraChange(EctFirstCam);

	m_exhaust_particles = DefaultExhaustParticles;
	renderable.pROS_IgnoreFoliage = true;
	m_car_sound = new SCarSound(this);
	inventory().SetSlotsUseful(false);

	m_dwAttachTime = Device.dwTimeGlobal;
	m_camera_last_mmove_time = Device.dwTimeGlobal + 3000;
#ifdef DEBUG
	InitDebug();
#endif
}

CCar::~CCar(void)
{
	if (CLevel* LevelPtr = TryLevel(); LevelPtr != nullptr && LevelPtr->CarUI3DManager != nullptr)
	{
		LevelPtr->CarUI3DManager->UnregisterCar(this);
	}
	UI3D.Unload();

	UnmountDetector(true);

	for (int i = 0; i < EctMaxCam; ++i)
	{
		xr_delete(camera[i]);
	}

	xr_delete(m_car_sound);

	ClearExhausts();
	ClearCarWeapons();

	xr_delete(m_memory);
}

void CCar::reinit()
{
	CEntity::reinit();
	CScriptEntity::reinit();
	CInventoryOwner::reinit();
	if (m_memory)
	{
		m_memory->reinit();
	}
}

void CCar::reload(const char* section)
{
	CEntity::reload(section);
	CInventoryOwner::reload(section);

	if (m_memory)
	{
		m_memory->reload(section);
	}

	LoadFuelDefinitions(section);
	RepairAmount = pSettings->read_if_exists<float>(section, "repair_amount", 0.2f);

	clamp(RepairAmount, 0.f, 1.f);
	RepairItem = pSettings->read_if_exists<str_c>(section, "repair_item", "");
	inventory().SetMaxWeight(pSettings->read_if_exists<float>(section, "trunk_capacity", 1000.f));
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

	// The legacy client-data packet is the active save path (advanced serialization is off), so the camera view has to live here as well as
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
	SaveBodyDents(output_packet);
	BulletGlass.Save(output_packet);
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

	const intptr_t CameraStart = input_packet.tell();
	if (HasRuntimeState && input_packet.elapsed() >= intptr_t(sizeof(u32) + sizeof(u8) + sizeof(u8)) && input_packet.r_u32() == CarCameraStateMagic)
	{
		const u8 CameraView = input_packet.r_u8();
		const u8 ActiveTurret = input_packet.r_u8();

		if (CameraView < EctMaxCam)
		{
			saved_camera = NormalizeCameraView(ECarCamType(CameraView));
			m_pending_camera_view = true;
		}

		// Turrets are created later in SpawnInitPhysics, so the index can only be validated and applied once the driver is attached.
		if (ActiveTurret != u8(-1))
		{
			m_pending_turret_index = ActiveTurret;
		}
	}
	else
	{
		input_packet.seek(CameraStart);
	}

	const intptr_t SeatStart = input_packet.tell();
	if (HasRuntimeState && input_packet.elapsed() >= intptr_t(sizeof(u32) + sizeof(u8)) && input_packet.r_u32() == CarSeatStateMagic)
	{
		const u8 SavedSeat = input_packet.r_u8();
		m_pending_seat = s16(SavedSeat) - 1;
		LoadBodyDents(input_packet);
		BulletGlass.Load(input_packet);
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

		SerializeBodyDents(Object);
		BulletGlass.Serialize(Object);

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

void CCar::cb_Steer(CBoneInstance* B)
{
	CCar* C = static_cast<CCar*>(B->callback_param());
	Fmatrix m;

	m.rotateZ(C->VisualSteerAngle);
	B->mTransform.mulB_43(m);
}

float rs_car_steer_factor = 1.f;
bool rs_car_god = false;
void CCar::cb_Steer_factor(CBoneInstance* B)
{
	VERIFY2(fsimilar(DET(B->mTransform),1.f,DET_CHECK_EPS),"Bones receive returns 0 matrix");
	CCar*	C			= static_cast<CCar*>(B->callback_param());
	Fmatrix m;

	m.rotateZ(C->VisualSteerAngle * C->m_steer_factor * rs_car_steer_factor);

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
		if(std::abs(left_transform.c.y) > C->pcar->Radius()) return;
		if(std::abs(right_transform.c.y) > C->pcar->Radius()) return;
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
			m.rotateZ(C->VisualSteerAngle * C->steer_factor);

			B->mTransform.mulB_43(m);
		}
		if (C->move)
		{
			if (wheel_bone_id == BI_NONE || wheel_bone_id >= pKinematics->LL_BoneCount()) return;

			Fmatrix wheel_transform = pKinematics->LL_GetTransform(wheel_bone_id);
			if(std::abs(wheel_transform.c.y) > C->pcar->Radius()) return;

			float height = wheel_transform.c.y + C->suspension_offset;
			B->mTransform.c.y = height;
		}
	}

}

void CCar::Load(const char* section)
{
	inherited::Load(section);
	BulletVisualCollision = pSettings->read_if_exists<bool>(section, "bullet_visual_collision", false);
	BulletGlassDurability = pSettings->read_if_exists<float>(section, "bullet_glass_durability", 0.f);
	BodyDeformationFactor = pSettings->read_if_exists<float>(section, "body_deformation_factor", 0.f);
	if (!std::isfinite(BodyDeformationFactor) || BodyDeformationFactor < 0.f)
	{
		BodyDeformationFactor = 0.f;
	}
	if (BodyDeformationFactor > 0.f)
	{
		const auto ReadDentSetting = [section](const char* Key, float Default, float Minimum, float Maximum)
		{
			const float Value = pSettings->read_if_exists<float>(section, Key, Default);
			return std::isfinite(Value) ? std::clamp(Value, Minimum, Maximum) : Default;
		};
		BodyDeformationLightLimit = ReadDentSetting("body_deformation_light_limit", 0.f, 0.f, flt_max);
		const float LightRadius = ReadDentSetting("body_deformation_light_radius", 0.f, 0.f, flt_max);
		BodyDeformationLightRadius = LightRadius > 0.f ? LightRadius : IKinematics::BodyDentLight::DefaultRadius;
		DentSettings.GlassLimit = ReadDentSetting("body_deformation_glass_limit", 0.f, 0.f, flt_max);
		DentSettings.MaxOffset = ReadDentSetting("body_deformation_max_offset", 0.f, 0.f, flt_max);
		DentSettings.RadiusFactor = ReadDentSetting("body_deformation_radius_factor", 1.f, 0.1f, 4.f);
		DentSettings.Randomness = ReadDentSetting("body_deformation_randomness", 0.f, 0.f, IKinematics::BodyDentSettings::MaxRandomness);
		DentSettings.Bulge = ReadDentSetting("body_deformation_bulge", 0.f, 0.f, IKinematics::BodyDentSettings::MaxBulge);
		DentSettings.Spread = ReadDentSetting("body_deformation_spread", 0.f, 0.f, IKinematics::BodyDentSettings::MaxSpread);
	}
	SpatialComponent->type |= ESPATIAL_TYPE::VISIBLEFORAI;
	SpatialComponent->type |= ESPATIAL_TYPE::REACTTOSOUND;

	inventory().m_pOwner = this;
	CInventoryOwner::Load(section);
}

namespace
{
	// The ini can shift a bone without editing the OGF. CBoneData is shared by
	// the base model and every instance of it, so the offsets must always be
	// applied to the values stored in the OGF: adding them to the live data
	// would accumulate once per spawn and once per rs_car_reload respawn.
	struct SBoneBindDefault
	{
		Fmatrix		BindTransform;
		SBoneShape	Shape;
		Fvector		CenterOfMass;
		float		Mass = 0.f;

		void Capture(const CBoneData& Data)
		{
			BindTransform = Data.bind_transform;
			Shape = Data.shape;
			CenterOfMass.set(Data.center_of_mass);
			Mass = Data.mass;
		}

		void ApplyTo(CBoneData& Data) const
		{
			Data.bind_transform = BindTransform;
			Data.shape = Shape;
			Data.center_of_mass.set(CenterOfMass);
			Data.mass = Mass;
		}
	};

	// Keyed by the visual name: all clones of one OGF share the same bone data.
	const xr_vector<SBoneBindDefault>& GetBoneBindDefaults(IKinematics* K)
	{
		// Filled on the first spawn, while the bone data is still pristine.
		static xr_hash_map<shared_str, xr_vector<SBoneBindDefault>> Cache;
		xr_vector<SBoneBindDefault>& Defaults = Cache[K->getDebugName()];
		const u16 Count = K->LL_BoneCount();
		if (Defaults.size() != Count)
		{
			Defaults.resize(Count);
			for (u16 BoneID = 0; BoneID < Count; ++BoneID)
			{
				Defaults[BoneID].Capture(K->LL_GetData(BoneID));
			}
		}
		return Defaults;
	}
}

void CCar::ApplyBindPositionAdd(IKinematics* K, const xr_vector<Fmatrix>& BindGlobals, u16 BoneID, const Fvector& Offset)
{
	if (!K || BoneID == BI_NONE)
		return;

	CBoneData& Bone = K->LL_GetData(BoneID);
	Fvector ParentOffset = Offset;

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
	{
		return;
	}

	CBoneData& Bone = K->LL_GetData(BoneID);
	const Fvector LastC = Bone.bind_transform.c;

	Fmatrix rX;
	rX.rotateX(Angles.x);
	Bone.bind_transform.mulB_43(rX);
	Fmatrix rY;
	rY.rotateY(Angles.y);
	Bone.bind_transform.mulB_43(rY);
	Fmatrix rZ;
	rZ.rotateZ(Angles.z);
	Bone.bind_transform.mulB_43(rZ);

	Bone.bind_transform.c.set(LastC);
}

void CCar::ApplyBoneBindOverrides(IKinematics* K, CInifile* Ini)
{
	if (Ini == nullptr)
		return;

	// Restore the bind pose from the OGF before applying this car's overrides.
	// The live data was already shifted by the previous spawn of the shared
	// model, and the offsets are additive.
	const xr_vector<SBoneBindDefault>& Defaults = GetBoneBindDefaults(K);
	for (u16 BoneID = 0; BoneID < K->LL_BoneCount(); ++BoneID)
	{
		Defaults[BoneID].ApplyTo(K->LL_GetData(BoneID));
	}

	xr_vector<Fmatrix> BindGlobals;
	K->LL_GetBindTransform(BindGlobals);

	for (auto& Bone : *K->LL_Bones())
	{
		const char* Section = Bone.first.c_str();
		if (!Ini->section_exist(Section))
			continue;

		auto Has = [Ini, Section](const char* Key) { return Ini->line_exist(Section, Key); };
		auto Vec = [Ini, Section](const char* Key) { return Ini->r_fvector3(Section, Key); };
		auto Float = [Ini, Section](const char* Key) { return Ini->r_float(Section, Key); };
		auto SetVec = [&](const char* Key, Fvector& Value) { if (Has(Key)) Value.set(Vec(Key)); };
		auto AddVec = [&](const char* Key, Fvector& Value) { if (Has(Key)) Value.add(Vec(Key)); };
		auto SetFloat = [&](const char* Key, float& Value) { if (Has(Key)) Value = Float(Key); };
		auto AddFloat = [&](const char* Key, float& Value) { if (Has(Key)) Value += Float(Key); };

		CBoneData& Data = K->LL_GetData(Bone.second);
		if (Has("bind_direction"))
		{
			const Fvector Position = Data.bind_transform.c;
			Data.bind_transform.setXYZ(Vec("bind_direction"));
			Data.bind_transform.c.set(Position);
		}
		if (Has("bind_direction_add"))
			ApplyBindDirectionAdd(K, Bone.second, Vec("bind_direction_add"));

		SetVec("bind_position", Data.bind_transform.c);
		if (Has("bind_position_add"))
			ApplyBindPositionAdd(K, BindGlobals, Bone.second, Vec("bind_position_add"));

		SetVec("bind_mass_pos", Data.center_of_mass);
		AddVec("bind_mass_pos_add", Data.center_of_mass);
		SetFloat("bind_mass", Data.mass);
		AddFloat("bind_mass_add", Data.mass);

		if (Has("bind_shape_type"))
			Data.shape.type = SBoneShape::EShapeType(Ini->r_u16(Section, "bind_shape_type"));

		switch (Data.shape.type)
		{
			case SBoneShape::stBox:
			{
				Fobb& Box = Data.shape.box;
				SetVec("bind_shape_box_size", Box.m_halfsize);
				AddVec("bind_shape_box_size_add", Box.m_halfsize);
				if (Has("bind_shape_box_scale"))
					Box.m_halfsize.mul(Float("bind_shape_box_scale"));
				SetVec("bind_shape_box_pos", Box.m_translate);
				AddVec("bind_shape_box_pos_add", Box.m_translate);

				auto RotateBox = [&Box](auto&& Rotate)
				{
					Fmatrix Rotation;
					Rotation.i = Box.m_rotate.i;
					Rotation.j = Box.m_rotate.j;
					Rotation.k = Box.m_rotate.k;
					Rotate(Rotation);
					Box.m_rotate.i = Rotation.i;
					Box.m_rotate.j = Rotation.j;
					Box.m_rotate.k = Rotation.k;
				};
				if (Has("bind_shape_box_dir"))
				{
					const Fvector Angles = Vec("bind_shape_box_dir");
					RotateBox([&Angles](Fmatrix& Rotation) { Rotation.setXYZ(Angles); });
				}
				if (Has("bind_shape_box_dir_add"))
				{
					const Fvector Angles = Vec("bind_shape_box_dir_add");
					RotateBox([&Angles](Fmatrix& Rotation)
					{
						Rotation.rotateX(Angles.x);
						Rotation.rotateY(Angles.y);
						Rotation.rotateZ(Angles.z);
					});
				}
				break;
			}
			case SBoneShape::stSphere:
			{
				Fsphere& Sphere = Data.shape.sphere;
				SetFloat("bind_shape_sphere_radius", Sphere.R);
				AddFloat("bind_shape_sphere_radius_add", Sphere.R);
				SetVec("bind_shape_sphere_pos", Sphere.P);
				AddVec("bind_shape_sphere_pos_add", Sphere.P);
				break;
			}
			case SBoneShape::stCylinder:
			{
				Fcylinder& Cylinder = Data.shape.cylinder;
				SetFloat("bind_shape_cylinder_radius", Cylinder.m_radius);
				AddFloat("bind_shape_cylinder_radius_add", Cylinder.m_radius);
				SetFloat("bind_shape_cylinder_height", Cylinder.m_height);
				AddFloat("bind_shape_cylinder_height_add", Cylinder.m_height);
				SetVec("bind_shape_cylinder_pos", Cylinder.m_center);
				AddVec("bind_shape_cylinder_pos_add", Cylinder.m_center);
				SetVec("bind_shape_cylinder_dir", Cylinder.m_direction);
				AddVec("bind_shape_cylinder_dir_add", Cylinder.m_direction);
				break;
			}
			default:
				break;
		}
	}
}

#ifdef IXRAY_TRACE
void CarTraceStats::Register(u16 Id)
{
	Cars.push_back({ Id });
}

void CarTraceStats::Unregister(u16 Id)
{
	std::erase_if(Cars, [Id](const Entry& Item) { return Item.Id == Id; });
}

void CarTraceStats::Publish(CLevel& Owner)
{
	if (!g_TraceRecorder.HasChannel(Trace::ChannelCpu))
	{
		Recording = false;
		return;
	}

	CTraceScope Scope("Car.Counters");
	u32 Total = 0;
	u32 Awake = 0;
	u32 Sleeping = 0;
	u32 Wheels = 0;
	u32 Wakes = 0;
	u32 Sleeps = 0;
	for (Entry& Item : Cars)
	{
		CObject* Object = Owner.Objects.net_Find(Item.Id);
		CCar* Car = Object ? Object->cast_car() : nullptr;
		if (!Car || Car->getDestroy())
		{
			Item.Previous = State::Unknown;
			continue;
		}

		++Total;
		auto* Shell = Car->m_pPhysicsShell;
		if (!Shell || !Shell->isActive())
		{
			Item.Previous = State::Unknown;
			continue;
		}

		const bool Enabled = Shell->isEnabled();
		Awake += Enabled;
		Sleeping += !Enabled;
		if (Recording)
		{
			Wakes += Enabled && Item.Previous == State::Sleeping;
			Sleeps += !Enabled && Item.Previous == State::Awake;
		}
		Item.Previous = Enabled ? State::Awake : State::Sleeping;
		for (const auto& Pair : Car->m_wheels_map)
		{
			auto* Joint = Pair.second.inited ? Pair.second.joint : nullptr;
			auto* Element = Joint && Joint->bActive ? Joint->PSecond_element() : nullptr;
			Wheels += Element && Element->isActive() && Element->HasBody() && Element->isEnabled();
		}
	}

	// Discard partial intervals at capture start. Spawn and removal are not sleep transitions.
	const auto Take = [this](xr_atomic_u32& Counter)
	{
		const u32 Value = Counter.exchange(0, std::memory_order_relaxed);
		return Recording ? Value : 0u;
	};
	const u32 Body = Take(BodyContacts);
	const u32 Wheel = Take(WheelContacts);
	const u32 SleepingUpdates = Take(SleepingWheelUpdates);
	const u32 Rays = Take(WaterRays);
	const u32 Boxes = Take(WaterBoxes);
	const u32 StaticRays = Rays + Take(OtherRays);
	const u32 StaticBoxes = Boxes + Take(OtherBoxes);
	string1024 Text;
	xr_sprintf(Text, "frame=%u viewer=%u cars=%u activeShells=%u awake=%u sleeping=%u activeWheels=%u wakes=%u sleeps=%u "
		"physicsUpdates=%u sleepingWheelUpdates=%u contacts=%u bodyContacts=%u wheelContacts=%u staticQueries=%u staticRays=%u staticBoxes=%u waterBoxes=%u waterRays=%u "
		"waterSplashRequests=%u skidParticleRequests=%u dentQueries=%u dentTriangles=%u dentShapes=%u dentPatches=%u dentFallbacks=%u",
		Device.dwFrame, u32(Owner.IsParallel()), Total, Awake + Sleeping, Awake, Sleeping, Wheels, Wakes, Sleeps,
		Take(PhysicsUpdates), SleepingUpdates, Body + Wheel, Body, Wheel, StaticRays + StaticBoxes, StaticRays, StaticBoxes, Boxes, Rays,
		Take(WaterSplashRequests), Take(SkidParticleRequests), Take(DentQueries), Take(DentTriangles), Take(DentShapes),
		Take(DentPatches), Take(DentFallbacks));
	g_TraceRecorder.ScopeText(Text);
	Recording = true;
}
#endif

bool CCar::net_Spawn(CSE_Abstract* DC)
{
#ifdef DEBUG
	InitDebug();
#endif
	CSE_Abstract					*e = (CSE_Abstract*)(DC);
	CSE_ALifeCar					*co=smart_cast<CSE_ALifeCar*>(e);
	DentContacts.reset();
	BulletGlass.Reset();
	BodyDents.clear();
	DentLights.clear();
	DentHinges.clear();
	HasShiftedHinges = false;
	bool							R = inherited::net_Spawn(DC);

	// The console reload re-reads the model user data for this instance only.
	// It may also change the bind overrides, so the wheels must be placed at
	// the freshly built spawn pose instead of the copied saved wheel states.
	bool							ReloadedUserData = false;
	if (co != nullptr && co->ID == s_PendingUserDataReload)
	{
		s_PendingUserDataReload = ALife::INVALID_OBJECT_ID;
		ReloadedUserData = true;
		if (IKinematics* pUserDataKinematics = smart_cast<IKinematics*>(Visual()))
		{
			pUserDataKinematics->ReloadUserData();
			// CEntity::net_Spawn already read [particle_bones] from the shared
			// model user data. Refresh the particle bones from the instance copy
			// so particle positions follow the reloaded model ltx.
			TParticlesPlayer* PPlayer = GetOrCreateComponent<TParticlesPlayer>();
			PPlayer->LoadParticles(pUserDataKinematics);
		}
	}

	IKinematics* pKinematics = smart_cast<IKinematics*>(Visual());
	CInifile* ini = Definitions();

	ApplyBoneBindOverrides(pKinematics, ini);

	// SpawnInitPhysics reads the driver and passenger seat transforms from the
	// bone instances before it recalculates them, and the instances of a fresh
	// instance start as identity. Calculate the hierarchy here, after the bind
	// overrides: the seats must describe the same pose as the physics shell.
	PKinematics(Visual())->CalculateBones_Invalidate();
	PKinematics(Visual())->CalculateBones(TRUE);

	// Only the console reload can change the bind overrides of a live model.
	// In that case the saved wheel element transforms describe the old mount,
	// so they must not be trusted; every other spawn keeps the saved pose.
	ForceSpawnWheelPose = ReloadedUserData;
	CPHSkeleton::Spawn(e);
	ForceSpawnWheelPose = false;

	setEnabled						(TRUE);
	setVisible						(TRUE);
	PKinematics(Visual())->CalculateBones_Invalidate();
	PKinematics(Visual())->CalculateBones(TRUE);
	SetfHealth						(co->health);
	m_fuel							= co->fuel;
	if (BodyDeformationFactor > 0.f)
	{
		BindBodyDents(*pKinematics);
	}
	if (BulletVisualCollision)
	{
		BulletVisualCollision = pKinematics->BindBulletMesh();
	}
	BulletGlass.Bind(*pKinematics, BulletVisualCollision ? BulletGlassDurability : 0.f,
		BodyDeformationFactor > 0.f && DentSettings.GlassLimit > 0.f);
	if (BodyDeformationFactor > 0.f)
	{
		ApplyBodyDents(*pKinematics, false);
	}
	// A server runtime created after the owner event already knows the owner
	// from the entity; adopt it so the next shedule_Update() does not clear it.
	m_net_owner						= co->Owner;
	m_net_turret					= co->Turret;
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

	if (!m_has_saved_runtime_state && co != nullptr && (co->Engine != 0 || co->Light != 0))
	{
		m_saved_engine_on = co->Engine != 0;
		m_saved_lights_on = co->Light != 0;
		m_has_saved_runtime_state = true;
	}

	ApplySavedRuntimeState();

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
		CarExplode();
	}

	const bool Spawned = CScriptEntity::net_Spawn(DC) && R;
#ifdef IXRAY_TRACE
	if (Spawned)
	{
		static_cast<CLevel&>(OwningLevel()).CarTrace.Register(ID());
	}
#endif
	return Spawned;
}

void CCar::ActorObstacleCallback					(bool& do_colide,bool bo1,CPHContact& cphc,SGameMtl* material_1,SGameMtl* material_2)	
{
	if(!do_colide)
	{
		if(material_1&&material_1->Flags.test(SGameMtl::flActorObstacle))do_colide=true;
		if(material_2&&material_2->Flags.test(SGameMtl::flActorObstacle))do_colide=true;
	}
}

void CCar::CarBodySurfaceCallback(bool& do_colide, bool bo1, CPHContact& cphc, SGameMtl* material_1, SGameMtl* material_2)
{
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
	if (ph_console::CarCollisionDebug())
	{
		cphc.Observers[bo1] = CarCollisionDebug::Observe;
	}
#endif
#ifdef IXRAY_TRACE
	CTraceScope Scope("Car.BodyContact");
#endif
	if (cphc.HasObjectCallback(bo1, &CCar::SWheel::WheellCollisionCallback))
		return;

	CPhysicsShellHolder* Holder = smart_cast<CPhysicsShellHolder*>(cphc.GetObject(bo1));
	CCar* Car = Holder ? smart_cast<CCar*>(Holder) : nullptr;
	if (!Car || Car->getDestroy())
		return;
#ifdef IXRAY_TRACE
	if (g_TraceRecorder.HasChannel(Trace::ChannelCpu))
	{
		static_cast<CLevel&>(Car->OwningLevel()).CarTrace.BodyContacts.fetch_add(1, std::memory_order_relaxed);
	}
#endif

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
			const float RelativeSpeed = std::abs(RelativeVelocity.dotproduct(cphc.GetNormal()));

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

	if (const SSurfaceParams* Params = Car->FindSurfaceParams(SurfaceMaterial))
	{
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
#ifdef IXRAY_TRACE
	CTraceScope Scope("Car.RamContact");
#endif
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

	CPhysicsElement* CarElement = Car->m_pPhysicsShell->get_ElementByStoreOrder(0);
	if (CarElement == nullptr)
		return;

	Fvector CarVelocity;
	CarElement->GetPointVel(CarVelocity, cphc.GetPosition());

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
			LocalSlide.set(0.f, 0.f, 1.f); 
		}
		else
		{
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
	ParseDefinitions();
	LoadBoneMap();
	CreateSkeleton(D);
	IKinematics* K = smart_cast<IKinematics*>(Visual());
	CInifile* ini = K->LL_UserData();
	K->CalculateBones_Invalidate();
	K->CalculateBones(TRUE);
	Init();
	PPhysicsShell()->add_ObjectContactCallback(ActorObstacleCallback);
	PPhysicsShell()->add_ObjectContactCallback(CarBodySurfaceCallback);
	PPhysicsShell()->add_ObjectContactCallback(CarRamCallback);
	SetDefaultNetState(so);
	CPHUpdateObject::Activate();

	if (ini)
	{
		CreateCarTurrets(ini);
	}

	ApplyBonePhysicsParams(K, ini);

	if (!so->_flags.test(CSE_PHSkeleton::flSavedData))
	{
		SwitchEngineDoors();
	}

	BindGaugeAndSuspensionCallbacks(K, ini);

	NeutralDrive();
	PressBreaks();

	m_pPhysicsShell->Activate(XFORM(), 0, XFORM());
	BindTracks(*K, *ini);
	if (TrackDrive)
	{
		InitTrackDrive();
	}

	// Doors that were configured closed before the shell was fully set up get
	// another chance to pin their leaf now that bodies are registered. On a
	// loaded save the doors are restored through RestoreNetState instead; their
	// latch is deferred until the whole restore has finished.
	if (!so->_flags.test(CSE_PHSkeleton::flSavedData))
	{
		LatchClosedDoors();
	}

	ResetVisualSteering();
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

void CCar::ApplyBonePhysicsParams(IKinematics* K, CInifile* ini)
{
	for (auto& Bone : bone_map)
	{
		if (CPhysicsElement* Element = Bone.second.element)
		{
			const char* b_name = K->LL_BoneName_dbg(Element->m_SelfID);
			if (ini->section_exist(b_name))
			{
				// Hinged doors manage their own resistance and clear it when closed.
				const auto DoorIt = m_doors.find(Element->m_SelfID);
				const bool IsDoorLeaf = DoorIt != m_doors.end() && DoorIt->second.joint && DoorIt->second.joint->PSecond_element() == Element;
				if (!IsDoorLeaf)
				{
					float LinearFactor = 0.f;
					float AngularFactor = 0.f;
					const bool HasLinear = ini->r_float_nullable(b_name, "linear_factor", LinearFactor);
					const bool HasAngular = ini->r_float_nullable(b_name, "angular_factor", AngularFactor);
					if (HasLinear || HasAngular)
					{
						float Linear = 0.f;
						float Angular = 0.f;
						Element->GetAirResistance(Linear, Angular);
						Element->SetAirResistance(HasLinear ? default_k_l * LinearFactor : Linear, HasAngular ? default_k_w * AngularFactor : Angular);
					}
				}
				if (ini->line_exist(b_name, "linear_limit") && ini->line_exist(b_name, "angular_limit"))
				{
					float linear_limit = default_l_limit * ini->r_float(b_name, "linear_limit");
					float angular_limit = default_w_limit * ini->r_float(b_name, "angular_limit");
					Element->set_DynamicLimits(linear_limit, angular_limit);
				}
				if (ini->line_exist(b_name, "linear_scale") && ini->line_exist(b_name, "angular_scale"))
				{
					float linear_scale = 1.01f * ini->r_float(b_name, "linear_scale");
					float angular_scale = 1.01f * ini->r_float(b_name, "angular_scale");
					Element->set_DynamicScales(linear_scale, angular_scale);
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
							SEngineDoor Door;
							if (!IsDoorLeaf && Door.Bind(Bone.second.joint, XFORM()))
							{
								Door.bone_id = Bone.first;
								Door.OpenWhenOff = ini->read_if_exists<bool>(b_name, "engine_door_open_when_off", true);
								Door.Speed = std::abs(velocity_);
								Door.Force = std::max(0.f, force_);
								for (u16 Id = Bone.first; Id < K->LL_BoneCount() && Door.Depth < K->LL_BoneCount(); Id = K->LL_GetData(Id).GetParentID())
								{
									++Door.Depth;
								}
								engine_door.push_back(Door);
							}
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
							SReturnBone& Entry = return_bones.emplace_back(Bone.second.joint, Bone.second.element, ReturnForce, ReturnDamping);
							while (Entry.TorqueIndex < ReturnTorques.size() && ReturnTorques[Entry.TorqueIndex].Element != Entry.element)
							{
								++Entry.TorqueIndex;
							}
							if (Entry.TorqueIndex == ReturnTorques.size())
							{
								ReturnTorques.push_back({Entry.element, Fvector().set(0.f, 0.f, 0.f)});
							}
						}
					}
				}
			}
		}
	}
	// Bone IDs need not follow the hierarchy. A folding leaf must see its
	// parent's final pose, including when both leaves have powered joints.
	std::sort(engine_door.begin(), engine_door.end(), [](const SEngineDoor& A, const SEngineDoor& B)
	{
		return A.Depth < B.Depth;
	});
	for (SEngineDoor& Door : engine_door)
	{
		Door.joint->SetBackRef(&Door.joint);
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
	BindWheelCamber(*K, *ini);
	if (!TiltedWheelPairs.empty() || !CamberedWheels.empty())
	{
		add_visual_callback(ApplyVisualWheelTilt);
	}
}

void CCar::BindWheelCamber(IKinematics& K, CInifile& Ini)
{
	// Resolve axle priority once, after all suspension sections have been read.
	for (const auto& Entry : m_wheels_map)
	{
		const u16 Id = Entry.first;
		if (Id >= bones_bind_forms.size() || std::any_of(TiltedWheelPairs.begin(), TiltedWheelPairs.end(), [Id](const VisualWheelPair& Pair)
		{
			return Pair.First == Id || Pair.Second == Id;
		}))
		{
			continue;
		}

		const char* Section = K.LL_BoneName_dbg(Id);
		const auto Read = [&](const char* Key, float Default)
		{
			const float Common = Ini.read_if_exists<float>("wheels_params", Key, Default);
			const float Value = Ini.read_if_exists<float>(Section, Key, Common);
			return std::isfinite(Value) ? Value : Default;
		};
		const float StaticAngle = Read("wheel_camber", 0.f);
		const float Gain = Read("wheel_camber_gain", 0.f);
		const float Limit = std::max(0.f, Read("wheel_camber_limit", 10.f));
		if (StaticAngle == 0.f && (Gain == 0.f || Limit == 0.f))
		{
			continue;
		}

		// Wheel-local Z is the spin axis. Account for mirrored bones as well as
		// left/right placement so negative camber always tilts the top inward.
		const Fmatrix& Bind = bones_bind_forms[Id];
		const float Sign = Bind.c.x * Bind.k.x > 0.f ? -1.f : 1.f;
		const float NeutralY = Bind.c.y + Read("wheel_camber_offset", 0.f);
		CamberedWheels.push_back({ Id, NeutralY, Sign * deg2rad(StaticAngle), Sign * deg2rad(Gain), deg2rad(Limit) });
	}
}

void CCar::ApplyVisualWheelTilt(IKinematics* K)
{
	const auto* Car = static_cast<CCar*>(static_cast<CGameObject*>(K->GetUpdateCallbackParam()));
	// Rebuild only the skinning matrix from the unmodified physics pose.
	const auto Tilt = [K](u16 Id, const Fmatrix& Roll)
	{
		auto& Bone = K->LL_GetBoneInstance(Id);
		Fmatrix Pose;
		Pose.mul_43(Roll, Bone.mTransform);
		Pose.c.set(Bone.mTransform.c);
		Bone.mRenderTransform.mul_43(Pose, K->LL_GetData(Id).m2b_transform);
	};
	for (const auto& Pair : Car->TiltedWheelPairs)
	{
		if (!K->LL_GetBoneVisible(Pair.First) || !K->LL_GetBoneVisible(Pair.Second))
		{
			continue;
		}

		Fvector Span;
		Span.sub(K->LL_GetTransform(Pair.Second).c, K->LL_GetTransform(Pair.First).c);
		if (std::abs(Span.x) < EPS_L || std::abs(Span.y) < EPS_S)
		{
			continue;
		}

		// Model-space roll is independent of wheel spin and the order of the two bones.
		Fmatrix Roll;
		Roll.rotateZ(std::atan(Span.y / Span.x) * Pair.TiltFactor);
		Tilt(Pair.First, Roll);
		Tilt(Pair.Second, Roll);
	}
	for (const auto& Wheel : Car->CamberedWheels)
	{
		if (!K->LL_GetBoneVisible(Wheel.Bone))
		{
			continue;
		}
		const Fmatrix& Pose = K->LL_GetTransform(Wheel.Bone);
		const float Travel = Pose.c.y - Wheel.NeutralY;
		const float Angle = Wheel.StaticAngle - std::clamp(Travel * Wheel.Gain, -Wheel.Limit, Wheel.Limit);
		// Spin axis crossed with model up follows steering without following tire spin.
		Fvector Forward;
		Forward.set(-Pose.k.z, 0.f, Pose.k.x);
		if (std::abs(Angle) < EPS_S || !safe_normalize(Forward))
		{
			continue;
		}
		Fmatrix Roll;
		Roll.rotation(Forward, Angle);
		Tilt(Wheel.Bone, Roll);
	}
}

void CCar::UpdateDashboardTelemetry()
{
	if (Dashboard.Empty() && UI3D.Empty())
		return;

	SCarTelemetry Telemetry;
	Telemetry.HasDriveWheels = !m_driving_wheels.empty();
	if (TrackDrive && TracksSynchronized)
	{
		Telemetry.DriveWheelsSpeed = (std::abs(TrackSpeeds[0]) + std::abs(TrackSpeeds[1])) * 0.5f;
	}
	else if (Telemetry.HasDriveWheels)
	{
		float Speed = 0.f;
		for (auto& WheelDrive : m_driving_wheels)
			Speed += std::abs(WheelDrive.ASpeed()) * WheelDrive.pwheel->radius;
		Telemetry.DriveWheelsSpeed = Speed / m_driving_wheels.size();
	}

	Telemetry.SpeedKmh = GetSpeedKmH();
	Telemetry.Rpm = m_current_rpm;
	Telemetry.MinRpm = m_min_rpm;
	Telemetry.MaxRpm = m_max_rpm;
	Telemetry.EngineGaugeScale = GetDriveFeedback().Pitch;
	Telemetry.FuelRatio = m_fuel_tank > EPS ? m_fuel / m_fuel_tank : 0.f;
	Telemetry.WheelCount = m_wheels_map.size();
	for (const auto& WheelEntry : m_wheels_map)
	{
		if (!WheelEntry.second.IsBroken())
		{
			++Telemetry.IntactWheelCount;
		}
	}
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
	LastTelemetry = Telemetry;
	Dashboard.SetTelemetry(Telemetry);
	Dashboard.Update(Device.dwFrame, Device.Paused() ? 0.f : Device.fTimeDelta);
}

void CCar::BindSuspension(const char* Section, u16 BoneId, IKinematics* K, CInifile* ini)
{
	const char* first_bone_name = ini->read_if_exists<str_c>(Section, "first_wheel", "BI_NONE");
	const char* second_bone_name = ini->read_if_exists<str_c>(Section, "second_wheel", "BI_NONE");
	bool steer = ini->read_if_exists<bool>(Section, "steer", true);
	bool move = ini->read_if_exists<bool>(Section, "move", true);
	float suspension_offset = ini->read_if_exists<float>(Section, "suspension_offset", 0.f);
	float steer_factor = ini->read_if_exists<float>(Section, "steer_factor", 1.f);
	m_suspension_params.push_back(xr_make_unique<Suspension_struct>(this, K->LL_BoneID(first_bone_name), K->LL_BoneID(second_bone_name), suspension_offset, steer, move, steer_factor));
	m_suspension_bones.push_back(BoneId);
	K->LL_GetBoneInstance(BoneId).set_callback(bctCustom, cb_Suspension, m_suspension_params.back().get());

	// Some paired suspension bones animate two independent springs, not a solid axle.
	const float Tilt = ini->read_if_exists<float>(Section, "wheel_tilt_factor", 0.f);
	const auto& Axle = *m_suspension_params.back();
	if (Tilt > 0.f && Axle.first_wheel != Axle.second_wheel &&
		m_wheels_map.contains(Axle.first_wheel) && m_wheels_map.contains(Axle.second_wheel))
	{
		TiltedWheelPairs.push_back({ Axle.first_wheel, Axle.second_wheel, std::min(Tilt, 1.f) });
	}
}

void	CCar::net_Destroy()
{
#ifdef IXRAY_TRACE
	static_cast<CLevel&>(OwningLevel()).CarTrace.Unregister(ID());
#endif
	UnmountDetector(true);

	if (CEffect_Rain* Rain = g_pGamePersistent->Environment().eff_Rain)
	{
		Rain->RemoveShelter(this);
	}
	VisualLightsReady = false;
	DashboardNeedleState = NeedleLight::Unbound;
	if (CLevel* LevelPtr = TryLevel(); LevelPtr != nullptr && LevelPtr->CarUI3DManager != nullptr)
	{
		LevelPtr->CarUI3DManager->UnregisterCar(this);
	}
	UI3D.Unload();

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
	UnbindTracks(pKinematics);
	if (!TiltedWheelPairs.empty() || !CamberedWheels.empty())
	{
		remove_visual_callback(ApplyVisualWheelTilt);
		TiltedWheelPairs.clear();
		CamberedWheels.clear();
	}
	TrackSpins.clear();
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
	ReturnTorques.clear();
	TurnOffAllLights();

	// Fixed door latches reference shell bodies, and the base class destroys
	// the shell below, so the latches must go first.
	if (m_pPhysicsShell)
	{
		ReleaseDoorLatches();
	}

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
	if (WasOwned)
	{
		Device.ViewportNearOverride = 0.f;
		SetHudRainSheltered(false);
	}
	CHolderCustom::detach_Actor();
	if (WasOwned)
	{
		ResetCabinSound();
	}
	ClearExhausts();
	StopTireSounds();
	DestroyDriverHands();
	DestroyDriverLegs();
	m_wheels_map.clear();
	m_steering_wheels.clear();
	m_driving_wheels.clear();
	m_exhausts.clear();
	ExhaustRefreshFrame = u32(-1);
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

void CCar::shedule_Update(u32 dt)
{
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

				if (LocalActor)
				{
					secar->Engine = b_engine_on ? 1 : 0;
					secar->Light = m_lights.IsOn() ? 1 : 0;
					secar->Transmission = u32(m_current_transmission_num);
					// The listen host has no client-side state event, so its own
					// turret has to be mirrored here; a remote owner's turret is
					// written by ApplyReportedState().
					secar->Turret = ActiveTurretWire();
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

	FlushDoorPhysics();
	inherited::shedule_Update(dt);
	if (CPHDestroyable::Destroyed())
	{
		CPHDestroyable::SheduleUpdate(dt);
	}
	else
	{
		// A fractured shell splits its elements; a fixed latch joint attached
		// to a door leaf must be released before the split tears the bodies
		// apart.
		if (m_pPhysicsShell != nullptr && m_pPhysicsShell->isFractured())
			UnlatchDoorLatches();
		CPHSkeleton::Update(dt);
	}

	if (CDelayedActionFuse::isActive() && CDelayedActionFuse::Update(GetfHealth()))
	{
		CarExplode();
	}

	if (b_exploded && !m_explosion_flags.test(flExploding) && !getEnabled())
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
	PROF_EVENT("Car.UpdateDriverHands");
	CActor* Driver = OwnerActor();
	if (Driver == nullptr || !IsDriverSeat() || !Driver->IsMyCamera() || !HUDView() || IsGunnerActive() ||
		PersonalWeaponActive() || Driver->HasPdaHud())
	{
		DriverHands.Hide();
		return;
	}

	if (CCarDriverHands::ResolveSection(Driver) != DriverHands.SourceSection())
		LoadDriverHands();

	CCarDriverHands::SFrameParams Params;
	Params.CarSection = cNameSect_str();
	Params.CarKinematics = PKinematics(Visual());
	Params.CarXform = XFORM();
	Params.SeatXform.mul_43(XFORM(), m_sits_transforms);
	Params.VisualRotation = m_driver_first_person_escape_rotation;
	Params.SteeringAnimation = DriverSteeringAnimation;
	Params.SteerAngle = DriverSteeringAnimation ? VisualSteerAngle : 0.f;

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
	CActor* Driver = OwnerActor();
	if (Driver == nullptr || !IsDriverSeat() || !Driver->IsMyCamera() || !HUDView() || IsGunnerActive() ||
		PersonalWeaponActive() || Driver->HasPdaHud())
	{
		return;
	}

	DriverHands.Render();
}

void CCar::LoadDriverLegs()
{
	CActor* Driver = OwnerActor();
	if (Driver == nullptr || !IsLocalDriver(Driver))
	{
		DriverLegs.Destroy();
		return;
	}

	const CCarDriverLegs::EMode Mode = ToDriverLegsMode(DriverFirstPersonLegs);
	DriverLegs.Load(CCarDriverLegs::ResolveSection(Driver, Mode), Mode);
}

void CCar::DestroyDriverLegs()
{
	DriverLegs.Destroy();
	LastFirstPersonLegsActive = false;
}

void CCar::UpdateDriverLegs()
{
	PROF_EVENT("Car.UpdateDriverLegs");
	CActor* Driver = OwnerActor();
	if (Driver == nullptr || !IsLocalDriver(Driver))
	{
		const bool HadState = DriverLegs.IsReady() || DriverLegs.SourceSection().size() != 0 ||
			DriverLegs.SourceMode() != CCarDriverLegs::EMode::Auto;
		if (HadState)
		{
			DriverLegs.Destroy();
		}
		if (LastFirstPersonLegsActive)
		{
			LastFirstPersonLegsActive = false;
			if (Driver != nullptr)
			{
				ApplyDriverModelVisibility(HasFirstCam(), false);
			}
		}
		return;
	}

	const CCarDriverLegs::EMode Mode = ToDriverLegsMode(DriverFirstPersonLegs);
	const shared_str Section = CCarDriverLegs::ResolveSection(Driver, Mode);
	if (Section != DriverLegs.SourceSection() || Mode != DriverLegs.SourceMode())
	{
		LoadDriverLegs();
	}

	const bool Active = FirstPersonLegsActive();
	if (Active != LastFirstPersonLegsActive)
	{
		LastFirstPersonLegsActive = Active;
		ApplyDriverModelVisibility(HasFirstCam(), false);
	}
}

void CCar::RenderDriverLegs()
{
	CActor* Driver = OwnerActor();
	if (Driver == nullptr || !FirstPersonLegsActive())
		return;

	DriverLegs.Render(Driver, Driver->m_vehicle_visual_rotation);
}

void CCar::UpdateDriverFirstPersonEscape()
{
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
			EscapeRotation = Yaw > 0.f ? Yaw - Threshold : Yaw + Threshold;
		}
	}

	m_driver_first_person_escape_rotation = EscapeRotation;
	if (Driver != nullptr)
	{
		Driver->SetVehicleVisualRotation(EscapeRotation);
	}
}

void CCar::UpdatePassengerLook()
{
	CActor* Actor = OwnerActor();
	if (Actor == nullptr)
	{
		return;
	}

	// A passenger with a drawn personal weapon aims with the car camera, and
	// the crosshair sits at the screen centre. Turn the upper body to the
	// camera direction measured in the seat's local frame. The seated legs and
	// the pelvis stay in place: the chest can twist about 60 degrees, and the
	// head adds the rest up to 90.
	constexpr float BodyLimit = PI / 3.f;
	constexpr float HeadLimit = PI / 6.f;
	constexpr float TurnSpeed = 10.f;

	float AimYaw = 0.f;
	float BodyRest = 0.f;
	float HeadRest = 0.f;
	float ArmYaw = Actor->VehicleLookArmYaw;
	const bool Turn = Actor->IsMyCamera() && Actor->g_Alive() && active_camera != nullptr &&
		active_camera->tag != EctFiveCam && !IsGunnerActive() && !IsDriverSeat() && !HUDView() &&
		PersonalWeaponPoseWanted();
	if (Turn)
	{
		// The car places the model through the seat transform, so the model's
		// own inverse gives the camera angle relative to the seat, not the
		// world heading.
		Fmatrix ModelInverse = Actor->XFORM();
		ModelInverse.invert();

		Fvector LocalLook;
		ModelInverse.transform_dir(LocalLook, active_camera->vDirection);
		AimYaw = angle_normalize_signed(atan2f(LocalLook.x, LocalLook.z));

		// The seated weapon torso does not face forward: the standing aim clip
		// turns the chest about 36 degrees left once it is put on the seated
		// hips. Measure the look from that rest heading instead of from zero,
		// otherwise the correction looks for a turn the clip already has and the
		// passenger keeps looking left. The rest is read off the skeleton, so it
		// follows the active weapon clip through firing and reloading. Other
		// seats keep their zero baseline: the driver steering cycles turn the
		// torso on purpose and must not be cancelled.
		if (Actor->VehicleLookRestReady)
		{
			BodyRest = Actor->VehicleLookChestRest;
			HeadRest = Actor->VehicleLookHeadRest;
		}

		// Zooming turns the crosshair into a sight, and the aim clip holds the
		// weapon a few degrees inboard of the chest line, so a chest-based turn
		// leaves the barrel beside the crosshair. Turning the body after the
		// barrel would swing the whole passenger sideways to correct a hand
		// pose, and turning the weapon alone would leave it sliding between
		// still hands. The arms turn around the shoulders instead: the hand
		// bones move with them, so the weapon stays gripped and the barrel
		// meets the sight while the chest and head keep their heading. The
		// heading comes from the weapon transform, which is the barrel axis the
		// engine draws and fires along in third person, and is compared with the
		// line the chest stands on in the same seat frame.
		float TargetArm = 0.f;
		PIItem Item = Actor->inventory().ActiveItem();
		CWeapon* Weapon = Item != nullptr ? Item->cast_weapon() : nullptr;
		if (Actor->VehicleLookRestReady && Weapon != nullptr && Weapon->IsZoomed())
		{
			// Strip the twists the last built skeleton already carries, so this
			// is the heading the clip alone gives the barrel, exactly like the
			// chest reading. The angle is absolute: a frame in which the weapon
			// was not redrawn repeats the same target instead of adding the
			// offset again.
			Fvector LocalBarrel;
			ModelInverse.transform_dir(LocalBarrel, Weapon->XFORM().k);
			const float BarrelHeading = angle_normalize_signed(atan2f(LocalBarrel.x, LocalBarrel.z));
			const float BarrelRest = angle_normalize_signed(BarrelHeading - Actor->VehicleLookBodyYaw -
				Actor->VehicleLookArmYawApplied);
			TargetArm = angle_normalize_signed(BodyRest - BarrelRest);
		}

		angle_lerp(ArmYaw, TargetArm, TurnSpeed, Device.fTimeDelta);
	}
	else
	{
		angle_lerp(ArmYaw, 0.f, TurnSpeed, Device.fTimeDelta);
	}

	// The clip offset is a few degrees. A larger reading means the weapon
	// transform was read before the seat pose was rebuilt, and the arms must not
	// be turned that far away from the clip.
	constexpr float ArmLimit = PI / 9.f;
	ArmYaw = angle_normalize_signed(ArmYaw);
	if (ArmYaw > ArmLimit)
	{
		ArmYaw = ArmLimit;
	}
	else if (ArmYaw < -ArmLimit)
	{
		ArmYaw = -ArmLimit;
	}
	Actor->SetVehicleLookArmYaw(ArmYaw);

	float TargetBody = AimYaw;
	if (TargetBody > BodyLimit)
	{
		TargetBody = BodyLimit;
	}
	else if (TargetBody < -BodyLimit)
	{
		TargetBody = -BodyLimit;
	}
	TargetBody = angle_normalize_signed(TargetBody - BodyRest);

	float BodyYaw = Actor->VehicleLookBodyYaw;
	angle_lerp(BodyYaw, TargetBody, TurnSpeed, Device.fTimeDelta);
	BodyYaw = angle_normalize_signed(BodyYaw);
	if (fabsf(BodyYaw - TargetBody) < EPS)
	{
		BodyYaw = TargetBody;
	}

	// The head takes the part of the aim angle the chest has not reached, and
	// lands on the camera from its own rest heading rather than from the chest.
	float TargetHead = angle_normalize_signed(AimYaw - BodyYaw - HeadRest);
	if (TargetHead > HeadLimit)
	{
		TargetHead = HeadLimit;
	}
	else if (TargetHead < -HeadLimit)
	{
		TargetHead = -HeadLimit;
	}

	float HeadYaw = Actor->VehicleLookHeadYaw;
	angle_lerp(HeadYaw, TargetHead, TurnSpeed, Device.fTimeDelta);
	HeadYaw = angle_normalize_signed(HeadYaw);
	if (fabsf(HeadYaw - TargetHead) < EPS)
	{
		HeadYaw = TargetHead;
	}

	Actor->SetVehicleLookAngles(BodyYaw, HeadYaw);
}

void CCar::UpdateEx			(float fov) 
{
	PROF_EVENT("Car.UpdateEx");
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
	UpdateGunnerState();
	ApplyWeaponPolicy();
	UpdatePersonalWeaponDriverControls();

	// The seated full-body pose changes when a personal weapon is drawn or
	// holstered. Rebuild the seat animation only on that transition.
	const bool WeaponPose = PersonalWeaponPoseWanted();
	if (WeaponPose != LastWeaponPose)
	{
		LastWeaponPose = WeaponPose;
		if (OwnerActor() != nullptr && !IsGunnerActive())
		{
			OwnerActor()->ReapplyVehicleVisual();
		}
	}

	const bool PdaHud = OwnerActor() && OwnerActor()->HasPdaHud();
	if (PdaHud != LastPdaHud)
	{
		LastPdaHud = PdaHud;
		if (PdaHud && IsDriverSeat())
		{
			ReleaseInput();
		}
		ApplyDriverModelVisibility(HasFirstCam());
	}

	UpdateDriverFirstPersonEscape();
	if (!IsGunnerActive())
		UpdateSteerAnimation();
	if (OwnerActor() != nullptr && !IsGunnerActive())
	{
		OwnerActor()->UpdateVehicleWeaponTorso(*this);
	}
	UpdateDriverHands();
	UpdateDriverLegs();
	UpdateDetectorTransform();
	if (active_camera->tag == EctFiveCam && OwnerActor() && OwnerActor()->IsMyCamera())
	{
		// Turret picking must use this frame's tracking direction.
		UpdateFifthCameraPose();
	}
	for (CCarTurret* CWPB : m_car_weapons)
	{
		// Only the occupying client aims its turret. A remote turret is
		// activated to reproduce the owner's pose, but its barrel direction
		// is not synced and must not follow the local viewer's camera.
		if(CWPB->IsActive() && OwnerActor() && IsMyCar())
		{
			if(active_camera->tag == EctFirstCam && CWPB->CameraEnabled() && OwnerActor()->IsMyCamera())
			{
				CWPB->cam_Update(UpdateCameraAimFov(Device.fTimeDelta, fov));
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
			active_camera->f_fov = UpdateCameraAimFov(Device.fTimeDelta, fov);

			// Keep the fifth camera on the actor camera manager like cam_Update:
			// view effectors (the controller psi pull, hit shake, etc.) belong to
			// the actor and must be applied to every car view. Updating only the
			// level manager also left the actor manager at a stale pose, which
			// the controller used as the source point for the pull.
			if (Level().Cameras().GetCamEffector(cefDemo))
			{
				Level().Cameras().UpdateFromCamera(active_camera);
				Level().Cameras().ApplyDevice(Device.fViewportNear);
			}
			else
			{
				OwnerActor()->Cameras().UpdateFromCamera(active_camera);
				OwnerActor()->Cameras().ApplyDevice(Device.fViewportNear);
			}
		}
		else
		{
			cam_Update(Device.fTimeDelta, fov);
		}
	}

	// Run after the camera update: the passenger turns toward the direction the
	// camera has this frame, not the one from the previous frame.
	UpdatePassengerLook();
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

void CCar::ObjectProcessingDeactivate()
{
	// A shell can wake and go back to sleep within a single world step.
	SettledWheelStep = 0.f;
	TireGroundStep = u64(-1);
	for (auto& WheelEntry : m_wheels_map)
	{
		WheelEntry.second.SkidSoundStartTime = -1.f;
		WheelEntry.second.ResetTireTrail();
	}
	// The shell reports that its bodies are disabled and the object may sleep.
	// No UpdateCL runs once that happens, so the render-side stop lights would
	// keep whatever state the last processed frame left. Persist the final
	// state here instead of trying to keep the whole car processing.
	RefreshStopLights();
	processing_deactivate();
}

void CCar::ApplySavedRuntimeState()
{
	if (!m_has_saved_runtime_state)
		return;

	m_has_saved_runtime_state = false;
	RestoreEngineAndLights(m_saved_engine_on, m_saved_lights_on);
}

void CCar::ApplyParticleParentMotionOverride(float Value)
{
	if (TParticlesPlayer* PPlayer = GetComponent<TParticlesPlayer>())
	{
		PPlayer->SetParentMotionOverride(Value);
	}

	for (SExhaust& Exhaust : m_exhausts)
	{
		Exhaust.SetParentMotionOverride(Value);
	}
}

void CCar::UpdateCL()
{
	PROF_EVENT("Car.UpdateCL");
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
	if (CollisionTrace)
	{
		CollisionTrace->Drain(*this);
	}
#endif
	FlushBodyContacts();
	if (BodyDeformationFactor > 0.f && BodyDentHealth != GetfHealth())
	{
		// Scripts can change CEntity health directly, bypassing the car repair methods.
		UpdateBodyDents();
	}
	FlushDoorPhysics();
	UpdateVisualSteering();
	UpdateDashboardTelemetry();
	UpdateDriverBoneHidePositions();

	ApplySavedRuntimeState();

	if (m_has_saved_explosion_state)
	{
		m_has_saved_explosion_state = false;
		RestoreExplosionState();
	}

	UpdateStarterWatchdog();

	if (m_steer_boost_frame != Device.dwFrame)
	{
		m_steer_boost = 0.f;
	}

	// Reapply the tuning value after a console change without a level reload.
	const float ParticleParentMotionOverride = GetCarParticleParentMotion();
	if (m_applied_particle_parent_motion_override != ParticleParentMotionOverride)
	{
		m_applied_particle_parent_motion_override = ParticleParentMotionOverride;
		ApplyParticleParentMotionOverride(ParticleParentMotionOverride);
	}

	// Damage and wheel effects are updated by TParticlesPlayer inside
	// inherited::UpdateCL, so publish the current shell velocity first.
	if (TParticlesPlayer* PPlayer = GetComponent<TParticlesPlayer>())
	{
		PPlayer->SetParentVel(GetVelocity(), true);
	}

	inherited::UpdateCL();
	CExplosive::UpdateCL();

	if (Device.dwTimeGlobal - m_last_server_state_sync >= 1000)
	{
		m_last_server_state_sync = Device.dwTimeGlobal;
		SyncServerRuntimeState();
	}

	// An occupied vehicle normally gets its visual pass from the actor.
	// Keep the restart check even if that pass is skipped.
	if (Owner() || !m_pPhysicsShell)
	{
		UpdateExhausts(false);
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

	if (m_memory && !m_car_weapons.empty())
	{
		m_memory->set_camera(m_car_weapons[0]->ViewCameraPos(), m_car_weapons[0]->ViewCameraDir(), m_car_weapons[0]->ViewCameraNorm());
	}

	ASCUpdate			();
	if(m_pPhysicsShell)
	{
		UpdateLightsState();

		if (calc_bones_at_once)
		{
			PROF_EVENT("Car.CalculateBones");
			Visual()->dcast_PKinematics()->CalculateBones(TRUE);
			calc_bones_at_once = false;
		}
	}
	// A car used to holster any active item every frame. A personal weapon is
	// the one exception: it is meant to stay drawn while the seat allows it.
	if (OwnerActor() && OwnerActor()->inventory().GetActiveSlot() != NO_ACTIVE_SLOT && !PersonalWeaponActive())
		OwnerActor()->inventory().Activate(NO_ACTIVE_SLOT);

	// Aiming is off by default. Leaving a zoomed weapon active would make the
	// seat feel stuck, because the car camera is not the weapon camera; drop
	// the aim state as soon as the actor sits in a car that forbids it.
	if (!AllowsPersonalWeaponAim())
	{
		if (CActor* Actor = OwnerActor())
		{
			PIItem Item = Actor->inventory().ActiveItem();
			CWeapon* Weapon = Item != nullptr ? Item->cast_weapon() : nullptr;
			if (Weapon != nullptr && Weapon->IsZoomed())
				Weapon->OnZoomOut();
		}
	}
	if (b_exploded)DoExit();
	if(Owner()) return;
	VisualUpdate(90);

	if (GetScriptControl())
	{
		ProcessScripts();
	}
}

void CCar::VisualUpdate(float fov)
{
	PROF_EVENT("Car.VisualUpdate");
	m_pPhysicsShell->InterpolateGlobalTransform(&XFORM());
	UpdateVisualSteering();
	UpdateDashboardTelemetry();
	UpdateInteriorSoundFactor(active_camera != nullptr && active_camera->tag == EctFirstCam);

	if (rs_car_info)
	{
		DrawCarInfo();
	}

	UpdateEngineSoundState();

	if(Owner())
	{
		if (!IsGunnerActive())
		{
			Owner()->XFORM().mul_43(XFORM(), CurrentSeatTransform());
		}

		UpdateCarPanel();
	}

	UpdateExhausts(true);
	{
		PROF_EVENT("Car.VisualLights");
		m_lights.Update	();
		m_stoplights.Update	();
		m_indoorlights.Update	();
		m_reverselights.Update	();
		m_enginelights.Update	();
	}
}

void CCar::UpdateCarPanel()
{
	if (CurrentGameUI() == nullptr)
		return;

	CUICarPanel& Panel = CurrentGameUI()->UIMainIngameWnd->CarPanel();
	Panel.ShowPanel(active_camera->tag != EctFirstCam || m_firsteye_panel);
	Panel.Show(true);
	Panel.SetCarHealth(GetfHealth());
	Panel.SetSpeed(GetVelocityM() * 3.6f / 115.f);
	Panel.SetRPM(b_engine_on ? m_current_rpm / m_max_rpm / 1.5f - m_min_rpm / m_max_rpm / 3.0f : 0.f);
	Panel.SetFuel(100.0f * (m_fuel / m_fuel_tank));
	Panel.SetEngineLamp(b_engine_on);
	Panel.SetLightLamp(m_lights.IsOn());
	string16 Gear = "R";
	if (CurrentTransmission() != 0)
		xr_sprintf(Gear, "%u", u32(CurrentTransmission()));
	Panel.SetGear(Gear);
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
	RenderDetector();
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

static float GetCarAttackerMass(CObject* who)
{
	if (who == nullptr)
	{
		return 0.f;
	}

	CPhysicsShellHolder* Holder = who->cast_physics_shell_holder();
	if (Holder == nullptr)
	{
		return 0.f;
	}

	if (CCharacterPhysicsSupport* Support = Holder->character_physics_support())
	{
		if (CPHMovementControl* Movement = Support->movement())
		{
			const float Mass = Movement->GetMass();
			if (Mass > 0.f)
			{
				return Mass;
			}
		}
	}

	return Holder->GetMass();
}

void CCar::HitFromCreature(CObject* who, float value, float impulse, const Fvector& dir, ALife::EHitType hit_type)
{
	if (getDestroy())
		return;

	HitFrom(who, value, 0.f, dir, hit_type);

	if (m_pPhysicsShell == nullptr || !m_pPhysicsShell->isActive())
		return;

	const float CarMass = m_pPhysicsShell->getMass();
	if (CarMass <= 0.f)
		return;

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

	Fvector PushDir = dir;
	if (!safe_normalize(PushDir))
		return;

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

	Fvector LocalPoint;
	Fmatrix Inv;
	Inv.invert(XFORM());
	Inv.transform_tiny(LocalPoint, world_point);

	if (!m_pPhysicsShell->isEnabled())
		m_pPhysicsShell->Enable();

	m_pPhysicsShell->applyImpulseTrace(LocalPoint, PushDir, Impulse);
}

bool CCar::CollisionHitStartsCooldown(u16 bone_id, float power)
{
	// Wheel contacts have their own damage path and must not consume the body-hit cooldown, otherwise a wheel hit can swallow a following body impact.
	if (m_wheels_map.find(bone_id) != m_wheels_map.end())
	{
		return false;
	}

	if (power <= 0.f || getDestroy() || !g_Alive())
	{
		return false;
	}

	if (OwnerActor() && rs_car_god)
	{
		return false;
	}

	return GetHitImmunity(ALife::eHitTypeStrike) > 0.f;
}

void CCar::Hit(SHit* pHDS)
{
	if (OwnerActor() && rs_car_god)
		return;

	if (pHDS->who != nullptr && pHDS->who->cast_actor() != nullptr &&
		(pHDS->hit_type == ALife::eHitTypeWound || pHDS->hit_type == ALife::eHitTypeWound_2))
	{
		pHDS->power *= m_hit_actor_scale;
	}

	// A stale bone index must not reach HitScale or the physics shell.
	// Keep the normal damage path for a hit without a specific bone.
	if (pHDS->boneID != BI_NONE)
	{
		IKinematics* Model = Visual() ? PKinematics(Visual()) : nullptr;
		if (Model == nullptr || pHDS->boneID >= Model->LL_BoneCount())
		{
			pHDS->boneID = BI_NONE;
		}
		else
		{
			WheelHit(pHDS->damage(), pHDS->bone(), pHDS->hit_type);
			DoorHit(pHDS->damage(), pHDS->bone(), pHDS->hit_type);
		}
	}

	float hitScale=1.f,woundScale=1.f;
	if(pHDS->hit_type!=ALife::eHitTypeStrike) if (TDamageManager* DmgManager = GetComponent<TDamageManager>()) DmgManager->HitScale(pHDS->bone(), hitScale, woundScale);
	pHDS->power *= GetHitImmunity(pHDS->hit_type) * hitScale;

	if (m_hit_stall_threshold && pHDS->damage() > m_hit_stall_threshold && b_engine_on &&
		!IsEngineStartupProtected() &&
		(pHDS->who == nullptr || !smart_cast<CAnomalyZone*>(pHDS->who)))
	{
		Stall();
	}

	if (BodyDeformationFactor > 0.f)
	{
		UpdateBodyDents();
	}
	inherited::Hit(pHDS);
	if (BodyDeformationFactor > 0.f)
	{
		UpdateBodyDents(pHDS);
	}

	// CEntity::CalcCondition() sets health through CEntity::SetfHealth, which
	// bypasses the CCar override, so stall here as well.
	if (!b_exploded && GetfHealth() <= 0.f && (b_engine_on || b_starting))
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
		CurrentGameUI()->UIMainIngameWnd->CarPanel().SetCarHealth(GetfHealth());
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
		CurrentGameUI()->UIMainIngameWnd->CarPanel().SetCarHealth(GetfHealth());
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

bool CCar::DamageBulletGlass(u32 Pane, float Power)
{
	// Glass is resolved before the deferred CCar::Hit event.
	if (OwnerActor() && rs_car_god)
	{
		return false;
	}
	IKinematics* Model = PKinematics(Visual());
	return Model && BulletGlass.Hit(*Model, Pane, Power);
}

bool CCar::PlayGlassBreakParticles(u32 Pane)
{
	IKinematics* Model = PKinematics(Visual());
	Fvector Size;
	Fvector Position;
	u16 Bone = BI_NONE;
	if (g_dedicated_server || !Model || !Model->GetGlassPaneSize(Pane, Size) || !Model->GetGlassPaneCenter(Pane, Position, Bone))
	{
		return false;
	}

	// Use only the shard emitters. The parent groups also throw sparks and metal.
	constexpr const char* Large = "vehiclefx\\effects\\genericimpact_glassdebris_01";
	constexpr const char* Small = "vehiclefx\\effects\\genericimpact_glassdebris_02";
	constexpr float LargePaneDiagonal = 0.5f;
	const bool IsLarge = Size.square_magnitude() >= LargePaneDiagonal * LargePaneDiagonal;
	const char* Effect = IsLarge ? Large : Small;
	if (!ParticleEffectExists(Effect))
	{
		Effect = IsLarge ? Small : Large;
		if (!ParticleEffectExists(Effect))
		{
			return false;
		}
	}

	// The stock emitters spread along local X and rotate gravity with the
	// emitter. Follow the pane's horizontal span but keep gravity vertical.
	Fvector Span = Size.x >= Size.z ? Fvector(1.f, 0.f, 0.f) : Fvector(0.f, 0.f, 1.f);
	if (Bone < Model->LL_BoneCount() && Model->LL_GetBoneVisible(Bone))
	{
		Model->LL_GetBoneInstance(Bone).mRenderTransform.transform_dir(Span);
		Model->LL_GetBoneInstance(Bone).mRenderTransform.transform_tiny(Position);
	}
	Position.add(DoorDentOffset(*Model, Bone));
	XFORM().transform_tiny(Position);
	XFORM().transform_dir(Span);
	Span.y = 0.f;
	Fmatrix Transform;
	Transform.identity();
	if (safe_normalize(Span))
	{
		Transform.i = Span;
		Transform.k.crossproduct(Transform.i, Transform.j);
	}
	Transform.c = Position;

	auto Shards = Particles::Details::CreateOneShot(Effect);
	if (!Shards || !Shards->renderable.visual)
	{
		return false;
	}
	Shards->SetParentMotionOverride(GetCarParticleParentMotion());
	Shards->UpdateParent(Transform, GetVelocity());
	GamePersistent().ps_needtoplay.push_back(Shards);
	return true;
}

void CCar::RepairDamageItems()
{
	if (GetfHealth() >= GetMaxHealth())
	{
		ClearBodyDents();
		if (IKinematics* Model = PKinematics(Visual()))
		{
			BulletGlass.Repair(*Model);
		}
	}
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
	if (GetfHealth() >= GetMaxHealth() && (!BodyDents.empty() || BulletGlass.Damaged()))
	{
		return true;
	}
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

	if (HasDamagedParts())
	{
		RepairDamageItems();
		Repaired = true;
	}

	return Repaired;
}

float CCar::SetfHealth(float value)
{
	const bool RepairGlass = BulletGlass.Damaged() && GetfHealth() < GetMaxHealth();
	float result = CEntity::SetfHealth(value);
	if (RepairGlass && GetfHealth() >= GetMaxHealth())
	{
		if (IKinematics* Model = PKinematics(Visual()))
		{
			BulletGlass.Repair(*Model);
		}
	}
	if (DentContacts && value >= GetMaxHealth())
	{
		ClearBodyDents();
	}

	if (value <= 0.f && (b_engine_on || b_starting))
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

	if (GetfHealth() <= 0.f && (b_engine_on || b_starting))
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
	Device.ViewportNearOverride = 0.f;
	SetHudRainSheltered(false);

	// The occupying client reports the exit before the holder is cleared. A
	// server-side detach (the listen host) drops its owner locally; exits of
	// remote clients are cleared by the GAME_EVENT_MP_CAR_SEAT handler.
	NotifyServerExit();
	if (OnServer())
		m_net_owner = ALife::INVALID_OBJECT_ID;

	// Either direction acts as the service brake until the car stops and reverses.
	// Capture the pedal state before resetting the seat and driver input.
	const bool ThrottleHeld = m_current_seat == DriverSeat && (fwp != bkp) && !b_breaks && !brp && !fwpbkp;
	const bool CoastOnExit = IsSprintHeld() || ThrottleHeld;

	// The actor can be detached without a prior CCar::Exit() call (death,
	// forced exit, vehicle destruction). Recompute the point from the current
	// car transform, otherwise the body is moved to a stale exit position or
	// to the world origin.
	RestoreDriverOnExit();
	m_gunner_turret = nullptr;
	m_pending_turret_index = u16(-1);

	m_current_seat = DriverSeat;
	m_pending_seat = DriverSeat;

	UnmountDetector(true);
	DestroyDriverHands();
	DestroyDriverLegs();
	ResetCabinSound();
	ReleaseWeaponPolicy();
	LastWeaponPose = false;
	LastTurretIndex = u16(-1);
	CHolderCustom::detach_Actor();
	PPhysicsShell()->remove_ObjectContactCallback(ActorObstacleCallback);
	NeutralDrive();
	Unclutch();
	ResetKeys();
	CurrentGameUI()->UIMainIngameWnd->CarPanel().Show(false);
	if (CoastOnExit)
	{
		ReleaseBreaks();
	}
	else
	{
		PressBreaks();
	}
	for (CCarTurret* CWPB : m_car_weapons)
	{
		CWPB->Action(CCarTurret::eWpnActivate, 0);
	}
	m_net_turret = 0;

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
	AppliedWeaponMask = 0;
	LastWeaponPose = false;
	LastTurretIndex = u16(-1);
	if(CPHDestroyable::Destroyed()) return false;
	CHolderCustom::attach_Actor(actor);
	// A shift button released on foot never reaches the car. A new driver
	// must not inherit that hold, even if the old owner was forcibly detached.
	ResetKeys();
	OwnerActor()->InvalidateVehiclePose();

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
	ApplyWeaponPolicy(true);

	if (IsDriverSeat())
		LoadDriverHands();
	else
		DestroyDriverHands();
	LoadDriverLegs();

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
	ResetVisualSteering();

	Fmatrix CarWorld;
	m_pPhysicsShell->GetGlobalTransformDynamic(&CarWorld);
	XFORM().set(CarWorld);
	spatial_move();

	OwnerActor()->XFORM().mul_43(XFORM(), CurrentSeatTransform());
}

bool CCar::Enter(const Fvector& pos,const Fvector& dir,const Fvector& foot_pos)
{
	if (m_doors.empty())
	{
		// A car without doors has no doorway bones: Use() boards it when the
		// aim ray hits the body within arm's reach. Keep the same check here so
		// the hint can ask Enter() without duplicating the ray query.
		RQR.r_clear();
		collide::ray_defs Q(pos, dir, Radius(), CDB::OPT_ONLYNEAREST, collide::rqtObject);
		if (g_pGameLevel && g_pGameLevel->ObjectSpace.RayQuery(RQR, collidable.model, Q))
		{
			for (auto I = RQR.results.begin(); I != RQR.results.end(); ++I)
			{
				if (I->range <= 1.5f)
					return true;
			}
		}
		return false;
	}

	float Distance = 0.f;
	SDoor* AimedDoor = Get_Door(GetNearestBone(pos, dir, Distance, true), true);
	return GetEnterDoor(pos, dir, foot_pos, AimedDoor) != nullptr;
}

CCar::SDoor* CCar::GetEnterDoor(const Fvector& pos, const Fvector& dir, const Fvector& foot_pos, SDoor* Preferred)
{
	// A forbidden leaf must not redirect use to another nearby entrance.
	if (Preferred && Preferred->NoEntryExit && Preferred->IsDistOfSight(pos))
	{
		return nullptr;
	}

	Fvector EnterPoint;
	EnterPoint.add(pos, foot_pos).mul(0.5f);
	SDoor* BestDoor = nullptr;
	float BestDistance = flt_max;
	for (auto I = m_doors.begin(); I != m_doors.end(); ++I)
	{
		SDoor& Door = I->second;
		if (!Door.CanEnter(pos, dir, EnterPoint) || !Door.IsDistOfSight(pos))
			continue;

		const float Distance = Door.GetCollisionCenter().distance_to(EnterPoint);
		if (&Door == Preferred || Distance < BestDistance)
		{
			BestDoor = &Door;
			BestDistance = Distance;
			if (BestDoor == Preferred)
			{
				break;
			}
		}
	}

	if (!BestDoor)
	{
		return nullptr;
	}

	// The open leaf has moved away from its aperture. Reject a nearer forbidden
	// opening even when the body-point test also accepts a door behind it.
	float EntryDistance = flt_max;
	bool CheckedEntryMesh = false;
	for (auto& Entry : m_doors)
	{
		SDoor& Door = Entry.second;
		if (!Door.NoEntryExit || !Door.joint || !Door.ExitAreaValid || Door.state == SDoor::closed)
		{
			continue;
		}

		float BlockDistance = 0.f;
		if (Door.RayHitsClosedDoor(pos, dir, &BlockDistance))
		{
			if (!CheckedEntryMesh)
			{
				if (!BestDoor->joint || !BestDoor->ExitAreaValid || !BestDoor->RayHitsClosedDoor(pos, dir, &EntryDistance))
				{
					EntryDistance = BestDoor->GetCollisionCenter().distance_to(pos);
				}
				CheckedEntryMesh = true;
			}
			if (BlockDistance < EntryDistance)
			{
				return nullptr;
			}
		}
	}
	return BestDoor;
}

CCar::SDoor* CCar::FindExitDoor(const Fvector& pos,const Fvector& dir)
{
	SDoor* BestDoor = nullptr;
	float BestScore = -1.0e30f;

	Fvector LookDir = dir;
	LookDir.y = 0.f;
	const bool HasLookDir = safe_normalize(LookDir);

	for (auto& Door : m_doors)
	{
		bool DirectHit = false;
		if (!Door.second.CanExit(pos, dir, DirectHit))
		{
			continue;
		}

		float Score = DirectHit ? 2.f : 0.f;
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

	return BestDoor;
}

bool CCar::Exit(const Fvector& pos,const Fvector& dir)
{
	SDoor* BestDoor = FindExitDoor(pos, dir);
	if (!BestDoor)
		return false;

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
static void loadcamera(const char* section, CInifile *ini, CCameraBase* cam)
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
	CInifile* ini = Definitions();
	if (ini)
	{
		SurgeProtection = ini->read_if_exists<bool>("car_definition", "surge_protection", false);
		LoadExplosionAndDriverDefinitions(ini, pKinematics);
		LoadPassengerDefinitions(ini, pKinematics);
		LoadDetectorDefinitions(ini, pKinematics);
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

	const char* SectionName = pSettings->r_string(cNameSect_str(), "surface_params");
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

	const u16 DriverBone = pKinematics->LL_BoneID(ini->read_if_exists<str_c>("car_definition", "driver_place", pKinematics->LL_BoneName_dbg(pKinematics->LL_GetBoneRoot())));
	const Fmatrix DriverBoneTransform = pKinematics->LL_GetTransform(DriverBone);
	DriverSeatRestPosition.set(DriverBoneTransform.c);
	m_sits_transforms.set(DriverBoneTransform);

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

	const Fvector DefaultCameraPos = ini->read_if_exists<Fvector3>("car_definition", "camera_pos", Fvector().set(0.0f, 0.0f, 0.0f));
	m_camera_position[EctFirstCam] = ini->read_if_exists<Fvector3>("car_definition", "camera_pos_firsteye", DefaultCameraPos);
	m_camera_position[EctSecondCam] = ini->read_if_exists<Fvector3>("car_definition", "camera_pos_look", m_camera_position[EctFirstCam]);
	m_camera_position[EctThridCam] = ini->read_if_exists<Fvector3>("car_definition", "camera_pos_free", m_camera_position[EctSecondCam]);
	m_camera_position[EctFourthCam] = ini->read_if_exists<Fvector3>("car_definition", "camera_pos_free2", m_camera_position[EctThridCam]);

	m_camera_inertion_n = ini->read_if_exists<float>("car_definition", "camera_inertion_n", m_camera_inertion_n);
	m_camera_inertion_k = ini->read_if_exists<float>("car_definition", "camera_inertion_k", m_camera_inertion_k);
	m_camera_angle_factor = ini->read_if_exists<float>("car_definition", "camera_angle_factor", m_camera_angle_factor);
	clamp(m_camera_angle_factor, 0.1f, 2.f);
	// Weapon-style zoom factor: 90 through the legacy linear 0.75 formula is
	// the 67.5 degree base FOV, 55 matches the PM (41.25 degrees).
	const float AimZoomFactor = ini->read_if_exists<float>("car_definition", "camera_aim_zoom_factor", m_camera_aim_zoom_factor);
	m_camera_aim_zoom_factor = std::isfinite(AimZoomFactor) ? std::clamp(AimZoomFactor, 1.f, 90.f) : 55.f;
	m_camera_near_firsteye = std::clamp(ini->read_if_exists<float>("car_definition", "camera_near_firsteye", m_camera_near_firsteye), 0.01f, 0.2f);

	LoadRainCabin(ini, pKinematics);
}

void CCar::LoadRainCabin(CInifile* ini, IKinematics* pKinematics)
{
	RainCabinEnabled = ini->read_if_exists<bool>("car_definition", "rain_cabin_enabled", true);
	if (!RainCabinEnabled)
	{
		return;
	}

	// The R4 rain pass keeps surfaces inside the volume that face the center dry. By default the volume
	// spans the model width less 0.15 m on each side, from above the ground under the car to the roof and
	// from the back seats to the windshield; the center is the driver head. The ground must stay outside:
	// it faces the head too.
	constexpr float SideInset = 0.15f;
	constexpr float GroundClearance = 0.25f;
	constexpr float BehindEye = 1.4f;
	constexpr float AheadOfEye = 0.8f;

	const Fbox& Bounds = pKinematics->dcast_RenderVisual()->getVisData().box;
	const Fvector& Eye = m_camera_position[EctFirstCam];
	const Fvector DefaultMin{Bounds.min.x + SideInset, Bounds.min.y + GroundClearance, Eye.z - BehindEye};
	const Fvector DefaultMax{Bounds.max.x - SideInset, Bounds.max.y, Eye.z + AheadOfEye};
	RainCabin.min = ini->read_if_exists<Fvector3>("car_definition", "rain_cabin_min", DefaultMin);
	RainCabin.max = ini->read_if_exists<Fvector3>("car_definition", "rain_cabin_max", DefaultMax);
	RainCabinCenter = ini->read_if_exists<Fvector3>("car_definition", "rain_cabin_center", Eye);
}

void CCar::LoadPassengerDefinitions(CInifile* ini, IKinematics* pKinematics)
{
	m_passenger_seats.clear();

	if (ini == nullptr || pKinematics == nullptr || !ini->section_exist("car_definition"))
		return;

	const CInifile::Sect& Section = ini->r_section("car_definition");
	xr_map<u32, SPassengerSeat> Seats;

	constexpr const char* PlacePrefix = "passenger_place_";
	constexpr size_t PlacePrefixLength = 16;

	for (const CInifile::Item& Item : Section.Data)
	{
		const char* Key = Item.first.c_str();
		if (Key == nullptr || _strnicmp(Key, PlacePrefix, PlacePrefixLength) != 0)
			continue;

		const char* Suffix = Key + PlacePrefixLength;
		if (Suffix[0] == 0)
			continue;

		bool Numeric = true;
		for (const char* Character = Suffix; *Character != 0; ++Character)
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
		const Fmatrix BoneTransform = pKinematics->LL_GetTransform(Bone);
		Seat.RestPosition.set(BoneTransform.c);
		Seat.SeatTransform.set(BoneTransform);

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
		Fvector Position;
		CurrentSeatTransform().transform_tiny(Position, *FirstPersonSeatOffset);
		return Position;
	}

	Fvector LegacyPosition;
	const Fvector* RestPosition = &DriverSeatRestPosition;
	if (m_current_seat >= 0 && m_current_seat < s16(m_passenger_seats.size()))
	{
		const SPassengerSeat& Seat = m_passenger_seats[size_t(m_current_seat)];
		LegacyPosition = Seat.CameraPosition;
		RestPosition = &Seat.RestPosition;
	}
	else
	{
		LegacyPosition = m_camera_position[EctFirstCam];
	}

	// Legacy camera_pos_firsteye* points are car-space points authored around
	// the seat bone rest position. Rotate that offset with the occupied seat
	// bone and direction/position tune, just like the seat transform rotates
	// the actor. An unrotated bone with zero tune keeps the old result.
	const Fmatrix& SeatTransform = CurrentSeatTransform();
	Fvector Offset;
	Offset.sub(LegacyPosition, *RestPosition);
	SeatTransform.transform_dir(Offset);
	Offset.add(SeatTransform.c);
	return Offset;
}

s16 CCar::SelectEntrySeat(const Fvector& enter_pos)
{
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

	CActor* Driver = OwnerActor();
	if (Driver == nullptr)
		return;

	m_steer_anim_state = 0;
	m_driver_first_person_escape_rotation = 0.f;
	Driver->SetVehicleVisualRotation(0.f);
	Driver->SetVehicleLookAngles(0.f, 0.f);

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
	const float LockFactor = pSettings->read_if_exists<float>(cNameSect_str(), "friction2_lock_factor", 1.f);
	Friction2LockFactor = std::isfinite(LockFactor) ? std::clamp(LockFactor, 0.f, 1.f) : 1.f;
	m_friction2_brp_boost = pSettings->read_if_exists<float>(cNameSect_str(), "friction2_brp_boost", m_friction2_brp_boost);
	m_drift_start_boost = pSettings->read_if_exists<float>(cNameSect_str(), "drift_start_boost", m_drift_start_boost);
	m_drift_boost_time = pSettings->read_if_exists<float>(cNameSect_str(), "drift_boost_time", m_drift_boost_time);
	m_steer_spin_boost = pSettings->read_if_exists<float>(cNameSect_str(), "steer_spin_boost", m_steer_spin_boost);
	m_steer_speed_boost = pSettings->read_if_exists<float>(cNameSect_str(), "steer_speed_boost", m_steer_speed_boost);
	const float ConfiguredSteerSpeedBoostThreshold = pSettings->read_if_exists<float>(cNameSect_str(), "steer_speed_boost_threshold", m_steer_speed_boost_threshold);
	m_steer_speed_boost_threshold = std::isfinite(ConfiguredSteerSpeedBoostThreshold) ? std::max(0.f, ConfiguredSteerSpeedBoostThreshold) : m_steer_speed_boost_threshold;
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
	m_driver_first_person_escape_angle = pSettings->read_if_exists<float>(cNameSect_str(), "driver_first_person_escape_angle", 0.f);
	clamp(m_driver_first_person_escape_angle, 0.f, 179.f);
	DriverFirstPersonLegs = EDriverFirstPersonLegs::Auto;
	if (pSettings->line_exist(cNameSect_str(), "driver_first_person_legs"))
	{
		const char* Value = pSettings->r_string(cNameSect_str(), "driver_first_person_legs");
		if (xr_strcmp(Value, "auto") == 0)
		{
			DriverFirstPersonLegs = EDriverFirstPersonLegs::Auto;
		}
		else if (xr_strcmp(Value, "none") == 0)
		{
			DriverFirstPersonLegs = EDriverFirstPersonLegs::None;
		}
		else if (xr_strcmp(Value, "on") == 0)
		{
			DriverFirstPersonLegs = EDriverFirstPersonLegs::On;
		}
		else
		{
			Msg("! CCar [%s]: driver_first_person_legs = \"%s\" is unknown, using auto", cNameSect_str(), Value);
			DriverFirstPersonLegs = EDriverFirstPersonLegs::Auto;
		}
	}
	m_driver_car_animation = pSettings->read_if_exists<str_c>(
		cNameSect_str(),
		IsSocGame() ? "driver_car_animation_soc" : "driver_car_animation",
		"");
	m_allow_inventory_control = pSettings->read_if_exists<bool>(cNameSect_str(), "allow_inventory_control", m_allow_inventory_control);
	m_allow_mutant_bite_in_car = pSettings->read_if_exists<bool>(cNameSect_str(), "allow_mutant_bite_in_car", m_allow_mutant_bite_in_car);
	if (pSettings->line_exist(cNameSect_str(), "personal_weapon_policy"))
	{
		const char* Value = pSettings->r_string(cNameSect_str(), "personal_weapon_policy");
		PersonalWeaponPolicy = CCar::EPersonalWeaponPolicy(
			pSettings->r_token(cNameSect_str(), "personal_weapon_policy", PersonalWeaponPolicyToken));
		if (xr_strcmp(Value, "none") != 0 && xr_strcmp(Value, "passenger") != 0 &&
			xr_strcmp(Value, "passenger_and_driver") != 0)
		{
			Msg("! CCar [%s]: personal_weapon_policy = \"%s\" is unknown, using none", cNameSect_str(), Value);
			PersonalWeaponPolicy = CCar::EPersonalWeaponPolicy::None;
		}
	}
	if (pSettings->line_exist(cNameSect_str(), "personal_weapon_class"))
	{
		const char* Value = pSettings->r_string(cNameSect_str(), "personal_weapon_class");
		PersonalWeaponClass = CCar::EPersonalWeaponClass(
			pSettings->r_token(cNameSect_str(), "personal_weapon_class", PersonalWeaponClassToken));
		if (xr_strcmp(Value, "pistol") != 0 && xr_strcmp(Value, "firearm") != 0 &&
			xr_strcmp(Value, "all") != 0)
		{
			Msg("! CCar [%s]: personal_weapon_class = \"%s\" is unknown, using pistol", cNameSect_str(), Value);
			PersonalWeaponClass = CCar::EPersonalWeaponClass::Pistol;
		}
	}
	PersonalWeaponAim = pSettings->read_if_exists<bool>(cNameSect_str(), "personal_weapon_aim", PersonalWeaponAim);
	PersonalWeaponRestrictDriverControls = pSettings->read_if_exists<bool>(cNameSect_str(), "personal_weapon_restrict_driver_controls", PersonalWeaponRestrictDriverControls);
	PersonalWeaponIgnoreCarCollision = pSettings->read_if_exists<bool>(cNameSect_str(), "personal_weapon_ignore_car_collision", PersonalWeaponIgnoreCarCollision);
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
	MincerPullSpeedLimit = pSettings->read_if_exists<float>(cNameSect_str(), "mincer_pull_speed_limit", MincerPullSpeedLimit);
	clamp(MincerPullSpeedLimit, 0.f, 100.f);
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

	m_ram_corpse_speed_factor = pSettings->read_if_exists<float>(cNameSect_str(), "ram_corpse_speed_factor", m_ram_corpse_speed_factor);
	clamp(m_ram_corpse_speed_factor, 0.f, 10.f);

	m_gigant_kick_impulse = pSettings->read_if_exists<float>(cNameSect_str(), "gigant_kick_impulse", m_gigant_kick_impulse);
	if (m_gigant_kick_impulse >= 0.f)
		clamp(m_gigant_kick_impulse, 0.f, 200000.f);

	loadcamera("car_firsteye_cam", ini, camera[EctFirstCam]);
	loadcamera("car_look_cam", ini, camera[EctSecondCam]);
	m_roll_lock_second = ini->read_if_exists<bool>("car_look_cam", "roll_lock", false);
	loadcamera("car_free_cam", ini, camera[EctThridCam]);
	loadcamera("car_free_cam", ini, camera[EctFourthCam]);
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
	const float TurnFactor = ini->read_if_exists<float>("car_definition", "track_turn_factor", 0.f);
	TrackTurnFactor = _valid(TurnFactor) ? std::clamp(TurnFactor, 0.f, 1.f) : 0.f;
	const float TurnDelta = ini->read_if_exists<float>("car_definition", "track_turn_speed_delta", 0.f);
	TrackTurnSpeedDelta = std::isfinite(TurnDelta) ? std::max(0.f, TurnDelta) / 3.6f : 0.f;
	TrackDrive = ini->read_if_exists<bool>("car_definition", "track_drive", false);
	TrackTurnAssist = TrackDrive && ini->read_if_exists<bool>("car_definition", "track_turn_assist",
		pSettings->read_if_exists<bool>(cNameSect_str(), "track_turn_assist", false));
	const auto ReadAssist = [&](const char* Key, float Default)
	{
		const float Value = ini->read_if_exists<float>("car_definition", Key, pSettings->read_if_exists<float>(cNameSect_str(), Key, Default));
		return std::isfinite(Value) ? std::max(0.f, Value) : Default;
	};
	TrackTurnEfficiency = std::min(1.f, ReadAssist("track_turn_efficiency", 0.65f));
	TrackTurnResponse = ReadAssist("track_turn_response", 4.f);
	TrackTurnTorqueFactor = ReadAssist("track_turn_torque_factor", 1.f);

	if (ini->line_exist("car_definition", "break_time"))
		m_break_time = ini->r_float("car_definition", "break_time");

	m_break_abs = ini->read_if_exists<bool>("car_definition", "break_abs", m_break_abs);
	m_break_abs_power = ini->read_if_exists<float>("car_definition", "break_abs_power", m_break_abs_power);
	clamp(m_break_abs_power, 0.f, 1.f);
	m_break_abs_individual = ini->read_if_exists<bool>("car_definition", "break_abs_individual", m_break_abs_individual);
	m_break_abs_threshold = ini->read_if_exists<float>("car_definition", "break_abs_threshold", m_break_abs_threshold);
	m_steer_nonlinear = ini->read_if_exists<bool>("car_definition", "steer_nonlinear", m_steer_nonlinear);
	m_steer_invert = ini->read_if_exists<bool>("car_definition", "steer_invert", m_steer_invert);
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
	DashboardNeedleState = NeedleLight::Unbound;
	inherited::OnChangeVisual();
	if (VisualLightsReady)
	{
		BindDashboardNeedleShader();
		ReloadUI3D();
	}
}

void CCar::ReloadUI3D()
{
	IKinematics* Kinematics = PKinematics(Visual());
	CInifile* Ini = Kinematics ? Kinematics->LL_UserData() : nullptr;
	const char* CarSection = cNameSect_str();
	if (!CarSection)
	{
		CarSection = "car";
	}
	if (Kinematics && Ini)
	{
		UI3D.Load(Ini, Kinematics, CarSection);
	}
	else
	{
		UI3D.Unload();
	}

	if (CLevel* LevelPtr = TryLevel(); LevelPtr != nullptr && LevelPtr->CarUI3DManager != nullptr)
	{
		LevelPtr->CarUI3DManager->RegisterCar(this);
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
	if (!Value || !*Value || _SetPos(Value, 3, ','))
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

	float EmissiveScale = 1.0f;
	if (_SetPos(Value, 2, ','))
	{
		xr_string ScaleToken;
		_GetItem(Value, 2, ScaleToken);
		const char* First = ScaleToken.c_str();
		const char* Last = First + ScaleToken.size();
		if (First == Last)
		{
			return;
		}
		if (*First == '+')
		{
			++First;
			if (First == Last)
			{
				return;
			}
		}
		float ParsedScale = 1.0f;
		const auto ParseResult = CharConv::FromChars(First, Last, ParsedScale);
		if (ParseResult.ec != std::errc{} || ParseResult.ptr != Last || !std::isfinite(ParsedScale))
		{
			return;
		}
		EmissiveScale = std::clamp(ParsedScale, 0.0f, 4.0f);
	}

	using Result = IKinematics::ShaderSwitchResult;
	switch (Model->BindSurfaceShaderSwitch(Source.c_str(), Target.c_str(), EmissiveScale))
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

	DriverSteeringAnimation = ini->read_if_exists<bool>("animations", "driver_steering_animation", true);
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
			Msg("! CCar [%s]: driver_animation_type = %u does not exist, using default 0", cNameSect().c_str(), u32(DriverAnimType));
		}
	}

	if (ini->section_exist("animations") && ini->line_exist("animations", "driver_gun_animation_type"))
	{
		const u16 DriverGunAnimType = ini->r_u16("animations", "driver_gun_animation_type");
		if (DriverGunAnimType < SActorVehicleAnims::TYPES_NUMBER)
		{
			ArmedDriverAnimType = DriverGunAnimType;
		}
		else
		{
			ArmedDriverAnimType = u16(-1);
			Msg("! CCar [%s]: driver_gun_animation_type = %u does not exist, inheriting driver_animation_type", cNameSect().c_str(), u32(DriverGunAnimType));
		}
	}

	if (ini->section_exist("animations") && ini->line_exist("animations", "passenger_animation_type"))
	{
		// The value is either "type" or "type, variant": type N resolves to norm_torso_<N>_idle_<variant>. The single-number form is the old
		// config and means variant 0. Reading it with r_u16 would silently drop everything after the comma, so the pair is parsed by hand.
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
			Msg("! CCar [%s]: passenger_animation_type = \"%s\" is not \"type\" or \"type, variant\", using default 0, 0", cNameSect().c_str(), Value);
		}
		else if (PassengerAnimType < SActorVehicleAnims::PASSENGER_TYPES_NUMBER && PassengerAnimVariant < SActorVehicleAnims::PASSENGER_VARIANTS_NUMBER)
		{
			m_passenger_anim_type = u16(PassengerAnimType);
			m_passenger_anim_variant = u16(PassengerAnimVariant);
		}
		else
		{
			m_passenger_anim_type = 0;
			m_passenger_anim_variant = 0;
			Msg("! CCar [%s]: passenger_animation_type = %u, %u does not exist, using default 0, 0", cNameSect().c_str(), PassengerAnimType, PassengerAnimVariant);
		}
	}

	if (ini->section_exist("animations") && ini->line_exist("animations", "driver_animation_set"))
	{
		m_driver_anim_old = ini->r_token("animations", "driver_animation_set", DriverAnimationSetToken) != 0;
	}

	if (ini->section_exist("doors"))
	{
		m_doors_torque_factor = ini->read_if_exists<float>("doors", "open_torque_factor", m_doors_torque_factor);
		m_doors_hold_factor = ini->read_if_exists<float>("doors", "hold_torque_factor", m_doors_hold_factor);
		m_doors_hold_at_speed = ini->read_if_exists<bool>("doors", "hold_at_speed", m_doors_hold_at_speed);
		m_doors_vel_factor = ini->read_if_exists<float>("doors", "open_vel_factor", m_doors_vel_factor);
		DoorsLinearFactor = ini->read_if_exists<float>("doors", "linear_factor", 0.f);
		DoorsAngularFactor = ini->read_if_exists<float>("doors", "angular_factor", 0.f);
		// The doors table and its veh_base_doors parent are the defaults for
		// every leaf; an individual [bone_name] section still overrides them.
		m_doors_no_deactivate = ini->read_if_exists<bool>("doors", "no_deactivate", m_doors_no_deactivate);
		m_doors_use_distance = ini->read_if_exists<float>("doors", "use_distance", m_doors_use_distance);
		DoorsNoEntryExit = ini->read_if_exists<bool>("doors", "no_entry_exit", DoorsNoEntryExit);
		DoorsNoOpenInside = ini->read_if_exists<bool>("doors", "no_open_inside", DoorsNoOpenInside);
		DoorsNoOpenOutside = ini->read_if_exists<bool>("doors", "no_open_outside", DoorsNoOpenOutside);
		m_doors_spring_loaded = ini->read_if_exists<bool>("doors", "spring_loaded", m_doors_spring_loaded);
		m_doors_broken_door_handle = ini->read_if_exists<bool>("doors", "broken_door_handle", m_doors_broken_door_handle);
		m_doors_lamba_door = ini->read_if_exists<bool>("doors", "lamba_door", m_doors_lamba_door);
		if (ini->line_exist("doors", "exclusive_group"))
		{
			m_doors_exclusive_group = ini->r_string("doors", "exclusive_group");
		}
	}

	m_damage_particles.Init(this);

	LoadTireEffects();
	ReloadUI3D();
}

CInifile* CCar::Definitions()
{
	CInifile* model = smart_cast<IKinematics*>(Visual())->LL_UserData();
	CInifile* spawn = spawn_ini();
	if (spawn != nullptr && spawn->line_exist("car_definition", "driving_wheels") && spawn->line_exist("car_definition", "breaking_wheels") &&
		(model == nullptr || !model->line_exist("car_definition", "driving_wheels") || !model->line_exist("car_definition", "breaking_wheels")))
	{
		return spawn;
	}
	return model;
}

void CCar::LoadBoneMap()
{
	IKinematics* pKinematics = smart_cast<IKinematics*>(Visual());
	CInifile* ini = Definitions();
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
		LoadDoorDefinitions(ini, pKinematics);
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
#ifndef IXRAY_PHYSICS_BOX3D
	m_pPhysicsShell->PIsland()->MarkVehicle();
#endif
	ApplySpawnIniToPhysicShell(&po->spawn_ini(),m_pPhysicsShell,false);
	ApplySpawnIniToPhysicShell(pK->LL_UserData(),m_pPhysicsShell,false);
}

void CCar::Init()
{
	SettledWheelStep = 0.f;
	CPHCollisionDamageReceiver::Init();

	IKinematics* pKinematics=smart_cast<IKinematics*>(Visual());
	CInifile* ini = Definitions();

	SetCollisionHitThreshold(ini->read_if_exists<float>("car_definition", "collision_hit_threshold", 1.f));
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
		const float LinearFactor = ini->read_if_exists<float>("air_resistance", "linear_factor", 1.f);
		const float AngularFactor = ini->read_if_exists<float>("air_resistance", "angular_factor", 1.f);
		PPhysicsShell()->SetAirResistance(default_k_l * LinearFactor, default_k_w * AngularFactor);
		m_downforce = ini->read_if_exists<float>("air_resistance", "downforce", m_downforce);
	}
	PPhysicsShell()->set_DynamicScales(1.f, 1.f);
	SAllDDOParams disable_params;
	disable_params.Load(ini);
	m_pPhysicsShell->set_DisableParams(disable_params);

	auto ForEachBone = [ini, pKinematics](const char* Section, const char* Key, auto&& Callback)
	{
		if (!ini->line_exist(Section, Key))
			return;

		const char* Value = ini->r_string(Section, Key);
		string128 Name;
		for (int Index = 0, Count = _GetItemCount(Value); Index < Count; ++Index)
		{
			_GetItem(Value, Index, Name);
			Callback(Name, pKinematics->LL_BoneID(Name));
		}
	};

	ForEachBone("car_definition", "steer", [&](const char* Name, u16 BoneID)
	{
		m_steers.push_back(BoneID);
		string128 FactorKey;
		xr_sprintf(FactorKey, "%s_factor", Name);
		if (ini->line_exist("car_definition", FactorKey))
		{
			m_steer_factor = ini->r_float("car_definition", FactorKey);
			pKinematics->LL_GetBoneInstance(BoneID).set_callback(bctCustom, cb_Steer_factor, this);
		}
		else
		{
			pKinematics->LL_GetBoneInstance(BoneID).set_callback(bctCustom, cb_Steer, this);
		}
	});
	ForEachBone("lights", "indoorlightdoors", [this](const char*, u16 BoneID) { m_indoor_l_available_doors.push_back(BoneID); });
	m_steer_angle=0.f;
	TrackSteering = 0.f;
	TrackPivotInput = 0.f;
	TrackPivotSpeed = 0.f;
	TrackOuterSpeed = 0.f;
	TracksSynchronized = false;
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
	m_explosion_delay = ini->read_if_exists<float>("car_definition", "time_to_explosion",
		m_zero_health_explosion_timer ? 0.f : 120.f);
	CDelayedActionFuse::Initialize(m_explosion_delay,
		m_zero_health_explosion_timer ? 0.f : CDamagableItem::DamageLevelToHealth(2));
	for (auto& Wheel : m_wheels_map)
	{
		Wheel.second.Init();
		Wheel.second.CDamagableHealthItem::Init(0.f, 2);
	}

	// Use intact geometry so a flat tire cannot change the calibration of other wheels.
	const auto AverageWheelRadius = [](const auto& Wheels)
	{
		double RadiusSum = 0.0;
		size_t Count = 0;
		for (const auto& Wheel : Wheels)
		{
			const float Radius = Wheel.pwheel->collision_radius;
			if (std::isfinite(Radius) && Radius > EPS)
			{
				RadiusSum += Radius;
				++Count;
			}
		}
		return Count ? float(RadiusSum / double(Count)) : 1.f;
	};

	m_ref_radius = ini->read_if_exists<float>("car_definition", "reference_radius", 0.f);
	if (!std::isfinite(m_ref_radius) || m_ref_radius <= EPS)
	{
		m_ref_radius = AverageWheelRadius(m_driving_wheels);
	}

	for (auto& Wheel : m_driving_wheels)
		Wheel.Init();

	if (TrackDrive || TrackTurnFactor > 0.f || TrackTurnSpeedDelta > 0.f)
	{
		bool HasLeft = false;
		bool HasRight = false;
		for (auto& Wheel : m_driving_wheels)
		{
			const float X = bones_bind_forms[Wheel.pwheel->bone_id].c.x;
			Wheel.TrackSide = X < -EPS_L ? -1.f : (X > EPS_L ? 1.f : 0.f);
			HasLeft |= Wheel.TrackSide < 0.f;
			HasRight |= Wheel.TrackSide > 0.f;
		}
		if (!HasLeft || !HasRight)
		{
			Msg("! [car_tracks] %s needs driving wheels on both sides for track drive or steering", cNameVisual().c_str());
			TrackTurnFactor = 0.f;
			TrackTurnSpeedDelta = 0.f;
			TrackDrive = false;
		}
	}

	const float BrakeRadius = AverageWheelRadius(m_breaking_wheels);
	for (auto& Wheel : m_breaking_wheels)
	{
		if (TrackDrive)
		{
			const float X = bones_bind_forms[Wheel.pwheel->bone_id].c.x;
			Wheel.TrackSide = X < -EPS_L ? -1.f : (X > EPS_L ? 1.f : 0.f);
		}
		Wheel.Init(BrakeRadius);
	}

	for (auto& Wheel : m_steering_wheels)
		Wheel.Init();
	for (auto& Exhaust : m_exhausts)
		Exhaust.Init();
	b_awd = true;
	for (auto& Wheel : m_wheels_map)
	{
		if (!Wheel.second.WheelFlags.test(SWheel::eWheelType::wheel_drive))
			b_awd = false;
	}
	for (auto& Door : m_doors)
	{
		Door.second.Init();
		Door.second.CDamagableHealthItem::Init(0.f, 1);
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
	TrackPivotInput = 0.f;
	e_state_drive = neutral;
	if ((fwp || bkp) && !IsPedalCoast())
		m_current_engine_power = EnginePower();

	for (auto& i : m_wheels_map)
	{
		i.second.Neutral();
	}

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
	if(!b_clutch||!b_engine_on) return;
	for (auto& i : m_driving_wheels)
	{
		i.Drive();
	}
	e_state_drive = drive;
}

void CCar::SteerRight()
{
	m_steer_start_time = Device.fTimeGlobal;
	b_wheels_limited=true;
	for (auto& i : m_steering_wheels)
	{
		i.SteerRight();
	}
	e_state_steer=right;
}

void CCar::SteerLeft()
{
	m_steer_start_time = Device.fTimeGlobal;
	b_wheels_limited=true;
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

void CCar::ResetBreakingTimer()
{
	m_break_start = Device.fTimeGlobal;
	if (m_break_abs && m_break_abs_individual)
	{
		for (auto& i : m_breaking_wheels)
		{
			i.pwheel->collision_params.break_start = Device.fTimeGlobal;
		}
	}
}

void CCar::StartBreaking()
{
	if(!b_breaks)
	{
		b_breaks = true;
		ResetBreakingTimer();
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
		PlaySoundEvent(SoundEventBrakeRelease);
	b_breaks = false;
}
const char* CCar::SteerStateName() const
{
	return e_state_steer == left ? "Left" : (e_state_steer == right ? "Right" : "Idle");
}

void CCar::SetSteeringInput(bool LeftPressed, bool RightPressed)
{
	lsp = LeftPressed;
	rsp = RightPressed;
	const eStateSteer Direction = lsp == rsp ? idle : (lsp ? left : right);

	// The first press may precede the first hold event on a sleeping shell.
	if (Direction != idle && m_pPhysicsShell && m_pPhysicsShell->isActive() && !m_pPhysicsShell->isEnabled())
	{
		m_pPhysicsShell->Enable();
	}

	// Repeated input must not restart the nonlinear steering ramp.
	if (Direction == e_state_steer)
	{
		return;
	}

	switch (Direction)
	{
	case left:
		SteerLeft();
		break;
	case right:
		SteerRight();
		break;
	case idle:
		SteerIdle();
		if (IsPedalCoast())
		{
			CoastWithBothPedals();
		}
		break;
	}
	UpdateSteerAnimation();
}

void CCar::CoastWithBothPedals()
{
	Unclutch();
	b_burnout = false;
	fwpbkp = false;
	if (b_breaks)
	{
		StopBreaking();
	}
	NeutralDrive();
	if (brp)
	{
		HandBreak();
	}
	m_brake_effects_active = HasBrakingWheels();
}

void CCar::PressBothPedals()
{
	if (HasCombinedPedals())
	{
		// Keep the current belt motors engaged until the pivot takes over.
		if (!IsTrackPivot())
		{
			CoastWithBothPedals();
		}
		return;
	}
	Unclutch();
	NeutralDrive();
}

void CCar::PressForward()
{
	if (bkp)
	{
		fwp = true;
		PressBothPedals();
		return;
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
		bkp = true;
		PressBothPedals();
		return;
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
	TrackPivotInput = 0.f;
	HandBreak();
	brp = true;
	m_brake_effects_active = HasBrakingWheels();
	RefreshStopLights();
}

void CCar::DriveBack()
{
	Clutch();
	Transmission(0, ETransmissionStage::SwitchDown);
	Drive();
}
void CCar::DriveForward()
{
	Clutch();
	if (0 == CurrentTransmission()) Transmission(1, ETransmissionStage::SwitchUp);
	Drive();
}
void CCar::ReleaseForward()
{
	if (HasCombinedPedals())
	{
		// Re-evaluate the remaining pedal against actual motion before engaging reverse.
		TrackPivotInput = 0.f;
		b_burnout = false;
		fwp = fwpbkp = false;
		StopBreaking();
		PressBack();
		if (brp)
		{
			HandBreak();
		}
		return;
	}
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
	fwpbkp = false;
	fwp = false;
}
void CCar::ReleaseBack()
{
	if (HasCombinedPedals())
	{
		TrackPivotInput = 0.f;
		b_burnout = false;
		bkp = fwpbkp = false;
		StopBreaking();
		PressForward();
		if (brp)
		{
			HandBreak();
		}
		return;
	}
	if (b_breaks)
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
	fwpbkp = false;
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

			if (e_state_drive == drive && !brp)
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
	PROF_EVENT("Car.PhTune");
#ifndef IXRAY_PHYSICS_BOX3D
	// ODE takes the shell out of the active list after all its bodies stop.
	if (!m_pPhysicsShell || (!m_pPhysicsShell->isEnabled() && m_pPhysicsShell->isFullActive()))
	{
		return;
	}
#endif
#if defined(DEBUG) || defined(DEBUG_DRAW)
	if (!rs_car_anti_gravity)
		return;
#endif

	const float Acceleration = AntiGravityAccel();
	for (u16 Index = m_pPhysicsShell->get_ElementsNumber(); Index != 0; --Index)
	{
		CPhysicsElement* Element = m_pPhysicsShell->get_ElementByStoreOrder(Index - 1);
#ifdef IXRAY_PHYSICS_BOX3D
		if (Element->isActive() && Element->isEnabled())
#else
		// ODE wakes every body in the active island after PhTune, before applying gravity.
		if (Element->isActive() && Element->get_ApplyByGravity())
#endif
		{
			Element->applyForce(0.f, Element->getMass() * Acceleration, 0.f);
		}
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

void CCar::CollectEmitterPoints(xr_vector<SEmitterPoint>& Out)
{
	Out.clear();
	const Fmatrix& CarXform = XFORM();

	auto AddPoint = [&Out](const Fvector& Position, shared_str Label, bool IsParticle)
	{
		if (!std::isfinite(Position.x) || !std::isfinite(Position.y) || !std::isfinite(Position.z))
			return;
		SEmitterPoint Point;
		Point.Position = Position;
		Point.Label = Label;
		Point.IsParticle = IsParticle;
		Out.push_back(Point);
	};

	if (m_car_sound != nullptr)
	{
		Fvector Position;
		CarXform.transform_tiny(Position, m_car_sound->relative_pos);
		AddPoint(Position, "sound position", false);

		if (m_car_sound->RelativeEnginePositionSet)
		{
			CarXform.transform_tiny(Position, m_car_sound->relative_engine_pos);
			AddPoint(Position, "engine sound position", false);
		}

		if (m_car_sound->ExhaustsSoundPosition.IsActive())
		{
			CarXform.transform_tiny(Position, m_car_sound->ExhaustsSoundPosition.LocalPosition);
			AddPoint(Position, "exhaust sound position", false);
		}
	}

	IKinematics* Kinematics = PKinematics(Visual());
	if (Kinematics == nullptr)
	{
		return;
	}

	const u16 BoneCount = Kinematics->LL_BoneCount();
	u32 ExhaustIndex = 0;
	for (const SExhaust& Exhaust : m_exhausts)
	{
		++ExhaustIndex;
		if (Exhaust.bone_id == BI_NONE || Exhaust.bone_id >= BoneCount)
			continue;

		Fvector Position;
		CarXform.transform_tiny(Position, Kinematics->LL_GetBoneInstance(Exhaust.bone_id).mTransform.c);
		AddPoint(Position, shared_str().printf("exhaust %u", ExhaustIndex), true);
	}

	TParticlesPlayer* Particles = GetComponent<TParticlesPlayer>();
	const auto AddParticleBones = [&](const xr_vector<u16>& Bones, u32 Group)
	{
		u32 BoneIndex = 0;
		for (u16 BoneId : Bones)
		{
			++BoneIndex;
			if (BoneId == BI_NONE || BoneId >= BoneCount)
				continue;

			Fvector Position;
			bool Resolved = false;
			if (Particles != nullptr)
			{
				if (TParticlesPlayer::SBoneInfo* Info = Particles->get_nearest_bone_info(Kinematics, BoneId))
				{
					TParticlesPlayer::GetBonePos(this, Info->index, Info->offset, Position);
					Resolved = true;
				}
			}
			if (!Resolved)
			{
				const Fvector BoneOrigin = Kinematics->LL_GetBoneInstance(BoneId).mTransform.c;
				CarXform.transform_tiny(Position, BoneOrigin);
			}

			if (Bones.size() == 1)
				AddPoint(Position, shared_str().printf("particles %u", Group), true);
			else
				AddPoint(Position, shared_str().printf("particles %u.%u", Group, BoneIndex), true);
		}
	};

	AddParticleBones(m_damage_particles.bones1, 1);
	AddParticleBones(m_damage_particles.bones2, 2);
	AddParticleBones(m_damage_particles.bones3, 3);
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
	ExhaustRefreshFrame = u32(-1);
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

void CCar::UpdateExhausts(bool UpdateTransforms)
{
	if (!b_engine_on || m_exhausts.empty())
	{
		return;
	}

	const bool Damaged = IsDamagedExhaust();
	const bool Refresh = ExhaustRefreshFrame != Device.dwFrame || ExhaustRefreshDamaged != Damaged;
	if (!Refresh && !UpdateTransforms)
	{
		return;
	}

	PROF_EVENT("Car.Exhausts");
	PROF_TAG("Refreshes", Refresh ? u32(m_exhausts.size()) : 0u);
	ExhaustRefreshFrame = Device.dwFrame;
	ExhaustRefreshDamaged = Damaged;
	for (SExhaust& Exhaust : m_exhausts)
	{
		// Restarting already updates the parent before Play.
		const bool Updated = Refresh && Exhaust.Refresh();
		if (UpdateTransforms && !Updated)
		{
			Exhaust.Update();
		}
	}
}

void CCar::ClearExhausts()
{
	for (auto& i : m_exhausts)
	{
		i.Clear();
	}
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

		const ETrunkAction TrunkAction = GetTrunkAction(pos, dir);
		if (TrunkAction != ETrunkAction::None)
		{
			if (TrunkAction == ETrunkAction::Inventory)
			{
				ShowTrunk();
			}
			else if (auto DoorIt = m_doors.find(m_bone_trunk); DoorIt != m_doors.end())
			{
				if (DoorIt->second.recursive_door)
				{
					// Preserve sequence/lock handling; do not toggle one leaf alone.
					GetNearestDoor(pos, dir);
				}
				else
				{
					if (TrunkAction == ETrunkAction::Open)
					{
						DoorIt->second.Open();
					}
					else
					{
						DoorIt->second.Close();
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
			collide::ray_defs	Q(pos, dir, Radius(), CDB::OPT_ONLYNEAREST, collide::rqtObject);
			if (g_pGameLevel->ObjectSpace.RayQuery(RQR,collidable.model,Q))
			{
				for (auto I = RQR.results.begin(); I != RQR.results.end(); ++I)
				{
					if(I->range <= 1.5f)
					{
						m_pending_seat = SelectEntrySeat(Fvector().add(pos, foot_pos).mul(0.5f));
						return true;
					}
				}
			}
		}
		SDoor* AimedDoor = GetNearestDoor(pos, dir);
		if (AimedDoor != nullptr)
		{
			if (AimedDoor->joint && AimedDoor->IsDistOfSight(pos) && CanOperateDoor(*AimedDoor, false))
			{
				AimedDoor->Use();
				if (AimedDoor->state != SDoor::broken)
					return false;
			}
		}
		if (SDoor* EnterDoor = GetEnterDoor(pos, dir, foot_pos, AimedDoor))
		{
			m_pending_seat = SelectEntrySeat(EnterDoor->GetCollisionCenter());

			// Check the view attach_Actor() is about to apply, not active_camera:
			// after a save load the car is back on the constructor's first-person
			// object while saved_camera still holds the third-person view, so
			// active_camera would skip the auto-close on the first entry.
			if (saved_camera != EctFirstCam)
				CloseEnterableDoors();
			return true;
		}
		return false;
	}
	else
	{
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
				const bool NeedsOpening = LastDoor->joint != nullptr &&
					(LastDoor->state != CCar::SDoor::opened || !LastDoor->IsFullyOpen());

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
		if (CanOperateDoor(*Door, true))
			Door->Use();

		if (Door->state != SDoor::broken)
			return false;
	}

	if(Owner())
		return Exit(pos,dir);

	return false;

}

void CCar::ResetKeys()
{
	TrackPivotInput = 0.f;
	b_auto_transmission_stop = false;
	bkp=false;
	fwp=false;
	lsp=false;
	rsp=false;
	fwpbkp=false;
	m_camera_aim_held = false;
	m_camera_aim_factor = 0.f;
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
		const float TrackBias = TrackDrive ? TrackServiceBrakeBias() : 0.f;
		for (auto& Wheel : m_breaking_wheels)
		{
			Wheel.Break(k, TrackBias);
		}
		if((fwp && GetVelocity().dotproduct(Fvector(XFORM().k).invert())<EPS_L))
		{
			StopBreaking();
			DriveForward();
		}
		if(bkp && GetVelocity().dotproduct(XFORM().k)<EPS_L)
		{
			StopBreaking();
			DriveBack();
		}
	}
}

void CCar::Burnout()
{
	DriveForward();
	// Burnout brakes the non-driven wheels and raises the common brake flag,
	// so the brake timer must start here as well. Otherwise the dashboard sees
	// a huge elapsed brake time and never raises brakes_pressure.
	if (!b_breaks)
	{
		ResetBreakingTimer();
	}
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
	PROF_EVENT("Car.PhDataUpdate");
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
	if (CollisionTrace || ph_console::CarCollisionDebug())
	{
		CarCollisionDebug::Finish(*this, step);
	}
#endif
#ifdef IXRAY_TRACE
	if (g_TraceRecorder.HasChannel(Trace::ChannelCpu))
	{
		static_cast<CLevel&>(OwningLevel()).CarTrace.PhysicsUpdates.fetch_add(1, std::memory_order_relaxed);
	}
#endif
	UpdatePhDataObjects(step);
	UpdateEngineAndBrakes(step);
	UpdateDoorState();
	UpdateTransmissionState();
	UpdateSlipSliding();
	UpdateWheelieBoost();
	UpdateDriftBoost();
	UpdateEngineShake();
	UpdateSteeringWheels();
	const bool SteeringTracks = (TrackTurnFactor > 0.f || TrackTurnSpeedDelta > 0.f) && step > 0.f && (TrackSteering != 0.f || e_state_steer != idle);
	if (SteeringTracks)
	{
		AdvanceTrackSteering(step);
	}

	// Doors, turrets, repair and input above may have woken the shell.
	const bool Sleeping = CanUseSleepingWheels();
#ifdef DEBUG_DRAW
	if (SettledAntiGravity != rs_car_anti_gravity)
	{
		SettledAntiGravity = rs_car_anti_gravity;
		SettledWheelStep = 0.f;
	}
#endif
	bool Slip = false;
	TracksSynchronized = false;
	TrackTargetYaw = 0.f;
	TrackAssistTorque = 0.f;
	if (Sleeping && SettledWheelStep == step && step > 0.f)
	{
		UpdateSleepingWheels(step);
	}
	else
	{
		StabilizeWheelAxes();
		if (TrackDrive)
		{
			TracksSynchronized = SynchronizeTracks(step);
		}
		Slip = UpdateWheelPhysics(step, Sleeping);
	}
	if (SteeringTracks)
	{
		UpdateTrackSteering();
	}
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

void CCar::UpdatePhDataObjects(float Step)
{
	PROF_EVENT("Car.UpdatePhDataObjects");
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

	for (CCarTurret* CWPB : m_car_weapons)
	{
		CWPB->PhDataUpdate();
	}

	// Enabling an element calls CPHShell::EnableObject(), which wakes the
	// whole car. Only do it when the body is actually disabled, otherwise a
	// parked car with a character on it never gets a chance to settle.
	if (m_pPhysicsShell && m_pPhysicsShell->isEnabled())
	{
		auto WakeMovingJoint = [](auto& Part)
		{
			if (!Part.joint || !Part.joint->bActive)
				return;

			float LoLimit, HiLimit;
			Part.joint->GetLimits(LoLimit, HiLimit, 0);
			const float Angle = Part.joint->GetAxisAngle(0);
			if (Angle <= LoLimit || Angle >= HiLimit)
				return;

			CPhysicsElement* Element = Part.joint->PSecond_element();
			if (Element && Element->isActive() && !Element->isEnabled())
				Element->Enable();
		};
		for (SEngineDoor& Door : engine_door)
		{
			Door.Update(b_engine_on, Step);
		}
		for (auto& Hideaway : headlight_hideaways)
			WakeMovingJoint(Hideaway);
	}
}

void CCar::UpdateTransmissionState()
{
	PROF_EVENT("Car.UpdateTransmissionState");
	float delay = m_transmission_switch_delay;
	if (m_nitro_engage)
	{
		delay *= m_nitro_switch_boost;
	}

	if (Device.fTimeGlobal > m_transmission_switch_time + delay && IsTransmissionSwitching())
	{
		if (m_transmission_stage == ETransmissionStage::SwitchUp)
		{
			m_sound_effect = 0.f;
		}

		m_transmission_stage = ETransmissionStage::Drive;
		PlaySoundEvent(SoundEventGas);
		if (e_state_drive == drive && m_sound_state_after_switch && Device.fTimeGlobal - m_engine_drive_time > 1.1f * delay)
		{
			m_engine_state_scale_last = std::max(m_engine_state_scale_last, m_sound_state_after_switch);
		}
	}
}

void CCar::UpdateSlipSliding()
{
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
		Slip = fabsf(Velocity.dotproduct(XFORM().i)) / Speed;
	}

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

void CCar::UpdateReturnBones(float step)
{
	if (!m_pPhysicsShell || !m_pPhysicsShell->isActive() || step <= 0.f)
		return;

	if (return_bones.empty())
		return;

	// setTorque() overwrites the body torque and ODE keeps it until the next
	// setTorque() call. Always apply a value for every return element, even
	// zero, so torque from the previous step is not left running.
	PROF_EVENT("Car.ReturnBones");
	PROF_TAG("Elements", u32(ReturnTorques.size()));
	for (ReturnTorque& Entry : ReturnTorques)
	{
		Entry.Torque.set(0.f, 0.f, 0.f);
	}

	for (SReturnBone& ReturnBone : return_bones)
	{
		CPhysicsJoint* Joint = ReturnBone.joint;
		CPhysicsElement* Element = ReturnBone.element;
		if (Element == nullptr)
			continue;

		Fvector& Torque = ReturnTorques[ReturnBone.TorqueIndex].Torque;

		if (Joint == nullptr || !Joint->bActive || !Element->isActive())
		{
			ReturnBone.has_previous_angle = false;
			continue;
		}

		// Hinge2 exposes the wheel spin rate instead of a second angle, sliders
		// return a linear position and balls report no angle at all.
		if (Joint->eType != CPhysicsJoint::hinge && Joint->eType != CPhysicsJoint::full_control)
			continue;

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
	for (const ReturnTorque& Entry : ReturnTorques)
	{
		if (Entry.Element != nullptr)
		{
			Entry.Element->setTorqueNoWake(Entry.Torque);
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
		SteeringHistory.Push(m_steer_angle, physics_world()->StepsNum(), fixed_step);
		m_wheel_angle = SteerAngle;
		VERIFY(_valid(m_steer_angle));
		VERIFY(_valid(m_wheel_angle));
#ifdef IXRAY_TRACE
		if (g_TraceRecorder.HasChannel(Trace::ChannelCpu) && OwnerActor() && IsDriverSeat())
		{
			CTraceScope Scope("Car.Steering");
			const SWheelSteer& Steering = m_steering_wheels.front();
			CPhysicsJoint* Joint = Steering.pwheel->joint;
			string256 Text;
			xr_sprintf(Text, "state=%s L=%d R=%d awake=%d centered=%d angle=%.6f lo=%.6f hi=%.6f motor=%.6f",
				SteerStateName(), int(lsp), int(rsp), int(m_pPhysicsShell && m_pPhysicsShell->isEnabled()),
				int(Steering.Center == SWheelSteer::CenterState::Held), Joint->GetAxisAngle(0),
				Joint->GetNativeParam(CPhysicsJoint::EParam::LoStop, 0), Joint->GetNativeParam(CPhysicsJoint::EParam::HiStop, 0),
				Joint->GetNativeParam(CPhysicsJoint::EParam::Velocity, 0));
			g_TraceRecorder.ScopeText(Text);
		}
#endif
	}
	for (const auto& Suspension : m_suspension_params)
	{
		if (!Suspension->steer || Suspension->second_wheel != BI_NONE)
		{
			continue;
		}
		const auto Wheel = bone_map.find(Suspension->first_wheel);
		if (Wheel != bone_map.end() && Wheel->second.joint != nullptr)
		{
			Suspension->SteeringHistory.Push(Wheel->second.joint->GetAxisAngle(0), physics_world()->StepsNum(), fixed_step);
		}
	}
}

void CCar::ResetVisualSteering()
{
	const u64 Step = physics_world()->StepsNum();
	m_steer_angle = m_steering_wheels.empty() ? 0.f : m_steering_wheels.front().GetSteerAngle();
	SteeringHistory.Reset(m_steer_angle, Step, fixed_step);
	VisualSteerAngle = m_steer_angle;
	for (const auto& Suspension : m_suspension_params)
	{
		const auto Wheel = bone_map.find(Suspension->first_wheel);
		const float Angle = Suspension->steer && Suspension->second_wheel == BI_NONE &&
			Wheel != bone_map.end() && Wheel->second.joint != nullptr ? Wheel->second.joint->GetAxisAngle(0) : 0.f;
		Suspension->SteeringHistory.Reset(Angle, Step, fixed_step);
		Suspension->VisualSteerAngle = Angle;
	}
}

void CCar::UpdateVisualSteering()
{
	// Match the shell's previous/current pose, including slow motion and frames
	// with zero or multiple physics steps. Do not advance either history here.
	const float Factor = fixed_step > 0.f ? physics_world()->FrameTime() / fixed_step : 1.f;
	VisualSteerAngle = SteeringHistory.Evaluate(Factor);
	for (const auto& Suspension : m_suspension_params)
	{
		Suspension->VisualSteerAngle = Suspension->SteeringHistory.Evaluate(Factor);
	}
}

void CCar::StabilizeWheelAxes()
{
	PROF_EVENT("Car.StabilizeWheelAxes");
	for (auto& WheelEntry : m_wheels_map)
	{
		SWheel& Wheel = WheelEntry.second;
		if (!Wheel.inited || !Wheel.joint) continue;

		CPhysicsElement* WheelElement = Wheel.joint->PSecond_element();
		if (!WheelElement->HasBody()) continue;

		if (!Wheel.joint->HasNativeJoint() || !Wheel.joint->IsWheelJoint()) continue;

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

		Fvector Axis1, Axis2;
		Wheel.joint->GetAxisDirDynamic(0, Axis1);
		Wheel.joint->GetAxisDirDynamic(1, Axis2);

		const float Dot = Axis1.dotproduct(Axis2);
		if (std::abs(Dot) < 1e-4f) continue;

		Fvector Axis;
		Axis.crossproduct(Axis1, Axis2);
		if (Axis.square_magnitude() < 1e-12f) continue;
		Axis.normalize();

		float DotClamped = Dot;
		clamp(DotClamped, -1.f, 1.f);
		float Angle = asinf(DotClamped);
		clamp(Angle, -0.2f, 0.2f);

		// The hinge row works at velocity level, so a fast-spinning wheel at
		// 50 Hz still ends the step with a small axle tilt. Project the spin
		// axis back onto the plane perpendicular to the steering axis before
		// the next step and before the HUD reads the joint. The correction is
		// around Axis1 x Axis2 and does not change the steering angle. This
		// path is only for wheels without play; the play band is owned by the
		// joint stop above.
		WheelElement->RotateBody(Axis, Angle);
	}
}

void CCar::UpdateSteerAnimation()
{
	CActor* Driver = OwnerActor();
	if (Driver == nullptr || !IsDriverSeat())
		return;

	s8 NewState = 0;
	if (DriverSteeringAnimation && e_state_steer == right)
		NewState = 1;
	else if (DriverSteeringAnimation && e_state_steer == left)
		NewState = -1;

	if (NewState == m_steer_anim_state)
		return;

	m_steer_anim_state = NewState;
	Driver->steer_Vehicle(float(NewState));
}

bool CCar::CanUseSleepingWheels()
{
#ifdef IXRAY_PHYSICS_BOX3D
	// Updating suspension parameters can wake Box3D motors.
	return false;
#else
	if (!m_pPhysicsShell || m_pPhysicsShell->isEnabled() || !m_pPhysicsShell->isFullActive())
	{
		return false;
	}

	return !Owner() && m_net_owner == ALife::INVALID_OBJECT_ID && !b_engine_on && !b_starting &&
		!m_repairing && !m_has_saved_runtime_state &&
		e_state_drive == neutral && e_state_steer == idle && !fwp && !bkp && !b_breaks &&
		!m_nitro_engage && !IsTransmissionSwitching() && !mb_traction && m_doors_update.empty() &&
		!b_start_open_recursive && !b_start_close_recursive;
#endif
}

float CCar::UpdateRainFriction()
{
	const float Loss = m_wheels_map.empty() ? 0.f : CalculateRainFrictionLoss();
	RoadIsWet = Loss > WetRoadMinFrictionLoss;
	return 1.f - clampr(Loss * RainFrictionLossScale, 0.f, 1.f);
}

void CCar::UpdateSleepingWheels(float StepSeconds)
{
	PROF_EVENT("Car.SleepingWheels");
#ifdef IXRAY_TRACE
	if (g_TraceRecorder.HasChannel(Trace::ChannelCpu))
	{
		static_cast<CLevel&>(OwningLevel()).CarTrace.SleepingWheelUpdates.fetch_add(1, std::memory_order_relaxed);
	}
#endif
	// The first contact on wake reads the previous step's grip and tire heat.
	const float RainFrictionFactor = UpdateRainFriction();
	const u64 PhysicsStep = physics_world()->StepsNum();
	for (auto& Entry : m_wheels_map)
	{
		SWheel& Wheel = Entry.second;
		Wheel.UpdateTireHeat(PhysicsStep, StepSeconds);
		// Spawn and parking set brp. Preserve the full path's final motor
		// target after UpdateEngineAndBrakes reapplies the handbrake.
		if (brp)
		{
			UpdateWheelAirborneFriction(Wheel);
		}
		Wheel.collision_params.friction_rain_factor = RainFrictionFactor;
	}
}

bool CCar::UpdateWheelPhysics(float StepSeconds, bool CheckForSleep)
{
	PROF_EVENT("Car.Wheels");
	PROF_TAG("Wheels", u32(m_wheels_map.size()));
	bool Slip = false;

	IKinematics* Kinematics = PKinematics(Visual());
	if (OwnerActor())
	{
		PROF_EVENT("Car.CalculateBones");
		Kinematics->CalculateBones(TRUE);
	}

	const float RainFrictionFactor = UpdateRainFriction();

	const Fvector Velocity = GetVelocity();
	WheelStepData Data{};
	Data.SpeedKmH = Velocity.magnitude() * 3.6f;
	Data.SlipAlpha = m_friction_slip_speed * 5.f * fixed_step * FixedStepCompensation;
	Data.GripRecovery = m_friction_slip_speed * (1.f - std::min(m_friction_spin_factor, m_friction_slip_factor)) * fixed_step * 350.f;
	Data.SecondaryGripRecovery = m_friction_slip_speed * (1.f - std::min(m_friction2_spin_factor, m_friction2_slip_factor)) * fixed_step * 350.f;
	Data.SpinSlipEnabled = m_wheels_spin_factor_start > 0.f && m_wheels_spin_factor_stop > 0.f;
	Data.SlideSlipEnabled = m_slip_sliding_threshold > 0.f;
	Data.SpeedSlipEnabled = m_vel_sliding_threshold > 0.f;
	Data.SlidingThresholdMps = m_vel_sliding_threshold * (1.f / 3.6f);
	if (m_downforce && !m_wheels_map.empty() && Data.SpeedKmH > 1.f && Velocity.dotproduct(XFORM().k) > 0.f)
	{
		Fvector Direction = Velocity;
		safe_normalize(Direction);
		Fvector ForwardDiff, BackwardDiff;
		ForwardDiff.sub(XFORM().k, Direction);
		BackwardDiff.sub(Fvector(XFORM().k).invert(), Direction);
		Data.ApplyDownforce = true;
		Data.DownforceSpeed = Data.SpeedKmH * 0.00002f * m_downforce;
		Data.DirectionFactor = 0.5f * std::abs(ForwardDiff.magnitude() - BackwardDiff.magnitude());
		clamp(Data.DirectionFactor, 0.f, 1.f);
		Data.WheelWeight = (m_pPhysicsShell->getMass() / m_wheels_map.size()) * physics_world()->Gravity();
		Data.Down.invert(XFORM().j);
	}

	const u64 PhysicsStep = physics_world()->StepsNum();

	for (auto& WheelEntry : m_wheels_map)
	{
		SWheel& Wheel = WheelEntry.second;
		if (Wheel.TireTrailStep != u64(-1) && Wheel.TireTrailStep != PhysicsStep)
		{
			Wheel.CheckTireTrailGap(PhysicsStep, StepSeconds);
		}
		Wheel.UpdateTireHeat(PhysicsStep, StepSeconds);

		if (const u32 Generation = Wheel.Tire.GetGeneration())
		{
			if (Wheel.Tire.Step == PhysicsStep && Wheel.Tire.Contacts.Generation == Generation)
			{
				Kinematics->SetTireContacts(Wheel.bone_id, Wheel.Tire.Contacts);
			}
			else if (Wheel.collision_element && Wheel.collision_element->isEnabled())
			{
				// Only release active wheels. Sleeping wheels retain contacts within this generation.
				Kinematics->SetTireContacts(Wheel.bone_id, IKinematics::TireContacts{ Generation });
			}
		}

		if (Wheel.joint && Wheel.joint->bActive)
		{
			const float PreviousSpring = Wheel.spring_last;
			const float PreviousDamping = Wheel.damping_last;
			UpdateWheelSuspension(Wheel, Kinematics);
			UpdateWheelDownforce(Wheel, Data);
			if (CheckForSleep && (PreviousSpring != Wheel.spring_last || PreviousDamping != Wheel.damping_last))
			{
				CheckForSleep = false;
			}
		}
		else
		{
			Wheel.SuspensionImpactId = 0;
		}

		UpdateWheelTireSound(Wheel, Data.SpeedKmH);

		if (Wheel.joint && Wheel.joint->bActive)
		{
			Slip |= UpdateWheelTraction(Wheel, Data);
		}

		UpdateWheelTractionTimeout(Wheel);
		UpdateWheelAirborneFriction(Wheel);
		Wheel.collision_params.friction_rain_factor = RainFrictionFactor;

		// Let contact timeouts, tire sounds and grip recovery finish on the full path.
		if (CheckForSleep)
		{
			const auto& Contact = Wheel.collision_params;
			CheckForSleep = Device.dwTimeGlobal - Contact.last_contact_time > TireSoundContactTimeoutMs && !Contact.traction &&
				Contact.friction_slip_factor == 1.f && Contact.friction2_slip_factor == 1.f;
		}
	}

	SettledWheelStep = CheckForSleep && !Slip && !Data.ApplyDownforce ? StepSeconds : 0.f;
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

Fbox CCar::GetActiveElementBounds(const Fmatrix& ToLocal)
{
	// get_box() walks every shell element, including deactivated doors whose
	// geometry may already be gone. Build the box from active elements only.
	Fbox Bounds;
	Bounds.invalidate();
	const u16 Count = m_pPhysicsShell->get_ElementsNumber();
	for (u16 i = 0; i < Count; ++i)
	{
		CPhysicsElement* Element = m_pPhysicsShell->get_ElementByStoreOrder(i);
		if (Element == nullptr || !Element->isActive() || !Element->HasBody())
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
					ToLocal.transform_tiny(Corner);
					Bounds.modify(Corner);
				}
			}
		}
	}
	return Bounds;
}

Fvector CCar::ActivateShapeIgnoringSelf(const Fmatrix& Form, Fvector Size, Fvector Center)
{
	const bool MainCollision = !m_pPhysicsShell->IsCollisionDisabled();
	m_pPhysicsShell->DisableCollision();

	Fvector Result;
	ActivateShapePhysShellHolder(this, Form, Size, Center, Result);

	if (MainCollision)
		m_pPhysicsShell->EnableCollision();
	return Result;
}

void CCar::ResolveLoadPenetration()
{
	if (m_pPhysicsShell == nullptr)
		return;

	Fbox LoadBounds = BoundingBox();

	Fmatrix InvCar;
	InvCar.invert(XFORM());
	Fbox PhysicalBounds = GetActiveElementBounds(InvCar);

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

	const Fvector OutPos = ActivateShapeIgnoringSelf(XFORM(), Size, Center);

	Fvector Delta;
	Delta.sub(OutPos, Center);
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

	Fbox ActiveBounds = GetActiveElementBounds(InvRestored);

	if (!ActiveBounds.is_valid())
	{
		return;
	}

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

	const Fvector ResolvedCenter = ActivateShapeIgnoringSelf(ServerForm, Size, Center);

	Fvector Delta;
	Delta.sub(ResolvedCenter, Center);
	ServerForm.c.add(Delta);

	ToServer.mul(ServerForm, InvRestored);
	m_pPhysicsShell->TransformPosition(ToServer, mh_clear);
	m_pPhysicsShell->GetGlobalTransformDynamic(&RestoredForm);
	XFORM().set(RestoredForm);
}

void CCar::UpdateWheelSuspension(SWheel& Wheel, IKinematics* Kinematics)
{
	float spring_ = Wheel.spring_factor_default;
	float damping_ = Wheel.damping_factor_default;
	const bool AutoDamping = Wheel.suspension_damping_factor < 0.f;

	if (Wheel.suspension_force_inc > 0.f)
	{
		PROF_EVENT("Car.DynamicSuspension");
		const Fmatrix& BoneBindForm = bones_bind_forms[Wheel.bone_id];
		const Fmatrix& BoneForm = Kinematics->LL_GetTransform(Wheel.bone_id);
		const float Distance = BoneBindForm.c.distance_to(BoneForm.c);

		float median = (spring_ + damping_) * 0.5f;

		if (Distance > Wheel.suspension_distance)
		{
			if (m_car_sound != nullptr)
			{
				m_car_sound->RecordSuspensionTravel(Wheel, Distance, BoneForm.c);
			}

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
		else
		{
			Wheel.SuspensionImpactId = 0;
		}
		Wheel.spring_last = spring_;
		Wheel.damping_last = damping_;
	}
	else
	{
		Wheel.SuspensionImpactId = 0;
		Wheel.spring_last = Wheel.spring_factor_default;
		Wheel.damping_last = Wheel.damping_factor_default;
	}

	float SpringDampingScale = 1.f;
#if defined(DEBUG) || defined(DEBUG_DRAW)
	if (!rs_car_anti_gravity)
	{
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
		float SpringFactor = 0.f;
		float DampingFactor = 0.f;
		Wheel.joint->GetJointSDfactors(SpringFactor, DampingFactor);

		const float Ratio = SpringDampingScale / Wheel.spring_damping_scale;
		Wheel.joint->SetJointSDfactors(SpringFactor * Ratio, DampingFactor * Ratio);
		Wheel.spring_damping_scale = SpringDampingScale;
	}
}

void CCar::UpdateWheelDownforce(SWheel& Wheel, const WheelStepData& Data)
{
	if (!m_downforce)
	{
		return;
	}
	if (!Data.ApplyDownforce)
	{
		m_current_downforce = 0.f;
		return;
	}

	float AirFactor = 1.5f - float(Device.dwTimeGlobal - Wheel.collision_params.last_contact_time) * 0.001f;
	clamp(AirFactor, 0.f, 1.f);
	m_current_downforce = Data.DownforceSpeed * AirFactor * Data.DirectionFactor;
	m_pPhysicsShell->applyImpulseTrace(bones_bind_forms[Wheel.bone_id].c, Data.Down, (Data.WheelWeight * m_current_downforce) * fixed_step);
}

bool CCar::UpdateWheelTraction(SWheel& Wheel, const WheelStepData& Data)
{
	bool WheelSlip = false;
	// Zero in an existing handling key is a sentinel that turns the matching
	// wheel state off. The wheel then keeps its normal grip instead of getting
	// the slip friction multiplier. vel_sliding_threshold = 0 only removes the
	// common speed gate: slide is still disabled by slip_sliding_threshold = 0,
	// and ABS keeps working while its threshold is left non-zero.
	const bool SpinSlipEnabled = Data.SpinSlipEnabled;
	const bool SlideSlipEnabled = Data.SlideSlipEnabled;
	const bool SpeedSlipEnabled = Data.SpeedSlipEnabled;
	const bool AnySlipStateEnabled = SpinSlipEnabled || SlideSlipEnabled;
	const float SlidingThresholdMps = Data.SlidingThresholdMps;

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

		const float wheel_speed = Wheel.GetSurfaceSpeed();
		Fvector wheel_lin_vel;
		WheelElement->get_LinearVel(wheel_lin_vel);
		float wheel_lin_speed = wheel_lin_vel.magnitude();

		if (!AnySlipStateEnabled)
		{
			// All three states are off: do not compute spd_dif, their transitions
			// or the friction multiplier smoothing. ABS stays independent.
			Wheel.collision_params.buxe = false;
			Wheel.collision_params.slide = false;
			Wheel.collision_params.breaking = false;
			Wheel.collision_params.was_buxe = false;
			Wheel.collision_params.was_slide = false;
			Wheel.collision_params.friction_slip_factor = 1.f;
			Wheel.collision_params.friction2_slip_factor = 1.f;

			if (Wheel.collision_params.traction)
			{
				const bool BrakeWheel = Wheel.WheelFlags.test(SWheel::eWheelType::wheel_breaking);
				const bool AbsSlip =
					(!SpeedSlipEnabled || wheel_lin_speed > SlidingThresholdMps) &&
					wheel_speed < wheel_lin_speed * m_break_abs_threshold;
				Wheel.collision_params.breaking_abs = BrakeWheel && AbsSlip;
				Wheel.collision_params.diff_slip = 0.f;
			}
			else
			{
				Wheel.collision_params.breaking_abs = false;
				Wheel.collision_params.diff_slip = 1.f;
			}
		}
		else
		{
			float spd_dif = fabsf(wheel_speed - wheel_lin_speed) * 0.015f;
			clamp(spd_dif, 0.f, 1.f);
			spd_dif = sinf(0.5f * PI * sqrtf(spd_dif));

			if (Wheel.collision_params.traction)
			{
				// Keep the previous-frame meaning: the slip start time marks the
				// moment before the state became active. Disabled states must not
				// keep reporting slip.
				WheelSlip =
					(SpinSlipEnabled && (Wheel.collision_params.buxe || Wheel.collision_params.breaking)) ||
					(SlideSlipEnabled && Wheel.collision_params.slide);

				float threshold = 2.f;
				float wheels_spin_factor = m_wheels_spin_factor_start;

				if (SpinSlipEnabled && (Wheel.collision_params.buxe || Wheel.collision_params.breaking || Wheel.collision_params.slide))
				{
					threshold = 0.5f;
					wheels_spin_factor = m_wheels_spin_factor_stop;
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
				const bool SpeedAboveThreshold = !SpeedSlipEnabled || wheel_lin_speed > SlidingThresholdMps;
				const bool SpeedAtOrAboveThreshold = !SpeedSlipEnabled || wheel_lin_speed >= SlidingThresholdMps;
				const bool SpinOverThreshold = wheel_speed > threshold;
				const bool LinearUnderSpin = wheel_lin_speed < wheel_speed * wheels_spin_factor;
				const bool EnoughSpin = (wheel_speed - wheel_lin_speed) > MinWheelSpinSpeed;
				const bool DriveStateOk = e_state_drive == drive && DriveWheel;
				const bool SlipCondition = SpinSlipEnabled && SpinOverThreshold && LinearUnderSpin && EnoughSpin && DriveStateOk;

				if (SlipCondition)
				{
					Wheel.collision_params.buxe = true;
					Wheel.collision_params.slide = false;
					Wheel.collision_params.breaking = false;
				}
				else
				{
					Wheel.collision_params.buxe = false;
					if (SpinSlipEnabled && SpeedAboveThreshold && wheel_speed < wheel_lin_speed * wheels_spin_factor)
						Wheel.collision_params.breaking = true;
					else
					{
						Wheel.collision_params.breaking = false;
						if (SlideSlipEnabled && SpeedAtOrAboveThreshold && (m_current_slip_sliding >= m_slip_sliding_threshold) && ((Wheel.wheel_state != wheel_left && Wheel.wheel_state != wheel_right && Wheel.wheel_state != wheel_limit)))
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
					SpeedAboveThreshold &&
					wheel_speed < wheel_lin_speed * m_break_abs_threshold;
				Wheel.collision_params.breaking_abs = BrakeWheel && AbsSlip;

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
				Wheel.collision_params.diff_slip = 1.f;
			}

			if (SpinSlipEnabled && (Wheel.collision_params.buxe || (Wheel.collision_params.slide && e_state_drive == drive && Wheel.WheelFlags.test(SWheel::eWheelType::wheel_drive))) && (!m_nitro_engage || (m_nitro_engage && !m_nitro_wheelie_boost)))
			{
				Wheel.collision_params.friction_slip_factor = (1.f - Data.SlipAlpha) * Wheel.collision_params.friction_slip_factor + Data.SlipAlpha * (1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction_spin_factor));
				Wheel.collision_params.friction2_slip_factor = (1.f - Data.SlipAlpha) * Wheel.collision_params.friction2_slip_factor + Data.SlipAlpha * (1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction2_spin_factor));
				Wheel.collision_params.was_buxe = true;
				Wheel.collision_params.was_slide = false;
			}
			else if (Wheel.collision_params.breaking || Wheel.collision_params.slide)
			{
				Wheel.collision_params.friction_slip_factor = (1.f - Data.SlipAlpha) * Wheel.collision_params.friction_slip_factor + Data.SlipAlpha * (1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction_slip_factor));
				Wheel.collision_params.friction2_slip_factor = (1.f - Data.SlipAlpha) * Wheel.collision_params.friction2_slip_factor + Data.SlipAlpha * (1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction2_slip_factor));
				Wheel.collision_params.was_slide = true;
			}
			else if (!Wheel.collision_params.traction && WheelBodyEnabled)
			{
				const float AirTarget = 1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction_slip_factor);
				const float AirTarget2 = 1.f - (0.5f + 0.5f * spd_dif) * (1.f - m_friction2_slip_factor);
				Wheel.collision_params.friction_slip_factor = (1.f - Data.SlipAlpha) * Wheel.collision_params.friction_slip_factor + Data.SlipAlpha * AirTarget;
				Wheel.collision_params.friction2_slip_factor = (1.f - Data.SlipAlpha) * Wheel.collision_params.friction2_slip_factor + Data.SlipAlpha * AirTarget2;
			}
			else
			{
				Wheel.collision_params.friction_slip_factor += Data.GripRecovery;
				Wheel.collision_params.friction2_slip_factor += Data.SecondaryGripRecovery;
			}

			if (!SpinSlipEnabled)
				Wheel.collision_params.was_buxe = false;

			if (Wheel.collision_params.was_buxe && Wheel.collision_params.was_slide)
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
		}

		if (Wheel.WheelFlags.test(SWheel::eWheelType::wheel_drive) && m_nitro)
		{
			if (m_nitro_engage)
			{
				if (m_nitro_wheelie_boost && !fwpbkp && !brp)
				{
					float spd_brp = (GetSpeedKmH() - 35.f) / 30.f;
					clamp(spd_brp, 0.f, 1.f);
					Wheel.collision_params.friction_nitro_factor = m_nitro_friction_factor * (1.f + (m_current_rpm_brp_n - 1.f) * (1.f - spd_brp) * m_nitro_wheelie_friction_brp_factor);
				}
				else
				{
					Wheel.collision_params.friction_nitro_factor = m_nitro_friction_factor;
				}
			}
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
	const bool DrivenWheelWithThrottle = e_state_drive == drive && b_engine_on && b_clutch && Wheel.WheelFlags.test(SWheel::eWheelType::wheel_drive);

	if (Airborne && !b_breaks && !DrivenWheelWithThrottle)
	{
		Wheel.Neutral();
		Wheel.AirborneFriction = true;
	}
	else if (Airborne && DrivenWheelWithThrottle && !b_breaks)
	{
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

	const Fvector Velocity = GetVelocity();
	m_last_velocity = Velocity.magnitude();
	LastForwardVelocity = Velocity.dotproduct(XFORM().k);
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
		const bool WheelsSpinning = AreWheelsSpinningForSplash();

		// A car standing still in water still has to update the water material:
		// the actor condition reads it for injurious water while in the car.
		if (!WheelsSpinning && !OwnerActor())
			return;
	}

	PROF_EVENT("Car.WaterDrag");
	auto& Space = Level().ObjectSpace;
	// Streaming changes the resident triangles. Always use live rays there.
	const auto* Model = Space.GetStaticModel();
	const CDB::BVHNode* Root = !Space.IsStreamingEnabled() && Model->IsBuilt ? Model->root : nullptr;
	[[maybe_unused]] u32 AreaQueries = 0;
	[[maybe_unused]] u32 WaterRays = 0;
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

		auto& Probe = Wheel.Probe;
		if (Probe.Root != Root || !Root)
		{
			Probe.Root = Root;
			Probe.Bounds.invalidate();
			Probe.Range = 0.f;
			Probe.Material = GAMEMTL_NONE_IDX;
			Probe.Dry = false;
		}

		// Once a surface is found, keep tracing it directly until a miss.
		// Do not pay for both an area query and a ray while driving in water.
		if (Root && Probe.Material == GAMEMTL_NONE_IDX &&
			(!Probe.Bounds.contains(From) || !Probe.Bounds.contains(From.x, From.y - Range, From.z)))
		{
			// A negative box query covers every vertical segment inside the box,
			// including narrow water strips between wheel contacts. A positive
			// result is only a hint and never supplies a surface height.
			Probe.Bounds.min.set(From.x - 1.5f, From.y - Range - 0.75f, From.z - 1.5f);
			Probe.Bounds.max.set(From.x + 1.5f, From.y + 0.75f, From.z + 1.5f);
			Fbox Search = Probe.Bounds;
			Search.grow(0.01f);
			WaterAreaCollider.box_query(Space, Search);
			++AreaQueries;
			Probe.Dry = true;
			for (const CDB::RESULT& Hit : WaterAreaCollider.r_vec())
			{
				const auto& Tri = Hit.model->get_tris()[Hit.tris_id];
				const SGameMtl* Material = GMLib.GetMaterialByIdx(Tri.material);
				if (!Material || Material->Flags.test(SGameMtl::flLiquid))
				{
					Probe.Dry = false;
					break;
				}
			}
			Probe.Range = 0.f;
		}

		if (Probe.Dry)
		{
			continue;
		}

		// Near water reuse only an identical static ray. Even a small change
		// in suspension travel or wheel position requires an exact new hit.
		if (!Root || Probe.Range != Range || Probe.From.x != From.x || Probe.From.y != From.y || Probe.From.z != From.z)
		{
			collide::ray_defs Ray(From, Down, Range, 0, collide::rqtStatic);
			Space.RayQuery(Results, Ray, nullptr, nullptr, nullptr, this);
			++WaterRays;
			Probe.From = From;
			Probe.Range = Range;
			Probe.Material = GAMEMTL_NONE_IDX;
			for (const auto& Hit : Results.results)
			{
				if (!Hit.IsStatic() || Hit.element < 0)
				{
					continue;
				}

				const CDB::TRI& Tri = Hit.GetStatic()->tris[Hit.element];
				const SGameMtl* Material = GMLib.GetMaterialByIdx(Tri.material);
				if (Material && Material->Flags.test(SGameMtl::flLiquid))
				{
					Probe.SurfaceY = From.y - Hit.range;
					Probe.Material = Tri.material;
					break;
				}
			}
		}

		if (Probe.Material == GAMEMTL_NONE_IDX)
		{
			continue;
		}
		const u16 WaterMaterialIdx = Probe.Material;
		const float WheelWaterY = Probe.SurfaceY;
		SGameMtl* WaterMaterial = GMLib.GetMaterialByIdx(WaterMaterialIdx);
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

		UpdateWheelWaterSplash(Wheel, Element, Center, WheelWaterY, WaterMaterialIdx, Immersion, Speed, Kinematics);

		DragFactorSum += Immersion;

		Flotation = WaterMaterial->fFlotationFactor;
		if (const SSurfaceParams* Params = FindSurfaceParams(WaterMaterial))
		{
			if (Params->HasFlotation)
				Flotation = Params->Flotation;
		}
	}

#ifdef IXRAY_TRACE
	if ((AreaQueries || WaterRays) && g_TraceRecorder.HasChannel(Trace::ChannelCpu))
	{
		auto& Stats = Level().CarTrace;
		Stats.WaterBoxes.fetch_add(AreaQueries, std::memory_order_relaxed);
		Stats.WaterRays.fetch_add(WaterRays, std::memory_order_relaxed);
	}
#endif
	PROF_TAG("AreaQueries", AreaQueries);
	PROF_TAG("WaterRays", WaterRays);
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
	return false;
}

bool CCar::AnyTurretActive() const
{
	for (CCarTurret* Turret : m_car_weapons)
	{
		if (Turret != nullptr && Turret->IsActive())
		{
			return true;
		}
	}

	return false;
}

u8 CCar::ActiveTurretWire() const
{
	for (size_t i = 0; i < m_car_weapons.size(); ++i)
	{
		const CCarTurret* Turret = m_car_weapons[i];
		if (Turret != nullptr && Turret->IsActive())
		{
			// The wire value is one byte and 0 means "no turret": keep the
			// index inside 255 even if a modded section declares more slots.
			return u8(std::min<size_t>(i + 1, u8(-1)));
		}
	}

	return 0;
}

void CCar::ApplyRemoteTurret(u8 WireTurret)
{
	if (IsMyCar())
	{
		return;
	}

	// An out-of-range index clears every turret, which is also the safe
	// fallback for a model whose turret list changed on the server.
	const size_t Active = WireTurret == 0 ? size_t(-1) : size_t(WireTurret - 1);

	for (size_t i = 0; i < m_car_weapons.size(); ++i)
	{
		CCarTurret* Turret = m_car_weapons[i];
		if (Turret == nullptr)
		{
			continue;
		}

		const bool WantActive = i == Active;
		if (Turret->IsActive() != WantActive)
		{
			Turret->Action(CCarTurret::eWpnActivate, WantActive ? 1 : 0);
		}
	}
}

bool CCar::PersonalWeaponAllowed() const
{
	if (OwnerActor() == nullptr || AnyTurretActive())
	{
		return false;
	}

	switch (PersonalWeaponPolicy)
	{
	case EPersonalWeaponPolicy::Passenger:
		return !IsDriverSeat();
	case EPersonalWeaponPolicy::PassengerAndDriver:
		return true;
	default:
		return false;
	}
}

bool CCar::IsPersonalWeaponItem(CInventoryItem* Item) const
{
	if (Item == nullptr)
	{
		return false;
	}

	CWeapon* Weapon = Item->cast_weapon();
	if (Weapon == nullptr)
	{
		return false;
	}

	// "all" is a weapon of any kind, so the special-purpose exclusions below
	// do not apply to it. A repeated handgun class is handled further down.
	if (PersonalWeaponClass == EPersonalWeaponClass::All)
	{
		return true;
	}

	if (Weapon->cast_weapon_knife() != nullptr || Weapon->cast_weapon_binoculars() != nullptr ||
		Weapon->cast_weapon_rpg7() != nullptr || Weapon->cast_weapon_rg6() != nullptr ||
		Weapon->cast_flamethrower() != nullptr)
	{
		return false;
	}

	const u16 Slot = Item->BaseSlot();
	if (PersonalWeaponClass == EPersonalWeaponClass::Pistol)
	{
		return IsSidearmPhysicalSlot(Slot);
	}

	return IsSidearmPhysicalSlot(Slot) || IsPrimaryPhysicalSlot(Slot);
}

u16 CCar::AllowedWeaponSlots() const
{
	if (!PersonalWeaponAllowed())
	{
		return 0;
	}

	// CCar inherits CInventoryOwner for its trunk, so inventory() here is the
	// car's own storage. The slots that matter belong to the seated actor.
	CActor* Actor = OwnerActor();
	if (Actor == nullptr)
	{
		return 0;
	}

	CInventory& ActorInventory = Actor->inventory();
	u16 Mask = 0;
	for (u16 SlotId = ActorInventory.FirstSlot(); SlotId <= ActorInventory.LastSlot(); ++SlotId)
	{
		PIItem Item = ActorInventory.ItemFromSlot(SlotId);
		if (!IsPersonalWeaponItem(Item))
		{
			continue;
		}

		// SetSlotsBlocked() addresses slots through a u16 bit mask, so slots
		// at 16 and above cannot be blocked or unblocked directly. Their item
		// is still reached through BaseSlot(), which is below that limit.
		const u16 BaseSlot = Item->BaseSlot();
		if (BaseSlot > NO_ACTIVE_SLOT && BaseSlot < 16)
		{
			Mask |= u16(1u << BaseSlot);
		}
	}

	return Mask;
}

bool CCar::PersonalWeaponActive() const
{
	CActor* Actor = OwnerActor();
	if (Actor == nullptr || !PersonalWeaponAllowed())
	{
		return false;
	}

	return IsPersonalWeaponItem(Actor->inventory().ActiveItem());
}

bool CCar::PersonalWeaponPoseWanted() const
{
	return PersonalWeaponActive() && !AnyTurretActive();
}

bool CCar::HasPersonalWeaponHud() const
{
	CActor* Actor = OwnerActor();
	return Actor != nullptr && PersonalWeaponActive() && !AnyTurretActive() && HUDView() &&
		Actor->IsMyCamera();
}

void CCar::ApplyWeaponPolicy(bool ForceBlockAll)
{
	CActor* Actor = OwnerActor();
	if (Actor == nullptr)
	{
		AppliedWeaponMask = 0;
		return;
	}

	if (ForceBlockAll)
	{
		Actor->SetWeaponHideState(INV_STATE_BLOCK_ALL, true);
		AppliedWeaponMask = INV_STATE_BLOCK_ALL;
	}

	const u16 DesiredMask = WeaponBlockMask();
	const u16 Added = u16(DesiredMask & ~AppliedWeaponMask);
	const u16 Removed = u16(AppliedWeaponMask & ~DesiredMask);
	if (Added != 0)
	{
		Actor->SetWeaponHideState(Added, true);
	}
	if (ForceBlockAll || Added != 0 || Removed != 0)
	{
		// Blocking stores the active slot as the previous one. Clearing it
		// stops SetSlotsBlocked() from drawing that weapon again when a slot
		// becomes allowed.
		Actor->inventory().SetPrevActiveSlot(NO_ACTIVE_SLOT);
	}
	if (Removed != 0)
	{
		Actor->SetWeaponHideState(Removed, false);
	}

	AppliedWeaponMask = DesiredMask;
}

void CCar::ReleaseWeaponPolicy()
{
	if (CActor* Actor = OwnerActor())
	{
		if (AppliedWeaponMask != 0)
		{
			Actor->inventory().SetPrevActiveSlot(NO_ACTIVE_SLOT);
			Actor->SetWeaponHideState(AppliedWeaponMask, false);
		}
	}

	AppliedWeaponMask = 0;
}

bool CCar::SelectPersonalWeaponTurret()
{
	const int Count = int(m_car_weapons.size());
	if (Count == 0)
	{
		return false;
	}

	// A turret without a current gun cannot be entered even if its slot exists.
	const auto IsUsable = [this](int TurretIndex)
	{
		return TurretIndex >= 0 && TurretIndex < int(m_car_weapons.size()) &&
			m_car_weapons[TurretIndex] != nullptr && m_car_weapons[TurretIndex]->GetCurrGun() != nullptr;
	};

	int Index = -1;
	if (LastTurretIndex < u16(Count) && IsUsable(int(LastTurretIndex)))
	{
		Index = int(LastTurretIndex);
	}
	else
	{
		for (int i = 0; i < Count; ++i)
		{
			if (IsUsable(i))
			{
				Index = i;
				break;
			}
		}
	}

	if (Index < 0)
	{
		return false;
	}

	SelectTurret(Index);
	return true;
}

bool CCar::HandlePersonalWeaponHotkey(int Action)
{
	const u16 Slot = InventoryWeaponHotkeyToInventorySlot(u16(Action));
	if (Slot == NO_ACTIVE_SLOT)
	{
		return false;
	}

	CActor* Actor = OwnerActor();
	if (Actor == nullptr || !PersonalWeaponAllowed())
	{
		return false;
	}

	PIItem Requested = Actor->inventory().ItemFromSlot(Slot);
	if (!IsPersonalWeaponItem(Requested))
	{
		return false;
	}

	if (PersonalWeaponActive())
	{
		PIItem Active = Actor->inventory().ActiveItem();
		if (Active != nullptr && Active == Requested)
		{
			// A repeated weapon hotkey leaves the seat and selects the last
			// used turret. With no usable turret the inventory toggles the
			// weapon off through its normal action.
			return SelectPersonalWeaponTurret();
		}
	}

	return true;
}

u16 CCar::DriverGunAnimationType() const
{
	return ArmedDriverAnimType < SActorVehicleAnims::TYPES_NUMBER ? ArmedDriverAnimType : m_driver_anim_type;
}

u16 CCar::DriverAnimationType()
{
	return m_driver_anim_type;
}

void CCar::ReportPassengerAnimMissing(u16 Type, u16 Variant)
{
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

	StopTireSounds();
	CPHSkeleton::SetNotNeedSave();
	for (CCarTurret* CWPB : m_car_weapons)
	{
		CWPB->Action(CCarTurret::eWpnActivate, 0);
	}
	TurnOffAllLights();
	b_exploded=true;
	SyncServerRuntimeState();
	b_event_drag_activated = false;
	CExplosive::GenExplodeEvent(Position(),Fvector().set(0.f,1.f,0.f));
	if(CPHDestroyable::CanDestroy())
	{
		UnlatchDoorLatches();
		CPHDestroyable::Destroy(ID(),"physic_destroyable_object");
	}

	// The engine is gone. Clear its runtime state before the sound object is
	// destroyed: SCarSound::Update() re-enters the drive state while
	// b_engine_on is still set and would restart the loops that Destroy()
	// just released.
	b_engine_on = false;
	b_starting = false;
	m_current_rpm = 0.f;

	StopExhausts();
	StopExhaustsNitro();
	m_car_sound->Destroy();
	m_damage_particles.Stop1(this);
	m_damage_particles.Stop2(this);
}

template <class T> IC void CCar::fill_wheel_vector(const char* S,xr_vector<T>& type_wheels)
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

IC void CCar::fill_exhaust_vector(const char* S,xr_vector<SExhaust>& exhausts)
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
		Device.ViewportNearOverride = 0.f;
		SetHudRainSheltered(false);
		CHolderCustom::detach_Actor();
		DestroyDriverLegs();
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
		if (!b_engine_on && !b_starting)
			m_car_sound->Stop();
		break;
	case ascExhoustStop:
		if (!b_engine_on && !b_starting)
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
		DropTrunkContents();
	}

	return CExplosive::IsExploded()&&!CExplosive::IsSoundPlaying();
}

void CCar::SetExplodeTime(u32 et)
{
	CDelayedActionFuse::Initialize(float(et) / 1000.f, m_zero_health_explosion_timer ? 0.f : CDamagableItem::DamageLevelToHealth(2));
}

u32 CCar::ExplodeTime()
{
	if (CDelayedActionFuse::isInitialized())
	{
		return u32(CDelayedActionFuse::Time()) * 1000;
	}

	return 0;
}

void CCar::Die(CObject* who)
{
	inherited::Die(who);
	if (m_zero_health_explosion_timer)
	{
		StartExplosionTimer();
		return;
	}

	CarExplode();
}

Fvector CCar::ExitVelocity()
{
	CPhysicsShell* P = PPhysicsShell();
	if (!P || !P->isActive())
	{
		return Fvector().set(0, 0, 0);
	}

	CPhysicsElement* E = P->get_ElementByStoreOrder(0);
	Fvector v = ExitPosition();
	Fvector Velocity;
	E->GetPointVel(Velocity, v);
	return Velocity;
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

void CCar::SHeadlightHideaway::Switch(bool hideaways_up)
{
	joint->SetForceAndVelocity(force, hideaways_up ? velocity : -velocity, axis_num);
}

Fvector CCar::GetAvelAxes(u16 elem_id)
{
	CPhysicsElement *elem = m_pPhysicsShell->get_ElementByStoreOrder(elem_id);
	Fvector Linear, Angular;
	elem->GetBodyLocalVelocity(Linear, Angular);
	return Angular;
}
Fvector CCar::GetLvelAxes(u16 elem_id)
{
	CPhysicsElement *elem = m_pPhysicsShell->get_ElementByStoreOrder(elem_id);
	Fvector Linear, Angular;
	elem->GetBodyLocalVelocity(Linear, Angular);
	return Linear;
}

void CCar::SetAvelAxes(u16 elem_id, Fvector avel)
{
	CPhysicsElement *elem = m_pPhysicsShell->get_ElementByStoreOrder(elem_id);
	elem->SetBodyLocalAngularVel(avel);
}

void CCar::SetLvelAxes(u16 elem_id, Fvector lvel)
{
	CPhysicsElement *elem = m_pPhysicsShell->get_ElementByStoreOrder(elem_id);
	elem->SetBodyLocalLinearVel(lvel);
}

void CCar::SetHudRainSheltered(bool Sheltered)
{
	if (CEffect_Rain* Rain = g_pGamePersistent->Environment().eff_Rain)
	{
		Rain->HudSheltered = Sheltered && RainCabinEnabled;
	}
}

void CCar::CollectRainShelters(CActor& Actor, xr_vector<CObject*>& Seen)
{
	CEffect_Rain* Rain = g_pGamePersistent->Environment().eff_Rain;
	if (Rain == nullptr)
	{
		return;
	}

	PROF_EVENT("Car.RainShelters");
	Actor.memory().feel_vision_get(Seen);
	PROF_TAG("Visible", u32(Seen.size()));

	// Keep only the nearest cabins. No vehicle pointer survives in actor scratch.
	CEffect_Rain::ShelterList Shelters;
	xr_array<float, CEffect_Rain::MaxShelters> Distances;
	xr_array<CCar*, CEffect_Rain::MaxShelters> Cars;
	CCar* Own = smart_cast<CCar*>(Actor.Holder());
	if (Own != nullptr && !Own->getDestroy() && Own->RainCabinEnabled)
	{
		Shelters.ClipCabin = Own->IsCabinView();
		Distances[0] = -1.f;
		Cars[0] = Own;
		Shelters.Count = 1;
	}

	const Fvector& Eye = Device.vCameraPosition;
	for (CObject* Object : Seen)
	{
		CCar* Car = smart_cast<CCar*>(Object);
		if (Car == nullptr || Car == Own || Car->getDestroy() || !Car->RainCabinEnabled)
		{
			continue;
		}

		const float Distance = Car->Position().distance_to_sqr(Eye);
		u32 Slot = Shelters.Count;
		if (Slot == CEffect_Rain::MaxShelters)
		{
			if (Distance >= Distances[Slot - 1])
			{
				continue;
			}
			--Slot;
		}
		else
		{
			++Shelters.Count;
		}
		while (Slot > 0 && Distance < Distances[Slot - 1])
		{
			Distances[Slot] = Distances[Slot - 1];
			Cars[Slot] = Cars[Slot - 1];
			--Slot;
		}
		Distances[Slot] = Distance;
		Cars[Slot] = Car;
	}
	Seen.clear();

	for (u32 Index = 0; Index < Shelters.Count; ++Index)
	{
		CCar* Car = Cars[Index];
		Shelters.Items[Index] = {Car, Car->RainCabin, Car->RainCabinCenter, Car == Own};
	}
	PROF_TAG("Shelters", Shelters.Count);
	Rain->SetShelters(Shelters);
}
