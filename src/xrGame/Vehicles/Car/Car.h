#pragma once
#include "Entity.h"
#include "../xrPhysics/ODE/PHDynamicData.h"
#include "../xrPhysics/PhysicsShell.h"
#include "../xrPhysics/PHUpdateObject.h"
#include "script_entity.h"
#include "Vehicles/Car/CarLights.h"
#include "Vehicles/Car/CarBulletGlass.h"
#include "Vehicles/Car/CarBattery.h"
#include "Vehicles/Car/CarDriverHands.h"
#include "Vehicles/Car/CarDriverLegs.h"
#include "Vehicles/Car/CarDashboard.h"
#include "Vehicles/Car/CarVisualInterpolation.h"
#include "Vehicles/Car/CarUI3D.h"
#include "../xrPhysics/ODE/PHObject.h"
#include "holder_custom.h"
#include "PHSkeleton.h"
#include "DamagableItem.h"
#include "PHCollisionDamageReceiver.h"
#include "Vehicles/Car/CarDamageParticles.h"
#include "xrServer_Objects_ALife.h"
#include "Vehicles/Car/CarDamageParticles.h"
#include "hit_immunity.h"
#include "Explosive.h"
#include "PHDestroyable.h"
#include "DelayedActionFuse.h"
#include "InventoryOwner.h"
#include "inventory_space.h"
#include "PHCommander.h"
#include "PHContact.h"
#include "Vehicles/Car/CarCollisionDebug.h"
#include "ParticlesPlayer.h"
#include "GamePersistent.h"
#include "ParticlesObject.h"
#include "RocketLauncher.h"
#include "../xrEngine/GameMtlLib.h"
#include "ui_base.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrEngine/CameraBase.h"

// Cars-Ext normalizes several direction vectors that can legitimately be zero
// (stationary car, coincident bones, closed doors), which asserts in Debug.
IC bool safe_normalize(Fvector& V)
{
	if (V.square_magnitude() <= EPS_L)
		return false;

	V.normalize();
	return true;
}

// The actor can push a car only at point-blank range. Keep the hint and the
// physical action on the same limit so the prompt never offers a push that
// cannot happen.
inline constexpr float CarPushDistance = 1.f;

static Fmatrix set_pos_dir_rel(Fmatrix world_mat, Fmatrix loc_mat, Fvector pos, Fvector dir)
{
	loc_mat.c.mad(loc_mat.k, pos.z);
	loc_mat.c.mad(loc_mat.i, pos.x);
	loc_mat.c.mad(loc_mat.j, pos.y);

	Fvector Center = loc_mat.c;
	float X, Y, Z;
	loc_mat.getXYZ(X, Y, Z);
	X += dir.x;
	Y += dir.y;
	Z += dir.z;
	loc_mat.setXYZ(X, Y, Z);
	loc_mat.c.set(Center);

	return Fmatrix().mul(world_mat, loc_mat);
}

float GetCarParticleParentMotion();

class CCarParticlesPlayCall :
	public CPHAction
{
	LPCSTR ps_name;
	Fmatrix pos;
	Fvector vel;
	bool ApplyParentMotionOverride = true;
public:
	CCarParticlesPlayCall(Fmatrix pos_, Fvector vel_, LPCSTR psn, bool ApplyOverride = true)
	{
		ps_name = psn;
		pos = pos_;
		vel = vel_;
		ApplyParentMotionOverride = ApplyOverride;
	}
	virtual void run()
	{
		xr_shared_ptr<CParticlesObject> ps = Particles::Details::CreateOneShot(ps_name);
		if (ps)
		{
			if (ApplyParentMotionOverride)
			{
				// Car effects inherit the emitter velocity according to the
				// current setting even when the particle file left PASource
				// parent_motion at zero.
				ps->SetParentMotionOverride(GetCarParticleParentMotion());
			}
			ps->UpdateParent(pos, vel);
			GamePersistent().ps_needtoplay.push_back(ps);
		}
	};
	virtual bool obsolete()const { return false; }
};

class CPHWallMarksCallStatic :
	public CPHAction
{
	CDB::TRI Tri;
	Fvector Verts[3];
	IWallMarkArray* marks;
	Fvector pos;
	Fvector dir;
	float wsize;
	float halfLength;
	float simil;
public:
	CPHWallMarksCallStatic(IWallMarkArray* marks_, Fvector pos_, float wsize_, const CDB::TRI& Tri_, const Fvector* Verts_, float simil_, Fvector dir_, float halfLength_ = 0.f)
	{
		marks = marks_;
		pos = pos_;
		dir = dir_;
		wsize = wsize_;
		halfLength = halfLength_;
		Tri = Tri_;
		Verts[0] = Verts_[0];
		Verts[1] = Verts_[1];
		Verts[2] = Verts_[2];
		simil = simil_;
	}
	virtual void run()
	{
		// Keep the existing mark while the wheel stays within simil of it.
		// Replacing it every physics frame would move the trail with the
		// contact point and no marks would accumulate at low speed.
		if (halfLength > EPS_L)
		{
			// Stretch the tire trail across the segment travelled during the
			// physics step so high-speed marks overlap instead of leaving gaps.
			::Render->add_OrientedStaticWallmark(marks, pos, wsize, halfLength, dir, Tri, Verts, simil, false);
		}
		else
		{
			::Render->add_StaticWallmark(marks, pos, wsize, Tri, Verts, false, simil, false);
		}
	};
	virtual bool obsolete()const{return false;}
};

class CPHWallMarksCallDynamic:
	public CPHAction
{
	Fmatrix xform;
	IKinematics *kinematics;
	IWallMarkArray* marks;
	Fvector pos;
	Fvector dir;
	float wsize;
public:
	CPHWallMarksCallDynamic(Fmatrix xform_, IKinematics* kin_, IWallMarkArray* marks_, Fvector pos_, Fvector dir_, float wsize_)
	{
		xform = xform_;
		kinematics = kin_;
		marks = marks_;
		pos = pos_;
		dir = dir_;
		wsize = wsize_;
	}
	virtual void run()
	{
		::Render->add_SkeletonWallmark(&xform, kinematics, marks, pos, dir, wsize);
	};
	virtual bool obsolete()const{return false;}
};

enum eState_Steer
{
	wheel_idle = 0,
	wheel_limit,
	wheel_left,
	wheel_right,
	wheel_drive,
	wheel_brake
};
// refs
class ENGINE_API			CBoneInstance;
class						CActor;
class						CInventory;
class						CSE_PHSkeleton;
class						CCarTurret;
class						CCustomDevice;
// defs

#ifdef DEBUG
	#include "../xrEngine/StatGraph.h"
	#include "PHDebug.h"
#endif

class CScriptEntityAction;
class car_memory;

XREFLECT(LuaExport, Bases = "CGameObject,CHolderCustom")
class CCar final :
	public CEntity, 
	public CScriptEntity,
	public CPHUpdateObject,
	public CHolderCustom,
	public CPHSkeleton,
	public CDamagableItem,
	public CPHDestroyable,
	public CPHCollisionDamageReceiver,
	public CHitImmunity,
	public CExplosive,
	public CInventoryOwner,
	public CRocketLauncher,
	public CDelayedActionFuse
{
	XGENERATED_BODY()
#ifdef IXRAY_TRACE
	friend class CarTraceStats;
#endif
private:
	collide::rq_results		RQR;
	collide::rq_results		m_water_ray_results;
	CDB::COLLIDER WaterAreaCollider;

#ifdef DEBUG
// 	CFunctionGraph 					m_dbg_power_rpm			;
// 	CFunctionGraph 					m_dbg_torque_rpm		;
// 	CStatGraph	   					*m_dbg_dynamic_plot		;
// 	bool							b_plots					;
	float _stdcall			TorqueRpmFun		(float rpm)		{return Parabola(rpm)/rpm;}
	void 					InitDebug			()				{}
	void 					DbgSheduleUpdate	()				{}
	void 					DbgUbdateCl			()				{}
	void 					DbgCreatePlots		()				{}
	void 					DBgClearPlots		()				{}
#endif
////////////////////////////////////////////////////////////////////
	Flags16						async_calls						;
static	const u16				cAsCallsnum						= 3;
	enum EAsyncCalls
	{
		ascSndTransmission			=			1<<0,
		ascSndStall					=			1<<1,
		ascExhoustStop				=			1<<2,
		ascLast 					=			1<<cAsCallsnum
	};
	void					ASCUpdate			()				;
	void					ASCUpdate			(EAsyncCalls c)	;
	void					AscCall				(EAsyncCalls c)	;
////////////////////////////////////////////////////////////////////////////////////////
	virtual bool						CanRemoveObject				();
	void								DropTrunkContents			();
////////////////////////////////////////////////////////////////////////
	BONE_P_MAP							bone_map;					//interface for PhysicsShell
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
	friend class CarCollisionDebug;
	xr_unique_ptr<CarCollisionDebug> CollisionTrace;
#endif
	static	void 						ActorObstacleCallback		(bool& do_colide,bool bo1,CPHContact& cphc,SGameMtl* material_1,SGameMtl* material_2);
	static	void						CarBodySurfaceCallback		(bool& do_colide,bool bo1,CPHContact& cphc,SGameMtl* material_1,SGameMtl* material_2);
	static	void						CarRamCallback					(bool& do_colide,bool bo1,CPHContact& cphc,SGameMtl* material_1,SGameMtl* material_2);
	virtual void						PhDataUpdate				(float step)			;
	void						UpdatePhDataObjects		(float Step);
	void						UpdateEngineAndBrakes		(float step);
	void						UpdateDoorState			();
	void						UpdateTransmissionState	();
	void						UpdateSlipSliding		();
	void						UpdateWheelieBoost		();
	void						UpdateDriftBoost			();
	void						UpdateEngineShake		();
	void						UpdateReturnBones		(float step);
	void						UpdateSteeringWheels		();
	void ResetVisualSteering();
	void UpdateVisualSteering();
	void AdvanceTrackSteering(float Step);
	void UpdateTrackSteering();
	bool IsTrackPivot() const;
	bool HasCombinedPedals() const { return fwp && bkp && (b_awd || TrackDrive); }
	bool IsPedalCoast() const { return HasCombinedPedals() && !IsTrackPivot(); }
	void PressBothPedals();
	void CoastWithBothPedals();
	void PrepareTrackPivot(float Step);
	void ApplyTrackPivot(float ForwardSpeed);
	float TrackBrakeInput() const;
	float TrackServiceBrakeBias();
	static float TrackBrakeFraction(float Input, float Factor, float Delta, float OuterSpeed);
	void						StabilizeWheelAxes			();
	void						UpdateSteerAnimation		();
	bool UpdateWheelPhysics(float StepSeconds, bool CheckForSleep);
	bool CanUseSleepingWheels();
	void UpdateSleepingWheels(float StepSeconds);
	float SettledWheelStep = 0.f;
	u64 TireGroundStep = u64(-1);
#ifdef DEBUG_DRAW
	bool SettledAntiGravity = true;
#endif
	static constexpr u32 TireSoundContactTimeoutMs = 100;
public:
	struct SWheel;
private:
	struct WheelStepData
	{
		float SpeedKmH;
		float SlipAlpha;
		float GripRecovery;
		float SecondaryGripRecovery;
		float SlidingThresholdMps;
		bool SpinSlipEnabled;
		bool SlideSlipEnabled;
		bool SpeedSlipEnabled;
		bool ApplyDownforce = false;
		float DownforceSpeed = 0.f;
		float DirectionFactor = 0.f;
		float WheelWeight = 0.f;
		Fvector Down = {};
	};

	void UpdateWheelSuspension(SWheel& Wheel, IKinematics* Kinematics);
	void						StoreAllElementSpawnLocalTransforms	();
	bool						RestoreAllElementSpawnLocalTransforms(const Fmatrix& RestoredForm, bool TrustSavedWheels);
	void						ResolveLoadPenetration				();
	void						RestoreServerPose					(CSE_ALifeCar* Car);
	void						UpdateWheelDownforce		(SWheel& Wheel, const WheelStepData& Data);
	void						UpdateWheelTireSound		(SWheel& Wheel, float SpeedKmH);
	bool						UpdateWheelTraction		(SWheel& Wheel, const WheelStepData& Data);
	void						UpdateWheelTractionTimeout	(SWheel& Wheel);
	void						UpdateWheelAirborneFriction	(SWheel& Wheel);
	float						CalculateRainFrictionLoss	();
	float UpdateRainFriction();
	void						UpdateTraction				(bool slip);
	void						UpdateWaterDrag				(float step);
	virtual void						PhTune						(float step)			;
/////////////////////////////////////////////////////////////////////////
	virtual void						ApplyDamage					(u16 level)				;
	void								UpdateDamageEffects			()						;
	void								RepairDamageItems			()						;
	void								StartExplosionTimer			(float time = -1.f)		;
	void								StopExplosionTimer			()						;
	void								RestoreExplosionState		()						;
	virtual	float						Health						()						{return GetfHealth();}
	virtual void						ChangeCondition				(float fDeltaCondition)	;
	virtual void						StartTimerEffects			()						{};
//////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual CPhysicsShellHolder*		PPhysicsShellHolder			()						{return static_cast<CPhysicsShellHolder*>(this);}
	virtual CPHCollisionDamageReceiver	*PHCollisionDamageReceiver	()						{return static_cast<CPHCollisionDamageReceiver*>(this);}

////////////////////////////////////////////////////////////////////////
	CCarDamageParticles					m_damage_particles;
	float								m_explosion_delay = 0.f;
	bool								m_zero_health_explosion_timer = false;
	float								m_saved_explosion_time = 0.f;
	bool								m_saved_explosion_pending = false;
	bool								m_has_saved_explosion_state = false;
	// A console user-data reload can change the bind overrides of the shared
	// model. The respawned instance must then seat the wheels at the freshly
	// built spawn pose instead of the saved wheel states of the old instance.
	bool								ForceSpawnWheelPose = false;
///////////////////////////////////////////////////////////////////////
public:
	bool								calc_bones_at_once = false;

	// -1 is the driver seat, 0..N-1 are the passenger seats from the model
	// user data. InvalidSeat is returned when no seat is targeted at all.
	static constexpr s16				DriverSeat = -1;
	static constexpr s16				InvalidSeat = -2;
	// Driver plus the passenger seats that the network protocol can address.
	static constexpr u16				MaxPassengerSeats = CSE_ALifeCar::MaxSeatIndex;
	// The console reload respawns the vehicle before the new instance goes
	// online. The id lets net_Spawn re-read the model user data for that
	// instance only, so a later online switch of another car is not affected.
	static void							RequestUserDataReload(ALife::_OBJECT_ID objectId);
	static ALife::_OBJECT_ID			s_PendingUserDataReload;
	// FreeMP: state the occupying client reports to the server. The server
	// stores it on CSE_ALifeCar and the entity broadcast delivers it to the
	// other clients. Door and wheel order matches the local m_doors /
	// m_wheels_map iteration order, which is identical for the same model.
	struct SCarMpState
	{
		bool	Engine = false;
		bool	Light = false;
		u32		Transmission = 0;
		u8		Seat = 0;
		// 0 is no turret, 1..N is the active turret index plus one. The
		// remote client activates the same turret so AnyTurretActive() and
		// the gunner/seat pose match the owner.
		u8		Turret = 0;
		float	Health = 1.f;
		float	Fuel = 0.f;
		xr_vector<CSE_ALifeCar::SDoorState> Doors;
		xr_vector<CSE_ALifeCar::SWheelState> Wheels;
	};
	// A seat can be selected by looking at its bone from the current seat.
	static constexpr float				SeatSwitchMaxAngle = PI * 25.f / 180.f;
	static constexpr float				SeatSwitchMaxDistance = 4.f;

	enum ECarCamType
	{
		EctFirstCam = 0,
		EctSecondCam,
		EctThridCam,
		EctFourthCam,
		EctFiveCam,
		EctMaxCam
	};
	ECarCamType saved_camera = EctFirstCam;

	// Keyboard zoom is continuous and follows rot_speed.z * dt. The mouse
	// wheel uses a fixed slice of rot_speed.z, so one notch does not depend on
	// the frame rate.
	enum class ECarZoomMode : u8
	{
		Continuous,
		FixedStep
	};

	// The fixed tracking point is a development camera: it stays available in
	// Debug and RelWithDebInfo, but not in Release/Shipping builds.
#ifndef MASTER_GOLD
	static constexpr bool FifthCameraEnabled = true;
#else
	static constexpr bool FifthCameraEnabled = false;
#endif

	// Map a persisted camera view to one that exists in this build. Old saves
	// can still store the development camera, which Release must not select.
	static ECarCamType NormalizeCameraView(ECarCamType View)
	{
		return (FifthCameraEnabled || View != EctFiveCam) ? View : EctFourthCam;
	}

	bool rsp = false, lsp = false, fwp = false, bkp = false, brp = false, fwpbkp = false;
	Fmatrix m_root_transform;
	Fvector m_exit_position;
	Fvector m_last_enter_position;
	enum eStateDrive
	{
		drive,
		neutral
	};

	eStateDrive e_state_drive = neutral;

	enum eStateSteer
	{
		right,
		idle,
		left
	};

	eStateSteer e_state_steer = idle;

	bool b_wheels_limited = false;
	bool b_engine_on = false;
	bool b_clutch;
	bool b_starting = false;
// 	bool b_stalling;
	bool b_breaks = false;

	// Engine and headlight state are loaded from the client object chunk before
	// the car finishes net_Spawn; keep them pending until the physics shell,
	// sounds and lights are initialized.
	bool m_saved_engine_on = false;
	bool m_saved_lights_on = false;
	bool m_has_saved_runtime_state = false;
	u32 m_last_server_state_sync = 0;
	// FreeMP: owner actor entity reported by the client, used on the server
	// runtime car when no local actor is attached and by CCar::SyncWrite()
	// instead of dropping the owner on every server tick.
	ALife::_OBJECT_ID m_net_owner = ALife::INVALID_OBJECT_ID;
	// FreeMP: active turret reported by the owner, 0 = none, 1..N = index+1.
	// The server runtime publishes it when no local actor is attached.
	u8 m_net_turret = 0;
	// FreeMP: last health/fuel/door/wheel state reported by the owner. The
	// server runtime car has no actor and does not simulate damage, so its own
	// values stay at the spawn state; publishing the report instead keeps the
	// broadcast current for every observer.
	SCarMpState m_net_state;
	bool m_net_state_valid = false;
	// FreeMP: next allowed state report time; keeps the event channel at a
	// few reports per second instead of one per frame.
	u32 m_next_mp_state_time = 0;

	u32	 m_dwStartTime = 0;
	u32	 m_dwAttachTime;
	Fvector m_grass_trample_position = {};
	Fvector m_grass_trample_forward = {0.f, 0.f, 1.f};
	u32 m_grass_trample_time = 0;
	// The last footprint built from wheel contacts, in car-local space, with the
	// pose it was built at. A car that loses wheel contact for a moment or
	// switches its physics shell off while it stands reuses it instead of
	// dropping the pressed trail or rebuilding it from the wheels.
	bool GrassTrampleContactBoxValid = false;
	Fvector GrassTrampleContactCenter = {};
	float GrassTrampleContactHalfWidth = 0.f;
	float GrassTrampleContactHalfLength = 0.f;
	Fvector GrassTrampleContactPosition = {};
	Fvector GrassTrampleContactAxisK = {0.f, 0.f, 1.f};
	Fvector GrassTrampleContactAxisJ = {0.f, 1.f, 0.f};
	XPROPERTY(LuaReadWrite, Name = "fuel")
	float m_fuel;
	XPROPERTY(LuaReadWrite, Name = "fuel_tank")
	float m_fuel_tank;
	float m_fuel_consumption;
	float m_fuel_consumption_current;
	float m_fuel_speed_factor;
	float m_fuel_speed_optimal;
	float m_fuel_rpm_factor;
	float m_fuel_gas_factor;
	u16	  m_driver_anim_type = 0;
	u16	  m_passenger_anim_type = 0;
	u16	  m_passenger_anim_variant = 0;
	bool  m_passenger_anim_missing_reported = false;
	bool  m_driver_anim_old = false;

	float   m_break_start = 0.f;
	float	m_handbreak_start = 0.f;
	float	m_break_time = 1.f;
// 	float	m_breaks_to_back_rate;
	float	m_power_neutral_factor = 0.25f;//multiplier for power when accelerator is not pressed (0-1,0.25)
	bool	b_exploded = false;
	bool	b_event_exit_car = false;
	u32		m_exit_car_time = 0;
	u16		m_exit_door_bone = BI_NONE;
	bool	b_event_drag_activated = false;
	bool	b_awd = true;
	bool	m_firsteye_panel = false;
	// Hide the actor model in the first-person car view. Third-person views
	// always show it.
	bool	DriverHideFirstPerson = true;
	// Hide the head and arms of a visible first-person driver model. The neck
	// and shoulders stay visible.
	bool	DriverHideHeadArmsFirstPerson = false;
	// Keep the first-person driver model visible but freeze its animations.
	bool	m_driver_first_person_animations = true;
	// Camera yaw threshold in degrees for turning the seated torso and shoulders. 0 disables it.
	float	m_driver_first_person_escape_angle = 0.f;
	// Signed local yaw applied to the first-person model for this frame.
	float	m_driver_first_person_escape_rotation = 0.f;
	enum class EDriverFirstPersonLegs : u8
	{
		Auto,
		None,
		On
	};
	// First-person legs policy, driver_first_person_legs.
	EDriverFirstPersonLegs DriverFirstPersonLegs = EDriverFirstPersonLegs::Auto;
	// Whether the last visibility pass hid the regular actor model for the
	// first-person legs visual.
	bool LastFirstPersonLegsActive = false;
	// Additional OMF with car-specific driver animations. Empty means use the
	// model's standard animation set only.
	shared_str	m_driver_car_animation;
	bool	m_allow_inventory_control = false;
	bool	m_allow_mutant_bite_in_car = false;
	// Personal weapons are disabled by default. This is independent of
	// allow_inventory_control, which only governs the car trunk/inventory UI.
	enum class EPersonalWeaponPolicy : u8
	{
		None,
		Passenger,
		PassengerAndDriver
	};
	enum class EPersonalWeaponClass : u8
	{
		Pistol,
		Firearm,
		// Any weapon the actor can hold, including the knife, binoculars,
		// RPG7, RG6 and the flamethrower. Grenades are not weapons.
		All
	};
	EPersonalWeaponPolicy PersonalWeaponPolicy = EPersonalWeaponPolicy::None;
	EPersonalWeaponClass PersonalWeaponClass = EPersonalWeaponClass::Pistol;
	// Weapon zoom/aim inside the seat. Off by default: the car camera keeps
	// its own zoom, and the actor weapon never enters the aim state.
	bool	PersonalWeaponAim = false;
	// Keep only throttle and brakes available while the driver holds a weapon.
	bool PersonalWeaponRestrictDriverControls = true;
	bool DriverControlsWereRestricted = false;
	// Bullets fired by the seated actor pass through this car instead of
	// damaging it. The muzzle of a personal weapon is usually inside the
	// cabin, so without this the car hits itself on every shot.
	bool	PersonalWeaponIgnoreCarCollision = false;
	// Full-body steering_idle_<type>_* set used while the driver holds a
	// personal weapon. u16(-1) inherits driver_animation_type.
	u16	ArmedDriverAnimType = u16(-1);
	// Slot mask this car has blocked in the actor inventory. Only deltas are
	// sent, because inventory block counters are reference counted.
	u16	AppliedWeaponMask = 0;
	bool	LastWeaponPose = false;
	bool LastHudAnimation = false;
	bool SurgeProtection = false;
	// Last turret selected by the weapon hotkey. u16(-1) means none yet.
	u16	LastTurretIndex = u16(-1);
	bool	m_poltergeist_can_lift = false;
	float	m_interior_volume = 0.7f;
	float	m_hit_stall_threshold = 1.f;
	bool BulletVisualCollision = false;
	float BulletGlassDurability = 0.f;
	CarBulletGlass BulletGlass;
	float BodyDeformationFactor = 0.f;
	float BodyDeformationLightLimit = 0.f;
	float BodyDeformationLightRadius = IKinematics::BodyDentLight::DefaultRadius;
	xr_vector<IKinematics::BodyDentLight> DentLights;
	xr_vector<IKinematics::BodyDentHinge> DentHinges;
	bool HasShiftedHinges = false;
	Fvector DoorDentOffset(IKinematics& Model, u16 Bone) const;
	IKinematics::BodyDentSettings DentSettings;
	float BodyDentHealth = 1.f;
	xr_vector<IKinematics::BodyDent> BodyDents;
	void BindBodyDents(IKinematics& Model);
	void ApplyBodyDents(IKinematics& Model, bool PlayBreakEffects);
	void UpdateBodyDents(const SHit* Impact = nullptr);
	struct BodyContactBuffer;
	xr_shared_ptr<BodyContactBuffer> DentContacts;
	void ClearBodyDents();
	bool WantsPointImpact(u16 Bone) const override;
	void OnBodyContact(ALife::_OBJECT_ID Source, u16 Bone, float Power, const Fvector& Direction, const Fvector& Position, u32 Started, ContactKind Kind, const CPHContact* Contact, bool First) override;
	bool FindBodyImpact(u16 Bone, const Fvector& Direction, const Fvector& Position, Fvector& Center, Fvector& Inward, Fmatrix* ContactToBind = nullptr);
	void FlushBodyContacts(bool Repairing = false);
	xr_vector<IKinematics::BodyDent> SnapshotBodyDents();
	void SaveBodyDents(NET_Packet& Packet);
	void LoadBodyDents(IReader& Packet);
	void SerializeBodyDents(ISaveObject& Object);
	float	m_start_probability = 1.f;
	float	m_hit_anomaly_scale = 1.f;
	float	m_hit_actor_scale = 1.f;
	float	m_trampoline_impulse_factor = 1.f;
	float	m_mutant_hit_impulse_factor = 1.f;
	float	m_burer_gravi_impulse_factor = 1.f;
	float	m_burer_gravi_damage_factor = 1.f;
	// Maximum speed (m/s) the Mincer may add to this car towards its center.
	// Zero keeps the original behaviour without a limit.
	float	MincerPullSpeedLimit = 0.f;
	float	m_push_impulse_factor = 1.f;
	float	m_ram_crash_speed_min_lower = -1.f;
	float	m_ram_crash_speed_min_override = -1.f;
	float	m_ram_crash_speed_max_lower = -1.f;
	float	m_ram_crash_speed_max_override = -1.f;
	float	m_ram_push_scale = 1.5f;
	float	m_ram_max_push_speed = 25.f;
	float	m_ram_contact_memory = 150.f;
	float	m_ram_min_speed = 1.f;
	float	m_ram_separation_bias = 3.f;
	float	m_ram_mutant_push_speed = 0.5f;
	float	m_ram_mutant_slide_scale = 1.f;
	float	m_ram_mutant_slide_lock = 400.f;
	float	m_ram_mutant_slide_flip = 0.5f;
	float	m_ram_mutant_slide_confirm = 150.f;
	float	m_ram_mutant_slide_memory = 600.f;
	float	m_ram_start_push_speed = 0.5f;
	float	RamCorpseTeleportFactor = 1.f;
	// Multiplier of the chassis speed at contact. Zero keeps the native ragdoll velocity.
	float	m_ram_corpse_speed_factor = 1.f;
	float	m_gigant_kick_impulse = -1.f;

	// Car body geometry used by the mutant/NPC slide contact. The box is
	// local to the car and the inverse transform is refreshed once per physics
	// step, so contact callbacks do not invert the matrix for every contact.
	Fvector	m_slide_box_center;
	Fvector	m_slide_box_half;
	Fmatrix	m_slide_inv_xform;
	Fvector	m_slide_axis_x;
	Fvector	m_slide_axis_z;
	u64		m_slide_geometry_step = u64(-1);
	bool	m_slide_geometry_valid = false;
	void	PrepareSlideGeometry();

	struct SSlideGeomBox
	{
		const CODEGeom* Geom = nullptr;
		Fmatrix	Form;
		Fmatrix	Inv;
		Fvector	Half;
		u64		Step = u64(-1);
		bool	Valid = false;
	};

	xr_vector<SSlideGeomBox> m_slide_geom_cache;
	bool	PrepareSlideGeomBox(const CODEGeom* Geom, const Fmatrix& Form, const Fvector& Size,
		Fmatrix& OutInv, Fvector& OutHalf, Fvector& OutAxisX, Fvector& OutAxisZ);

	struct SHeadlightHideaway
	{
		CPhysicsJoint* joint;
		float velocity;
		float force;
		int axis_num;
		SHeadlightHideaway(CPhysicsJoint* joint_ = NULL, float vel = 0.0f, float force_ = 0.0f, int axis = -1)
		{
			joint = joint_;
			velocity = vel;
			force = force_;
			axis_num = axis;
			Switch();
		}
		void Switch(bool hideaways_up = false);
	};
	xr_vector<SHeadlightHideaway> headlight_hideaways;

	struct SEngineDoor
	{
		CPhysicsJoint* joint = nullptr;
		u16 bone_id = BI_NONE;
		u16 Depth = 0;
		Fvector anchor_local; // Model space for the visual dent pivot.
		Fmatrix BindInParent;
		Fvector AxisInParent;
		Fvector AnchorInParent;
		float OpenAngle = 0.f;
		float ClosedAngle = 0.f;
		float BindAngle = 0.f;
		float Speed = 0.f;
		float Force = 0.f;
		bool OpenWhenOff = true;
		float NativeLow = 0.f;
		float NativeHigh = 0.f;
		xr_optional<float> HeldAngle;

		bool Bind(CPhysicsJoint* Joint, const Fmatrix& CarWorld);
		float Target(bool EngineOn) const;
		void Place(float Angle);
		void SetDrive(float Goal, float Velocity);
		void Update(bool EngineOn, float Step);
	};
	xr_vector<SEngineDoor> engine_door;

	struct ReturnTorque
	{
		CPhysicsElement* Element;
		Fvector Torque;
	};
	xr_vector<ReturnTorque> ReturnTorques;

	// A bone that is pulled back to its bind pose by a torque proportional to
	// its joint angles. One force value is shared by all joint axes.
	struct SReturnBone
	{
		size_t TorqueIndex = 0;
		CPhysicsJoint* joint;
		CPhysicsElement* element;
		float force;
		float damping;
		// ODE has no angle rate for full_control AMotors, so the rate is
		// differentiated from the previous step.
		float previous_angle[3];
		bool has_previous_angle;
		SReturnBone(CPhysicsJoint* joint_ = nullptr, CPhysicsElement* element_ = nullptr, float force_ = 0.f, float damping_ = 0.f)
		{
			joint = joint_;
			element = element_;
			force = force_;
			damping = damping_;
			previous_angle[0] = 0.f;
			previous_angle[1] = 0.f;
			previous_angle[2] = 0.f;
			has_previous_angle = false;
		}
	};
	xr_vector<SReturnBone> return_bones;

	// Spawn-local transform of every element in the main car shell, used as a
	// final repair for jointed parts that do not have a dedicated handler
	// (for example a truck cab without return_force).
	struct SElementSpawnLocalForm
	{
		Fmatrix form;
		bool valid = false;
	};
	xr_vector<SElementSpawnLocalForm> m_element_spawn_local;

	struct SWheel: 
	public CDamagableHealthItem
	{
		typedef		CDamagableHealthItem inherited;
		u16									bone_id				;
		bool								inited				;
		// Current collision radius for rolling and effects.
		float								radius				;
		// Original geometry radius for drive/brake calibration and repair.
		float								collision_radius	;
		float								broken_radius_factor;
		struct STireDeformation
		{
			bool Configured = false;
			const xr_atomic_u32* ContactGeneration = nullptr;

			u32 GetGeneration() const
			{
				return ContactGeneration ? ContactGeneration->load(std::memory_order_relaxed) : 0u;
			}

			float RimFactor = 0.55f;
			float BulgeFactor = 0.35f;
			u64 Step = u64(-1);
			Fvector LocalAxis{};
			Fvector Axis{};
			IKinematics::TireContacts Contacts;
			float Depth[2] = { -1.f, -1.f };
		} Tire;
		void RecordTireContact(u64 Step, u32 Generation, const Fvector& Normal, float Depth);
		void BindTireDeformation();
		// Allowed play in degrees at zero health. A broken wheel rocks this far
		// around both axes perpendicular to its spin: the axle
		// perpendicularity row and, for non-steering wheels, the steering axis.
		// A repaired wheel is rigid again.
		float								broken_axis_play	;
		// Axis1 (steering) limits captured at Init(). A broken non-steering
		// wheel widens them into a dead band; repair restores these values.
		float								axis1_lo_stop		;
		float								axis1_hi_stop		;
		CPhysicsElement*					collision_element	;
		float								wheel_vel_factor	;
		float								wheel_trq_factor	;
		float								wheel_diff_power	;
		float								suspension_distance ;
		float SuspensionFreeDroop = 0.f;
		float SuspensionBumpLimit = 0.f;
		// One stroke contributes to one knock until the wheel returns inside its limit.
		u64 SuspensionImpactId = 0;
		xr_optional<bool> WheelGravityOverride;
		float								suspension_force_inc;
		float								suspension_spring_factor;
		float								suspension_damping_factor;
		float								spring_last			;
		float								suspension_inertia	;
		float								damping_last		;
		CPhysicsJoint						*joint				;
		CCar								*car				;
		eState_Steer						wheel_state			;
		bool								drive_wheel			;
		bool								break_wheel			;
		bool								steer_wheel			;
		//wm_shader							tire_trail_wallmark ;
		LPCSTR								tire_trail_wallmark_name;
		float								tire_trail_wallmark_size;
		bool								tire_trail_wallmark_avlbl;

		float								spring_factor_default;
		float								damping_factor_default;
		// Current spring/damping multiplier applied to the joint. Used to
		// restore the original OGF values when the debug anti-gravity switch
		// is toggled.
		float								spring_damping_scale = 1.f;

		bool								tire_sounds;
		float								SkidSoundStartTime = -1.f;
		ref_sound							tire_drive;
		const ref_sound*					tire_drive_source;
		// Additional driving loop for a fully broken wheel. It runs together
		// with tire_drive instead of replacing the surface loop.
		ref_sound							tire_drive_damaged;
		const ref_sound*					tire_drive_damaged_source;
		// Random pitch multiplier picked when a tire loop starts, so two
		// starts of the same sample do not sound identical. It survives for
		// the whole run of the loop and is rolled again on the next start.
		float								tire_drive_frequency_factor;
		float								tire_drive_damaged_frequency_factor;
		float								tire_trail_simulars_factor;
		float								tire_particle_scale;
		float								tire_particle_scale_min;
		float								tire_particle_scale_max;
		// Accumulated skid time per tire: 0 s cold, 2 s working heat, 4 s fully hot.
		static constexpr double WetRoadSmokeHeatSeconds = 2.0;
		static constexpr double MaxTireHeatSeconds = 2.0 * WetRoadSmokeHeatSeconds;
		double TireHeatSeconds = 0.0;

		void UpdateTireHeat(u64 PhysicsStep, float StepSeconds)
		{
			const double Delta = SkidContactStep == PhysicsStep ? StepSeconds : -StepSeconds;
			TireHeatSeconds = clampr(TireHeatSeconds + Delta, 0.0, MaxTireHeatSeconds);
		}

		u64 SkidContactStep = u64(-1);
		u32									WaterParticleTime;
		// Cached down-ray for Play(). It depends only on the wheel centre, so
		// multiple contacts of the same wheel in one physics step reuse it.
		collide::rq_result					GroundProbe;
		u64									GroundProbeStep = u64(-1);
		// The point belongs to the last emitted mark. The step also advances
		// on verified ground samples that do not emit a mark.
		Fvector TireTrailPoint{};
		u64 TireTrailStep = u64(-1);
		u16 TireTrailMaterial = u16(-1);
		float TireTrailElapsed = 0.f;
		float TireTrailGap = 0.f;

		Fvector TireProbeCenter(const Fmatrix& WheelTransform) const;
		void UpdateTireTrail(IWallMarkArray* Marks, const Fvector& Point, const Fvector& Direction);
		void CheckTireTrailGap(u64 Step, float StepSeconds);
		void ResetTireTrail();
		// True when the wheel touches the water surface or is fully submerged.
		// Rain friction must not reduce grip in that case.
		bool								InWater;
		struct WaterProbe
		{
			Fbox Bounds{};
			Fvector From{};
			float Range = 0.f;
			float SurfaceY = -flt_max;
			u16 Material = GAMEMTL_NONE_IDX;
			const CDB::BVHNode* Root = nullptr;
			bool Dry = false;
		};
		WaterProbe Probe;
		float								max_control_velocity;
		// The drive motor was switched to zero-velocity axle friction while
		// the wheel had no ground contact. Restore the drive target on landing.
		bool								AirborneFriction;
		// Torque requested by the engine and by the brakes during the last
		// physics step. Both use the same hinge2 motor parameter.
		float								EngineTorque;
		float								BrakeTorque;
		struct			SWheelCollisionParams
		{
			float							spring_factor		;
			float							damping_factor		;
			float							mu_factor			;
			// Applied base friction for this car on the surface, before wheel,
			// weather and slip multipliers. Equal to the material pair product
			// when there is no car surface override.
			float							surface_friction	;
			// Applied flotation factor: car surface override or the raw value.
			float							surface_flotation	;
			// Material under the wheel, for debug output.
			const SGameMtl*					surface_material	;
			bool IndependentContactFactors = false;
			bool							slide				;
			bool							was_slide			;
			bool							buxe				;
			bool							was_buxe			;
			// Smooth share of the wheel spin lost against the ground, measured
			// from the threshold at which buxe stops: 0 while the wheel grips,
			// 1 while it is airborne, and a wheel-speed-relative value between
			// them during buxe. The differential transfers this share instead
			// of the binary flag.
			float							diff_slip			;
			bool							breaking			;
			bool							breaking_abs		;
			bool							traction			;
			u32								last_contact_time	;
			// Average world position of this wheel's ground contacts during
			// the latest physics step; used by the grass trample footprint.
			Fvector							contact_position	;
			u64								contact_step		;
			u32								contact_count		;
			u64 TrackGripStep = u64(-1);
			float TrackGrip = 0.f;
			float							friction_slip_factor;
			float							friction2_slip_factor;
			float							friction_rain_factor;
			float							friction_nitro_factor;
			float							current_friction_factor;
			float							current_friction2_factor;
			float							break_start;
			SWheel*							pwheel;
			SWheelCollisionParams			();
		}									collision_params	;

	IC	static	void			applywheelCollisionParams				(bool OwnerIsFirst,bool& do_colide,CPHContact& cphc,SGameMtl* material_1,SGameMtl* material_2);
		static	void			WheellCollisionCallback					(bool& do_colide,bool bo1,CPHContact& cphc,SGameMtl* material_1,SGameMtl* material_2)							;
				
				void 			Init									();//asumptions: bone_map is 1. ini parsed 2. filled in 3. bone_id is set 
				void			Load									(LPCSTR section);
		float GetDroopAxisSign() const;
		bool IsWithinSavedWheelTravel(const Fvector& Position, const Fvector& SpawnPosition, float Tolerance) const;
				void			Play									(Fvector c_pos, u16 m1_id, u16 m2_id, bool tire_fulleffects, bool GroundContact);
				void			UpdateSounds							();
				void			UpdateTireDriveLoop						(ref_sound& Drive, const ref_sound*& DriveSource, float& FrequencyFactor, const ref_sound* Sound, const Fvector& WheelCenter, float Volume, float Frequency, bool WheelStopped);
				void			PlayBreakSound							();
				void 			RestoreNetState							(const CSE_ALifeCar::SWheelState& a_state, bool fromSave)								;
				void 			SaveNetState							(NET_Packet& P)																					;
				void 			ApplyDriveAxisVel						(float vel)																						;
				void 			ApplyDriveAxisTorque					(float torque)																					;
				void 			ApplyDriveAxisVelTorque					(float vel,float torque)																		;
				void 			ApplySteerAxisVel						(float vel)																						;
				void 			ApplySteerAxisTorque					(float torque)																					;
				void 			ApplySteerAxisVelTorque					(float vel,float torque)																		;
				void 			SetSteerLoLimit							(float lo)																						;
				void			SetSteerHiLimit							(float hi)																						;
				void			SetSteerLimits							(float hi,float lo)																				;
				float			GetDriveAngleRate();
				float			GetSurfaceSpeed();
				float			GetSteerAngleRate();
				float			GetSteerAngle();
				void			Neutral();
				bool			IsDamaged			() { return Health() < m_max_health; }
				bool			IsBroken			() const { return GetMaxHealth() > 0.f && GetHealth() <= 0.f; }
				enum eWheelType
				{
					wheel          = (1 << 0),
					wheel_drive    = (1 << 1),
					wheel_breaking = (1 << 2),
					wheel_steering = (1 << 3),
					wheel_all	   = wheel | wheel_drive | wheel_breaking | wheel_steering
				};
				Flags32 WheelFlags;
				void			UpdateWheelSize	();
				float			RadiusRatio		(float ReferenceRadius) const;
				// Current play in radians for both axes perpendicular to the
				// spin: nonzero only while the wheel is broken and loaded, so
				// the ODE hinge, the axis1 stops and the post-step projection
				// agree.
				float			GetAxisPlay				() const;
				void			UpdateAxisPlay			();
				// Current damage stage: 0 healthy, 1 damaged, 2 broken. Used by
				// the debug panel to color the health line.
				u16				GetDamageLevel			() { return DamageLevel(); }
				// World direction for the wheel damage particles. It is derived
				// from the wheel's current orientation, so the effect rotates
				// with the wheel instead of using a fixed world axis.
				Fvector			GetDamageParticleDirection	() const;
				virtual void	ApplyDamage				(u16 level) override;
				// Overrides CDamagableHealthItem::Hit so the wheel can detect
				// the transition into the broken state and play the pop once.
				virtual void	Hit						(float P) override;
				virtual void	Repair					() override;
		SWheel(CCar* acar)
		{
			bone_id=BI_NONE;
			car=acar;
			joint=NULL;
			inited=false;
			radius = 0.f;
			collision_radius = 0.f;
			broken_radius_factor = 1.f;
			broken_axis_play = 1.f;
			axis1_lo_stop = 0.f;
			axis1_hi_stop = 0.f;
			collision_element = nullptr;
			drive_wheel = false;
			break_wheel = false;
			steer_wheel = false;
			tire_sounds = false;
			tire_drive_source = nullptr;
			tire_drive_damaged_source = nullptr;
			tire_drive_frequency_factor = 1.f;
			tire_drive_damaged_frequency_factor = 1.f;
			WaterParticleTime = 0;
			InWater = false;
			WheelFlags = {0};
			max_control_velocity = 0.f;
			AirborneFriction = false;
			EngineTorque = 0.f;
			BrakeTorque = 0.f;
			wheel_diff_power = 1.f;
		}
	};
	struct SWheelDrive  
	{
		SWheel* pwheel;
		float	pos_fvd;
		float	gear_factor;
		float TrackSide = 0.f;
		float SprocketRadius = 0.f;
		float TrackHoldTorque = 0.f;
		float BeltRadius() const { return SprocketRadius > 0.f ? SprocketRadius : pwheel->radius; }
		void	Init		()						;
		void	Drive		()						;
		void	Neutral		()						;
		void	UpdatePower	()						;
		float	ASpeed		()						;
		float   ASpeedMaximum()						;
		void	Load		(LPCSTR /*section*/){}	;
	};
	struct SWheelSteer 
	{
		SWheel* pwheel;
		float pos_right;
		float lo_limit;
		float hi_limit;
// 		float steering_velocity;
		float steering_torque;
		bool  limited;			//zero limited for idle steering drive
		eState_Steer HeldSteer = wheel_idle;
		enum class CenterState : u8
		{
			Free,
			FromNegative,
			FromPositive,
			Held
		};
		CenterState Center = CenterState::Free;
		float GetSteerAngle()
		{
			return -pos_right*pwheel->joint->GetAxisAngle(0);
		}
		void	 Init		()						;
		void	 SyncJointParams()						;
		void	 SteerRight	()						;
		void	 SteerLeft	()						;
		void	 Steer		(bool bLeft)			;
		float	 CalculateSteerSpeed(float steer_angle, float direction);
		void	 SteerIdle	()						;
		void	 Limit		()						;
		void	 Load		(LPCSTR /*section*/){}	;

	};
	struct SWheelBreak 
	{
		float TrackSide = 0.f;
		SWheel			*pwheel							;
		// Configured torques before the per-wheel radius calibration. Init()
		// may run again after a shell rebuild, so the scaled values are
		// recomputed from these instead of multiplying an already scaled value.
		float			break_torque_base				;
		float			hand_break_torque_base			;
		float			break_torque					;
		float			hand_break_torque				;
		void		 Init			(float BrakeRadius);
		void		 Break			(float k, float TrackBias);
		void		 HandBreak		(float k)			;
		void		 Neutral		()					;
		void		 Load			(LPCSTR section)	;
	};

	struct SExhaust
	{
		u16					bone_id;
		xr_shared_ptr<CParticlesObject>	p_pgobject;
		xr_shared_ptr<CParticlesObject>	p_pgobject_damaged;
		xr_shared_ptr<CParticlesObject>	p_pgobject_nitro;
		CCar*				pcar;
		CParticlesObject*	GetActiveParticles	() const;
		CParticlesObject* SelectExhaustForPlayback();
		void SetParentMotionOverride(float Value);
		void Init();
		void Play();
		void Stop();
		bool Refresh();
		void Update();
		void Clear ();
		void PlayNitro();
		void StopNitro();
		void PlayPop();
		SExhaust(CCar* acar)
		{
			bone_id=BI_NONE;
			pcar=acar;
			p_pgobject = nullptr;
			p_pgobject_damaged = nullptr;
			p_pgobject_nitro = nullptr;
		}
		~SExhaust();
	};

	struct SDoor;
	struct SDoor :
	public CDamagableHealthItem
	{
		typedef CDamagableHealthItem inherited;
		static void ClosedBoneCallback(CBoneInstance* B);
		void PinClosedPose();
		u16 bone_id;
		CCar* pcar;
		bool  update;
		CPhysicsJoint*  joint;
		float			torque;
		float			hold_torque;
		bool			hold_applied;
		float			a_vel;
		float			pos_open;

		bool			NoEntryExit = false;
		bool			NoOpenInside = false;
		bool			NoOpenOutside = false;
		bool			broken_door_handle;
		bool			spring_loaded_door;
		bool			hold_at_speed;
		bool			lamba_door;
		// Doors that share a non-empty exclusive_group cannot be open at the
		// same time: starting an opening is refused while another door of the
		// group is opening, opened or broken. An empty value means no group.
		shared_str		exclusive_group;

// 		float			dist_to_door;
		float			dist_to_door_avlbl;
		float			opened_angle;
		float			closed_angle;
		float			spring_opened_angle;
		Fbox			ExitArea;
		bool			ExitAreaValid;
		Fobb			ExitCollisionBounds{}; // Door collision in bone space, also available while the leaf is deactivated.

		float			default_opened_angle;
		float			default_closed_angle;
		float			default_lin_resist;
		float			default_ang_resist;
		Fvector			default_hinge_axis;
		float			default_joint_sf;
		float			default_joint_df;
		float			default_axis_sf;
		float			default_axis_df;

		float			saved_mass;
		bool			recursive_door;
		ref_sound		snd_door_close;
		ref_sound		snd_door_open;
		u32				real_open_time;
		u32				real_close_time;
		// Time when the current opening attempt started and whether it ran
		// out its timeout. A door blocked by geometry, another door or the
		// actor must not keep pushing, so the opening effort is released and
		// the door counts as open.
		u32				OpenStartTime;
		bool			OpenForceReleased;
// 		u32				switch_time;
		bool			no_deactivate;
		// A no_deactivate door keeps its collision while closed: instead of
		// destroying the leaf element and the hinge, the closed leaf is pinned
		// to its parent by a fixed joint. LatchPending keeps the closing motor
		// alive while the latch is retried; LatchLegacy is the old deactivation
		// scheme used when the latch cannot be established.
		enum ELatch
		{
			LatchNone,
			LatchPending,
			LatchFixed,
			LatchLegacy
		};
		ELatch			LatchMode;
		IPHWeld*		LatchJoint;
		// Start time of the pending latch retry; bounds the retry before the
		// door falls back to the legacy deactivation scheme.
		u32				LatchPendingStart;
		// Physics operations cannot run during the ODE step, so calls coming
		// from Update() are recorded here and executed by FlushDeferredPhysics().
		enum class EUnlatch : u8
		{
			None,
			Open,
			KeepPose
		};
		EUnlatch		DeferredUnlatch;
		bool			DeferredLatch;
		bool			DeferredLegacy;
		bool			DeferredActivate;
		bool			DeferredBreak;
		bool			DeferredRepair;
		bool			DeferredReleaseLatch;
		bool			DeferredMotor;
		float			DeferredMotorForce;
		float			DeferredMotorVel;
		bool			DeferredMotorHold;
		enum EMotorWake : u8
		{
			MotorWakeNone,
			MotorWakeAlways,
			MotorWakeIfShellEnabled
		};
		EMotorWake		DeferredMotorWake;
		bool			DeferredAirResistance;
		float			DeferredAirResistanceLinear;
		float			DeferredAirResistanceAngular;
		Fvector2		door_plane_ext;
		_vector2<int>	door_plane_axes;
		Fvector			door_dir_in_door;
		Fmatrix			closed_door_form_in_object;
		Fmatrix			closed_door_form_in_parent = Fidentity;
		Fvector			hinge_axis_in_object;
		Fvector			hinge_anchor_in_object;
		void RebuildFromSavedOrientation();
		void Use();
		bool Switch();
		void Init();
		bool IsDamaged() { return state == broken || Health() < m_max_health; }
		// Both return false when the opening is refused by the exclusive group.
		// An already started opening is never refused, only a new one.
		bool Open();
		void Close();
		bool IsFullyOpen();
		bool Reopen();
		// A new opening is allowed while no other door of the same group is
		// opening, opened or broken. Doors without a group are always allowed.
		bool CanStartOpening() const;
		void Break();
virtual void ApplyDamage(u16 level);
		virtual void Repair();
		void Update();
		float GetAngleRate();
		float GetAngle();
		bool CanEnter(const Fvector& pos,const Fvector& dir,const Fvector& foot_pos);
		bool IsInArea(const Fvector& pos,const Fvector& dir);
		bool IsFront (const Fvector& pos,const Fvector& dir);
		bool CanExit(const Fvector& pos, const Fvector& dir, bool& DirectHit);
		bool RayHitsClosedDoor(const Fvector& Pos, const Fvector& Dir, float* HitDistance = nullptr);
		bool TestPass(const Fvector& pos,const Fvector& dir);
		bool IsExitThroughDoor(const Fvector& pos, const Fvector& dir, float* HitDistance = nullptr);
		void BuildExitArea();
		bool GetLocalDoorBounds(Fobb& OutBounds) const;
		// Closed-door world matrix: follows the cab rather than the swung leaf.
		bool GetClosedDoorWorld(Fmatrix& DoorWorld);
		// Centre of the closed-door collision volume in world space. Falls back
		// to the visual leaf bounds and then to the hinge position.
		Fvector GetCollisionCenter();
		void GetExitPosition(Fvector& pos);
		Fvector GetWorldPosition();
		Fvector GetClosedWorldPosition();
		bool IsDistOfSight(const Fvector& pos);
		bool IsLineOfSight();
		void ApplyTorque(float atorque,float aa_vel);
		void ApplySpringTorque(float atorque,float aa_vel);
		void NeutralTorque(float atorque);
		void RequestMotor(float Force, float Vel, EMotorWake Wake, bool Hold);
		void ApplyMotorNow(float Force, float Vel, EMotorWake Wake, bool Hold);
		void RequestAirResistance(float Linear, float Angular);
		void ApplyAirResistanceNow(float Linear, float Angular);
		void ClosingToClosed(bool obuser = true);
		// Closed state of a no_deactivate door: the leaf keeps its collision and
		// is pinned by a fixed joint instead of being deactivated. A door whose
		// hinge cannot be pinned right now keeps the closing motor for a while
		// and falls back to the old deactivation if it does not settle.
		void Deactivate();
		void DeactivateLegacy();
		void DeactivateLegacyNow();
		bool IsLatched() const { return LatchMode == LatchFixed && LatchJoint != nullptr; }
		CPhysicsShell* GetDoorShell() const;
		bool IsLatchPermanentlyImpossible() const;
		bool CanLatch() const;
		bool TryLatch();
		void RetryLatch();
		// Removes the latch and revives the hinge so the leaf can move again.
		void Unlatch(EUnlatch Action);
		void UnlatchNow(EUnlatch Action);
		// Removes the latch without reviving the hinge; used while the shell is
		// torn down, because a fixed joint must not outlive its bodies.
		void ReleaseLatch();
		void ReleaseLatchNow();
		void RemoveLatchJoint();
		void EnsureHingeActive();
		void ActivateHingeNow();
		void ApplyBreakHingeNow();
		void ApplyRepairHingeNow();
		void FlushDeferredPhysics();
		void ClearDeferredPhysics();
		// True when the leaf is close enough to the closed pose to be pinned.
		bool IsAtClosedPose(float MaxAngle);
		// Aligns the live leaf with the closed pose and the motion of its parent.
		bool SnapLeafToClosedPose();
		void ClosedToOpening(bool obuser = true);
		void PlaceInUpdate();
		void RemoveFromUpdate();
		void SaveNetState(NET_Packet& P);
		void RestoreNetState(const CSE_ALifeCar::SDoorState& a_state, bool fromSave);
		void FinalizeRestoreAfterLoad();
		void SetDefaultNetState();
		enum eState
		{
			opening,
			closing,
			opened,
			closed,
			broken
		};
		eState state;
		SDoor(CCar* acar)
		{
			bone_id=BI_NONE;
			pcar=acar;
			joint=NULL;
			state=closed;
			torque=500.f;
			hold_torque=500.f;
			hold_applied=false;
			a_vel=M_PI;
// 			dist_to_door = 0.0f;
			dist_to_door_avlbl = 3.0f;
			spring_opened_angle = 0.f;
			ExitArea.invalidate();
			ExitAreaValid = false;

			broken_door_handle = false;
			spring_loaded_door = false;
			hold_at_speed = false;
			lamba_door = false;

			real_close_time = 0;
			real_open_time = 0;
			OpenStartTime = 0;
			OpenForceReleased = false;
			recursive_door = false;
			no_deactivate = false;
			LatchMode = LatchNone;
			LatchJoint = nullptr;
			LatchPendingStart = 0;
			DeferredUnlatch = EUnlatch::None;
			DeferredLatch = false;
			DeferredLegacy = false;
			DeferredActivate = false;
			DeferredBreak = false;
			DeferredRepair = false;
			DeferredReleaseLatch = false;
			DeferredMotor = false;
			DeferredMotorForce = 0.f;
			DeferredMotorVel = 0.f;
			DeferredMotorHold = false;
			DeferredMotorWake = MotorWakeNone;
			DeferredAirResistance = false;
			DeferredAirResistanceLinear = 0.f;
			DeferredAirResistanceAngular = 0.f;
			default_lin_resist =0.f;
			default_ang_resist =0.f;
			saved_mass = 0.f;
			hinge_axis_in_object.set(0.f, 1.f, 0.f);
			hinge_anchor_in_object.set(0.f, 0.f, 0.f);
		}
	};

	struct SCarSound
	{
		ref_sound					snd_engine							;
		ref_sound					snd_engine_start					;
		ref_sound					snd_engine_stop						;
		xr_vector<ref_sound>		snd_transmission					;
		xr_vector<ref_sound>		snd_suspension						;
		struct SSuspensionImpact
		{
			u64 Id = 0;
			float Peak = 0.f;
			float AppliedVolume = 0.f;
			Fvector LocalPos{};
		};
		SSuspensionImpact PendingSuspensionImpact{1};
		xr_vector<SSuspensionImpact> SuspensionImpacts; // Indexed by sound variant; tails can overlap.
		size_t LastSuspensionVariant = 0;
		float LastSuspensionSoundTime = -1000.f;
		xr_vector<ref_sound>		snd_lights							;
		xr_vector<ref_sound> LightBreakSounds;
		float LastBodyBreakTime = -1000.f;
		ref_sound					snd_gas								;
		ref_sound					snd_brake_release					;
		ref_sound					snd_valve							;
		ref_sound					snd_turbo							;
		ref_sound					snd_limiter							;
		ref_sound					snd_idle							;
		ref_sound					snd_engine_decel					;
		ref_sound					snd_engine_heavy					;
		ref_sound					snd_blower							;
		ref_sound					snd_nitro							;
		ref_sound					snd_nitro_start						;
		ref_sound					snd_nitro_stop						;
		ref_sound					snd_whine							;
		ref_sound					snd_whine_reverse					;
		ref_sound					snd_horn							;
		ref_sound					snd_pop								;
		ref_sound					snd_fire							;

		// Extra copies of the main engine sounds played from the middle of the
		// exhaust bones. While the copy is sounding, the pair is split by
		// frequency and balanced for equal power.
		struct SExhaustsSoundPosition
		{
			struct SFilterState
			{
				bool						PrimaryHighPass = false;
				bool						PrimaryLowPass = false;
				bool						ExhaustLowPass = false;
				bool						ExhaustHighPass = false;
			};

			ref_sound					Engine							;
			ref_sound					Idle							;
			ref_sound					Decel							;
			ref_sound					Heavy							;
			ref_sound					EngineStart						;
			ref_sound					EngineStop						;
			Fvector						LocalPosition{};
			float						CutoffHz = 300.f;
			bool						Inverted = false;
			SFilterState				EngineFilter{};
			SFilterState				IdleFilter{};
			SFilterState				DecelFilter{};
			SFilterState				HeavyFilter{};
			SFilterState				EngineStartFilter{};
			SFilterState				EngineStopFilter{};
			bool						Enabled = false;
			bool						PositionResolved = false;
			bool						HasPosition = false;
			void	Init				(const ref_sound& EnginePrimary, const ref_sound& IdlePrimary, const ref_sound& DecelPrimary, const ref_sound& HeavyPrimary, const ref_sound& EngineStartPrimary, const ref_sound& EngineStopPrimary);
			void	ResolvePosition		(CCar* Car);
			void	Destroy				();
			bool	IsActive			() const { return Enabled && PositionResolved && HasPosition; }
		};
		SExhaustsSoundPosition ExhaustsSoundPosition;
		bool						IdleStartFadePending = false;
		bool						IdleStartFadeActive = false;
		u32							IdleStartFadeStartTime = 0;

		enum ESoundState
		{
			sndOff,
			sndStalling,
			sndStoping,
			sndStarting,
			sndDrive
		} eCarSound;
		void	Update				()							;
		void	UpdateStarting		()							;
		void	UpdateStalling		()							;
		void	UpdateDrive			()							;
		void	SwitchState			(ESoundState new_state)		;
		void	SetSoundPosition	(ref_sound	&snd)			;
		void	SetEngineSoundPosition	(ref_sound &snd)		;
		void	UpdateEngineVoiceFilters(ref_sound& Sound, ref_sound& Exhaust, SExhaustsSoundPosition::SFilterState& Filter);
		void	SetPrimaryVoiceFilters(ref_sound& Sound, SExhaustsSoundPosition::SFilterState& Filter, bool Enabled);
		void	PlayEngineLoop		(ref_sound& Sound, ref_sound& Exhaust, SExhaustsSoundPosition::SFilterState& Filter);
		void	PlayEngineOneShot	(ref_sound& Sound, ref_sound& Exhaust, SExhaustsSoundPosition::SFilterState& Filter, float Volume, u32 Flags);
		void	StopEngineVoice		(ref_sound& Sound, ref_sound& Exhaust);
		void	StopStarterVoice	()							;
		void	SetEngineLoopFrequency(ref_sound& Sound, ref_sound& Exhaust, float Frequency);
		void	SetEngineVoiceVolume	(ref_sound& Sound, ref_sound& Exhaust, SExhaustsSoundPosition::SFilterState& Filter, float Volume);
		void	SetEngineVoicePosition	(ref_sound& Sound, ref_sound& Exhaust);
		void	ResetIdleStartFade	()							;
		float	UpdateIdleStartFade	(bool IdlePlaying)			;
		void RecordSuspensionTravel(SWheel& Wheel, float Distance, const Fvector& LocalPos);
		void UpdateSuspensionSounds();
		void	SwitchOff			()							;
		void	SwitchOn			()							;
		void	Init				()							;
		void	Destroy				()							;
		void	Start				()							;
		void	Stop				()							;
		void	Stall				()							;
		void	StopSounds			(ESoundState new_state)		;
		void	Drive				()							;
		void	TransmissionSwitch	()							;
		void	Suspension			()							;
		void	LightsSwitch		()							;
		void PlayBodyBreak(const Fvector* LampPosition, const Fvector* GlassPosition);
		void	Gas					()							;
		void	BrakeRelease		()							;
		void	Valve				()							;
		void	NitroStart			()							;
		void	NitroStop			()							;
		void	PopSound			()							;
		void	Whine				()							;
		void	Horn				(bool start)				;
		void	StartFire			()							;
		void	StopFire			()							;

				SCarSound			(CCar* car)					;
				~SCarSound			()							;
		Fvector	relative_pos									;
		Fvector relative_engine_pos								;
		bool	RelativeEnginePositionSet = false				;
		//Fvector relative_engine_exhaust_pos						;
		float	volume											;
		u32		engine_start_delay								;//snd_engine starts after engine_start_delay ms by snd_engine_start
		u32		time_state_start								;
		CCar*	pcar											;
	} *m_car_sound;

private:
	typedef CEntity			inherited;

	// Engine sound, tachometer and pressure gauge share the same nitro multiplier.
	struct SDriveFeedback
	{
		float Pitch;
		float Volume;
	};
	static constexpr SDriveFeedback NormalDriveFeedback{1.f, 0.9f};
	static constexpr SDriveFeedback NitroDriveFeedback{1.05f, 1.f};

	SDriveFeedback GetDriveFeedback() const
	{
		return m_nitro_engage ? NitroDriveFeedback : NormalDriveFeedback;
	}

private:
	int						m_car_weapon_slots = 99;
	xr_vector<CCarTurret*>	m_car_weapons;
	CCarTurret*				m_gunner_turret = nullptr;
	u16						m_pending_turret_index = u16(-1);
	// The saved camera view has to be re-applied when the car data is loaded
	// after the driver is already attached.
	bool					m_pending_camera_view = false;
	float					m_steer_angle = 0.f;
	CarSteeringHistory SteeringHistory;
	float VisualSteerAngle = 0.f;
	float					m_wheel_angle = 0.f;
	s8						m_steer_anim_state = 0;
	bool DriverSteeringAnimation = true;
	float					m_steer_factor;
	bool					m_repairing = false;
	float					RepairAmount = 0.2f;
	shared_str				RepairItem;
	shared_str				RefuelItem;
	float					RefuelAmount = -1.f;

	CarBattery Battery;
	void UpdateBattery(u32 Milliseconds);
	float BatteryRpmFraction() const;
	bool HasElectricalPower() const;
	void NotifyBatteryLow();

	u16						m_bone_trunk = BI_NONE;
	CCameraBase*			camera[EctMaxCam];
	CCameraBase*			active_camera = nullptr;
	// FOV aim zoom while the seat is occupied without a personal weapon.
	// Pressing the aim key arms a smooth transition; the current weapon state
	// is checked in cam_Update so drawing a weapon cancels it immediately.
	bool					m_camera_aim_held = false;
	float					m_camera_aim_factor = 0.f;
	float					m_camera_aim_zoom_factor = 55.f;
	float					m_camera_inertion_n = 0.9f;
	float					m_camera_inertion_k = 0.9f;
	float					m_camera_angle_factor = 1.f;
	void					SetHudRainSheltered(bool Sheltered);
	// When false, all cabin rain handling is skipped for this car: no shader
	// shelter for dryness or vegetation clipping and no HUD wetness shelter.
	bool					RainCabinEnabled = true;
	// R4 rain pass, model space: surfaces inside the cabin volume that face its center stay dry
	Fbox					RainCabin{};
	Fvector					RainCabinCenter{};
public:
	// Cars the actor sees (feel vision) and the one it drives keep their cabins dry in the rain
	static void			CollectRainShelters(CActor& Actor, xr_vector<CObject*>& Seen);
private:
	float					m_camera_near_firsteye = 0.05f; // Near plane in the cabin, so the roof and pillars next to the head are not clipped
	float					break_start_dt = 0.0f;
	// Brake state sampled after the handbrake has been applied. A key release
	// can clear the per-wheel torque before the next physics step re-applies
	// it, so render-side readers use this cache instead of polling the wheels
	// and blinking the stop lights in that gap.
	bool					m_brake_effects_active = false;
	Fvector					m_camera_position[EctMaxCam];
	xr_optional<Fvector>	FirstPersonSeatOffset;
	Fvector					CarCameraDirection = {};
// 	Fvector					carCameraNormal;
	float					m_camera_inert_x = 0.f;
	float					m_camera_inert_z = 0.f;
	u32						m_camera_last_mmove_time;

	////////////////////////////////////////////////////
	friend struct SWheel;
	friend struct SDoor;
	friend struct SCarLight;

	struct SSurfaceParams
	{
		bool	HasFriction		= false;
		float	Friction		= 1.f;
		bool	HasFlotation	= false;
		float	Flotation		= 1.f;
	};

	// Per-material overrides loaded from the car surface params section.
	xr_map<int, SSurfaceParams>	m_surface_params;
	// Last static-level surface touched by the car body, for debug output.
	float						m_body_surface_friction		= 1.f;
	float						m_body_surface_flotation	= 1.f;
	const SGameMtl*				m_body_surface_material		= nullptr;
	// True when at least one wheel touches the water. While it is set,
	// UpdateWaterDrag() owns the water drag and the body liquid contact
	// flotation is suppressed to avoid two drag sources at the surface.
	bool						WheelsInWater				= false;
	// Water material and surface height under the wheels, used by the actor
	// condition while the character movement is disabled in the car.
	u16							m_water_material_idx		= GAMEMTL_NONE_IDX;
	float						m_water_y					= -flt_max;

	xr_map   <u16,SWheel>	m_wheels_map;
	xr_vector <SWheelDrive> m_driving_wheels;
	xr_vector <SWheelSteer> m_steering_wheels;
	xr_vector <SWheelBreak> m_breaking_wheels;
	xr_vector <SExhaust>	m_exhausts;
	xr_vector <u16>			m_steers;
	xr_vector <u16>			m_indoor_l_available_doors;

	CCarDriverHands			DriverHands;
	CCarDriverLegs			DriverLegs;

	// Detector mounted on a car bone, see CarDetector.cpp and the
	// detector_bone / detector_offset / detector_rotation keys in car_definition.
	CCustomDevice*			MountedDetector = nullptr;
	u16						DetectorBone = BI_NONE;
	Fvector					DetectorOffset = {0.f, 0.f, 0.f};
	Fvector					DetectorRotation = {0.f, 0.f, 0.f};
	Fmatrix					DetectorWorldXform = Fidentity;
	u16 DetectorBody = BI_NONE;
	Fmatrix DetectorBodyToMount = Fidentity;

	shared_str				m_exhaust_particles;
	// Last parent motion override applied to this car's particle effects.
	// -2 is outside the command range, so the first UpdateCL applies the value.
	float					m_applied_particle_parent_motion_override = -2.f;
	shared_str				m_exhaust_particles_damaged = "";
	shared_str				m_nitro_particles = "";
	shared_str				m_pop_particles = "";
	SDoor*					FindInsideDoor				(const Fvector& LookPos, const Fvector& LookDir);
	xr_map	  <u16,SDoor>	m_doors;
	xr_map <int, SDoor*>	m_doors_recurs;
	xr_vector <SDoor*>		m_doors_update;
	xr_vector <Fvector4>	m_gear_ratious;

	struct SPassengerSeat
	{
		u16					BoneId = u16(-1);
		Fmatrix				SeatTransform;
		Fvector				RestPosition;
		Fvector				CameraPosition;
	};

	// Passenger seats are parsed from passenger_place_N / passenger_position_N
	// / passenger_direction_N / camera_pos_firsteye_passenger_N in car_definition.
	xr_vector<SPassengerSeat> m_passenger_seats;
	s16						m_current_seat = DriverSeat;
	// Seat selected on entry or restored from a save, applied by attach_Actor.
	s16						m_pending_seat = DriverSeat;

	Fmatrix					m_sits_transforms; // driver_place
	Fvector					DriverSeatRestPosition = {};
	float					m_current_gear_ratio = dInfinity;

	/////////////////////////////////////////////////////////////
	bool					b_auto_transmission_stop = false;
	bool					b_cvt_transmission = false;
	bool					b_nitro_engage = false;
	/////////////////////////////////////////////////////////////
	float					m_doors_torque_factor = 2.f;
	float					m_doors_hold_factor = 1.f;
	bool					m_doors_hold_at_speed = false;
	float					m_doors_vel_factor = 1.f;
	float					DoorsLinearFactor = 0.f;
	float					DoorsAngularFactor = 0.f;
	// Defaults for every door of the car; a door bone section may override
	// each of them.
	bool					m_doors_no_deactivate = false;
	float					m_doors_use_distance = 3.f;
	bool					DoorsNoEntryExit = false;
	bool					DoorsNoOpenInside = false;
	bool					DoorsNoOpenOutside = false;
	bool					m_doors_spring_loaded = false;
	bool					m_doors_broken_door_handle = false;
	bool					m_doors_lamba_door = false;
	shared_str				m_doors_exclusive_group;
	/////////////////////////////////////////////////////////////
	// Cars-Ext tire trails use dedicated wallmark arrays because the stock
	// IXRAY material library has no collide marks for objects\car_wheel.
	FactoryPtr<IWallMarkArray> m_tire_wallmarks_ground;
	FactoryPtr<IWallMarkArray> m_tire_wallmarks_dirt;
	FactoryPtr<IWallMarkArray> m_tire_wallmarks_grass;

	// Tire slip particles from vehicles.ltx. A missing per-surface key
	// falls back to tire_particle_name; an empty name keeps the material
	// pair particles and the generic dust fallback.
	shared_str				m_tire_particle_ground;
	shared_str				m_tire_particle_dirt;
	shared_str				m_tire_particle_grass;
	shared_str				m_tire_particle_water;

	enum ETireSurface
	{
		TireSurfaceRoad,
		TireSurfaceWetRoad,
		TireSurfaceDirt,
		TireSurfaceGrass,
		TireSurfaceWater,
	};

	bool RoadIsWet = false;
	// Dedicated wheel sounds, loaded from vehicles.ltx with LA defaults.
	ref_sound				m_tire_sound_road;
	ref_sound				TireSoundRoadWet;
	ref_sound				m_tire_sound_dirt;
	ref_sound				m_tire_sound_grass;
	ref_sound				m_tire_sound_water;
	ref_sound				m_tire_skid_sound_road;
	ref_sound				TireSkidSoundRoadWet;
	ref_sound				m_tire_skid_sound_dirt;
	ref_sound				m_tire_skid_sound_grass;
	ref_sound				m_tire_skid_sound_water;
	// Optional broken-wheel audio. There are no defaults: when the key is not
	// set in vehicles.ltx, the sound stays silent. The damaged loop plays on
	// top of the normal surface loop, and the pop plays once on the break.
	ref_sound				m_tire_sound_damaged;
	ref_sound				m_tire_sound_pop;
	/////////////////////////////////////////////////////////////

	float					m_max_power					;//best rpm
	float					m_power_reverse_factor		 = 0.f;
	float					m_power_increment_factor	 = 0.5f;
	float					m_power_decrement_factor	 = 0.5f;
	float					m_rpm_increment_factor		 = 0.5f;
	float					m_rpm_decrement_factor		 = 0.5f;
	float					m_rpm_start_factor			 = 1.5f;
	float					m_rpm_brp_increment_factor	 = 1.f;
	float					m_rpm_brp_decrement_factor	 = 1.f;
	float					m_wheels_spin_factor_start = 0.75f;
	float					m_wheels_spin_factor_stop = 0.8f;
	float					m_wheels_sound_delay = 0.1f;
	float					m_wheels_sound_timer = 0.f;
	u32						m_collision_sound_time = 0;
	/////////////////////porabola
	float m_a,m_b,m_c;

	float					m_current_engine_power = 0.f;
	float					m_current_rpm = 0.f;
	float					m_current_rpm_brp_n = 1.f;
	float					m_current_rpm_brp_n_max = 2.f;
	float					m_current_rpm_brp_decrease = 1.f;
	float					m_current_slip_sliding = 0.0f;
	float					m_slip_sliding_threshold = 0.6f;
	float					m_vel_sliding_threshold = 5.0f; // km/h // km/h
	float					m_axle_friction;
	u32						m_last_contact_time = 0;
	u32						m_hit_engine_time = 0;
	float					m_slip_start_time = 0.f;
	float					m_steer_boost = 0.f;
	u32						m_steer_boost_frame = 0;
	// The car physics coefficients were tuned for the original 0.01 s fixed step. Keep the compensation explicit when fixed_step is used directly.
	static constexpr float	FixedStepCompensation = 100.f;
	float					m_steer_turn_factor = 1.f;
	float					m_steer_counter_turn_factor = 0.5f;
	float					m_steer_turn_compensation = 0.5f;
	float					m_steer_turn_compensation_max = 0.3f;
	float					m_steer_turn_delta = 0.2f;

	float					m_transmission_switch_rpm = 0.f;
	enum class ETransmissionStage : u8
	{
		Drive,
		SwitchUp,
		SwitchDown
	};
	ETransmissionStage		m_transmission_stage = ETransmissionStage::Drive;
	bool					m_gear_switch_reverse = false;
	float					m_transmission_switch_delay = 0.4f;
	float					m_transmission_switch_power_factor = 0.5f;
	float					m_transmission_switch_volume = 1.f;
	bool					b_transmission_switch_drive = false;

	float					m_limiter_volume = 0.f;
	float					m_transmission_switch_time = 0.f;
	float					m_transmission_switch_sound_time = 0.f;
	bool					m_transmission_sound_played = true;
	enum : u8
	{
		SoundEventGas = 1 << 0,
		SoundEventNitroStart = 1 << 1,
		SoundEventNitroStop = 1 << 2,
		SoundEventBrakeRelease = 1 << 3,
		SoundEventSuspension = 1 << 4,
	};
	u8						m_pending_sound_events = 0;
	void					PlaySoundEvent(u8 Events);
	void					RunSoundEvents(u8 Events);
	// Time of the last gear-shift click. The next click is not started until transmission_switch_delay has passed since this one.
	float					m_transmission_sound_last_time = -1000.f;
	float					m_sound_state_after_switch = 0.f;
	u32						m_engine_valve = 0;
	bool					m_engine_valve_switch = true;
	float					m_turbo_scale = 0.f;
	float					m_turbo_volume_scale = 1.f;
	float					m_turbo_scale_min = 0.2f;
	float					m_turbo_scale_max = 1.f;
	float					m_turbo_scale_speed = 1.5f;
	float					m_blower_scale_min = 0.3f;
	float					m_blower_volume_min = 0.3f;
	float					m_blower_rpm_scale = 0.9f; 
	float					m_blower_rpm_current = 0.f;
	float					m_blower_inertia = 0.1f;
	float					m_blower_sound_forward = 0.5f;
	float					m_engine_idle_volume = 0.8f;
	float					m_sound_state_change_up = 3.f;
	float					m_sound_state_change_down = 2.5f;
	float					m_sound_idle_change_up = 25.f;
	float					m_sound_idle_change_down = 0.6f;
	float					m_sound_state_switch_factor = 3.f;
	float					m_sound_effect = 0.f;
	u32						m_sound_switch_effect_type = 0;
	float					m_sound_switch_effect_power = 1.f;
	float					m_sound_switch_effect_speed = 1.f;
	float					m_sound_switch_effect_duration = 20.f;
	float					m_engine_idle_volume_scale = 1.f;
	float					m_engine_rpm_scale = 0.f;
	float					m_idle_state_scale = 0.f;
	float					m_idle_state_scale_last = 0.f;
	float					m_decel_sound_boost = 1.f;
	float					m_heavy_sound_boost = 1.f;
	float					m_engine_state_scale = 0.f;
	float					m_engine_state_scale_last = 0.f;
	float					m_engine_state_scale_min = 0.8f;
	float					m_engine_sound_scale = 1.0f;
	float					m_engine_sound_scale_absolute = 1.0f;
	float					m_engine_sound_scale_max = 1.5f;
	float					m_engine_sound_scale_min = 0.5f;
	float					m_engine_sound_scale_factor = 1.0f;
	float					m_engine_volume_scale = 1.0f;
	float					m_engine_decel_volume_scale = 0.f;
	bool					m_sound = false;
	float					m_engine_drive = 0.f;
	float					m_engine_drive_time = 0.f;
	float					m_engine_idle_time = 0.f;
	float					m_engine_heavy = 0.f;
	float					m_engine_heavy_constant = 0.2f;
	float					m_engine_heavy_rpm = 0.2f;
	float					m_engine_heavy_switch = 0.f;
	float					m_valve_volume_scale = 0.f;
	float					m_valve_switch_volume = 0.8f;
	float					m_valve_time = 0.f;
	float					m_gas_volume_scale = 0.f;
	float					RainFrictionLossScale = 1.f;
	float					m_friction_spin_factor = 1.f;
	float					m_friction2_spin_factor = 1.f;
	float					m_friction_slip_factor = 1.f;
	float					m_friction2_slip_factor = 1.f;
	float Friction2LockFactor = 1.f;
	float					m_friction_slip_speed = 0.005f;
	float					m_friction2_steering_wheels = 1.f;
	float					m_friction2_nonsteering_wheels = 1.f;
	float					m_friction2_brp_boost = 1.f;
	bool					b_drift_boost = false;
	float					m_drift_start_boost = 0.f;
	float					m_drift_boost_time = 0.25f;
	float					m_steer_spin_boost = 0.f;
	float					m_steer_speed_boost = 0.f;
	// km/h: above the threshold uses steer_speed_boost, at or below uses steer_spin_boost.
	float					m_steer_speed_boost_threshold = 10.f;
	float					m_brake_boost = 0.f;
	float					m_switch_shake_boost = 0.f;
	float					m_engine_shake_boost = 0.f;
	bool					m_shake_stage = false;
	bool					m_nitro = false;
	float					m_nitro_power_factor = 2.f;
	float					m_nitro_particle_scale = 1.f;
	bool					b_nitro_particles_enabled = false;
	bool					m_nitro_engage = false;
	float					m_nitro_engage_time = 0.f;
	float					m_nitro_fuel_factor = 2.f;
	float					m_nitro_friction_factor = 1.f;
	float					m_nitro_wheelie_boost = 0.f;
	float					m_wheelie_boost = 0.f;
	float					m_nitro_wheelie_friction_brp_factor = 1.f;
	float					m_nitro_switch_boost = 0.7f;
	float					m_whine_sound_scale = 0.f;
	float					m_whine_volume_scale = 0.f;
	float					m_whine_speed = 50.f;
	float					m_whine_reverse_speed = 50.f;
	float					m_whine_exterior_volume = 0.9f;
	float					m_whine_volume_decrease = 0.75f;
	bool					m_pop = false;
	float					m_pop_time = 0.f;
	float					m_pop_probability = 0.5f;
	bool					m_pop_single = false;
	bool					m_pop_played = false;
	float					m_steer_start_time = 0.f;
	bool					m_break_abs = false;
	float					m_break_abs_power = 1.f;
	bool					m_break_abs_individual = true;
	float					m_break_abs_threshold = 0.85f;
	bool					b_burnout = false;
	bool					m_steer_invert = false;
	bool					m_steer_nonlinear = true;
	float					m_steer_threshold = 0.0002f;
	float					m_last_velocity = 0.f;
	float					LastForwardVelocity = 0.f;
	float					m_last_avelocity = 0.f;
	float					m_acceleration = 0.f;
	float					ForwardAcceleration = 0.f;
	float					ForwardDecelerationHold = 0.f;
	float					m_camera_acceleration = 1.f;
	float					m_diff_lock_power = 0.f;
	float					m_diff_lock_power_min = 0.01f;
	float					m_diff_lock_speed = 10.f;
	float					m_diff_lock_overpower = 0.f;
	float					m_downforce = 0.f;
	float					m_current_downforce = 0.f;

	bool					m_torch_usage = false;

	float					m_max_rpm;
	float					m_min_rpm;
	float					m_power_rpm;//max power
	float					m_torque_rpm;//max torque
	float					m_sound_rpm = 0.0f;
	bool					mb_traction = false;
	xr_vector<Fmatrix>		bones_bind_forms;
	Fvector					bind_center;

	float					m_steering_speed;
	float TrackTurnFactor = 0.f;
	float TrackTurnSpeedDelta = 0.f; // m/s
	bool TrackTurnAssist = false;
	float TrackTurnEfficiency = 0.65f;
	float TrackTurnResponse = 4.f;
	float TrackTurnTorqueFactor = 1.f;
	float TrackGauge = 0.f;
	float TrackTargetYaw = 0.f;
	float TrackAssistTorque = 0.f;
	float TrackSteering = 0.f;
	float TrackPivotSpeed = 0.f;
	float TrackPivotInput = 0.f;
	float TrackOuterSpeed = 0.f;
	bool TrackDrive = false;
	bool TracksSynchronized = false;
	float TrackSpeeds[2] = {};
	float					m_ref_radius;
	size_t					m_current_transmission_num;
	///////////////////////////////////////////////////
	CCarLights				m_lights;
	CCarLights				m_stoplights;
	CCarLights				m_indoorlights;
	CCarLights				m_reverselights;
	CCarLights				m_enginelights;
	enum class NeedleLight : u8
	{
		Unbound,
		Day,
		Lit
	};
	// Render consumes the last published state; querying car lights requires idle physics.
	std::atomic<NeedleLight> DashboardNeedleState = NeedleLight::Unbound;
	bool VisualLightsReady = false;
	void BindDashboardNeedleShader();
	void PublishDashboardNeedleLight();
	void SyncDashboardNeedleLight(const CCarLights& Group);
	////////////////////////////////////////////////////
	/////////////////////////////////////////////////
	void				InitParabola();
	float	_stdcall	Parabola(float rpm);
	void				 LimitWheels						()	;
	// True when at least one wheel is fully broken (punctured). Steering
	// yaw assists are disabled in that state.
	bool				 HasBrokenWheel						() const;
	void				 Drive								()	;
	void				 Starter							()	;
	void				 StartEngine						()	;
	void ApplySavedRuntimeState();
	void				 RestoreEngineAndLights				(bool EngineOn, bool LightsOn);
	void				 SyncServerRuntimeState				();
	float				 EngineStartSuccessChance			() const;
	bool				 IsEngineStartupProtected			() const;
	void				 Stall								()	;
	void				 Clutch								()	;
	void				 Unclutch							()	;
	void				 SwitchEngine						()	;
	void				 SwitchEngineDoors					()  ;
	void				 ToggleLights						()	;
	void				 NeutralDrive						()	;
	void				 UpdatePower						()	;
	void UpdateStarterWatchdog();
	void UpdateEngineSoundState();
// 	void				 ReleasePedals						()	;
	void				 ResetKeys							()	;
	XPROPERTY(LuaCallable)
	void				 ShowTrunk							()	;
	////////////////////////////////////////////////////////////////////////////
	float				RefWheelMaxSpeed					()	;
	float				RefWheelMaxSpeedByLastGear			()	;
	float				EngineCurTorque						()	;
	float				EngineBrakeTorque					()	;
	float				RefWheelCurTorque					()	;
	float	 			EnginePower							()	;
	float	 			EngineDriveSpeed					()	;
	float	 			DriveWheelsMeanAngleRate			()	;
IC	float	 			EngineRpmFromWheels					(){return DriveWheelsMeanAngleRate()*m_current_gear_ratio;}
	/////////////////////////////////////////////////////////////////////////	
	void				SteerRight							();
	void				SteerLeft							();
	void				SteerIdle							();
	IC bool				IsTransmissionSwitching				() const
	{
		return m_transmission_stage == ETransmissionStage::SwitchUp || m_transmission_stage == ETransmissionStage::SwitchDown;
	}
	void				Transmission						(size_t num, ETransmissionStage SwitchRequest = ETransmissionStage::Drive);
// 	void				CircleSwitchTransmission			();
	void				TransmissionUp						();
	void				TransmissionDown					();
IC	size_t				CurrentTransmission					(){return m_current_transmission_num;}
	void SetSteeringInput(bool LeftPressed, bool RightPressed);
	const char* SteerStateName() const;
	void				PressForward						();
	void				PressBack							();
	void				PressBreaks							();

	void				ReleaseForward						();
	void				ReleaseBack							();
	void				ReleaseBreaks						();
	void				Revert								();
	bool				ScriptUseTrunk						(u16 bone_id);
	float				EffectiveGravity					();
	float				AntiGravityAccel					();
	float				GravityFactorImpulse				();
	void StartBreaking									();
	void ResetBreakingTimer								();
	void StopBreaking									();
	bool HasBrakingWheels								() const;
	void UpdateLightsState();
	void TurnOffAllLights();
	void StopTireSounds();
	Fbox GetActiveElementBounds(const Fmatrix& ToLocal);
	Fvector ActivateShapeIgnoringSelf(const Fmatrix& Form, Fvector Size, Fvector Center);
	void RefreshStopLights								();
	void UpdateBackForward								();
	void Burnout										();
	void HandBreak										();
	void ReleaseHandBreak								();
	void DriveForward									();
	void DriveBack										();
	void LoadBoneMap									();
	void LoadTireEffects									();
	bool AreWheelsSpinningForSplash							();
	void UpdateWheelWaterSplash							(SWheel& Wheel, CPhysicsElement* Element, const Fvector& Center,
		float WaterY, u16 WaterMaterialIdx, float Immersion, float Speed, IKinematics* Kinematics);
	ETireSurface GetTireSurface							(u16 m1_id, u16 m2_id);
	IWallMarkArray* GetTireWallmarks						(ETireSurface Surface);
	const char* GetTireParticle							(ETireSurface Surface);
	ref_sound* GetTireSound								(ETireSurface Surface);
	ref_sound* GetTireSkidSound							(ETireSurface Surface);
	void CreateSkeleton									(CSE_Abstract	*po);//creates m_pPhysicsShell
	CInifile* Definitions();
	void Init											();

	void PlayExhausts									();
	void StopExhausts									();
	void PlayExhaustsNitro								();
	void StopExhaustsNitro								();
	void PlayExhaustsPop								();
	bool IsDamagedExhaust								() const;
	u32 ExhaustRefreshFrame = u32(-1);
	bool ExhaustRefreshDamaged = false;
	void UpdateExhausts(bool UpdateTransforms);
	void ClearExhausts									();
	void ApplyParticleParentMotionOverride				(float Value);
	void LoadFuelDefinitions								(const char* section);
	void UpdateFuel										(float time_delta);
	XPROPERTY(LuaCallable, Name = "add_fuel")
	float AddFuel										(float ammount); //ammount - fuel to load, ret - fuel loaded
	XPROPERTY(LuaCallable)
	void Refuel											();
	XPROPERTY(LuaCallable)
	float GetFuel										() { return m_fuel;  }
	XPROPERTY(LuaCallable)
	void CarExplode										();
	////////////////////////////////////////////		////////

	void					OnCameraChange				(int type);





	bool					HUDview						( ) { return IsFocused(); }

	static void	__stdcall		cb_Steer				(CBoneInstance* B);
	static void	__stdcall		cb_Steer_factor			(CBoneInstance* B);
	static void __stdcall		cb_Suspension			(CBoneInstance* B);

	class Suspension_struct
	{
	public:
		Suspension_struct(CCar* car = NULL, u16 first_wheel_ = BI_NONE, u16 second_wheel_ = BI_NONE, float suspension_offset_ = 0.f, bool steer_ = true, bool move_ = true, float steer_factor_ = 1.f)
		{
			pcar = car;
			first_wheel = first_wheel_;
			second_wheel = second_wheel_;
			suspension_offset = suspension_offset_;
			steer = steer_;
			move = move_;
			steer_factor = steer_factor_;
		}
		CCar* pcar;
		u16 first_wheel;
		u16 second_wheel;
		float suspension_offset;
		bool steer;
		bool move;
		float steer_factor;
		CarSteeringHistory SteeringHistory;
		float VisualSteerAngle = 0.f;
	};

	CCarDashboard Dashboard;
	CCarUI3D UI3D;
	SCarTelemetry LastTelemetry;
	xr_vector<xr_unique_ptr<Suspension_struct>> m_suspension_params;
	xr_vector<u16> m_suspension_bones;
	struct VisualWheelPair
	{
		u16 First;
		u16 Second;
		float TiltFactor;
	};
	xr_vector<VisualWheelPair> TiltedWheelPairs;
	struct VisualWheelCamber
	{
		u16 Bone;
		float NeutralY;
		float StaticAngle;
		float Gain;
		float Limit;
	};
	xr_vector<VisualWheelCamber> CamberedWheels;
	void BindWheelCamber(IKinematics& K, CInifile& Ini);
	static void ApplyVisualWheelTilt(IKinematics* K);

	struct SVisualTrack
	{
		struct Roller
		{
			SWheel* Wheel;
			Fvector LocalCenter;
			Fvector Center;
			float Radius;
		};
		struct Link
		{
			u16 Bone;
			Fmatrix BindRotation;
			Fmatrix Pose;
		};

		IKinematics* Model = nullptr;
		u16 Root = BI_NONE;
		u16 Drive = BI_NONE;
		float Pitch = 0.f;
		float Lateral = 0.f;
		float Offset = 0.f;
		double Travel = 0.;
		float ToothRadius = 0.f;
		float BoneAngle = 0.f;
		float WrapStart = 0.f;
		float WrapEnd = 0.f;
		float WrapDistance = 0.f;
		float FreeLength = 0.f;
		float DriveSide = 1.f;
		size_t DriveIndex = 0;
		double BonesPerTurn = 0.;
		double PreviousTurns = 0.;
		Fvector BindI;
		Fvector BindJ;
		xr_vector<Roller> Rollers;
		xr_vector<Link> Links;

		// Reuse the contour and pin buffers across skeleton evaluations.
		xr_vector<Fvector> Samples;
		xr_vector<Fvector> Hull;
		xr_vector<Fvector> Path;
		xr_vector<float> Distances;
		xr_vector<Fvector> Pins;
		xr_vector<Fvector> NextPins;
		xr_vector<float> Freedom;
		void Update();
		void RebuildPath();
		void FindDriveWrap();
		void PlaceLinks();
		static void _BCL UpdateRoot(CBoneInstance* Bone);
		static void _BCL UpdateLink(CBoneInstance* Bone);
	};
	xr_vector<xr_unique_ptr<SVisualTrack>> VisualTracks;
	void BindTracks(IKinematics& Model, CInifile& Ini);
	void UnbindTracks(IKinematics* Model);

	struct STrackSpin
	{
		CPhysicsElement* Element;
		u32 Side;
		float Radius;
		float Rate;
		float Inertia;
		Fvector Axis;
		Fvector Response;
		Fvector Angular;
	};
	xr_vector<STrackSpin> TrackSpins;
	void InitTrackDrive();
	void AssistTrackTurn(CPhysicsElement& Chassis, Fvector& Angular, float Brake, float Step);
	bool SynchronizeTracks(float Step);
	static bool SolveTrackDrive(xr_vector<STrackSpin>& Spins, const Fmatrix& InverseInertia, Fvector& Reaction, float (&Speeds)[2], float Input, float Factor = 1.f, float Delta = 0.f, float SteeringScale = 1.f);
#ifdef IXRAY_UNIT_TEST
	friend bool ValidateTrackDriveForTest();
#endif

	virtual	void			Hit							(SHit* pHDS);
	virtual void			Die							(CObject* who);
			bool WheelHit								(float P,s16 element,ALife::EHitType hit_type);
			bool DoorHit								(float P,s16 element,ALife::EHitType hit_type);
public:
#if defined(IXRAY_UNIT_TEST)
	u32 EnableTireTest();
	void ReadTireTestStats(IKinematics::TireTestStats& Stats) const;
	bool HasBrakingWheelsForTest() const { return HasBrakingWheels(); }
	u32 BrakingWheelCountForTest() const { return u32(m_breaking_wheels.size()); }
	u32 ExitInputForTest() const
	{
		return (fwp ? 1u : 0u) | (bkp ? 2u : 0u) | (b_breaks ? 4u : 0u) | (brp ? 8u : 0u) | (fwpbkp ? 16u : 0u) | (m_current_seat == DriverSeat ? 32u : 0u);
	}
#endif
	void					ApplyDriverModelVisibility	(bool FirstPerson, bool FreshPose = false);
	void					RestoreDriverOnExit			();
	void					UpdateDriverBoneHidePositions	();
	bool					IsLocalDriver				(CActor* Driver) const;
	bool					FirstPersonLegsActive		(bool FirstPerson) const;
	bool					FirstPersonLegsActive		() const;
	// Emitter positions used by the car sound and particle subsystems, in world
	// space. The level inspector draws them as a read-only overlay.
	struct SEmitterPoint
	{
		Fvector Position{};
		shared_str Label;
		bool IsParticle = false;
	};
	void					CollectEmitterPoints			(xr_vector<SEmitterPoint>& Out);
	// Footprint the grass trample presses: a box oriented by the horizontal car
	// forward. Shared by the grass pass and the level inspector.
	struct SGrassTrampleBox
	{
		// Where the box comes from: the ground contacts collected this frame, the
		// wheel bones of a car whose physics shell is off, or its body bounds.
		enum class ESource : u8
		{
			Contacts,
			Wheels,
			Visual,
		};

		Fvector Center{};
		Fvector Forward{0.f, 0.f, 1.f};
		float HalfWidth = 0.f;
		float HalfLength = 0.f;
		// 0..1: how much the grass is pressed right away, from the car speed.
		float Press = 0.f;
		ESource Source = ESource::Contacts;
	};
	// Fills the footprint the trample would press right now. ShouldCommit reports
	// whether StampGrassTrample() must remember this attempt even without a box,
	// which is how the body-bounds fallback throttles itself. A car that has not
	// moved keeps its last contact footprint when the wheels lose contact, so
	// stopping the engine or resting the body does not change the pressed shape.
	bool					BuildGrassTrampleBox		(SGrassTrampleBox& Box, bool& ShouldCommit);
	// The grass pass stores the footprint it built here; the level inspector
	// reads this copy instead of rebuilding the wheel contacts in its own pass.
	// A footprint older than MaxAgeMs is not reported, so a car outside the
	// trample radius does not keep a stale box on screen.
	bool					GetGrassTrampleBox			(SGrassTrampleBox& Box, u32 MaxAgeMs) const;
	SGrassTrampleBox		LastGrassTrampleBox			= {};
	u32						LastGrassTrampleBoxTime		= 0;
	bool					LastGrassTrampleBoxValid	= false;
	void					StampGrassTrample			();
	void					HitFrom						(CObject* who, float value, float impulse, const Fvector& dir, ALife::EHitType hit_type);
	void					HitFromCreature				(CObject* who, float value, float impulse, const Fvector& dir, ALife::EHitType hit_type);
	void					ApplyPush					(const Fvector& dir, float speed, const Fvector& world_point);
	SRagdollImpact CaptureRagdollImpact() const override;
	void					ApplyGigantKick				(const Fvector& dir);
	void					PushByActor					(const Fvector& dir, const Fvector& world_point);
	bool					CollisionHitStartsCooldown	(u16 bone_id, float power) override;
	float					GetRamCorpseSpeedFactor		() const { return m_ram_corpse_speed_factor; }
	float					GetMincerPullSpeedLimit		() const { return MincerPullSpeedLimit; }
	virtual float			GetRamCrashSpeedMinLower		() const override { return m_ram_crash_speed_min_lower; }
	virtual float			GetRamCrashSpeedMinOverride	() const override { return m_ram_crash_speed_min_override; }
	virtual float			GetRamCrashSpeedMaxLower		() const override { return m_ram_crash_speed_max_lower; }
	virtual float			GetRamCrashSpeedMaxOverride	() const override { return m_ram_crash_speed_max_override; }
	virtual bool			CanPoltergeistLift		() const override { return m_poltergeist_can_lift; }
	void					ConsoleRepair				()				{ SetfHealth(GetMaxHealth()); RepairDamageItems(); }
	void					ConsoleRefuel				()				{ Refuel(); }
	float					GetRepairAmount			() const		{ return RepairAmount; }
	float GetBatteryCharge();
	bool SetBatteryCharge(float Value) { return Battery.SetCharge(Value); }
	bool CanReplaceBattery(const char* Section) const;
	const shared_str&		GetRepairItem			() const		{ return RepairItem; }
	const shared_str&		GetRefuelItem			() const		{ return RefuelItem; }
	float					GetRefuelAmount			() const		{ return RefuelAmount; }
	bool					HasDamagedParts			();
	bool					RepairFromItem				();
	float					GetFuelAmount			() const		{ return m_fuel; }
	float					AddFuelAmount			(float amount)	{ return AddFuel(amount); }
	u16						GetWaterMaterialIdx		() const		{ return m_water_material_idx; }
	float					GetWaterY				() const		{ return m_water_y; }
	// Keep allowWeapon() true: the actor torch/night vision and HUD effects
	// depend on it. Inventory actions get their own, narrower gate.
	virtual bool			allowWeapon					() const		{return true;};
	virtual bool			allowsInventoryActions		() const override { return PersonalWeaponAllowed(); }
	bool					PersonalWeaponAllowed		() const;
	bool					PersonalWeaponActive		() const;
	bool DriverControlsRestricted() const;
	bool DriverActionBlocked(int Action) const;
	void UpdateDriverControlRestrictions();
	bool					AllowsPersonalWeaponAim		() const { return PersonalWeaponAim; }
	bool					UsesBulletMesh() const { return BulletVisualCollision; }
	bool DamageBulletGlass(u32 Pane, float Power);
	static ref_sound* PickGlassBreakSound();
	bool PlayGlassBreakParticles(u32 Pane);
	bool					IgnoresPersonalWeaponCarCollision() const { return PersonalWeaponIgnoreCarCollision; }
	bool					PersonalWeaponPoseWanted	() const;
	bool HasSurgeProtection() const { return SurgeProtection; }
	bool					HasPersonalWeaponHud		() const;
	bool					AnyTurretActive				() const;
	// Wire value of the active turret: 0 for none, index + 1 otherwise.
	u8						ActiveTurretWire			() const;
	// Apply a turret index received from the owner. Only remote cars are
	// changed; the occupying client keeps its local selection.
	void					ApplyRemoteTurret			(u8 WireTurret);
	u16						AllowedWeaponSlots			() const;
	u16						WeaponBlockMask				() const { return u16(INV_STATE_BLOCK_ALL & ~AllowedWeaponSlots()); }
	void					ApplyWeaponPolicy			(bool ForceBlockAll = false);
	void					ReleaseWeaponPolicy			();
	bool					IsPersonalWeaponItem		(CInventoryItem* Item) const;
	// Turn a weapon-slot hotkey into a personal-weapon action. Returns false
	// when the key belongs to the turret selection instead.
	bool					HandlePersonalWeaponHotkey	(int Action);
	bool					SelectPersonalWeaponTurret	();
	u16						DriverGunAnimationType		() const;
	virtual bool			HUDView						() const;
	virtual Fvector			ExitPosition				(){return m_exit_position;}
	virtual Fvector			ExitVelocity				();
	void					GetVelocity					(Fvector& vel)	{m_pPhysicsShell->get_LinearVel(vel);}
	Fvector					GetVelocity					()	{ Fvector vel = { 0.f, 0.f, 0.f }; if (m_pPhysicsShell)m_pPhysicsShell->get_LinearVel(vel); return vel; }
	float					GetVelocityM				()	{ return Fvector(GetVelocity()).magnitude(); }
	Fvector					GetAVelocity				() { Fvector vel = { 0.f, 0.f, 0.f }; if (m_pPhysicsShell)m_pPhysicsShell->get_AngularVel(vel); return vel; }
	float					GetAVelocityM				() { return Fvector(GetAVelocity()).magnitude(); }
	float					GetSpeedKmH					()	{ return GetVelocityM() * 3.6f; }
	bool					IsEngineOn					() const { return b_engine_on; }
	const SCarTelemetry&	GetTelemetry				() const { return LastTelemetry; }
	CCarUI3D&				GetUI3D						() { return UI3D; }
	const CCarUI3D&			GetUI3D						() const { return UI3D; }
	void					cam_Update					(float dt, float fov);
	float					UpdateCameraAimFov(float Delta, float BaseFov);
	void					UpdateFifthCameraPose();
	void					PanFifthCamera(float Horizontal, float Vertical);
	void					ZoomCamera					(int cmd, float step, ECarZoomMode mode);
	void					detach_Actor				();
	void					RecalculateExitPosition		();
	SDoor*					GetFallbackExitDoor			();
	bool					IsSprintHeld				() const;
	bool					attach_Actor				(CGameObject* actor);
	void					TeleportCarAndDriver		(const Fvector& position);
	bool					is_Door						(u16 id,xr_map<u16,SDoor>::iterator& i);
	bool					is_Door						(u16 id);
	bool					DoorOpen					(u16 id);
	bool					DoorClose					(u16 id);
// 	bool					DoorUse						(u16 id);
	bool					DoorSwitch					(u16 id);
	bool					Enter						(const Fvector& pos,const Fvector& dir,const Fvector& foot_pos);
	bool					Exit						(const Fvector& pos,const Fvector& dir);
	SDoor*					FindExitDoor				(const Fvector& pos,const Fvector& dir);
	bool					IsHeadLightsAvailable		(){return m_lights.IsAvailable();};
	SDoor*					Get_Door					(u16 id, bool all = false);
	u16						GetDoorBone					(u16 id);
	bool					IsDoorInSight				(const Fvector& look_pos, const Fvector& look_dir);
	// What the actor can do with the aimed door. None means that the aim is not
	// on a door actionable from the current side. Read-only, unlike
	// GetNearestDoor(), which triggers the trunk or a recursive door chain.
	enum class EDoorAction : u8
	{
		None,
		Open,
		Close,
		Enter,
	};
	EDoorAction				GetInsideDoorAction		(const Fvector& look_pos, const Fvector& look_dir);
	// Read-only check for the in-cabin exit hint: true when Use() would leave
	// the car through Exit() from the first-person seat. Neither
	// GetNearestDoor() nor Exit() may be called here because they mutate state.
	bool					CanExitFromInside			(const Fvector& look_pos, const Fvector& look_dir);
	// Outside path: returns true when the aim is on a normal door, and sets
	// action to what Use() would do with it (None when nothing happens now).
	// A rigid door without a physics joint returns Enter instead of Open.
	bool					GetOutsideDoorAction	(const Fvector& look_pos, const Fvector& look_dir, EDoorAction& action);
// 	bool					All_Doors_closed			();
	bool CanOperateDoor(const SDoor& Door, bool Inside) const;
	SDoor*					GetNearestDoor				(Fvector look_pos, Fvector look_dir, bool special = false);
	// The door the actor is entering through: the aimed door when it accepts
	// entry, otherwise the enterable door whose closed collision centre is
	// nearest to the actor point. Returns nullptr when no door accepts entry.
	SDoor*					GetEnterDoor				(const Fvector& pos, const Fvector& dir, const Fvector& foot_pos, SDoor* Preferred);
	u16						GetNearestBone				(Fvector look_pos, Fvector look_dir, float &range, bool trunk_test = false);
	Fvector					GetNearestPoint				(const Fvector& Point) const;
	Fvector					GetBindCenter				(){return bind_center;}

	bool					b_start_open_recursive = false;
	bool					b_start_close_recursive = false;
	bool					b_all_recurs_opened = false;
	bool					AreRecursiveDoorsOpened		() const;
	bool					AreRecursiveDoorsClosed		() const;
	void					UpdateRecursiveDoors		();
	bool					HasFirstCam() const { return active_camera != nullptr && active_camera->tag == EctFirstCam; }
	bool					IsCabinView() const;
	bool					HasPassengerSeats() const { return !m_passenger_seats.empty(); }
	bool					IsDriverSeat() const { return m_current_seat == DriverSeat; }
	const Fmatrix&			CurrentSeatTransform() const;
	Fvector					CurrentFirstPersonCameraPosition() const;
	s16						SelectEntrySeat(const Fvector& enter_pos);
	s16						FindSeatSwitchTarget(const Fvector& look_pos, const Fvector& look_dir);
	bool					SwitchSeat(s16 seat);
	// Place an already attached actor on a validated seat. The network path
	// must not run the local input reset, so it calls this directly instead of
	// SwitchSeat().
	void					ApplySeat(s16 seat);
	// FreeMP: tell the server which seat the local driver uses. Called on a
	// local entry and on a seat switch, never on a received seat, so remote
	// clients do not echo the value back.
	void					NotifyServerSeat();
	// FreeMP: report that the local actor left the car. The wire value 0xFF
	// distinguishes an exit from a real seat, so the server can clear the
	// owner instead of keeping the last occupied seat.
	void					NotifyServerExit();
	// FreeMP: send health, fuel, engine, lights, transmission, seat and the
	// door/wheel state to the server. Throttled in shedule_Update().
	void					ReportServerState();
	// FreeMP server: store the seat reported by the owner client. The wire
	// value is 0 for the driver and 1..N for passenger seats; the server has
	// no passenger bone list and only checks that range. 0xFF clears the
	// ownership. Owner is the server actor entity of the reporting client.
	void					ApplyReportedSeat(u8 wire_seat, ALife::_OBJECT_ID owner);
	// FreeMP server: store the full state reported by the owner client on the
	// server entity so the object broadcast can deliver it to other clients.
	void					ApplyReportedState(ALife::_OBJECT_ID owner, const SCarMpState& state);
	shared_str				SeatSwitchHint() const { return "car_seat_switch"; }
	LPCSTR					DriverCarAnimation() const { return m_driver_car_animation.c_str(); }
	bool					AllowInventoryControl() const { return m_allow_inventory_control; }
	bool					AllowMutantBiteInCar() const { return m_allow_mutant_bite_in_car; }

	bool					Use							(const Fvector& pos,const Fvector& dir,const Fvector& foot_pos);
	void					DoExit						();
// 	void					DoEnter						();
	XPROPERTY(LuaCallable)
	void					OpenTrunkBone				();
	XPROPERTY(LuaCallable)
	void					CloseTrunkBone				();
	XPROPERTY(LuaCallable)
	Fvector					TrunkBoneWorldPos			();
	void					StopEngine					();
	void					KillEngine					();
	void					HitEngine					(CObject *obj, float scale);
	float					HitStallThreshold			() const		{ return m_hit_stall_threshold; }
	float					HitAnomalyScale				() const		{ return m_hit_anomaly_scale; }
	float					TrampolineImpulseFactor		() const		{ return m_trampoline_impulse_factor; }
	float					BurerGraviImpulseFactor		() const		{ return m_burer_gravi_impulse_factor; }
	float					BurerGraviDamageFactor		() const		{ return m_burer_gravi_damage_factor; }
	u16						GetTrunkBone				() const		{return m_bone_trunk;};
	u16						DriverAnimationType 		();
	u16						PassengerAnimationType		() const		{ return m_passenger_anim_type; }
	u16						PassengerAnimationVariant	() const		{ return m_passenger_anim_variant; }
	void					ReportPassengerAnimMissing	(u16 Type, u16 Variant);
	bool					UseOldDriverAnimations		() const		{ return m_driver_anim_old; }
	bool UsesDriverSteeringAnimation() const { return DriverSteeringAnimation; }
	virtual	bool			register_schedule() const { return false; }
	// Core events
	virtual DLL_Pure		*_construct					();
	virtual void			Load						( LPCSTR section );
	void					ParseDefinitions			();
	void					LoadExplosionAndDriverDefinitions	(CInifile* ini, IKinematics* pKinematics);
	void					LoadPassengerDefinitions	(CInifile* ini, IKinematics* pKinematics);
	void					LoadRainCabin				(CInifile* ini, IKinematics* pKinematics);
	void					LoadHandlingAndCameraDefinitions	(CInifile* ini);
	void					LoadEngineDefinitions	(CInifile* ini);
	void					LoadSoundDefinitions	(CInifile* ini);
	void					LoadExhaustDefinitions	(CInifile* ini);
	void					LoadTransmissionDefinitions	(CInifile* ini);
	void					LoadVisualDefinitions	(CInifile* ini);
	void					ReloadUI3D				();
	void OnChangeVisual() override;
	void					LoadSurfaceParams			();
	void					LoadCollisionSounds		();
	void					PlayDynamicCollisionSound	(SGameMtl* CarMaterial, SGameMtl* OtherMaterial, const Fvector& Position, float RelativeSpeed);
	const SSurfaceParams*	FindSurfaceParams			(const SGameMtl* Material) const;
	static void				ApplyBindPositionAdd		(IKinematics* K, const xr_vector<Fmatrix>& BindGlobals, u16 BoneID, const Fvector& Offset);
	static void				ApplyBoneBindOverrides		(IKinematics* K, CInifile* Ini);
	static void				ApplyBindDirectionAdd		(IKinematics* K, u16 BoneID, const Fvector& Angles);
	virtual bool			net_Spawn					( CSE_Abstract* DC ) override;
	virtual void			net_Destroy					();
	virtual void			UpdateCL					( ); 
	// Lights are render state and do not survive the loss of UpdateCL: store
	// the final stop light state before the physics shell puts the car to sleep, and refresh it when the handbrake changes while already asleep.
	virtual void			ObjectProcessingDeactivate	() override;
	virtual	void			UpdateEx					(float fov); //called by owner
			void			UpdateGunnerState			();
			void			ApplyPendingTurret			();
			CCarTurret*		FindActiveGunner			();
			// Active turret that defines a third-person look pivot. Unlike FindActiveGunner() it does not require a gunner model.
			CCarTurret*		FindActiveLookTurret		();
			IC bool			IsGunnerActive				() const { return m_gunner_turret != nullptr; }

	virtual void			shedule_Update				(u32 dt);
	virtual void			renderable_Render			( ); 
	virtual	bool			bfAssignMovement			(CScriptEntityAction *tpEntityAction);
	virtual	bool			bfAssignObject				(CScriptEntityAction *tpEntityAction);

	// Network
	virtual void			net_Export					(NET_Packet& P);				// export to server
	virtual void			net_Import					(NET_Packet& P);				// import from server
	virtual bool			net_Relevant				() override	{ return IsMyCar() || OnServer(); }		// relevant for export to server
	virtual bool			UsedAI_Locations			() override;
	virtual	void			net_Relcase					(CObject* O );
	// Input
	virtual void			OnMouseMove					(int x, int y);
	virtual void			OnMouseWheel				(int direction);
	virtual void			OnKeyboardPress				(int dik);
	virtual void			OnKeyboardRelease			(int dik);
	virtual void			OnKeyboardHold				(int dik);
	void					ReleaseInput				(bool ReleaseHandbrake = true);
	void					SelectTurret				(int Index);
	virtual void			vfProcessInputKey			(int iCommand, bool bPressed);
	virtual void			OnEvent						( NET_Packet& P, u16 type);
	virtual void			OnAfterExplosion			();
	virtual void			OnBeforeExplosion			();
	virtual void			GetRayExplosionSourcePos	(Fvector &pos);
	virtual void			ActivateExplosionBox		(const Fvector &size,Fvector &in_out_pos){};
	virtual void			ResetScriptData				(void *P=0);

	XPROPERTY(LuaCallable, Name = "Action")
	virtual void			Action						(u16 id, u32 flags);
	
	virtual void			SetParam					(int id, Fvector2 val);
	XPROPERTY(LuaCallable, Name = "SetParam")
	virtual void			SetParam					(int id, Fvector val);
			XPROPERTY(LuaCallable, Name = "HasWeapon")
			bool			HasWeapon					();
			bool			HasWeaponActive				();
			float			HasWeaponActiveDisp			();
			CCarTurret		*GetWeaponActive			();
			XPROPERTY(LuaCallable, Name = "CanHit")
			bool			WpnCanHit					();
			XPROPERTY(LuaCallable, Name = "FireDirDiff")
			float			FireDirDiff					();
			XPROPERTY(LuaCallable, Name = "IsObjectVisible")
			bool			isObjectVisible				(CScriptGameObject* O);
			XPROPERTY(LuaCallable)
			Fvector			CurrentVel					();
	XPROPERTY(LuaCallable)
	virtual float			GetfHealth					() const		{return CEntity::GetfHealth();};
	XPROPERTY(LuaCallable)
	virtual float			SetfHealth					(float value);

	// Hits
	virtual void			HitSignal					(float /**HitAmount/**/,	Fvector& /**local_dir/**/, CObject* /**who/**/, s16 /**element/**/)	{};
	virtual void			HitImpulse					(float /**amount/**/,		Fvector& /**vWorldDir/**/, Fvector& /**vLocalDir/**/)			{};
	virtual void			g_fireParams				(const CHudItem* /**pHudItem/**/, Fvector& /**P/**/, Fvector& /**D/**/)											{};
	virtual ALife::_OBJECT_ID				Initiator					();
	// HUD
	virtual void			OnHUDDraw					(CCustomHUD* hud) override;
			void			DBGDraw						()																				;
	
	CCameraBase*			Camera						();
	XPROPERTY(LuaCallable)
	void					SetExplodeTime				(u32 et)	;
	XPROPERTY(LuaCallable)
			u32				ExplodeTime					()			;

	CInventory*				GetInventory				() override { return &inventory(); }
		  void				VisualUpdate				(float fov=90.0f);
		  void				UpdateCarPanel			();
		  void				DrawCarInfo				();
		  bool				HasOpenNormalDoor			() const;
		  void				CloseEnterableDoors			();
		  void				UpdateInteriorSoundFactor	(bool FirstPersonView);
		  void				ResetCabinSound			();
		  void				LoadDriverHands			();
		  void				DestroyDriverHands		();
		  void				UpdateDriverHands		();
		  void				RenderDriverHands		();
		  void				LoadDriverLegs			();
		  void				DestroyDriverLegs		();
		  void				UpdateDriverLegs		();
		  void				RenderDriverLegs		();
		  void				LoadDetectorDefinitions	(CInifile* ini, IKinematics* pKinematics);
		  bool				HasDetectorMount		() const	{ return DetectorBone != BI_NONE; }
		  Fmatrix				CalcDetectorWorld		() const;
		  void				UpdateDetectorTransform	();
		  void				RenderDetector			();
		  void				ToggleDetectorInCar		();
		  void				UnmountDetector			(bool Silent = true);
		  void				ForgetDetectorMount		();
		  void				UpdateDriverFirstPersonEscape();
		  void				UpdatePassengerLook		();
	Fvector					GetAvelAxes					(u16 elem_id);
	Fvector					GetLvelAxes					(u16 elem_id);
	void					SetAvelAxes					(u16 elem_id, Fvector avel);
	void					SetLvelAxes					(u16 elem_id, Fvector lvel);

protected:
	virtual void					SpawnInitPhysics					(CSE_Abstract	*D)																;
	// Pins every closed no_deactivate door that is not latched yet.
	void					LatchClosedDoors				();
	// Releases fixed or pending door latches before the shell is fractured or destroyed.
	void					UnlatchDoorLatches				();
	// Drops every door latch before the shell is destroyed.
	void					ReleaseDoorLatches				();
	// Flushes deferred door physics operations outside the ODE step.
	void					FlushDoorPhysics				();
	virtual void					NotificateDestroy				(CPHDestroyableNotificate* dn) override;
	void					CreateCarTurrets				(CInifile* ini);
	void					ApplyBonePhysicsParams			(IKinematics* K, CInifile* ini);
	void					BindGaugeAndSuspensionCallbacks	(IKinematics* K, CInifile* ini);
	void					UpdateDashboardTelemetry		();
		void BindSuspension(const char* Section, u16 BoneId, IKinematics* K, CInifile* ini);
	virtual void					net_Save							(NET_Packet& P)																	;
	virtual bool					net_SaveRelevant					()																				;
			void					SaveNetState						(NET_Packet& P)																	;
	virtual	void					RestoreNetState						(CSE_PHSkeleton* po)															;
			void					SetDefaultNetState					(CSE_PHSkeleton* po)															;
	virtual void					save								(NET_Packet& output_packet)														;
	virtual void					load								(IReader& input_packet)															;
	virtual void					Serialize							(ISaveObject& Object)															;

	virtual bool					IsHudModeNow						(){return false;};
	
public:
	XPROPERTY(LuaConstructor)
	CCar(void);
	virtual ~CCar(void) override;
	virtual bool					AlwaysTheCrow						() override;
	
private:
	template <class T> IC void fill_wheel_vector(const char* S, xr_vector<T>& type_wheels);
	IC void fill_exhaust_vector(const char* S, xr_vector<SExhaust>& exhausts);
	void fill_doors_map(const char* S, xr_map<u16, SDoor>& doors);
	void LoadDoorDefinitions(CInifile* ini, IKinematics* pKinematics);
	void ClearCarWeapons();

public:
	virtual CEntity*			cast_entity				() override						{return this;}

	virtual	void reinit			() override;
	virtual	void reload			(const char* section) override;
	virtual CGameObject			*cast_game_object			() override	{return this;}
	virtual CExplosive			*cast_explosive				() override	{return this;}
	virtual CPhysicsShellHolder	*cast_physics_shell_holder	() override	{return this;}
	virtual CScriptEntity		*cast_script_entity			() override	{return this;}
	virtual IDamageSource		*cast_IDamageSource			() override	{return this;}
	virtual CHolderCustom		*cast_holder_custom			() override	{return this;}
	virtual CCar*				cast_car					() override	{return this;}
	virtual bool				IsDrivenByActor			() const override {return IsMyCar();}
	virtual CInventoryOwner		*cast_inventory_owner		() override	{return this;}
	virtual bool				is_ai_obstacle				() const override {return true;}

	virtual bool				unlimited_ammo				() override {return false;}
	virtual bool				infinite_fire				() override {return false;}

	// Gamepad and gyroscope input, IXRAY contract
	virtual void				OnGamepadAxisMove			(int id, Fvector2 value) override;
	virtual void				OnGyroscopeMove				(Fvector3 value) override;
	virtual void				OnGamepadKeyPress			(int id) override;
	virtual void				OnGamepadKeyRelease			(int id) override;

	// Trunk and usable bones, IXRAY contract
	bool						TryTrunk					();
	enum class ETrunkAction : u8
	{
		None,
		Open,
		Close,
		Inventory,
	};
	ETrunkAction GetTrunkAction(const Fvector& LookPos, const Fvector& LookDir);
	bool						TryUsableBones				();

	// Multiplayer, IXRAY contract
	bool						IsMyCar						() const;
	virtual void				SyncRead					(NET_Packet& Packet) override;
	virtual void				SyncWrite					(NET_Packet& Packet) override;

private:
	struct SCarNetUpdate
	{
		u32	TimeStamp;
		xr_vector<SPHNetState> StateVec;
	};
	xr_deque<SCarNetUpdate> m_CarNetUpdates;

	void						Interpolate					();
	float						InterpolateStates			(u32 element, SCarNetUpdate const& first, SCarNetUpdate const& last, SPHNetState& current);
	xr_hash_map<u16, shared_str> UsableBones;
	u16							UsableBonesActive = BI_NONE;
	bool						m_roll_lock_second = false;

private:
	car_memory	*m_memory = nullptr;
};

CCar::SDoor* GNearestDoor(CCar* pcar, xr_map<u16, CCar::SDoor>& doors, bool SkipBusyGroups = false);
