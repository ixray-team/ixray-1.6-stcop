#include "StdAfx.h"
#include "pch_script.h"
#include "Actor.h"
#include "Torch.h"
#include "EffectorNightVision.h"
#include "Weapons/Components/ScopeBrightness.h"
#include "ControllerAutoaim.h"
#include "EncyclopediaCatalog.h"
#include "HUDManager.h"
#include "Vehicles/Car/Car.h"
#include "cameralook.h"
#include "CameraFirstEye.h"
#include "EffectorBobbing.h"
#include "ActorEffector.h"
#include "EffectorZoomInertion.h"
#include "ActorCondition.h"
#include "CActorAuraPostEffectsBalancer.h"
#include "UIGameCustom.h"
#include "clsid_game.h"
#include "game_cl_base_weapon_usage_statistic.h"
#include "Grenade.h"
#include "../xrScripts/script_callback_ex.h"
#include "InfoPortion.h"
#include "ui/UIArtefactPanel.h"
#include "../xrEngine/xr_input.h"
#include "ActorAnimation.h"
#include "actor_anim_defs.h"
#include "Weapon.h"
#include "Inventory.h"
#include "InventoryWeaponSlotLayout.h"
#include "GamePersistent.h"
#include "../xrEngine/string_table.h"
#include "alife_registry_wrappers.h"
#include "CharacterPhysicsSupport.h"
#include "material_manager.h"
#include "../xrPhysics/IColisiondamageInfo.h"
#include "ui/UIMainIngameWnd.h"
#include "actor_memory.h"
#include "script_game_object.h"
#include "location_manager.h"
#include "player_hud.h"
#include "ui/UIMotionIcon.h"
#include "ActorHelmet.h"
#include "ActorBackpack.h"
#include "HUDTarget.h"
#include "../../xrUI/UIFontDefines.h"
#include "PickupManager.h"
#include "../xrEngine/Rain.h"
#include "script_hit.h"
#include "ParticlesObject.h"
#include "UIActorMenu.h"
#include "UIPdaWnd.h"
#include "../xrUI/UICursor.h"
#include "../xrEngine/GameFont.h"
#include "HudPdaAnimator.h"
#include "Wound.h"
#include "inventory_space.h"
#include "nvg.h"
#include "ui/UIPdaSpot.h"
#include "../xrEngine/GamepadService.h"
#include "Vehicles/Helicopter/helicopter.h"
#include "ai/stalker/ai_stalker.h"
#include "HudVertexAssignedPatricles.h"
#include "ai/monsters/controller/controller_psy_hit.h"
#include "ui/UIGameTutorial.h"

namespace
{
bool IsMedkitSection(const shared_str& section)
{
	// TODO: Хардкод, не хорошо!
	return section == "medkit"
		|| section == "medkit_army"
		|| section == "medkit_scientic";
}

bool IsActorHelpWoundedMedkitSection(const shared_str& section)
{
	return IsMedkitSection(section);
}

bool StalkerNeedsMedkitHelp(CAI_Stalker& stalker)
{
	return stalker.g_Alive() && (stalker.wounded() || stalker.critically_wounded());
}
} // namespace

u16 old_slot = 0;
bool need_restore_detector = false;

using namespace luabind;

const u32		patch_frames	= 50;
const float		respawn_delay	= 1.f;
const float		respawn_auto	= 7.f;

static float IReceived = 0;
static float ICoincidenced = 0;
extern float cammera_into_collision_shift ;

string32		ACTOR_DEFS::g_quick_use_slots[4]={0, 0, 0, 0};
//skeleton

namespace
{
constexpr float maxActorStatDistanceStepMeters = 100.0f;
}



static Fbox		bbStandBox;
static Fbox		bbCrouchBox;
static Fvector	vFootCenter;
static Fvector	vFootExt;

Flags32			psActorFlags={AF_DISABLE_CONDITION_TEST|AF_AUTO_PICKUP|AF_RUN_BACKWARD|AF_IMPORTANT_SAVE|AF_DISPLAY_VOICE_ICON| AF_HIT_SLOWMO };

ENGINE_API extern float		psHUD_FOV;

void CActor::OnFrame()
{
	if (THudVertexAssignedPatricles* HudVertexAssignedPatricles = GetComponent<THudVertexAssignedPatricles>())
	{
		HudVertexAssignedPatricles->OnFrame();
	}
}

CActor::CActor() : CEntityAlive(),current_ik_cam_shift(0)
{
	// A parallel (viewer) session's actor must not land on the global engine
	// sequence: the primary session's frame would tick it without the
	// sandbox's context. The session ticks its level (and objects) itself.
	if (g_pGameLevel == nullptr || !g_pGameLevel->IsParallel())
		Device.seqFrame.Add(this, REG_PRIORITY_LOW - 5000);

	LoadCallbackGlobals(m_isBeforeHitCallback, m_onBeforeHitCallback, "OnBeforeHit");
	encyclopedia_registry	= new CEncyclopediaRegistryWrapper();
	game_news_registry		= new CGameNewsRegistryWrapper();
	// Cameras
	cameras[eacFirstEye] = new CCameraFirstEye(this, CCameraBase::flKeepPitch);
	cameras[eacFirstEye]->Load("actor_firsteye_cam");

	cameras[eacLookAt] = new CCameraLook2(this);
	cameras[eacLookAt]->Load("actor_look_cam_psp");

	cameras[eacFreeLook]	= new CCameraLook					(this);
	cameras[eacFreeLook]->Load("actor_free_cam");
	cameras[eacFixedLookAt]	= new CCameraFixedLook				(this);
	cameras[eacFixedLookAt]->Load("actor_look_cam");

	m_night_vision = new CNightVisionEffector(this);

	cam_active				= eacFirstEye;
	fPrevCamPos				= 0.0f;
	vPrevCamDir.set			(0.f,0.f,1.f);
	fCurAVelocity			= 0.0f;
	fFPCamYawMagnitude = 0.0f; //--#SM+#--
	fFPCamPitchMagnitude = 0.0f; //--#SM+#--
	// эффекторы
	pCamBobbing				= 0;


	r_torso.yaw				= 0;
	r_torso.pitch			= 0;
	r_torso.roll			= 0;
	r_torso_tgt_roll		= 0;
	r_model_yaw				= 0;
	r_model_yaw_delta		= 0;
	r_model_yaw_dest		= 0;

	b_DropActivated			= 0;
	f_DropPower				= 0.f;

	m_fRunFactor			= 2.f;
	m_fCrouchFactor			= 0.2f;
	m_fClimbFactor			= 1.f;
	m_fCamHeightFactor		= 0.87f;

	m_fFallTime				=	s_fFallTime;
	m_bAnimTorsoPlayed		=	false;

	m_pPhysicsShell			=	nullptr;

	m_fFeelGrenadeRadius	=	10.0f;
	m_fFeelGrenadeTime      =	1.0f;
	
	m_holder				=	nullptr;
	m_holderID				=	ALife::INVALID_OBJECT_ID;


#ifdef DEBUG
	if (g_pGameLevel == nullptr || !g_pGameLevel->IsParallel())
		Device.seqRender.Add(this, REG_PRIORITY_LOW);
#endif

	//разрешить использование пояса в inventory
	inventory().SetBeltUseful(true);

	m_pPersonWeLookingAt	= nullptr;
	m_pVehicleWeLookingAt	= nullptr;
	m_pObjectWeLookingAt	= nullptr;
	pPickup = new CPickUpManager(this);

	pAutoaim = new CAutoAim();

	pStatGraph				= nullptr;

	m_pActorEffector = new CActorCameraManager();

	SetZoomAimingMode		(false);

	m_sDefaultObjAction		= nullptr;

	m_fSprintFactor			= 4.f;

	m_pUsableObject			= nullptr;


	m_anims					= new SActorMotions();
	m_vehicle_anims			= new SActorVehicleAnims();
	m_entity_condition		= nullptr;
	m_iLastHitterID			= ALife::INVALID_OBJECT_ID;
	m_iLastHittingWeaponID	= ALife::INVALID_OBJECT_ID;
	m_statistic_manager		= nullptr;
	//-----------------------------------------------------------------------------------
	m_memory				= new CActorMemory(this);
	m_bOutBorder			= false;
	m_hit_probability		= 1.f;
	//-----------------------------------------------------------------------------------
	m_dwILastUpdateTime		= 0;

	m_location_manager		= new CLocationManager(this);
	m_block_sprint_counter	= 0;

	m_disabled_hitmarks		= false;
	m_inventory_disabled	= false;
	m_pda_disabled			= false;
	m_use_disabled			= false;

	m_hud_animator			= new CHudAnimatorManager(this);

	// Alex ADD: for smooth crouch
	CurrentHeight = -1.f;
	bBlockSprint = false;

	string_path rainOnHelmet = {};
	FS.update_path(rainOnHelmet, _game_sounds_, R"(ambient\rain_on_helmet.ogg)");
	if (FS.exist(rainOnHelmet))
	{
		m_rainOnHelmetSnd.create(R"(ambient\rain_on_helmet)", st_Effect, sg_Undefined);
	}

	const static float fovFactor = EngineExternal().GetSprintFovFactor();
	m_SprintFovFactor = fovFactor;

	string_path	ce_path = {};
	HasIdleCameraAnim = FS.exist(ce_path, "$game_anims$", "camera_effects\\actor_move\\idle.anm");

	CreateComponent<THudVertexAssignedPatricles>();

	ReturnInputAfterController();

	LoadCallbackGlobals(m_bIsControllerSuicideSchemeStart, m_sControllerSuicideSchemeStart, "OnControllerSuicideSchemeStart");
	LoadCallbackGlobals(m_bIsControllerSuicideSelectedByController, m_sControllerSuicideSelectedByController, "OnControllerSuicideSelectedByController");
	LoadCallbackGlobals(m_bIsControllerStopSuicide, m_sControllerStopSuicide, "OnControllerStopSuicide");
	LoadCallbackGlobals(m_bIsControllerSuicideShot, m_sControllerSuicideShot, "OnControllerSuicideShot");
	LoadCallbackGlobals(m_bIsControllerPsiAttackPrepare, m_sControllerPsiAttackPrepare, "OnControllerPsiAttackPrepare");
	LoadCallbackGlobals(m_bIsControllerSuicideAttack, m_sControllerSuicideAttack, "OnControllerSuicideAttack");
	LoadCallbackGlobals(m_bIsControllerStdAttack, m_sControllerStdAttack, "OnControllerStdAttack");
}

CActor::~CActor()
{
	Device.seqFrame.Remove(this);

	xr_delete				(m_location_manager);
	xr_delete				(m_memory);
	xr_delete				(encyclopedia_registry);
	xr_delete				(game_news_registry);
#ifdef DEBUG
	Device.seqRender.Remove(this);
#endif
	//xr_delete(Weapons);
	for (int i=0; i<eacMaxCam; ++i) xr_delete(cameras[i]);

	m_HeavyBreathSnd.destroy();
	m_BloodSnd.destroy		();
	m_DangerSnd.destroy		();

	xr_delete				(m_pActorEffector);

	xr_delete				(m_pPhysics_support);

	xr_delete				(m_anims);
	xr_delete				(pPickup);
	xr_delete				(m_vehicle_anims);
	xr_delete				(m_night_vision);
	xr_delete				(m_hud_animator);
	m_rainOnHelmetSnd.destroy();

	old_slot = NO_ACTIVE_SLOT;
	need_restore_detector = false;

	ActiveControllers.clear();
}

THudVertexAssignedPatricles* CActor::GetHudVertexAssignedPatriclesComponent()
{
	return GetComponent<THudVertexAssignedPatricles>();
}

void CActor::reinit	()
{
	LightPerception.Reset();
	character_physics_support()->movement()->CreateCharacter		();
	character_physics_support()->movement()->SetPhysicsRefObject	(this);
	CEntityAlive::reinit						();
	CInventoryOwner::reinit						();

	character_physics_support()->in_Init		();
	material().reinit							();

	m_pUsableObject								= nullptr;
	if (!g_dedicated_server)
		memory().reinit							();
	
	set_input_external_handler					(0);
	m_time_lock_accel							= 0;
}

void CActor::reload	(const char* section)
{
	CEntityAlive::reload		(section);
	CInventoryOwner::reload		(section);
	material().reload			(section);
	CStepManager::reload		(section);
	if (!g_dedicated_server)
		memory().reload			(section);
	m_location_manager->reload	(section);
}

void set_box(const char* section, CPHMovementControl &mc, u32 box_num )
{
	static bool m_disable_collision_shift = EngineExternal().ShadowOfChernobylMode();
	Fbox	bb;Fvector	vBOX_center,vBOX_size;
	// m_PhysicMovementControl: BOX
	string64 buff, buff1;
	xr_strconcat(buff, "ph_box",_itoa( box_num, buff1, 10 ),"_center" );
	vBOX_center= pSettings->r_fvector3	(section, buff	);
	xr_strconcat(buff, "ph_box",_itoa( box_num, buff1, 10 ),"_size" );
	vBOX_size	= pSettings->r_fvector3	(section, buff);
	if (!m_disable_collision_shift)
	{
		vBOX_size.y += cammera_into_collision_shift / 2.f;
	}
	bb.set	(vBOX_center,vBOX_center); bb.grow(vBOX_size);
	mc.SetBox		(box_num,bb);
}

xr_vector<xr_string> CActor::GetKnownPortions() const
{
	static xr_vector<xr_string> SafeVector;
	SafeVector.clear();

	auto KnownInfos = m_known_info_registry->registry().objects_ptr();

	if (KnownInfos == nullptr) {
		return {};
	}

	for (auto& Info : KnownInfos->Data)
	{
		SafeVector.push_back(Info.info_id.c_str());
	}

	return SafeVector;
}

xr_vector<xr_string> CActor::GetKnownPortionDialogs(shared_str id) const
{
	static xr_vector<xr_string> SafeVector;
	SafeVector.clear();

	CInfoPortion infoPortion;
	infoPortion.Load(id);

	auto& KnownDialogs = infoPortion.DialogNames();

	if (KnownDialogs.empty())
	{
		return {};
	}

	for (auto& Dialog : KnownDialogs)
	{
		SafeVector.push_back(Dialog.c_str());
	}

	return SafeVector;
}

xr_vector<xr_string> CActor::GetKnownPortionDisable(shared_str id) const
{
	static xr_vector<xr_string> SafeVector;
	SafeVector.clear();

	CInfoPortion infoPortion;
	infoPortion.Load(id);

	auto& disableInfos = infoPortion.DisableInfos();

	if (disableInfos.empty())
	{
		return {};
	}

	for (auto& Info : disableInfos)
	{
		SafeVector.push_back(Info.c_str());
	}

	return SafeVector;
}

xr_vector<xr_string> CActor::GetKnownPortionArticles(shared_str id) const
{
	static xr_vector<xr_string> SafeVector;
	SafeVector.clear();

	CInfoPortion infoPortion;
	infoPortion.Load(id);

	auto& KnownArticles = infoPortion.Articles();

	if (KnownArticles.empty())
	{
		return {};
	}

	for (auto& Article : KnownArticles)
	{
		SafeVector.push_back(Article.c_str());
	}

	return SafeVector;
}

xr_vector<xr_string> CActor::GetKnownPortionArticlesDisable(shared_str id) const
{
	static xr_vector<xr_string> SafeVector;
	SafeVector.clear();

	CInfoPortion infoPortion;
	infoPortion.Load(id);

	auto& KnownArticlesDisable = infoPortion.ArticlesDisable();

	if (KnownArticlesDisable.empty())
	{
		return {};
	}

	for (auto& ArticleDisable : KnownArticlesDisable)
	{
		SafeVector.push_back(ArticleDisable.c_str());
	}

	return SafeVector;
}

xr_vector<xr_string> CActor::GetKnownPortionTasks(shared_str id) const
{
	static xr_vector<xr_string> SafeVector;
	SafeVector.clear();

	CInfoPortion infoPortion;
	infoPortion.Load(id);

	auto& KnownTasks = infoPortion.GameTasks();

	if (KnownTasks.empty())
	{
		return {};
	}

	for (auto& Task : KnownTasks)
	{
		SafeVector.push_back(Task.c_str());
	}

	return SafeVector;
}

void CActor::GiveInfoPortion(const char* infoPortion)
{
	this->TransferInfo(infoPortion, true);
}

void CActor::DisableInfoPortion(const char* infoPortion)
{
	this->TransferInfo(infoPortion, false);
}

void CActor::SetActorPosition(Fvector pos)
{
	CHolderCustom* holder = Holder();
	if (CCar* car = holder != nullptr ? holder->cast_car() : nullptr)
	{
		car->DoExit();
	}

	Fmatrix F = XFORM();
	F.c = pos;
	ForceTransform(F);
}

void CActor::SetActorDirection(float dir)
{
	this->cam_Active()->Set(dir, 0.0f, 0.0f);
}

CCar* CActor::GetCar() const
{
	return m_holder != nullptr ? m_holder->cast_car() : nullptr;
}

bool CActor::IsInCar() const
{
	return GetCar() != nullptr;
}

bool CActor::IsCarAimBlocked() const
{
	const CCar* Car = GetCar();
	return Car != nullptr && !Car->AllowsPersonalWeaponAim();
}

bool CActor::IsThirdPersonAimView() const
{
	// Seated in a car the view belongs to the car camera, not to the actor.
	// The passenger seats use the outside cameras, so the weapon keeps the
	// crosshair while zoomed exactly as it does with the look-at camera. The
	// driver is excluded: the full-body steering pose has no aim variant.
	if (const CCar* Car = GetCar())
		return !Car->HUDView() && !Car->IsDriverSeat();

	return active_cam() == eacLookAt;
}

void CActor::UpdateCarActionHint()
{
	m_sDefaultObjAction = nullptr;

	CCar* Car = GetCar();
	if (Car == nullptr || !Car->HasFirstCam())
		return;

	// The seat switch has priority over the door, exactly as in CCar::Use().
	if (Car->FindSeatSwitchTarget(Device.vCameraPosition, Device.vCameraDirection) != CCar::InvalidSeat)
	{
		m_sDefaultObjAction = Car->SeatSwitchHint();
		return;
	}

	// Aiming at an inside-actionable door offers opening or closing it.
	switch (Car->GetInsideDoorAction(Device.vCameraPosition, Device.vCameraDirection))
	{
	case CCar::EDoorAction::Open:
		m_sDefaultObjAction = m_sCarCharacterUseAction;
		break;
	case CCar::EDoorAction::Close:
		m_sDefaultObjAction = m_sCarDoorCloseAction;
		break;
	case CCar::EDoorAction::None:
	default:
		// With no seat switch or door action consuming the use key, Use()
		// leaves through Exit() when a suitable exit exists.
		if (Car->CanExitFromInside(Device.vCameraPosition, Device.vCameraDirection))
			m_sDefaultObjAction = m_sCarExitAction;
		break;
	}
}

CObject* CActor::GetCarObject() const
{
	return GetCar();
}

Fvector CActor::GetCarNearestPoint(const Fvector& Point) const
{
	CCar* Car = GetCar();
	return Car != nullptr ? Car->GetNearestPoint(Point) : Position();
}

void CActor::HitCar(CObject* who, float value, float impulse, const Fvector& dir, ALife::EHitType hit_type) const
{
	CCar* Car = GetCar();
	if (Car != nullptr)
		Car->HitFromCreature(who, value, impulse, dir, hit_type);
}

bool CActor::IsMutantBiteBlocked() const
{
	CCar* car = GetCar();
	return car != nullptr && !car->AllowMutantBiteInCar();
}

void CActor::Load	(const char* section )
{
	// Msg						("Loading actor: %s",section);
	inherited::Load				(section);
	material().Load				(section);
	CInventoryOwner::Load		(section);
	m_location_manager->Load	(section);
	pAutoaim->load				();
	LightPerception.Load();
	FreeLookYaw = pSettings->read_if_exists<Fvector2>("actor_free_look", "lim_yaw", Fvector2().set(-45.0f, 70.0f)).mul(PI / 180.0f);
	FreeLookPitch = pSettings->read_if_exists<Fvector2>("actor_free_look", "lim_pitch", Fvector2().set(-50.0f, 24.0f)).mul(PI / 180.0f);

	if (IsGameTypeSingle())
		OnDifficultyChanged		();
	//////////////////////////////////////////////////////////////////////////
	
	SpatialComponent->type	|=	ESPATIAL_TYPE::VISIBLEFORAI;
	SpatialComponent->type	&= ~ESPATIAL_TYPE::REACTTOSOUND;
	
	//////////////////////////////////////////////////////////////////////////
	// m_PhysicMovementControl: Crash speed and mass
	float	cs_min		= pSettings->r_float	(section,"ph_crash_speed_min"	);
	float	cs_max		= pSettings->r_float	(section,"ph_crash_speed_max"	);
	float	mass		= pSettings->r_float	(section,"ph_mass"				);
	character_physics_support()->movement()->SetCrashSpeeds	(cs_min,cs_max);
	character_physics_support()->movement()->SetMass		(mass);
	if(pSettings->line_exist(section,"stalker_restrictor_radius"))
		character_physics_support()->movement()->SetActorRestrictorRadius(rtStalker,pSettings->r_float(section,"stalker_restrictor_radius"));
	if(pSettings->line_exist(section,"stalker_small_restrictor_radius"))
		character_physics_support()->movement()->SetActorRestrictorRadius(rtStalkerSmall,pSettings->r_float(section,"stalker_small_restrictor_radius"));
	if(pSettings->line_exist(section,"medium_monster_restrictor_radius"))
		character_physics_support()->movement()->SetActorRestrictorRadius(rtMonsterMedium,pSettings->r_float(section,"medium_monster_restrictor_radius"));
	character_physics_support()->movement()->Load(section);

	set_box( section, *character_physics_support()->movement(), 2 );
	set_box( section, *character_physics_support()->movement(), 1 );
	set_box( section, *character_physics_support()->movement(), 0 );

	m_fWalkAccel				= pSettings->r_float(section,"walk_accel");	
	m_fJumpSpeed				= pSettings->r_float(section,"jump_speed");
	m_fRunFactor				= pSettings->r_float(section,"run_coef");
	m_fRunBackFactor			= pSettings->r_float(section,"run_back_coef");
	m_fWalkBackFactor			= pSettings->r_float(section,"walk_back_coef");
	m_fCrouchFactor				= pSettings->r_float(section,"crouch_coef");
	m_fClimbFactor				= pSettings->r_float(section,"climb_coef");
	m_fSprintFactor				= pSettings->r_float(section,"sprint_koef");

	m_fWalk_StrafeFactor		= pSettings->read_if_exists<float>(section, "walk_strafe_coef", 1.0f);
	m_fRun_StrafeFactor			= pSettings->read_if_exists<float>(section, "run_strafe_coef", 1.0f);


	m_fCamHeightFactor			= pSettings->r_float(section,"camera_height_factor");
	character_physics_support()->movement()->SetJumpUpVelocity(m_fJumpSpeed);
	float AirControlParam		= pSettings->r_float(section,"air_control_param"	);
	character_physics_support()->movement()->SetAirControlParam(AirControlParam);

	pPickup->SetPickupRadius(pSettings->r_float(section,"pickup_info_radius"));

	m_fFeelGrenadeRadius		= pSettings->read_if_exists<float>(section, "feel_grenade_radius", 10.0f);
	m_fFeelGrenadeTime			= pSettings->read_if_exists<float>(section, "feel_grenade_time", 1.0f);
	m_fFeelGrenadeTime			*= 1000.0f;
	
	character_physics_support()->in_Load		(section);
	

	if (!g_dedicated_server)
	{
		const char* hit_snd_sect = pSettings->r_string(section, "hit_sounds");
		for (int hit_type = 0; hit_type < (int)ALife::eHitTypeMax; ++hit_type)
		{
			const char* hit_name = ALife::g_cafHitType2String((ALife::EHitType)hit_type);
			const char* hit_snds = pSettings->read_if_exists<str_c>(hit_snd_sect, hit_name, "");
			int cnt = _GetItemCount(hit_snds);
			string128 tmp;
			if (hit_type != (int)ALife::eHitTypeLightBurn && hit_type != (int)ALife::eHitTypePhysicStrike)
			{
				VERIFY(cnt != 0);
			}
			for (int i = 0; i < cnt; ++i)
			{
				sndHit[hit_type].push_back(ref_sound());
				sndHit[hit_type].back().create(_GetItem(hit_snds, i, tmp), st_Effect, sg_SourceType);
			}
			char buf[256];

			::Sound->create(sndDie[0], xr_strconcat(buf, *cName(), "\\die0"), st_Effect, SOUND_TYPE_MONSTER_DYING);
			::Sound->create(sndDie[1], xr_strconcat(buf, *cName(), "\\die1"), st_Effect, SOUND_TYPE_MONSTER_DYING);
			::Sound->create(sndDie[2], xr_strconcat(buf, *cName(), "\\die2"), st_Effect, SOUND_TYPE_MONSTER_DYING);
			::Sound->create(sndDie[3], xr_strconcat(buf, *cName(), "\\die3"), st_Effect, SOUND_TYPE_MONSTER_DYING);

			m_HeavyBreathSnd.create(pSettings->r_string(section, "heavy_breath_snd"), st_Effect, SOUND_TYPE_MONSTER_INJURING);
			m_BloodSnd.create(pSettings->r_string(section, "heavy_blood_snd"), st_Effect, SOUND_TYPE_MONSTER_INJURING);
			m_DangerSnd.create(pSettings->read_if_exists<str_c>(section, "heavy_danger_snd", pSettings->r_string(section, "heavy_blood_snd")), st_Effect, SOUND_TYPE_MONSTER_INJURING);
		}
	}

	cam_Set(eacFirstEye);

	// sheduler
	shedule.t_min				= shedule.t_max = 1;

	// настройки дисперсии стрельбы
	m_fDispBase					= pSettings->r_float		(section,"disp_base"		 );
	m_fDispBase					= deg2rad(m_fDispBase);

	m_fDispAim					= pSettings->r_float		(section,"disp_aim"		 );
	m_fDispAim					= deg2rad(m_fDispAim);

	m_fDispVelFactor			= pSettings->r_float		(section,"disp_vel_factor"	 );
	m_fDispAccelFactor			= pSettings->r_float		(section,"disp_accel_factor" );
	m_fDispCrouchFactor			= pSettings->r_float		(section,"disp_crouch_factor");
	m_fDispCrouchNoAccelFactor	= pSettings->r_float		(section,"disp_crouch_no_acc_factor");

	m_fAgilityVelFactor =  pSettings->read_if_exists<float>(section, "agility_vel_factor", 2.0f);
	m_fAgilityAccelFactor =  pSettings->read_if_exists<float>(section, "agility_accel_factor", 1.05f);
	m_fAgilityCrouchFactor = pSettings->read_if_exists<float>(section, "agility_crouch_factor", 0.98f);
	m_fAgilityCrouchNoAccelFactor = pSettings->read_if_exists<float>(section, "agility_crouch_no_acc_factor", 0.96f);

	const char*							default_outfit = pSettings->read_if_exists<str_c>(section,"default_outfit",0);
	SetDefaultVisualOutfit			(default_outfit);

	invincibility_fire_shield_1st	= pSettings->read_if_exists<str_c>(section,"Invincibility_Shield_1st",0);
	invincibility_fire_shield_3rd	= pSettings->read_if_exists<str_c>(section,"Invincibility_Shield_3rd",0);
//-----------------------------------------
	m_AutoPickUp_AABB				= pSettings->read_if_exists<Fvector3>(section,"AutoPickUp_AABB",Fvector().set(0.02f, 0.02f, 0.02f));
	m_AutoPickUp_AABB_Offset		= pSettings->read_if_exists<Fvector3>(section,"AutoPickUp_AABB_offs",Fvector().set(0, 0, 0));

	m_sCharacterUseAction			= "character_use";
	m_sDeadCharacterUseAction		= "dead_character_use";
	m_sDeadCharacterUseOrDragAction	= "dead_character_use_or_drag";
	m_sDeadCharacterDontUseAction	= "dead_character_dont_use";
	m_sCarTrunk						= "car_trunk_use";
	m_sCarUse						= "car_use";
	m_sCarPush						= "car_push";
	m_sCarCharacterUseAction		= "car_character_use";
	m_sCarDoorCloseAction			= "car_door_close";
	m_sCarEnterAction				= "car_enter";
	m_sCarExitAction				= "car_exit";
	m_sInventoryItemUseAction		= "inventory_item_use";
	m_sInventoryBoxUseAction		= "inventory_box_use";
	//---------------------------------------------------------------------
	m_sHeadShotParticle	= pSettings->read_if_exists<str_c>(section,"HeadShotParticle",0);
	m_fLegs_shift = pSettings->read_if_exists<float>("actor_hud", "legs_shift_delta", -0.55f);

	m_fActorCameraLanding2Time = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_landing2_time", 0.5f);
	m_fActorCameraLandingTime = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_landing_time", 0.5f);
	m_fActorCameraSpeedPow = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_speed_pow", 1.0f);
	m_fDefaultActorCameraSpeed = pSettings->read_if_exists<float>("gunslinger_base", "default_actor_camera_speed", 10.0f);
	m_fActorCameraLandingOffset = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_landing_offset", 0.0f);
	m_fActorCameraLandingSpeedFactor = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_landing_speed_factor", 1.0f);
	m_fActorCameraLandingSpeedPowFactor = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_landing_speed_pow_factor", 1.0f);
	m_fActorCameraLanding2Offset = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_landing2_offset", 0.0f);
	m_fActorCameraLanding2SpeedFactor = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_landing2_speed_factor", 1.0f);
	m_fActorCameraLanding2SpeedPowFactor = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_landing2_speed_pow_factor", 1.0f);
	m_fActorCameraFinishLandingSpeedFactor = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_finish_landing_speed_factor", 1.0f);
	m_fActorCameraFinishLandingSpeedPowFactor = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_finish_landing_speed_pow_factor", 1.0f);
	m_fActorCameraFinishLandingTime = pSettings->read_if_exists<float>("gunslinger_base", "actor_camera_finish_landing_time", 0.5f);

	m_fLookOutSpeed = pSettings->read_if_exists<float>("gunslinger_base", "lookout_speed", 6.0f);
	m_fLookOutAmplK = pSettings->read_if_exists<float>("gunslinger_base", "lookout_ampl_k", 1.0f);
	m_fLookOutSpeedAmplDXPow = pSettings->read_if_exists<float>("gunslinger_base", "lookout_ampl_dx_pow", 1.0f);
	m_burn_restore_material_speed = pSettings->read_if_exists<float>("gunslinger_base", "burn_restore_material_speed", 0.0f);
	m_actor_burn_restore_speed = pSettings->read_if_exists<float>("gunslinger_base", "actor_burn_restore_speed", 0.000001f);

	ActorShockedTime = pSettings->read_if_exists<float>("gunslinger_base", "actor_shock_time", 10.0f) * 1000.0f;
	ControllerPrepareTime = pSettings->read_if_exists<float>("gunslinger_base", "controller_prepare_time", 3.0f) * 1000.0f;
	pSettings->r_float_nullable("gunslinger_base", "controlled_actor_speed_koef", ControlledActorSpeedKoef);

	ControllerMouseControl.MinSenseScale = pSettings->read_if_exists<float>("gunslinger_base", "controller_mouse_sense_min", 0.1f);
	ControllerMouseControl.MaxSenseScale = pSettings->read_if_exists<float>("gunslinger_base", "controller_mouse_sense_max", 0.5f);
	ControllerMouseControl.MinOffset = pSettings->read_if_exists<s32>("gunslinger_base", "controller_mouse_offset_min", -5);
	ControllerMouseControl.MaxOffset = pSettings->read_if_exists<s32>("gunslinger_base", "controller_mouse_offset_max", 5);
	ControllerMouseControl.KeyboardMoveK = pSettings->read_if_exists<float>("gunslinger_base", "controller_mouse_keyboard_move_k", 3.0f);

	if (pSettings->line_exist("gunslinger_base", "burn_restore_materials"))
	{
		xr_string materialList = pSettings->r_string("gunslinger_base", "burn_restore_materials");
		SStringVec materials = materialList.Split(',');
		for (xr_string mtl : materials)
		{
			m_burn_restore_materials.push_back(mtl.c_str());
		}
	}
	if (pGameGlobals->line_exist("night_vision", "night_vision_animator"))
	{
		const char* nvg_animator = pGameGlobals->r_string("night_vision", "night_vision_animator");
		if (pSettings->section_exist(nvg_animator))
		{
			m_sNVGAnimator = nvg_animator;
		}
	}

	if (pGameGlobals->line_exist("headlamp", "headlamp_animator"))
	{
		const char* headlamp_animator = pGameGlobals->r_string("headlamp", "headlamp_animator");
		if (pSettings->section_exist(headlamp_animator))
		{
			m_sHeadlampAnimator = headlamp_animator;
		}
	}

	if (pGameGlobals->line_exist("glass_mask", "clearmask_animator"))
	{
		const char* clearmask_animator = pGameGlobals->r_string("glass_mask", "clearmask_animator");
		if (pSettings->section_exist(clearmask_animator))
		{
			m_sClearMaskAnimator = clearmask_animator;
		}
	}

	if (pGameGlobals->line_exist("quick_kick", "quick_kick_animator"))
	{
		const char* quick_kick_animator = pGameGlobals->r_string("quick_kick", "quick_kick_animator");
		if (pSettings->section_exist(quick_kick_animator))
		{
			m_sQuickKickAnimator = quick_kick_animator;
		}
	}

	if (pGameGlobals->line_exist("quick_throws", "quick_grenade_animator"))
	{
		const char* quick_grenade_animator = pGameGlobals->r_string("quick_throws", "quick_grenade_animator");
		if (pSettings->section_exist(quick_grenade_animator))
		{
			m_sQuickGrenadeAnimator = quick_grenade_animator;
		}
	}

	if (pGameGlobals->line_exist("quick_throws", "quick_bolt_animator"))
	{
		const char* quick_bolt_animator = pGameGlobals->r_string("quick_throws", "quick_bolt_animator");
		if (pSettings->section_exist(quick_bolt_animator))
		{
			m_sQuickBoltAnimator = quick_bolt_animator;
		}
	}

	if (pGameGlobals->line_exist("mutant_kicks", "burer_kick_animator"))
	{
		const char* burer_kick_animator = pGameGlobals->r_string("mutant_kicks", "burer_kick_animator");
		if (pSettings->section_exist(burer_kick_animator))
		{
			m_sBurerKickAnimator = burer_kick_animator;
		}
	}

	if (pGameGlobals->line_exist("mutant_kicks", "front_kick_animator"))
	{
		const char* front_kick_animator = pGameGlobals->r_string("mutant_kicks", "front_kick_animator");
		if (pSettings->section_exist(front_kick_animator))
		{
			m_sFrontKickAnimator = front_kick_animator;
		}
	}

	if (pGameGlobals->line_exist("mutant_kicks", "back_kick_animator"))
	{
		const char* back_kick_animator = pGameGlobals->r_string("mutant_kicks", "back_kick_animator");
		if (pSettings->section_exist(back_kick_animator))
		{
			m_sBackKickAnimator = back_kick_animator;
		}
	}
}

void CActor::PHHit(SHit &H)
{
	m_pPhysics_support->in_Hit( H, false );
}

struct playing_pred
{
	IC	bool	operator()			(ref_sound &s)
	{
		return	(s.is_playing() );
	}
};

void	CActor::Hit(SHit* pHDS)
{
	if (pHDS->hit_type == ALife::EHitType::eHitTypeBurn && HudAnimator() && HudAnimator()->BurnAnimator())
	{
		pHDS->add_wound = true;
	}

	bool b_initiated = pHDS->aim_bullet; // physics strike by poltergeist

	pHDS->aim_bullet = false;

	SHit& HDS	= *pHDS;
	if( HDS.hit_type<ALife::eHitTypeBurn || HDS.hit_type >= ALife::eHitTypeMax )
	{
		string256	err;
		xr_sprintf		(err, "Unknown/unregistered hit type [%d]", HDS.hit_type);
		R_ASSERT2	(0, err );
	
	}
#ifdef DEBUG
	if(ph_dbg_draw_mask.test(phDbgCharacterControl)) {
		DBG_OpenCashedDraw();
		Fvector to;to.add(Position(),Fvector().mul(HDS.dir,HDS.phys_impulse()));
		DBG_DrawLine(Position(), to, color_xrgb(124, 124, 0));
		DBG_ClosedCashedDraw(500);
	}
#endif // DEBUG

	bool bPlaySound = true;
	if (!g_Alive()) bPlaySound = false;

	if (!IsGameTypeSingle() && !g_dedicated_server)
	{
		game_PlayerState* ps = Game().GetPlayerByGameID(ID());
		if (ps && ps->testFlag(GAME_PLAYER_FLAG_INVINCIBLE))
		{
			bPlaySound = false;
			if (Device.dwFrame != last_hit_frame &&
				HDS.bone() != BI_NONE)
			{		
				// вычислить позицию и направленность партикла
				Fmatrix pos; 

				TParticlesPlayer* PPlayer = GetOrCreateComponent<TParticlesPlayer>();
				PPlayer->MakeXFORM(this,HDS.bone(),HDS.dir,HDS.p_in_bone_space,pos);

				// установить particles
				xr_shared_ptr<CParticlesObject> ps_ = nullptr;
#if 0
				if (eacFirstEye == cam_active && this == Level().CurrentEntity())
					ps_ = Particles::Details::Create(invincibility_fire_shield_1st,true);
				else
					ps_ = Particles::Details::Create(invincibility_fire_shield_3rd,true);
#endif 
				if (ps_ != nullptr)
				{
					ps_->UpdateParent(pos, Fvector().set(0.f, 0.f, 0.f));
					GamePersistent().ps_needtoplay.push_back(ps_);
				}
				
			};
		};
		 

		last_hit_frame = Device.dwFrame;
	};

	if(	!g_dedicated_server				&& 
		!sndHit[HDS.hit_type].empty()	&&
		conditions().PlayHitSound(pHDS)	)
	{
		ref_sound& S			= sndHit[HDS.hit_type][Random.randI((u32)sndHit[HDS.hit_type].size())];
		bool b_snd_hit_playing	= sndHit[HDS.hit_type].end() != std::find_if(sndHit[HDS.hit_type].begin(), sndHit[HDS.hit_type].end(), playing_pred());

		if(ALife::eHitTypeExplosion == HDS.hit_type)
		{
			if (this == Level().CurrentControlEntity())
			{
				S.set_volume(10.0f);
				if(!GetComponent<TSndShockEffector>())
				{
					TSndShockEffector& SndShockEffector = CreateComponent<TSndShockEffector>();
					SndShockEffector.m_actor = this;
					SndShockEffector.Start(float(S.get_length_sec()*1000.0f), HDS.damage() );
				}
			}
			else
				bPlaySound = false;
		}
		if (bPlaySound && !b_snd_hit_playing) 
		{
			Fvector point		= Position();
			point.y				+= CameraHeight();
			S.play_at_pos		(this, point);
		}
	}

	if (Level().CurrentControlEntity() == this)
	{
		pInput->feedback(65535 * pHDS->damage(), 65535 * pHDS->damage(), 0.1f);
	}
	
	//slow actor, only when he gets hit
	m_hit_slowmo = conditions().HitSlowmo(pHDS);

#if 0
	if (g_pGamePersistent->GameType() == eGameIDFreeMP)
	{
		IsWaunded = conditions().GetHealth() < 0.5f;

		if (IsWaunded)
		{
			cam_Set(eacFreeLook);

			if (IKinematicsAnimated* K = Visual()->dcast_PKinematicsAnimated())
			{
				K->PlayCycle("waunded_1_idle_0");
			}
		}
	}
#endif

	//---------------------------------------------------------------
	CObject* pLastHittingWeapon = nullptr;

	if(		(Level().CurrentViewEntity()==this) && 
			!g_dedicated_server && 
			(HDS.hit_type == ALife::eHitTypeFireWound) )
	{
		CObject* pLastHitter			= Level().Objects.net_Find(m_iLastHitterID);
		pLastHittingWeapon				= Level().Objects.net_Find(m_iLastHittingWeaponID);
		HitSector						(pLastHitter, pLastHittingWeapon);
	}

	if( (mstate_real&mcSprint) && Level().CurrentControlEntity() == this && conditions().DisableSprint(pHDS) && psActorFlags.test(AF_HIT_SLOWMO))
	{
		bool const is_special_burn_hit_2_self =	((pHDS->hit_type==ALife::eHitTypeBurn)||(pHDS->hit_type==ALife::eHitTypeLightBurn));

		if ( !is_special_burn_hit_2_self )
		{
			mstate_wishful	&=~mcSprint;
		}
	}
	if(!g_dedicated_server && !m_disabled_hitmarks)
	{
		bool b_fireWound = (pHDS->hit_type==ALife::eHitTypeFireWound || pHDS->hit_type==ALife::eHitTypeWound_2);
		b_initiated		 = b_initiated && (pHDS->hit_type==ALife::eHitTypeStrike);
	
		if(b_fireWound || b_initiated)
			HitMark			(HDS.damage(), HDS.dir, HDS.who, HDS.bone(), HDS.p_in_bone_space, HDS.impulse, HDS.hit_type);
	}

	if (IsGameTypeSingle())
	{
		if (GodMode())
		{
			HDS.power = 0.0f;
			inherited::Hit(&HDS);
			return;
		}
		else
		{
			float hit_power = EngineExternal().ShadowOfChernobylMode() ? HitArtefactsOnBeltLegacy(HDS.damage(), HDS.hit_type) : HitArtefactsOnBelt(HDS.damage(), HDS.hit_type);
			HDS.power = hit_power;
			HDS.add_wound = true;

			if (m_isBeforeHitCallback)
			{
				if (g_Alive())
				{

					CScriptHit tLuaHit;

					tLuaHit.m_fPower = HDS.power;
					tLuaHit.m_fImpulse = HDS.impulse;
					tLuaHit.m_tDirection = HDS.direction();
					tLuaHit.m_tHitType = HDS.hit_type;
					tLuaHit.m_tpDraftsman = HDS.who != nullptr ? HDS.who->cast_game_object()->lua_game_object() : nullptr;

					luabind::functor<bool>	funct;
					R_ASSERT2(ai().script_engine().functor(m_onBeforeHitCallback, funct), "failed to get OnBeforeHitCallback functor");
					if (!funct(lua_game_object()->cast_GameObject(), &tLuaHit, HDS.boneID))
						return;
					
					HDS.power = tLuaHit.m_fPower;
					HDS.impulse = tLuaHit.m_fImpulse;
					HDS.dir = tLuaHit.m_tDirection;
					HDS.hit_type = (ALife::EHitType)(tLuaHit.m_tHitType);
				}
			}

			/* AVO: send script callback*/
			callback(GameObject::eHit)(
				lua_game_object(),
				HDS.damage(),
				HDS.direction(),
				HDS.who != nullptr ? HDS.who->cast_game_object()->lua_game_object() : nullptr,
				HDS.boneID,
				HDS.hit_type,
				HDS.impulse,
				pLastHittingWeapon != nullptr ? pLastHittingWeapon->cast_game_object()->lua_game_object() : nullptr,
				CalcHitDamage(&HDS)
			);

			if (EngineExternal()[EEngineExternalGame::ArtefactDegradation])
			{
				HitArtefactsCondition(HDS);
			}

			if (g_Alive() && HDS.whoID == HDS.DestID && ControlledTimeRemains > 0 && (HDS.hit_type == ALife::EHitType::eHitTypeFireWound || HDS.hit_type == ALife::EHitType::eHitTypeExplosion))
			{
				HDS.impulse = 0.0f;
				KillEntity(ID());
			}

			inherited::Hit(&HDS);
		}
	}
	else
	{
		m_bWasBackStabbed			= false;
		if (HDS.hit_type == ALife::eHitTypeWound_2 && Check_for_BackStab_Bone(HDS.bone()))
		{
			// convert impulse into local coordinate system
			Fmatrix					mInvXForm;
			mInvXForm.invert		(XFORM());
			Fvector					vLocalDir;
			mInvXForm.transform_dir	(vLocalDir,HDS.dir);
			vLocalDir.invert		();

			Fvector a				= {0,0,1};
			float res				= a.dotproduct(vLocalDir);
			if (res < -0.707)
			{
				game_PlayerState* ps = Game().GetPlayerByGameID(ID());
				
				if (!ps || !ps->testFlag(GAME_PLAYER_FLAG_INVINCIBLE))						
					m_bWasBackStabbed = true;
			}
		};
		
		float hit_power				= 0.0f;

		if (m_bWasBackStabbed) 
			hit_power				= (HDS.damage() == 0) ? 0 : 100000.0f;
		else 
			hit_power				= EngineExternal().ShadowOfChernobylMode() ? HitArtefactsOnBeltLegacy(HDS.damage(), HDS.hit_type) : HitArtefactsOnBelt(HDS.damage(), HDS.hit_type);

		HDS.power					= hit_power;
		HDS.add_wound				= true;
		inherited::Hit				(&HDS);

		if(OnServer() && !g_Alive() && HDS.hit_type==ALife::eHitTypeExplosion)
		{
			game_PlayerState* ps							= Game().GetPlayerByGameID(ID());
			Game().m_WeaponUsageStatistic->OnExplosionKill	(ps, HDS);
		}
	}
}


float CActor::CalcHitDamage(SHit* pHDS)
{
	CEntityCondition &actorCondition = conditions();
	bool bAddWound = pHDS->add_wound;
	float hit_power_org = pHDS->damage();
	float hit_power = hit_power_org;
	hit_power = actorCondition.HitOutfitEffect(hit_power_org, pHDS->hit_type, pHDS->boneID, pHDS->armor_piercing, pHDS->add_wound);
	float m_fHealthLost = 0.f;

	switch (pHDS->hit_type)
	{
		case ALife::eHitTypeTelepatic:
			hit_power -= actorCondition.m_fBoostTelepaticProtection;
			if (hit_power < 0.f)
			{
				hit_power = 0.f;
			}
			hit_power *= actorCondition.GetHitImmunity(pHDS->hit_type) - actorCondition.m_fBoostTelepaticImmunity;
			m_fHealthLost = hit_power * actorCondition.m_fHealthHitPart;
			break;
		case ALife::eHitTypeLightBurn:
		case ALife::eHitTypeBurn:
			hit_power *= actorCondition.GetHitImmunity(ALife::eHitTypeBurn) - actorCondition.m_fBoostBurnImmunity;
			m_fHealthLost = hit_power * actorCondition.m_fHealthHitPart * actorCondition.m_fHitBoneScale;
			break;
		case ALife::eHitTypeChemicalBurn:
			hit_power -= actorCondition.m_fBoostChemicalBurnProtection;
			if (hit_power < 0.f)
			{
				hit_power = 0.f;
			}
			hit_power *= actorCondition.GetHitImmunity(pHDS->hit_type) - actorCondition.m_fBoostChemicalBurnImmunity;
			m_fHealthLost = hit_power * actorCondition.m_fHealthHitPart;
			break;
		case ALife::eHitTypeShock:
			hit_power *= actorCondition.GetHitImmunity(pHDS->hit_type) - actorCondition.m_fBoostShockImmunity;
			m_fHealthLost = hit_power * actorCondition.m_fHealthHitPart;
			break;
		case ALife::eHitTypeRadiation:
			hit_power -= actorCondition.m_fBoostRadiationProtection;
			if (hit_power < 0.f)
			{
				hit_power = 0.f;
			}
			hit_power *= actorCondition.GetHitImmunity(pHDS->hit_type) - actorCondition.m_fBoostRadiationImmunity;
			m_fHealthLost = hit_power;
			break;
		case ALife::eHitTypeExplosion:
			hit_power *= actorCondition.GetHitImmunity(pHDS->hit_type) - actorCondition.m_fBoostExplImmunity;
			m_fHealthLost = hit_power * actorCondition.m_fHealthHitPart;
			break;
		case ALife::eHitTypeStrike:
		case ALife::eHitTypePhysicStrike:
			hit_power *= actorCondition.GetHitImmunity(pHDS->hit_type) - actorCondition.m_fBoostStrikeImmunity;
			m_fHealthLost = hit_power * actorCondition.m_fHealthHitPart;
			break;
		case ALife::eHitTypeFireWound:
			hit_power *= actorCondition.GetHitImmunity(pHDS->hit_type) - actorCondition.m_fBoostFireWoundImmunity;
			m_fHealthLost = hit_power * actorCondition.m_fHealthHitPart * actorCondition.m_fHitBoneScale;
			break;
		case ALife::eHitTypeWound:
			hit_power *= actorCondition.GetHitImmunity(pHDS->hit_type) - actorCondition.m_fBoostWoundImmunity;
			m_fHealthLost = hit_power * actorCondition.m_fHealthHitPart * actorCondition.m_fHitBoneScale;
			break;
		default:
		{
			break;
		}
	}

	return m_fHealthLost;
}

void CActor::HitMark	(float P, 
						 Fvector dir,			
						 CObject* who_object, 
						 s16 element, 
						 Fvector position_in_bone_space, 
						 float impulse,  
						 ALife::EHitType hit_type_)
{
	// hit marker
	if ( /*(hit_type==ALife::eHitTypeFireWound||hit_type==ALife::eHitTypeWound_2) && */
			g_Alive() && Local() && (Level().CurrentEntity()==this) )	
	{
		HUD().HitMarked				(0, P, dir);
		Cameras().Rig().OnHit	(P);

		CEffectorCam* ce			= Cameras().GetCamEffector((ECamEffectorType)effFireHit);
		if( ce )					return;

		int id						= -1;
		Fvector						cam_pos,cam_dir,cam_norm;
		cam_Active()->Get			(cam_pos,cam_dir,cam_norm);
		cam_dir.normalize_safe		();
		dir.normalize_safe			();

		float ang_diff				= angle_difference	(cam_dir.getH(), dir.getH());
		Fvector						cp;
		cp.crossproduct				(cam_dir,dir);
		bool bUp					=(cp.y>0.0f);

		Fvector cross;
		cross.crossproduct			(cam_dir, dir);
		VERIFY						(ang_diff>=0.0f && ang_diff<=PI);

		float _s1 = PI_DIV_8;
		float _s2 = _s1 + PI_DIV_4;
		float _s3 = _s2 + PI_DIV_4;
		float _s4 = _s3 + PI_DIV_4;

		if ( ang_diff <= _s1 )
		{
			id = 2;
		}
		else if ( ang_diff > _s1 && ang_diff <= _s2 )
		{
			id = (bUp)?5:7;
		}
		else if ( ang_diff > _s2 && ang_diff <= _s3 )
		{
			id = (bUp)?3:1;
		}
		else if ( ang_diff > _s3 && ang_diff <= _s4 )
		{
			id = (bUp)?4:6;
		}
		else if( ang_diff > _s4 )
		{
			id = 0;
		}
		else
		{
			VERIFY(0);
		}

		string64 sect_name;
		xr_sprintf( sect_name, "effector_fire_hit_%d", id );
		AddEffector( this, effFireHit, sect_name, P * 0.001f );

	}
}

void CActor::FootStepCallback(float power, bool b_play, bool b_on_ground, bool b_hud_view)
{
	static bool EnableStepWallmarks = EngineExternal()[EEngineExternalGame::EnableActorStepWallmarks];
	if (EnableStepWallmarks)
	{
		u16 mtl_idx = Actor()->material().last_material_idx();
		if (mtl_idx != GAMEMTL_NONE_IDX)
		{
			static CWalmarkManager m_wallmark_r;
			static CWalmarkManager m_wallmark_l;
			static bool inited = false;
			static bool left_step = false;
			
			static shared_str RightSect = EngineExternal().WallmarkRight().c_str();
			static shared_str LeftSect = EngineExternal().WallmarkLeft().c_str();
			if (!inited)
			{
				m_wallmark_r.m_owner = this;
				m_wallmark_l.m_owner = this;
				m_wallmark_r.Load(RightSect.c_str());
				m_wallmark_l.Load(LeftSect.c_str());
				inited = true;
			}

			auto GetBonePos = [this](shared_str bone_name)
			{
				u16 bone_id = PKinematics(Visual())->LL_BoneID(bone_name);

				Fmatrix matrix;
				matrix.mul_43(XFORM(), PKinematics(Visual())->LL_GetBoneInstance(bone_id).mTransform);
				return (matrix.c);
			};

			const SGameMtl* mtl = GMLib.GetMaterialByIdx(mtl_idx);
			static auto MaterialsList = EngineExternal().StepWallmarksMaterials();
			for (const shared_str& MaterialName : MaterialsList)
			{
				if (MaterialName == mtl->m_Name)
				{
					if (left_step)
					{
						m_wallmark_r.PlaceWallmarks(GetBonePos("bip01_r_toe0"), RightSect);
						left_step = false;
					}
					else
					{
						m_wallmark_l.PlaceWallmarks(GetBonePos("bip01_l_toe0"), LeftSect);
						left_step = true;
					}
					
					break;
				}
			}
		}
	}

	CGameObject::FootStepCallback(power, b_play, b_on_ground, b_hud_view);
}

void CActor::HitSignal(float perc, Fvector& vLocalDir, CObject* who, s16 element)
{
	if (g_Alive()) 
	{
		// check damage bone
		Fvector D;
		XFORM().transform_dir(D,vLocalDir);

		float	yaw, pitch;
		D.getHP(yaw,pitch);
		IRenderVisual* pV = Visual();
		IKinematicsAnimated* tpKinematics = pV->dcast_PKinematicsAnimated();
		IKinematics* pK = PKinematics(pV);
		VERIFY(tpKinematics);
#pragma todo("Dima to Dima : forward-back bone impulse direction has been determined incorrectly!")
		MotionID motion_ID = m_anims->m_normal.m_damage[iFloor(pK->LL_GetBoneInstance(element).get_param(1) + (angle_difference(r_model_yaw + r_model_yaw_delta,yaw) <= PI_DIV_2 ? 0 : 1))];
		float power_factor = perc/100.f; clamp(power_factor,0.f,1.f);
		VERIFY(motion_ID.valid());
		tpKinematics->PlayFX(motion_ID,power_factor);
	}
}

void start_tutorial(const char* name);
void CActor::BumpPdaRankingStatRevision()
{
	++m_pdaRankingStatRevision;
}

void CActor::OnMoneyChanged(u32 previousMoney, u32 newMoney)
{
	if (!m_isMoneyStatInitialized)
	{
		m_isMoneyStatInitialized = true;
		return;
	}

	if (newMoney > previousMoney)
	{
		m_statMoneyEarned += (newMoney - previousMoney);
		BumpPdaRankingStatRevision();
	}
	else if (newMoney < previousMoney)
	{
		m_statMoneySpent += (previousMoney - newMoney);
		BumpPdaRankingStatRevision();
	}
}

void CActor::AddDistanceMeters(float deltaMeters)
{
	if (deltaMeters > 0.0f)
	{
		m_statDistanceMeters += deltaMeters;
	}
}

void CActor::RegisterHeadshotKill()
{
	++m_statHeadshots;
	BumpPdaRankingStatRevision();
}

namespace
{
u32 s_deathStatCarryOver = 0;
constexpr u32 helpWoundedDedupMs = 3000;
} // namespace

void CActor::ResetDeathStatCarryOver()
{
	s_deathStatCarryOver = 0;
}

void CActor::OnDeathStatLoadedFromSave(u32 savedDeaths)
{
	m_statDeathsSavedInLastLoad = savedDeaths;
	m_statDeaths = m_statDeathsSavedInLastLoad + s_deathStatCarryOver;
}

void CActor::OnDeathStatSavedToGame()
{
	ResetDeathStatCarryOver();
	m_statDeathsSavedInLastLoad = m_statDeaths;
}

void CActor::RegisterPlayerDeath()
{
	++s_deathStatCarryOver;
	m_statDeaths = m_statDeathsSavedInLastLoad + s_deathStatCarryOver;
	BumpPdaRankingStatRevision();
}

void CActor::RegisterHelpWounded()
{
	++m_statHelpWounded;
	BumpPdaRankingStatRevision();
}

void CActor::TryRegisterHelpWounded(CAI_Stalker* targetStalker, const CInventoryItem* item)
{
	if (!targetStalker || !item || !g_Alive())
	{
		return;
	}

	if (!StalkerNeedsMedkitHelp(*targetStalker))
	{
		return;
	}

	if (!IsActorHelpWoundedMedkitSection(item->object().cNameSect()))
	{
		return;
	}

	const auto stalkerId = targetStalker->ID();
	const u32 now = Device.dwTimeGlobal;
	if (stalkerId == m_lastHelpWoundedStalkerId
		&& now - m_lastHelpWoundedGameTime < helpWoundedDedupMs)
	{
		return;
	}

	m_lastHelpWoundedStalkerId = stalkerId;
	m_lastHelpWoundedGameTime = now;
	RegisterHelpWounded();
}

void CActor::Die	(CObject* who)
{
	ResetCameraFocus();
	SpatialComponent->type &= ~ESPATIAL_TYPE::ACTOR_ALIVE;
	SpatialComponent->type |= ESPATIAL_TYPE::ACTOR_DEAD;

	inherited::Die(who);

	if (this == Level().CurrentControlEntity())
	{
		GGamepadService->ClearTriggerEffect(true);
		GGamepadService->ClearTriggerEffect(false);
	}

	if (OnServer())
	{	
		u16 I = inventory().FirstSlot();
		u16 E = inventory().LastSlot();

		for (; I <= E; ++I)
		{
			PIItem item_in_slot = inventory().ItemFromSlot(I);
			if (I == inventory().GetActiveSlot()) 
			{
				if (item_in_slot != nullptr)
				{
					if (IsGameTypeSingle())
					{
						if (CGrenade* grenade = item_in_slot->cast_grenade())
						{
							grenade->DropGrenade();
						}
						else
						{
							item_in_slot->SetDropManual(true);
						}
					}
				};
			continue;
			}
			else
			{
				CCustomOutfit *pOutfit = item_in_slot ? item_in_slot->cast_outfit() : nullptr;
				if (pOutfit)
				{
					continue;
				}
			};
			if (item_in_slot) 
			{
				inventory().Ruck(item_in_slot);
			}
		};


		///!!! чистка пояса
		TIItemContainer &l_blist = inventory().m_belt;
		while (!l_blist.empty())	
			inventory().Ruck(l_blist.front());

		if (!IsGameTypeSingle())
		{
			//if we are on server and actor has PDA - destroy PDA
			for (PIItem item : inventory().m_ruck)
			{
				if (GameID() & eGameIDArtefactHunt)
				{
					if (CArtefact* pArtefact = item->cast_artefact())
					{
						item->SetDropManual(true);
						continue;
					};
				};

				if (item->object().CLS_ID == CLSID_OBJECT_PLAYERS_BAG)
				{
					item->SetDropManual(true);
					continue;
				};
			};
		};
	};

	if(!g_dedicated_server)
	{
		::Sound->play_at_pos	(sndDie[Random.randI(SND_DIE_COUNT)],this,Position());

		m_HeavyBreathSnd.stop	();
		m_BloodSnd.stop			();		
		m_DangerSnd.stop		();		
	}

	if (HudAnimator()->IsAnyAnimatorActive())
	{
		HudAnimator()->StopGetAnimator();
	}

	const static bool fp_die = EngineExternal()[EEngineExternalGame::EnableFirstPersonDie];

	if (IsGameTypeSingle())
	{
		if (!fp_die)
			cam_Set(eacFreeLook);
		if (CurrentGameUI() != nullptr)
			CurrentGameUI()->HideShownDialogs();
		start_tutorial("game_over");
	}
	else
	{
		if (!fp_die)
		{
			cam_Set(eacFixedLookAt);
		}
	}
	
	mstate_wishful	&=		~mcAnyMove;
	mstate_real		&=		~mcAnyMove;

	DestroyComponent<TSndShockEffector>();
}

void	CActor::SwitchOutBorder(bool new_border_state)
{
	if(new_border_state)
	{
		callback(GameObject::eExitLevelBorder)(lua_game_object());
	}
	else 
	{
//.		Msg("enter level border");
		callback(GameObject::eEnterLevelBorder)(lua_game_object());
	}
	m_bOutBorder=new_border_state;
}

void CActor::g_Physics			(Fvector& _accel, float jump, float dt)
{
	// Correct accel
	Fvector		accel;
	accel.set					(_accel);
	m_hit_slowmo				-=	dt;
	if(m_hit_slowmo<0)			m_hit_slowmo = 0.f;

	accel.mul					(1.f-m_hit_slowmo);

	if(g_Alive())
	{
		if(mstate_real&mcClimb&&!cameras[eacFirstEye]->bClampYaw)
				accel.set(0.f,0.f,0.f);

		Fvector Pos = Position();
		Fvector PosTo = Position();

		// Позиция до начала расчёта физики
		character_physics_support()->movement()->GetPosition(Pos);

		// Позиция после расчёта физики
		character_physics_support()->movement()->Calculate(accel, cameras[cam_active]->vDirection, 0, jump, dt, false);
		character_physics_support()->movement()->GetPosition(PosTo);

		if (!IsGameTypeSingle())
		{
			// Проверка на телепортацию актёра
			if (IsFocused() && PosTo.distance_to_sqr(Pos) > 16.0f)
			{
				character_physics_support()->movement()->SetPosition(Pos);
			}
		}

		bool new_border_state=character_physics_support()->movement()->isOutBorder();
		if(m_bOutBorder!=new_border_state && Level().CurrentControlEntity() == this)
		{
			SwitchOutBorder(new_border_state);
		}
#ifndef MASTER_GOLD
		if (psActorFlags.test(AF_NO_CLIP))
		{
			character_physics_support()->movement()->SetNonInteractive(true);
			character_physics_support()->movement()->SetVelocity(Fvector().set(0.f,0.f,0.f));
			mstate_wishful = mcNoMove;
			mstate_real = mcNoMove;
		}
		else if(character_physics_support()->movement()->bNonInteractiveMode)
				character_physics_support()->movement()->SetNonInteractive(false);
		else
			character_physics_support()->movement()->GetPosition		(Position());
#else //DEBUG
		character_physics_support()->movement()->GetPosition		(Position());
#endif //DEBUG
		character_physics_support()->movement()->bSleep				=false;
	}

	if (Local() && g_Alive())
	{
		if (!fis_zero(character_physics_support()->movement()->gcontact_HealthLost))	
		{
			VERIFY( character_physics_support() );
			VERIFY( character_physics_support()->movement() );
			ICollisionDamageInfo* di=character_physics_support()->movement()->CollisionDamageInfo();
			VERIFY( di );
			bool b_hit_initiated =  di->GetAndResetInitiated();
			Fvector hdir;di->HitDir(hdir);
			SetHitInfo(this, nullptr, 0, Fvector().set(0, 0, 0), hdir);
			//				Hit	(m_PhysicMovementControl->gcontact_HealthLost,hdir,di->DamageInitiator(),m_PhysicMovementControl->ContactBone(),di->HitPos(),0.f,ALife::eHitTypeStrike);//s16(6 + 2*::Random.randI(0,2))
			if (Level().CurrentControlEntity() == this)
			{
				
				SHit HDS = SHit(character_physics_support()->movement()->gcontact_HealthLost,
//.								0.0f,
								hdir,
								di->DamageInitiator(),
								character_physics_support()->movement()->ContactBone(),
								di->HitPos(),
								0.f,
								di->HitType(),
								0.0f, 
								b_hit_initiated);
//				Hit(&HDS);

				NET_Packet	l_P;
				HDS.GenHeader(GE_HIT, ID());
				HDS.whoID = di->DamageInitiator()->ID();
				HDS.weaponID = di->DamageInitiator()->ID();
				HDS.Write_Packet(l_P);

				u_EventSend	(l_P);
			}
		}
	}
}

float	NET_Jump = 0;
static bool bLook_cam_fp_zoom = false;
extern ENGINE_API int m_look_cam_fp_zoom;

void CActor::PlayRainOnHelmetSound()
{
	const float factor = g_pGamePersistent->Environment().CurrentEnv->rain_density;
	if (factor < EPS_L || !g_pGamePersistent->Environment().eff_Rain->IsEnabled)
	{
		m_rainOnHelmetSnd.stop();
		return;
	}

	collide::rq_result RQ;
	if (g_pGameLevel->ObjectSpace.RayPick(Device.vCameraPosition, { 0.f, 1.f, 0.f }, 5.f, collide::rqtBoth, RQ, this))
	{
		m_rainOnHelmetSnd.stop();
		return;
	}

	if (factor > EPS_L && g_Alive())
	{
		const float* hemiCube = g_pGamePersistent->Environment().eff_Rain->Rain_ROS ? g_pGamePersistent->Environment().eff_Rain->Rain_ROS->get_luminocity_hemi_cube() : renderable_ROS()->get_luminocity_hemi_cube();
		float hemiValue = std::max(hemiCube[0], hemiCube[1]);
		hemiValue = std::max(hemiValue, hemiCube[2]);
		hemiValue = std::max(hemiValue, hemiCube[3]);
		hemiValue = std::max(hemiValue, hemiCube[5]);

		if (m_rainOnHelmetSnd.is_playing())
		{
			m_rainOnHelmetSnd.set_volume((hemiValue <= 0.3f ? 0.0f : 1.0f) * psSoundCarFactor);
		}
		else
		{
			m_rainOnHelmetSnd.play(nullptr, sm_Looped | sm_2D);
			m_rainOnHelmetSnd.set_position(Fvector().set(0, 0, 0));
			m_rainOnHelmetSnd.set_volume(0.f);
		}
	}
	else
	{
		m_rainOnHelmetSnd.stop();
	}
}

#include "ClimableObject.h"

bool hovering_checker(CActor* who)
{
	for (u32 I = 0; I < Level().Objects.o_count(); I++)
	{
		if (!who)
			continue;

		CObject* _O = Level().Objects.o_get_by_iterator(I);

		if (!_O)
			continue;

		CClimableObject* climable = smart_cast<CClimableObject*>	(_O);

		if (!climable)
			continue;

		Fvector ladder_up;
		climable->UpperPoint(ladder_up);

		if (ladder_up.distance_to(who->Position()) < 3.f)
			return false;
	}

	Fvector Vel_y = who->character_physics_support()->movement()->GetVelocity();
	float abs_ = std::abs(Vel_y.x) + std::abs(Vel_y.z);

	if (who && Vel_y.y > 0.1f && abs_ < 0.1f && !(who->mstate_real & mcClimb))
	{
		Fvector point0, point1, point2, point3;
		Fvector tmp0, tmp1, tmp2, tmp3;
		collide::rq_result RQ, RQ0, RQ1, RQ2, RQ3;

		Fbox box;
		box.set(who->character_physics_support()->movement()->Box());
		box.scale(-.1f);

		box.getpoint(0, point0);
		who->XFORM().transform(tmp0, Fvector(point0));
		Level().ObjectSpace.RayPick(tmp0, Fvector().set(0.f, -1.f, 0.f), 1000.f, collide::rqtBoth, RQ0, who);

		box.getpoint(1, point1);
		who->XFORM().transform(tmp1, Fvector(point1));
		Level().ObjectSpace.RayPick(tmp1, Fvector().set(0.f, -1.f, 0.f), 1000.f, collide::rqtBoth, RQ1, who);

		box.getpoint(2, point2);
		who->XFORM().transform(tmp2, Fvector(point2));
		Level().ObjectSpace.RayPick(tmp2, Fvector().set(0.f, -1.f, 0.f), 1000.f, collide::rqtBoth, RQ2, who);

		box.getpoint(3, point3);
		who->XFORM().transform(tmp3, Fvector(point3));
		Level().ObjectSpace.RayPick(tmp3, Fvector().set(0.f, -1.f, 0.f), 1000.f, collide::rqtBoth, RQ3, who);

		Level().ObjectSpace.RayPick(who->Position(), Fvector().set(0.f, -1.f, 0.f), 1000.f, collide::rqtBoth, RQ, who);

		const float JumpHeight = 1.6f;

		return RQ0.range >= JumpHeight && RQ1.range >= JumpHeight && RQ2.range >= JumpHeight && RQ3.range >= JumpHeight && RQ.range >= JumpHeight;
	}

	return false;
}

#include "game_sv_mp.h"
void CActor::UpdateCL()
{
	PROF_EVENT("CActor UpdateCL");

	if (this == Level().CurrentViewEntity())
	{
		CCar::CollectRainShelters(*this, RainVisibleObjects);
	}

	if (g_dedicated_server && g_Alive())
	{
		CheckFlyhack();
	}

	IAntigas* antigas = nullptr;
	if (CInventoryItem* helmet = inventory().ItemFromSlot((u16)HELMET_SLOT))
	{
		if (IAntigas* _antigas = smart_cast<IAntigas*>(helmet))
		{
			antigas = _antigas;
		}
	}

	if (antigas == nullptr) 
	{
		if (CInventoryItem* outfit = inventory().ItemFromSlot((u16)OUTFIT_SLOT))
		{
			if (IAntigas* _antigas = smart_cast<IAntigas*>(outfit))
			{
				antigas = _antigas;
			}
		}
	}

	if (antigas != nullptr) 
	{
		antigas->OnUpdate(this, Position());
	}

	PIItem active_item = inventory().ActiveItem();
	CHudItem* item = active_item != nullptr ? active_item->cast_hud_item() : nullptr;

	u32 ct = Level().SessionTimeMs();
	u32 dt = 0;
	if (_last_update_time != 0)
	{
		dt = Device.GetTimeDeltaSafe(_last_update_time, ct);
	}

	_last_update_time = ct;
	clamp(dt, 0u, 1000u);

	static const bool EnableControllerSuicide = EngineExternal()[EEngineExternalGame::EnableSuicideByController];

	if (EnableControllerSuicide)
	{
		UpdateSuicide(dt);
	}

	g_player_hud->UpdateWeaponOffset(dt);
	ProcessKeys(item);

	if (_jitter_time_remains > dt)
	{
		_jitter_time_remains = _jitter_time_remains - dt;
	}
	else
	{
		_jitter_time_remains = 0;
	}

	if (EnableControllerSuicide && GetCurrentControllerInputCorrectionParams().Active)
	{
		ControllerMouseControlParams ContrK = ControllerMouseControl;
	
		float KeyboardMoveKCorrected = ContrK.KeyboardMoveK / (psMouseSens * psMouseSensScale);
		
		if (GetMovementState(eReal) & mcLStrafe)
		{
			IR_OnMouseMove(floor(KeyboardMoveKCorrected * ContrK.MinOffset), floor(KeyboardMoveKCorrected * ContrK.MaxOffset));
		}
		else if (GetMovementState(eReal) & mcRStrafe)
		{
			IR_OnMouseMove(floor(KeyboardMoveKCorrected * ContrK.MaxOffset), floor(KeyboardMoveKCorrected * ContrK.MaxOffset));
		}
	
		if (GetMovementState(eReal) & mcFwd)
		{
			IR_OnMouseMove(floor(KeyboardMoveKCorrected * ContrK.MinOffset), floor(KeyboardMoveKCorrected * ContrK.MaxOffset));
		}
		else if (GetMovementState(eReal) & mcBack)
		{
			IR_OnMouseMove(floor(KeyboardMoveKCorrected * ContrK.MinOffset), floor(KeyboardMoveKCorrected * ContrK.MinOffset));
		}
	}

	CCustomDevice* dev = GetDevice();

	// A save can put the actor in a car before the outfit's hand model loads.
	// Allow the pending HUD load there, but leave slot and detector control to the car.
	if (!g_player_hud->m_need_reload && (!m_holder || GetCar()) && !HudAnimator()->IsAnyAnimatorActive())
	{
		if (!m_holder && (item != nullptr || dev != nullptr))
		{
			if (dev != nullptr)
			{
				need_restore_detector = true;
				if (dev->GetState() == CHUDState::eIdle)
				{
					dev->HideDetector(true, true);
				}
			}
	
			if (item != nullptr)
			{
				if (old_slot == 0)
				{
					old_slot = inventory().GetActiveSlot();
				}
	
				if (item->GetState() == CHUDState::eIdle)
				{
					inventory().Activate(0);
				}
			}
		}
		else if (g_player_hud->attached_item(0) == nullptr && g_player_hud->attached_item(1) == nullptr)
		{
			g_player_hud->m_need_reload = true;
			if (g_player_hud->NextHUDSect.size() > 0)
			{
				g_player_hud->load(g_player_hud->NextHUDSect);
				g_player_hud->NextHUDSect = 0;
			}
			else
			{
				g_player_hud->load_default();
			}

			if (!m_holder && HudAnimator()->TargetAnimator() == nullptr)
			{
				u16 saved_old_slot = NO_ACTIVE_SLOT;

				if (HudAnimator()->SlotToRestore() > saved_old_slot)
				{
					old_slot = HudAnimator()->SlotToRestore();
					HudAnimator()->SlotToRestore() = saved_old_slot;
				}

				if (HudAnimator()->RestoreDevice())
				{
					need_restore_detector = true;
					HudAnimator()->RestoreDevice() = false;
				}

				if (old_slot > 0 && inventory().ItemFromSlot(old_slot) != nullptr)
				{
					saved_old_slot = inventory().ItemFromSlot(old_slot)->BaseSlot();
					inventory().Activate(old_slot);
					old_slot = 0;
				}

				bool bres = (saved_old_slot == NO_ACTIVE_SLOT || IsSidearmPhysicalSlot(saved_old_slot) || saved_old_slot == KNIFE_SLOT || saved_old_slot == BOLT_SLOT);

				if (!bres)
				{
					need_restore_detector = false;
				}

				if (need_restore_detector && GetDevice(true) != nullptr)
				{
					need_restore_detector = false;
					GetDevice(true)->switch_device();
				}
			}
		}
	}

	UpdateInventoryOwner(Device.dwTimeDelta);

	const float CurrentFOV = g_fov;

	if (m_holder)
	{
		if (CCar* car = m_holder->cast_car())
		{
			car->UpdateEx(CurrentFOV);
		}
	}
	else if (g_Alive())
	{
		UpdatePlayerView();
	}

	m_snd_noise -= 0.3f*Device.fTimeDelta;

	inherited::UpdateCL();
	m_pPhysics_support->in_UpdateCL();

	SetZoomAimingMode		(false);
	CWeapon* pWeapon = item != nullptr ? item->cast_weapon() : nullptr;
	CMissile* pMissile = item != nullptr ? item->cast_missile() : nullptr;

	PickupModeUpdate();
	PickupModeUpdate_COD();
	
	// No HUD (HUD-less session): an empty query drives the same "not looking at
	// anything" path below instead of dereferencing the missing HUD.
	collide::rq_result EmptyRQ = {};
	collide::rq_result& RQ = g_hud ? HUD().GetCurrentRayQuery() : EmptyRQ;
	const static bool isMonstersInventory = EngineExternal()[EEngineExternalGame::EnableMonstersInventory];

	if (!input_external_handler_installed() && RQ.valid() && !RQ.IsStatic() && RQ.GetDynamic()->getVisible() && RQ.range < CHUDTarget::PICKUP_DISTANCE && 
		!(HudAnimator() && HudAnimator()->PdaAnimator() && HudAnimator()->PdaAnimator()->IsActive()))
	{
		m_pObjectWeLookingAt = const_cast<CObject*>(RQ.GetDynamic())->cast_game_object();

		CGameObject* game_object = m_pObjectWeLookingAt;
		m_pUsableObject = game_object ? game_object->cast_usable_script_object() : nullptr;
		m_pInvBoxWeLookingAt = game_object ? game_object->cast_inventory_box() : nullptr;
		m_pPersonWeLookingAt = game_object ? game_object->cast_inventory_owner() : nullptr;
		m_pVehicleWeLookingAt = game_object ? game_object->cast_holder_custom() : nullptr;
		CEntityAlive* pEntityAlive = game_object ? game_object->cast_entity_alive() : nullptr;

		CActor* IsPlayerPtr = pEntityAlive ? pEntityAlive->cast_actor() : nullptr;
		
		if (m_pVehicleWeLookingAt != nullptr)
		{
			m_pPersonWeLookingAt = nullptr;
		}

		if (IsGameTypeSingleCompatible())
		{
			// The car the actor is sitting in is not an interaction target:
			// do not offer its door, trunk or usable-bone actions from inside.
			const bool LookingAtOccupiedCar = IsInCar() && m_pObjectWeLookingAt == GetCarObject();

			if (LookingAtOccupiedCar)
			{
				// The car the actor is sitting in is not an interaction target.
				// Clearing the object also keeps the quick-help object identity
				// stable while the HUD ray intermittently hits the cabin
				// collision around the player.
				m_pObjectWeLookingAt = nullptr;
				m_sDefaultObjAction = nullptr;
			}
			else if (IsPlayerPtr != nullptr)
			{
				if (!IsPlayerPtr->IsWaunded)
				{
					m_pPersonWeLookingAt = nullptr;
				}
			}
			else if (m_pUsableObject && m_pUsableObject->tip_text())
			{
				m_sDefaultObjAction = g_pStringTable->translate( m_pUsableObject->tip_text() );
			}
			else
			{
				if (m_pPersonWeLookingAt && pEntityAlive != nullptr && pEntityAlive->g_Alive() && m_pPersonWeLookingAt->IsTalkEnabled() && !pEntityAlive->cast_actor())
				{
					m_sDefaultObjAction = m_sCharacterUseAction;
				}
				else if ( pEntityAlive && !pEntityAlive->g_Alive() )
				{
					if ( m_pPersonWeLookingAt && m_pPersonWeLookingAt->deadbody_closed_status() )
					{
						m_sDefaultObjAction = m_sDeadCharacterDontUseAction;
					}
					else
					{
						if (CBaseMonster* pMonster = m_pPersonWeLookingAt != nullptr ? m_pPersonWeLookingAt->cast_base_monster() : nullptr)
						{
							if (isMonstersInventory)
							{
								if (bool b_allow_drag = !!pSettings->line_exist("ph_capture_visuals", pEntityAlive->cNameVisual()))
								{
									m_sDefaultObjAction = pInput->GetControllerMode() ? m_sDeadCharacterUseOrDragActionGamepad : m_sDeadCharacterUseOrDragAction;
								}
								else
								{
									m_sDefaultObjAction = m_sDeadCharacterUseAction;
								}
							}
							else
							{
								m_pPersonWeLookingAt = nullptr;
							}
						}
						else
						{
							if (bool b_allow_drag = !!pSettings->line_exist("ph_capture_visuals", pEntityAlive->cNameVisual()))
							{
								m_sDefaultObjAction = pInput->GetControllerMode() ? m_sDeadCharacterUseOrDragActionGamepad : m_sDeadCharacterUseOrDragAction;
							}
							else if (pEntityAlive->cast_inventory_owner())
							{
								m_sDefaultObjAction = m_sDeadCharacterUseAction;
							}
						}
					}
				}
				else if (m_pVehicleWeLookingAt)
				{
					if (IsInCar())
					{
						// Vehicle actions are not available from the driver or
						// passenger seat, including doors and the trunk.
						m_sDefaultObjAction = nullptr;
					}
					else if (CCar* pCar = m_pVehicleWeLookingAt->cast_car())
					{
						const CCar::ETrunkAction TrunkAction = pCar->GetTrunkAction(Device.vCameraPosition, Device.vCameraDirection);
						if (TrunkAction != CCar::ETrunkAction::None)
						{
							m_sDefaultObjAction = TrunkAction == CCar::ETrunkAction::Inventory ? m_sCarTrunk
								: TrunkAction == CCar::ETrunkAction::Close ? m_sCarDoorCloseAction : m_sCarCharacterUseAction;
						}
						else if (pCar->TryUsableBones())
						{
							m_sDefaultObjAction = m_sCarUse;
						}
						else
						{
							CCar::EDoorAction DoorAction = CCar::EDoorAction::None;
							if (pCar->GetOutsideDoorAction(Device.vCameraPosition, Device.vCameraDirection, DoorAction))
							{
								if (DoorAction == CCar::EDoorAction::Close)
								{
									// The door is already open: the same use key closes it.
									m_sDefaultObjAction = m_sCarDoorCloseAction;
								}
								else if (DoorAction == CCar::EDoorAction::Open)
								{
									// A jointed door opens first; entering happens
									// through the opened doorway on a later use.
									m_sDefaultObjAction = m_pVehicleWeLookingAt->m_sUseAction == nullptr ? m_sCarCharacterUseAction : m_pVehicleWeLookingAt->m_sUseAction;
								}
								else if (DoorAction == CCar::EDoorAction::Enter)
								{
									// A rigid door is entered through its opening
									// without an opening animation.
									m_sDefaultObjAction = m_sCarEnterAction;
								}
								else
								{
									// A normal door that cannot be toggled right now.
									// Use() still boards through a broken leaf when
									// Enter() accepts the aim.
									Fvector center;
									Center(center);
									if (!pCar->Owner() && pCar->Enter(Device.vCameraPosition, Device.vCameraDirection, center))
										m_sDefaultObjAction = m_sCarEnterAction;
									else
										m_sDefaultObjAction = nullptr;
								}
							}
							else
							{
								Fvector center;
								Center(center);
								if (!pCar->Owner() && pCar->Enter(Device.vCameraPosition, Device.vCameraDirection, center))
								{
									// The aim is not on an actionable door, but Use()
									// would board through an open doorway (or a car
									// without doors).
									m_sDefaultObjAction = m_sCarEnterAction;
								}
								else if (RQ.range <= CarPushDistance && !pCar->getDestroy() && pCar->PPhysicsShell() != nullptr && pCar->PPhysicsShell()->isActive())
								{
									// The body has no door action: offer the sprint+use
									// push that ActorInput uses for cars.
									m_sDefaultObjAction = m_sCarPush;
								}
								else
								{
									m_sDefaultObjAction = nullptr;
								}
							}
						}
					}
					else
					{
						m_sDefaultObjAction = m_pVehicleWeLookingAt->m_sUseAction == nullptr ? m_sCarCharacterUseAction : m_pVehicleWeLookingAt->m_sUseAction;
					}
				}
				else if (m_pObjectWeLookingAt &&
						 m_pObjectWeLookingAt->cast_inventory_item() &&
						 m_pObjectWeLookingAt->cast_inventory_item()->CanTake() &&
						 pPickup->CanPickItem(CamPivot, m_pObjectWeLookingAt))
				{
					m_sDefaultObjAction = m_sInventoryItemUseAction;
				}
				else 
				{
					m_sDefaultObjAction = nullptr;
				}
			}
		}
	}
	else 
	{
		m_pPersonWeLookingAt	= nullptr;
		m_sDefaultObjAction		= nullptr;
		m_pUsableObject			= nullptr;
		m_pObjectWeLookingAt	= nullptr;
		m_pVehicleWeLookingAt	= nullptr;
		m_pInvBoxWeLookingAt	= nullptr;
	}
	
	// The seat-switch and cabin-door quick help complement the object action.
	// Both are only useful from a seat in the first-person view.
	if (m_sDefaultObjAction.size() == 0 && IsInCar())
	{
		UpdateCarActionHint();
	}

	Check_for_AutoPickUp();

	if (IsFocused())
	{
		g_player_hud->UpdateBareSprint();
	}

	BeforeCamUpdate();
	cam_Update(Device.fTimeDelta, m_CurrentFov);
	AfterCamUpdate();

	if (Level().CurrentEntity() == this)
	{
		psHUD_Flags.set(HUD_CROSSHAIR_RT2, true);
		psHUD_Flags.set(HUD_DRAW_RT, true);

		auto& Params = g_pGamePersistent->ShaderParams;
		const auto PreviousVisorItemId = Params.VisorItemId;
		// Refresh only visor data; night vision parameters persist until the next activation.
		Params.HelmetCondition = -1.f;
		Params.ItemCfgHudGasMaskAvailable = false;
		Params.ItemCfgHudRainDropsAvailable = false;
		Params.GlassType = VisorGlassType::Flat;
		Params.VisorItemId = ALife::INVALID_OBJECT_ID;

		if (g_Alive() && cam_active == eacFirstEye)
		{
			CArmorBase* GlassArmor = nullptr;
			if (CHelmet* Helmet = GetHelmet(); Helmet && Helmet->GlassPresent)
			{
				GlassArmor = Helmet;
			}
			else if (CCustomOutfit* Outfit = GetOutfit(); Outfit && Outfit->GlassPresent)
			{
				GlassArmor = Outfit;
			}

			if (GlassArmor)
			{
				Params.HelmetCondition = GlassArmor->GetCondition();
				Params.ItemCfgHudGasMaskAvailable = GlassArmor->IsHudGasMaskAvailable();
				Params.ItemCfgHudRainDropsAvailable = GlassArmor->IsHudRainDropsAvailable();
				Params.GlassType = GlassArmor->GetGlassType();
				Params.VisorItemId = GlassArmor->ID();
			}
		}

		if (PreviousVisorItemId != Params.VisorItemId)
		{
			g_pGamePersistent->VisorRain.Reset();
		}
	}

	if (HudAnimator())
	{
		HudAnimator()->Update();
	}
	
	// The animator can take or release the HUD this frame. Update the steering hands afterwards.
	if (CCar* Car = GetCar())
	{
		Car->UpdateDriverHands();
	}

	if (IsActorBurning() && HudAnimator() && HudAnimator()->BurnAnimator())
	{
		if (HudAnimator()->BurnAnimator()->IsActive())
		{
			conditions().ChangeBleedingCustom(HudAnimator()->BurnAnimator()->m_burn_restore * dt, (1 << ALife::eHitTypeBurn));

			if (m_need_fire_particle)
			{
				HudAnimator()->BurnAnimator()->StartFlameParticle();
				m_need_fire_particle = false;
			}
		}
		else 
		{
			float material_burn_restore_speed = GetMaterialBurnRestoreSpeed(GMLib.GetMaterialByIdx(material().last_material_idx())->m_Name.c_str());
			if (material_burn_restore_speed > 0.0f)
			{
				conditions().ChangeBleedingCustom(material_burn_restore_speed * dt, (1 << ALife::eHitTypeBurn));
			}

			if (g_SingleGameDifficulty == egdNovice)
			{
				if (CurrentGameUI() != nullptr)
				{
					SDrawStaticStruct* s = CurrentGameUI()->AddCustomStatic("gunsl_messenger", true);
					s->SetText(g_pStringTable->translate("gunsl_actor_burned").c_str());
				}
			}


			conditions().ChangeBleedingCustom(m_actor_burn_restore_speed * dt, (1 << ALife::eHitTypeBurn));
		}
	}

	Device.hudViewportData.ActorHealth = GetfHealth();
	Device.hudViewportData.ActorOutfitCondition = GetOutfit() != nullptr ? GetOutfit()->GetCondition() : -1.0f;

	const static bool isDelayedWeaponActions = EngineExternal()[EEngineExternalGame::EnableDelayedWeaponActions];

	bBlockSprint = IsControllerPreparing() || isDelayedWeaponActions && m_iKeyFlags != 0 || pWeapon != nullptr && pWeapon->NeedBlockSprint() || dev != nullptr && dev->NeedBlockSprint() || pMissile != nullptr && pMissile->NeedBlockSprint();

	if (IsSafemode() && (pWeapon == nullptr || !pWeapon->AllowSafemode()))
	{
		m_bIsSafemode = false;

		if (pWeapon != nullptr)
		{
			pWeapon->OnSafemodeOut();
		}
	}

	if (pWeapon)
	{

		if(pWeapon->IsZoomed())
		{
			float full_fire_disp = pWeapon->GetFireDispersion(true);

			if (CEffectorZoomInertion* S = smart_cast<CEffectorZoomInertion*>(Cameras().GetCamEffector(eCEZoom)))
			{
				S->SetParams(full_fire_disp);
			}

			SetZoomAimingMode		(true);
			// Force switch to first-person for zooming
			if (m_look_cam_fp_zoom == 1 && !bLook_cam_fp_zoom && cam_active == eacLookAt) {
				cam_Set(eacFirstEye);
				bLook_cam_fp_zoom = true;
			}
		}
		else {
			// Switch back to third-person if was forced
			if (bLook_cam_fp_zoom && cam_active == eacFirstEye) {
				cam_Set(eacLookAt);
				bLook_cam_fp_zoom = false;
			}
		}

		if(Level().CurrentEntity() && this->ID()==Level().CurrentEntity()->ID() )
		{
			float fire_disp_full = pWeapon->GetFireDispersion(true, true);
			m_fdisp_controller.SetDispertion(fire_disp_full);
			
			fire_disp_full = m_fdisp_controller.GetCurrentDispertion();

			if (g_hud)
			{
				HUD().SetCrosshairDisp(fire_disp_full, 0.02f);
				HUD().ShowCrosshair(pWeapon->use_crosshair() && !psHUD_Flags.test(HUD_CROSSHAIR_POINT));
#ifdef DEBUG
				HUD().SetFirstBulletCrosshairDisp(pWeapon->GetFirstBulletDisp());
#endif
			}
			bool B = ! ((mstate_real & mcLookout) && !IsGameTypeSingleCompatible());

			psHUD_Flags.set( HUD_WEAPON_RT, B );
			B = B && pWeapon->show_crosshair();

			psHUD_Flags.set( HUD_CROSSHAIR_RT2, B );
			psHUD_Flags.set( HUD_DRAW_RT,		pWeapon->show_indicators() );
			Device.hudViewportData.renderZoomFactor = pWeapon->GetZoomFactor();
			Device.hudViewportData.renderZoomRotateFactor = pWeapon->GetAimFactor() * (1.0f - pWeapon->GetAltAimFactor()) * pWeapon->GetLensFactor();
			Device.hudViewportData.isRenderActive = !pWeapon->IsGrenadeMode() && pWeapon->IsScopeAttached() && Device.hudViewportData.renderZoomRotateFactor > 0.0f && pWeapon->GetZoomFactor() > 0.0f;
			Device.hudViewportData.ActorWeaponCondition = pWeapon->GetCondition();
			const TScopeBrightness* Brightness = pWeapon->ScopeComponent<TScopeBrightness>();
			Device.hudViewportData.renderScopeBrightnessValue = Brightness ? Brightness->cur_value : 0.0f;
			Device.hudViewportData.renderScopeBrightnessJitterValue = Brightness ? Brightness->jitter : 0.0f;
			Device.hudViewportData.ScopeAberration = pWeapon->ScopeAberration;
		}
	}
	else
	{
		if(Level().CurrentEntity() && this->ID()==Level().CurrentEntity()->ID() )
		{
			if (g_hud)
			{
				HUD().SetCrosshairDisp(0.f);
				HUD().ShowCrosshair(false);
			}

			Device.hudViewportData.renderZoomFactor = 1.0f;
			Device.hudViewportData.renderZoomRotateFactor = 0.0f;
			Device.hudViewportData.isRenderActive = false;
			Device.hudViewportData.ActorWeaponCondition = -1.0f;
			Device.hudViewportData.renderScopeBrightnessValue = 0.0f;
			Device.hudViewportData.renderScopeBrightnessJitterValue = 0.0f;
			Device.hudViewportData.ScopeAberration = 0.0f;

			// Switch back to third-person if was forced
			if (bLook_cam_fp_zoom && cam_active == eacFirstEye) {
				cam_Set(eacLookAt);
				bLook_cam_fp_zoom = false;
			}
		}
	}
	CHelmet* pHelmet = GetHelmet();
	CCustomOutfit* pOutfit = GetOutfit();
	bool shouldPlayHelmetSound = pHelmet != nullptr || (pOutfit != nullptr && !pOutfit->IsHelmetAvailable());

	if (shouldPlayHelmetSound)
	{
		PlayRainOnHelmetSound();
	}
	else
	{
		m_rainOnHelmetSnd.stop();
	}

	UpdateDefferedMessages();
	if (EngineExternal()[EEngineExternalGame::ArtefactDegradation])
	{
		UpdateConditionArtefacts();
	}

	if (g_Alive())
		CStepManager::update(this==Level().CurrentViewEntity());

	if (TSndShockEffector* SndShockEffector = GetComponent<TSndShockEffector>())
	{
		if (this == Level().CurrentViewEntity())
		{
			SndShockEffector->Update();

			if (!SndShockEffector->InWork() || !g_Alive())
			{
				DestroyComponent<TSndShockEffector>();
			}
		}
		else
		{
			DestroyComponent<TSndShockEffector>();
		}
	}
	Fmatrix							trans;
	Cameras().hud_camera_Matrix(trans);

	if (IsFocused())
	{
		const Fvector camera_origin = Cameras().Position();
		g_player_hud->update(trans, Level().IsParallel() ? &camera_origin : nullptr);

		if (!Level().IsParallel() && Level().CurrentEntity() == this && Device.ScopeView.IsViewRequested(Device.dwFrame))
		{
			if (attachable_hud_item* ScopeHudItem = item ? item->HudItemData() : nullptr)
			{
				Device.ScopeView.SetHudTransform(ScopeHudItem->m_item_transform, Device.dwFrame);
			}
		}
	}

	pPickup->SetPickupMode(false);


	if (mstate_real & mcSprint)
	{
		fSprintFactor += Device.fTimeDelta * fSprintFactorIncreaseFactor;
	}
	else
	{
		fSprintFactor -= Device.fTimeDelta * fSprintFactorDecreaseFactor;
	}

	clamp(fSprintFactor, 0.0f, 1.0f);

	if (!pInput->GetControllerMode() && !(mstate_real & mcAnyMove))
	{
		leftStickThreshold.set(0.f, 0.f);
	}
}

void CActor::UpdatePlayerHud()
{
	if (IsFocused())
	{
		CInventoryItem* pInvItem = inventory().ActiveItem();
		if (pInvItem)
		{
			CHudItem* pHudItem = smart_cast<CHudItem*>(pInvItem);
			if (pHudItem)
			{
				if (pHudItem->IsHidden())
				{
					g_player_hud->detach_item(pHudItem);
				}
				else
				{
					g_player_hud->attach_item(pHudItem);
				}
			}
		}
		else
		{
			g_player_hud->detach_item_idx(0);
		}
	}
}

bool g_camera_anims = true;

void CActor::UpdateCameraIdleAnimation()
{
	if (!HasIdleCameraAnim)
	{
		return;
	}

	if (!g_Alive())
	{
		Cameras().RemoveCamEffector((ECamEffectorType)42069);
		return;
	}

	static float idle_camera_factor = 1.0f;

	if ((mstate_real & ACTOR_DEFS::EMoveCommand::mcAnyMove) != 0 || IsZoomAimingMode() || !g_camera_anims)
	{
		idle_camera_factor -= Device.fTimeDelta / 0.6f;
	}
	else
	{
		idle_camera_factor += Device.fTimeDelta / 0.6f;
	}
	
	clamp(idle_camera_factor, 0.0f, 1.0f);
	
	// The camera manager owns and deletes its effectors, so look the idle one up every frame.
	if (CEffectorCam* Idle = Cameras().GetCamEffector((ECamEffectorType)42069))
	{
		static_cast<CAnimatorCamLerpEffectorConst*>(Idle)->SetFactor(idle_camera_factor);
	}
	else
	{
		CAnimatorCamLerpEffectorConst* NewIdle = new CAnimatorCamLerpEffectorConst();
		NewIdle->SetType((ECamEffectorType)42069);
		NewIdle->SetCyclic(true);
		NewIdle->SetHudAffect(false);
		NewIdle->Start("camera_effects\\actor_move\\idle.anm");
		Cameras().AddCamEffector(NewIdle);
	}
}

void CActor::CheckFlyhack()
{
	if ((mstate_real & (mcFall)) && !(mstate_real & (mcJump | mcLanding | mcLanding2)))
	{
		mstate_real &= ~mcFall;
		mstate_wishful &= ~mcFall;
	}

	Fvector Vel_ = character_physics_support()->movement()->GetVelocity();
	float Vel_xz_abs = std::abs(Vel_.x) + std::abs(Vel_.z);

	game_PlayerState* ps = Game().GetPlayerByGameID(ID());

	if (ps && (Vel_.y >= 15 || Vel_xz_abs >= 50 || hovering_checker(this)))
	{
		game_sv_mp* sv_game = Level().Server->game != nullptr ? Level().Server->game->cast_game_sv_mp() : nullptr;

		if (sv_game)
		{
			xrClientData* l_pC = (xrClientData*)sv_game->get_client(ps->GameID);

			if (l_pC)
			{
				collide::rq_result RQ;
				Fvector result, dir;
				dir = Fvector().set(0, -1, 0);
				result = XFORM().c;

				if (Level().ObjectSpace.RayPick(result, dir, 1000.f, collide::rqtBoth, RQ, this))
				{
					if (RQ.range > .05f)
					{
						result.add(Fvector(dir).mul(RQ.range));

						NET_Packet	P;
						sv_game->u_EventGen(P, GE_MOVE_ACTOR, ps->GameID);
						P.w_vec3(result);
						P.w_vec3(Fvector().set(-r_torso.pitch, r_model_yaw, 0));
						Level().Server->SendTo(l_pC->ID, P, net_flags(true, true));

						NET_Packet Pa;
						Pa.w_begin(M_GAMEMESSAGE);
						Pa.w_u32(GAME_EVENT_SERVER_STRING_MESSAGE);
						Pa.w_stringZ("Warning: Ошибка передвижения, возможно плохое соединение с сервером.");
						Level().Server->SendTo(l_pC->ID, Pa, net_flags(true, true));

						Msg("%s Warning: Ошибка передвижения, возможно плохое соединение с сервером.", Name());
					}
				}
			}
		}
	}
}

void CActor::UpdatePlayerView()
{
	//если в режиме HUD, то сама модель актера не рисуется
	bool has_visible = 1;
	bool has_shadow_only = 0;
	if (character_physics_support()->IsRemoved())
		has_visible = 0;
	if (HUDview())
	{
		has_visible = 0;
		has_shadow_only = psGameFlags.test(rsActorShadow) && Render->get_generation() != IRender_interface::GENERATION_R1;
	}
	else if (IsGameTypeSingle())
	{
		Fvector cent;
		Center(cent);
		CWeapon* pWeapon = inventory().ActiveItem() ? inventory().ActiveItem()->cast_weapon() : nullptr;
		CCameraLook* pCam = smart_cast<CCameraLook*>(cam_Active());
		has_visible = pCam && pCam->GetDist() >= 0.43f && (!pWeapon || !pWeapon->render_item_ui_query());
		has_shadow_only = psGameFlags.test(rsActorShadow) && Render->get_generation() != IRender_interface::GENERATION_R1;
	}

	if (m_pActorEffector != nullptr && m_pActorEffector->AbsolutePositioning())
	{
		has_shadow_only = false;
	}

	setVisible(has_visible, has_shadow_only);

	float dt = Device.fTimeDelta;

	// Check controls, create accel, prelimitary setup "mstate_real"
	//----------- for E3 -----------------------------
	if (Level().CurrentControlEntity() == this && !Level().IsDemoPlay())
		//------------------------------------------------
	{
		g_cl_CheckControls(mstate_wishful, NET_SavedAccel, NET_Jump, dt);
		g_cl_Orientate(mstate_real, dt);
		g_Orientate(mstate_real, dt);

		g_Physics(NET_SavedAccel, NET_Jump, dt);

		g_cl_ValidateMState(dt, mstate_wishful);
		g_SetAnimation(mstate_real);

		// Check for game-contacts
		Fvector C;
		Center(C);
		float R = Radius();

		feel_touch_update(C, R);
		Feel_Grenade_Update(m_fFeelGrenadeRadius);

		// Dropping
		if (b_DropActivated) 
		{
			f_DropPower += dt * 0.1f;
			clamp(f_DropPower, 0.f, 1.f);
		}
		else 
		{
			f_DropPower = 0.f;
		}
		if (!Level().IsDemoPlay())
		{
			mstate_wishful &= ~mcAccel;
			mstate_wishful &= ~mcLStrafe;
			mstate_wishful &= ~mcRStrafe;
			if (!pInput->GetControllerMode())
			{
				mstate_wishful &= ~mcLLookout;
				mstate_wishful &= ~mcRLookout;
			}
			mstate_wishful &= ~mcFwd;
			mstate_wishful &= ~mcBack;
			if (!psActorFlags.test(AF_CROUCH_TOGGLE) && !pInput->GetControllerMode())
				mstate_wishful &= ~mcCrouch;
		}
	}
	else
	{
		make_Interpolation();

		if (NET.size())
		{
			g_sv_Orientate(mstate_real, dt);
			g_Orientate(mstate_real, dt);
			g_Physics(NET_SavedAccel, NET_Jump, dt);
			if (!m_bInInterpolation)
				g_cl_ValidateMState(dt, mstate_wishful);
			g_SetAnimation(mstate_real);

			set_state_box(NET_Last.mstate);


		}
		mstate_old = mstate_real;
	}

	NET_Jump = 0;

	if (this == Level().CurrentViewEntity())
	{
		UpdateMotionIcon(mstate_real);
	};
}
void CActor::UpdateConditionArtefacts()
{
	static u32 _tmr = 0;

	if (_tmr && Device.dwTimeGlobal < _tmr)
		return;

	_tmr = Device.dwTimeGlobal + 2000;

	for (PIItem item : inventory().m_belt)
	{
		CArtefact* artefact = item->cast_artefact();
		if (artefact && artefact->DegradationRate())
		{
			float cond_loss = 0.0f;
			float val = 0.0f;

			if (conditions().GetHealth() < 1.0f)
			{
				val = artefact->m_fHealthRestoreSpeed;
				if (val > 0.0f)
					cond_loss += val * 0.2f;
			}

			if (conditions().GetRadiation() > 0.0f)
			{
				val = artefact->m_fRadiationRestoreSpeed;
				if (val < 0.0f)
					cond_loss += abs(val) * 0.2f;
			}

			if (conditions().GetSatiety() < 1.0f)
			{
				val = artefact->m_fSatietyRestoreSpeed;
				if (val > 0.0f)
					cond_loss += val * 0.2f;
			}

			if (conditions().GetThirst() < 1.0f)
			{
				val = artefact->m_fThirstRestoreSpeed;
				if (val > 0.0f)
					cond_loss += val * 0.2f;
			}

			if (conditions().GetPower() < 1.0f)
			{
				val = artefact->m_fPowerRestoreSpeed;
				if (val > 0.0f)
					cond_loss += val * 0.2f;
			}

			if (conditions().BleedingSpeed() > 0.0f)
			{
				val = artefact->m_fBleedingRestoreSpeed;
				if (val > 0.0f)
					cond_loss += val * 0.2f;
			}

			val = artefact->AdditionalInventoryWeight();
			if (val > 0.0f)
			{
				float diff = inventory().TotalWeight() - conditions().MaxWalkWeight() - (GetOutfit() ? GetOutfit()->m_additional_weight2 : 0.0f) - (GetBackpack() ? GetBackpack()->m_additional_weight2 : 0.0f);
				if (diff > 0.0f)
					cond_loss += ((diff * 0.0001f) / val);
			}

			if (cond_loss > 0.0f)
			{
				val = artefact->GetCondition() - (cond_loss * artefact->DegradationRate());
				val -= artefact->GetCondition();
				artefact->ChangeCondition(val);
			}
		}
	}

	inventory().CalcTotalWeight();
}

xr_map<shared_str, float> imm_mul =
{
	{"light_burn_immunity", 1.2f},
	{"burn_immunity", 1.2f},
	{"strike_immunity", 1.2f},
	{"shock_immunity", 1.2f},
	{"wound_immunity", 1.2f},
	{"radiation_immunity", 1.2f},
	{"telepatic_immunity", 1.2f},
	{"chemical_burn_immunity", 1.2f},
	{"explosion_immunity", 1.2f},
	{"fire_wound_immunity", 1.2f}
};

xr_map<ALife::EHitType, shared_str> hit_to_section =
{
	{ALife::EHitType::eHitTypeLightBurn , "light_burn_immunity"},
	{ALife::EHitType::eHitTypeBurn, "burn_immunity"},
	{ALife::EHitType::eHitTypeStrike, "strike_immunity"},
	{ALife::EHitType::eHitTypeShock, "shock_immunity"},
	{ALife::EHitType::eHitTypeWound, "wound_immunity"},
	{ALife::EHitType::eHitTypeRadiation, "radiation_immunity"},
	{ALife::EHitType::eHitTypeTelepatic, "telepatic_immunity"},
	{ALife::EHitType::eHitTypeChemicalBurn, "chemical_burn_immunity"},
	{ALife::EHitType::eHitTypeExplosion, "explosion_immunity"},
	{ALife::EHitType::eHitTypeFireWound, "fire_wound_immunity"}
};

void CActor::HitArtefactsCondition(SHit& hit)
{
	if (hit.power <= 0.0f)
		return;

	for (PIItem item : inventory().m_belt)
	{
		CArtefact* artefact = item->cast_artefact();
		if (artefact && artefact->DegradationRate())
		{
			shared_str hit_absorbation_sect = pSettings->read_if_exists<str_c>(artefact->m_section_id.c_str(), "hit_absorbation_sect", "");

			if (hit_absorbation_sect.size() > 0)
			{
				shared_str imm_sect = hit_to_section[hit.hit_type];
				float cond_loss = pSettings->line_exist(hit_absorbation_sect, imm_sect.c_str()) ? pSettings->r_float(hit_absorbation_sect, imm_sect.c_str()) : 0.0f;
				if (cond_loss > 0.0f)
				{
					cond_loss = (hit.power * imm_mul[imm_sect] * cond_loss);

					float val = artefact->GetCondition() - (cond_loss * artefact->DegradationRate());
					val -= artefact->GetCondition();
					artefact->ChangeCondition(val);
				}
			}
		}
	}

	inventory().CalcTotalWeight();
}

void CActor::set_state_box(u32	mstate)
{
		if ( mstate & mcCrouch)
	{
		if (isActorAccelerated(mstate_real, IsZoomAimingMode()))
			character_physics_support()->movement()->ActivateBox(1, true);
		else
			character_physics_support()->movement()->ActivateBox(2, true);
	}
	else 
		character_physics_support()->movement()->ActivateBox(0, true);
}

void CActor::UpdateWoundedSounds()
{
	if (g_dedicated_server)
	{
		return;
	}

	const bool IsLocalActor = this == Level().CurrentControlEntity() || this == Level().CurrentEntity();
	if (!IsLocalActor)
	{
		return;
	}

	//тяжёлое дыхание при усталости и хромании
	if (conditions().IsLimping() && g_Alive() && !psActorFlags.test(AF_DISABLE_CONDITION_TEST))
	{
		if (!m_HeavyBreathSnd.is_playing())
		{
			m_HeavyBreathSnd.play_at_pos(this, Fvector().set(0, ACTOR_HEIGHT, 0), sm_Looped | sm_2D);
		}
		else
		{
			m_HeavyBreathSnd.set_position(Fvector().set(0, ACTOR_HEIGHT, 0));
		}
	}
	else if (m_HeavyBreathSnd.is_playing())
	{
		m_HeavyBreathSnd.stop();
	}

	//звук кровотечения
	float bs = conditions().BleedingSpeed();
	if (bs > 0.6f)
	{
		Fvector snd_pos;
		snd_pos.set(0, ACTOR_HEIGHT, 0);
		if (!m_BloodSnd.is_playing())
		{
			m_BloodSnd.play_at_pos(this, snd_pos, sm_Looped | sm_2D);
		}
		else
		{
			m_BloodSnd.set_position(snd_pos);
		}

		float v = bs + 0.25f;
		m_BloodSnd.set_volume(v);
	}
	else if (m_BloodSnd.is_playing())
	{
		m_BloodSnd.stop();
	}

	if (!g_Alive() && m_BloodSnd.is_playing())
	{
		m_BloodSnd.stop();
	}

	//звук опасности
	bs = conditions().GetZoneDanger();
	if (bs > 0.1f)
	{
		Fvector snd_pos;
		snd_pos.set(0, ACTOR_HEIGHT, 0);
		if (!m_DangerSnd.is_playing())
		{
			m_DangerSnd.play_at_pos(this, snd_pos, sm_Looped | sm_2D);
		}
		else
		{
			m_DangerSnd.set_position(snd_pos);
		}

		float v = bs + 0.25f;
		m_DangerSnd.set_volume(v);
	}
	else if (m_DangerSnd.is_playing())
	{
		m_DangerSnd.stop();
	}

	if (!g_Alive() && m_DangerSnd.is_playing())
	{
		m_DangerSnd.stop();
	}
}

void CActor::shedule_Update	(u32 DT)
{
	PROF_EVENT("CActor shedule_Update");
	setSVU							(OnServer());

	Level().AuraEffects().update(*this);

	if (cam_active == eacFirstEye && !psGameFlags.test(rsActorShadow))
	{
		PKinematics(Visual())->CalculateBones();
	}

	if(m_holder || !getEnabled() || !Ready())
	{
		// The cabin quick help is produced on the frame thread in UpdateCL.
		// The scheduler runs on the game thread, so rewriting the action string
		// here would race with the HUD read in the render pass and made the
		// door hint flicker. While seated, keep the value from UpdateCL.
		if (!(m_holder && m_holder->cast_car() && getEnabled() && Ready()))
			m_sDefaultObjAction				= nullptr;
		inherited::shedule_Update		(DT);

		// While the actor is inside a vehicle normal movement updates are skipped,
		// but artefacts on the belt must keep affecting the actor.
		if (m_holder)
		{
			UpdateArtefactsOnBeltAndOutfit();
			UpdateWoundedSounds();
		}
		return;
	}

	inherited::shedule_Update	(DT);

	if (g_Alive())
	{
		if (m_hasLastStatPosition)
		{
			const float deltaMeters = Position().distance_to(m_lastStatPosition);
			if (deltaMeters > 0.0f && deltaMeters < maxActorStatDistanceStepMeters)
			{
				AddDistanceMeters(deltaMeters);
			}
		}
		m_lastStatPosition.set(Position());
		m_hasLastStatPosition = true;
	}
	else
	{
		m_hasLastStatPosition = false;
	}

	//эффектор включаемый при ходьбе
	if (!pCamBobbing)
	{
		pCamBobbing = new CEffectorBobbing();
		Cameras().AddCamEffector(pCamBobbing);
	}

	pCamBobbing->SetState(CCameraRig::BobbingEnabled() ? 0 : mstate_real, conditions().IsLimping(), IsZoomAimingMode());

	UpdateCameraIdleAnimation();

	UpdateWoundedSounds();
	
	if (!g_Alive())
	{
		UpdatePlayerView();
	}
	else if (!load_screen_renderer.IsActive())
	{
		GGamepadService->UpdateLEDByHP(GetfHealth());
	}

//	UpdateSleep									();

	//для свойст артефактов, находящихся на поясе
	UpdateArtefactsOnBeltAndOutfit				();
	m_pPhysics_support->in_shedule_Update		(DT);
}

#include "debug_renderer.h"
void CActor::renderable_Render()
{
	VERIFY(_valid(XFORM()));

	const CCar* Car = fabsf(m_vehicle_visual_rotation) > EPS_L ? GetCar() : nullptr;
	const bool Turned = Car && IsMyCamera() && Car->HasFirstCam() && !Car->IsGunnerActive();
	Fmatrix EscapeRotation = Fidentity;
	if (Turned)
	{
		EscapeRotation.rotateY(m_vehicle_visual_rotation);
	}
	// Turn the spine around the current seat's local up axis. On the driver
	// seat this also keeps the shoulders aligned with the separate hands.
	IKinematics* Model = PKinematics(Visual());
	const u16 Torso = Turned ? m_spine : BI_NONE;
	const bool TorsoTurned = Model && Model->SetRenderSubtreeTransform(Torso, EscapeRotation);
	const bool TurnWholeModel = Turned && !TorsoTurned;
	const Fmatrix SavedXform = XFORM();
	if (TurnWholeModel)
	{
		XFORM().mulB_43(EscapeRotation);
	}

	inherited::renderable_Render();

	if (TurnWholeModel)
	{
		XFORM().set(SavedXform);
	}

	// CInventoryOwner::renderable_Render() draws the active item and the
	// strapped-back weapons manually, bypassing their visibility flags. While
	// the actor occupies a vehicle holder, the car camera must not show any of
	// those inventory visuals.
	if (m_holder == nullptr)
	{
		CInventoryOwner::renderable_Render();
	}
	else if (CCar* Car = m_holder->cast_car())
	{
		// The only world weapon allowed in a car is the drawn personal weapon
		// in the third-person views. The strapped slots stay hidden so the seat
		// pose is not covered.
		if (Car->PersonalWeaponPoseWanted() && !Car->HUDView())
		{
			if (PIItem ActiveItem = inventory().ActiveItem())
			{
				ActiveItem->renderable_Render();
			}
		}
	}

	VERIFY(_valid(XFORM()));
}

namespace
{
float PdaFontXScale()
{
	const float uiKx = UI().get_current_kx();
	if (uiKx <= EPS_S)
	{
		return 1.f;
	}

	const float xScale = CHudPdaAnimator::GetPDAScreen_kx() / uiKx;
	return std::clamp(xScale, 0.5f, 2.0f);
}
} // namespace

void CActor::RenderItemUI()
{
	CHudPdaAnimator* pdaAnimator = HudAnimator()->PdaAnimator();
	if (pdaAnimator != nullptr && pdaAnimator->IsActive())
	{
		CFontScaleScope fontScale(PdaFontXScale());

		if (CurrentGameUI() == nullptr)
		{
			return;
		}

		CUIPdaWnd* PdaMenu = CurrentGameUI()->PdaMenu();
		CUIDialogWnd* TopInputReceiver = CurrentGameUI()->TopInputReceiver();
		CUIPdaSpot* PdaSpot = PdaMenu->GetActiveUserSpotWnd();
		CUICursor* cursor = &UI().GetUICursor();

		if (cursor)
		{
			static bool need_reset;

			if (pdaAnimator->IsActive() && (PdaMenu == TopInputReceiver || PdaSpot && PdaSpot == TopInputReceiver))
			{
				if (need_reset)
				{
					need_reset = false;
					if (PdaSpot && PdaSpot == TopInputReceiver)
					{
						PdaSpot->ResetCursor();
					}
					else
					{
						PdaMenu->ResetCursor();
					}
				}

				Fvector2 cursor_pos = cursor->GetCursorPosition();
				cursor->SetUICursorPosition(cursor_pos);
				Fvector2 cursor_pos_dif;
				cursor_pos_dif.set(cursor_pos);
				cursor_pos_dif.sub(PdaMenu->last_cursor_pos);
				if (PdaSpot && PdaSpot == TopInputReceiver)
				{
					PdaSpot->last_cursor_pos.set(cursor_pos);
				}
				else
				{
					PdaMenu->last_cursor_pos.set(cursor_pos);
				}
				pdaAnimator->MouseMovement(cursor_pos_dif.x, cursor_pos_dif.y);
			}
			else
				need_reset = true;
		}

		if (PdaMenu->IsShown())
		{
			PdaMenu->Draw();
		}
		if (PdaSpot && PdaSpot->IsShown())
		{
			PdaSpot->Draw();
		}
		CUISequencer* tutorial = Level().Flow.Tutorial;
		if (tutorial && tutorial->Need3DRender())
		{
			tutorial->OnRender();
		}
		if (PdaMenu == TopInputReceiver || (PdaSpot && PdaSpot == TopInputReceiver) || (tutorial && tutorial->Need3DRender()))
		{
			GetUICursor().OnRender();
		}
	}
	else
	{
		RenderScopeUI();
	}
}

void CActor::RenderScopeUI()
{
	if (CInventoryItem* Item = inventory().ActiveItem())
	{
		if (CWeapon* Weapon = Item->cast_weapon())
		{
			Weapon->RenderScopeUI();
		}
	}
}

bool CActor::renderable_ShadowGenerate	() 
{
	if(m_holder)
		return false;
	
	return inherited::renderable_ShadowGenerate();
}

void CActor::g_PerformDrop()
{
	b_DropActivated	= false;

	if (PIItem pItem = inventory().ActiveItem())
	{
		if (pItem->IsQuestItem())
		{
			return;
		}

		const u16 activeSlot = inventory().GetActiveSlot();
		// PISTOL_SLOT_NEW is persistent in [inventory] so slot gear is not lost by accident; still allow kDROP (G) for weapons.
		if (inventory().SlotIsPersistent(activeSlot) && activeSlot != PISTOL_SLOT_NEW)
		{
			return;
		}

		pItem->SetDropManual(true);
	}
}

bool CActor::use_default_throw_force()
{
	if (!g_Alive())
		return false;
	
	return true;
}

float CActor::missile_throw_force()
{
	return 0.f;
}

#ifdef DEBUG
extern	bool	g_ShowAnimationInfo		;
#endif // DEBUG
// HUD

bool CActor::IsUsingCarTurret() const
{
	const CCar* Car = GetCar();
	return Car && Car->AnyTurretActive();
}

bool CActor::HasVehicleHudAnimation() const
{
	// Keep the steering hands until the animator actually takes over the HUD.
	auto* Manager = HudAnimator();
	return Manager && Manager->HasVisibleAnimator();
}

void CActor::OnHUDDraw(CCustomHUD* Z)
{
	R_ASSERT(IsFocused());

	// Do not draw the previous weapon's hide animation over the steering hands.
	const CCar* Car = GetCar();
	if ((!Car || Car->HasPersonalWeaponHud() || HasVehicleHudAnimation()) && !((mstate_real & mcLookout) && !IsGameTypeSingleCompatible()))
		g_player_hud->render_hud();

	if (CGameObject* pGameObject = Holder() != nullptr ? Holder()->cast_game_object() : nullptr)
	{
		pGameObject->OnHUDDraw(Z);
	}
#if 0//ndef NDEBUG
	if (Level().CurrentControlEntity() == this && g_ShowAnimationInfo)
	{
		string128 buf;
		UI().Font().pFontStat->SetColor	(0xffffffff);
		UI().Font().pFontStat->OutSet		(170,530);
		UI().Font().pFontStat->OutNext	("Position:      [%3.2f, %3.2f, %3.2f]",VPUSH(Position()));
		UI().Font().pFontStat->OutNext	("Velocity:      [%3.2f, %3.2f, %3.2f]",VPUSH(m_PhysicMovementControl->GetVelocity()));
		UI().Font().pFontStat->OutNext	("Vel Magnitude: [%3.2f]",m_PhysicMovementControl->GetVelocityMagnitude());
		UI().Font().pFontStat->OutNext	("Vel Actual:    [%3.2f]",m_PhysicMovementControl->GetVelocityActual());
		switch (m_PhysicMovementControl->Environment())
		{
		case CPHMovementControl::peOnGround:	xr_strcpy(buf,"ground");			break;
		case CPHMovementControl::peInAir:		xr_strcpy(buf,"air");				break;
		case CPHMovementControl::peAtWall:		xr_strcpy(buf,"wall");				break;
		}
		UI().Font().pFontStat->OutNext	(buf);

		if (IReceived != 0)
		{
			float Size = 0;
			Size = UI().Font().pFontStat->GetSize();
			UI().Font().pFontStat->SetSize(Size*2);
			UI().Font().pFontStat->SetColor	(0xffff0000);
			UI().Font().pFontStat->OutNext ("Input :		[%3.2f]", ICoincidenced/IReceived * 100.0f);
			UI().Font().pFontStat->SetSize(Size);
		};
	};
#endif
}

void CActor::RenderIndicator(Fvector dpos, float r1, float r2, const ui_shader &IndShader)
{
	if (!g_Alive())
	{
		return;
	}

	UIRender->StartPrimitive(4, IUIRender::ptTriStrip, IUIRender::pttLIT);

	CBoneInstance& BI = PKinematics(Visual())->LL_GetBoneInstance(u16(m_head));
	Fmatrix M;
	PKinematics(Visual())->CalculateBones();
	M.mul						(XFORM(),BI.mTransform);

	Fvector pos = M.c; pos.add(dpos);
	const Fvector& T        = Device.vCameraTop;
	const Fvector& R        = Device.vCameraRight;
	Fvector Vr, Vt;
	Vr.x            = R.x*r1;
	Vr.y            = R.y*r1;
	Vr.z            = R.z*r1;
	Vt.x            = T.x*r2;
	Vt.y            = T.y*r2;
	Vt.z            = T.z*r2;

	Fvector         a,b,c,d;
	a.sub           (Vt,Vr);
	b.add           (Vt,Vr);
	c.invert        (a);
	d.invert        (b);

	UIRender->PushPoint(d.x+pos.x,d.y+pos.y,d.z+pos.z, 0xffffffff, 0.f,1.f);
	UIRender->PushPoint(a.x+pos.x,a.y+pos.y,a.z+pos.z, 0xffffffff, 0.f,0.f);
	UIRender->PushPoint(c.x+pos.x,c.y+pos.y,c.z+pos.z, 0xffffffff, 1.f,1.f);
	UIRender->PushPoint(b.x+pos.x,b.y+pos.y,b.z+pos.z, 0xffffffff, 1.f,0.f);

	UIRender->CacheSetXformWorld(Fidentity);
	UIRender->SetShader(*IndShader);
	UIRender->FlushPrimitive();
};

static float mid_size = 0.097f;
static float fontsize = 15.0f;
static float upsize	= 0.33f;
void CActor::RenderText(const char* Text, Fvector dpos, float* pdup, u32 color)
{
	if (!g_Alive())
	{
		return;
	}
	
	CBoneInstance& BI = PKinematics(Visual())->LL_GetBoneInstance(u16(m_head));
	Fmatrix M;
	PKinematics(Visual())->CalculateBones	();
	M.mul						(XFORM(),BI.mTransform);
	//------------------------------------------------
	Fvector v0, v1;
	v0.set(M.c); v1.set(M.c);
	Fvector T        = Device.vCameraTop;
	v1.add(T);

	Fvector v0r, v1r;
	Device.mFullTransform.transform(v0r,v0);
	Device.mFullTransform.transform(v1r,v1);
	float size = v1r.distance_to(v0r);
	CGameFont* pFont = UI().Font().GetFont(ARIAL14_FONT_NAME);
	if (!pFont) return;
//	float OldFontSize = pFont->GetHeight	();	
	float delta_up = 0.0f;
	if (size < mid_size) delta_up = upsize;
	else delta_up = upsize*(mid_size/size);
	dpos.y += delta_up;
	if (size > mid_size) size = mid_size;
//	float NewFontSize = size/mid_size * fontsize;
	//------------------------------------------------
	M.c.y += dpos.y;

	Fvector4 v_res;	
	Device.mFullTransform.transform(v_res,M.c);

	if (v_res.z < 0 || v_res.w < 0)	return;
	if (v_res.x < -1.f || v_res.x > 1.f || v_res.y<-1.f || v_res.y>1.f) return;

	float x = (1.f + v_res.x)/2.f * (Device.TargetWidth);
	float y = (1.f - v_res.y)/2.f * (Device.TargetHeight);

	pFont->SetAligment	(CGameFont::alCenter);
	pFont->SetColor		(color);
//	pFont->SetHeight	(NewFontSize);
	pFont->Out			(x,y,Text);
	//-------------------------------------------------
//	pFont->SetHeight(OldFontSize);
	*pdup = delta_up;
};

void CActor::SetPhPosition(const Fmatrix &transform)
{
	if(!m_pPhysicsShell){ 
		character_physics_support()->movement()->SetPosition(transform.c);
	}
	//else m_phSkeleton->S
}

void CActor::ForceTransform(const Fmatrix& m)
{
	//if( !g_Alive() )
	//			return;
	//VERIFY(_valid(m));
	//XFORM().set( m );
	//if( character_physics_support()->movement()->CharacterExist() )
	//		character_physics_support()->movement()->EnableCharacter();
	//character_physics_support()->set_movement_position( m.c );
	//character_physics_support()->movement()->SetVelocity( 0, 0, 0 );

	character_physics_support()->ForceTransform( m );
	const float block_damage_time_seconds = 2.f;
	if(!IsGameTypeSingle())
		character_physics_support()->movement()->BlockDamageSet( u64( block_damage_time_seconds/fixed_step ) );
}

float CActor::Radius()const
{ 
	float R		= inherited::Radius();
	CWeapon* W	= inventory().ActiveItem() ? inventory().ActiveItem()->cast_weapon() : nullptr;
	if (W) R	+= W->Radius();
	//	if (HUDview()) R *= 1.f/psHUD_FOV;
	return R;
}

bool		CActor::use_bolts				() const
{
	if (!IsGameTypeSingleCompatible()) return false;
	return CInventoryOwner::use_bolts();
};

int		g_iCorpseRemove = 1;

bool  CActor::NeedToDestroyObject() const
{
	if(IsGameTypeSingle())
	{
		return false;
	}
	else 
	{
		if (g_Alive()) return false;
		if (g_iCorpseRemove == -1) return false;
		if (g_iCorpseRemove == 0 && m_bAllowDeathRemove) return true;
		if(TimePassedAfterDeath()>m_dwBodyRemoveTime && m_bAllowDeathRemove)
			return true;
		else
			return false;
	}
}

ALife::_TIME_ID	 CActor::TimePassedAfterDeath()	const
{
	if(!g_Alive())
		return Level().timeServer() - GetLevelDeathTime();
	else
		return 0;
}


void CActor::OnItemTakeFromGround(CInventoryItem* inventory_item)
{
	if (CArtefact* art = inventory_item->cast_artefact())
	{
		static xr_vector<ISpatialShared> R;
		R.clear();
		R.reserve(64);

		g_SpatialSpace->q_sphere(R, 0, ESPATIAL_TYPE::ANOMALY_ZONE, Actor()->Position(), 160);

		for (ISpatialShared& spatial : R)
		{
			if (!spatial.get())
				continue;

			CObject* p_obj = spatial->dcast_CObject();
			if (p_obj == nullptr || p_obj->getDestroy())
				continue;

			CGameObject* p_go = p_obj->cast_game_object();
			if (p_go == nullptr)
				continue;

			if (CAnomalyZone* p_az = p_go->cast_anomaly_zone())
            {
			    p_az->OnActorTakeArtefact(160.f, art, Actor()->Position());
			}
		}
	}
}

void CActor::OnItemTake(CInventoryItem *inventory_item)
{
	if (inventory_item->m_last_dropped_owner_id == u16(-1))
	{
		OnItemTakeFromGround(inventory_item);
	}
	CInventoryOwner::OnItemTake(inventory_item);
	EncyclopediaCatalog::OnItemTake(inventory_item->object().cNameSect().c_str());
	if (OnClient()) return;
}

void CActor::OnItemDrop(CInventoryItem *inventory_item, bool just_before_destroy)
{
	CInventoryOwner::OnItemDrop(inventory_item, just_before_destroy);

	static const bool TorchOnlyOutfit = EngineExternal()[EEngineExternalGame::EnableTorchOnlyInOutfit];

	CCustomOutfit* outfit = inventory_item->cast_outfit();
	if (outfit && inventory_item->m_ItemCurrPlace.type == eItemPlaceSlot)
	{
		outfit->ApplySkinModel(this, false, false);

		if (GetNightVisionEffector() && GetNightVisionEffector()->GetStatus() && !outfit->IsHelmetAvailable())
		{
			GetNightVisionEffector()->SwitchNightVision(false);
		}

		if (TorchOnlyOutfit && !outfit->IsHelmetAvailable())
		{
			CTorch* pTorch = static_cast<CTorch*>(inventory().ItemFromSlot(TORCH_SLOT));
			if (pTorch != nullptr)
			{
				pTorch->Switch(false);
			}
		}
	}

	CHelmet* helmet = inventory_item->cast_helmet();
	if (helmet && inventory_item->m_ItemCurrPlace.type == eItemPlaceSlot)
		{
			if (GetNightVisionEffector() && GetNightVisionEffector()->GetStatus())
			{
				GetNightVisionEffector()->SwitchNightVision(false);
		}

		if (TorchOnlyOutfit)
		{
			CTorch* pTorch = static_cast<CTorch*>(inventory().ItemFromSlot(TORCH_SLOT));
			if (pTorch != nullptr)
			{
				pTorch->Switch(false);
			}
		}
	}

	CWeapon* weapon	= inventory_item->cast_weapon();
	if(weapon && inventory_item->m_ItemCurrPlace.type==eItemPlaceSlot)
	{
			weapon->OnZoomOut();
	}

	if (CNVG* nvg = smart_cast<CNVG*>(inventory_item))
	{
		nvg->OnItemDrop();
	}

	// Pavel: при продаже в МП граната удаляется у игрока
	// И после этого нельзя достать новую
	// Поэтому закомментировал проверку на just_before_destroy
	if(		//!just_before_destroy && 
			inventory_item &&
			inventory_item->BaseSlot()==GRENADE_SLOT && 
			nullptr==inventory().ItemFromSlot(GRENADE_SLOT) )
	{
		PIItem grenade =  inventory().SameSlot(GRENADE_SLOT, inventory_item, true);
		
		if(grenade)
			inventory().Slot(GRENADE_SLOT, grenade, true, true);
	}

	CArtefact* artefact = inventory_item->cast_artefact();
	if (artefact && artefact->m_ItemCurrPlace.type == eItemPlaceBelt)
		MoveArtefactBelt(artefact, false);
}


void CActor::OnItemDropUpdate()
{
	CInventoryOwner::OnItemDropUpdate();

	for (const PIItem item : inventory().m_all)
	{
		if (!item->IsInvalid() && !attached(item))
		{
			attach(item);
		}
	}
}


void CActor::OnItemRuck		(CInventoryItem *inventory_item, const SInvItemPlace& previous_place)
{
	CInventoryOwner::OnItemRuck(inventory_item, previous_place);

	if (previous_place.type == eItemPlaceBelt)
	{
		if (CArtefact* artefact = inventory_item->cast_artefact())
		{
			MoveArtefactBelt(artefact, false);
		}
	}
}

void CActor::OnItemBelt		(CInventoryItem *inventory_item, const SInvItemPlace& previous_place)
{
	CInventoryOwner::OnItemBelt(inventory_item, previous_place);

	if (CArtefact* artefact = inventory_item->cast_artefact())
	{
		MoveArtefactBelt(artefact, true);
	}
}

void CActor::MoveArtefactBelt(const CArtefact* artefact, bool on_belt)
{
	VERIFY(artefact);

	//повесить артефакт на пояс
	if(on_belt)
	{
		VERIFY(m_ArtefactsOnBelt.end() == std::find(m_ArtefactsOnBelt.begin(), m_ArtefactsOnBelt.end(), artefact));
		m_ArtefactsOnBelt.push_back(artefact);
	}
	else
	{
		xr_vector<const CArtefact*>::iterator it = std::remove(m_ArtefactsOnBelt.begin(), m_ArtefactsOnBelt.end(), artefact);
		VERIFY(it != m_ArtefactsOnBelt.end());
		m_ArtefactsOnBelt.erase(it);
	}	
	if (CurrentGameUI() && CurrentGameUI()->UIMainIngameWnd && CurrentGameUI()->UIMainIngameWnd->m_artefactPanel && Level().CurrentViewEntity() && Level().CurrentViewEntity() == this)
		CurrentGameUI()->UIMainIngameWnd->m_artefactPanel->InitIcons(m_ArtefactsOnBelt);
}

#define ARTEFACTS_UPDATE_TIME 0.100f

void CActor::UpdateArtefactsOnBeltAndOutfit()
{
	static float update_time = 0;
	const static bool enableSleepiness = EngineExternal()[EEngineExternalGame::EnableSleepiness];

	float f_update_time = 0;

	if(update_time<ARTEFACTS_UPDATE_TIME)
	{
		update_time += conditions().fdelta_time();
		return;
	}
	else
	{
		f_update_time	= update_time;
		update_time		= 0.0f;
	}

	for (const PIItem item : inventory().m_belt)
	{
		if (CArtefact* artefact = item->cast_artefact())
		{
			float art_cond = artefact->GetCondition();
			conditions().ChangeBleeding((artefact->m_fBleedingRestoreSpeed * art_cond) * f_update_time);
			conditions().ChangeHealth((artefact->m_fHealthRestoreSpeed * art_cond) * f_update_time);
			conditions().ChangePower((artefact->m_fPowerRestoreSpeed * art_cond) * f_update_time);
			conditions().ChangeSatiety((artefact->m_fSatietyRestoreSpeed * art_cond) * f_update_time);
			conditions().ChangeThirst((artefact->m_fThirstRestoreSpeed * art_cond) * f_update_time);
			if (enableSleepiness)
			{
				conditions().ChangeSleepiness((artefact->m_fSleepinessRestoreSpeed * art_cond) * f_update_time);
			}

			if ((artefact->m_fRadiationRestoreSpeed * art_cond) > 0.0f)
			{
				float val = (artefact->m_fRadiationRestoreSpeed * art_cond) - conditions().GetBoostRadiationImmunity();
				clamp(val, 0.0f, val);
				conditions().ChangeRadiation(val * f_update_time);
			}
			else
			{
				conditions().ChangeRadiation((artefact->m_fRadiationRestoreSpeed * art_cond) * f_update_time);
			}
		}
	}

	if (CCustomOutfit* outfit = GetOutfit())
	{
		conditions().ChangeBleeding		(outfit->m_fBleedingRestoreSpeed  * f_update_time);
		conditions().ChangeHealth		(outfit->m_fHealthRestoreSpeed    * f_update_time);
		conditions().ChangePower		(outfit->m_fPowerRestoreSpeed     * f_update_time);
		conditions().ChangeSatiety		(outfit->m_fSatietyRestoreSpeed   * f_update_time);
		conditions().ChangeThirst		(outfit->m_fThirstRestoreSpeed   * f_update_time);
		conditions().ChangeRadiation	(outfit->m_fRadiationRestoreSpeed * f_update_time);
	}

	if (CHelmet* helmet = GetHelmet())
	{
		conditions().ChangeBleeding		(helmet->m_fBleedingRestoreSpeed  * f_update_time);
		conditions().ChangeHealth		(helmet->m_fHealthRestoreSpeed    * f_update_time);
		conditions().ChangePower		(helmet->m_fPowerRestoreSpeed     * f_update_time);
		conditions().ChangeSatiety		(helmet->m_fSatietyRestoreSpeed   * f_update_time);
		conditions().ChangeThirst		(helmet->m_fThirstRestoreSpeed   * f_update_time);
		conditions().ChangeRadiation	(helmet->m_fRadiationRestoreSpeed * f_update_time);
	}
}

float CActor::HitArtefactsOnBelt(float hit_power, ALife::EHitType hit_type)
{
	float sum = 0.0f;

	for (const PIItem item : inventory().m_belt)
	{
		if (CArtefact* artefact = item->cast_artefact())
		{
			sum += (artefact->ArtefactDesc().m_ArtefactHitImmunities.AffectHit(1.0f, hit_type) * artefact->GetCondition());
		}
	}

	if (sum == 0.0f)
		return hit_power;

	clamp(sum, -0.99f, 0.99f);

	if (sum > 0.0f)
	{
		sum = 1.5f * pow(0.9f, (4.0f / sum));
		hit_power = hit_power * (1.0f - sum);
		return hit_power;
	}
	else
	{
		sum = 1.5f * pow(0.9f, (4.0f / (-1.0f * sum)));
		hit_power = hit_power * (1.0f + sum);
		return hit_power;
	}
}

float CActor::HitArtefactsOnBeltLegacy(float hit_power, ALife::EHitType hit_type)
{
	float res_hit_power_k = 1.0f;
	float _af_count = 0.0f;
	for (const PIItem item : inventory().m_belt)
	{
		if (CArtefact* artefact = item->cast_artefact())
		{
			res_hit_power_k += artefact->AffectHit(1.0f, hit_type);
			_af_count += 1.0f;
		}
	}

	res_hit_power_k -= _af_count;

	return res_hit_power_k * hit_power;
}

float CActor::GetProtection_ArtefactsOnBelt(ALife::EHitType hit_type)
{
	float sum = 0.0f;

	for (const PIItem item : inventory().m_belt)
	{
		if (CArtefact* artefact = item->cast_artefact())
		{
			sum += (artefact->ArtefactDesc().m_ArtefactHitImmunities.AffectHit(1.0f, hit_type) * artefact->GetCondition());
		}
	}

	return sum;
}

float CActor::GetArtefactEquipmentDurabilityModifier() const
{
	float modifier = 1.0f;

	for (const PIItem item : inventory().m_belt)
	{
		if (CArtefact* artefact = item->cast_artefact())
		{
			modifier += ((artefact->GetEquipmentDurabilityModifier() - 1.0f) * artefact->GetCondition());
		}
	}

	clamp(modifier, 0.0f, 10.0f);
	return modifier;
}

float CActor::GetArtefactInventoryWeightModifier() const
{
	float modifier = 1.0f;

	for (const PIItem item : inventory().m_belt)
	{
		if (CArtefact* artefact = item->cast_artefact())
		{
			modifier += ((artefact->GetInventoryWeightModifier() - 1.0f) * artefact->GetCondition());
		}
	}

	clamp(modifier, 0.0f, 10.0f);
	return modifier;
}

float CActor::GetArtefactJumpHeightModifier() const
{
	float modifier = 0.0f;

	for (const PIItem item : inventory().m_belt)
	{
		if (CArtefact* artefact = item->cast_artefact())
		{
			modifier += (artefact->GetJumpHeightModifier() * artefact->GetCondition());
		}
	}

	return modifier;
}

float CActor::GetArtefactMovementSpeedModifier() const
{
	float modifier = 0.0f;

	for (const PIItem item : inventory().m_belt)
	{
		if (CArtefact* artefact = item->cast_artefact())
		{
			modifier += (artefact->GetMovementSpeedModifier() * artefact->GetCondition());
		}
	}

	return modifier;
}

void	CActor::SetZoomRndSeed		(s32 Seed)
{
	if (0 != Seed) m_ZoomRndSeed = Seed;
	else m_ZoomRndSeed = s32(Level().timeServer_Async());
};

void	CActor::SetShotRndSeed		(s32 Seed)
{
	if (0 != Seed) m_ShotRndSeed = Seed;
	else m_ShotRndSeed = s32(Level().timeServer_Async());
};

void CActor::spawn_supplies			()
{
	inherited::spawn_supplies		();
	CInventoryOwner::spawn_supplies	();
}


void CActor::AnimTorsoPlayCallBack(CBlend* B)
{
	CActor* actor		= (CActor*)B->CallbackParam;
	actor->m_bAnimTorsoPlayed = false;
}



void CActor::UpdateMotionIcon(u32 mstate_rl)
{
	if (g_dedicated_server)
		return;

	if (!CurrentGameUI() || !CurrentGameUI()->UIMainIngameWnd)
		return;	// no game UI (HUD-less session)

	CUIMotionIcon*	motion_icon=CurrentGameUI()->UIMainIngameWnd->MotionIcon();
	if(mstate_rl&mcClimb)
	{
		motion_icon->ShowState(CUIMotionIcon::stClimb);
	}
	else
	{
		if(mstate_rl&mcCrouch)
		{
			if (!isActorAccelerated(mstate_rl, IsZoomAimingMode()))
				motion_icon->ShowState(CUIMotionIcon::stCreep);
			else
				motion_icon->ShowState(CUIMotionIcon::stCrouch);
		}
		else
		if(mstate_rl&mcSprint)
				motion_icon->ShowState(CUIMotionIcon::stSprint);
		else
		if(mstate_rl&mcAnyMove && isActorAccelerated(mstate_rl, IsZoomAimingMode()))
			motion_icon->ShowState(CUIMotionIcon::stRun);
		else
			motion_icon->ShowState(CUIMotionIcon::stNormal);
	}
}

CPHDestroyable*	CActor::ph_destroyable()
{
	return smart_cast<CPHDestroyable*>(character_physics_support());
}

CEntityConditionSimple *CActor::create_entity_condition(CEntityConditionSimple* ec)
{
	if(!ec)
	{
		m_entity_condition = new CActorCondition(this);
	}
	else
	{
		m_entity_condition = smart_cast<CActorCondition*>(ec);
	}
	
	return inherited::create_entity_condition(m_entity_condition);
}

DLL_Pure *CActor::_construct			()
{
	m_pPhysics_support				=	new CCharacterPhysicsSupport(CCharacterPhysicsSupport::etActor,this);
	CEntityAlive::_construct		();
	CInventoryOwner::_construct		();
	CStepManager::_construct		();
	
	return							(this);
}

bool CActor::use_center_to_aim			() const
{
	return							(!!(mstate_real&mcCrouch));
}

bool CActor::can_attach(const CInventoryItem* inventory_item) const
{
	PIItem inv_item = const_cast<PIItem>(inventory_item);
	const CAttachableItem* item = inv_item != nullptr ? inv_item->cast_attachable_item() : nullptr;
	if (!item || !item->can_be_attached())
		return false;

	//можно ли присоединять объекты такого типа
	if (m_attach_item_sections.end() == std::find(m_attach_item_sections.begin(), m_attach_item_sections.end(), inventory_item->object().cNameSect()))
	{
		return false;
	}

	//если уже есть присоединненый объет такого типа 
	if (attached(inventory_item->object().cNameSect()))
	{
		return false;
	}

	return true;
}

void CActor::OnDifficultyChanged	()
{
	// immunities
	VERIFY(g_SingleGameDifficulty>=egdNovice && g_SingleGameDifficulty<=egdMaster); 
	const char* diff_name				= get_token_name(difficulty_type_token, g_SingleGameDifficulty);
	string128						tmp;
	xr_strconcat(tmp,"actor_immunities_",diff_name);
	conditions().LoadImmunities		(tmp,pSettings);
	// hit probability
	xr_strconcat(tmp,"hit_probability_",diff_name);
	m_hit_probability				= pSettings->r_float(*cNameSect(),tmp);
	// two hits death parameters
	xr_strconcat(tmp,"actor_thd_",diff_name);
	conditions().LoadTwoHitsDeathParams(tmp);
}

CVisualMemoryManager	*CActor::visual_memory	() const
{
	return							(&memory().visual());
}

float		CActor::GetMass				()
{
	return g_Alive()?character_physics_support()->movement()->GetMass():m_pPhysicsShell?m_pPhysicsShell->getMass():0; 
}

bool CActor::is_on_ground()
{
	return (character_physics_support()->movement()->Environment() != CPHMovementControl::peInAir);
}


bool CActor::is_ai_obstacle				() const
{
	return							(false);//true);
}

float CActor::GetRestoreSpeed( ALife::EConditionRestoreType const& type )
{
	float res = 0.0f;
	switch ( type )
	{
	case ALife::eHealthRestoreSpeed:
	{
		res = conditions().change_v().m_fV_HealthRestore;
		res += conditions().V_SatietyHealth() * ( (conditions().GetSatiety() > 0.0f) ? 1.0f : -1.0f );
		res += conditions().V_ThirstHealth() * ( (conditions().GetThirst() > 0.0f) ? 1.0f : -1.0f );

		for (const PIItem item : inventory().m_belt)
		{
			if (CArtefact* artefact = item->cast_artefact())
			{
				res += (artefact->m_fHealthRestoreSpeed * artefact->GetCondition());
			}
		}

		if (CCustomOutfit* outfit = GetOutfit())
		{
			res += outfit->m_fHealthRestoreSpeed;
		}

		if (CHelmet* helmet = GetHelmet())
		{
			res += helmet->m_fHealthRestoreSpeed;
		}
		break;
	}
	case ALife::eRadiationRestoreSpeed:
	{	
		for (const PIItem item : inventory().m_belt)
		{
			if (CArtefact* artefact = item->cast_artefact())
			{
				res += (artefact->m_fRadiationRestoreSpeed * artefact->GetCondition());
			}
		}

		if (CCustomOutfit* outfit = GetOutfit())
		{
			res += outfit->m_fRadiationRestoreSpeed;
		}

		if (CHelmet* helmet = GetHelmet())
		{
			res += helmet->m_fRadiationRestoreSpeed;
		}
		break;
	}
	case ALife::eSatietyRestoreSpeed:
	{
		res = conditions().V_Satiety();

		for (const PIItem item : inventory().m_belt)
		{
			if (CArtefact* artefact = item->cast_artefact())
			{
				res += (artefact->m_fSatietyRestoreSpeed * artefact->GetCondition());
			}
		}

		if (CCustomOutfit* outfit = GetOutfit())
		{
			res += outfit->m_fSatietyRestoreSpeed;
		}

		if (CHelmet* helmet = GetHelmet())
		{
			res += helmet->m_fSatietyRestoreSpeed;
		}
		break;
	}
	case ALife::eThirstRestoreSpeed:
	{
		res = conditions().V_Thirst();

		for (const PIItem item : inventory().m_belt)
		{
			if (CArtefact* artefact = item->cast_artefact())
			{
				res += (artefact->m_fThirstRestoreSpeed * artefact->GetCondition());
			}
		}

		if (CCustomOutfit* outfit = GetOutfit())
		{
			res += outfit->m_fThirstRestoreSpeed;
		}

		if (CHelmet* helmet = GetHelmet())
		{
			res += helmet->m_fThirstRestoreSpeed;
		}
		break;
	}
	case ALife::ePowerRestoreSpeed:
	{
		res = conditions().GetSatietyPower();

		for (const PIItem item : inventory().m_belt)
		{
			if (CArtefact* artefact = item->cast_artefact())
			{
				res += (artefact->m_fPowerRestoreSpeed * artefact->GetCondition());
			}
		}

		CArmorBase* outfit = GetOutfit();
		CHelmet* helmet = GetHelmet();
		if (outfit)
		{
			res += outfit->m_fPowerRestoreSpeed;
			VERIFY(outfit->m_fPowerLoss!=0.0f);
			res /= outfit->m_fPowerLoss;
		}
		if (helmet)
		{
			res += helmet->m_fPowerRestoreSpeed;
			//VERIFY(helmet->m_fPowerLoss!=0.0f);
			//res /= helmet->m_fPowerLoss;
			// not sure if `/=` operation is correct here
		}
		if (!outfit && !helmet)
		{
			res /= 0.5f;
		}
		break;
	}
	case ALife::eBleedingRestoreSpeed:
	{
		res = conditions().change_v().m_fV_WoundIncarnation;
	
		for (const PIItem item : inventory().m_belt) 
		{
			if (CArtefact* artefact = item->cast_artefact())
			{
				res += (artefact->m_fBleedingRestoreSpeed * artefact->GetCondition());
			}
		}

		if (CCustomOutfit* outfit = GetOutfit())
		{
			res += outfit->m_fBleedingRestoreSpeed;
		}

		if (CHelmet* helmet = GetHelmet())
		{
			res += helmet->m_fBleedingRestoreSpeed;
		}
		break;
	}
	}//switch

	return res;
}


void CActor::On_SetEntity()
{
	CCustomOutfit* pOutfit = GetOutfit();
	if (!pOutfit)
	{
		//g_player_hud->load_default();
		// HUD-less (sandbox/viewer) sessions have no global player HUD.
		if (g_player_hud != nullptr)
			g_player_hud->m_need_reload = false;
	}
	else
		pOutfit->ApplySkinModel(this, true, true);
}

bool CActor::unlimited_ammo()
{
	return !!psActorFlags.test(AF_UNLIMITED_AMMO);
}

CCustomDevice* CActor::GetDevice(bool in_slot)
{
	if (in_slot)
	{
		PIItem device_item = inventory().ItemFromSlot(DEVICE_SLOT);
		return device_item != nullptr ? device_item->cast_custom_device() : nullptr;
	}
	else
	{
		if (g_player_hud != nullptr && g_player_hud->attached_item(1) != nullptr)
		{
			attachable_hud_item* i1 = g_player_hud->attached_item(1);
			return i1->m_parent_hud_item != nullptr ? i1->m_parent_hud_item->cast_custom_device() : nullptr;
		}
	}

	return nullptr;
}

bool CActor::infinite_fire()
{
	return !!psActorFlags.test(AF_INFINITE_FIRE);
}

float CActor::GetHandJitterScale(CHudItem* itm) const
{
	u32 restore_time = itm->GetCurJitterParams().stop_time;

	if (ControlledTimeRemains > 0 || IsControllerPreparing() || (_jitter_time_remains > restore_time))
	{
		return 1.0f;
	}
	else if (_jitter_time_remains == 0)
	{
		return 0.0f;
	}
	else
	{
		return _jitter_time_remains / restore_time;
	}
}

float CActor::GetNoclipSpeedScale() const
{
	return this->m_fNoclipSpeedScale;
}

void CActor::SetNoclipSpeedScale(float scale)
{
	m_fNoclipSpeedScale += scale;
	clamp(m_fNoclipSpeedScale, 1.0f, 1000.0f);
}

void CActor::SetBestEnemy(CScriptGameObject* enemy)
{
	m_pBestEnemy = enemy;
}

void CActor::SetActorThirst(const float value)
{
	conditions().SetActorThirst(value);
}

void CActor::SetActorSatiety(const float value) 
{ 
	conditions().SetActorSatiety(value);
}

void CActor::SetActorSleepiness(const float value)
{ 
	conditions().SetActorSleepiness(value);
}

void CActor::SetActorHealth(const float value)
{
	conditions().SetHealth(value);
}

void CActor::SetActorPower(const float value)
{ 
	conditions().SetPower(value);
}

void CActor::SetActorRadiation(const float value)
{ 
	conditions().SetActorRadiation(value);
}

void CActor::SetActorPsyHealth(const float value)
{ 
	conditions().SetActorPsyHealth(value);
}

void CActor::SetActorMorale(const float value)
{ 
	conditions().SetActorMorale(value);
}

CScriptGameObject* CActor::GetBestEnemy()
{
	return m_pBestEnemy;
}

void CScriptGameObject::SetCharacterMaxWeight(float value)
{
	if (CInventoryOwner* pInventoryOwner = object().cast_inventory_owner())
		pInventoryOwner->inventory().SetMaxWeight(value);
	else
		Msg("! SetCharacterMaxWeight(...): pInventoryOwner is nullptr!");
}

bool CActor::IsActorBurning()
{
	float burn_amount = conditions().BleedingSpeed(1 << ALife::EHitType::eHitTypeBurn);

	return burn_amount > 0.0f;
}

float CActor::GetMaterialBurnRestoreSpeed(const char* mtl)
{
	for (const char* material_name : m_burn_restore_materials)
	{
		if (!xr_strcmp(material_name, mtl))
		{
			return m_burn_restore_material_speed;
		}
	}
	return 0.f;
}

#include "ai/monsters/controller/controller.h"
#include "WeaponBinoculars.h"

void CActor::AddActiveController(CController* monster_controller)
{
	if (ActiveControllers.empty() && m_bIsControllerSuicideSchemeStart)
	{
		luabind::functor<void> funct;
		if (ai().script_engine().functor(m_sControllerSuicideSchemeStart, funct))
		{
			funct("", monster_controller->ID());
		}
	}

	ActiveControllers.push_back(monster_controller);

	if (m_bIsControllerSuicideSelectedByController)
	{
		luabind::functor<void> funct;
		if (ai().script_engine().functor(m_sControllerSuicideSelectedByController, funct))
		{
			funct("", monster_controller->ID());
		}
	}
}

bool CActor::IsPsiBlocked() const
{
	return conditions().GetCurBoosterInfluences()[eBoostTelepaticProtection].fBoostTime > 0.0f;
}

bool CActor::IsControllerPreparing() const
{
	if (IsPsiBlocked() && !PsiBlockFailed)
	{
		return false;
	}

	return Device.GetTimeDeltaSafe(ControllerPreparingStartTime) < ControllerPrepareTime + 1000.0f;
}

bool CActor::CanUseItemForSuicide(CHudItem* item)
{
	if (!item)
	{
		return false;
	}

	if (item->HudDesc().ProhibitSuicide)
	{
		return false;
	}

	if (item->WpnCanShoot())
	{
		CWeapon* SuicideWeapon = item->cast_weapon();
		if (SuicideWeapon->IsGrenadeMode())
		{
			bool CanSwitchGL = SuicideWeapon->ControllerCanSwitchGL;
			bool CanShootGL = SuicideWeapon->ControllerCanShootGL;

			if (SuicideWeapon->GetCurrentElapsed(true) > 0)
			{
				return CanSwitchGL || CanShootGL;
			}
			else if (SuicideWeapon->GetCurrentElapsed(false) + SuicideWeapon->GetAmmoChamberElapsed() > 0)
			{
				return CanSwitchGL;
			}
			else
			{
				return false;
			}
		}

		return SuicideWeapon->GetAmmoElapsed() + SuicideWeapon->GetAmmoChamberElapsed() > 0 && !SuicideWeapon->IsMisfire() && SuicideWeapon->GetNextState() != CWeapon::eReload;
	}

	return item->cast_weapon_knife() || item->cast_grenade();
}

bool CActor::IsControllerSeeActor(CController* monster_controller)
{
	return monster_controller->m_psy_hit->see_enemy(this) || DistToSelectedContr(monster_controller) <= 2.0f;
}

float CActor::DistToSelectedContr(CController* controller)
{
	return controller->Position().distance_to(Position());
}

float CActor::DistToContr()
{
	float result = 1000.0f;

	for (const auto& Contr : ActiveControllers)
	{
		const float dist = DistToSelectedContr(Contr);

		if (dist < result)
		{
			result = dist;
		}
	}

	return result;
}

void CActor::UpdateSuicide(u32 dt)
{
	if (!g_Alive())
	{
		ResetActorControl();
		return;
	}

	CHudItem* SuicideItem = inventory().ActiveItem() ? inventory().ActiveItem()->cast_hud_item() : nullptr;
	CWeapon* SuicideWeapon = SuicideItem ? SuicideItem->cast_weapon() : nullptr;

	u32 LastContrTime = ControlledTimeRemains;
	ControlledTimeRemains = (ControlledTimeRemains > dt) ? (ControlledTimeRemains - dt) : 0;

	if (ControlledTimeRemains == 0 && LastShotDoneTime == 0 && !DeathActionStarted)
	{
		if (inventory_disabled())
		{
			set_inventory_disabled(false);
			set_pda_disabled(false);
			set_use_disabled(false);
		}

		if (LastContrTime > 0)
		{
			SetHandsJitterTime(ActorShockedTime);
		}

		ResetActorControl();
	}
	else if (LastShotDoneTime > 0)
	{
		SetMovementState(eWishful, mcFwd, false);
		SetMovementState(eWishful, mcBack, false);
		SetMovementState(eWishful, mcLStrafe, false);
		SetMovementState(eWishful, mcRStrafe, false);

		if (!SuicideItem || SuicideWeapon && Device.GetTimeDeltaSafe(LastShotDoneTime, Device.dwTimeGlobal) > SuicideWeapon->SuicideDelay)
		{
			KillEntity(ID());
			LastShotDoneTime = 0;
		}
	}

	if (ControlledTimeRemains > 0)
	{
		if (CCustomDevice* Dev = GetDevice())
		{
			const u8 NextState = Dev->GetNextState();
			if (NextState != CCustomDevice::eHiding && NextState != CCustomDevice::eHidden)
			{
				Dev->SwitchState(CCustomDevice::eHiding);
			}
		}

		if (SuicideItem && (SuicideItem->WpnCanShoot() || SuicideItem->cast_weapon_binoculars()) && SuicideItem->IsZoomed())
		{
			SetActorKeyRepeatFlag(kfUNZOOM, true, true);
		}

		if (SuicideItem && SuicideItem->WpnCanShoot())
		{
			if (SuicideWeapon && SuicideWeapon->IsWorking() && LastShotDoneTime == 0 && SuicideWeapon->GetAmmoElapsed() + SuicideWeapon->GetAmmoChamberElapsed() <= 3)
			{
				SuicideWeapon->StopShooting();
			}
		}

		CGrenade* SuicideGrenade = SuicideItem ? SuicideItem->cast_grenade() : nullptr;

		if (SuicideGrenade)
		{
			PlanningSuicide = true;
			SuicideNow = false;

			if (SuicideGrenade->GetNextState() == CMissile::eReady)
			{
				SuicideGrenade->SwitchState(CMissile::eThrow);
				SuicideGrenade->PrepareGrenadeForSuicideThrow(SuicideGrenade->SuicideReadyForce);
				SuicideGrenade->Action(kWPN_ZOOM, CMD_STOP);
			}
			else if (SuicideGrenade->GetNextState() == CMissile::eThrowStart)
			{
				if (!SuicideGrenade->SuicideThrow)
				{
					SuicideGrenade->m_constpower = true;
					SuicideGrenade->m_throw = true;
				}
				else
				{
					SuicideGrenade->PrepareGrenadeForSuicideThrow(SuicideGrenade->SuicideReadyForce);
					SuicideGrenade->Action(kWPN_ZOOM, CMD_STOP);
				}
			}
			else if (DistToContr() > SuicideGrenade->ControllerGAttackMinDist &&
				(SuicideGrenade->GetState() == CHUDState::eIdle || SuicideGrenade->GetState() == CHUDState::eSprintStart || SuicideGrenade->GetState() == CHUDState::eSprintEnd))
			{
				SuicideGrenade->SwitchState(CMissile::eThrowStart);
			}
			else if (CanUseItemForSuicide(inventory().ItemFromSlot(KNIFE_SLOT) ? inventory().ItemFromSlot(KNIFE_SLOT)->cast_hud_item() : nullptr))
			{
				inventory().Activate(KNIFE_SLOT);
			}
			else
			{
				inventory().Activate(NO_ACTIVE_SLOT);
			}
		}
		else
		{
			PlanningSuicide = CanUseItemForSuicide(SuicideItem);
			if (!PlanningSuicide)
			{
				if (SuicideItem)
				{
					g_PerformDrop();
				}

				if (CanUseItemForSuicide(inventory().ItemFromSlot(KNIFE_SLOT) ? inventory().ItemFromSlot(KNIFE_SLOT)->cast_hud_item() : nullptr))
				{
					inventory().Activate(KNIFE_SLOT);
					PlanningSuicide = true;
					SuicideNow = false;
				}
				else
				{
					inventory().Activate(NO_ACTIVE_SLOT);
					SuicideNow = false;
				}
			}
		}
	}
}

bool CActor::CheckActorVisibilityForController()
{
	if (g_SingleGameDifficulty >= egdVeteran)
	{
		return true;
	}

	for (const auto& Contr : ActiveControllers)
	{
		if (IsControllerSeeActor(Contr))
		{
			return true;
		}
	}

	return false;
}

void CActor::OnSuicideAnimEnd()
{
	CWeapon* SuicideWeapon = inventory().ActiveItem() ? inventory().ActiveItem()->cast_weapon() : nullptr;

	if (!SuicideWeapon)
	{
		return;
	}

	if ((!IsPsiBlocked() || PsiBlockFailed) && (SuicideNow || PlanningSuicide) && CheckActorVisibilityForController())
	{
		DoSuicideShot();
	}
	else
	{
		SuicideNow = false;
		PlanningSuicide = false;
		NotifySuicideStopCallbackIfNeeded();
		ActiveControllers.clear();
		SuicideWeapon->SetWorking(false);
		SuicideWeapon->SwitchState(CWeapon::eSuicideStop);
		SetHandsJitterTime(ActorShockedTime);
	}
}

void CActor::DoSuicideShot()
{
	CWeapon* SuicideWeapon = inventory().ActiveItem() ? inventory().ActiveItem()->cast_weapon() : nullptr;

	if (!SuicideWeapon)
	{
		return;
	}

	if (LastShotDoneTime > 0)
	{
		return;
	}

	Level().InputDisabled = true;
	LastShotDoneTime = Device.dwTimeGlobal;
	DeathActionStarted = true;

	SuicideWeapon->SetWorking(true);
	SuicideWeapon->SwitchState(CWeapon::eFire);
	NotifySuicideShotCallbackIfNeeded();
}

void CActor::NotifySuicideStopCallbackIfNeeded()
{
	if (!ActiveControllers.empty() && m_bIsControllerStopSuicide)
	{
		luabind::functor<void> funct;
		if (ai().script_engine().functor(m_sControllerStopSuicide, funct))
		{
			funct("", 0);
		}
	}
}

void CActor::NotifySuicideShotCallbackIfNeeded()
{
	if (!ActiveControllers.empty() && m_bIsControllerSuicideShot)
	{
		luabind::functor<void> funct;
		if (ai().script_engine().functor(m_sControllerSuicideShot, funct))
		{
			funct("", 0);
		}
	}
}

void CActor::ResetActorControl()
{
	ActiveControllers.clear();
	ControlledTimeRemains = 0;
	SuicideNow = false;
	PlanningSuicide = false;
	LastShotDoneTime = 0;
	DeathActionStarted = false;
	ReturnInputAfterController();
}

void CActor::ChangeInputRotateAngle()
{
	static const float MIN_ANGLE = 70.0f / 180.0f * PI;
	static const float MAX_ANGLE = 290.0f / 180.0f * PI;

	InputCorrection.RotateAngle = Random.randF(0.0f, 1.0f) * (MAX_ANGLE - MIN_ANGLE) + MIN_ANGLE;
	InputCorrection.SenseScalerX = Random.randF(0.0f, 1.0f) * (ControllerMouseControl.MaxSenseScale - ControllerMouseControl.MinSenseScale) + ControllerMouseControl.MinSenseScale;
	InputCorrection.SenseScalerY = Random.randF(0.0f, 1.0f) * (ControllerMouseControl.MaxSenseScale - ControllerMouseControl.MinSenseScale) + ControllerMouseControl.MinSenseScale;
	InputCorrection.ReverseAxisY = Random.randF(0.0f, 1.0f) < 0.5f;
}

CActor::ControllerInputCorrectionParams CActor::GetCurrentControllerInputCorrectionParams()
{
	ControllerInputCorrectionParams Result = {};

	if (!IsPsiBlocked() && (PlanningSuicide || SuicideNow))
	{
		Result = InputCorrection;
		Result.Active = true;
	}
	else
	{
		Result.Active = false;
		Result.RotateAngle = 0.0f;
		Result.SenseScalerX = 1.0f;
		Result.SenseScalerY = 1.0f;
		Result.ReverseAxisY = false;
	}

	return Result;
}

CActor::ControllerInputRandomOffset CActor::GetControllerInputRandomOffset()
{
	ControllerInputRandomOffset Result = {};

	if (!IsPsiBlocked() && (ControlledTimeRemains > 0 || SuicideNow || PlanningSuicide || DeathActionStarted))
	{
		Result.OffsetX = floor(Random.randF(0.0f, 1.0f) * (ControllerMouseControl.MaxOffset - ControllerMouseControl.MinOffset) + ControllerMouseControl.MinOffset);
		Result.OffsetY = floor(Random.randF(0.0f, 1.0f) * (ControllerMouseControl.MaxOffset - ControllerMouseControl.MinOffset) + ControllerMouseControl.MinOffset);
	}
	else
	{
		Result.OffsetX = 0;
		Result.OffsetY = 0;
	}

	return Result;
}

void CActor::ReturnInputAfterController()
{
	if (Level().is_block_action(kWPN_1))
	{
		Level().unblock_action(kWPN_1);
	}

	if (Level().is_block_action(kWPN_2))
	{
		Level().unblock_action(kWPN_2);
	}

	if (Level().is_block_action(kWPN_3))
	{
		Level().unblock_action(kWPN_3);
	}

	if (Level().is_block_action(kWPN_4))
	{
		Level().unblock_action(kWPN_4);
	}

	if (Level().is_block_action(kWPN_5))
	{
		Level().unblock_action(kWPN_5);
	}

	if (Level().is_block_action(kWPN_6))
	{
		Level().unblock_action(kWPN_6);
	}

	if (Level().is_block_action(kWPN_7))
	{
		Level().unblock_action(kWPN_7);
	}

	if (Level().is_block_action(kDROP))
	{
		Level().unblock_action(kDROP);
	}

	if (Level().is_block_action(kUSE))
	{
		Level().unblock_action(kUSE);
	}

	if (Level().is_block_action(kQUICK_USE_1))
	{
		Level().unblock_action(kQUICK_USE_1);
	}

	if (Level().is_block_action(kQUICK_USE_2))
	{
		Level().unblock_action(kQUICK_USE_2);
	}

	if (Level().is_block_action(kQUICK_USE_3))
	{
		Level().unblock_action(kQUICK_USE_3);
	}

	if (Level().is_block_action(kQUICK_USE_4))
	{
		Level().unblock_action(kQUICK_USE_4);
	}

	if (Level().is_block_action(kUSE_BANDAGE))
	{
		Level().unblock_action(kUSE_BANDAGE);
	}

	if (Level().is_block_action(kUSE_MEDKIT))
	{
		Level().unblock_action(kUSE_MEDKIT);
	}

	if (Level().is_block_action(kINVENTORY))
	{
		Level().unblock_action(kINVENTORY);
	}

	if (Level().is_block_action(kACTIVE_JOBS))
	{
		Level().unblock_action(kACTIVE_JOBS);
	}

	if (Level().is_block_action(kMAP))
	{
		Level().unblock_action(kMAP);
	}

	if (Level().is_block_action(kCONTACTS))
	{
		Level().unblock_action(kCONTACTS);
	}

	if (Level().is_block_action(kQUICK_BOLT))
	{
		Level().unblock_action(kQUICK_BOLT);
	}

	if (Level().is_block_action(kQUICK_GRENADE))
	{
		Level().unblock_action(kQUICK_GRENADE);
	}
}
