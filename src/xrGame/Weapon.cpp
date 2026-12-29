#include "StdAfx.h"
#include "Weapon.h"
#include "WorldTorso.h"
#include "WeaponMagazined.h"
#include "Weapons/WeaponBoneVisibility.h"
#include "entity_alive.h"
#include "inventory_item_impl.h"
#include "Inventory.h"
#include "InventoryWeaponSlotLayout.h"
#include "xrServer_Objects_ALife_Items.h"
#include "Actor.h"
#include "ai/stalker/ai_stalker.h"
#include "stalker_movement_manager_smart_cover.h"
#include "ActorEffector.h"
#include "Level.h"
#include "../xrEngine/xr_level_controller.h"
#include "game_cl_base.h"
#include "../Include/xrRender/Kinematics.h"
#include "../Include/xrRender/KinematicsAnimated.h"
#include "ai_object_location.h"
#include "../xrPhysics/MathUtils.h"
#include "object_broker.h"
#include "player_hud.h"
#include "GamePersistent.h"
#include "EffectorDOF.h"
#include "debug_renderer.h"
#include "clsid_game.h"
#include "WeaponBinocularsVision.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include "../../xrUI/UIXmlInit.h"
#include "Torch.h"
#include "CustomDevice.h"
#include "script_game_object.h"
#include <WeaponBinoculars.h>
#include "Level_Bullet_Manager.h"
#include "../xrEngine/GameMtlLib.h"
#include "../xrScripts/script_callback_ex.h"
#include "ElectronicsProblemsManager.h"
#include "ai/crow/ai_crow.h"
#include "ai/monsters/bloodsucker/bloodsucker.h"
#include "Weapons/Components/WeaponAmmoBones.h"
#include "WeaponAmmo.h"
#include "ui/UIGameCustom.h"
#include "../xrEngine/xr_input.h"
#include <algorithm>

#define WEAPON_REMOVE_TIME		60000
#define ROTATION_TIME			0.25f

bool	b_toggle_weapon_aim		= false;
extern CUIXml*	pWpnScopeXml;

ENGINE_API extern float psHUD_FOV_def;
ENGINE_API extern bool g_3d_scopes;

CWeapon::CWeapon()
{
	SetDefaults();
	_last_update_time = Device.dwTimeGlobal;
}

CWeapon::~CWeapon()
{
	xr_delete(m_UIScope);
	delete_data(m_scopes);
}

void CWeapon::UpdateXForm	()
{
	if (!H_Parent())
		return;

	// Get access to entity and its visual
	CGameObject* go = H_Parent()->cast_game_object();
	if (go == nullptr)
	{
		return;
	}

	if (go->cast_trader())
	{
		return;
	}

	if (!go->cast_entity_alive()) {
		if (!IsGameTypeSingle()) {
			UpdatePosition(H_Parent()->XFORM());
			UpdatePosition_alt(H_Parent()->XFORM());
		}
		return;
	} 

	const CInventoryOwner* parent = go->cast_inventory_owner(); //smart_cast<const CInventoryOwner*>(go);
	if (!parent)
		return;

	if (!m_can_be_strapped_rifle) {
		if (parent->attached(this))
			return;
	}

	IKinematics*			V = PKinematics(go->Visual());
	VERIFY					(V);

	// Get matrices
	u16						boneL = BI_NONE, boneR = BI_NONE, boneR2 = BI_NONE;

	// this ugly case is possible in case of a CustomMonster, not a Stalker, nor an Actor
	if ((m_strap_bone0_id == BI_NONE || m_strap_bone1_id == BI_NONE) && m_can_be_strapped_rifle) {
		m_strap_bone0_id = V->LL_BoneID(m_strap_bone0);
		m_strap_bone1_id = V->LL_BoneID(m_strap_bone1);
	}

	if (parent->inventory().GetActiveSlot() != CurrSlot() && m_can_be_strapped_rifle /* &&
		parent->inventory().InSlot(this)*/) { // TODO: What is this condition needed for?
		boneR = m_strap_bone0_id;
		boneR2 = m_strap_bone1_id;
		boneL = boneR;

		if (!m_strapped_mode_rifle)
			m_strapped_mode_rifle = true;
	}
	else {
		go->cast_entity_alive()->g_WeaponBones(boneL, boneR, boneR2);

		if (m_strapped_mode_rifle)
			m_strapped_mode_rifle = false;
	}

	if (boneR == BI_NONE)		return;

	if ((HandDependence() == hd1Hand) || (GetState() == eReload) || (!go->cast_entity_alive()->g_Alive()))
		boneL				= boneR2;

	Fmatrix mL, mR;
	if (WorldOffsets && go->cast_actor() && !go->cast_actor()->HUDview() && !m_strapped_mode_rifle)
	{
		// Sample both orientation and translation from the same completed skeleton pose.
		V->LL_GetBoneLocalTransform(boneL, mL);
		V->LL_GetBoneLocalTransform(boneR, mR);
	}
	else if (go->cast_actor()) {
		V->Bone_GetAnimPos(mL, boneL, u8(-1), false);
		V->Bone_GetAnimPos(mR, boneR, u8(-1), false);
	}
	else {
		// V->CalculateBones();
		mL = V->LL_GetTransform(boneL);
		mR = V->LL_GetTransform(boneR);
	}

	// Calculate
	Fmatrix					mRes;
	Fvector					R,D,N;
	D.sub					(mL.c,mR.c);	

	if(fis_zero(D.magnitude())) {
		mRes.set			(go->XFORM());
		mRes.c.set			(mR.c);
	}
	else {		
		D.normalize			();

		R.crossproduct		(mR.j,D);
		R.normalize			();

		N.crossproduct		(D,R);			
		N.normalize			();

		mRes.set			(R,N,D,mR.c);
		mRes.mulA_43		(go->XFORM());
	}

	if (IsSidearmPhysicalSlot(CurrSlot()))
		UpdatePosition_alt(mRes);
	else
		UpdatePosition(mRes);
}

bool CWeapon::UpdateWorldAimTransform()
{
	if (!WorldOffsets || !WorldSlot || !WorldModelProfile.size() || cast_weapon_knife() || render_item_ui_query())
	{
		return false;
	}
	UpdateXForm();
	return !m_strapped_mode && !m_strapped_mode_rifle;
}

void CWeapon::UpdateFireDependencies_internal(bool need_invalidate)
{
	if (Device.dwFrame == dwFP_Frame && !need_invalidate)
	{
		return;
	}

	PROF_EVENT(__FUNCTION__);

	dwFP_Frame = Device.dwFrame;

	UpdateXForm();

	if ((GetHUDmode() || render_item_ui_query()) && HudItemData() != nullptr)
	{
		HudItemData()->setup_firedeps(m_current_firedeps);
		VERIFY(_valid(m_current_firedeps.m_FireParticlesXForm));
	}
	else
	{
		// 3rd person or no parent
		Fmatrix& parent = XFORM();

		if (H_Parent() && H_Parent()->cast_actor() && render_item_ui_query())
		{
			Level().Cameras().camera_Matrix(parent);
			parent.j.invert();
			parent.i.invert();
		}

		Fvector& fp = vLoadedFirePoint;
		Fvector& fp2 = vLoadedFirePoint2;
		Fvector& sp = vLoadedShellPoint;

		parent.transform_tiny(m_current_firedeps.vLastFP, fp);
		parent.transform_tiny(m_current_firedeps.vLastFP2, fp2);
		parent.transform_tiny(m_current_firedeps.vLastSP, sp);

		m_current_firedeps.vLastFD.set(0.f, 0.f, 1.f);
		parent.transform_dir(m_current_firedeps.vLastFD);

		m_current_firedeps.m_FireParticlesXForm.set(parent);
		VERIFY(_valid(m_current_firedeps.m_FireParticlesXForm));
	}
}

namespace
{
	const char* FindWorldModelTable()
	{
		if (pSettings->section_exist("world_models"))
		{
			return "world_models";
		}

		// Older add-ons prefix the table name with their own namespace.
		for (const auto& Section : pSettings->sections())
		{
			if (xr_string_view(Section.Name.c_str()).ends_with("_world_models"))
			{
				return Section.Name.c_str();
			}
		}
		return nullptr;
	}

	bool IsWorldReloadCrouched(CWeapon& Item)
	{
		auto* Parent = Item.H_Parent();
		if (!Parent)
		{
			return false;
		}
		if (auto* Actor = Parent->cast_actor())
		{
			return (Actor->GetMovementState(eReal) & mcCrouch) != 0;
		}
		auto* Stalker = Parent->cast_stalker();
		return Stalker && Stalker->movement().body_state() == MonsterSpace::eBodyStateCrouch;
	}
}

u32 CWeapon::WorldAnimationSlot() const
{
	if (WorldReloadSlot && GetState() == eReload && !IsGrenadeMode())
	{
		return WorldReloadSlot;
	}
	if ((WorldSlotOff || WorldSlotOn) && IsGrenadeLauncherAttached())
	{
		const u32 Slot = IsGrenadeMode() ? WorldSlotOn : WorldSlotOff;
		if (Slot)
		{
			return Slot;
		}
	}
	return WorldSlot;
}

void CWeapon::Load		(const char* section)
{
	inherited::Load					(section);
	CShootingObject::Load			(section);

	WorldModelProfile = nullptr;
	if (!WorldTorso::IsConfigured())
	{
		WorldSlot = WorldReloadSlot = WorldSlotOff = WorldSlotOn = 0;
		WorldOffsets = false;
	}
	else
	{
		static const char* const ModelTable = FindWorldModelTable();
		if (ModelTable && pSettings->line_exist(ModelTable, section))
		{
			const char* Profile = pSettings->r_string(ModelTable, section);
			if (Profile && pSettings->section_exist(Profile))
			{
				WorldModelProfile = Profile;
			}
		}
		WorldOffsets = READ_IF_EXISTS(pSettings, r_bool, section, "use_third_person_anims", false);
		if (!WorldModelProfile.size() && WorldOffsets && READ_IF_EXISTS(pSettings, r_bool, section, "sync_world_reload", false))
		{
			WorldModelProfile = section;
		}
		WorldSlot = READ_IF_EXISTS(pSettings, r_u32, section, "actor_animation_slot", WorldOffsets ? animation_slot() : 0);
		WorldReloadSlot = READ_IF_EXISTS(pSettings, r_u32, section, "actor_animation_slot_reload", 0);
		WorldSlotOff = READ_IF_EXISTS(pSettings, r_u32, section, "actor_animation_slot_gl_off", 0);
		WorldSlotOn = READ_IF_EXISTS(pSettings, r_u32, section, "actor_animation_slot_gl_on", 0);
	}

	WorldShotConfigured = WorldModelProfile.size() && (pSettings->line_exist(*WorldModelProfile, "torso_shoot") ||
		(WorldSlot == WorldTorso::Svd && pSettings->line_exist(*WorldModelProfile, "shoot")));

	if (pSettings->line_exist(section, "laser_installed") && pSettings->r_bool(section, "laser_installed"))
	{
		THudLightLaser& LaserLight = CreateComponent<THudLightLaser>();
		LaserLight.NewTorchlight(section);
	}

	m_base_inertion = m_current_inertion;

	m_zoom_inertion.PitchOffsetR = READ_IF_EXISTS(pSettings, r_float, hud_sect, "inertion_aim_pitch_offset_r", 0.0f);
	m_zoom_inertion.PitchOffsetD = READ_IF_EXISTS(pSettings, r_float, hud_sect, "inertion_aim_pitch_offset_d", 0.0f);
	m_zoom_inertion.PitchOffsetN = READ_IF_EXISTS(pSettings, r_float, hud_sect, "inertion_aim_pitch_offset_n", 0.0f);

	m_zoom_inertion.OriginOffset = READ_IF_EXISTS(pSettings, r_float, hud_sect, "inertion_aim_origin_offset", ORIGIN_OFFSET * 0.5f);
	m_zoom_inertion.TendtoSpeed = READ_IF_EXISTS(pSettings, r_float, hud_sect, "inertion_aim_tendto_speed", TENDTO_SPEED);

	// load ammo classes
	m_ammoTypes.clear	(); 
	const char*				S = pSettings->r_string(section,"ammo_class");
	if (S && S[0]) 
	{
		string128		_ammoItem;
		int				count		= _GetItemCount	(S);
		for (int it=0; it<count; ++it)	
		{
			_GetItem				(S,it,_ammoItem);
			if (pSettings->section_exist(_ammoItem))
			{
				m_ammoTypes.push_back(_ammoItem);
			}
			else
			{
				Msg("! Ammo section [%s] in weapon section [%s] doesn't exist!", _ammoItem, cNameSect().c_str());
			}
		}
	}

	AmmoElapsed.MagazineElapsed = pSettings->r_u16(section, "ammo_elapsed");
	iMagazineSize = pSettings->r_s32(section, "ammo_mag_size");
	
	cam_recoil.LegacyRecoil = zoom_cam_recoil.LegacyRecoil = pSettings->line_exist(section, "cam_dispertion_frac"); // do not confuse with cam_dispersion_frac param from CS/CoP

	u8 rm = READ_IF_EXISTS(pSettings, r_u8, section, "cam_return", !EngineExternal().ShadowOfChernobylMode());
	cam_recoil.ReturnMode = (rm == 1);
	
	rm = READ_IF_EXISTS( pSettings, r_u8, section, "cam_return_stop", 0 );
	cam_recoil.StopReturn = (rm == 1);

	float temp_f = 0.0f;
	temp_f					= pSettings->r_float( section,"cam_relax_speed" );
	cam_recoil.RelaxSpeed	= std::abs( deg2rad( temp_f ) );
	VERIFY2(!fis_zero(cam_recoil.RelaxSpeed), make_string<const char*>("Section [%s], line cam_relax_speed = %f", section, temp_f));
	if ( fis_zero(cam_recoil.RelaxSpeed) )
	{
		cam_recoil.RelaxSpeed = EPS_L;
	}

	cam_recoil.RelaxSpeed_AI = cam_recoil.RelaxSpeed;
	if ( pSettings->line_exist( section, "cam_relax_speed_ai" ) )
	{
		temp_f						= pSettings->r_float( section, "cam_relax_speed_ai" );
		cam_recoil.RelaxSpeed_AI	= std::abs( deg2rad( temp_f ) );
		VERIFY2(!fis_zero(cam_recoil.RelaxSpeed_AI), make_string<const char*>("Section [%s], line cam_relax_speed_ai = %f", section, temp_f));
		if ( fis_zero(cam_recoil.RelaxSpeed_AI) )
		{
			cam_recoil.RelaxSpeed_AI = EPS_L;
		}
	}
	temp_f						= pSettings->r_float( section, "cam_max_angle" );
	cam_recoil.MaxAngleVert		= std::abs( deg2rad( temp_f ) );
	VERIFY2(!fis_zero(cam_recoil.MaxAngleVert), make_string<const char*>("Section [%s], line cam_max_angle = %f", section, temp_f));

	if ( fis_zero(cam_recoil.MaxAngleVert) )
	{
		cam_recoil.MaxAngleVert = EPS;
	}
	
	temp_f						= pSettings->r_float( section, "cam_max_angle_horz" );
	cam_recoil.MaxAngleHorz		= std::abs( deg2rad( temp_f ) );
	VERIFY2(!fis_zero(cam_recoil.MaxAngleHorz), make_string<const char*>("Section [%s], line cam_max_angle_horz = %f", section, temp_f));

	if ( fis_zero(cam_recoil.MaxAngleHorz) )
	{
		cam_recoil.MaxAngleHorz = EPS;
	}
	
	temp_f						= pSettings->r_float( section, "cam_step_angle_horz" );
	cam_recoil.StepAngleHorz	= deg2rad( temp_f );
	
	cam_recoil.DispersionFrac	= std::abs( READ_IF_EXISTS( pSettings, r_float, section, "cam_dispersion_frac", READ_IF_EXISTS( pSettings, r_float, section, "cam_dispertion_frac", 0.7f ) ) );

	
	//zoom_cam_recoil.Clone( cam_recoil ); ==== ������ !!!!!!!!!!
	zoom_cam_recoil.RelaxSpeed		= cam_recoil.RelaxSpeed;
	zoom_cam_recoil.RelaxSpeed_AI	= cam_recoil.RelaxSpeed_AI;
	zoom_cam_recoil.DispersionFrac	= cam_recoil.DispersionFrac;
	zoom_cam_recoil.MaxAngleVert	= cam_recoil.MaxAngleVert;
	zoom_cam_recoil.MaxAngleHorz	= cam_recoil.MaxAngleHorz;
	zoom_cam_recoil.StepAngleHorz	= cam_recoil.StepAngleHorz;

	zoom_cam_recoil.ReturnMode		= cam_recoil.ReturnMode;
	zoom_cam_recoil.StopReturn		= cam_recoil.StopReturn;

	zoom_cam_recoil.Pattern = cam_recoil.Pattern;

	
	if ( pSettings->line_exist( section, "zoom_cam_relax_speed" ) )
	{
		zoom_cam_recoil.RelaxSpeed		= std::abs( deg2rad( pSettings->r_float( section, "zoom_cam_relax_speed" ) ) );
		VERIFY2(!fis_zero(zoom_cam_recoil.RelaxSpeed), make_string<const char*>("Section [%s], line zoom_cam_relax_speed = %f", section, zoom_cam_recoil.RelaxSpeed));
		if ( fis_zero(zoom_cam_recoil.RelaxSpeed) )
		{
			zoom_cam_recoil.RelaxSpeed = EPS_L;
		}
	}
	if ( pSettings->line_exist( section, "zoom_cam_relax_speed_ai" ) )
	{
		zoom_cam_recoil.RelaxSpeed_AI	= std::abs( deg2rad( pSettings->r_float( section,"zoom_cam_relax_speed_ai" ) ) );
		VERIFY2(!fis_zero(zoom_cam_recoil.RelaxSpeed_AI), make_string<const char*>("Section [%s], line zoom_cam_relax_speed_ai = %f", section, zoom_cam_recoil.RelaxSpeed_AI));
		if ( fis_zero(zoom_cam_recoil.RelaxSpeed_AI) )
		{
			zoom_cam_recoil.RelaxSpeed_AI = EPS_L;
		}
	}
	if ( pSettings->line_exist( section, "zoom_cam_max_angle" ) )
	{
		zoom_cam_recoil.MaxAngleVert	= std::abs( deg2rad( pSettings->r_float( section, "zoom_cam_max_angle" ) ) );
		VERIFY2(!fis_zero(zoom_cam_recoil.MaxAngleVert), make_string<const char*>("Section [%s], line zoom_cam_max_angle = %f", section, zoom_cam_recoil.MaxAngleVert));

		if ( fis_zero(zoom_cam_recoil.MaxAngleVert) )
		{
			zoom_cam_recoil.MaxAngleVert = EPS;
		}
	}
	if ( pSettings->line_exist( section, "zoom_cam_max_angle_horz" ) )
	{
		zoom_cam_recoil.MaxAngleHorz	= std::abs( deg2rad( pSettings->r_float( section, "zoom_cam_max_angle_horz" ) ) );
		VERIFY2(!fis_zero(zoom_cam_recoil.MaxAngleHorz), make_string<const char*>("Section [%s], line zoom_cam_max_angle_horz = %f", section, zoom_cam_recoil.MaxAngleHorz));

		if ( fis_zero(zoom_cam_recoil.MaxAngleHorz) )
		{
			zoom_cam_recoil.MaxAngleHorz = EPS;
		}
	}
	if ( pSettings->line_exist( section, "zoom_cam_step_angle_horz" ) )	{
		zoom_cam_recoil.StepAngleHorz	= deg2rad( pSettings->r_float( section, "zoom_cam_step_angle_horz" ) ); 
	}
	if ( pSettings->line_exist( section, "zoom_cam_dispersion_frac" ) )	{
		zoom_cam_recoil.DispersionFrac	= std::abs( pSettings->r_float( section, "zoom_cam_dispersion_frac" ) );
	}

	m_pdm.m_fPDM_disp_base			= READ_IF_EXISTS(pSettings, r_float, section, "PDM_disp_base", 1.0f);
	m_pdm.m_fPDM_disp_vel_factor	= READ_IF_EXISTS(pSettings, r_float, section, "PDM_disp_vel_factor", 1.0f);
	m_pdm.m_fPDM_disp_accel_factor	= READ_IF_EXISTS(pSettings, r_float, section, "PDM_disp_accel_factor", 1.0f);
	m_pdm.m_fPDM_disp_crouch		= READ_IF_EXISTS(pSettings, r_float, section, "PDM_disp_crouch", 1.0f);
	m_pdm.m_fPDM_disp_crouch_no_acc	= READ_IF_EXISTS(pSettings, r_float, section, "PDM_disp_crouch_no_acc", 1.0f);
	m_crosshair_inertion			= READ_IF_EXISTS(pSettings, r_float, section, "crosshair_inertion",	5.91f);

	m_first_bullet_controller.load	(section);
	fireDispersionConditionFactor = pSettings->r_float(section,"fire_dispersion_condition_factor");

    if (pSettings->line_exist(section, "misfire_start_condition") ||
        pSettings->line_exist(section, "misfire_end_condition") ||
        pSettings->line_exist(section, "misfire_start_prob") ||
        pSettings->line_exist(section, "misfire_end_prob"))
    {
        misfireStartCondition   = pSettings->r_float(section, "misfire_start_condition");
        misfireEndCondition     = pSettings->r_float(section, "misfire_end_condition");
        misfireStartProbability = pSettings->r_float(section, "misfire_start_prob");
        misfireEndProbability   = pSettings->r_float(section, "misfire_end_prob");
    }
    else
    {
		useLegacyMisfire = true;

        misfireProbability      = pSettings->r_float(section, "misfire_probability");
        misfireConditionK       = READ_IF_EXISTS(pSettings, r_float, section, "misfire_condition_k", 1.0f);

        // For UI indicators to work correctly
        misfireStartCondition   = 0.95f;
        misfireEndCondition     = 0.0f;
        misfireStartProbability = misfireProbability;
        misfireEndProbability   = (misfireProbability + misfireConditionK) * 0.25f;
    }
	conditionDecreasePerShot = pSettings->r_float(section, "condition_shot_dec");
	conditionDecreasePerQueueShot = READ_IF_EXISTS(pSettings, r_float, section, "condition_queue_shot_dec", conditionDecreasePerShot);


	vLoadedFirePoint	= pSettings->r_fvector3		(section,"fire_point"		);
	
	if(pSettings->line_exist(section,"fire_point2")) 
		vLoadedFirePoint2= pSettings->r_fvector3	(section,"fire_point2");
	else 
		vLoadedFirePoint2= vLoadedFirePoint;

	// hands
	eHandDependence		= EHandDependence(pSettings->r_s32(section,"hand_dependence"));
	m_bIsSingleHanded	= true;

	if (pSettings->line_exist(section, "single_handed"))
	{
		m_bIsSingleHanded = !!pSettings->r_bool(section, "single_handed");
	}


	// информация о возможных апгрейдах и их визуализации в инвентаре
	m_eScopeStatus			 = (ALife::EWeaponAddonStatus)pSettings->r_s32(section,"scope_status");
	m_eSilencerStatus		 = (ALife::EWeaponAddonStatus)pSettings->r_s32(section,"silencer_status");
	m_eGrenadeLauncherStatus = (ALife::EWeaponAddonStatus)pSettings->r_s32(section,"grenade_launcher_status");

	m_zoom_params.m_bZoomEnabled		= !!pSettings->r_bool(section,"zoom_enabled");
	m_zoom_params.m_fZoomRotateTime		= READ_IF_EXISTS(pSettings, r_float, section, "zoom_rotate_time", ROTATION_TIME);

	bUseAltScope = !!bLoadAltScopesParams(section);

	if (!bUseAltScope)
		LoadOriginalScopesParams(section);

	if ( m_eSilencerStatus == ALife::eAddonAttachable )
	{
		m_sSilencerName = pSettings->r_string(section,"silencer_name");

		m_iSilencerX = pSettings->r_s32(section, "silencer_x") * ScaleIcon;
		m_iSilencerY = pSettings->r_s32(section, "silencer_y") * ScaleIcon;
	}
    
	if ( m_eGrenadeLauncherStatus == ALife::eAddonAttachable )
	{
		m_sGrenadeLauncherName = pSettings->r_string(section,"grenade_launcher_name");

		m_iGrenadeLauncherX = pSettings->r_s32(section, "grenade_launcher_x") * ScaleIcon;
		m_iGrenadeLauncherY = pSettings->r_s32(section, "grenade_launcher_y") * ScaleIcon;
	}

	m_sAimBlendParams[0].Load(hud_sect, "anim_aim_start");
	m_sAimBlendParams[1].Load(hud_sect, "anim_aim_idle");
	m_sAimBlendParams[2].Load(hud_sect, "anim_aim_end");

	m_sGLAimBlendParams[0].Load(hud_sect, "anim_aim_start_g");
	m_sGLAimBlendParams[1].Load(hud_sect, "anim_aim_idle_g");
	m_sGLAimBlendParams[2].Load(hud_sect, "anim_aim_end_g");

	m_sFakeShootBlendParams.Load(hud_sect, "anim_fakeshot");

	m_sSafemodeBlendParams[0].Load(hud_sect, "anim_safemode_start");
	m_sSafemodeBlendParams[1].Load(hud_sect, "anim_safemode_idle");
	m_sSafemodeBlendParams[2].Load(hud_sect, "anim_safemode_end");

	UpdateAltScope();
	InitAddons();

	if(pSettings->line_exist(section,"weapon_remove_time"))
		m_dwWeaponRemoveTime = pSettings->r_u32(section,"weapon_remove_time");
	else
		m_dwWeaponRemoveTime = WEAPON_REMOVE_TIME;

	if(pSettings->line_exist(section,"auto_spawn_ammo"))
		m_bAutoSpawnAmmo = pSettings->r_bool(section,"auto_spawn_ammo");
	else
		m_bAutoSpawnAmmo = true;



	m_zoom_params.m_bHideCrosshairInZoom		= true;

	if(pSettings->line_exist(hud_sect, "zoom_hide_crosshair"))
		m_zoom_params.m_bHideCrosshairInZoom = !!pSettings->r_bool(hud_sect, "zoom_hide_crosshair");	

	Fvector			def_dof;
	def_dof.set		(-1,-1,-1);
//	m_zoom_params.m_ZoomDof		= READ_IF_EXISTS(pSettings, r_fvector3, section, "zoom_dof", Fvector().set(-1,-1,-1));
//	m_zoom_params.m_bZoomDofEnabled	= !def_dof.similar(m_zoom_params.m_ZoomDof);

	m_zoom_params.m_ReloadDof	= READ_IF_EXISTS(pSettings, r_fvector4, section, "reload_dof", Fvector4().set(-1,-1,-1,-1));


	m_bHasTracers			= !!READ_IF_EXISTS(pSettings, r_bool, section, "tracers", true);
	m_u8TracerColorID		= READ_IF_EXISTS(pSettings, r_u8, section, "tracers_color_ID", u8(-1));

	string256						temp;
	for (int i=egdNovice; i<egdCount; ++i) 
	{
		xr_strconcat(temp,"hit_probability_",get_token_name(difficulty_type_token,i));
		m_hit_probability[i]		= READ_IF_EXISTS(pSettings,r_float,section,temp,1.f);
	}

	SuicideDelay = floor(1000.0f * READ_IF_EXISTS(pSettings, r_float, hud_sect, "suicide_delay", 0.1f));

	pSettings->read_if_exists<float>(ControllerShootGLMinDist, hud_sect, "controller_shoot_gl_min_dist");
	pSettings->read_if_exists<float>(ControllerShootExplMinDist, hud_sect, "controller_shoot_expl_min_dist");

	pSettings->read_if_exists<bool>(ControllerCanSwitchGL, hud_sect, "controller_can_switch_gl");
	pSettings->read_if_exists<bool>(ControllerCanShootGL, hud_sect, "controller_can_shoot_gl");
	pSettings->read_if_exists<bool>(SuicideByAnimation, hud_sect, "suicide_by_animation");

	m_bAimActions = READ_IF_EXISTS(pSettings, r_bool, section, "enable_aim_actions", false);

	{
		auto LoadMoreCameras = [&](RStringVec& vector, const char* param_name, const char* base_camera_name)
		{
			string_path	ce_path = {};
			shared_str tmp = READ_IF_EXISTS(pSettings, r_string, hud_sect, param_name, base_camera_name);
			if (!FS.exist(ce_path, "$game_anims$", *tmp))
			{
				return;
			}
			vector.push_back(tmp);

			int k = 1;

			tmp.printf("%s%d", base_camera_name, k);

			while (FS.exist(ce_path, "$game_anims$", *tmp))
			{
				vector.push_back(tmp);
				tmp.printf("%s%d", base_camera_name, ++k);
			}
		};

		LoadMoreCameras(m_shot_cams[0], "cam_shoot", "camera_effects\\weapon\\base_shoot.anm");
		LoadMoreCameras(m_shot_cams[1], "cam_aim_shoot", "camera_effects\\weapon\\base_aim_shoot.anm");

		LoadMoreCameras(m_safemode_cams[0], "cam_safemode_in", "camera_effects\\actor_move\\safemode_in.anm");
		LoadMoreCameras(m_safemode_cams[1], "cam_safemode_out", "camera_effects\\actor_move\\safemode_out.anm");
		LoadMoreCameras(m_aim_cams[0], "cam_aim_in", "camera_effects\\actor_move\\aim_in.anm");
		LoadMoreCameras(m_aim_cams[1], "cam_aim_out", "camera_effects\\actor_move\\aim_out.anm");
	}

	m_zoom_params.m_bUseDynamicZoom	= READ_IF_EXISTS(pSettings,r_bool,section,"scope_dynamic_zoom",false);
	m_zoom_params.m_sUseZoomPostprocess	= READ_IF_EXISTS(pSettings, r_string, section, "scope_nightvision", 0);
	m_zoom_params.m_sUseBinocularVision	= READ_IF_EXISTS(pSettings, r_string, section, "scope_alive_detector", 0);

	if (m_zoom_params.m_sUseBinocularVision.size() > 0)
	{
		if (TBinocularsVision* Vision = GetOrCreateComponent<TBinocularsVision>())
		{
			Vision->Load(m_zoom_params.m_sUseBinocularVision);
		}
	}

	if (m_zoom_params.m_sUseZoomPostprocess.size() > 0)
	{
		if (TWeaponNightVision* NightVision = GetOrCreateComponent<TWeaponNightVision>())
		{
			NightVision->Load(m_zoom_params.m_sUseZoomPostprocess);
		}
	}

	LoadScopeEffects(section);

	auto ReachInAllSections = [&](const char* param_name)
	{
		const char* reached_sect = section;
		const shared_str hud_section = HudSection();
		if (pSettings->line_exist(hud_section, param_name))
		{
			reached_sect = hud_section.c_str();
		}
		return reached_sect;
	};

	pSettings->read_if_exists(m_bAllowSafemode, section, "allow_safemode");
	pSettings->read_if_exists(m_fSafeModeRotateTime, section, "safemode_rotate_time");

	m_AlterZoomAllowed = READ_IF_EXISTS(pSettings, r_bool, ReachInAllSections("alter_zoom_allowed"), "alter_zoom_allowed", false);

	m_bUseSilHud = READ_IF_EXISTS(pSettings, r_bool, section, "hud_when_silencer_is_attached", false);
	m_bUseScopeHud = READ_IF_EXISTS(pSettings, r_bool, section, "hud_when_scope_is_attached", false);
	m_bUseGLHud = READ_IF_EXISTS(pSettings, r_bool, section, "hud_when_gl_is_attached", false);

	if (m_bUseSilHud)
	{
		hud_silencer = pSettings->r_string(section, "hud_silencer");
	}

	if (m_bUseScopeHud)
	{
		hud_scope = pSettings->r_string(section, "hud_scope");
	}

	if (m_bUseGLHud)
	{
		hud_gl = pSettings->r_string(section, "hud_gl");
	}

	m_fHudFovZoomFactor = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_fov_zoom_factor", m_fHudFovFactor);
	m_fHudFovGLZoomFactor = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_fov_gl_zoom_factor", m_fHudFovFactor);
	m_HudFovZoom = READ_IF_EXISTS(pSettings, r_float, hud_sect, "hud_fov_zoom", 0.0f);

	m_fast_kick_params.material = READ_IF_EXISTS(pSettings, r_string, section, "kick_material", "objects\\knife");
	m_fast_kick_params.ap = READ_IF_EXISTS(pSettings, r_float, section, "kick_ap", EPS_L);
	m_fast_kick_params.wallmark_size = READ_IF_EXISTS(pSettings, r_float, section, "kick_wallmark_size", 0.05f);
	m_fast_kick_params.cnt = READ_IF_EXISTS(pSettings, r_u32, section, "kick_hit_count", 1);
	m_fast_kick_params.hp = READ_IF_EXISTS(pSettings, r_float, section, "kick_hit_power", 0.0f);
	m_fast_kick_params.imp = READ_IF_EXISTS(pSettings, r_float, section, "kick_hit_impulse", 0.0f);
	m_fast_kick_params.htype = (ALife::EHitType)READ_IF_EXISTS(pSettings, r_u32, section, "kick_hit_type", ALife::EHitType::eHitTypeWound);
	m_fast_kick_params.hdist = READ_IF_EXISTS(pSettings, r_float, section, "kick_distance", 0.0f);
	m_fast_kick_params.disp_hor = READ_IF_EXISTS(pSettings, r_float, section, "kick_disp_hor", 0.0f);
	m_fast_kick_params.disp_ver = READ_IF_EXISTS(pSettings, r_float, section, "kick_disp_ver", 0.0f);

	m_fast_kick_params.bBlockQK = READ_IF_EXISTS(pSettings, r_bool, section, "disable_kick_anim", true);
	m_fast_kick_params.bBlockQKSil = READ_IF_EXISTS(pSettings, r_bool, section, "disable_kick_anim_when_sil_attached", true);
	m_fast_kick_params.bBlockQKScp = READ_IF_EXISTS(pSettings, r_bool, section, "disable_kick_anim_when_scope_attached", true);
	m_fast_kick_params.bBlockQKGL = READ_IF_EXISTS(pSettings, r_bool, section, "disable_kick_anim_when_gl_attached", true);
	m_fast_kick_params.bBlockQKGLM = READ_IF_EXISTS(pSettings, r_bool, section, "disable_kick_anim_when_gl_enabled", true);

	// Added by Axel, to enable optional condition use on any item
	m_flags.set(FUsingCondition, READ_IF_EXISTS(pSettings, r_bool, section, "use_condition", true));

	m_bDisableFireModeAim = READ_IF_EXISTS(pSettings, r_bool, hud_sect, "disable_firemode_aim", false);

	auto LoadVector = [&](RStringVec& vec, const char* sect)
		{
			if (pSettings->line_exist(section, sect))
			{
				const char* S = pSettings->r_string(section, sect);
				if (S && S[0])
				{
					string128 Item = "";
					int count = _GetItemCount(S);
					for (int it = 0; it < count; ++it)
					{
						_GetItem(S, it, Item);
						vec.push_back(Item);
					}
				}
			}
		};

	LoadVector(m_bDefHideBones, "def_hide_bones");
	LoadVector(m_bDefShowBones, "def_show_bones");
	LoadVector(m_bDefHideBonesGLAttached, "def_hide_bones_override_when_gl_attached");
	LoadVector(m_bDefHideBonesSilencerAttached, "def_hide_bones_override_when_silencer_attached");
	LoadVector(m_bDefHideBonesScopeAttached, "def_hide_bones_override_when_scope_attached");
	LoadVector(m_bScopeShowBones, "no_scope_overriding_show_bones");
	LoadVector(m_bScopeHideBones, "no_scope_overriding_hide_bones");

	m_fRechargeTime = READ_IF_EXISTS(pSettings, r_float, section, "recharge_time", 0.0f);

	m_bGaussScheme = !!READ_IF_EXISTS(pSettings, r_bool, section, "use_gauss_scheme", false);

	m_bAmmoInChamber = READ_IF_EXISTS(pSettings, r_bool, section, "ammo_in_chamber", false);
	
	m_bRestGlSil = READ_IF_EXISTS(pSettings, r_bool, section, "restricted_gl_and_sil", false);
	
	m_bAddCartridgeInOpen = READ_IF_EXISTS(pSettings, r_bool, hud_sect, "add_cartridge_in_open", false);

	m_bBlockReload = READ_IF_EXISTS(pSettings, r_bool, section, "block_reload", false);
	m_bBlockFiremodeinGLM = READ_IF_EXISTS(pSettings, r_bool, section, "block_firemode_glm", false);

	DisableLastAmmoMisfire = READ_IF_EXISTS(pSettings, r_bool, section, "disable_last_ammo_misfire", false);
	DisableEmptyFiremode = READ_IF_EXISTS(pSettings, r_bool, section, "disable_empty_firemode", false);
	DisableGrenadeChange = READ_IF_EXISTS(pSettings, r_bool, section, "disable_grenade_change", false);

	m_fMisfireAfterProblemsLevel = READ_IF_EXISTS(pSettings, r_float, section, "misfire_after_problems_level", 10.0f);

	m_bNoJamFirstShot = READ_IF_EXISTS(pSettings, r_bool, section, "no_jam_in_first_shot", false);
	m_bActorCanShoot = READ_IF_EXISTS(pSettings, r_bool, section, "actor_can_shoot", true);

	m_bUseLightMis = READ_IF_EXISTS(pSettings, r_bool, section, "use_light_misfire", false);
	m_bDisableLightMisDet = READ_IF_EXISTS(pSettings, r_bool, HudSection(), "disable_light_misfires_with_detector", false);

	m_bIsPumpEnabled = READ_IF_EXISTS(pSettings, r_bool, section, "use_pump_system", false);
	m_bNeedPumpReloadEnd = READ_IF_EXISTS(pSettings, r_bool, section, "need_pump_reload_end", false);

	m_bUseRevolverScheme = !!READ_IF_EXISTS(pSettings, r_bool, section, "use_revolver_scheme", false);
	m_bUseMosinScheme = !!READ_IF_EXISTS(pSettings, r_bool, section, "use_mosin_scheme", false);

	m_iAutoAimTime = std::floor(READ_IF_EXISTS(pSettings, r_float, section, "autoaim_time", 0.0f) * 1000.0f);
	m_bAutoAimOnlyAlive = !!READ_IF_EXISTS(pSettings, r_bool, section, "autoaim_only_alive", false);
	m_bAutoAimIgnoreDead = !!READ_IF_EXISTS(pSettings, r_bool, section, "autoaim_ignore_dead", false);
	m_bAutoAimShotAfterKeyReleased = !!READ_IF_EXISTS(pSettings, r_bool, section, "autoaim_shot_after_key_released", false);
	m_bAutoAimAutoShot = !!READ_IF_EXISTS(pSettings, r_bool, section, "autoaim_auto_shot", false);

	const static bool isImproveMis = EngineExternal()[EEngineExternalGame::EnableImproveWeaponMisfire];

	m_bJamNotShot = READ_IF_EXISTS(pSettings, r_bool, hud_sect, "no_jam_fire", !isImproveMis);

	NeedMisfireAmmo = READ_IF_EXISTS(pSettings, r_bool, section, "change_misfire_mag", false);
	m_Allow3DScope = READ_IF_EXISTS(pSettings, r_bool, section, "allow_3d_scope", false);

	light_misfire.startcond = READ_IF_EXISTS(pSettings, r_float, section, "light_misfire_start_condition", 1.0f);
	light_misfire.endcond = READ_IF_EXISTS(pSettings, r_float, section, "light_misfire_end_condition", 0.0f);
	light_misfire.startprob = READ_IF_EXISTS(pSettings, r_float, section, "light_misfire_start_probability", 1.0f);
	light_misfire.endprob = READ_IF_EXISTS(pSettings, r_float, section, "light_misfire_end_probability", 0.0f);

	m_lens_zoom_params.factor_min = READ_IF_EXISTS(pSettings, r_float, section, "min_lens_factor", 1.0f);
	m_lens_zoom_params.factor_max = READ_IF_EXISTS(pSettings, r_float, section, "max_lens_factor", 1.0f);
	m_lens_zoom_params.speed = READ_IF_EXISTS(pSettings, r_float, section, "lens_speed", 0.0f);
	m_lens_zoom_params.gyro_period = READ_IF_EXISTS(pSettings, r_float, section, "lens_gyro_sound_period", 0.0f);
	m_lens_zoom_params.lens_factor_levels_count = READ_IF_EXISTS(pSettings, r_float, section, "lens_factor_levels_count", 5.0f);
	m_lens_zoom_params.delta = 1.0f / m_lens_zoom_params.lens_factor_levels_count;
	m_lens_zoom_params.need_lens_frame = READ_IF_EXISTS(pSettings, r_bool, section, "need_lens_frame", false);
	m_lens_zoom_params.force_zoom_sound = READ_IF_EXISTS(pSettings, r_bool, section, "force_zoom_sound", false);

	m_lens_zoom_params.target_position = 1.0f;
	m_lens_zoom_params.last_gyro_snd_time = Device.dwTimeGlobal;

	if (SoundExist(section, "snd_scope_brightness_plus"))
	{
		m_sounds.LoadSound(section, "snd_scope_brightness_plus", "sndScopeBrightnessPlus", false, SOUND_TYPE_ITEM_TAKING);
	}

	if (SoundExist(section, "snd_scope_brightness_minus"))
	{
		m_sounds.LoadSound(section, "snd_scope_brightness_minus", "sndScopeBrightnessMinus", false, SOUND_TYPE_ITEM_TAKING);
	}

	if (SoundExist(section, "snd_scope_zoom_plus"))
	{
		m_sounds.LoadSound(section, "snd_scope_zoom_plus", "sndScopeZoomPlus", false, SOUND_TYPE_ITEM_TAKING);
	}

	if (SoundExist(section, "snd_scope_zoom_minus"))
	{
		m_sounds.LoadSound(section, "snd_scope_zoom_minus", "sndScopeZoomMinus", false, SOUND_TYPE_ITEM_TAKING);
	}

	if (SoundExist(section, "snd_scope_zoom_gyro"))
	{
		m_sounds.LoadSound(section, "snd_scope_zoom_gyro", "sndScopeZoomGyro", false, SOUND_TYPE_ITEM_TAKING);
	}

	if (SoundExist(section, "snd_suicide"))
	{
		m_sounds.LoadSound(section, "snd_suicide", "sndSuicide", false, ESoundTypes(SOUND_TYPE_ITEM_USING));
	}

	if (SoundExist(section, "snd_stop_suicide"))
	{
		m_sounds.LoadSound(section, "snd_stop_suicide", "sndStopSuicide", false, ESoundTypes(SOUND_TYPE_ITEM_USING));
	}

	shared_str scope_sect = section;
	if (IsScopeAttached() && get_ScopeStatus() == 2)
	{
		scope_sect = GetScopeName();
	}

	LoadNightBrightnessParamsFromSection(scope_sect);

	m_mags_capacity.clear();
	for (int i = 0; i < m_ammoTypes.size(); i++)
	{
		shared_str capacity_value;
		capacity_value.printf("ammo_mag_size_for_type_%d", i);
		if (pSettings->line_exist(section, *capacity_value))
		{
			m_mags_capacity.emplace_back(static_cast<u8>(i), pSettings->r_u32(section, *capacity_value));
		}
	}

	m_bBlockUpdateAmmoBonesShooting = READ_IF_EXISTS(pSettings, r_bool, ReachInAllSections("ammo_params_toggle_shooting"), "ammo_params_toggle_shooting", false);
	m_bUseLastAmmoType = READ_IF_EXISTS(pSettings, r_bool, ReachInAllSections("ammo_params_use_last_cartridge_type"), "ammo_params_use_last_cartridge_type", false);
	m_bUseChamberInUpdateBones = READ_IF_EXISTS(pSettings, r_bool, ReachInAllSections("ammo_params_use_chamber"), "ammo_params_use_chamber", false);

	if (pSettings->line_exist(ReachInAllSections("ammo_params_section"), "ammo_params_section") && pSettings->section_exist(pSettings->r_string(ReachInAllSections("ammo_params_section"), "ammo_params_section")))
	{
		CreateComponent<TAmmoBones>().Load(this, ReachInAllSections("ammo_params_section"));
	}
	else for (int i = 0; i < m_ammoTypes.size(); i++)
	{
		shared_str params_section;
		params_section.printf("ammo_params_section_%d", i);
		if (pSettings->line_exist(ReachInAllSections(*params_section), *params_section))
		{
			CreateComponent<TAmmoBones>().Load(this, ReachInAllSections(*params_section));
			break;
		}
	}

	if (pSettings->line_exist(ReachInAllSections("bullets_count"), "bullets_count"))
	{
		CreateComponent<TLiteAmmoBones>();
	}

	for (u8 i = 0; i < m_ammoTypes.size(); i++)
	{
		shared_str mag_bone_type = shared_str().printf("mag_bone_type_%d", i);

		if (pSettings->line_exist(ReachInAllSections(*mag_bone_type), *mag_bone_type))
		{
			CreateComponent<TMagAmmoBones>();
			break;
		}
	}

	for (u8 i = 0; i < m_ammoTypes.size(); i++)
	{
		shared_str mag_bone_type = shared_str().printf("shell_bone_type_%d", i);

		if (pSettings->line_exist(ReachInAllSections(*mag_bone_type), *mag_bone_type))
		{
			CreateComponent<TShellBones>();
			break;
		}
	}

	// Загрузка паттернов отдачи
	LoadRecoilPatterns(section);

	if (pSettings->line_exist(section, "shell_section"))
	{
		m_ShellMeshes.insert({undefined_ammo_type, pSettings->r_string(section, "shell_section")});
	}
	else for (u8 i = 0u; i < m_ammoTypes.size(); ++i)
	{
		shared_str index_shell;
		index_shell.printf("shell_section_%u", i);

		if (pSettings->line_exist(section, *index_shell))
		{
			m_ShellMeshes.insert({i, pSettings->r_string(section, *index_shell)});
		}
	}

	LoadReloadShellBindings();
	m_bSpawnShellOnLastShot = READ_IF_EXISTS(pSettings, r_bool, section, "spawn_shell_on_last_shot", true);
	m_vShellDir = READ_IF_EXISTS(pSettings, r_fvector3, section, "shell_dir", Fvector(1.f, 0.f, 0.f));
	m_fShellEjectionSpeed = READ_IF_EXISTS(pSettings, r_float, section, "shell_ejection_speed", 20.f);
	m_sShellBone = READ_IF_EXISTS(pSettings, r_string, section, "shell_bone", nullptr);
	m_fShellEjectionDispersionAngle = READ_IF_EXISTS(pSettings, r_float, section, "shell_ejection_dispersion_angle", 30.f);
	clamp(m_fShellEjectionDispersionAngle, 0.f, 90.f);
	m_fShellTime = READ_IF_EXISTS(pSettings, r_float, section, "shell_time", 0.f);
	LoadAdditionalShells(section);

	if (m_sShellBone)
	{
		IKinematics* k = Visual()->dcast_PKinematics();
		m_mShellBone = k->LL_GetTransform(k->LL_BoneID(*m_sShellBone));
	}
}

namespace
{
	constexpr bool IsJamReload(xr_string_view Animation)
	{
		return Animation.starts_with("anm_reload_jammed") || Animation.starts_with("anm_reload_misfire");
	}

	constexpr bool IsShotCasing(xr_string_view Animation)
	{
		return Animation == "anm_shoot" || Animation.starts_with("anm_shoot_") ||
			Animation == "anm_shots" || Animation.starts_with("anm_shots_") ||
			Animation == "anm_shot" || Animation.starts_with("anm_shot_");
	}

	static_assert(IsShotCasing("anm_shoot_aim"));
	static_assert(IsShotCasing("anm_shots_w_gl"));
	static_assert(IsShotCasing("anm_shot_last"));
	static_assert(!IsShotCasing("anm_reload_2"));
	static_assert(IsJamReload("anm_reload_jammed_last_detector"));
	static_assert(IsJamReload("anm_reload_misfire"));
	static_assert(!IsJamReload("anm_reload_2"));

	bool ReadShellDirection(const char* Section, Fvector& Direction)
	{
		const char* Value = pSettings->r_string(Section, "shell_dir");
		return Value && sscanf(Value, "%f,%f,%f", &Direction.x, &Direction.y, &Direction.z) == 3
			&& _valid(Direction) && Direction.square_magnitude() > EPS_S;
	}

	bool IsValidShellSection(const shared_str& Section)
	{
		if (!Section.size() || !pSettings->section_exist(Section))
		{
			return false;
		}
		const char* Class = READ_IF_EXISTS(pSettings, r_string, Section, "class", nullptr);
		return Class && xr_strcmp(Class, "SHELL_S_") == 0 && READ_IF_EXISTS(pSettings, r_string, Section, "visual", nullptr);
	}
}

void CWeapon::LoadAdditionalShells(const char* Section)
{
	AdditionalShells.clear();
	constexpr xr_string_view Prefix = "additional_shell_mesh_";
	for (const auto& [MeshKey, ShellSection] : pSettings->r_section(Section).Data)
	{
		if (MeshKey.size() <= Prefix.size() || !xr_string_view(MeshKey.c_str()).starts_with(Prefix))
		{
			continue;
		}

		if (!IsValidShellSection(ShellSection))
		{
			Msg("! [%s]: %s must refer to a SHELL_S_ section with a visual", Section, MeshKey.c_str());
			continue;
		}

		// The spawned section identifies the point when the shell updates its position.
		if (FindAdditionalShell(ShellSection)
			|| std::ranges::any_of(m_ShellMeshes, [&](const auto& Entry) { return Entry.second == ShellSection; }))
		{
			Msg("! [%s]: %s reuses shell section '%s'", Section, MeshKey.c_str(), ShellSection.c_str());
			continue;
		}

		const char* Suffix = MeshKey.c_str() + Prefix.size();
		const shared_str PointKey = shared_str().printf("additional_shell_point_%s", Suffix);
		const shared_str DirectionKey = shared_str().printf("additional_shell_dir_%s", Suffix);
		const shared_str SpeedKey = shared_str().printf("additional_shell_ejection_speed_%s", Suffix);
		const shared_str DispersionKey = shared_str().printf("additional_shell_ejection_dispersion_angle_%s", Suffix);
		AdditionalShell Shell{
			PointKey,
			ShellSection,
			pSettings->read_if_exists<Fvector>(Section, *PointKey, zero_vel),
			pSettings->read_if_exists<Fvector>(Section, *DirectionKey, m_vShellDir),
			pSettings->read_if_exists<float>(Section, *SpeedKey, m_fShellEjectionSpeed),
			pSettings->read_if_exists<float>(Section, *DispersionKey, m_fShellEjectionDispersionAngle),
			pSettings->line_exist(Section, *PointKey),
		};
		if (!_valid(Shell.WorldPoint) || !_valid(Shell.Direction) || !_valid(Shell.Speed)
			|| Shell.Speed < 0.f || !_valid(Shell.Dispersion))
		{
			Msg("! [%s]: invalid ejection parameters for %s", Section, MeshKey.c_str());
			continue;
		}
		clamp(Shell.Dispersion, 0.f, 90.f);
		AdditionalShells.push_back(Shell);
	}
}

const CWeapon::AdditionalShell* CWeapon::FindAdditionalShell(const shared_str& Section) const
{
	const auto Shell = std::ranges::find(AdditionalShells, Section, &AdditionalShell::Section);
	return Shell != AdditionalShells.end() ? &*Shell : nullptr;
}

Fvector CWeapon::GetShellEjectionPoint(const shared_str& ShellSection, bool Invalidate)
{
	const auto* Shell = FindAdditionalShell(ShellSection);
	return Shell ? GetAdditionalShellEjectionPoint(*Shell, Invalidate) : GetShellEjectionPoint(Invalidate);
}

Fvector CWeapon::GetAdditionalShellEjectionPoint(const AdditionalShell& Shell, bool Invalidate)
{
	UpdateFireDependencies(Invalidate);
	Fvector Point;
	if (const auto* Hud = GetHUDmode() ? HudItemData() : nullptr)
	{
		if (Hud->GetAdditionalShellPoint(Shell.PointKey, Point))
		{
			Device.transform_hud2world(Point);
			return Point;
		}
	}
	else if (Shell.HasWorldPoint)
	{
		XFORM().transform_tiny(Point, Shell.WorldPoint);
		return Point;
	}
	return GetShellEjectionPoint();
}

void CWeapon::EjectAdditionalShells()
{
	if (AdditionalShells.empty())
	{
		return;
	}

	const Fvector ParentVelocity = ParentLinearVelocity();
	for (const auto& Shell : AdditionalShells)
	{
		StartShellEjection(ParentVelocity, Shell.Section, GetAdditionalShellEjectionPoint(Shell),
			Shell.Direction, Shell.Speed, Shell.Dispersion);
	}
}

void CWeapon::LoadReloadShellBindings()
{
	ReloadShellBindings.clear();
	ReloadShellMarksAvailable = false;
	ReloadShellHudSection = HudSection();
	if (g_dedicated_server || !ReloadShellHudSection.size())
	{
		return;
	}
	if (!pSettings->section_exist(ReloadShellHudSection))
	{
		return;
	}

	constexpr xr_string_view Prefix = "shell_eject_";
	for (const auto& [Key, Value] : pSettings->r_section(ReloadShellHudSection).Data)
	{
		if (!Key.size() || !Value.size() || !xr_string_view(Key.c_str()).starts_with(Prefix))
		{
			continue;
		}

		const shared_str Animation = Key.c_str() + Prefix.size();
		xr_vector<xr_string> Pairs;
		xr_string(Value.c_str()).Split(Pairs, ',');
		for (const xr_string& Pair : Pairs)
		{
			xr_string Entry = Pair;
			_Trim(Entry);
			auto Fields = Entry.Split(':');
			if (Fields.size() < 2 || Fields.size() > 4 || Entry.back() == ':')
			{
				Msg("! [%s]: invalid %s binding '%s'", ReloadShellHudSection.c_str(), Key.c_str(), Pair.c_str());
				continue;
			}

			const xr_string& MarkName = _Trim(Fields[0]);
			const xr_string& BoneName = _Trim(Fields[1]);
			if ((MarkName != "shells_hud_out" && !MarkName.starts_with("shells_hud_out_")) || BoneName.empty())
			{
				continue;
			}

			ReloadShellBinding Binding{Animation, MarkName.c_str(), BoneName.c_str(), {}};
			if (Fields.size() >= 3)
			{
				Binding.ShellSection = _Trim(Fields[2]).c_str();
				const shared_str& Section = Binding.ShellSection;
				if (Section.size() && !IsValidShellSection(Section))
				{
					Msg("! [%s]: %s must refer to a SHELL_S_ section with a visual", ReloadShellHudSection.c_str(), Key.c_str());
					continue;
				}
			}
			if (Fields.size() == 4)
			{
				const xr_string& Params = _Trim(Fields[3]);
				const char* Section = Params.c_str();
				if (Params.empty() || !pSettings->section_exist(Section))
				{
					Msg("! [%s]: missing %s parameters [%s]", ReloadShellHudSection.c_str(), Key.c_str(), Section);
					continue;
				}
				if (pSettings->line_exist(Section, "shell_ejection_speed"))
				{
					Binding.Speed = pSettings->r_float(Section, "shell_ejection_speed");
				}
				Binding.Dispersion = pSettings->read_if_exists<float>(Section, "shell_ejection_dispersion_angle", 0.f);
				if ((Binding.Speed && (!_valid(*Binding.Speed) || *Binding.Speed < 0.f)) || !_valid(Binding.Dispersion)
					|| (pSettings->line_exist(Section, "shell_dir") && !ReadShellDirection(Section, Binding.Direction)))
				{
					Msg("! [%s]: invalid shell ejection parameters for %s", Section, Key.c_str());
					continue;
				}
				clamp(Binding.Dispersion, 0.f, 90.f);
			}
			ReloadShellBindings.push_back(Binding);
		}
	}
}

bool CWeapon::HasReloadCasingMark(attachable_hud_item& Hud) const
{
	IKinematicsAnimated* Motions = Hud.m_model_combined ? Hud.m_model->dcast_PKinematicsAnimated() : g_player_hud->GetModel();
	if (Motions == nullptr)
	{
		return false;
	}

	for (const ReloadShellBinding& Binding : ReloadShellBindings)
	{
		// Jam clearing and explicit objects are independent of normal shot ejection.
		if (Binding.ShellSection.size() || IsJamReload(Binding.Animation.c_str()) || IsShotCasing(Binding.Animation.c_str()))
		{
			continue;
		}
		const player_hud_motion* Alias = Hud.m_hand_motions.find_motion(Binding.Animation);
		if (Alias == nullptr || Hud.m_model->LL_BoneID(Binding.Bone) == BI_NONE)
		{
			continue;
		}

		if (std::ranges::any_of(Alias->m_animations, [&](const motion_descr& Clip)
		{
			CMotionDef* Def = Motions->LL_GetMotionDef(Clip.mid);
			return Def && Def->StopAtEnd() && std::ranges::any_of(Def->marks, [&Binding](const motion_marks& Mark)
			{
				return Mark.name == Binding.Mark && !Mark.is_empty();
			});
		}))
		{
			return true;
		}
	}
	return false;
}

void CWeapon::LoadFireParams		(const char* section)
{
	cam_recoil.Dispersion = deg2rad( pSettings->r_float( section,"cam_dispersion" ) ); 
	cam_recoil.DispersionInc = 0.0f;

	if ( pSettings->line_exist( section, "cam_dispersion_inc" ) )	{
		cam_recoil.DispersionInc = deg2rad( pSettings->r_float( section, "cam_dispersion_inc" ) ); 
	}
	
	zoom_cam_recoil.Dispersion		= cam_recoil.Dispersion;
	zoom_cam_recoil.DispersionInc	= cam_recoil.DispersionInc;

	if ( pSettings->line_exist( section, "zoom_cam_dispersion" ) )	{
		zoom_cam_recoil.Dispersion		= deg2rad( pSettings->r_float( section, "zoom_cam_dispersion" ) ); 
	}
	if ( pSettings->line_exist( section, "zoom_cam_dispersion_inc" ) )	{
		zoom_cam_recoil.DispersionInc	= deg2rad( pSettings->r_float( section, "zoom_cam_dispersion_inc" ) ); 
	}

	CShootingObject::LoadFireParams(section);
};

void CWeapon::LoadRecoilPatterns(const char* section)
{
	LoadBulletPattern(section, "hipfire_pattern", m_hipfire_pattern);
	m_hipfire_pattern.name = "hipfire";

	cam_recoil.Pattern.Factor = READ_IF_EXISTS(pSettings, r_float, section, "pattern_factor", 0.035f);
	cam_recoil.Pattern.FactorAgility = READ_IF_EXISTS(pSettings, r_float, section, "pattern_factor_agility", 1.0f);
	cam_recoil.Pattern.FactorAgilityVel = READ_IF_EXISTS(pSettings, r_float, section, "pattern_factor_agility_vel", 3.0f);
	cam_recoil.Pattern.FactorAgilityAccel = READ_IF_EXISTS(pSettings, r_float, section, "pattern_factor_agility_accel", 1.0f);
	cam_recoil.Pattern.FactorAgilityCrouch = READ_IF_EXISTS(pSettings, r_float, section, "pattern_factor_agility_crouch", 0.95f);
	cam_recoil.Pattern.FactorAgilityCrouchNoAcc = READ_IF_EXISTS(pSettings, r_float, section, "pattern_factor_agility_crouch_no_acc", 0.95f);
	cam_recoil.Pattern.Stiffness = READ_IF_EXISTS(pSettings, r_float, section, "pattern_stiffness", 800.0f);
	cam_recoil.Pattern.Damping = READ_IF_EXISTS(pSettings, r_float, section, "pattern_damping", 40.0f);
	cam_recoil.Pattern.Impulse = READ_IF_EXISTS(pSettings, r_float, section, "pattern_impulse", 35.0f);
	cam_recoil.Pattern.Loop = READ_IF_EXISTS(pSettings, r_bool, section, "pattern_loop", true);
	cam_recoil.Pattern.ReturnSpeed = READ_IF_EXISTS(pSettings, r_float, section, "pattern_return_speed", 5.0f);
	cam_recoil.Pattern.ReturnEnable = READ_IF_EXISTS(pSettings, r_bool, section, "pattern_return_enable", true);


	cam_recoil.Pattern.RandomOffsetEnable =
		READ_IF_EXISTS(pSettings, r_bool, section, "pattern_random_enable", false);

	if (cam_recoil.Pattern.RandomOffsetEnable)
	{
		Fvector2 pattern_random_x =
			READ_IF_EXISTS(pSettings, r_fvector2, section, "pattern_random_x", Fvector2().set(0, 0));
		Fvector2 pattern_random_y =
			READ_IF_EXISTS(pSettings, r_fvector2, section, "pattern_random_y", Fvector2().set(0, 0));


		cam_recoil.Pattern.RandomOffsetX.x = pattern_random_x.x;
		cam_recoil.Pattern.RandomOffsetX.y = pattern_random_x.y;

		cam_recoil.Pattern.RandomOffsetY.x = pattern_random_y.x;
		cam_recoil.Pattern.RandomOffsetY.y = pattern_random_y.y;
	}


	zoom_cam_recoil.Pattern.Factor = READ_IF_EXISTS(pSettings, r_float, section, "zoom_pattern_factor", 0.025f);
	zoom_cam_recoil.Pattern.FactorAgility = READ_IF_EXISTS(pSettings, r_float, section, "zoom_pattern_factor_agility", 1.0f);
	zoom_cam_recoil.Pattern.FactorAgilityVel = READ_IF_EXISTS(pSettings, r_float, section, "zoom_pattern_factor_agility_vel", 3.50f);
	zoom_cam_recoil.Pattern.FactorAgilityAccel = READ_IF_EXISTS(pSettings, r_float, section, "zoom_pattern_factor_agility_accel", 1.0f);
	zoom_cam_recoil.Pattern.FactorAgilityCrouch = READ_IF_EXISTS(pSettings, r_float, section, "zoom_pattern_factor_agility_crouch", 0.9f);
	zoom_cam_recoil.Pattern.FactorAgilityCrouchNoAcc = READ_IF_EXISTS(pSettings, r_float, section, "zoom_pattern_factor_agility_crouch_no_acc", 0.85f);
	zoom_cam_recoil.Pattern.Stiffness = READ_IF_EXISTS(pSettings, r_float, section, "zoom_pattern_stiffness", 800.0f);
	zoom_cam_recoil.Pattern.Damping = READ_IF_EXISTS(pSettings, r_float, section, "zoom_pattern_damping", 40.0f);
	zoom_cam_recoil.Pattern.Impulse = READ_IF_EXISTS(pSettings, r_float, section, "zoom_pattern_impulse", 35.0f);
	zoom_cam_recoil.Pattern.Loop = READ_IF_EXISTS(pSettings, r_bool, section, "zoom_pattern_loop", true);
	zoom_cam_recoil.Pattern.ReturnSpeed = READ_IF_EXISTS(pSettings, r_float, section, "zoom_pattern_return_speed", 5.0f);
	zoom_cam_recoil.Pattern.ReturnEnable = READ_IF_EXISTS(pSettings, r_bool, section, "zoom_pattern_return_enable", true);

	zoom_cam_recoil.Pattern.RandomOffsetEnable =
		READ_IF_EXISTS(pSettings, r_bool, section, "zoom_pattern_random_enable", false);

	if (zoom_cam_recoil.Pattern.RandomOffsetEnable)
	{
		Fvector2 zoom_pattern_random_x =
			READ_IF_EXISTS(pSettings, r_fvector2, section, "zoom_pattern_random_x", Fvector2().set(0, 0));
		Fvector2 zoom_pattern_random_y =
			READ_IF_EXISTS(pSettings, r_fvector2, section, "zoom_pattern_random_y", Fvector2().set(0, 0));


		zoom_cam_recoil.Pattern.RandomOffsetX.x = zoom_pattern_random_x.x; 
		zoom_cam_recoil.Pattern.RandomOffsetX.y = zoom_pattern_random_x.y; 

		zoom_cam_recoil.Pattern.RandomOffsetY.x = zoom_pattern_random_y.x; 
		zoom_cam_recoil.Pattern.RandomOffsetY.y = zoom_pattern_random_y.y; 
	}

//	Msg("[%s] Recoil patterns loaded: hipfire=%d (factor=%.2f), (factor=%.2f)",
//		section,
//		m_hipfire_pattern.bullet_patterns.size(), cam_recoil.Pattern.Factor, zoom_cam_recoil.Pattern.Factor);
}

void CWeapon::LoadBulletPattern(const char* section, const char* pattern_name, SRecoilPattern& pattern)
{
	pattern.bullet_patterns.clear();
	pattern.current_bullet = 0;

	string512 subsection_name;
	xr_sprintf(subsection_name, "%s_%s", section, pattern_name);

	if (!pSettings->section_exist(subsection_name)) {
//		Msg("!! Recoil pattern subsection not found: %s", subsection_name);
		return;
	}

	string64 LineName;

	for (u32 i = 1; i < 255; i++)
	{
		xr_sprintf(LineName, "bullet_%d", i);

		if (!pSettings->line_exist(subsection_name, LineName))
			break;

		Fvector2 _point= pSettings->r_fvector2(subsection_name, LineName);

		SRecoilPoint point;
		point.x = _point.x;
		point.y = _point.y;

		pattern.bullet_patterns.push_back(point);

//		Msg("Recoil bullet %d: x=%.3f, y=%.3f", i, point.x, point.y);
	}

//	Msg("Loaded %d recoil bullets from subsection %s",
//		pattern.bullet_patterns.size(), subsection_name);
}

bool CWeapon::net_Spawn(CSE_Abstract* DC)
{
	bool bResult = inherited::net_Spawn(DC);
	CSE_Abstract* e = (CSE_Abstract*)(DC);
	CSE_ALifeItemWeapon* E = e->cast_item_weapon();


    if (IsGrenadeMode())
	{
		AmmoElapsed.MagazineElapsed = E->a_elapsed.GrenadesElapsed;
		AmmoType.MagazineType = E->a_ammo_type.GrenadeType;
		AmmoElapsed.GrenadeElapsed = E->a_elapsed.MagazineElapsed;
		AmmoType.GrenadeType = E->a_ammo_type.MagazinedType;
	}
	else
	{
		AmmoElapsed.MagazineElapsed = E->a_elapsed.MagazineElapsed;
		AmmoType.MagazineType = E->a_ammo_type.MagazinedType;
		AmmoElapsed.GrenadeElapsed = E->a_elapsed.GrenadesElapsed;
		AmmoType.GrenadeType = E->a_ammo_type.GrenadeType;
	}

	m_flagsAddOnState = E->m_addon_flags.get();
	SetState(E->wpn_state);
	SetNextState(E->wpn_state);
	bMisfire = E->misfire;

	if (E->rt_zoom_factor == 0.0f)
	{
		m_fRTZoomFactor = m_zoom_params.m_fScopeZoomFactor;
	}
	else
	{
		m_fRTZoomFactor = E->rt_zoom_factor;
	}

	if (E->cur_scope < m_scopes.size())
	{
		m_cur_scope = E->cur_scope;
	}
	else if (m_eScopeStatus == ALife::eAddonAttachable && m_cur_scope >= m_scopes.size())
	{
		m_cur_scope = 0;
		m_flagsAddOnState &= ~CSE_ALifeItemWeapon::eWeaponAddonScope;
	}

	m_DefaultCartridge.Load(m_ammoTypes[AmmoType.MagazineType].c_str(), AmmoType.MagazineType);
	if (AmmoElapsed.MagazineElapsed)
	{
		m_fCurrentCartirdgeDisp = m_DefaultCartridge.param_s.kDisp;
		for (int i = 0; i < AmmoElapsed.MagazineElapsed; ++i)
		{
			m_magazine.push_back(m_DefaultCartridge);
		}
	}

	iAmmoChamberElapsed = E->a_chamber_elapsed;
	m_ChamberAmmoType = E->chamber_ammo_type;

	if (m_bAmmoInChamber)
	{
		m_DefaultCartridgeInChamber.Load(*getAmmoTypes()[m_ChamberAmmoType], u8(m_ChamberAmmoType));
		if (iAmmoChamberElapsed)
		{
			m_fCurrentCartirdgeDisp = m_DefaultCartridgeInChamber.param_s.kDisp;
			for (int i = 0; i < iAmmoChamberElapsed; ++i)
			{
				m_chamber.push_back(m_DefaultCartridgeInChamber);
			}
		}
	}
	else
	{
		m_chamber.clear();
		iAmmoChamberElapsed = 0;
		iChamberSize = 0;
	}

	GiveAmmoFromMagToChamber();

	UpdateAltScope();
	UpdateAddonsVisibility();
	UpdateHUDAddonsVisibility();
	ProcessScope();
	InitAddons();

	if (TLiteAmmoBones* LiteAmmoBones = GetComponent<TLiteAmmoBones>())
	{
		LiteAmmoBones->UpdateLiteAmmoBones(this, GetCurrentElapsed() + iAmmoChamberElapsed);
	}

	if (TAmmoBones* AmmoBones = GetComponent<TAmmoBones>())
	{
		AmmoBones->UpdateAmmoBones(this, AmmoElapsed.MagazineElapsed, GetTargetAmmoType());
	}

	if (TGrenadeLauncherAmmoBones* GLAmmoBones = GetComponent<TGrenadeLauncherAmmoBones>())
	{
		GLAmmoBones->UpdateGLAmmoBones(this, GetTargetAmmoType(true));
	}

	m_dwWeaponIndependencyTime = 0;

	VERIFY((u32)AmmoElapsed.MagazineElapsed == m_magazine.size());
	m_bAmmoWasSpawned = false;

	SpatialComponent->type |= ESPATIAL_TYPE::WEAPON;
	return bResult;
}

void CWeapon::net_Destroy()
{
	WeaponOwner = nullptr;
	OwnerWeaponModifiers = &WeaponModifiers::DefaultCoefficients;
	UseSinglePlayerHitPower = false;
	inherited::net_Destroy();

	//удалить эффекты вспышки от выстрела
	DestroyEffects();

	m_magazine.clear();
	m_chamber.clear();
}

bool CWeapon::IsUpdating()
{	
	bool bIsActiveItem = m_pInventory && m_pInventory->ActiveItem()==this;
	return bIsActiveItem || bWorking;// || IsPending() || getVisible();
}

void CWeapon::net_Export(NET_Packet& P)
{
	inherited::net_Export	(P);

	P.w_float_q8			(GetCondition(),0.0f,1.0f);


	u8 need_upd				= IsUpdating() ? 1 : 0;
	P.w_u8					(need_upd);
	P.w_u16(AmmoElapsed.MagazineElapsed);
	P.w_u16(AmmoElapsed.GrenadeElapsed);
	P.w_u8					(m_flagsAddOnState);
	P.w_u8					(AmmoType.data);
	P.w_u8					((u8)GetState());
	P.w_u8					((u8)IsZoomed());
	P.w_u8					((u8)bMisfire);
	P.w_float				(m_fRTZoomFactor);
	P.w_u8					((u8)m_cur_scope);
	P.w_u8					((u8)m_ChamberAmmoType);
	P.w_u16					((u16)iAmmoChamberElapsed);
}

void CWeapon::net_Import(NET_Packet& P)
{
	inherited::net_Import(P);

	float _cond;
	P.r_float_q8(_cond, 0.0f, 1.0f);
	SetCondition(_cond);

	u8 flags = 0;
	P.r_u8(flags);

	P.r_u16(AmmoElapsed.MagazineElapsed);
	P.r_u16(AmmoElapsed.GrenadeElapsed);

	u8 NewAddonState;
	P.r_u8(NewAddonState);

	m_flagsAddOnState = NewAddonState;

	UpdateAddonsVisibility();
	UpdateHUDAddonsVisibility();
	ProcessScope();

	u8 wstate;
	P.r_u8(AmmoType.data);
	P.r_u8(wstate);

	u8 Zoom;
	P.r_u8(Zoom);

	u8 Misfire;
	P.r_u8(Misfire);
	bMisfire = Misfire;

	float RTZoom;
	P.r_float(RTZoom);
	m_fRTZoomFactor = RTZoom;

	u8 scope;
	P.r_u8(scope);
	m_cur_scope = scope;

	u8 chamber_type;
	P.r_u8(chamber_type);
	m_ChamberAmmoType = chamber_type;

	u16 chamber_ammo_elapsed = 0;
	P.r_u16(chamber_ammo_elapsed);

	if (H_Parent() && H_Parent()->Remote())
	{
		if (Zoom)
		{
			OnZoomIn();
		}
		else
		{
			OnZoomOut();
		}
	};
	switch (wstate)
	{
		case eFire:
		case eFire2:
		case eSwitch:
		case eReload:
		{
		}
		break;
		default:
		{
			SetAmmoElapsed(AmmoElapsed.MagazineElapsed);
			if (m_bAmmoInChamber)
			{
				SetChamberAmmoElapsed(chamber_ammo_elapsed);
				GiveAmmoFromMagToChamber();
			}
		}
		break;
	}

	VERIFY((u32)AmmoElapsed.MagazineElapsed == m_magazine.size());
}

void CWeapon::save(NET_Packet& output_packet)
{
	inherited::save(output_packet);
	// Keep the legacy client-data layout; net_Spawn restores full counts from the server entity.
	const u16 PackedAmmo = static_cast<u16>(std::min<u16>(AmmoElapsed.MagazineElapsed, 255) | (std::min<u16>(AmmoElapsed.GrenadeElapsed, 255) << 8));
	save_data(PackedAmmo, output_packet);
	save_data(iAmmoChamberElapsed, output_packet);
	save_data(m_cur_scope, output_packet);
	save_data(m_flagsAddOnState, output_packet);
	save_data(AmmoType.data, output_packet);
	save_data(m_ChamberAmmoType, output_packet);
	save_data(m_zoom_params.m_bIsZoomModeNow, output_packet);
	save_data(m_bTacticalTorchStatus, output_packet);
	save_data(m_bJustAfterReload, output_packet);
	save_data(m_LastShotAmmoType, output_packet);
	save_data(m_lens_zoom_params.target_position, output_packet);
	save_data(m_lens_night_brightness.cur_step, output_packet);

	save_data(m_bHaveShell, output_packet);
	save_data(m_bNeedPumpState, output_packet);
	save_data(m_bGaussScreen, output_packet);
	save_data(m_bTacticalLaserStatus, output_packet);
}

void CWeapon::load(IReader& input_packet)
{
	inherited::load(input_packet);
	u16 PackedAmmo = 0;
	load_data(PackedAmmo, input_packet);
	AmmoElapsed.MagazineElapsed = PackedAmmo & 0xff;
	AmmoElapsed.GrenadeElapsed = PackedAmmo >> 8;
	load_data(iAmmoChamberElapsed, input_packet);
	load_data(m_cur_scope, input_packet);
	load_data(m_flagsAddOnState, input_packet);
	load_data(AmmoType.data, input_packet);
	load_data(m_ChamberAmmoType, input_packet);
	load_data(m_zoom_params.m_bIsZoomModeNow, input_packet);
	load_data(m_bTacticalTorchStatus, input_packet);
	load_data(m_bJustAfterReload, input_packet);
	load_data(m_LastShotAmmoType, input_packet);
	load_data(m_lens_zoom_params.target_position, input_packet);
	load_data(m_lens_night_brightness.lens_night_brightness_saved_step, input_packet);

	load_data(m_bHaveShell, input_packet);
	load_data(m_bNeedPumpState, input_packet);
	load_data(m_bGaussScreen, input_packet);
	load_data(m_bTacticalLaserStatus, input_packet);

	if (m_zoom_params.m_bIsZoomModeNow)
	{
		OnZoomIn();
	}
	else
	{
		OnZoomOut();
	}

	UpdateAddonsVisibility();
	UpdateHUDAddonsVisibility();
	ProcessScope();
}

void CWeapon::OnEvent(NET_Packet& P, u16 type)
{
	switch (type)
	{
		case GE_ADDON_CHANGE:
		{
			P.r_u8(m_flagsAddOnState);
			InitAddons();
			UpdateAddonsVisibility();
			UpdateHUDAddonsVisibility();
			ProcessScope();
		}
		break;
		default:
		{
			inherited::OnEvent(P, type);
			break;
		}
	}
};

void CWeapon::shedule_Update	(u32 dT)
{
	PROF_EVENT("CWeapon::shedule_Update")
	// Queue shrink
//	u32	dwTimeCL		= Level().timeServer()-NET_Latency;
//	while ((NET.size()>2) && (NET[1].dwTimeStamp<dwTimeCL)) NET.pop_front();	

	// Inherited
	inherited::shedule_Update	(dT);
}

void CWeapon::OnH_B_Independent	(bool just_before_destroy)
{
	WeaponOwner = nullptr;
	OwnerWeaponModifiers = &WeaponModifiers::DefaultCoefficients;
	UseSinglePlayerHitPower = false;
	RemoveShotEffector			();

	inherited::OnH_B_Independent(just_before_destroy);

	FireEnd						();
	SetPending					(false);
	SwitchState					(eHidden);

	m_strapped_mode				= false;
	m_strapped_mode_rifle = false;
	m_zoom_params.m_bIsZoomModeNow	= false;
	bDisablePrepareAnimation = false;
	m_set_next_ammoType_on_reload = undefined_ammo_type;
	UpdateXForm					();

	if (THudLightLaser* LaserLight = GetComponent<THudLightLaser>())
	{
		LaserLight->UpdateTorchFromObject(this);
	}

	CShootingObject::destroy_particles();

	std::erase_if(g_pGameLevel->scheduled_tasks, [&](const IGame_Level::ScheduledCallbackItem& item)
	{
		return item.item_ptr == this;
	});
}

void CWeapon::OnMoveToRuck(const SInvItemPlace& prev)
{
	inherited::OnMoveToRuck(prev);

	if (THudLightLaser* LaserLight = GetComponent<THudLightLaser>())
	{
		LaserLight->UpdateTorchFromObject(this);
	}
}

void CWeapon::OnH_A_Independent	()
{
	m_dwWeaponIndependencyTime = Level().timeServer();
	inherited::OnH_A_Independent();
	UpdateAddonsVisibility		();
	ProcessScope();
};

void CWeapon::OnH_A_Chield		()
{
	inherited::OnH_A_Chield		();
	WeaponOwner = H_Parent()->cast_entity_alive();
	if (WeaponOwner)
	{
		OwnerWeaponModifiers = &WeaponOwner->WeaponModifierCoefficients;
	}
	else
	{
		OwnerWeaponModifiers = &WeaponModifiers::DefaultCoefficients;
	}
	UseSinglePlayerHitPower = IsGameTypeSingle() && ParentIsActor();
	UpdateAddonsVisibility		();
	ProcessScope();
};

void CWeapon::OnActiveItem ()
{
	//. from Activate
	UpdateAddonsVisibility();
	ProcessScope();
	m_BriefInfo_CalcFrame = 0;

//. Show
	SwitchState					(eShowing);
//-

	bStopReloadSignal = false;
	bDisablePrepareAnimation = false;
	m_set_next_ammoType_on_reload = undefined_ammo_type;

	inherited::OnActiveItem		();
	//если мы занружаемся и оружие было в руках
//.	SetState					(eIdle);
//.	SetNextState				(eIdle);
}

void CWeapon::OnHiddenItem ()
{
	m_BriefInfo_CalcFrame = 0;

	if(IsGameTypeSingle())
		SwitchState(eHiding);
	else
		SwitchState(eHidden);

	OnZoomOut();
	inherited::OnHiddenItem		();

	m_set_next_ammoType_on_reload = undefined_ammo_type;
	bWorking = false;
	bDisablePrepareAnimation = false;
}

bool CWeapon::SendDeactivateItem(bool Force)
{
	return inherited::SendDeactivateItem(Force);
}

void CWeapon::OnH_B_Chield		()
{
	m_dwWeaponIndependencyTime = 0;
	inherited::OnH_B_Chield		();

	OnZoomOut					();
	m_set_next_ammoType_on_reload = undefined_ammo_type;
	bWorking = false;
	SetState(eHidden);
}

extern u32 hud_adj_mode;

void set_pp_effector_factor2(int id, float f);

void CWeapon::UpdateCL()
{
	u32 delta = Device.GetTimeDeltaSafe(_last_update_time);

	bool need_update_hud = false;
	bool isHudItemData = GetHUDmode() && HudItemData() != nullptr;
	
	if (isHudItemData && !bUpdateHUDBonesVisibility)
	{
		bUpdateHUDBonesVisibility = true;
		need_update_hud = true;
	}
	else if (!isHudItemData)
	{
		bUpdateHUDBonesVisibility = false;
	}

	if (need_update_hud)
	{
		ForceUpdateHUD();
	}

	if (THudLightTorch* LightTorch = GetComponent<THudLightTorch>())
	{
		LightTorch->UpdateTorch(this, m_bTacticalTorchStatus);
	}

	if (THudLightLaser* LaserLight = GetComponent<THudLightLaser>())
	{
		LaserLight->UpdateLaser(this, m_bTacticalLaserStatus);
	}

	inherited::UpdateCL		();

	{
		if (m_fRechargeTime > fOneShotTime)
		{
			m_fLastRechargeTime = m_fRechargeTime;
		}
		else
		{
			m_fLastRechargeTime = fOneShotTime;
		}

		if (ParentIsActor())
		{
			float reload_time = std::floor(m_fLastRechargeTime * 1000.0f);
			u32 now_time = Device.GetTimeDeltaSafe(m_iLastShotTime);
			float actor_wpn_loading = now_time / reload_time;
			if (actor_wpn_loading > 1.0f || !isHudItemData)
			{
				actor_wpn_loading = 1.0f;
			}

			Device.hudViewportData.ActorWeaponLoading = actor_wpn_loading;
		}
	}

	//подсветка от выстрела
	UpdateEffects();

	if(!IsGameTypeSingle())
		make_Interpolation		();

	if (!IsZoomed() && m_bIsAimStarted)
		m_bIsAimStarted = false;

	if (ParentIsActor() && m_pInventory && m_pInventory->ActiveItem() == this)
	{
		if (TWeaponNightVision* NightVision = GetComponent<TWeaponNightVision>())
		{
			const float Factor = GetNightPPEFactor();
			if (!need_renderable() && Factor > EPS)
			{
				if (!NightVision->IsActive())
				{
					NightVision->SwitchNightVision(true);
				}
				set_pp_effector_factor2(effWeaponNightVision, Factor);
			}
			else if (NightVision->IsActive())
			{
				NightVision->SwitchNightVision(false);
			}
		}
	}

	if (AllowBore())
	{
		if (GetNextState() == GetState() && IsGameTypeSingle() && H_Parent() == Level().CurrentEntity())
		{
			CActor* pActor = H_Parent() ? H_Parent()->cast_actor() : nullptr;
			if (pActor != nullptr && !pActor->AnyMove() && !pActor->IsSafemode() && this == pActor->inventory().ActiveItem())
			{
				if (hud_adj_mode == 0 && GetState() == eIdle && (Device.dwTimeGlobal - m_dw_curr_substate_time > 20000) && !IsZoomed() && g_player_hud->attached_item(1) == nullptr)
				{
					SwitchState(eBore);
					ResetSubStateTime();
				}
			}
		}
	}

	if (!!GetHUDmode()) {
		m_current_inertion.lerp(m_base_inertion, m_zoom_inertion, m_zoom_params.m_fZoomRotationFactor);
	}
	else
	{
		CActor* pActor = H_Parent() ? H_Parent()->cast_actor() : nullptr;
		if ((IsZoomed() && m_zoom_params.m_fZoomRotationFactor <= 1.f) ||
			(!IsZoomed() && m_zoom_params.m_fZoomRotationFactor > 0.f))
		{
			if(pActor && pActor->IsZoomAimingMode())
				m_zoom_params.m_fZoomRotationFactor += Device.fTimeDelta/m_zoom_params.m_fZoomRotateTime;
			else
				m_zoom_params.m_fZoomRotationFactor -= Device.fTimeDelta/m_zoom_params.m_fZoomRotateTime;

			clamp(m_zoom_params.m_fZoomRotationFactor, 0.f, 1.f);
		}
	}

	if (m_zoom_params.m_sUseBinocularVision.size() > 0 && ParentIsActor() && IsZoomed() && !IsRotatingToZoom())
	{
		if (TBinocularsVision* Vision = GetComponent<TBinocularsVision>())
		{
			Vision->Update(!ScopeUIQuery());
		}
	}

	UpdateLensFactor(delta);

	{
		s32 autoaim_period = GetAutoAimPeriod();
		CActor* pActor = H_Parent() ? H_Parent()->cast_actor() : nullptr;
		if (pActor != nullptr && autoaim_period != 0 && m_bAutoAimNeedAutoShot && pActor->IsActionKeyPressedInGame(EGameActions::kWPN_FIRE) && IsAutoAimHaveTarget()
			&& (m_fRechargeTime > 0.0f && Device.GetTimeDeltaSafe(m_iLastShotTime) > std::floor(m_fLastRechargeTime * 1000.0f) || m_fRechargeTime == 0.0f))
		{
			if (autoaim_period > 0 && Device.GetTimeDeltaSafe(GetAutoAimStartTime()) >= autoaim_period || autoaim_period < 0)
			{
				pActor->SetActorKeyRepeatFlag(ACTOR_DEFS::kfFIRE, true);
			}
		}
	}

	_last_update_time = Device.dwTimeGlobal;
}

void CWeapon::ForceUpdateHUD()
{
	if (HudItemData() == nullptr)
	{
		return;
	}

	UpdateScopePosition();
	UpdateHUDAddonsVisibility();
	ProcessScope();
	u8 type_to_update = m_bUseLastAmmoType && m_LastShotAmmoType != undefined_ammo_type ? m_LastShotAmmoType : GetTargetAmmoType();

	if (TAmmoBones* AmmoBones = GetComponent<TAmmoBones>())
	{
		AmmoBones->UpdateAmmoBones(this, AmmoElapsed.MagazineElapsed, type_to_update);
	}

	if (TShellBones* ShellBones = GetComponent<TShellBones>())
	{
		ShellBones->UpdateShellBones(this, m_LastShotAmmoType != undefined_ammo_type ? m_LastShotAmmoType : GetTargetAmmoType());
	}

	if (TLiteAmmoBones* LiteAmmoBones = GetComponent<TLiteAmmoBones>())
	{
		LiteAmmoBones->UpdateLiteAmmoBones(this, GetCurrentElapsed() + iAmmoChamberElapsed);
	}

	if (TMagAmmoBones* MagAmmoBones = GetComponent<TMagAmmoBones>())
	{
		MagAmmoBones->UpdateMagAmmoBones(this, type_to_update);
	}

	if (TGrenadeLauncherAmmoBones* GLAmmoBones = GetComponent<TGrenadeLauncherAmmoBones>())
	{
		GLAmmoBones->UpdateGLAmmoBones(this, GetTargetAmmoType(true));
	}

	if (GetState() == eShowing || GetState() == eIdle)
	{
		UpdateBonePartAnimations();
	}
}

void CWeapon::LoadUpgradeBonesToHide(const char* section, const char* line)
{
	if (!pSettings->section_exist(section))
		return;

	if (!!pSettings->line_exist(section, line))
	{
		const char*	S = pSettings->r_string(section, line);
		if (S && S[0])
		{
			string128 _Item = "";
			int count = _GetItemCount(S);
			for (int it = 0; it < count; ++it)
			{
				_GetItem(S, it, _Item);
				m_bShowBonesUpgToHide.push_back(_Item);
			}
		}
	}
}

void CWeapon::ProcessScope()
{
	xr_vector<shared_str> Scopes;
	for (u32 Index = 0; Index < m_scopes.size(); ++Index)
	{
		Scopes.push_back(GetScopeSection(Index));
	}
	const bool HasScope = IsScopeAttached() && get_ScopeStatus() == 2;
	const shared_str AttachedScope = HasScope ? GetScopeSection(m_cur_scope) : shared_str();
	IKinematics* Model = Visual()->dcast_PKinematics();
	R_ASSERT(Model);
	WeaponBoneVisibility::VisitScopeBones(Scopes, HasScope ? AttachedScope.c_str() : nullptr, m_bScopeHideBones, m_bScopeShowBones,
		[&](const shared_str& Bone, bool IsVisible, bool IsRecursive)
		{
			WeaponBoneVisibility::SetBone(*Model, Bone, IsVisible, IsRecursive);
			if (HudItemData())
			{
				HudItemData()->set_bone_visible(Bone, IsVisible, true);
			}
		});
	// Showing a previously hidden scope leaves its zero-scale matrix until the skeleton is recalculated.
	// Restore it before collision queries can disable the scope's bone shape.
	Model->CalculateBones_Invalidate();
	Model->CalculateBones(true);
}

void CWeapon::HideOneUpgradeLevel(const char* section)
{
	WeaponBoneVisibility::CollectUpgradeBones(section, m_bShowBonesUpgToHide);
}

bool CWeapon::need_renderable()
{
	return !(IsZoomed() && ZoomTexture() && !IsRotatingToZoom() && m_zoom_params.m_fZoomRotationFactor2 == 0.0f && !IsHudModelForceUnhide());
}

void CWeapon::renderable_Render		()
{
	UpdateXForm				();

	//нарисовать подсветку

	RenderLight				();	

	inherited::renderable_Render	();
}

void CWeapon::signal_HideComplete()
{
	if(H_Parent()) 
		setVisible			(false);
	SetPending				(false);
}

void CWeapon::SetDefaults()
{
	SetPending			(false);

	m_flags.set			(FUsingCondition, true);
	bMisfire			= false;
	m_flagsAddOnState	= 0;
	m_zoom_params.m_bIsZoomModeNow	= false;
}

void CWeapon::UpdatePosition(const Fmatrix& trans)
{
	Position().set(trans.c);

	if (m_strapped_mode || m_strapped_mode_rifle)
	{
		XFORM().mul(trans, m_StrapOffset.GetXFORM());
	}
	else
	{
		XFORM().mul(trans, m_ActiveOffset.GetXFORM());
	}

	VERIFY(!fis_zero(DET(renderable.xform)));
}

void CWeapon::UpdatePosition_alt(const Fmatrix& trans)
{
	Position().set(trans.c);

	if (m_strapped_mode || m_strapped_mode_rifle)
	{
		XFORM().mul(trans, m_StrapOffsetAlt.GetXFORM());
	}
	else
	{
		XFORM().mul(trans, m_ActiveOffset.GetXFORM());
	}

	VERIFY(!fis_zero(DET(renderable.xform)));
}

bool CWeapon::Action(u16 cmd, u32 flags) 
{
	if(inherited::Action(cmd, flags)) return true;

	
	switch(cmd) 
	{
		case kWPN_FIRE:
			{
				if (m_pInventory != nullptr && m_pInventory->IsSlotBlocked(this))
				{
					return false;
				}

				if (IsTriStateReload() && GetState() == eReload && (m_sub_state == eSubstateReloadInProcess || m_bAddCartridgeInOpen && m_sub_state == eSubstateReloadBegin) && flags & CMD_START)
				{
					bStopReloadSignal = true;
					return true;
				}

				if (IsPending())		
				{
					return false;
				}

				if (flags & CMD_START && ParentIsActor())
				{
					if ((GetCurrentElapsed(IsGrenadeMode()) + (IsGrenadeMode() ? 0 : iAmmoChamberElapsed) == 0) && (GetNextState() == eSprintStart || GetNextState() == eSprintEnd || m_bSwitchSprint) && !IsPending())
					{
						return false;
					}

					if (CActor* pActor = H_Parent()->cast_actor())
					{
						if (pActor->IsSafemode())
						{
							return false;
						}
					}
				}

				if (flags&CMD_START) 
				{
					m_bAutoAimNeedReleaseShot = false;
					m_bAutoAimNeedAutoShot = false;
					m_bAutoAimShooted = false;
					FireStart();
					SetAutoAimStartTime(Device.dwTimeGlobal);
				}
				else
				{
					FireEnd();

					if (m_bAutoAimShotAfterKeyReleased)
					{
						if (!m_bAutoAimShooted)
						{
							if (IsAutoAimHaveTarget() || Device.GetTimeDeltaSafe(GetAutoAimStartTime()) >= GetAutoAimPeriod())
							{
								m_bAutoAimNeedReleaseShot = true;
								FireStart();
							}
						}
					}
				}

				return true;
			} 
		case kWPN_NEXT: 
		{
			return SwitchAmmoType(flags);
		}break;
		case kWPN_ZOOM_ALTER:
		{
			if (flags & CMD_START && m_AlterZoomAllowed && !IsPending() && (GetState() == eIdle || GetState() == eFire) && !IsGrenadeMode())
			{
				m_zoom_params.m_bIsAltZoomModeNow = !m_zoom_params.m_bIsAltZoomModeNow;
				return true;
			}
		}break;
		case kQUICK_KICK:
		{
			if (!m_eAnimationsFlags.test(EAnimationsFlags::af_kick))
			{
				return false;
			}

			const bool test = m_fast_kick_params.bBlockQK || m_fast_kick_params.bBlockQKScp && IsScopeAttached() || m_fast_kick_params.bBlockQKSil && IsSilencerAttached() ||
			m_fast_kick_params.bBlockQKGL && IsGrenadeLauncherAttached() || m_fast_kick_params.bBlockQKGLM && IsGrenadeMode();

			if (test)
			{
				return false;
			}

			if (!IsPending() && GetState() != eFire && !IsZoomed())
			{
				SwitchState(eKick);
			}

			return true;
		}break;
		case kSAFEMODE:
		{
			if (flags & CMD_START && ParentIsActor() && AllowSafemode())
			{
				if (CActor* pActor = H_Parent()->cast_actor())
				{
					ResetSubStateTime();

					if (m_eAnimationsFlags.test(EAnimationsFlags::af_safemode_in_out))
					{
						SwitchState(eSafemodeSwitch);
					}
					else
					{
						bool cur_status = pActor->IsSafemode();
						if (m_sSafemodeBlendParams[0].has_motion && m_sSafemodeBlendParams[1].has_motion && m_sSafemodeBlendParams[2].has_motion)
						{
							if (cur_status)
							{
								bool Mix = !IsBlendAnmActive(m_sSafemodeBlendParams[2].camera_name);
								PlayBlendAnm(m_sSafemodeBlendParams[2].camera_name, m_sSafemodeBlendParams[2].speed_power.x, m_sSafemodeBlendParams[2].speed_power.y,
									m_sSafemodeBlendParams[2].blend_params, false, Mix, true, 2, 0, script_layer::EBlendLayers::eSafemodeOut);
							}
							else
							{
								PlayBlendAnm(m_sSafemodeBlendParams[0].camera_name, m_sSafemodeBlendParams[0].speed_power.x, m_sSafemodeBlendParams[0].speed_power.y,
									m_sSafemodeBlendParams[0].blend_params, false, false, true, 2, 0, script_layer::EBlendLayers::eSafemodeIn);
							}
						}

						if (m_eSoundsFlags2.test(ESoundsFlags2::sf_safemode_in_out))
						{
							PlaySound(cur_status ? "sndSafemodeOut" : "sndSafemodeIn", get_LastFP());
						}

						if (m_safemode_cams[0].size() > 0 && m_safemode_cams[1].size() > 0)
						{
							StartCamEffector(m_safemode_cams[cur_status ? 1 : 0]);
						}

						pActor->SetSafemodeStatus(!cur_status);
					}
					return true;
				}
			}
			break;
		}
		case kWPN_ZOOM:
		{
			return SwitchZoom(flags);
		}break;
		case kBRIGHTNESS_PLUS:
		case kBRIGHTNESS_MINUS:
		{
			if ((flags & CMD_START) && !IsAltZoomed() && IsZoomEnabled() && IsZoomed() && GetState() == eIdle && !IsActionProcessing())
			{
				ChangeNightBrightness(cmd == kBRIGHTNESS_MINUS  ? -1 : 1);
				return true;
			}
		}break;
		case kWPN_ZOOM_INC:
		case kWPN_ZOOM_DEC:
		{
			if (!IsAltZoomed() && IsZoomEnabled() && IsZoomed() && (flags & CMD_START))
			{

				if (cmd == kWPN_ZOOM_INC)
				{
					ZoomInc();
				}
				else
				{
					ZoomDec();
				}
				return true;
			}
		}break;
	}

	return false;
}

bool CWeapon::SwitchZoom(u32 flags)
{
	if (!IsZoomEnabled())
	{
		return false;
	}

	CActor* pActor = H_Parent() != nullptr ? H_Parent()->cast_actor() : nullptr;

	if (!pActor)
	{
		return false;
	}

	bool result = false;

	if (CurrentGameUI() && CurrentGameUI()->TopInputReceiver())
	{
		if (IsZoomed())
		{
			OnZoomOut();
		}

		return false;
	}

	if (flags & CMD_START)
	{
		if (b_toggle_weapon_aim)
		{
			if (IsZoomed())
			{
				if (CanLeaveAimNow())
				{
					OnZoomOut();
					result = true;
				}
				else
				{
					pActor->SetActorKeyRepeatFlag(kfUNZOOM, true);
				}
			}
			else if (CanAimNow())
			{
				if (GetState() != eHiding && (m_bAimActions && !m_eAnimationsFlags.test(EAnimationsFlags::af_aim_in_out) || !IsPending()))
				{
					OnZoomIn();
					result = true;
				}
			}
			else if (pActor->GetMovementState(eReal) & mcSprint)
			{
				pActor->SetMovementState(eWishful, mcSprint, false);
			}
		}
		else if (CanAimNow())
		{
			if (GetState() != eHiding && (m_bAimActions && !m_eAnimationsFlags.test(EAnimationsFlags::af_aim_in_out) || !IsPending()))
			{
				OnZoomIn();
				result = true;
			}
		}
		else if (pActor->GetMovementState(eReal) & mcSprint)
		{
			pActor->SetMovementState(eWishful, mcSprint, false);
		}
	}
	else if (!b_toggle_weapon_aim)
	{
		if (CanLeaveAimNow())
		{
			OnZoomOut();
			result = true;
		}
		else
		{
			pActor->SetActorKeyRepeatFlag(kfUNZOOM, true);
		}
	}

	if (result)
	{
		if (pActor->IsSafemode())
		{
			OnSafemodeOut();
			pActor->SetSafemodeStatus(false);
		}

		const u8 NextState = GetNextState();

		if (!m_sAimBlendParams[0].has_motion && NextState != eIdle && NextState != eSuicide && NextState != eSuicideStop)
		{
			SwitchState(eIdle);
			StopShooting();
		}
	}

	return result;
}

bool CWeapon::SwitchAmmoType(u32 flags)
{
	if (OnClient() || !(flags & CMD_START))
	{
		return false;
	}

	if (DisableGrenadeChange && (IsGrenadeMode() || cast_weapon_rg6() && !m_bTriStateReload) && AmmoElapsed.MagazineElapsed > 0)
	{
		return false;
	}

	if (IsMisfire() && !IsGrenadeMode())
	{
		return false;
	}

	if (m_bBlockReload && (IsPending() || GetState() == eFire))
	{
		return false;
	}

	if (IsTriStateReload() && AmmoElapsed.MagazineElapsed == iMagazineSize)
	{
		return false;
	}

	const static bool isDelayedWeaponActions = EngineExternal()[EEngineExternalGame::EnableDelayedWeaponActions];

	if (!isDelayedWeaponActions && IsPending())
	{
		return false;
	}

	if (m_fRechargeTime > 0.0f && Device.GetTimeDeltaSafe(m_iLastShotTime) < std::floor(m_fLastRechargeTime * 1000.0f))
	{
		return false;
	}

	u8 l_newType = AmmoType.MagazineType;
	bool b1, b2;
	do
	{
		l_newType = (l_newType + 1) % (u8)m_ammoTypes.size();
		b1 = (l_newType != AmmoType.MagazineType);
		b2 = unlimited_ammo() ? false : (!m_pInventory->GetAny(m_ammoTypes[l_newType].c_str()));
	} while (b1 && b2);

	if (l_newType != AmmoType.MagazineType)
	{
		m_set_next_ammoType_on_reload = l_newType;
		if (OnServer() && SetKeyRepeatFlag(ACTOR_DEFS::EActorKeyflags::kfNEXTAMMO))
		{
			Reload();
		}
	}

	return true;
}

void CWeapon::Set_PDM_Base(float value)
{
	m_pdm.m_fPDM_disp_base = value;
}

void CWeapon::Set_PDM_Vel_F(float value)
{
	m_pdm.m_fPDM_disp_vel_factor = value;
}

void CWeapon::Set_PDM_Accel_F(float value)
{
	m_pdm.m_fPDM_disp_accel_factor = value;
}

void CWeapon::Set_PDM_Crouch(float value)
{
	m_pdm.m_fPDM_disp_crouch = value;
}

void CWeapon::Set_PDM_Crouch_NA(float value)
{
	m_pdm.m_fPDM_disp_crouch_no_acc = value;
}

void CWeapon::setCrosshairInertion(float value)
{
	m_crosshair_inertion = value;
}

void CWeapon::SpawnAmmo(u32 boxCurr, const char* ammoSect, u32 ParentID) 
{
	if(!m_ammoTypes.size())			return;
	if (OnClient())					return;
	m_bAmmoWasSpawned				= true;
	
	int l_type						= 0;
	l_type							%= m_ammoTypes.size();

	if(!ammoSect) ammoSect			= m_ammoTypes[l_type].c_str(); 
	
	++l_type; 
	l_type							%= m_ammoTypes.size();

	CObject* parentObj = nullptr;
	if (ParentID != 0xffffffff)
	{
		parentObj = Level().Objects.net_Find((u16)ParentID);
	}
	if (!parentObj)
	{
		parentObj = H_Parent();
	}
	CGameObject* parentGO = parentObj ? parentObj->cast_game_object() : nullptr;

	CSE_Abstract *D					= F_entity_Create(ammoSect);

	{	
		CSE_ALifeItemAmmo *l_pA		= D->cast_item_ammo();
		R_ASSERT					(l_pA);
		l_pA->m_boxSize				= (u16)pSettings->r_s32(ammoSect, "box_size");
		D->s_name					= ammoSect;
		D->set_name_replace			("");
		D->s_RP						= 0xff;
		D->ID						= 0xffff;
		R_ASSERT					(parentObj);
		D->ID_Parent				= (u16)parentObj->ID();

		D->ID_Phantom				= 0xffff;
		D->s_flags.assign			(M_SPAWN_OBJECT_LOCAL);
		D->RespawnTime				= 0;

		if (parentGO)
		{
			D->o_Position			= parentGO->Position();
			l_pA->m_tNodeID			= parentGO->ai_location().level_vertex_id();
			l_pA->m_tGraphID			= parentGO->ai_location().game_vertex_id();
		}
		else
		{
			D->o_Position			= Position();
			l_pA->m_tNodeID			= g_dedicated_server ? u32(-1) : ai_location().level_vertex_id();
		}

		if(boxCurr == 0xffffffff) 	
			boxCurr					= l_pA->m_boxSize;

		while(boxCurr) 
		{
			l_pA->a_elapsed			= (u16)(boxCurr > l_pA->m_boxSize ? l_pA->m_boxSize : boxCurr);
			NET_Packet				P;
			D->Spawn_Write			(P, true);
			Level().Send			(P,net_flags(true));

			if(boxCurr > l_pA->m_boxSize) 
				boxCurr				-= l_pA->m_boxSize;
			else 
				boxCurr				= 0;
		}
	}
	F_entity_Destroy				(D);
}

void CWeapon::ReturnAmmoToInventory(xr_map<shared_str, u16>& ammo, xr_map<u16, u16>* ammos_to_sync)
{
	if (unlimited_ammo())
	{
		return;
	}

	bool ammoChanged = false;

	for (auto& entry : ammo)
	{
		if (m_pInventory)
		{
			const auto tryFillBox = [&](PIItem item)
			{
				if (!entry.second || !item)
				{
					return;
				}

				if (xr_strcmp(item->object().cNameSect(), *entry.first))
				{
					return;
				}

				CWeaponAmmo* weaponAmmo = item->cast_weapon_ammo();
				if (!weaponAmmo || weaponAmmo->m_boxCurr >= weaponAmmo->m_boxSize)
				{
					return;
				}

				const u16 freeSlots = weaponAmmo->m_boxSize - weaponAmmo->m_boxCurr;
				const u16 addCount = (freeSlots < entry.second) ? freeSlots : entry.second;
				weaponAmmo->m_boxCurr = weaponAmmo->m_boxCurr + addCount;
				weaponAmmo->SetDropManual(false);
				entry.second = entry.second - addCount;
				ammoChanged = true;

				if (Level().Server)
				{
					if (CSE_Abstract* seObject = Level().Server->ID_to_entity(weaponAmmo->ID()))
					{
						if (CSE_ALifeItemAmmo* seAmmo = seObject->cast_item_ammo())
						{
							seAmmo->a_elapsed = weaponAmmo->m_boxCurr;
						}
					}
				}

				if (ammos_to_sync && !IsGameTypeSingle())
				{
					(*ammos_to_sync)[weaponAmmo->ID()] = weaponAmmo->m_boxCurr;
				}
			};

			for (PIItem item : m_pInventory->m_belt)
			{
				tryFillBox(item);
			}
			for (PIItem item : m_pInventory->m_ruck)
			{
				tryFillBox(item);
			}
		}

		if (entry.second)
		{
			u32 parentId = 0xffffffff;
			if (CObject* parent = H_Parent())
			{
				parentId = parent->ID();
			}
			SpawnAmmo(entry.second, *entry.first, parentId);
		}
	}

	if (ammoChanged && m_pInventory)
	{
		m_pInventory->InvalidateState();
		m_pInventory->CalcTotalWeight();
	}
}

void CWeapon::SetAmmoMagSize(int size)
{
	iMagazineSize = size;
}

int CWeapon::GetSuitableAmmoTotal( bool use_item_to_spawn ) const
{
	int ae_count = AmmoElapsed.MagazineElapsed + iAmmoChamberElapsed;
	if ( !m_pInventory )
	{
		return ae_count;
	}

	//чтоб не делать лишних пересчетов
	if ( m_pInventory->ModifyFrame() <= m_BriefInfo_CalcFrame )
	{
		return ae_count + m_iAmmoCurrentTotal;
	}
	m_BriefInfo_CalcFrame = Device.dwFrame;

	m_iAmmoCurrentTotal = 0;
	for ( u8 i = 0; i < u8(m_ammoTypes.size()); ++i ) 
	{
		m_iAmmoCurrentTotal += GetAmmoCount_forType( m_ammoTypes[i] );

		if ( !use_item_to_spawn )
		{
			continue;
		}
		if ( !inventory_owner().item_to_spawn() )
		{
			continue;
		}
		m_iAmmoCurrentTotal += inventory_owner().ammo_in_box_to_spawn();
	}
	return ae_count + m_iAmmoCurrentTotal;
}

int CWeapon::GetAmmoCount( u8 ammo_type ) const
{
	VERIFY( m_pInventory );
	R_ASSERT( ammo_type < m_ammoTypes.size() );

	return GetAmmoCount_forType( m_ammoTypes[ammo_type] );
}

int CWeapon::GetAmmoCount_forType( shared_str const& ammo_type ) const
{
	int res = 0;

	for (PIItem item : m_pInventory->m_belt)
	{
		CWeaponAmmo* pAmmo = item->cast_weapon_ammo();
		if (pAmmo && pAmmo->cNameSect() == ammo_type)
		{
			res += pAmmo->m_boxCurr;
		}
	}

	for (PIItem item : m_pInventory->m_ruck)
	{
		CWeaponAmmo* pAmmo = item->cast_weapon_ammo();
		if (pAmmo && pAmmo->cNameSect() == ammo_type)
		{
			res += pAmmo->m_boxCurr;
		}
	}
	return res;
}

float CWeapon::GetConditionMisfireProbability() const
{
	// modified by Peacemaker [17.10.08]
	float mis;
	if (useLegacyMisfire)
	{
		if (GetCondition() > 0.95f)
			return 0.0f;
		mis = misfireProbability + powf(1.f - GetCondition(), 3.f) * misfireConditionK;
	}
	else {
		if (GetCondition() > misfireStartCondition)
			return 0.0f;
		if (GetCondition() < misfireEndCondition)
			return misfireEndProbability;
		mis = misfireStartProbability + (
			(misfireStartCondition - GetCondition()) *				// condition goes from 1.f to 0.f
			(misfireEndProbability - misfireStartProbability) /		// probability goes from 0.f to 1.f
			((misfireStartCondition == misfireEndCondition) ?		// !!!say "No" to devision by zero
				misfireStartCondition :
				(misfireStartCondition - misfireEndCondition))
			);
	}
	clamp(mis, 0.0f, 0.99f);
	return mis;
}

bool CWeapon::IsJamProhibited()
{
	// [bug] в классе РГ-6 выстрел ракеты происходит до заклина оружия, что может мешать.
	//if (smart_cast<CWeaponRG6*>(this) != nullptr && m_bJamNotShot)
	//{
	//	if (rg6_misfire_assign_allowed)
	//		return true;
	//}

	if (IsGrenadeMode())
	{
		return false;
	}

	// Запрет клина в первом выстреле после перезарядки
	if (m_bJustAfterReload && m_bNoJamFirstShot)
	{
		return true;
	}

	return false;
}

bool CWeapon::OnWeaponJam()
{
	CActor* pActor = H_Parent()->cast_actor();

	if (m_bUseLightMis && !(pActor->GetDevice() != nullptr && m_bDisableLightMisDet))
	{
		float curcond = GetCondition();
		float startcond = light_misfire.startcond;
		float endcond = light_misfire.endcond;
		float startprob = light_misfire.startprob;
		float endprob = light_misfire.endprob;

		float curprob = 0.0f;

		if (curcond < endcond)
		{
			curprob = endprob;
		}
		else if (curcond > startcond)
		{
			curprob = 0.0f;
		}
		else
		{
			curprob = endprob + curcond * (startprob - endprob) / (startcond - endcond);
		}

		if (::Random.randF(0.0f, 1.0f) < curprob)
		{
			SetState(eLightMis);
			SetNextState(eLightMis);
			SwitchState(eLightMis);
			return true;
		}
	}

	if (m_bJamNotShot)
	{
		SwitchState(eMisfire);
		return true;
	}

	SetMisfireStatus(true);
	return false;
}

bool CWeapon::CheckForMisfire_validate_NoMisfire()
{
	if (CActor* pActor = H_Parent()->cast_actor())
	{
		float problems_lvl = m_fMisfireAfterProblemsLevel;

		if (problems_lvl > 0.0f && Level().GetElectronicsProblemsManager()->CurrentElectronicsProblemsCnt() >= problems_lvl)
		{
			return OnWeaponJam();
		}

		if (!m_bActorCanShoot)
		{
			SwitchState(eMisfire);
			return true;
		}
	}

	return false;
}

bool CWeapon::CheckForMisfire()
{
	if (OnClient())
	{
		return false;
	}

	if (!ParentIsActor())
	{
		return false;
	}

	if (DisableLastAmmoMisfire && AmmoElapsed.MagazineElapsed + iAmmoChamberElapsed == 1)
	{
		return false;
	}

	if (CActor* Actor = H_Parent() ? H_Parent()->cast_actor() : nullptr)
	{
		if (Actor->SuicideNow && Actor->IsSuicideInreversible())
		{
			return false;
		}
	}

	float rnd = ::Random.randF(0.0f, 1.0f);
	float mp = GetConditionMisfireProbability();

	const static bool isImproveMis = EngineExternal()[EEngineExternalGame::EnableImproveWeaponMisfire];

	if (rnd < mp)
	{
		FireEnd();

		if (!isImproveMis)
		{
			SetMisfireStatus(true);
			SwitchState(eMisfire);
			return true;
		}

		if (IsJamProhibited())
		{
			SetMisfireStatus(false);
			return false;
		}
		else
		{
			return OnWeaponJam();
		}
	}
	else if (isImproveMis)
	{
		return CheckForMisfire_validate_NoMisfire();
	}

	return false;
}


bool CWeapon::IsMisfire() const
{	
	return bMisfire;
}

void CWeapon::Reload()
{
	if (!m_bAimActions)
	{
		OnZoomOut();
	}
}

bool CWeapon::IsGrenadeLauncherAttached() const
{
	return (ALife::eAddonAttachable == m_eGrenadeLauncherStatus &&
			0 != (m_flagsAddOnState&CSE_ALifeItemWeapon::eWeaponAddonGrenadeLauncher)) || 
			ALife::eAddonPermanent == m_eGrenadeLauncherStatus;
}

bool CWeapon::IsScopeAttached() const
{
	// Client data can reference a scope before spawn installs the upgrade that adds it.
	return m_eScopeStatus == ALife::eAddonPermanent ||
		(m_eScopeStatus == ALife::eAddonAttachable &&
			(m_flagsAddOnState & CSE_ALifeItemWeapon::eWeaponAddonScope) != 0 &&
			m_cur_scope < m_scopes.size());
}

bool CWeapon::IsSilencerAttached() const
{
	return (ALife::eAddonAttachable == m_eSilencerStatus &&
			0 != (m_flagsAddOnState&CSE_ALifeItemWeapon::eWeaponAddonSilencer)) || 
			ALife::eAddonPermanent == m_eSilencerStatus;
}

bool CWeapon::GrenadeLauncherAttachable()
{
	return (ALife::eAddonAttachable == m_eGrenadeLauncherStatus);
}
bool CWeapon::ScopeAttachable()
{
	return (ALife::eAddonAttachable == m_eScopeStatus);
}
bool CWeapon::SilencerAttachable()
{
	return (ALife::eAddonAttachable == m_eSilencerStatus);
}

void CWeapon::UpdateScopePosition()
{
	if (bUseAltScope)
	{
		return;
	}

	auto HID = HudItemData();

	if (HID != nullptr && ScopeAttachable())
	{
		shared_str hands_section = HID->m_measures.m_hands_positions.sSection;
		shared_str hud_section = HudSection();

		bool is_16x9 = UI().is_widescreen();

		if (IsScopeAttached())
		{
			const shared_str ScopeSection = GetCurrentScopeSection();
			if (hands_section != ScopeSection)
			{
				HID->m_measures.m_hands_positions.Load(ScopeSection, is_16x9);
			}
		}
		else if (hands_section != hud_section)
		{
			HID->m_measures.m_hands_positions.Load(hud_section, is_16x9);
		}
	}
}

static const char* wpn_scope = "wpn_scope";
static const char* wpn_silencer = "wpn_silencer";
static const char* wpn_grenade_launcher = "wpn_launcher";

void CWeapon::UpdateHUDAddonsVisibility()
{
	if (!GetHUDmode())
	{
		return;
	}

	if (HudItemData() == nullptr)
	{
		return;
	}

	bool test = !!(get_ScopeStatus() == 2 && IsScopeAttached() || get_ScopeStatus() == 1);

	HudItemData()->set_bone_visible(wpn_scope, test, true);

	test = !!(get_SilencerStatus() == 2 && IsSilencerAttached() || get_SilencerStatus() == 1);

	HudItemData()->set_bone_visible(wpn_silencer, test, true);

	test = !!(get_GrenadeLauncherStatus() == 2 && IsGrenadeLauncherAttached() || get_GrenadeLauncherStatus() == 1);

	HudItemData()->set_bone_visible(wpn_grenade_launcher, test, true);

	for (auto& bone : m_bDefHideBones)
	{
		HudItemData()->set_bone_visible(bone, false, true);
	}

	for (auto& bone : m_bDefShowBones)
	{
		HudItemData()->set_bone_visible(bone, true, true);
	}

	if (m_bShowBonesUpgToHide.empty())
	{
		if (!!pSettings->line_exist(m_section_id.c_str(), "upgrades"))
		{
			const char* S = pSettings->r_string(m_section_id.c_str(), "upgrades");
			if (S && S[0])
			{
				string128 _Item;
				int	count = _GetItemCount(S);
				for (int it = 0; it < count; ++it)
				{
					_GetItem(S, it, _Item);
					HideOneUpgradeLevel(_Item);
				}
			}
		}
	}

	for (auto& bone : m_bShowBonesUpgToHide)
	{
		HudItemData()->set_bone_visible(bone, false, true);
	}

	for (auto& bone : m_bShowBonesUpgToShow)
	{
		HudItemData()->set_bone_visible(bone, true, true);
	}

	for (auto& bone : m_bHideBonesUpgrade)
	{
		HudItemData()->set_bone_visible(bone, false, true);
	}

	for (const auto& Upgrade : m_upgrades)
	{
		LPCSTR Parameters = pSettings->r_string(Upgrade, "section");
		WeaponBoneVisibility::VisitBoneList(Parameters, "show_bones", true, false, [&](const shared_str& Bone, bool IsVisible, bool)
		{
			HudItemData()->set_bone_visible(Bone, IsVisible, true);
		});
	}

	for (auto& bone : m_bHideBonesOverride)
	{
		HudItemData()->set_bone_visible(bone, false, true);
	}

	if (IsSilencerAttached())
	{
		for (auto& bone : m_bHideBonesSilAttached)
		{
			HudItemData()->set_bone_visible(bone, false, true);
		}
	}

	if (IsSilencerAttached())
	{
		for (auto& bone : m_bDefHideBonesSilencerAttached)
		{
			HudItemData()->set_bone_visible(bone, false, true);
		}
	}

	if (IsScopeAttached())
	{
		for (auto& bone : m_bHideBonesScopeAttached)
		{
			HudItemData()->set_bone_visible(bone, false, true);
		}
	}

	if (IsScopeAttached())
	{
		for (auto& bone : m_bDefHideBonesScopeAttached)
		{
			HudItemData()->set_bone_visible(bone, false, true);
		}
	}

	if (IsGrenadeLauncherAttached())
	{
		for (auto& bone : m_bHideBonesGLAttached)
		{
			HudItemData()->set_bone_visible(bone, false, true);
		}
	}

	if (IsGrenadeLauncherAttached())
	{
		for (auto& bone : m_bDefHideBonesGLAttached)
		{
			HudItemData()->set_bone_visible(bone, false, true);
		}
	}
}

void CWeapon::UpdateAddonsVisibility()
{
	IKinematics* Model = Visual()->dcast_PKinematics();
	R_ASSERT(Model);
	Model->CalculateBones_Invalidate();
	if (m_bShowBonesUpgToHide.empty())
	{
		LPCSTR Upgrades = READ_IF_EXISTS(pSettings, r_string, m_section_id, "upgrades", "");
		for (int Index = 0, Count = _GetItemCount(Upgrades); Index < Count; ++Index)
		{
			string256 Upgrade;
			_GetItem(Upgrades, Index, Upgrade);
			HideOneUpgradeLevel(Upgrade);
		}
	}
	xr_vector<shared_str> InstalledShow;
	for (const auto& Upgrade : m_upgrades)
	{
		LPCSTR Parameters = pSettings->r_string(Upgrade, "section");
		WeaponBoneVisibility::VisitBoneList(Parameters, "show_bones", true, false, [&](const shared_str& Bone, bool, bool)
		{
			InstalledShow.push_back(Bone);
			if (HudItemData())
			{
				HudItemData()->set_bone_visible(Bone, true, true);
			}
		});
	}
	WeaponBoneVisibility::ApplyAddons(*Model, {
		.HasScope = IsScopeAttached(),
		.HasSilencer = IsSilencerAttached(),
		.HasLauncher = IsGrenadeLauncherAttached(),
		.DefaultHide = m_bDefHideBones,
		.DefaultShow = m_bDefShowBones,
		.UpgradeHide = m_bShowBonesUpgToHide,
		.UpgradeShow = m_bShowBonesUpgToShow,
		.InstalledHide = m_bHideBonesUpgrade,
		.InstalledShow = InstalledShow,
		.OverrideHide = m_bHideBonesOverride,
		.SilencerHide = m_bHideBonesSilAttached,
		.DefaultSilencerHide = m_bDefHideBonesSilencerAttached,
		.ScopeHide = m_bHideBonesScopeAttached,
		.DefaultScopeHide = m_bDefHideBonesScopeAttached,
		.LauncherHide = m_bHideBonesGLAttached,
		.DefaultLauncherHide = m_bDefHideBonesGLAttached
	});
	Model->CalculateBones_Invalidate();
	Model->CalculateBones(true);
}

void CWeapon::InitAddons()
{
	if (ScopeAttachable())
	{
		auto ReachInAllSections = [&](const char* param_name)
		{
			const char* reached_sect = m_section_id.c_str();
			const shared_str hud_section = HudSection();

			if (pSettings->line_exist(hud_section, param_name))
			{
				reached_sect = hud_section.c_str();
			}

			return reached_sect;
		};

		if (IsScopeAttached())
		{
			const char* scope_sect = GetCurrentScopeSection().c_str();
			if (m_eScopeStatus == ALife::EWeaponAddonStatus::eAddonPermanent)
			{
				scope_sect = cNameSect().c_str();
			}

			m_fHudFovZoomFactor = READ_IF_EXISTS(pSettings, r_float, scope_sect, "hud_fov_zoom_factor", m_fHudFovZoomFactor);
			m_fHudFovGLZoomFactor = READ_IF_EXISTS(pSettings, r_float, scope_sect, "hud_fov_gl_zoom_factor", m_fHudFovGLZoomFactor);
			m_AlterZoomAllowed = READ_IF_EXISTS(pSettings, r_bool, scope_sect, "alter_zoom_allowed", m_AlterZoomAllowed);
			m_Allow3DScope = READ_IF_EXISTS(pSettings, r_bool, scope_sect, "allow_3d_scope", m_Allow3DScope);
		}
		else
		{
			m_fHudFovZoomFactor = READ_IF_EXISTS(pSettings, r_float, ReachInAllSections("hud_fov_zoom_factor"), "hud_fov_zoom_factor", 1.0f);
			m_fHudFovGLZoomFactor = READ_IF_EXISTS(pSettings, r_float, ReachInAllSections("hud_fov_gl_zoom_factor"), "hud_fov_gl_zoom_factor", 1.0f);
			m_AlterZoomAllowed = READ_IF_EXISTS(pSettings, r_bool, ReachInAllSections("alter_zoom_allowed"), "alter_zoom_allowed", false);
			m_Allow3DScope = READ_IF_EXISTS(pSettings, r_bool, ReachInAllSections("allow_3d_scope"), "allow_3d_scope", false);
		}
	}
}

bool CWeapon::CanAimNow()
{
	CActor* pActor = H_Parent() != nullptr ? H_Parent()->cast_actor() : nullptr;

	if (pActor == nullptr)
	{
		return true;
	}

	if (pActor->SuicideNow || pActor->PlanningSuicide || pActor->IsControllerPreparing())
	{
		return false;
	}

	const static bool isDelayedWeaponActions = EngineExternal()[EEngineExternalGame::EnableDelayedWeaponActions];

	bool result = true;

	CCustomDevice* pDevice = pActor->GetDevice(true);

	if (pDevice)
	{
		u8 state = pDevice->GetNextState();
		result = pDevice->IsHidden() && !pDevice->NeedActivation() || !!(state == CCustomDevice::eIdle || state == CCustomDevice::EDeviceStates::eHandAimStart || state == CCustomDevice::EDeviceStates::eHandAimEnd);
	}

	if (!isDelayedWeaponActions && !m_eAnimationsFlags.test(EAnimationsFlags::af_aim_in_out))
	{
		return !IsZoomed() && result;
	}

	//if (m_eAnimationsFlags.test(EAnimationsFlags::af_sprint_in_out) && (pActor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal) & ACTOR_DEFS::EMoveCommand::mcSprint || GetNextState() == eSprintStart || GetNextState() == eSprintEnd || m_bSwitchSprint))
	//{
	//	result = false;
	//}

	if (result)
	{
		if (IsGrenadeLauncherAttached() && IsGrenadeMode())
		{
			shared_str sect = HudSection();

			if (IsScopeAttached())
			{
				sect = ScopeAttachable() ? GetCurrentScopeSection() : cNameSect();
			}

			if (READ_IF_EXISTS(pSettings, r_bool, sect, "prohibit_aim_for_grenade_mode", false))
			{
				result = false;
			}
		}
	}

	return result;
}

bool CWeapon::CanLeaveAimNow()
{
	CActor* pActor = H_Parent() != nullptr ? H_Parent()->cast_actor() : nullptr;

	if (pActor == nullptr)
	{
		return true;
	}

	if (pActor->SuicideNow || pActor->PlanningSuicide || pActor->IsControllerPreparing())
	{
		return true;
	}

	const static bool isDelayedWeaponActions = EngineExternal()[EEngineExternalGame::EnableDelayedWeaponActions];

	if (!isDelayedWeaponActions && !m_eAnimationsFlags.test(EAnimationsFlags::af_aim_in_out))
	{
		return IsZoomed();
	}

	if (IsActionProcessing() || m_eAnimationsFlags.test(EAnimationsFlags::af_aim_in_out) && GetState() != eIdle)
	{
		return false;
	}

	return true;
}

float CWeapon::CurrentZoomFactor()
{
	return IsScopeAttached() ? m_zoom_params.m_fScopeZoomFactor : m_zoom_params.m_fIronSightZoomFactor;
};

CWeapon::SRecoilPattern* CWeapon::GetPatternByName(const shared_str& name)
{
	if (name == "hipfire") return &m_hipfire_pattern;
	return nullptr;
}

void CWeapon::StartRecoilPattern()
{
	if (!m_hipfire_pattern.bullet_patterns.empty()) {
		m_current_pattern = &m_hipfire_pattern;
	}
	else {
		m_current_pattern = nullptr;
		return;
	}

	m_current_pattern->current_bullet = 0;
}

void CWeapon::StopPattern()
{

	if (m_current_pattern)
	{
		m_current_pattern->current_bullet = 0;
		//Msg("Recoil pattern %s reset", m_current_pattern->name.c_str());
	}
}

void CWeapon::ApplyPattern()
{
	if (!m_current_pattern) {
		StartRecoilPattern();
	}

	if (!m_current_pattern)
	{
		return;
	}

	
	if (m_current_pattern->current_bullet < m_current_pattern->bullet_patterns.size())
	{
		SRecoilPoint& point = m_current_pattern->bullet_patterns[m_current_pattern->current_bullet];
//		Msg("Pattern bullet %d/%d: raw (x:%.3f, y:%.3f)",
//			m_current_pattern->current_bullet + 1,
//			m_current_pattern->bullet_patterns.size(),
//			point.x, point.y);
	}

	
	m_current_pattern->current_bullet++;

	if (m_current_pattern->current_bullet >= m_current_pattern->bullet_patterns.size())
	{
		bool should_loop = IsZoomed() ? zoom_cam_recoil.Pattern.Loop : cam_recoil.Pattern.Loop;

		if (should_loop)
		{
			m_current_pattern->current_bullet = 0;
	//		Msg("Recoil pattern %s looped (zoom=%d, loop_setting=%d)",
	//			m_current_pattern->name.c_str(),
	//			IsZoomed(),
	//			should_loop);
		}
		else
		{
			m_current_pattern->current_bullet = m_current_pattern->bullet_patterns.size();
	//		Msg("Recoil pattern %s finished (no loop)", m_current_pattern->name.c_str());
		}
	}
}

bool CWeapon::GetCurrentRecoilPattern(float& out_x, float& out_y)
{
	if (!m_current_pattern || m_current_pattern->bullet_patterns.empty())
		return false;

	u32 idx = 0;
	if (m_current_pattern->current_bullet > 0)
	{
		idx = m_current_pattern->current_bullet - 1;
	}
	else
	{
		// Если current_bullet == 0, используем последний элемент (для цикличности)
		idx = m_current_pattern->bullet_patterns.size() - 1;
	}


	if (idx >= m_current_pattern->bullet_patterns.size())
	{
		idx = m_current_pattern->bullet_patterns.size() - 1;
	}

	const SRecoilPoint& point = m_current_pattern->bullet_patterns[idx];

	bool offset_enabled = IsZoomed() ? zoom_cam_recoil.Pattern.RandomOffsetEnable : cam_recoil.Pattern.RandomOffsetEnable;

	if (offset_enabled)
	{

		float min_x = IsZoomed() ? zoom_cam_recoil.Pattern.RandomOffsetX.x : cam_recoil.Pattern.RandomOffsetX.x;
		float max_x = IsZoomed() ? zoom_cam_recoil.Pattern.RandomOffsetX.y : cam_recoil.Pattern.RandomOffsetX.y;
		float min_y = IsZoomed() ? zoom_cam_recoil.Pattern.RandomOffsetY.x : cam_recoil.Pattern.RandomOffsetY.x;
		float max_y = IsZoomed() ? zoom_cam_recoil.Pattern.RandomOffsetY.y : cam_recoil.Pattern.RandomOffsetY.y;

		out_x = point.x + Random.randF(min_x, max_x);
		out_y = point.y + Random.randF(min_y, max_y);
	}
	else
	{
		out_x = point.x;
		out_y = point.y;
	}

//	Msg("GetCurrentRecoilPattern: bullet %d/%d -> (x:%.3f, y:%.3f)",
//		idx + 1, m_current_pattern->bullet_patterns.size(), out_x, out_y);

	return true;
}

void CWeapon::OnBlendStart(u8 state)
{
	inherited::OnBlendStart(state);
	switch (state)
	{
	case script_layer::EBlendLayers::eAimStart:
	{
		StopBlendAnm(m_sSafemodeBlendParams[0].camera_name, false);
		StopBlendAnm(m_sSafemodeBlendParams[1].camera_name, true);
		StopBlendAnm(m_sSafemodeBlendParams[1].camera_name, false);
		StopBlendAnm(IsGrenadeMode() ? m_sGLAimBlendParams[2].camera_name : m_sAimBlendParams[2].camera_name, false);
		StopBlendAnm(IsGrenadeMode() ? m_sGLAimBlendParams[1].camera_name : m_sAimBlendParams[1].camera_name, true);
		break;
	}
	case script_layer::EBlendLayers::eAimEnd:
	{
		StopBlendAnm(IsGrenadeMode() ? m_sGLAimBlendParams[0].camera_name : m_sAimBlendParams[0].camera_name, false);
		StopBlendAnm(IsGrenadeMode() ? m_sGLAimBlendParams[1].camera_name : m_sAimBlendParams[1].camera_name, true);
		break;
	}
	case script_layer::EBlendLayers::eSafemodeIn:
	{
		StopBlendAnm(m_sSafemodeBlendParams[2].camera_name, false);
		StopBlendAnm(m_sSafemodeBlendParams[1].camera_name, true);
		break;
	}
	case script_layer::EBlendLayers::eSafemodeOut:
	{
		StopBlendAnm(m_sSafemodeBlendParams[0].camera_name, false);
		StopBlendAnm(m_sSafemodeBlendParams[1].camera_name, true);
		break;
	}
	}
}

void CWeapon::OnBlendEnd(u8 state)
{
	inherited::OnBlendEnd(state);
	switch (state)
	{
	case script_layer::EBlendLayers::eAimStart:
	{
		if (IsZoomed() && GetHUDmode() && (IsGrenadeMode() ? m_sGLAimBlendParams[1].has_motion : m_sAimBlendParams[1].has_motion))
		{
			PlayBlendAnm(IsGrenadeMode() ? m_sGLAimBlendParams[1].camera_name : m_sAimBlendParams[1].camera_name,
				IsGrenadeMode() ? m_sGLAimBlendParams[1].speed_power.x : m_sAimBlendParams[1].speed_power.x,
				IsGrenadeMode() ? m_sGLAimBlendParams[1].speed_power.y : m_sAimBlendParams[1].speed_power.y,
				IsGrenadeMode() ? m_sGLAimBlendParams[1].blend_params : m_sAimBlendParams[1].blend_params, true, false, true,
				g_player_hud->attached_item(1) ? 0 : 2, 0, script_layer::EBlendLayers::eNone);
		}
		break;
	}
	case script_layer::EBlendLayers::eSafemodeIn:
	{
		if (GetHUDmode() && m_sSafemodeBlendParams[1].has_motion)
		{
			PlayBlendAnm(m_sSafemodeBlendParams[1].camera_name, m_sSafemodeBlendParams[1].speed_power.x, m_sSafemodeBlendParams[1].speed_power.y,
				m_sSafemodeBlendParams[1].blend_params, true, false, true, g_player_hud->attached_item(1) ? 0 : 2, 0, script_layer::EBlendLayers::eNone);
		}
		break;
	}
	}
}

void GetZoomData(const float scope_factor, float& delta, float& min_zoom_factor);

float LastZoomFactor = 0.f;

void CWeapon::StartCamEffector(const RStringVec& cams, bool hud_affect, int type_min, int type_max)
{
	CActor* pActor = H_Parent() != nullptr ? H_Parent()->cast_actor() : nullptr;
	if (pActor == nullptr || cams.empty())
		return;

	const shared_str& cam = cams[Random.randI(cams.size())];
	CAnimatorCamEffector* e = new CAnimatorCamEffector();
	e->SetType(ECamEffectorType(Random.randI(type_min, type_max)));
	e->SetCyclic(false);
	e->SetHudAffect(hud_affect);
	e->Start(*cam);
	pActor->Cameras().AddCamEffector(e);
}

void CWeapon::OnZoomIn()
{
	m_zoom_params.m_bIsZoomModeNow		= true;

	CActor* pActor = H_Parent() != nullptr ? H_Parent()->cast_actor() : nullptr;

	if (HudItemData() != nullptr && (IsGrenadeMode() ? m_sGLAimBlendParams[0].has_motion : m_sAimBlendParams[0].has_motion))
	{
		if (m_eAnimationsFlags.test(EAnimationsFlags::af_sprint_in_out) && pActor && ((pActor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal) & mcSprint) != 0 || m_bSwitchSprint) && GetNextState() != eFire)
		{
			SwitchState(eSprintEnd);
		}

		g_player_hud->UpdateMovementLayers();
		PlayBlendAnm(IsGrenadeMode() ? m_sGLAimBlendParams[0].camera_name : m_sAimBlendParams[0].camera_name,
			IsGrenadeMode() ? m_sGLAimBlendParams[0].speed_power.x : m_sAimBlendParams[0].speed_power.x,
			IsGrenadeMode() ? m_sGLAimBlendParams[0].speed_power.y : m_sAimBlendParams[0].speed_power.y,
			IsGrenadeMode() ? m_sGLAimBlendParams[0].blend_params : m_sAimBlendParams[0].blend_params, false, false, true,
			g_player_hud->attached_item(1) ? 0 : 2, 0, script_layer::EBlendLayers::eAimStart);

		if (pActor != nullptr && m_aim_cams[0].size() > 0 && m_aim_cams[1].size() > 0)
		{
			StartCamEffector(m_aim_cams[0]);
		}
	}

	m_bSwitchSprint = false;

	if (pActor != nullptr)
	{
		if (CCustomDevice* pDevice = pActor->GetDevice())
		{
			pDevice->SwitchZoom(true);
		}
	}

	if (m_zoom_params.m_bUseDynamicZoom && IsScopeAttached())
	{
		if (LastZoomFactor)
		{
			m_fRTZoomFactor = LastZoomFactor;
		}
		else
		{
			m_fRTZoomFactor = CurrentZoomFactor();
		}

		float delta, min_zoom_factor;
		GetZoomData(m_zoom_params.m_fScopeZoomFactor, delta, min_zoom_factor);
		clamp(m_fRTZoomFactor, m_zoom_params.m_fScopeZoomFactor, min_zoom_factor);
		SetZoomFactor(m_fRTZoomFactor);
	}
	else if (CurrentZoomFactor() != 0)
	{
		m_zoom_params.m_fCurrentZoomFactor = CurrentZoomFactor();
	}

	UpdateZoomCrosshairUI();

	GamePersistent().SetPickableEffectorDOF(true);
}

void CWeapon::OnZoomOut()
{
	m_zoom_params.m_bIsZoomModeNow		= false;
	m_fRTZoomFactor = GetZoomFactor();//store current
	m_zoom_params.m_fCurrentZoomFactor = g_fov;

	CActor* pActor = H_Parent() != nullptr ? H_Parent()->cast_actor() : nullptr;

	bool Mix = !IsBlendAnmActive(IsGrenadeMode() ? m_sGLAimBlendParams[2].camera_name : m_sAimBlendParams[2].camera_name);
	if (HudItemData() != nullptr && (IsGrenadeMode() ? m_sGLAimBlendParams[2].has_motion : m_sAimBlendParams[2].has_motion))
	{
		g_player_hud->UpdateMovementLayers();
		PlayBlendAnm(IsGrenadeMode() ? m_sGLAimBlendParams[2].camera_name : m_sAimBlendParams[2].camera_name,
			IsGrenadeMode() ? m_sGLAimBlendParams[2].speed_power.x : m_sAimBlendParams[2].speed_power.x,
			IsGrenadeMode() ? m_sGLAimBlendParams[2].speed_power.y : m_sAimBlendParams[2].speed_power.y,
			IsGrenadeMode() ? m_sGLAimBlendParams[2].blend_params : m_sAimBlendParams[2].blend_params, false, Mix, true,
			g_player_hud->attached_item(1) ? 0 : 2, 0, script_layer::EBlendLayers::eAimEnd);

		if (pActor != nullptr && m_aim_cams[0].size() > 0 && m_aim_cams[1].size() > 0)
		{
			StartCamEffector(m_aim_cams[1]);
		}
	}

	if (pActor != nullptr)
	{
		if (pInput->GetControllerMode())
		{
			if (!(pActor->mstate_wishful & mcLLookout))
			{
				pActor->mstate_wishful &= mcLLookout;
			}
			if (!(pActor->mstate_wishful & mcRLookout))
			{
				pActor->mstate_wishful &= mcRLookout;
			}
		}
		if (CCustomDevice* pDevice = pActor->GetDevice())
		{
			pDevice->SwitchZoom(false);
		}
	}

	GamePersistent().SetPickableEffectorDOF(false);

	ResetSubStateTime					();

	if (TWeaponNightVision* NightVision = GetComponent<TWeaponNightVision>())
	{
		NightVision->SwitchNightVision(false);
	}
}

CUIStatic* CWeapon::ZoomTexture()
{
	return UseScopeTexture() ? m_UIScope : nullptr;
}

bool CWeapon::Allow3DScopes() const
{
	return g_3d_scopes && m_Allow3DScope;
}

bool CWeapon::UseScopeTexture()
{
	return !Allow3DScopes() && !IsAltZoomed();
}

IC void CWeapon::SetNextState(u8 v)
{
	if (v != eSprintStart && v != eSprintEnd)
	{
		if (m_nextState == eSprintStart || m_nextState == eSprintEnd)
		{
			StopCurrentAnimWithoutCallback();
		}
	}

	m_nextState = v;
}

void CWeapon::OnMagazineEmpty	()
{
	VERIFY((u32)AmmoElapsed.MagazineElapsed == m_magazine.size());

	if (IsGameTypeSingleCompatible() && ParentIsActor())
	{
		int	AC = GetSuitableAmmoTotal();
		Actor()->callback(GameObject::eOnWeaponMagazineEmpty)(lua_game_object(), AC);
	}
}

void CWeapon::reinit()
{
	CHudItemObject::reinit();
}

void CWeapon::reload(const char* section)
{
	CShootingObject::reload(section);
	CHudItemObject::reload(section);

	m_can_be_strapped = true;
	m_can_be_strapped_rifle = (/*BaseSlot() == INV_SLOT_2 ||*/ BaseSlot() == INV_SLOT_3);
	m_strapped_mode = false;
	m_strapped_mode_rifle = false;

	bUseAltScope = !!bReloadSectionScope(section);

	if (m_eScopeStatus == ALife::eAddonAttachable) {
		m_addon_holder_range_modifier = READ_IF_EXISTS(
			pSettings, r_float, GetScopeName(), "holder_range_modifier", m_holder_range_modifier);
		m_addon_holder_fov_modifier = READ_IF_EXISTS(pSettings, r_float, GetScopeName(),
			"holder_fov_modifier", m_holder_fov_modifier);
	}
	else {
		m_addon_holder_range_modifier = m_holder_range_modifier;
		m_addon_holder_fov_modifier = m_holder_fov_modifier;
	}

	{
		m_ActiveOffset.StrapPosition = pSettings->r_fvector3(section, "position");
		m_ActiveOffset.StrapRotation = pSettings->r_fvector3(section, "orientation");
	}

	if (BaseSlot() == INV_SLOT_3) {
		// Strap bones:
		if (pSettings->line_exist(section, "strap_bone0"))
			m_strap_bone0 = pSettings->r_string(section, "strap_bone0");
		else {
			m_strap_bone0 = "bip01_spine2";
		}
		if (pSettings->line_exist(section, "strap_bone1"))
			m_strap_bone1 = pSettings->r_string(section, "strap_bone1");
		else {
			m_strap_bone1 = "bip01_spine1";
		}

		// Right shoulder strap coordinates:
		m_StrapOffset = m_ActiveOffset;
		if (pSettings->line_exist(section, "strap_position") &&
			pSettings->line_exist(section, "strap_orientation")) {
			m_StrapOffset.StrapPosition = pSettings->r_fvector3(section, "strap_position");
			m_StrapOffset.StrapRotation = pSettings->r_fvector3(section, "strap_orientation");
		}
		else {
			m_StrapOffset.StrapPosition = Fvector().set(-0.34f, -0.20f, 0.15f);
			m_StrapOffset.StrapRotation = Fvector().set(0.0f, 0.0f, 84.0f);
		}

		// Left shoulder strap coordinates:
		m_StrapOffsetAlt = m_ActiveOffset;
		if (pSettings->line_exist(section, "strap_position_alt") &&
			pSettings->line_exist(section, "strap_orientation_alt")) {
			m_StrapOffsetAlt.StrapPosition = pSettings->r_fvector3(section, "strap_position_alt");
			m_StrapOffsetAlt.StrapRotation = pSettings->r_fvector3(section, "strap_orientation_alt");
		}
		else {
			m_StrapOffsetAlt.StrapPosition = Fvector().set(-0.34f, 0.20f, 0.15f);
			m_StrapOffsetAlt.StrapRotation = Fvector().set(0.0f, 0.0f, 94.0f);
		}
	}
	else {
		m_can_be_strapped = false;
		m_can_be_strapped_rifle = false;
	}

	if (WorldOffsets)
	{
		pSettings->read_if_exists(m_ActiveOffset.StrapPosition, section, "position_new_anm");
		pSettings->read_if_exists(m_ActiveOffset.StrapRotation, section, "orientation_new_anm");
	}

	m_ef_main_weapon_type =
		READ_IF_EXISTS(pSettings, r_u32, section, "ef_main_weapon_type", u32(-1));
	m_ef_weapon_type =
		READ_IF_EXISTS(pSettings, r_u32, section, "ef_weapon_type", u32(-1));
}

void CWeapon::create_physic_shell()
{
	CPhysicsShellHolder::create_physic_shell();
}

void CWeapon::activate_physic_shell()
{
	UpdateXForm();
	CPhysicsShellHolder::activate_physic_shell();
}

void CWeapon::setup_physic_shell()
{
	CPhysicsShellHolder::setup_physic_shell();
}

int		g_iWeaponRemove = 1;

bool CWeapon::NeedToDestroyObject()	const
{
	if (IsGameTypeSingle()) return false;
	if (Remote()) return false;
	if (H_Parent()) return false;
	if (g_iWeaponRemove == -1) return false;
	if (g_iWeaponRemove == 0) return true;
	if (TimePassedAfterIndependant() > m_dwWeaponRemoveTime)
		return true;

	return false;
}

ALife::_TIME_ID	 CWeapon::TimePassedAfterIndependant()	const
{
	if(!H_Parent() && m_dwWeaponIndependencyTime != 0)
		return Level().timeServer() - m_dwWeaponIndependencyTime;
	else
		return 0;
}

bool CWeapon::can_kill() const
{
	if (GetSuitableAmmoTotal(true) || m_ammoTypes.empty())
	{
		return true;
	}

	return false;
}

CInventoryItem* CWeapon::can_kill(CInventory* inventory) const
{
	if ((GetAmmoChamberElapsed() + GetAmmoElapsed()) > 0 || m_ammoTypes.empty())
	{
		return const_cast<CWeapon*>(this);
	}

	for (const PIItem inventory_item : inventory->m_all)
	{
		xr_vector<shared_str>::const_iterator i = std::find(m_ammoTypes.begin(), m_ammoTypes.end(), inventory_item->object().cNameSect());
		if (i != m_ammoTypes.end())
		{
			return inventory_item;
		}
	}

	return 0;
}

const CInventoryItem* CWeapon::can_kill(const xr_vector<const CGameObject*>& items) const
{
	if (m_ammoTypes.empty())
	{
		return this;
	}

	for (const CGameObject* game_obj : items)
	{
		CGameObject* obj = const_cast<CGameObject*>(game_obj);
		const CInventoryItem* inventory_item = obj->cast_inventory_item();

		if (inventory_item == nullptr)
		{
			continue;
		}

		xr_vector<shared_str>::const_iterator i = std::find(m_ammoTypes.begin(), m_ammoTypes.end(), inventory_item->object().cNameSect());
		if (i != m_ammoTypes.end())
		{
			return inventory_item;
		}
	}

	return 0;
}

bool CWeapon::ready_to_kill() const
{
	return (!IsMisfire() && ((GetState() == eIdle) || (GetState() == eFire) || (GetState() == eFire2)) && (GetAmmoElapsed() + GetAmmoChamberElapsed()) > 0);
}

EHudOffsetType CWeapon::GetCurrentHudOffsetIdx() const
{
	CObject* parent = const_cast<CObject*>(H_Parent());
	const CActor* pActor = parent != nullptr ? parent->cast_actor() : nullptr;
	if (pActor == nullptr)
	{
		return EHudOffsetType::eDefault;
	}

	if (!IsZoomed())
	{
		return pActor->IsSafemode() ? EHudOffsetType::eSafemode : EHudOffsetType::eDefault;
	}
	else if (IsGrenadeMode())
	{
		return EHudOffsetType::eAimGL;
	}
	else if (IsAltZoomed())
	{
		return EHudOffsetType::eAimAlt;
	}
	else
	{
		return EHudOffsetType::eAim;
	}
}

void CWeapon::UpdateHudAdditonal(Fmatrix& trans)
{
	CHudItem::UpdateHudAdditonal(trans);

	CActor* pActor = H_Parent() != nullptr ? H_Parent()->cast_actor() : nullptr;
	if (pActor == nullptr)
	{
		return;
	}

	attachable_hud_item* hi = HudItemData();
	if (hi == nullptr)
	{
		return;
	}

	const EHudOffsetType idx = GetCurrentHudOffsetIdx();

	Fvector curr_offs = hi->m_measures.m_hands_positions.hands_offsets[0][idx];//pos,aim
	Fvector curr_rot = hi->m_measures.m_hands_positions.hands_offsets[1][idx];//rot,aim
	Fvector& saved_offs = hi->m_measures.m_hands_positions.hands_offsets_saved[0];
	Fvector& saved_rot = hi->m_measures.m_hands_positions.hands_offsets_saved[1];

	if (idx == EHudOffsetType::eDefault)
	{
		curr_offs.set(zero_vel);
		curr_rot.set(zero_vel);
	}

	float factor = Device.fTimeDelta / m_zoom_params.m_fZoomRotateTime;

	if (idx == EHudOffsetType::eSafemode || m_fSafeModeRotationFactor > 0.0f)
	{
		factor = Device.fTimeDelta / m_fSafeModeRotateTime;
	}

	static constexpr float SPEED_FACTOR = 3.0f;

	if (curr_offs.similar(saved_offs, EPS))
	{
		saved_offs.set(curr_offs);
	}
	else
	{
		saved_offs.add(Fvector().sub(curr_offs, saved_offs).mul(factor * SPEED_FACTOR));
	}

	if (curr_rot.similar(saved_rot, EPS))
	{
		saved_rot.set(curr_rot);
	}
	else
	{
		saved_rot.add(Fvector().sub(curr_rot, saved_rot).mul(factor * SPEED_FACTOR));
	}

	Fmatrix	hud_rotation;
	hud_rotation.identity();
	hud_rotation.rotateX(saved_rot.x);

	Fmatrix	hud_rotation_y;
	hud_rotation_y.identity();
	hud_rotation_y.rotateY(saved_rot.y);
	hud_rotation.mulA_43(hud_rotation_y);

	hud_rotation_y.identity();
	hud_rotation_y.rotateZ(saved_rot.z);
	hud_rotation.mulA_43(hud_rotation_y);

	hud_rotation.translate_over(saved_offs);
	trans.mulB_43(hud_rotation);

	if (IsZoomed())
	{
		m_zoom_params.m_fZoomRotationFactor += factor;
	}
	else
	{
		m_zoom_params.m_fZoomRotationFactor -= factor;
	}

	clamp(m_zoom_params.m_fZoomRotationFactor, 0.0f, 1.0f);

	if (pActor->IsSafemode())
	{
		m_fSafeModeRotationFactor += factor;
	}
	else
	{
		m_fSafeModeRotationFactor -= factor;
	}

	clamp(m_fSafeModeRotationFactor, 0.0f, 1.0f);

	if (IsAltZoomed() && IsZoomed() && !IsGrenadeMode())
	{
		m_zoom_params.m_fZoomRotationFactor2 += factor;
	}
	else
	{
		m_zoom_params.m_fZoomRotationFactor2 -= factor;
	}

	clamp(m_zoom_params.m_fZoomRotationFactor2, 0.0f, 1.0f);
}

void CWeapon::SetAmmoElapsed(int ammo_count)
{
	AmmoElapsed.MagazineElapsed = static_cast<u16>(std::clamp(ammo_count, 0, int(u16(-1))));

	u16 uAmmo = AmmoElapsed.MagazineElapsed;

	if (uAmmo != m_magazine.size())
	{
		if (uAmmo > m_magazine.size())
		{
			CCartridge l_cartridge;
			l_cartridge.Load(m_ammoTypes[AmmoType.MagazineType].c_str(), AmmoType.MagazineType);

			while (uAmmo > m_magazine.size())
			{
				m_magazine.push_back(l_cartridge);
			}
		}
		else
		{
			while (uAmmo < m_magazine.size())
			{
				m_magazine.pop_back();
			}
		}
	}
}

void CWeapon::SetChamberAmmoElapsed(int ammo_count)
{
	iAmmoChamberElapsed = ammo_count;

	u32 uAmmo = u32(iAmmoChamberElapsed);

	if (uAmmo != m_chamber.size())
	{
		if (uAmmo > m_chamber.size())
		{
			CCartridge l_cartridge;
			l_cartridge.Load(m_ammoTypes[m_ChamberAmmoType].c_str(), m_ChamberAmmoType);

			while (uAmmo > m_chamber.size())
			{
				m_chamber.push_back(l_cartridge);
			}
		}
		else
		{
			while (uAmmo < m_chamber.size())
			{
				m_chamber.pop_back();
			}
		}
	}
}

u32	CWeapon::ef_main_weapon_type	() const
{
	VERIFY	(m_ef_main_weapon_type != u32(-1));
	return	(m_ef_main_weapon_type);
}

u32	CWeapon::ef_weapon_type	() const
{
	VERIFY	(m_ef_weapon_type != u32(-1));
	return	(m_ef_weapon_type);
}

bool CWeapon::IsNecessaryItem	    (const shared_str& item_sect)
{
	return (std::find(m_ammoTypes.begin(), m_ammoTypes.end(), item_sect) != m_ammoTypes.end() );
}

void CWeapon::modify_holder_params		(float &range, float &fov) const
{
	if (!IsScopeAttached()) {
		inherited::modify_holder_params	(range,fov);
		return;
	}
	range	*= m_addon_holder_range_modifier;
	fov		*= m_addon_holder_fov_modifier;
}

bool CWeapon::render_item_ui_query()
{
	bool b_is_active_item = (m_pInventory && m_pInventory->ActiveItem()==this);
	bool res = b_is_active_item && IsZoomed() && ZoomHideCrosshair() && ZoomTexture() && !IsRotatingToZoom() && m_zoom_params.m_fZoomRotationFactor2 == 0.0f;
	return res;
}

void CWeapon::render_item_ui()
{
	if (m_zoom_params.m_sUseBinocularVision.size() > 0)
	{
		if (TBinocularsVision* Vision = GetComponent<TBinocularsVision>())
		{
			Vision->Draw();
		}
	}

	ZoomTexture()->Update	();
	ZoomTexture()->Draw		();
}

bool CWeapon::ScopeEffectQuery()
{
	// Keep the same postprocess while the lens fades in or out during zoom animations.
	return m_pInventory && m_pInventory->ActiveItem() == this && ParentIsActor() && GetHUDmode() &&
		   Allow3DScopes() && IsScopeAttached() && IsLensedScopeInstalled() &&
		   (IsZoomed() || m_zoom_params.m_fZoomRotationFactor > 0.0f) && !IsAltZoomed() && !IsGrenadeMode() &&
		   m_zoom_params.m_fZoomRotationFactor2 == 0.0f;
}

bool CWeapon::ScopeUIQuery()
{
	return ScopeEffectQuery() && IsZoomed() && !IsRotatingToZoom() && m_zoom_params.m_sUseBinocularVision.size() > 0;
}

void CWeapon::RenderScopeUI()
{
	if (ScopeEffectQuery())
	{
		if (TWeaponNightVision* NightVision = GetComponent<TWeaponNightVision>())
		{
			NightVision->SwitchNightVision(false);
			NightVision->UpdateScopePostprocess(GetNightPPEFactor());
		}
	}
	if (ScopeUIQuery())
	{
		if (TBinocularsVision* Vision = GetComponent<TBinocularsVision>())
		{
			Vision->DrawScopeUI();
		}
	}
}

bool CWeapon::unlimited_ammo()
{ 
	if (IsGameTypeSingle())
	{
		if(m_pInventory)
		{
			return inventory_owner().unlimited_ammo() && m_DefaultCartridge.m_flags.test(CCartridge::cfCanBeUnlimited);
		}else
			return false;
	}

	if (EngineExternal().CallOfPripyatMode())
	{
		return ((GameID() == eGameIDDeathmatch) &&
			m_DefaultCartridge.m_flags.test(CCartridge::cfCanBeUnlimited));
	}
	else
	{
		return ((GameID() != eGameIDArtefactHunt) &&
			(GameID() != eGameIDCaptureTheArtefact) &&
			m_DefaultCartridge.m_flags.test(CCartridge::cfCanBeUnlimited));
	}
			
}
bool CWeapon::infinite_fire()
{
	if (IsGameTypeSingle())
	{
		if (m_pInventory)
		{
			return inventory_owner().infinite_fire();
		}
	}

	return false;
}
;

float CWeapon::GetMagazineWeight(const decltype(CWeapon::m_magazine)& mag) const {
	float res = 0;
	const char* last_type = nullptr;
	float last_ammo_weight = 0;
	for (auto& c : mag) {
		// Usually ammos in mag have same type, use this fact to improve performance
		if (last_type != c.m_ammoSect.c_str()) {
			last_type = c.m_ammoSect.c_str();
			last_ammo_weight = c.Weight();
		}
		res += last_ammo_weight;
	}
	return res;
}

float CWeapon::Weight() const
{
	float res = CInventoryItemObject::Weight();
	if(IsGrenadeLauncherAttached()&&GetGrenadeLauncherName().size()){
		res += pSettings->r_float(GetGrenadeLauncherName(),"inv_weight");
	}
	if(IsScopeAttached()&&m_scopes.size()){
		res += pSettings->r_float(GetScopeName(),"inv_weight");
	}
	if(IsSilencerAttached()&&GetSilencerName().size()){
		res += pSettings->r_float(GetSilencerName(),"inv_weight");
	}
	
	res += GetMagazineWeight(m_magazine);

	if (iAmmoChamberElapsed)
	{
		float w = pSettings->r_float(*getAmmoTypes()[m_ChamberAmmoType], "inv_weight");
		float bs = pSettings->r_float(*getAmmoTypes()[m_ChamberAmmoType], "box_size");

		res += w * (iAmmoChamberElapsed / bs);
	}

	return res;
}

extern bool hud_adj_crosshair;
bool CWeapon::show_crosshair()
{
	const u8 NextState = GetNextState();
	return hud_adj_crosshair || !m_bTacticalLaserStatus && (!IsPending() || NextState == eFire && !cast_weapon_knife() || NextState == eEmptyClick || NextState == eSprintStart || NextState == eSprintEnd || NextState == ePump || NextState == eSafemodeSwitch) && NextState != eHidden && (!IsZoomed() || !ZoomHideCrosshair());
}

bool CWeapon::use_crosshair() const
{
	CObject* parent = const_cast<CObject*>(H_Parent());

	if (const CActor* pActor = parent != nullptr ? parent->cast_actor() : nullptr)
	{
		if (pActor->IsSafemode())
		{
			return false;
		}
	}

	return true;
}

bool CWeapon::show_indicators()
{
	if (!IsGrenadeMode() && !IsRotatingToZoom())
	{
		if (bUseAltScope && bScopeIsHasTexture && IsScopeAttached() && (ZoomTexture() != nullptr || Allow3DScopes()))
		{
			return false;
		}

		if (IsUIForceHiding() && !IsUIForceUnhiding())
		{
			if (g_3d_scopes)
			{
				if (IsLensedScopeInstalled())
				{
					return false;
				}
			}

			if (ZoomTexture() != nullptr)
			{
				return false;
			}
		}
	}

	return true;

	//return !(IsZoomed() && ZoomTexture() && IsUIForceHiding() && !IsUIForceUnhiding());
}

float CWeapon::GetConditionToShow	() const
{
	return	(GetCondition());//powf(GetCondition(),4.0f));
}

bool CWeapon::ParentMayHaveAimBullet	()
{
	return H_Parent() && H_Parent()->cast_actor();
}

bool CWeapon::ParentIsActor	()
{
	return H_Parent() && H_Parent()->cast_actor();
}

void CWeapon::debug_draw_firedeps()
{
#ifdef DEBUG_DRAW
	extern bool forceTFPDraw;
	extern bool forceTFP2Draw;
	extern bool forceTSPDraw;

	if (forceTFPDraw && !GetHUDmode() && ParentIsActor() && m_pInventory->ActiveItem() == this)
	{
		Fmatrix m = XFORM();
		m.c.set(get_LastFP());
		Level().debug_renderer().draw_obb(m, Fvector().set(0.015f, 0.015f, 0.015f), color_xrgb(255, 0, 0));
	}

	if (forceTFP2Draw && !GetHUDmode() && ParentIsActor() && m_pInventory->ActiveItem() == this)
	{
		Fmatrix m = XFORM();
		m.c.set(get_LastFP2());
		Level().debug_renderer().draw_obb(m, Fvector().set(0.015f, 0.015f, 0.015f), color_xrgb(255, 0, 0));
	}

	if (forceTSPDraw && !GetHUDmode() && ParentIsActor() && m_pInventory->ActiveItem() == this)
	{
		Fmatrix m = XFORM();
		m.c.set(get_LastSP());
		Level().debug_renderer().draw_obb(m, Fvector().set(0.015f, 0.015f, 0.015f), color_xrgb(255, 0, 0));
	}

	if(hud_adj_mode==5||hud_adj_mode==6||hud_adj_mode==7)
	{
		CDebugRenderer			&render = Level().debug_renderer();

		if (hud_adj_mode == 5)
			render.draw_aabb(get_LastFP(), 0.005f, 0.005f, 0.005f, color_xrgb(255, 0, 0));

		if (hud_adj_mode == 6)
			render.draw_aabb(get_LastFP2(), 0.005f, 0.005f, 0.005f, color_xrgb(0, 0, 255));

		if (hud_adj_mode == 7)
			render.draw_aabb(get_LastSP(), 0.005f, 0.005f, 0.005f, color_xrgb(0, 255, 0));
	}
#endif // DEBUG_DRAW
}

const float &CWeapon::hit_probability	() const
{
	VERIFY					((g_SingleGameDifficulty >= egdNovice) && (g_SingleGameDifficulty <= egdMaster)); 
	return					(m_hit_probability[egdNovice]);
}

bool EnableDof = true;

const CBlend* CWeapon::WorldPairedBlend() const
{
	if (!WorldPairedMotion || !Visual())
	{
		return nullptr;
	}

	// Whole-model cycles play on every part and PlayCycle returns no single blend.
	auto* Model = Visual()->dcast_PKinematicsAnimated();
	if (!Model)
	{
		return nullptr;
	}

	Model->UpdateTracks();
	auto* Blend = Model->LL_PartBlend(0, 0);
	if (!Blend || Blend->motionID != WorldPairedMotion)
	{
		return nullptr;
	}
	// The HUD drives the state deadline, including reload speed upgrades.
	if (GetState() == eReload && !IsTriStateReload() && m_bStopAtEndAnimIsRunning &&
		m_startedMotionState == eReload && m_dwMotionEndTm > m_dwMotionStartTm && Blend->GetEndTime() > EPS)
	{
		Blend->speed = Blend->GetEndTime() * 1000.f / float(m_dwMotionEndTm - m_dwMotionStartTm);
		Blend->stop_at_end = true;
	}
	return Blend;
}

float CWeapon::WorldGestureWeight() const
{
	if (!WorldGestureMotion || !Visual())
	{
		return 0.f;
	}
	auto* Model = Visual()->dcast_PKinematicsAnimated();
	if (!Model)
	{
		return 0.f;
	}
	Model->UpdateTracks();
	const auto* Blend = Model->LL_PartBlend(0, 0);
	if (!Blend || Blend->motionID != WorldGestureMotion)
	{
		return 0.f;
	}
	const float Phase = clampr(Blend->GetPhase(), 0.f, 1.f);
	return 0.5f - 0.5f * std::cos(PI_MUL_2 * Phase);
}

void CWeapon::PlayWorldMotion(const char* Action, const char* Fallback)
{
	WorldTorsoAction = nullptr;
	WorldPairedMotion.invalidate();
	WorldGestureMotion.invalidate();
	if (!WorldModelProfile.size() || !Visual())
	{
		return;
	}

	auto* Model = Visual()->dcast_PKinematicsAnimated();
	if (!Model)
	{
		return;
	}

	const auto Play = [&](const char* Key)
	{
		const char* Clip = READ_IF_EXISTS(pSettings, r_string, *WorldModelProfile, Key, nullptr);
		if (!Clip || !*Clip)
		{
			return false;
		}
		const MotionID Id = Model->ID_Cycle_Safe(Clip);
		if (!Id)
		{
			return false;
		}
		Model->PlayCycle(Id, false);
		if (xr_string_view(Key).starts_with("anm_changefiremode_from_"))
		{
			WorldGestureMotion = Id;
		}
		const bool Shot = !xr_strcmp(Action, "shoot");
		if (!Shot && GetState() == eReload && !IsTriStateReload() && !IsGrenadeMode() && xr_string_view(Key).starts_with("reload"))
		{
			WorldPairedMotion = Id;
		}
		else if (Shot ? WorldShotConfigured : IsTriStateReload() && GetState() == eReload)
		{
			// Resolve the paired pose before the HUD advances its state.
			string128 TorsoKey;
			xr_strconcat(TorsoKey, "torso_", Key, Shot && IsZoomed() ? "_zoom" : "");
			WorldTorsoAction = READ_IF_EXISTS(pSettings, r_string, *WorldModelProfile, TorsoKey, nullptr);
			if (Shot && WorldSlot == WorldTorso::Svd && !WorldTorsoAction.size())
			{
				WorldTorsoAction = IsZoomed() ? "attack_0" : "attack_1";
			}
			if (WorldTorsoAction.size())
			{
				WorldPairIsShot = Shot;
				WorldPairedMotion = Id;
			}
		}
		if (READ_IF_EXISTS(pSettings, r_bool, "world_torso", "trace", false))
		{
			Msg("* [world_torso] model %s %s", *cNameSect(), Clip);
		}
		return true;
	};

	// Older add-ons put only reload and idle aliases in the item section.
	if (WorldModelProfile == cNameSect())
	{
		if (!xr_strcmp(Action, "reload_half"))
		{
			Play("wanm_reload");
		}
		else if (Fallback && !xr_strcmp(Fallback, "reload"))
		{
			Play("wanm_reload_empty");
		}
		else if (!xr_strcmp(Action, "idle"))
		{
			Play("wanm_idle");
		}
		return;
	}

	const char* Mode = "";
	if (auto* Item = cast_weapon_magazined(); Item && Item->HasFireModes())
	{
		const int Index = Item->GetCurrentFireMode();
		Mode = Index == -1 ? "_auto" : Index == 2 ? "_two" : Index == 3 ? "_triple" : "";
	}

	// Keep the selected pose on every reload variant, including crouch fallbacks.
	if (GetState() == eReload && !IsTriStateReload() && !IsGrenadeMode())
	{
		const auto PlayReload = [&](const char* Name)
		{
			string128 Key;
			return (*Mode && Play(xr_strconcat(Key, Name, Mode))) || Play(Name);
		};
		if (!xr_strcmp(Action, "reload_half") && IsWorldReloadCrouched(*this) && PlayReload("reload_half_crouch"))
		{
			return;
		}
		if (!PlayReload(Action) && Fallback)
		{
			PlayReload(Fallback);
		}
		return;
	}

	const bool Idle = !xr_strcmp(Action, "idle");
	const bool Shot = !xr_strcmp(Action, "shoot");
	if (Idle || Shot)
	{
		const char* Variant = "";
		if (IsGrenadeLauncherAttached())
		{
			Variant = IsGrenadeMode() ? "_gl_on" : "_gl_off";
		}
		const int Count = GetAmmoElapsed() + GetAmmoChamberElapsed();
		const char* Pose = "";
		if (Idle)
		{
			if (IsMisfire() || GetState() == eMisfire)
			{
				Pose = "_jammed";
			}
			else if (Count == 0)
			{
				Pose = "_empty";
			}
			else if (Count == 1)
			{
				Pose = "_first";
			}
		}
		else if (Count <= 1)
		{
			Pose = "_last";
		}
		string128 Key;
		// Prefer exact pose, then drop optional suffixes in order.
		const auto TryVariant = [&](const char* State, const char* Posture)
		{
			if (*Mode && Play(xr_strconcat(Key, Action, State, Posture, Mode)))
			{
				return true;
			}
			return Play(xr_strconcat(Key, Action, State, Posture));
		};
		if (*Variant && ((*Pose && TryVariant(Variant, Pose)) || TryVariant(Variant, "")))
		{
			return;
		}
		if (*Pose && TryVariant("", Pose))
		{
			return;
		}
		TryVariant("", "");
		return;
	}
	string128 Key;
	if (*Mode && Play(xr_strconcat(Key, Action, Mode)))
	{
		return;
	}
	if (!Play(Action) && Fallback)
	{
		if (!xr_strcmp(Fallback, "idle"))
		{
			PlayWorldMotion("idle");
		}
		else if (!*Mode || !Play(xr_strconcat(Key, Fallback, Mode)))
		{
			Play(Fallback);
		}
	}
}

void CWeapon::OnStateSwitch	(u8 S)
{
	const u8 Previous = GetState();
	inherited::OnStateSwitch(S);
	WorldPartialReload = S == eReload && !IsTriStateReload() && GetAmmoElapsed() > 0;
	if (WorldModelProfile.size())
	{
		if (S == eReload && !IsTriStateReload() && Previous != eReload)
		{
			if (IsGrenadeMode())
			{
				PlayWorldMotion("reload_gl", "idle_gl_on");
			}
			else if (WorldPartialReload)
			{
				PlayWorldMotion("reload_half", "reload");
			}
			else
			{
				PlayWorldMotion(IsWorldReloadCrouched(*this) ? "reload_crouch" : "reload_empty", "reload");
			}
		}
		else if (S == eSwitch)
		{
			PlayWorldMotion(IsGrenadeMode() ? "gl_activate" : "gl_deactivate");
		}
		else if (S == eIdle || S == eShowing || S == eHidden || S == eHiding || S == eMisfire)
		{
			PlayWorldMotion("idle");
		}
	}
	m_BriefInfo_CalcFrame = 0;

	switch (S)
	{
		case eSuicide:
		{
			switch2_Suicide();
			break;
		}
		case eSuicideStop:
		{
			switch2_SuicideStop();
			break;
		}
	}

	if (S == eBore)
	{
		u8 type_to_update = m_bUseLastAmmoType && m_LastShotAmmoType != undefined_ammo_type ? m_LastShotAmmoType : GetTargetAmmoType();

		if (TAmmoBones* AmmoBones = GetComponent<TAmmoBones>())
		{
			AmmoBones->UpdateAmmoBones(this, AmmoElapsed.MagazineElapsed, type_to_update);
		}
	}

	if(EnableDof && GetState()==eReload)
	{
		if(H_Parent()==Level().CurrentEntity() && !fsimilar(m_zoom_params.m_ReloadDof.w,-1.0f))
		{
			CActor* current_actor	= H_Parent() ? H_Parent()->cast_actor() : NULL;
			if (current_actor)
				current_actor->Cameras().AddCamEffector(new CEffectorDOF(m_zoom_params.m_ReloadDof));
		}
	}
}

void CWeapon::switch2_Suicide()
{
	SetPending(true);
	PlaySound("sndSuicide", get_LastFP());
	PlayHUDMotion(SetCurrentStateAnimation("anm_suicide"), EHudMixType::eMixAll, eSuicide);
}

void CWeapon::switch2_SuicideStop()
{
	SetPending(true);
	PlaySound("sndStopSuicide", get_LastFP());
	PlayHUDMotion(SetCurrentStateAnimation("anm_stop_suicide"), EHudMixType::eMixAll, eSuicideStop);
}

void CWeapon::SetSilencerX(int value)
{
	m_iSilencerX = value;
}

void CWeapon::SetSilencerY(int value)
{
	m_iSilencerY = value;
}

bool CWeapon::NeedBlockSprint() const
{
	const u8 State = GetState();
	const static bool IsDelayedWeaponActions = EngineExternal()[EEngineExternalGame::EnableDelayedWeaponActions];

	if (IsDelayedWeaponActions)
	{
		return State != eIdle && State != eSprintStart && State != eSprintEnd || m_bIsAimAnimationPlaying;
	}

	const static bool IsBlockSprintInReload = EngineExternal()[EEngineExternalGame::EnableBlockSprintInReload];

	return State == eFire || State == eFire2 || IsPending() && (State == eKick || State == eSuicide || State == eSuicideStop || IsBlockSprintInReload && State == eReload) || m_bIsAimAnimationPlaying;
}

void CWeapon::render_hud_mode()
{
	RenderLight();
}

bool CWeapon::MovingAnimAllowedNow()
{
	return !IsZoomed();
}

bool CWeapon::IsHudModeNow()
{
	return GetHUDmode() && HudItemData() && !HudItemData()->m_model_combined;
}

void CWeapon::ZoomInc()
{
	float dt = m_lens_zoom_params.delta;
	float oldpos = m_lens_zoom_params.target_position;

	m_lens_zoom_params.target_position += dt;

	SetLensParams(m_lens_zoom_params);

	if ((m_lens_zoom_params.target_position != oldpos) && (m_lens_zoom_params.force_zoom_sound || (m_lens_zoom_params.factor_min != m_lens_zoom_params.factor_max)) && (abs(oldpos - m_lens_zoom_params.target_position) > 0.0001f))
	{
		PlaySound("sndScopeZoomPlus", get_LastFP());
	}

	if (!IsScopeAttached())
	{
		return;
	}

	if (!m_zoom_params.m_bUseDynamicZoom)
	{
		return;
	}

	float delta, min_zoom_factor;
	GetZoomData(m_zoom_params.m_fScopeZoomFactor, delta, min_zoom_factor);

	float f = GetZoomFactor() - delta;
	clamp(f, m_zoom_params.m_fScopeZoomFactor, min_zoom_factor);
	SetZoomFactor(f);

	LastZoomFactor = f;
}

void CWeapon::ZoomDec()
{
	float dt = m_lens_zoom_params.delta;
	float oldpos = m_lens_zoom_params.target_position;

	m_lens_zoom_params.target_position -= dt;

	SetLensParams(m_lens_zoom_params);

	if ((m_lens_zoom_params.target_position != oldpos) && (m_lens_zoom_params.force_zoom_sound || (m_lens_zoom_params.factor_min != m_lens_zoom_params.factor_max)) && (abs(oldpos - m_lens_zoom_params.target_position) > 0.0001f))
	{
		PlaySound("sndScopeZoomMinus", get_LastFP());
	}


	if (!IsScopeAttached())
	{
		return;
	}

	if (!m_zoom_params.m_bUseDynamicZoom)
	{
		return;
	}

	float delta, min_zoom_factor;
	GetZoomData(m_zoom_params.m_fScopeZoomFactor, delta, min_zoom_factor);

	float f = GetZoomFactor() + delta;
	clamp(f, m_zoom_params.m_fScopeZoomFactor, min_zoom_factor);
	SetZoomFactor(f);
	
	LastZoomFactor = f;
}

u32 CWeapon::Cost() const
{
	u32 res = CInventoryItem::Cost();
	if(IsGrenadeLauncherAttached()&&GetGrenadeLauncherName().size()){
		res += pSettings->r_u32(GetGrenadeLauncherName(),"cost");
	}
	if(IsScopeAttached()&&m_scopes.size()){
		res += pSettings->r_u32(GetScopeName(),"cost");
	}
	if(IsSilencerAttached()&&GetSilencerName().size()){
		res += pSettings->r_u32(GetSilencerName(),"cost");
	}
	
	if (AmmoElapsed.MagazineElapsed)
	{
		float w		= pSettings->r_float(m_ammoTypes[AmmoType.MagazineType].c_str(),"cost");
		float bs	= pSettings->r_float(m_ammoTypes[AmmoType.MagazineType].c_str(),"box_size");

		res += iFloor(w * (AmmoElapsed.MagazineElapsed / bs));
	}

	if (iAmmoChamberElapsed)
	{
		float w = pSettings->r_float(getAmmoTypes()[m_ChamberAmmoType].c_str(), "cost");
		float bs = pSettings->r_float(getAmmoTypes()[m_ChamberAmmoType].c_str(), "box_size");

		res += iFloor(w * (iAmmoChamberElapsed / bs));
	}

	return res;
}

float CWeapon::GetHudFov()
{
	float get = inherited::GetHudFov() / m_fHudFovFactor;
	float zoom = m_HudFovZoom ? m_HudFovZoom : Allow3DScopes() && IsLensedScopeInstalled() ? get : (get * Device.fFOV / g_fov);
	get += (zoom - get) * m_zoom_params.m_fZoomRotationFactor;

	float hud_fov = m_fHudFovFactor;
	float zoom_fov = IsGrenadeMode() ? m_fHudFovGLZoomFactor : m_fHudFovZoomFactor;

	if (((IsZoomed() && m_zoom_params.m_fZoomRotationFactor <= 1.f) || (!IsZoomed() && m_zoom_params.m_fZoomRotationFactor > 0.f)))
	{
		hud_fov = hud_fov - (hud_fov - zoom_fov) * m_zoom_params.m_fZoomRotationFactor;
	}

	return get * hud_fov;
}

const CameraRecoil& CWeapon::getCameraRecoil(void) const
{
	return cam_recoil;
}

const CameraRecoil& CWeapon::getCameraZoomRecoil(void) const
{
	return zoom_cam_recoil;
}

bool CWeapon::IsUIForceHiding()
{
	CWeaponBinoculars* bino = cast_weapon_binoculars();

	if (bino && !IsRotatingToZoom())
	{
		return READ_IF_EXISTS(pSettings, r_bool, cNameSect(), "zoom_hide_ui", true);
	}
	else if (get_ScopeStatus() == 1 && !IsRotatingToZoom())
	{
		return READ_IF_EXISTS(pSettings, r_bool, cNameSect(), "zoom_hide_ui", true);
	}
	else if (get_ScopeStatus() == 2 && IsScopeAttached() && !IsRotatingToZoom())
	{
		return READ_IF_EXISTS(pSettings, r_bool, GetScopeName(), "zoom_hide_ui", true);
	}

	return false;
}

bool CWeapon::IsCollimatorInstalled() const
{
	if (!IsScopeAttached() || get_ScopeStatus() != 2)
	{
		return false;
	}

	return READ_IF_EXISTS(pSettings, r_bool, GetScopeName(), "collimator", false);
}

bool CWeapon::IsHudModelForceUnhide() const
{
	return IsCollimatorInstalled() || IsLensedScopeInstalled() && Allow3DScopes() /*|| IsAlterZoomMode() */;
}

bool CWeapon::IsUIForceUnhiding() const
{
	bool result = IsHudModelForceUnhide();

	if (result)
	{
		/*if (buf.IsAlterZoomMode())
			result = true;
		else */if (get_ScopeStatus() == 1)
		{
			result = !READ_IF_EXISTS(pSettings, r_bool, cNameSect(), "zoom_hide_ui", false);
		}
		else if (get_ScopeStatus() == 2 && IsScopeAttached())
		{
			result = !READ_IF_EXISTS(pSettings, r_bool, GetScopeName(), "zoom_hide_ui", false);
		}
	}

	return result;
}

int CWeapon::GetScopeX()
{
	if (bUseAltScope)
	{
		if (m_eScopeStatus != ALife::eAddonPermanent && IsScopeAttached())
		{
			return pSettings->r_s32(GetNameWithAttachmentScope(), "scope_x") * ScaleIcon;
		}
		else
		{
			return 0;
		}
	}

	return pSettings->r_s32(m_scopes[m_cur_scope], "scope_x") * ScaleIcon;
}

int CWeapon::GetScopeY()
{
	if (bUseAltScope)
	{
		if (m_eScopeStatus != ALife::eAddonPermanent && IsScopeAttached())
		{
			return pSettings->r_s32(GetNameWithAttachmentScope(), "scope_y") * ScaleIcon;
		}
		else
		{
			return 0;
		}
	}

	return pSettings->r_s32(m_scopes[m_cur_scope], "scope_y") * ScaleIcon;
}


const shared_str CWeapon::GetScopeName() const
{
	return GetScopeAddonSection(m_scopes[m_cur_scope]);
}

shared_str CWeapon::GetScopeAddonSection(const shared_str& Scope) const
{
	if (bUseAltScope)
	{
		return Scope;
	}

	return pSettings->r_string(Scope, "scope_name");
}

void CWeapon::UpdateAltScope()
{
	bUpdateHUDBonesVisibility = false;
	if (m_eScopeStatus != ALife::eAddonAttachable || !bUseAltScope)
		return;

	shared_str sectionNeedLoad;

	sectionNeedLoad = IsScopeAttached() ? GetNameWithAttachmentScope() : m_section_id;

	if (!pSettings->section_exist(sectionNeedLoad))
		return;

	shared_str vis = pSettings->r_string(sectionNeedLoad, "visual");

	if (vis != cNameVisual())
	{
		cNameVisual_set(vis);
	}

	ReadIconVisualOverride(sectionNeedLoad.c_str());

	shared_str new_hud = pSettings->r_string(sectionNeedLoad, "hud");
	if (new_hud != hud_sect)
	{
		hud_sect = new_hud;

		m_sAimBlendParams[0].Load(hud_sect, "anim_aim_start");
		m_sAimBlendParams[1].Load(hud_sect, "anim_aim_idle");
		m_sAimBlendParams[2].Load(hud_sect, "anim_aim_end");

		m_sGLAimBlendParams[0].Load(hud_sect, "anim_aim_start_g");
		m_sGLAimBlendParams[1].Load(hud_sect, "anim_aim_idle_g");
		m_sGLAimBlendParams[2].Load(hud_sect, "anim_aim_end_g");

		m_sFakeShootBlendParams.Load(hud_sect, "anim_fakeshot");
	}

	hud_sect_cache = hud_sect;
}

shared_str CWeapon::GetNameWithAttachmentScope()
{
	string64 str;
	if (pSettings->line_exist(m_section_id.c_str(), "parent_section"))
	{
		shared_str parent = pSettings->r_string(m_section_id.c_str(), "parent_section");
		xr_sprintf(str, "%s_%s", parent.c_str(), GetScopeName().c_str());
	}
	else
	{
		xr_sprintf(str, "%s_%s", m_section_id.c_str(), GetScopeName().c_str());
	}
	return (shared_str)str;
}

bool CWeapon::bReloadSectionScope(const char* section)
{
	if (!pSettings->line_exist(section, "scopes"))
		return false;

	if (pSettings->r_string(section, "scopes") == NULL)
		return false;

	if (xr_strcmp(pSettings->r_string(section, "scopes"), "none") == 0)
		return false;

	return true;
}

bool CWeapon::bLoadAltScopesParams(const char* section)
{
	if (!pSettings->line_exist(section, "scopes"))
		return false;

	if (pSettings->r_string(section, "scopes") == NULL)
		return false;

	if (xr_strcmp(pSettings->r_string(section, "scopes"), "none") == 0)
		return false;

	if (m_eScopeStatus == ALife::eAddonAttachable)
	{
		const char* str = pSettings->r_string(section, "scopes");
		for (int i = 0, count = _GetItemCount(str); i < count; ++i)
		{
			string128 scope_section;
			_GetItem(str, i, scope_section);
			m_scopes.push_back(scope_section);
		}
	}
	else if (m_eScopeStatus == ALife::eAddonPermanent)
	{
		LoadCurrentScopeParams(section);
	}

	return true;
}

void CWeapon::LoadOriginalScopesParams(const char* section)
{

	if (m_eScopeStatus == ALife::eAddonAttachable)
	{
		if (pSettings->line_exist(section, "scopes_sect"))
		{
			const char* str = pSettings->r_string(section, "scopes_sect");
			for (int i = 0, count = _GetItemCount(str); i < count; ++i)
			{
				string128						scope_section;
				_GetItem(str, i, scope_section);
				m_scopes.push_back(scope_section);
			}
		}
		else
		{
			m_scopes.push_back(section);
		}
	}
	else if (m_eScopeStatus == ALife::eAddonPermanent)
	{
		LoadCurrentScopeParams(section);
	}
}

bool createWpnScopeXML()
{
	if (!pWpnScopeXml)
	{
		pWpnScopeXml = new CUIXml();
	}
	return pWpnScopeXml->Load(CONFIG_PATH, UI_PATH, "scopes.xml");
}

void CWeapon::LoadScopeEffects(const char* Section)
{
	const shared_str OpticalSection = get_ScopeStatus() == ALife::eAddonPermanent ? cNameSect() : shared_str(Section);
	const float WeaponAberration = READ_IF_EXISTS(pSettings, r_float, cNameSect(), "scope_abberation", 0.0f);
	ScopeAberration = READ_IF_EXISTS(pSettings, r_float, OpticalSection, "scope_abberation", WeaponAberration);
	const shared_str WeaponDetector = READ_IF_EXISTS(pSettings, r_string, cNameSect(), "scope_alive_detector", nullptr);
	const shared_str WeaponNightVision = READ_IF_EXISTS(pSettings, r_string, cNameSect(), "scope_nightvision", nullptr);
	const bool HasDynamicZoom = READ_IF_EXISTS(pSettings, r_bool, cNameSect(), "scope_dynamic_zoom", false);
	m_zoom_params.m_sUseBinocularVision = READ_IF_EXISTS(pSettings, r_string, Section, "scope_alive_detector", WeaponDetector.c_str());
	m_zoom_params.m_sUseZoomPostprocess = READ_IF_EXISTS(pSettings, r_string, Section, "scope_nightvision", WeaponNightVision.c_str());
	m_zoom_params.m_bUseDynamicZoom = READ_IF_EXISTS(pSettings, r_bool, Section, "scope_dynamic_zoom", HasDynamicZoom);

	for (const shared_str& Upgrade : m_upgrades)
	{
		const shared_str Parameters = pSettings->r_string(Upgrade, "section");
		process_if_exists_set(Parameters.c_str(), "scope_alive_detector", m_zoom_params.m_sUseBinocularVision, false);
		process_if_exists_set(Parameters.c_str(), "scope_nightvision", m_zoom_params.m_sUseZoomPostprocess, false);
		process_if_exists_set(Parameters.c_str(), "scope_dynamic_zoom", m_zoom_params.m_bUseDynamicZoom, false);
		process_if_exists_set(Parameters.c_str(), "scope_abberation", ScopeAberration, false);
	}

	RefreshScopeDetector();
	RefreshScopeNightVision();
}

void CWeapon::RefreshScopeDetector()
{
	if (m_zoom_params.m_sUseBinocularVision.size() > 0)
	{
		if (TBinocularsVision* Vision = GetOrCreateComponent<TBinocularsVision>())
		{
			Vision->Load(m_zoom_params.m_sUseBinocularVision);
		}
	}
	else if (!cast_weapon_binoculars())
	{
		DestroyComponent<TBinocularsVision>();
	}
}

void CWeapon::RefreshScopeNightVision()
{
	if (m_zoom_params.m_sUseZoomPostprocess.size() > 0)
	{
		if (TWeaponNightVision* NightVision = GetOrCreateComponent<TWeaponNightVision>())
		{
			NightVision->SwitchNightVision(false);
			NightVision->Load(m_zoom_params.m_sUseZoomPostprocess);
		}
	}
	else
	{
		if (TWeaponNightVision* NightVision = GetComponent<TWeaponNightVision>())
		{
			NightVision->SwitchNightVision(false);
			DestroyComponent<TWeaponNightVision>();
		}
	}
}

void CWeapon::LoadCurrentScopeParams(const char* section)
{
	shared_str scope_tex_name = "none";
	bScopeIsHasTexture = false;
	if (pSettings->line_exist(section, "scope_texture"))
	{
		scope_tex_name = pSettings->r_string(section, "scope_texture");
		if (xr_strcmp(scope_tex_name, "none") != 0)
			bScopeIsHasTexture = true;
	}

	m_zoom_params.m_fScopeZoomFactor = pSettings->r_float(section, "scope_zoom_factor");

	LoadScopeEffects(section);

	if (m_UIScope)
	{
		xr_delete(m_UIScope);
	}

	if (!g_dedicated_server)
	{
		if (bScopeIsHasTexture)
		{
			m_UIScope = new CUIStatic();
			bool result = createWpnScopeXML();
			if (result && pWpnScopeXml->NavigateToNode(scope_tex_name.c_str()))
				CUIXmlInit::InitWindow(*pWpnScopeXml, scope_tex_name.c_str(), 0, m_UIScope);
			else
			{
				if (result)
					Msg("! Missing scope [%s] in scopes.xml. Trying to use scope as texture.", scope_tex_name.c_str());

				m_UIScope->InitTexture(scope_tex_name.c_str());
				m_UIScope->SetStretchTexture(true);
				m_UIScope->SetWndPos(Fvector2().set(0, 0));
				m_UIScope->SetWndSize(Fvector2().set(UI_BASE_WIDTH, UI_BASE_HEIGHT));
			}
		}
	}
}

void CWeapon::GiveAmmoFromMagToChamber()
{
	if (!m_bAmmoInChamber)
		return;

	if (IsGrenadeMode())
		return;

	if (m_magazine.empty())
		return;

	if (!m_chamber.empty())
		return;

	CCartridge FirstBulletInMag;
	while (iAmmoChamberElapsed < iChamberSize)
	{
		FirstBulletInMag = m_magazine.back();
		m_ChamberAmmoType = AmmoType.MagazineType;
		m_DefaultCartridgeInChamber = FirstBulletInMag;
		m_magazine.pop_back();
		--AmmoElapsed.MagazineElapsed;

		m_chamber.push_back(FirstBulletInMag);
		++iAmmoChamberElapsed;
	}
}

void CWeapon::DeleteAmmoInChamber()
{
	if (!m_bAmmoInChamber)
		return;

	if (m_chamber.empty())
		return;

	--iAmmoChamberElapsed;
	m_chamber.pop_back();
}

void CWeapon::UnloadChamber(bool spawn_ammo)
{
	xr_map<shared_str, u16> l_ammo;

	while (!m_chamber.empty())
	{
		CCartridge& l_cartridge = m_chamber.back();
		xr_map<shared_str, u16>::iterator l_it;
		for (l_it = l_ammo.begin(); l_ammo.end() != l_it; ++l_it)
		{
			if (l_cartridge.m_ammoSect == l_it->first)
			{
				++(l_it->second);
				break;
			}
		}

		if (l_it == l_ammo.end()) l_ammo[l_cartridge.m_ammoSect] = 1;
		m_chamber.pop_back();
		--iAmmoChamberElapsed;
	}

	//VERIFY((u32)iAmmoInChamberElapsed == m_chamber.size());

	if (spawn_ammo)
	{
		ReturnAmmoToInventory(l_ammo);
	}

	if (IsGameTypeSingleCompatible() && ParentIsActor())
	{
		int	AC = GetSuitableAmmoTotal();
		Actor()->callback(GameObject::eOnWeaponMagazineEmpty)(lua_game_object(), AC);
	}

	if (!spawn_ammo)
		return;

	if (GetState() == eIdle)
	{
		SwitchState(eIdle);
	}

	if (!IsGrenadeMode() && m_bUseChamberInUpdateBones && m_bAmmoInChamber)
	{
		if (TAmmoBones* AmmoBones = GetComponent<TAmmoBones>())
		{
			AmmoBones->UpdateAmmoBones(this, AmmoElapsed.MagazineElapsed, AmmoType.MagazineType);
		}

		if (TLiteAmmoBones* LiteAmmoBones = GetComponent<TLiteAmmoBones>())
		{
			LiteAmmoBones->UpdateLiteAmmoBones(this, GetCurrentElapsed() + iAmmoChamberElapsed);
		}
	}
}

void CWeapon::LoadChamber()
{
	m_BriefInfo_CalcFrame = 0;

	if (!m_pInventory)
	{
		return;
	}

	if (m_set_next_ammoType_on_reload != undefined_ammo_type)
	{
		m_ChamberAmmoType = m_set_next_ammoType_on_reload;
		m_set_next_ammoType_on_reload = undefined_ammo_type;
	}

	if (!unlimited_ammo())
	{
		if (m_ammoTypes.size() <= m_ChamberAmmoType)
		{
			return;
		}

		const char* tmp_sect_name = m_ammoTypes[m_ChamberAmmoType].c_str();

		if (!tmp_sect_name)
		{
			return;
		}

		//попытаться найти в инвентаре патроны текущего типа
		PIItem get_any = m_pInventory->GetAny(tmp_sect_name);
		m_pCurrentAmmo = get_any != nullptr ? get_any->cast_weapon_ammo() : nullptr;

		if (m_pCurrentAmmo == nullptr)
		{
			for (u8 i = 0; i < u8(m_ammoTypes.size()); ++i)
			{
				//проверить патроны всех подходящих типов
				get_any = m_pInventory->GetAny(m_ammoTypes[i].c_str());
				m_pCurrentAmmo = get_any != nullptr ? get_any->cast_weapon_ammo() : nullptr;
				if (m_pCurrentAmmo != nullptr)
				{
					m_ChamberAmmoType = i;
					break;
				}
			}
		}
	}

	//нет патронов для перезарядки
	if (m_pCurrentAmmo == nullptr && !unlimited_ammo())
	{
		return;
	}

	if (m_DefaultCartridgeInChamber.m_LocalAmmoType != m_ChamberAmmoType)
	{
		m_DefaultCartridgeInChamber.Load(m_ammoTypes[m_ChamberAmmoType].c_str(), m_ChamberAmmoType);
	}

	CCartridge l_cartridge = m_DefaultCartridgeInChamber;
	while (iAmmoChamberElapsed < iChamberSize)
	{
		if (!unlimited_ammo())
		{
			if (!m_pCurrentAmmo->Get(l_cartridge))
			{
				break;
			}
		}

		++iAmmoChamberElapsed;
		l_cartridge.m_LocalAmmoType = m_ChamberAmmoType;
		m_chamber.push_back(l_cartridge);
	}

	//выкинуть коробку патронов, если она пустая
	if (m_pCurrentAmmo != nullptr && !m_pCurrentAmmo->m_boxCurr && OnServer())
	{
		m_pCurrentAmmo->SetDropManual(true);
	}

	if (TAmmoBones* AmmoBones = GetComponent<TAmmoBones>())
	{
		AmmoBones->UpdateAmmoBones(this, AmmoElapsed.MagazineElapsed, m_ChamberAmmoType);
	}

	if (TLiteAmmoBones* LiteAmmoBones = GetComponent<TLiteAmmoBones>())
	{
		LiteAmmoBones->UpdateLiteAmmoBones(this, GetCurrentElapsed() + iAmmoChamberElapsed);
	}

	m_pCurrentAmmo = nullptr;

	VERIFY((u32)iAmmoChamberElapsed == m_chamber.size());
}

bool CWeapon::GetScopeBack()
{
	if (bUseAltScope && m_eScopeStatus != ALife::eAddonPermanent && IsScopeAttached())
	{
		return !!READ_IF_EXISTS(pSettings, r_bool, GetNameWithAttachmentScope(), "scope_back", false);
	}

	return !!READ_IF_EXISTS(pSettings, r_bool, ScopeAttachable() ? GetScopeName() : cNameSect(), "scope_back", false);
}

u32 CWeapon::FakeReload()
{
	const u32 MagCapacity = GetMagCapacity();

	if (unlimited_ammo())
	{
		return MagCapacity;
	}

	const u32 InBox = GetAmmoCount(GetTargetAmmoType(IsGrenadeMode())) + AmmoElapsed.MagazineElapsed;
	return clampr(InBox, 0u, MagCapacity);
}

void CWeapon::SpawnAnimatedShell(const shared_str& Section, const Fmatrix& Pose, const Fvector& Linear, const Fvector& Angular)
{
	SpawnShell(Section, {.Pose = Pose, .LinearVelocity = Fvector().add(Linear, ParentLinearVelocity()),
		.AngularVelocity = Angular});
}

bool CWeapon::ScheduleShotCasing(const shared_str& Section)
{
	if (ReloadShellBindings.empty() || !GetHUDmode() || !m_bStopAtEndAnimIsRunning || !m_current_motion_def || !m_current_motion.size() ||
		!IsShotCasing(m_current_motion.c_str()))
	{
		return false;
	}

	auto* Hud = HudItemData();
	if (!Hud)
	{
		return false;
	}

	for (const auto& Binding : ReloadShellBindings)
	{
		if (Binding.Animation != m_current_motion || Binding.ShellSection.size() || Binding.Speed ||
			Hud->m_model->LL_BoneID(Binding.Bone) == BI_NONE)
		{
			continue;
		}

		for (const auto& Mark : m_current_motion_def->marks)
		{
			if (Mark.name != Binding.Mark || Mark.is_empty())
			{
				continue;
			}

			// A burst may replace the active clip before this casing leaves the HUD.
			const float Time = Mark.intervals.front().first;
			if (!_valid(Time) || Time <= 0.f || Time > float(m_dwMotionEndTm - m_dwMotionStartTm) / 1000.f)
			{
				continue;
			}
			g_pGameLevel->schedule_callback(this, iCeil(Time * 1000.f),
				[this, Section, Time, Alias = Binding.Animation, Name = Binding.Bone, Variant = m_started_rnd_anim_idx, HudName = HudSection()]()
				{
					auto* Item = HudItemData();
					if (Item && GetHUDmode() && HudSection() == HudName)
					{
						const u16 Bone = Item->m_model->LL_BoneID(Name);
						Fmatrix Pose;
						Fvector Linear = zero_vel, Angular = zero_vel;
						if (Bone != BI_NONE && g_player_hud->ShellMotion(*Item, Alias, Variant, Bone, Time, Linear, Angular, &Pose))
						{
							SpawnAnimatedShell(Section, Pose, Linear, Angular);
							return;
						}
					}
					StartShellEjection(ParentLinearVelocity(), Section);
				});
			return true;
		}
	}
	return false;
}

void CWeapon::EjectReloadShells(const motion_marks& Mark)
{
	if (ReloadShellBindings.empty() || !GetHUDmode())
	{
		return;
	}

	attachable_hud_item* Hud = HudItemData();
	if (Hud == nullptr)
	{
		return;
	}

	const shared_str* CasingSection = nullptr;
	if (!m_ShellMeshes.empty())
	{
		const auto Section = m_ShellMeshes.find(GetAmmoType());
		CasingSection = Section == m_ShellMeshes.end() ? &m_ShellMeshes.begin()->second : &Section->second;
	}
	for (const ReloadShellBinding& Binding : ReloadShellBindings)
	{
		if (Binding.Animation != m_current_motion || Binding.Mark != Mark.name)
		{
			continue;
		}

		const shared_str* ShellSection = Binding.ShellSection.size() ? &Binding.ShellSection : CasingSection;
		const u16 Bone = Hud->m_model->LL_BoneID(Binding.Bone);
		if (ShellSection == nullptr || Bone == BI_NONE)
		{
			continue;
		}

		Hud->update(false);
		Fmatrix Pose;
		Hud->m_model->LL_GetBoneWorldTransform(Bone, Hud->m_item_transform, Pose);
		Device.transform_hud2world(Pose);
		// Remove projection scale before extracting the bone rotation.
		Pose.k.normalize_safe();
		Pose.i.crossproduct(Pose.j, Pose.k).normalize_safe();
		Pose.j.crossproduct(Pose.k, Pose.i);

		const float Speed = Binding.Speed.value_or(0.f);
		Fvector Direction = Speed > 0.f ? Pose.k : zero_vel;
		if (Speed > 0.f && Binding.Direction.square_magnitude() > 0.f)
		{
			get_ParticlesXFORM().transform_dir(Direction, Binding.Direction);
			Direction.normalize_safe();
		}
		else if (!Binding.Speed || Speed > 0.f)
		{
			Fvector Linear = zero_vel, Angular = zero_vel;
			const float Elapsed = (float(Device.dwTimeGlobal) - float(m_dwMotionStartTm)) / 1000.f;
			for (auto It = Mark.intervals.rbegin(); It != Mark.intervals.rend(); ++It)
			{
				if (It->first <= Elapsed)
				{
					g_player_hud->ShellMotion(*Hud, Binding.Animation, m_started_rnd_anim_idx, Bone, It->first, Linear, Angular, Binding.Speed ? nullptr : &Pose);
					break;
				}
			}
			if (!Binding.Speed)
			{
				SpawnAnimatedShell(*ShellSection, Pose, Linear, Angular);
				continue;
			}
			if (Linear.square_magnitude() > EPS_S)
			{
				Direction.normalize_safe(Linear);
			}
		}
		SpawnShell(*ShellSection, {.Pose = Pose, .LinearVelocity = ParentLinearVelocity(), .Direction = Direction,
			.Speed = Speed, .Dispersion = Binding.Dispersion});
	}
}

void CWeapon::OnMotionMark(u8 state, const motion_marks& mark)
{
	inherited::OnMotionMark(state, mark);

	if (state == eReload && GetState() == eReload)
	{
		EjectReloadShells(mark);
	}

	bool for_grenade = IsGrenadeMode();

	if (state == eReload && !m_bTriStateReload && mark.name == "Left")
	{
		u32 current_configuration = FakeReload();

		if (TAmmoBones* AmmoBones = GetComponent<TAmmoBones>())
		{
			AmmoBones->UpdateAmmoBones(this, current_configuration, GetTargetAmmoType());
		}

		if (TMagAmmoBones* MagAmmoBones = GetComponent<TMagAmmoBones>())
		{
			MagAmmoBones->UpdateMagAmmoBones(this, GetTargetAmmoType(for_grenade));
		}

		if (TGrenadeLauncherAmmoBones* GLAmmoBones = GetComponent<TGrenadeLauncherAmmoBones>())
		{
			GLAmmoBones->UpdateGLAmmoBones(this, GetTargetAmmoType(true));
		}

		if (TLiteAmmoBones* LiteAmmoBones = GetComponent<TLiteAmmoBones>())
		{
			LiteAmmoBones->UpdateLiteAmmoBones(this, current_configuration);
		}
	}

	if (state == eReload && !m_bTriStateReload && mark.name == "Left2")
	{
		if (TMagAmmoBones* MagAmmoBones = GetComponent<TMagAmmoBones>())
		{
			MagAmmoBones->UpdateMagAmmoBones(this, GetTargetAmmoType(for_grenade));
		}
	}

	if (state == eKick && mark.name == "Left")
	{
		MakeWeaponKick(Device.vCameraPosition, Device.vCameraDirection);
	}
}

bool CWeapon::ScopeFit(CScope* pIItem) const
{
	for (const shared_str& scope : m_scopes)
	{
		if (GetScopeAddonSection(scope) == pIItem->cNameSect())
		{
			return true;
		}
	}

	return false;
}

int CWeapon::GetMagCapacity()
{
	int size = iMagazineSize;

	if (!IsGrenadeMode())
	{
		for (auto& ammo_pair : m_mags_capacity)
		{
			if (ammo_pair.first == GetTargetAmmoType())
			{
				size = ammo_pair.second;
			}
		}
	}

	return std::clamp(size, 0, int(u16(-1)));
}

bool CWeapon::IsActionProcessing() const
{
	const static bool is_suicide = false;
	return is_suicide;
}

float CWeapon::GetLensFOV() const
{
	float factor = m_lens_zoom_params.factor_min + (m_lens_zoom_params.factor_max - m_lens_zoom_params.factor_min) * m_lens_zoom_params.real_position;

	float fov = (g_fov / 2.0f) * PI / 180.0f;
	float result = 2.0f * atan(tan(fov) / factor) * 180.0f / PI;

	return result;
}

void CWeapon::LoadNightBrightnessParamsFromSection(shared_str sect)
{
	stepped_params last = m_lens_night_brightness;

	m_lens_night_brightness.max_value = READ_IF_EXISTS(pSettings, r_float, sect, "max_night_brightness", 1.0f) / 3.0f;
	m_lens_night_brightness.min_value = READ_IF_EXISTS(pSettings, r_float, sect, "min_night_brightness", 1.0f) / 3.0f;
	m_lens_night_brightness.steps = READ_IF_EXISTS(pSettings, r_u32, sect, "steps_brightness", 0);
	m_lens_night_brightness.jitter = READ_IF_EXISTS(pSettings, r_float, sect, "jitter_brightness", 1.0f);
	m_lens_night_brightness.min_factor = READ_IF_EXISTS(pSettings, r_float, sect, "scope_nightvision_min_factor", 0.0f);

	u32 DefaultStep = READ_IF_EXISTS(pSettings, r_u32, sect, "default_brightness_step", m_lens_night_brightness.steps);
	for (const shared_str& Upgrade : m_upgrades)
	{
		const shared_str Parameters = pSettings->r_string(Upgrade, "section");
		float Value;
		if (process_if_exists_set(Parameters.c_str(), "max_night_brightness", Value, false))
		{
			m_lens_night_brightness.max_value = Value / 3.0f;
		}
		if (process_if_exists_set(Parameters.c_str(), "min_night_brightness", Value, false))
		{
			m_lens_night_brightness.min_value = Value / 3.0f;
		}
		if (process_if_exists_set(Parameters.c_str(), "steps_brightness", m_lens_night_brightness.steps, false))
		{
			DefaultStep = m_lens_night_brightness.steps;
		}
		process_if_exists_set(Parameters.c_str(), "default_brightness_step", DefaultStep, false);
		process_if_exists_set(Parameters.c_str(), "jitter_brightness", m_lens_night_brightness.jitter, false);
		process_if_exists_set(Parameters.c_str(), "scope_nightvision_min_factor", m_lens_night_brightness.min_factor, false);
	}

	bool b_r2 = !!psDeviceFlags.test(rsR2);
	b_r2 |= !!psDeviceFlags.test(rsR4);

	if (!b_r2 && m_lens_night_brightness.max_value > 1.0f)
	{
		m_lens_night_brightness.max_value = 1.0f;
	}

	if (abs(m_lens_night_brightness.max_value - last.max_value) > EPS || fabs(m_lens_night_brightness.min_value - last.min_value) > EPS || m_lens_night_brightness.steps != last.steps)
	{
		if (m_lens_night_brightness.lens_night_brightness_saved_step >= 0 && m_lens_night_brightness.steps > 0)
		{
			m_lens_night_brightness.cur_step = m_lens_night_brightness.lens_night_brightness_saved_step;
			m_lens_night_brightness.lens_night_brightness_saved_step = -1;
		}
		else
		{
			m_lens_night_brightness.cur_step = DefaultStep;
		}

		SetNightBrightness(m_lens_night_brightness.cur_step, false);
	}
}

void CWeapon::ChangeNightBrightness(int steps)
{
	if (m_lens_night_brightness.steps == 0)
	{
		m_lens_night_brightness.cur_value = m_lens_night_brightness.min_value;
		return;
	}

	SetNightBrightness(m_lens_night_brightness.cur_step + steps, true);
}

void CWeapon::SetNightBrightness(int steps, bool use_sound)
{
	int last_steps = m_lens_night_brightness.cur_step;

	m_lens_night_brightness.cur_step = steps;
	if (m_lens_night_brightness.cur_step <= 0)
	{
		m_lens_night_brightness.cur_step = 0;
		m_lens_night_brightness.cur_value = m_lens_night_brightness.min_value;
	}
	else if (m_lens_night_brightness.cur_step >= m_lens_night_brightness.steps)
	{
		m_lens_night_brightness.cur_step = m_lens_night_brightness.steps;
		m_lens_night_brightness.cur_value = m_lens_night_brightness.max_value;
	}
	else
	{
		float delta = (m_lens_night_brightness.max_value - m_lens_night_brightness.min_value) / m_lens_night_brightness.steps;
		m_lens_night_brightness.cur_value = m_lens_night_brightness.min_value + delta * m_lens_night_brightness.cur_step;
	}

	if (use_sound)
	{
		if (last_steps > m_lens_night_brightness.cur_step)
		{
			PlaySound("sndScopeBrightnessMinus", get_LastFP());
		}
		else if (last_steps < m_lens_night_brightness.cur_step)
		{
			PlaySound("sndScopeBrightnessPlus", get_LastFP());
		}
	}

	if (last_steps != m_lens_night_brightness.cur_step)
	{
		UpdateZoomCrosshairUI();
	}
}

void CWeapon::UpdateZoomCrosshairUI()
{
	if (m_UIScope != nullptr)
	{
		if (m_UIScope->WindowName() == "switchable_zoom_wnd")
		{
			for (int i = 0; i <= m_lens_night_brightness.steps; ++i)
			{
				static shared_str child_name;
				child_name.printf("auto_static_%d", i);
				if (CUIWindow* child = m_UIScope->FindChild(child_name))
				{
					child->Show(i == m_lens_night_brightness.cur_step);
				}
			}
		}
	}
}

void CWeapon::SetLensParams(lens_zoom_params& params)
{
	if (params.factor_max < params.factor_min)
	{
		float t = params.factor_min;
		params.factor_min = params.factor_max;
		params.factor_max = t;
	}

	if (params.target_position < 0.0f)
	{
		params.target_position = 0.0f;
	}
	else if (params.target_position > 1.0f)
	{
		params.target_position = 1.0f;
	}

	if (params.real_position < 0.0f)
	{
		params.real_position = 0.0f;
	}
	else if (params.real_position > 1.0f)
	{
		params.real_position = 1.0f;
	}

	m_lens_zoom_params = params;
}

void CWeapon::UpdateLensFactor(u32 timedelta)
{
	lens_zoom_params lens_params_tmp = m_lens_zoom_params;
	lens_zoom_params lens_params_final = lens_params_tmp;

	float dt_needed = lens_params_tmp.target_position - lens_params_tmp.real_position;

	if (lens_params_tmp.speed < EPS)
	{
		lens_params_final.real_position = lens_params_tmp.target_position;
		SetLensParams(lens_params_final);
	}
	else if (abs(dt_needed) > EPS)
	{
		if (lens_params_tmp.gyro_period > EPS)
		{
			float zoom_remains = abs(dt_needed) / lens_params_tmp.speed;
			float snd_remains = lens_params_tmp.gyro_period - Device.GetTimeDeltaSafe(lens_params_tmp.last_gyro_snd_time) / 1000.0f;

			if (snd_remains > zoom_remains && snd_remains > 0.0f)
			{
				lens_params_tmp.speed = abs(dt_needed) / snd_remains;
			}
		}

		float dt = timedelta * lens_params_tmp.speed / 1000.0f;

		if (dt < abs(dt_needed))
		{
			if (lens_params_tmp.gyro_period > EPS)
			{
				if (Device.GetTimeDeltaSafe(lens_params_tmp.last_gyro_snd_time) / 1000.0f > lens_params_tmp.gyro_period)
				{
					PlaySound("sndScopeZoomGyro", get_LastFP());
					lens_params_final.last_gyro_snd_time = Device.dwTimeGlobal;
				}
			}
			lens_params_final.real_position += copysign(dt, dt_needed);
		}
		else
		{
			lens_params_final.real_position = lens_params_tmp.target_position;
		}

		SetLensParams(lens_params_final);
	}
}

float CWeapon::GetNightPPEFactor()
{
	float val = -1.0f;
	float min_factor = m_lens_night_brightness.min_factor;

	if (min_factor < 0.0f)
	{
		min_factor = 0.0f;
	}

	if (min_factor > 1.0f)
	{
		min_factor = 1.0f;
	}

	float brightness = (m_lens_night_brightness.steps > 0) ? m_lens_night_brightness.cur_step / static_cast<float>(m_lens_night_brightness.steps) : 1.0f;

	val = min_factor + (1.0f - min_factor) * brightness;

	return val;
}

void CWeapon::MakeWeaponKick(Fvector& pos, Fvector& dir)
{
	CCartridge c;
	c.m_flags.zero();

	c.param_s.buckShot = 1;
	c.param_s.impair = 1.0f;
	c.param_s.kDisp = 1.0f;
	c.param_s.kHit = 1.0f;
	c.param_s.kImpulse = 1.0f;
	c.param_s.kAP = m_fast_kick_params.ap;
	c.param_s.fWallmarkSize = m_fast_kick_params.wallmark_size;
	c.bullet_material_idx = GMLib.GetMaterialIdx(*m_fast_kick_params.material);
	c.param_s.u8ColorID = 0;
	c.m_LocalAmmoType = 0;
	c.param_s.kAirRes = 1.0f;
	c.m_InvShortName = nullptr;

	Level().BulletManager().AddBullet(pos, dir, 10000.0f, 0.0f, 0.0f, H_Parent()->ID(), ID(), m_fast_kick_params.htype, m_fast_kick_params.hdist, c, 1.0f, true, false);

	c.bullet_material_idx = GMLib.GetMaterialIdx("objects\\clothes");
	c.param_s.fWallmarkSize = EPS_L;

	Fvector tmpdir = zero_vel, right = zero_vel, up = zero_vel;

	u32 cnt = m_fast_kick_params.cnt;

	for (int i = 0; i < cnt; ++i)
	{
		tmpdir = dir;
		Fvector::generate_orthonormal_basis_normalized(tmpdir, up, right);

		up.mul(m_fast_kick_params.disp_ver);
		right.mul(m_fast_kick_params.disp_hor);

		tmpdir.sub(up);
		tmpdir.sub(right);

		up.mul(2.0f * i / static_cast<float>(cnt));
		right.mul(2.0f * i / static_cast<float>(cnt));

		tmpdir.add(up);
		tmpdir.add(right);

		Level().BulletManager().AddBullet(pos, tmpdir, 10000.0f, m_fast_kick_params.hp, m_fast_kick_params.imp, H_Parent()->ID(), ID(), m_fast_kick_params.htype, m_fast_kick_params.hdist, c, 1.0f, true, false);
	}
}

void CWeapon::net_Relcase(CObject* object)
{
	if (object == H_Parent())
	{
		WeaponOwner = nullptr;
		OwnerWeaponModifiers = &WeaponModifiers::DefaultCoefficients;
		UseSinglePlayerHitPower = false;
	}
	inherited::net_Relcase(object);

	if (TBinocularsVision* Vision = GetComponent<TBinocularsVision>())
	{
		Vision->remove_links(object);
	}
}

void CWeapon::OnChangeVisual()
{
	inherited::OnChangeVisual();

	if (Visual() == nullptr)
	{
		return;
	}

	UpdateAddonsVisibility();
	ProcessScope();

	if (TLiteAmmoBones* LiteAmmoBones = GetComponent<TLiteAmmoBones>())
	{
		LiteAmmoBones->UpdateLiteAmmoBones(this, GetCurrentElapsed() + iAmmoChamberElapsed);
	}

	if (TAmmoBones* AmmoBones = GetComponent<TAmmoBones>())
	{
		AmmoBones->UpdateAmmoBones(this, AmmoElapsed.MagazineElapsed, GetTargetAmmoType());
	}

	if (TGrenadeLauncherAmmoBones* GLAmmoBones = GetComponent<TGrenadeLauncherAmmoBones>())
	{
		GLAmmoBones->UpdateGLAmmoBones(this, GetTargetAmmoType(true));
	}
}

void CWeapon::on_a_hud_attach()
{
	inherited::on_a_hud_attach();

	if (ReloadShellHudSection != HudSection())
	{
		LoadReloadShellBindings();
	}
	attachable_hud_item* Hud = HudItemData();
	ReloadShellMarksAvailable = !m_ShellMeshes.empty() && !ReloadShellBindings.empty() && Hud && HasReloadCasingMark(*Hud);
	ForceUpdateHUD();
}

#include "memory_manager.h"
#include "enemy_manager.h"
// нормальный оптимизированный фикс 
// чтобы сталкеры которые не попадают в камеру
// и находятся далеко от нас могли полноценно поддерживать бой
// а не устраивать пистолетные дуэли
bool CWeapon::AlwaysTheCrow()
{
	if (H_Parent() && H_Parent()->cast_stalker() && H_Parent()->cast_stalker()->memory().enemy().selected() && m_pInventory && m_pInventory->ActiveItem() == this && !m_strapped_mode)
		return true;

	return inherited::AlwaysTheCrow();
}

s32 CWeapon::GetAutoAimPeriod() const
{
	if (m_bGaussScreen)
	{
		return m_iAutoAimTime;
	}

	return 0;
}

static bool is_visible_by_thermovisor(CObject* pointer)
{
	if (smart_cast<CAI_Crow*>(pointer))
	{
		return true;
	}

	if (smart_cast<CAI_Bloodsucker*>(pointer))
	{
		return false;
	}

	return ((pointer != nullptr) ? !!pointer->cast_entity_alive() : false);
}

bool CWeapon::IsAutoAimHaveTarget()
{
	Fvector pos = get_LastFP(), dir = get_LastFD();

	collide::rq_result rqr;

	bool is_aim_exist = Level().ObjectSpace.RayPick(pos, dir, 1000.0f, collide::rq_target::rqtObject, rqr, H_Parent());

	if (m_bAutoAimOnlyAlive && !is_visible_by_thermovisor(rqr.O))
	{
		is_aim_exist = false;
	}

	CEntityAlive* entity_alive = rqr.O != nullptr ? rqr.O->cast_entity_alive() : nullptr;

	if (is_aim_exist && m_bAutoAimIgnoreDead && (entity_alive != nullptr && !entity_alive->g_Alive() || entity_alive == nullptr))
	{
		is_aim_exist = false;
	}

	return is_aim_exist;
}

bool CWeapon::NeedMovementBlend() const
{
	if (UseBlendMovement())
	{
		return true;
	}

	if (IsZoomed())
	{
		return false;
	}

	return inherited::NeedMovementBlend();
}

bool CWeapon::AllowSafemode() const
{
	const u8 state = GetState();
	return m_bAllowSafemode && !IsZoomed() && state != eSprintStart && (state == eIdle || !IsPending() || state == eSafemodeSwitch || state == eSwitchMode);
}

void CWeapon::OnSafemodeOut()
{
	CActor* pActor = H_Parent() != nullptr ? H_Parent()->cast_actor() : nullptr;

	if (pActor == nullptr)
	{
		return;
	}

	ResetSubStateTime();

	if (HudItemData() != nullptr)
	{
		if (m_sSafemodeBlendParams[0].has_motion && m_sSafemodeBlendParams[1].has_motion && m_sSafemodeBlendParams[2].has_motion)
		{
			bool Mix = !IsBlendAnmActive(m_sSafemodeBlendParams[2].camera_name);
			PlayBlendAnm(m_sSafemodeBlendParams[2].camera_name, m_sSafemodeBlendParams[2].speed_power.x, m_sSafemodeBlendParams[2].speed_power.y,
				m_sSafemodeBlendParams[2].blend_params, false, Mix, true, g_player_hud->attached_item(1) ? 0 : 2, 0, script_layer::EBlendLayers::eSafemodeOut);
		}

		if (m_eSoundsFlags2.test(ESoundsFlags2::sf_safemode_in_out))
		{
			PlaySound("sndSafemodeOut", get_LastFP());
		}

		if (m_safemode_cams[0].size() > 0 && m_safemode_cams[1].size() > 0)
		{
			StartCamEffector(m_safemode_cams[1]);
		}
	}
}

THudLightLaser* CWeapon::GetLightLaser()
{
	return GetComponent<THudLightLaser>();
}

float CWeapon::GetAddonRecoil() const
{
	const float silencerFactor = cur_silencer_koef.attached_recoil;
	const float scopeFactor = m_scope_recoil.m_fScopeAttachedRecoil;
	const float grenadeFactor = m_fGrenadeAttachedRecoil;

	float reduction = 1.0f;

	if (IsZoomed())
	{
		reduction = m_scope_recoil.m_fScopeAttachedRecoilReduction;
	}

	reduction = std::max(reduction, 0.01f);

	const float adjustedScopeFactor = scopeFactor / reduction;
	const float finalRecoil = adjustedScopeFactor * silencerFactor * grenadeFactor;

//	Msg("GetAddonRecoil: silencer=%.3f, grenade=%.3f, adjustedScope=%.3f, result=%.3f",
//		silencerFactor, grenadeFactor,  adjustedScopeFactor, finalRecoil);

	return finalRecoil;
}
