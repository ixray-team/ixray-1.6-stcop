#include "StdAfx.h"
#include "Weapon.h"
#include "Weapons/Components/HudCartridges.h"
#include "Weapons/WeaponBoneVisibility.h"
#include "entity_alive.h"
#include "inventory_item_impl.h"
#include "Inventory.h"
#include "InventoryWeaponSlotLayout.h"
#include "xrServer_Objects_ALife_Items.h"
#include "Actor.h"
#include "EffectorNightVision.h"
#include "ActorEffector.h"
#include "Level.h"
#include "../xrEngine/xr_level_controller.h"
#include "../xrEngine/EngineAPI.h"
#include "../xrEngine/IGame_ObjectPool.h"
#include "game_cl_base.h"
#include "../Include/xrRender/Kinematics.h"
#include "ai_object_location.h"
#include "../xrPhysics/MathUtils.h"
#include "object_broker.h"
#include "player_hud.h"
#include "PlayerHudUtils.h"
#include "GamePersistent.h"
#include "debug_renderer.h"
#include "clsid_game.h"
#include "WeaponBinocularsVision.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include "../../xrUI/UIXmlInit.h"
#include "Torch.h"
#include "TacticalFlashLaser.h"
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
#include "Weapons/Components/ScopeLensZoom.h"
#include "Weapons/Components/ScopeBrightness.h"
#include "Weapons/Components/HudCartridges.h"
#include "WeaponAmmo.h"
#include "ParticlesObject.h"
#include "Silencer.h"
#include "GrenadeLauncher.h"
#include "ui/UIGameCustom.h"
#include "../xrEngine/xr_input.h"
#include <algorithm>

#include "SaveObjectHelpers.h"

#define WEAPON_REMOVE_TIME		60000
#define ROTATION_TIME			0.25f

bool	b_toggle_weapon_aim		= false;
extern CUIXml*	pWpnScopeXml;

ENGINE_API extern float psHUD_FOV_def;
ENGINE_API extern bool g_3d_scopes;

namespace WeaponSprint
{
	bool IsRunning(const CActor& Actor)
	{
		const u32 Movement = Actor.GetMovementState(ACTOR_DEFS::EMovementStates::eReal);
		return (Movement & ACTOR_DEFS::EMoveCommand::mcSprint) != 0 && (Movement & (ACTOR_DEFS::EMoveCommand::mcJump | ACTOR_DEFS::EMoveCommand::mcFall)) == 0;
	}
}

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

void CWeapon::UpdateXForm()
{
	if (!H_Parent())
	{
		return;
	}

	CGameObject* go = H_Parent()->cast_game_object();
	if (go == nullptr)
	{
		return;
	}

	if (go->cast_trader())
	{
		return;
	}

	if (!go->cast_entity_alive())
	{
		if (!IsGameTypeSingle())
		{
			UpdatePosition(H_Parent()->XFORM());
			UpdatePosition_alt(H_Parent()->XFORM());
		}
		return;
	} 

	const CInventoryOwner* parent = go->cast_inventory_owner();
	if (!parent)
	{
		return;
	}

	if (!m_can_be_strapped_rifle)
	{
		if (parent->attached(this))
		{
			return;
		}
	}

	IKinematics* V = PKinematics(go->Visual());
	VERIFY(V);

	u16 boneL = BI_NONE, boneR = BI_NONE, boneR2 = BI_NONE;

	if ((m_strap_bone0_id == BI_NONE || m_strap_bone1_id == BI_NONE) && m_can_be_strapped_rifle)
	{
		m_strap_bone0_id = V->LL_BoneID(m_strap_bone0);
		m_strap_bone1_id = V->LL_BoneID(m_strap_bone1);
	}

	if (parent->inventory().GetActiveSlot() != CurrSlot() && m_can_be_strapped_rifle)
	{
		boneR = m_strap_bone0_id;
		boneR2 = m_strap_bone1_id;
		boneL = boneR;

		if (!m_strapped_mode_rifle)
		{
			m_strapped_mode_rifle = true;
		}
	}
	else
	{
		go->cast_entity_alive()->g_WeaponBones(boneL, boneR, boneR2);

		if (m_strapped_mode_rifle)
		{
			m_strapped_mode_rifle = false;
		}
	}

	if (boneR == BI_NONE)
	{
		return;
	}

	if ((HandDependence() == hd1Hand) || (GetState() == eReload) || (!go->cast_entity_alive()->g_Alive()))
	{
		boneL = boneR2;
	}

	Fmatrix mL = Fidentity, mR = Fidentity;
	if (go->cast_actor())
	{
		V->Bone_GetAnimPos(mL, boneL, u8(-1), false);
		V->Bone_GetAnimPos(mR, boneR, u8(-1), false);
	}
	else
	{
		mL = V->LL_GetTransform(boneL);
		mR = V->LL_GetTransform(boneR);
	}

	Fmatrix mRes = Fidentity;
	if (GetHandsBasis(mL, mR, mRes))
	{
		mRes.mulA_43(go->XFORM());
	}
	else
	{
		mRes.set(go->XFORM());
		go->XFORM().transform_tiny(mRes.c, mR.c);
	}

	if (IsSidearmPhysicalSlot(CurrSlot()))
	{
		UpdatePosition_alt(mRes);
	}
	else
	{
		UpdatePosition(mRes);
	}
}

void CWeapon::FirePoint(const Fmatrix& xform, const shared_str& bone_name, const Fvector& point, Fvector& result) const
{
	if (!bone_name.size())
	{
		xform.transform_tiny(result, point);
		return;
	}

	IKinematics* kin = PKinematics(Visual());
	const u16 bone = kin->LL_BoneID(bone_name);
	R_ASSERT3(bone != BI_NONE, "fire bone not found in weapon model", bone_name.c_str());

	kin->CalculateBones(true);
	Fmatrix bone_xform;
	bone_xform.mul_43(xform, kin->LL_GetTransform(bone));
	bone_xform.transform_tiny(result, point);
}

static void AttachFirePoint(PIItem item, bool hud, Fvector& point)
{
	const SInventoryItemDesc& desc = item->ItemDesc();
	IKinematics* kin = nullptr;
	Fmatrix xform;
	if (!desc.FireBone.size() || !item->AttachTransform(hud, kin, xform))
	{
		return;
	}

	const u16 bone = kin->LL_BoneID(desc.FireBone);
	if (bone == BI_NONE)
	{
		return;
	}

	xform.mulB_43(kin->LL_GetTransform(bone));
	xform.transform_tiny(point, hud ? desc.HudFirePoint : desc.FirePoint);
	if (hud)
	{
		point = g_player_hud->ToWorld(point);
	}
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

		const SWeaponDesc& WPDesc = WeaponDesc();
		const SInventoryItemDesc& IIDesc = ItemDesc();
		Fvector& sp = vLoadedShellPoint;

		FirePoint(parent, IIDesc.FireBone, IIDesc.FirePoint, m_current_firedeps.vLastFP);
		FirePoint(parent, WPDesc.FireBoneGL, WPDesc.FirePointGL, m_current_firedeps.vLastFP2);
		parent.transform_tiny(m_current_firedeps.vLastSP, sp);

		m_current_firedeps.vLastFD.set(0.f, 0.f, 1.f);
		parent.transform_dir(m_current_firedeps.vLastFD);

		m_current_firedeps.m_FireParticlesXForm.set(parent);
		VERIFY(_valid(m_current_firedeps.m_FireParticlesXForm));
	}

	const bool hud = (GetHUDmode() || render_item_ui_query()) && HudItemData() != nullptr;
	if (m_muzzle)
	{
		AttachFirePoint(m_muzzle, hud, m_current_firedeps.vLastFP);
	}
	if (m_grenade_launcher)
	{
		AttachFirePoint(m_grenade_launcher, hud, m_current_firedeps.vLastFP2);
	}
}

void CWeapon::Load		(const char* section)
{
	CurrentWeaponDesc = &SWeaponDesc::Registry::Get(section);

	inherited::Load					(section);
	CShootingObject::Load			(section);
	LoadVfxScales(section);

	GetOrCreateComponent<TScopeLensZoom>();
	GetOrCreateComponent<TScopeBrightness>();

	if (pSettings->line_exist(section, "laser_installed") && pSettings->r_bool(section, "laser_installed"))
	{
		THudLightLaser& LaserLight = CreateComponent<THudLightLaser>();
		LaserLight.NewTorchlight(section);
	}

	m_zoom_inertion.PitchOffsetR = pSettings->read_if_exists<float>(hud_sect, "inertion_aim_pitch_offset_r", 0.0f);
	m_zoom_inertion.PitchOffsetD = pSettings->read_if_exists<float>(hud_sect, "inertion_aim_pitch_offset_d", 0.0f);
	m_zoom_inertion.PitchOffsetN = pSettings->read_if_exists<float>(hud_sect, "inertion_aim_pitch_offset_n", 0.0f);

	m_zoom_inertion.OriginOffset = pSettings->read_if_exists<float>(hud_sect, "inertion_aim_origin_offset", ORIGIN_OFFSET * 0.5f);
	m_zoom_inertion.TendtoSpeed = pSettings->read_if_exists<float>(hud_sect, "inertion_aim_tendto_speed", TENDTO_SPEED);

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

	AmmoElapsed.MagazineElapsed = pSettings->r_s32(section, "ammo_elapsed");
	iMagazineSize = pSettings->r_s32(section, "ammo_mag_size");

	LoadShootingParams(section);

	// hands
	eHandDependence		= EHandDependence(pSettings->r_s32(section,"hand_dependence"));

	// информация о возможных апгрейдах и их визуализации в инвентаре
	m_eScopeStatus			 = (ALife::EWeaponAddonStatus)pSettings->r_s32(section,"scope_status");
	m_eSilencerStatus		 = (ALife::EWeaponAddonStatus)pSettings->r_s32(section,"silencer_status");
	m_eGrenadeLauncherStatus = (ALife::EWeaponAddonStatus)pSettings->r_s32(section,"grenade_launcher_status");

	m_zoom_params.m_bZoomEnabled		= !!pSettings->r_bool(section,"zoom_enabled");
	m_zoom_params.m_fZoomRotateTime		= pSettings->read_if_exists<float>(section, "zoom_rotate_time", ROTATION_TIME);

	bUseAltScope = !!bLoadAltScopesParams(section);

	if (!bUseAltScope)
		LoadOriginalScopesParams(section);

	if ((IsScopeAttachable() || IsScopePermanent()) && pSettings->line_exist(section, "scope_name"))
	{
		m_sScopeName = pSettings->r_string(section, "scope_name");

		m_iScopeX = pSettings->r_s32(section, "scope_x") * ScaleIcon;
		m_iScopeY = pSettings->r_s32(section, "scope_y") * ScaleIcon;
	}

	if ((IsSilencerAttachable() || IsSilencerPermanent()) && pSettings->line_exist(section, "silencer_name"))
	{
		m_sSilencerName = pSettings->r_string(section,"silencer_name");

		m_iSilencerX = pSettings->r_s32(section, "silencer_x") * ScaleIcon;
		m_iSilencerY = pSettings->r_s32(section, "silencer_y") * ScaleIcon;
	}
    
	if ((IsGrenadeLauncherAttachable() || IsGrenadeLauncherPermanent()) && pSettings->line_exist(section, "grenade_launcher_name"))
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
	m_sTacticalSwitchBlendParams.Load(hud_sect, "anim_tactical_switch");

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

	m_bHasTracers			= !!pSettings->read_if_exists<bool>(section, "tracers", true);
	m_u8TracerColorID		= pSettings->read_if_exists<u8>(section, "tracers_color_ID", u8(-1));

	string256						temp;
	for (int i=egdNovice; i<egdCount; ++i) 
	{
		xr_strconcat(temp,"hit_probability_",get_token_name(difficulty_type_token,i));
		m_hit_probability[i]		= pSettings->read_if_exists<float>(section,temp,1.f);
	}

	SuicideDelay = floor(1000.0f * pSettings->read_if_exists<float>(hud_sect, "suicide_delay", 0.1f));

	pSettings->r_float_nullable(hud_sect, "controller_shoot_gl_min_dist", ControllerShootGLMinDist);
	pSettings->r_float_nullable(hud_sect, "controller_shoot_expl_min_dist", ControllerShootExplMinDist);

	pSettings->r_bool_nullable(hud_sect, "controller_can_switch_gl", ControllerCanSwitchGL);
	pSettings->r_bool_nullable(hud_sect, "controller_can_shoot_gl", ControllerCanShootGL);
	pSettings->r_bool_nullable(hud_sect, "suicide_by_animation", SuicideByAnimation);

	m_bAimActions = pSettings->read_if_exists<bool>(section, "enable_aim_actions", false);

	{
		auto LoadMoreCameras = [&](RStringVec& vector, const char* param_name, const char* base_camera_name)
		{
			string_path	ce_path = {};
			shared_str tmp = pSettings->read_if_exists<str_c>(hud_sect, param_name, base_camera_name);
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

		IGame_ObjectPool::RunOnPrimaryThread([this]() { LoadCamShotParams(); });

		LoadMoreCameras(m_shot_cams[0], "cam_shoot", "camera_effects\\weapon\\base_shoot.anm");
		LoadMoreCameras(m_shot_cams[1], "cam_aim_shoot", "camera_effects\\weapon\\base_aim_shoot.anm");

		LoadMoreCameras(m_safemode_cams[0], "cam_safemode_in", "camera_effects\\actor_move\\safemode_in.anm");
		LoadMoreCameras(m_safemode_cams[1], "cam_safemode_out", "camera_effects\\actor_move\\safemode_out.anm");
		LoadMoreCameras(m_aim_cams[0], "cam_aim_in", "camera_effects\\actor_move\\aim_in.anm");
		LoadMoreCameras(m_aim_cams[1], "cam_aim_out", "camera_effects\\actor_move\\aim_out.anm");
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

	pSettings->r_bool_nullable(section, "allow_safemode", m_bAllowSafemode);
	pSettings->r_float_nullable(section, "safemode_rotate_time", m_fSafeModeRotateTime);
	Safemode.Damping = pSettings->read_if_exists<float>(ReachInAllSections("safemode_damping"), "safemode_damping", -1.f);

	m_AlterZoomAllowed = pSettings->read_if_exists<bool>(ReachInAllSections("alter_zoom_allowed"), "alter_zoom_allowed", false);

	m_bUseSilHud = pSettings->read_if_exists<bool>(section, "hud_when_silencer_is_attached", false);
	m_bUseScopeHud = pSettings->read_if_exists<bool>(section, "hud_when_scope_is_attached", false);
	m_bUseGLHud = pSettings->read_if_exists<bool>(section, "hud_when_gl_is_attached", false);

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

	m_fHudFovZoomFactor = pSettings->read_if_exists<float>(hud_sect, "hud_fov_zoom_factor", HudDesc().m_fHudFovFactor);
	m_fHudFovGLZoomFactor = pSettings->read_if_exists<float>(hud_sect, "hud_fov_gl_zoom_factor", HudDesc().m_fHudFovFactor);
	m_HudFovZoom = pSettings->read_if_exists<float>(hud_sect, "hud_fov_zoom", 0.0f);

	m_fast_kick_params.material = pSettings->read_if_exists<str_c>(section, "kick_material", "objects\\knife");
	m_fast_kick_params.ap = pSettings->read_if_exists<float>(section, "kick_ap", EPS_L);
	m_fast_kick_params.wallmark_size = pSettings->read_if_exists<float>(section, "kick_wallmark_size", 0.05f);
	m_fast_kick_params.cnt = pSettings->read_if_exists<u32>(section, "kick_hit_count", 1);
	m_fast_kick_params.hp = pSettings->read_if_exists<float>(section, "kick_hit_power", 0.0f);
	m_fast_kick_params.imp = pSettings->read_if_exists<float>(section, "kick_hit_impulse", 0.0f);
	m_fast_kick_params.htype = (ALife::EHitType)pSettings->read_if_exists<u32>(section, "kick_hit_type", ALife::EHitType::eHitTypeWound);
	m_fast_kick_params.hdist = pSettings->read_if_exists<float>(section, "kick_distance", 0.0f);
	m_fast_kick_params.disp_hor = pSettings->read_if_exists<float>(section, "kick_disp_hor", 0.0f);
	m_fast_kick_params.disp_ver = pSettings->read_if_exists<float>(section, "kick_disp_ver", 0.0f);

	m_fast_kick_params.bBlockQK = pSettings->read_if_exists<bool>(section, "disable_kick_anim", true);
	m_fast_kick_params.bBlockQKSil = pSettings->read_if_exists<bool>(section, "disable_kick_anim_when_sil_attached", true);
	m_fast_kick_params.bBlockQKScp = pSettings->read_if_exists<bool>(section, "disable_kick_anim_when_scope_attached", true);
	m_fast_kick_params.bBlockQKGL = pSettings->read_if_exists<bool>(section, "disable_kick_anim_when_gl_attached", true);
	m_fast_kick_params.bBlockQKGLM = pSettings->read_if_exists<bool>(section, "disable_kick_anim_when_gl_enabled", true);

	// Added by Axel, to enable optional condition use on any item
	m_flags.set(FUsingCondition, pSettings->read_if_exists<bool>(section, "use_condition", true));

	m_bDisableFireModeAim = pSettings->read_if_exists<bool>(hud_sect, "disable_firemode_aim", false);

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

	m_fRechargeTime = pSettings->read_if_exists<float>(section, "recharge_time", 0.0f);

	m_bGaussScheme = !!pSettings->read_if_exists<bool>(section, "use_gauss_scheme", false);

	m_bAmmoInChamber = pSettings->read_if_exists<bool>(section, "ammo_in_chamber", false);
	
	m_bRestGlSil = pSettings->read_if_exists<bool>(section, "restricted_gl_and_sil", false);
	
	m_bAddCartridgeInOpen = pSettings->read_if_exists<bool>(hud_sect, "add_cartridge_in_open", false);

	m_bBlockReload = pSettings->read_if_exists<bool>(section, "block_reload", false);
	m_bBlockFiremodeinGLM = pSettings->read_if_exists<bool>(section, "block_firemode_glm", false);

	DisableLastAmmoMisfire = pSettings->read_if_exists<bool>(section, "disable_last_ammo_misfire", false);
	DisableEmptyFiremode = pSettings->read_if_exists<bool>(section, "disable_empty_firemode", false);
	DisableGrenadeChange = pSettings->read_if_exists<bool>(section, "disable_grenade_change", false);

	m_fMisfireAfterProblemsLevel = pSettings->read_if_exists<float>(section, "misfire_after_problems_level", 10.0f);

	m_bNoJamFirstShot = pSettings->read_if_exists<bool>(section, "no_jam_in_first_shot", false);
	m_bActorCanShoot = pSettings->read_if_exists<bool>(section, "actor_can_shoot", true);

	m_bUseLightMis = pSettings->read_if_exists<bool>(section, "use_light_misfire", false);
	m_bDisableLightMisDet = pSettings->read_if_exists<bool>(HudSection(), "disable_light_misfires_with_detector", false);

	m_bIsPumpEnabled = pSettings->read_if_exists<bool>(section, "use_pump_system", false);
	m_bNeedPumpReloadEnd = pSettings->read_if_exists<bool>(section, "need_pump_reload_end", false);

	m_bUseRevolverScheme = !!pSettings->read_if_exists<bool>(section, "use_revolver_scheme", false);
	m_bUseMosinScheme = !!pSettings->read_if_exists<bool>(section, "use_mosin_scheme", false);

	m_iAutoAimTime = std::floor(pSettings->read_if_exists<float>(section, "autoaim_time", 0.0f) * 1000.0f);
	m_bAutoAimOnlyAlive = !!pSettings->read_if_exists<bool>(section, "autoaim_only_alive", false);
	m_bAutoAimIgnoreDead = !!pSettings->read_if_exists<bool>(section, "autoaim_ignore_dead", false);
	m_bAutoAimShotAfterKeyReleased = !!pSettings->read_if_exists<bool>(section, "autoaim_shot_after_key_released", false);
	m_bAutoAimAutoShot = !!pSettings->read_if_exists<bool>(section, "autoaim_auto_shot", false);

	const static bool isImproveMis = EngineExternal()[EEngineExternalGame::EnableImproveWeaponMisfire];

	m_bJamNotShot = pSettings->read_if_exists<bool>(hud_sect, "no_jam_fire", !isImproveMis);

	NeedMisfireAmmo = pSettings->read_if_exists<bool>(section, "change_misfire_mag", false);
	m_Allow3DScope = pSettings->read_if_exists<bool>(section, "allow_3d_scope", false);
	ScopePictureInPicture = pSettings->read_if_exists<bool>(section, "scope_pip", false);

	light_misfire.startcond = pSettings->read_if_exists<float>(section, "light_misfire_start_condition", 1.0f);
	light_misfire.endcond = pSettings->read_if_exists<float>(section, "light_misfire_end_condition", 0.0f);
	light_misfire.startprob = pSettings->read_if_exists<float>(section, "light_misfire_start_probability", 1.0f);
	light_misfire.endprob = pSettings->read_if_exists<float>(section, "light_misfire_end_probability", 0.0f);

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
	if (IsScopeAttached() && IsScopeAttachable())
	{
		scope_sect = GetScopeName();
	}

	if (TScopeBrightness* Brightness = GetComponent<TScopeBrightness>())
	{
		Brightness->Load(scope_sect, m_upgrades);
	}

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

	m_bBlockUpdateAmmoBonesShooting = pSettings->read_if_exists<bool>(ReachInAllSections("ammo_params_toggle_shooting"), "ammo_params_toggle_shooting", false);
	m_bUseLastAmmoType = pSettings->read_if_exists<bool>(ReachInAllSections("ammo_params_use_last_cartridge_type"), "ammo_params_use_last_cartridge_type", false);
	m_bUseChamberInUpdateBones = pSettings->read_if_exists<bool>(ReachInAllSections("ammo_params_use_chamber"), "ammo_params_use_chamber", false);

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

	LoadShellEjectionSettings(section);
	m_sShellBone = pSettings->read_if_exists<str_c>(section, "shell_bone", nullptr);

	if (m_sShellBone)
	{
		if (Visual())
		{
			IKinematics* k = Visual()->dcast_PKinematics();
			if (k)
				m_mShellBone = k->LL_GetTransform(k->LL_BoneID(*m_sShellBone));
		}
	}
}

void CWeapon::LoadShellEjectionSettings(const char* section)
{
	LoadReloadShellBindings();
	m_bSpawnShellOnLastShot = pSettings->read_if_exists<bool>(section, "spawn_shell_on_last_shot", true);
	m_vShellDir = pSettings->read_if_exists<Fvector>(section, "shell_dir", Fvector(1.0f, 0.0f, 0.0f));
	m_fShellEjectionSpeed = pSettings->read_if_exists<float>(section, "shell_ejection_speed", 20.0f);
	m_fShellEjectionDispersionAngle = pSettings->read_if_exists<float>(section, "shell_ejection_dispersion_angle", 30.f);
	clamp(m_fShellEjectionDispersionAngle, 0.f, 90.f);
	m_fShellTime = pSettings->read_if_exists<float>(section, "shell_time", 0.f);
	LoadAdditionalShells(section);
}

bool CWeapon::ValidShellSection(const shared_str& Section)
{
	CLASS_ID Type;
	return Section.size() && pSettings->section_exist(Section) && pSettings->r_clsid_nullable(*Section, "class", Type) &&
		Type == TEXT2CLSID("SHELL_S_") && pSettings->r_string_nullable(*Section, "visual");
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

		if (!ValidShellSection(ShellSection))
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
	const CInifile::Sect* HudConfig = pSettings->r_section_nullable(ReloadShellHudSection);
	if (HudConfig == nullptr)
	{
		return;
	}

	constexpr xr_string_view Prefix = "shell_eject_";
	for (const auto& [Key, Value] : HudConfig->Data)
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
			const xr_string Entry = Pair.Trim();
			const auto Fields = Entry.Split(':');
			if (Fields.size() < 2 || Fields.size() > 4 || Entry.back() == ':')
			{
				Msg("! [%s]: invalid %s binding '%s'", ReloadShellHudSection.c_str(), Key.c_str(), Pair.c_str());
				continue;
			}

			const xr_string MarkName = Fields[0].Trim();
			const xr_string BoneName = Fields[1].Trim();
			if ((MarkName != "shells_hud_out" && !MarkName.starts_with("shells_hud_out_")) || BoneName.empty())
			{
				continue;
			}

			ReloadShellBinding Binding{Animation, MarkName.c_str(), BoneName.c_str(), {}};
			if (Fields.size() >= 3)
			{
				Binding.ShellSection = Fields[2].Trim().c_str();
				const shared_str& Section = Binding.ShellSection;
				if (Section.size() && !ValidShellSection(Section))
				{
					Msg("! [%s]: %s must refer to a SHELL_S_ section with a visual", ReloadShellHudSection.c_str(), Key.c_str());
					continue;
				}
			}
			if (Fields.size() == 4)
			{
				const xr_string Params = Fields[3].Trim();
				const char* Section = Params.c_str();
#ifdef DEBUG_DRAW
				Binding.Parameters = Section;
#endif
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
					|| (pSettings->line_exist(Section, "shell_dir")
						&& (!pSettings->r_fvector3_nullable(Section, "shell_dir", Binding.Direction)
							|| !_valid(Binding.Direction) || Binding.Direction.square_magnitude() <= EPS_S)))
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

static_assert(IsShotCasing("anm_shoot_aim"));
static_assert(!IsShotCasing("anm_reload_2"));
static_assert(IsJamReload("anm_reload_jammed_last_detector"));
static_assert(IsJamReload("anm_reload_misfire"));
static_assert(!IsJamReload("anm_reload_2"));

bool CWeapon::HasReloadCasingMark(attachable_hud_item& Hud) const
{
	auto* Motions = Hud.MotionModel();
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
			const auto Motion = Hud.HandsClip(*Alias, Clip);
			CMotionDef* Def = Motion.valid() ? Motions->LL_GetMotionDef(Motion) : nullptr;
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

void CWeapon::LoadCamShotParams()
{
	const SCameraRigParams& rig = CCameraRig::Params();
	CamShotVariation = std::max(pSettings->read_if_exists<float>(hud_sect, "cam_shoot_variation", rig.cam_shoot_variation), 0.f);
	CamShotSpeedVariation = std::clamp(pSettings->read_if_exists<float>(hud_sect, "cam_shoot_speed_variation", rig.cam_shoot_speed_variation), 0.f, 0.9f);
	CamShotMirror = pSettings->read_if_exists<bool>(hud_sect, "cam_shoot_mirror", rig.cam_shoot_mirror);
}

void CWeapon::LoadShootingParams(const char* section)
{
	cam_recoil.LegacyRecoil = zoom_cam_recoil.LegacyRecoil = pSettings->line_exist(section, "cam_dispertion_frac"); // do not confuse with cam_dispersion_frac param from CS/CoP

	u8 rm = pSettings->read_if_exists<u8>(section, "cam_return", !EngineExternal().ShadowOfChernobylMode());
	cam_recoil.ReturnMode = (rm == 1);

	float temp_f = 0.0f;
	temp_f = pSettings->r_float(section, "cam_relax_speed");
	cam_recoil.RelaxSpeed = std::abs(deg2rad(temp_f));
	VERIFY2(!fis_zero(cam_recoil.RelaxSpeed), make_string<const char*>("Section [%s], line cam_relax_speed = %f", section, temp_f));
	if (fis_zero(cam_recoil.RelaxSpeed))
	{
		cam_recoil.RelaxSpeed = EPS_L;
	}

	cam_recoil.RelaxSpeed_AI = cam_recoil.RelaxSpeed;
	if (pSettings->line_exist(section, "cam_relax_speed_ai"))
	{
		temp_f = pSettings->r_float(section, "cam_relax_speed_ai");
		cam_recoil.RelaxSpeed_AI = std::abs(deg2rad(temp_f));
		VERIFY2(!fis_zero(cam_recoil.RelaxSpeed_AI), make_string<const char*>("Section [%s], line cam_relax_speed_ai = %f", section, temp_f));
		if (fis_zero(cam_recoil.RelaxSpeed_AI))
		{
			cam_recoil.RelaxSpeed_AI = EPS_L;
		}
	}
	temp_f = pSettings->r_float(section, "cam_max_angle");
	cam_recoil.MaxAngleVert = std::abs(deg2rad(temp_f));
	VERIFY2(!fis_zero(cam_recoil.MaxAngleVert), make_string<const char*>("Section [%s], line cam_max_angle = %f", section, temp_f));

	if (fis_zero(cam_recoil.MaxAngleVert))
	{
		cam_recoil.MaxAngleVert = EPS;
	}

	temp_f = pSettings->r_float(section, "cam_max_angle_horz");
	cam_recoil.MaxAngleHorz = std::abs(deg2rad(temp_f));
	VERIFY2(!fis_zero(cam_recoil.MaxAngleHorz), make_string<const char*>("Section [%s], line cam_max_angle_horz = %f", section, temp_f));

	if (fis_zero(cam_recoil.MaxAngleHorz))
	{
		cam_recoil.MaxAngleHorz = EPS;
	}

	temp_f = pSettings->r_float(section, "cam_step_angle_horz");
	cam_recoil.StepAngleHorz = deg2rad(temp_f);

	cam_recoil.DispersionFrac = std::abs(pSettings->read_if_exists<float>(section, "cam_dispersion_frac", pSettings->read_if_exists<float>(section, "cam_dispertion_frac", 0.7f)));


	// zoom_cam_recoil.Clone( cam_recoil ); ==== ������ !!!!!!!!!!
	zoom_cam_recoil.RelaxSpeed = cam_recoil.RelaxSpeed;
	zoom_cam_recoil.RelaxSpeed_AI = cam_recoil.RelaxSpeed_AI;
	zoom_cam_recoil.DispersionFrac = cam_recoil.DispersionFrac;
	zoom_cam_recoil.MaxAngleVert = cam_recoil.MaxAngleVert;
	zoom_cam_recoil.MaxAngleHorz = cam_recoil.MaxAngleHorz;
	zoom_cam_recoil.StepAngleHorz = cam_recoil.StepAngleHorz;

	zoom_cam_recoil.ReturnMode = cam_recoil.ReturnMode;

	zoom_cam_recoil.Pattern = cam_recoil.Pattern;


	if (pSettings->line_exist(section, "zoom_cam_relax_speed"))
	{
		zoom_cam_recoil.RelaxSpeed = std::abs(deg2rad(pSettings->r_float(section, "zoom_cam_relax_speed")));
		VERIFY2(!fis_zero(zoom_cam_recoil.RelaxSpeed), make_string<const char*>("Section [%s], line zoom_cam_relax_speed = %f", section, zoom_cam_recoil.RelaxSpeed));
		if (fis_zero(zoom_cam_recoil.RelaxSpeed))
		{
			zoom_cam_recoil.RelaxSpeed = EPS_L;
		}
	}
	if (pSettings->line_exist(section, "zoom_cam_relax_speed_ai"))
	{
		zoom_cam_recoil.RelaxSpeed_AI = std::abs(deg2rad(pSettings->r_float(section, "zoom_cam_relax_speed_ai")));
		VERIFY2(!fis_zero(zoom_cam_recoil.RelaxSpeed_AI), make_string<const char*>("Section [%s], line zoom_cam_relax_speed_ai = %f", section, zoom_cam_recoil.RelaxSpeed_AI));
		if (fis_zero(zoom_cam_recoil.RelaxSpeed_AI))
		{
			zoom_cam_recoil.RelaxSpeed_AI = EPS_L;
		}
	}
	if (pSettings->line_exist(section, "zoom_cam_max_angle"))
	{
		zoom_cam_recoil.MaxAngleVert = std::abs(deg2rad(pSettings->r_float(section, "zoom_cam_max_angle")));
		VERIFY2(!fis_zero(zoom_cam_recoil.MaxAngleVert), make_string<const char*>("Section [%s], line zoom_cam_max_angle = %f", section, zoom_cam_recoil.MaxAngleVert));

		if (fis_zero(zoom_cam_recoil.MaxAngleVert))
		{
			zoom_cam_recoil.MaxAngleVert = EPS;
		}
	}
	if (pSettings->line_exist(section, "zoom_cam_max_angle_horz"))
	{
		zoom_cam_recoil.MaxAngleHorz = std::abs(deg2rad(pSettings->r_float(section, "zoom_cam_max_angle_horz")));
		VERIFY2(!fis_zero(zoom_cam_recoil.MaxAngleHorz), make_string<const char*>("Section [%s], line zoom_cam_max_angle_horz = %f", section, zoom_cam_recoil.MaxAngleHorz));

		if (fis_zero(zoom_cam_recoil.MaxAngleHorz))
		{
			zoom_cam_recoil.MaxAngleHorz = EPS;
		}
	}
	if (pSettings->line_exist(section, "zoom_cam_step_angle_horz"))
	{
		zoom_cam_recoil.StepAngleHorz = deg2rad(pSettings->r_float(section, "zoom_cam_step_angle_horz"));
	}
	if (pSettings->line_exist(section, "zoom_cam_dispersion_frac"))
	{
		zoom_cam_recoil.DispersionFrac = std::abs(pSettings->r_float(section, "zoom_cam_dispersion_frac"));
	}

	m_pdm.m_fPDM_disp_base = pSettings->read_if_exists<float>(section, "PDM_disp_base", 1.0f);
	m_pdm.m_fPDM_disp_vel_factor = pSettings->read_if_exists<float>(section, "PDM_disp_vel_factor", 1.0f);
	m_pdm.m_fPDM_disp_accel_factor = pSettings->read_if_exists<float>(section, "PDM_disp_accel_factor", 1.0f);
	m_pdm.m_fPDM_disp_crouch = pSettings->read_if_exists<float>(section, "PDM_disp_crouch", 1.0f);
	m_pdm.m_fPDM_disp_crouch_no_acc = pSettings->read_if_exists<float>(section, "PDM_disp_crouch_no_acc", 1.0f);
	m_crosshair_inertion = pSettings->read_if_exists<float>(section, "crosshair_inertion", 5.91f);

	m_first_bullet_controller.load(section);
	fireDispersionConditionFactor = pSettings->r_float(section, "fire_dispersion_condition_factor");

	if (pSettings->line_exist(section, "misfire_start_condition") ||
		pSettings->line_exist(section, "misfire_end_condition") ||
		pSettings->line_exist(section, "misfire_start_prob") ||
		pSettings->line_exist(section, "misfire_end_prob"))
	{
		useLegacyMisfire = false;
		misfireProbability = 0.0f;
		misfireConditionK = 1.0f;
		misfireStartCondition = pSettings->r_float(section, "misfire_start_condition");
		misfireEndCondition = pSettings->r_float(section, "misfire_end_condition");
		misfireStartProbability = pSettings->r_float(section, "misfire_start_prob");
		misfireEndProbability = pSettings->r_float(section, "misfire_end_prob");
	}
	else
	{
		useLegacyMisfire = true;

		misfireProbability = pSettings->r_float(section, "misfire_probability");
		misfireConditionK = pSettings->read_if_exists<float>(section, "misfire_condition_k", 1.0f);

		// For UI indicators to work correctly
		misfireStartCondition = 0.95f;
		misfireEndCondition = 0.0f;
		misfireStartProbability = misfireProbability;
		misfireEndProbability = (misfireProbability + misfireConditionK) * 0.25f;
	}

	conditionDecreasePerShot = pSettings->r_float(section, "condition_shot_dec");
	conditionDecreasePerQueueShot = pSettings->read_if_exists<float>(section, "condition_queue_shot_dec", conditionDecreasePerShot);
}

void CWeapon::LoadVfxScales(const char* section)
{
	VfxSmokeScale = pSettings->read_if_exists<float>(section, "vfx_smoke_scale", 1.0f);
	VfxShootScale = pSettings->read_if_exists<float>(section, "vfx_shoot_scale", 1.0f);
	R_ASSERT2(_valid(VfxSmokeScale) && VfxSmokeScale > 0.0f, "vfx_smoke_scale must be finite and positive");
	R_ASSERT2(_valid(VfxShootScale) && VfxShootScale > 0.0f, "vfx_shoot_scale must be finite and positive");
}

void CWeapon::ReloadConfig()
{
	const shared_str Section = cNameSect();
	if (!pSettings->section_exist(Section))
	{
		Msg("! Cannot reload weapon [%s]: section does not exist", Section.c_str());
		return;
	}

	// Refresh configuration without running Load() on an already spawned object.
	LoadShootingParams(Section.c_str());
	LoadRecoilPatterns(Section.c_str());
	LoadVfxScales(Section.c_str());
	m_zoom_params.m_bZoomEnabled = pSettings->r_bool(Section, "zoom_enabled");
	m_bHasTracers = pSettings->read_if_exists<bool>(Section, "tracers", true);
	m_u8TracerColorID = pSettings->read_if_exists<u8>(Section, "tracers_color_ID", u8(-1));

	// Removed particle keys must fall back to an empty effect, rather than the old name.
	m_sShellParticles = nullptr;
	m_sSmokeParticles = nullptr;
	m_sFlameParticles = nullptr;
	m_sSmokeSilencerParticles = nullptr;
	m_sFlameSilencerParticles = nullptr;
	m_sSmokeGlauncherParticles = nullptr;
	m_sFlameGlauncherParticles = nullptr;
	CShootingObject::Load(Section.c_str());

	if (fire_mode == eGlauncherFire && IsGrenadeLauncherAttached() && GetGrenadeLauncherName().size())
	{
		CShootingObject::Load(GetGrenadeLauncherName().c_str());
	}
	else if (fire_mode == eSilencerFire && IsSilencerAttached() && GetSilencerName().size())
	{
		CShootingObject::Load(GetSilencerName().c_str());
	}

	// Only reapply the upgrades whose base parameters were refreshed above.
	string2048 UpgradeSections;
	if (Level().m_upgrade_manager && get_upgrades_str(UpgradeSections))
	{
		string128 UpgradeSection;
		const int Count = _GetItemCount(UpgradeSections);
		for (int Index = 0; Index < Count; ++Index)
		{
			_GetItem(UpgradeSections, Index, UpgradeSection);
			if (!pSettings->section_exist(UpgradeSection))
			{
				continue;
			}
			install_upgrade_disp(UpgradeSection, false);
			install_upgrade_hit(UpgradeSection, false);
			m_sFlameSilencerParticles = pSettings->read_if_exists<str_c>(UpgradeSection, "silencer_flame_particles", m_sFlameSilencerParticles.c_str());
			m_sSmokeSilencerParticles = pSettings->read_if_exists<str_c>(UpgradeSection, "silencer_smoke_particles", m_sSmokeSilencerParticles.c_str());
		}
	}

	for (auto& Particle : flame_particles)
	{
		Particle->SetScale(VfxShootScale);
	}
	for (auto& Particle : smoke_particles)
	{
		Particle->SetScale(VfxSmokeScale);
	}
	m_BriefInfo_CalcFrame = 0;
}

void CWeapon::LoadFireParams		(const char* section)
{
	if (pSettings->line_exist(section, "cam_dispersion"))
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

	cam_recoil.Pattern.Factor = pSettings->read_if_exists<float>(section, "pattern_factor", 0.035f);
	cam_recoil.Pattern.FactorAgility = pSettings->read_if_exists<float>(section, "pattern_factor_agility", 1.0f);
	cam_recoil.Pattern.FactorAgilityVel = pSettings->read_if_exists<float>(section, "pattern_factor_agility_vel", 3.0f);
	cam_recoil.Pattern.FactorAgilityAccel = pSettings->read_if_exists<float>(section, "pattern_factor_agility_accel", 1.0f);
	cam_recoil.Pattern.FactorAgilityCrouch = pSettings->read_if_exists<float>(section, "pattern_factor_agility_crouch", 0.95f);
	cam_recoil.Pattern.FactorAgilityCrouchNoAcc = pSettings->read_if_exists<float>(section, "pattern_factor_agility_crouch_no_acc", 0.95f);
	cam_recoil.Pattern.Stiffness = pSettings->read_if_exists<float>(section, "pattern_stiffness", 800.0f);
	cam_recoil.Pattern.Damping = pSettings->read_if_exists<float>(section, "pattern_damping", 40.0f);
	cam_recoil.Pattern.Impulse = pSettings->read_if_exists<float>(section, "pattern_impulse", 35.0f);
	cam_recoil.Pattern.Loop = pSettings->read_if_exists<bool>(section, "pattern_loop", true);
	cam_recoil.Pattern.ReturnSpeed = pSettings->read_if_exists<float>(section, "pattern_return_speed", 5.0f);
	cam_recoil.Pattern.ReturnEnable = pSettings->read_if_exists<bool>(section, "pattern_return_enable", true);


	cam_recoil.Pattern.RandomOffsetEnable =
		pSettings->read_if_exists<bool>(section, "pattern_random_enable", false);

	if (cam_recoil.Pattern.RandomOffsetEnable)
	{
		Fvector2 pattern_random_x =
			pSettings->read_if_exists<Fvector2>(section, "pattern_random_x", Fvector2().set(0, 0));
		Fvector2 pattern_random_y =
			pSettings->read_if_exists<Fvector2>(section, "pattern_random_y", Fvector2().set(0, 0));


		cam_recoil.Pattern.RandomOffsetX.x = pattern_random_x.x;
		cam_recoil.Pattern.RandomOffsetX.y = pattern_random_x.y;

		cam_recoil.Pattern.RandomOffsetY.x = pattern_random_y.x;
		cam_recoil.Pattern.RandomOffsetY.y = pattern_random_y.y;
	}


	zoom_cam_recoil.Pattern.Factor = pSettings->read_if_exists<float>(section, "zoom_pattern_factor", 0.025f);
	zoom_cam_recoil.Pattern.FactorAgility = pSettings->read_if_exists<float>(section, "zoom_pattern_factor_agility", 1.0f);
	zoom_cam_recoil.Pattern.FactorAgilityVel = pSettings->read_if_exists<float>(section, "zoom_pattern_factor_agility_vel", 3.50f);
	zoom_cam_recoil.Pattern.FactorAgilityAccel = pSettings->read_if_exists<float>(section, "zoom_pattern_factor_agility_accel", 1.0f);
	zoom_cam_recoil.Pattern.FactorAgilityCrouch = pSettings->read_if_exists<float>(section, "zoom_pattern_factor_agility_crouch", 0.9f);
	zoom_cam_recoil.Pattern.FactorAgilityCrouchNoAcc = pSettings->read_if_exists<float>(section, "zoom_pattern_factor_agility_crouch_no_acc", 0.85f);
	zoom_cam_recoil.Pattern.Stiffness = pSettings->read_if_exists<float>(section, "zoom_pattern_stiffness", 800.0f);
	zoom_cam_recoil.Pattern.Damping = pSettings->read_if_exists<float>(section, "zoom_pattern_damping", 40.0f);
	zoom_cam_recoil.Pattern.Impulse = pSettings->read_if_exists<float>(section, "zoom_pattern_impulse", 35.0f);
	zoom_cam_recoil.Pattern.Loop = pSettings->read_if_exists<bool>(section, "zoom_pattern_loop", true);
	zoom_cam_recoil.Pattern.ReturnSpeed = pSettings->read_if_exists<float>(section, "zoom_pattern_return_speed", 5.0f);
	zoom_cam_recoil.Pattern.ReturnEnable = pSettings->read_if_exists<bool>(section, "zoom_pattern_return_enable", true);

	zoom_cam_recoil.Pattern.RandomOffsetEnable =
		pSettings->read_if_exists<bool>(section, "zoom_pattern_random_enable", false);

	if (zoom_cam_recoil.Pattern.RandomOffsetEnable)
	{
		Fvector2 zoom_pattern_random_x =
			pSettings->read_if_exists<Fvector2>(section, "zoom_pattern_random_x", Fvector2().set(0, 0));
		Fvector2 zoom_pattern_random_y =
			pSettings->read_if_exists<Fvector2>(section, "zoom_pattern_random_y", Fvector2().set(0, 0));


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
	PROF_EVENT("CWeapon::net_Spawn");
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

	if (E->cur_scope < m_scopes.size() && m_scopes.size() > 1)
	{
		m_cur_scope = E->cur_scope;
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

	THudCartridges::Update(this, AmmoElapsed.MagazineElapsed, GetTargetAmmoType());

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
	P.w_u16					(AmmoElapsed.data);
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

	AmmoElapsedType ReceivedAmmo;
	P.r_u16(ReceivedAmmo.data);
	AmmoElapsed.GrenadeElapsed = ReceivedAmmo.GrenadeElapsed;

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
			SetAmmoElapsed(ReceivedAmmo.MagazineElapsed);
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
	save_data(AmmoElapsed.data, output_packet);
	save_data(iAmmoChamberElapsed, output_packet);
	save_data(m_cur_scope, output_packet);
	save_data(m_flagsAddOnState, output_packet);
	save_data(AmmoType.data, output_packet);
	save_data(m_ChamberAmmoType, output_packet);
	save_data(m_zoom_params.m_bIsZoomModeNow, output_packet);
	save_data(m_bTacticalTorchStatus, output_packet);
	save_data(m_bJustAfterReload, output_packet);
	save_data(m_LastShotAmmoType, output_packet);
	if (TScopeLensZoom* Lens = GetComponent<TScopeLensZoom>())
	{
		save_data(Lens->target_position, output_packet);
	}

	if (TScopeBrightness* Brightness = GetComponent<TScopeBrightness>())
	{
		save_data(Brightness->cur_step, output_packet);
	}

	save_data(m_bHaveShell, output_packet);
	save_data(m_bNeedPumpState, output_packet);
	save_data(m_bGaussScreen, output_packet);
	save_data(m_bTacticalLaserStatus, output_packet);
}

void CWeapon::load(IReader& input_packet)
{
	inherited::load(input_packet);
	load_data(AmmoElapsed.data, input_packet);
	load_data(iAmmoChamberElapsed, input_packet);
	load_data(m_cur_scope, input_packet);
	load_data(m_flagsAddOnState, input_packet);
	load_data(AmmoType.data, input_packet);
	load_data(m_ChamberAmmoType, input_packet);
	load_data(m_zoom_params.m_bIsZoomModeNow, input_packet);
	load_data(m_bTacticalTorchStatus, input_packet);
	load_data(m_bJustAfterReload, input_packet);
	load_data(m_LastShotAmmoType, input_packet);
	if (TScopeLensZoom* Lens = GetComponent<TScopeLensZoom>())
	{
		load_data(Lens->target_position, input_packet);
	}

	if (TScopeBrightness* Brightness = GetComponent<TScopeBrightness>())
	{
		load_data(Brightness->saved_step, input_packet);
		Brightness->SetStep(Brightness->saved_step);
	}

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

void CWeapon::Serialize(ISaveObject& Object)
{
	BEGIN_CHUNK(Object,"CWeapon")
	{
		inherited::Serialize(Object);
		Object << AmmoElapsed.data << m_cur_scope << m_flagsAddOnState << AmmoType.data << m_zoom_params.m_bIsZoomModeNow;
		if (TScopeLensZoom* Lens = GetComponent<TScopeLensZoom>())
		{
			Lens->Serialize(Object);
		}

		if (TScopeBrightness* Brightness = GetComponent<TScopeBrightness>())
		{
			Brightness->Serialize(Object);
		}

		if (!Object.IsSave()) {
			UpdateAddonsVisibility();
			if (m_zoom_params.m_bIsZoomModeNow) {
				OnZoomIn();
			}
			else {
				OnZoomOut();
			}
		}

	}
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
		LaserLight->UpdateTorchFromObject();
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
		LaserLight->UpdateTorchFromObject();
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

	if (ParentIsActor())
	{
		if (TWeaponNightVision* NightVision = GetComponent<TWeaponNightVision>())
		{
			const TScopeBrightness* Brightness = ScopeComponent<TScopeBrightness>();
			const float Factor = Brightness ? Brightness->GetPPEFactor() : 1.0f;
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
		m_current_inertion.lerp(HudDesc().Inertion, m_zoom_inertion, m_zoom_params.m_fZoomRotationFactor);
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

	if (TScopeLensZoom* Lens = ScopeComponent<TScopeLensZoom>(); Lens && Lens->Update(delta))
	{
		PlaySound("sndScopeZoomGyro", get_LastFP());
	}

	{
		s32 autoaim_period = GetAutoAimPeriod();
		CActor* pActor = H_Parent() ? H_Parent()->cast_actor() : nullptr;
		if (pActor != nullptr && IsWorking() && WeaponSprint::IsRunning(*pActor))
		{
			FireEnd();
		}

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

	THudCartridges::Update(this, AmmoElapsed.MagazineElapsed, type_to_update);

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
	const char* scope = IsScopeAttached() && IsScopeAttachable() && m_cur_scope < m_scopes.size() ? m_scopes[m_cur_scope].c_str() : nullptr;
	IKinematics* Model = Visual() ? Visual()->dcast_PKinematics() : nullptr;
	if (!Model)
		return;
	WeaponBoneVisibility::VisitScopeBones(m_scopes, scope, m_bScopeHideBones, m_bScopeShowBones,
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
	UpdateXForm();
	RenderLight();
	inherited::renderable_Render();
}

static bool IsMuzzle(PIItem item)
{
	return !item->ItemDesc().m_grenade_launcher && (item->ItemDesc().FireBone.size() || item->ItemDesc().m_silencer);
}

void CWeapon::OnAttachmentInc(PIItem item)
{
	AimAlign.RestLocals.clear();

	THudCartridges::Update(this, AmmoElapsed.MagazineElapsed, GetTargetAmmoType());

	if (IsMuzzle(item))
	{
		bool deeper = !m_muzzle;
		for (PIItem it = item->m_attach_parent; it && !deeper; it = it->m_attach_parent)
		{
			deeper = it == m_muzzle;
		}

		if (deeper)
		{
			m_muzzle = item;
		}
	}

	if (item->ItemDesc().m_grenade_launcher && !m_grenade_launcher)
	{
		m_grenade_launcher = item;
	}

	if (const CScope* Scope = smart_cast<CScope*>(item); Scope && Scope->Magnifier)
	{
		m_magnifier = item;
	}

	if (item->ItemDesc().m_aim_bone.size())
	{
		const PIItem PreviousSight = ActiveSightAttachment();
		m_sights.push_back(item);
		UpdateSight(PreviousSight);
		UpdateAddonsVisibility();
		bUpdateHUDBonesVisibility = false;
	}

	if (CTacticalFlashLaser* Light = smart_cast<CTacticalFlashLaser*>(item))
	{
		m_flash_lasers.push_back(Light);
	}

	if (IsAltZoomed() && IsAlterZoomBlocked())
	{
		m_zoom_params.m_bIsAltZoomModeNow = false;
		RefreshSightZoom();
	}
}

bool CWeapon::SwitchFlashLasers(bool Torch)
{
	bool Found = false;
	bool Active = false;
	for (CTacticalFlashLaser* Light : m_flash_lasers)
	{
		if (Torch ? Light->GetComponent<THudLightTorch>() != nullptr : Light->GetComponent<THudLightLaser>() != nullptr)
		{
			Found = true;
			Active |= Torch ? Light->TorchStatus : Light->LaserStatus;
		}
	}

	if (!Found)
	{
		return false;
	}

	for (CTacticalFlashLaser* Light : m_flash_lasers)
	{
		Torch ? Light->SwitchTorch(!Active) : Light->SwitchLaser(!Active);
	}

	if (m_eSoundsFlags.test(Torch ? ESoundsFlags::sf_tacticaltorch : ESoundsFlags::sf_laser))
	{
		PlaySound(Torch ? (Active ? "sndTorchOff" : "sndTorchOn") : (Active ? "sndLaserOff" : "sndLaserOn"), get_LastFP());
	}

	if (HudItemData() != nullptr && m_sTacticalSwitchBlendParams.has_motion)
	{
		PlayBlendAnm(m_sTacticalSwitchBlendParams.camera_name,
			m_sTacticalSwitchBlendParams.speed_power.x, m_sTacticalSwitchBlendParams.speed_power.y,
			m_sTacticalSwitchBlendParams.blend_params, false, false, true,
			g_player_hud->attached_item(1) ? 0 : 2, 0, script_layer::EBlendLayers::eNone);
	}

	return true;
}

void CWeapon::OnAttachmentDec(PIItem item)
{
	AimAlign.RestLocals.clear();

	bool removes_muzzle = false;
	for (PIItem it = m_muzzle; it && !removes_muzzle; it = it->m_attach_parent)
	{
		removes_muzzle = it == item;
	}

	if (removes_muzzle)
	{
		m_muzzle = nullptr;
		for (PIItem it = item->m_attach_parent; it && it != this; it = it->m_attach_parent)
		{
			if (IsMuzzle(it))
			{
				m_muzzle = it;
				break;
			}
		}
	}

	if (RemovesGrenadeLauncher(item))
	{
		m_grenade_launcher = nullptr;
	}

	if (CTacticalFlashLaser* Light = smart_cast<CTacticalFlashLaser*>(item))
	{
		std::erase(m_flash_lasers, Light);
		if (!Light->GetTmpPreDestroy())
		{
			Light->SwitchOff();
		}
	}

	if (m_magnifier == item)
	{
		m_magnifier = nullptr;
	}

	const PIItem PreviousSight = ActiveSightAttachment();
	if (std::erase(m_sights, item))
	{
		if (m_sight_idx >= m_sights.size())
		{
			m_sight_idx = 0;
		}
		UpdateSight(PreviousSight);
		UpdateAddonsVisibility();
		bUpdateHUDBonesVisibility = false;
	}
}

bool CWeapon::RemovesGrenadeLauncher(PIItem item) const
{
	for (PIItem it = m_grenade_launcher; it; it = it->m_attach_parent)
	{
		if (it == item)
		{
			return true;
		}
	}
	return false;
}

bool CWeapon::CanSwitchSight() const
{
	return !IsGrenadeMode() && (GetState() == eFire || GetState() == eIdle && !IsPending());
}

bool CWeapon::IsAlterZoomBlocked() const
{
	const auto Blocked = [](auto& Self, const CInventoryItem* Item) -> bool
	{
		for (const auto& [Id, Child] : Item->m_children)
		{
			if (Child->ItemDesc().BlockAlterZoom && !Child->m_children.empty() || Self(Self, Child))
			{
				return true;
			}
		}
		return false;
	};
	return Blocked(Blocked, this);
}

PIItem CWeapon::ActiveSightAttachment() const
{
	return IsAltZoomed() || m_sights.empty() ? nullptr : m_sights[m_sight_idx];
}

void CWeapon::UpdateSight(PIItem PreviousSight)
{
	if (IsScopeAttached())
	{
		LoadCurrentScopeParams(GetScopeName().c_str());
	}
	else
	{
		bScopeIsHasTexture = false;
		xr_delete(m_UIScope);
	}

	if (!m_sights.empty() || !IsScopeAttached())
	{
		const shared_str sect = m_sights.empty() ? cNameSect() : GetScopeName();
		if (!IsScopeAttachable())
		{
			const bool WeaponAllow3D = pSettings->read_if_exists<bool>(cNameSect(), "allow_3d_scope", false);
			m_Allow3DScope = pSettings->read_if_exists<bool>(sect, "allow_3d_scope", WeaponAllow3D);
			const bool WeaponScopePip = pSettings->read_if_exists<bool>(cNameSect(), "scope_pip", false);
			ScopePictureInPicture = pSettings->read_if_exists<bool>(sect, "scope_pip", WeaponScopePip);
		}
		if (TScopeLensZoom* Lens = GetComponent<TScopeLensZoom>(); Lens && m_sights.empty())
		{
			Lens->Load(sect);
		}

		if (TScopeBrightness* Brightness = GetComponent<TScopeBrightness>(); Brightness && m_sights.empty())
		{
			Brightness->Load(sect, m_upgrades);
		}
	}

	UpdateZoomCrosshairUI();

	if (PreviousSight != ActiveSightAttachment())
	{
		RefreshSightZoom();
	}
}

void CWeapon::RefreshSightZoom()
{
	if (!IsZoomed() && GetAimFactor() <= 0.0f)
	{
		return;
	}

	const float ZoomFactor = CurrentZoomFactor();
	m_fRTZoomFactor = ZoomFactor != 0.0f ? ZoomFactor : g_fov;
	if (IsZoomed())
	{
		SetZoomFactor(m_fRTZoomFactor);
	}
}

bool CWeapon::SightLocal(attachable_hud_item* Item, PIItem Sight, Fmatrix& Local)
{
	const PIItem Self = this;
	IKinematics* Model = Sight == Self ? Item->m_model : Sight->HudModel();
	const shared_str& BoneName = Sight->ItemDesc().m_aim_bone;
	const u16 Bone = Model != nullptr && BoneName.size() ? Model->LL_BoneID(BoneName) : BI_NONE;
	if (Bone == BI_NONE || !Model->LL_GetBoneVisible(Bone))
	{
		return false;
	}

	Fmatrix Chain = Model->LL_GetTransform(Bone);
	for (PIItem Child = Sight; Child != Self; Child = Child->m_attach_parent)
	{
		PIItem Parent = Child->m_attach_parent;
		IKinematics* ParentModel = Parent == Self ? Item->m_model : Parent != nullptr ? Parent->HudModel() : nullptr;
		if (ParentModel == nullptr || Child->m_attach_hud_bone_id == BI_NONE)
		{
			return false;
		}

		Chain.mulA_43(Child->m_attach_hud_offset);
		Chain.mulA_43(ParentModel->LL_GetTransform(Child->m_attach_hud_bone_id));
	}

	Local = Chain;
	return true;
}

PIItem CWeapon::AimBone(attachable_hud_item* Item, Fmatrix& Local)
{
	const PIItem Self = this;
	const bool Resting = GetState() == eIdle;
	PIItem Selected = nullptr;

	for (u32 n = 0; n <= m_sights.size(); ++n)
	{
		const PIItem Candidate = n < m_sights.size() ? m_sights[(m_sight_idx + n) % m_sights.size()] : Self;
		Fmatrix Live;
		if (!SightLocal(Item, Candidate, Live))
		{
			continue;
		}

		Fmatrix& Rest = AimAlign.RestLocals.try_emplace(Candidate, Live).first->second;
		if (Resting)
		{
			Rest = Live;
		}

		if (Selected == nullptr)
		{
			Local = Rest;
			Selected = Candidate;
		}
	}

	return Selected;
}

void CWeapon::UpdateAimRestMotion(attachable_hud_item* Item)
{
	player_hud_motion_container& Motions = Item->m_hand_motions;
	const bool HasAim = Motions.find_motion("anm_idle_aim") != nullptr;
	const auto IsRest = [&](const shared_str& Alias)
	{
		const char* Name = Alias.c_str();
		if (Name == nullptr || strstr(Name, "anm_idle") != Name || (HasAim && strstr(Name, "_aim") == nullptr))
		{
			return false;
		}

		for (const char* Skip : { "_start", "_end", "_sprint", "_moving", "_bore" })
		{
			if (strstr(Name, Skip) != nullptr)
			{
				return false;
			}
		}

		return Motions.find_motion(Alias) != nullptr;
	};

	if (IsRest(m_current_motion))
	{
		AimAlign.RestMotion = m_current_motion;
	}
	else if (!IsRest(AimAlign.RestMotion))
	{
		AimAlign.RestMotion = HasAim ? "anm_idle_aim" : "anm_idle";
	}
}

float CWeapon::AimLayerProgress(const shared_str& Name, const Fmatrix& Layer) const
{
	for (const SBlendParams& Params : m_sAimBlendParams)
	{
		if (Params.has_motion && Params.camera_name == Name)
		{
			return AimAlign.LayerProgress(Layer);
		}
	}

	return 0.f;
}

bool CWeapon::AimLayer(const shared_str& Name) const
{
	for (u32 i = 0; i < 3; ++i)
	{
		if (m_sAimBlendParams[i].has_motion && m_sAimBlendParams[i].camera_name == Name || m_sGLAimBlendParams[i].has_motion && m_sGLAimBlendParams[i].camera_name == Name)
		{
			return true;
		}
	}

	return false;
}

bool CWeapon::AimLayered() const
{
	return IsZoomed() && (IsGrenadeMode() ? m_sGLAimBlendParams[0].has_motion : m_sAimBlendParams[0].has_motion);
}

void CWeapon::AimLayerPath(const shared_str& Name, float Scale, Fmatrix& Layer) const
{
	const SBlendParams& Start = m_sAimBlendParams[0];
	if (Start.has_motion && Start.camera_name == Name && AimAlign.RestLayerName == Name)
	{
		AimAlign.ApplyPath(Layer, Scale);
	}
}

xr_optional<float> CWeapon::SightAimBoneZOffset(PIItem Sight)
{
	xr_optional<float> Result = Sight->ItemDesc().AimBoneZOffset;
	if (Sight->m_attach_parent)
	{
		Sight->m_attach_parent->ForEachPlacementPath(Sight->m_section_id, [&Result](const CInventoryItem& Parent, const shared_str& Path)
		{
			if (const auto Offset = Parent.ItemDesc().AttachAimBoneZOffset(Path))
			{
				Result = Offset;
			}
		});
	}
	return Result;
}

void CWeapon::UpdateBoneAiming(Fvector& HudOffset)
{
	constexpr float AlignTime = 0.15f;
	constexpr float TargetSmooth = 0.08f;
	constexpr float SnapWeight = 0.01f;

	attachable_hud_item* Item = HudItemData();
	const SBlendParams& Start = m_sAimBlendParams[0];

	Fmatrix Local;
	const PIItem Sight = GetCurrentHudOffsetIdx() == EHudOffsetType::eAim ? AimBone(Item, Local) : nullptr;
	bool Found = Sight != nullptr;
	const bool AlignSight = Found && Sight != this && Sight == m_sights[m_sight_idx] &&
		(!bScopeIsHasTexture || Allow3DScopes() || IsCollimatorInstalled());
	if (Found || IsZoomed() && !IsGrenadeMode())
	{
		AimAlign.UpdateRestLayer(Start.has_motion ? Start.camera_name : shared_str(), Start.speed_power.y);
	}

	const bool Travels = AimAlign.LayerProgress(AimAlign.RestLayer) > 0.f;
	const bool HasPrimaryLayer = g_player_hud->attached_item(0) == Item && Start.has_motion;
	const bool LayerHeld = HasPrimaryLayer && (!IsZoomed() || g_player_hud->IsBlendAnmActive(Start.camera_name));
	const float Progress = Travels && LayerHeld ? g_player_hud->AimLayersProgress() : m_zoom_params.m_fZoomRotationFactor;
	const float ProgressWeight = hud_smooth(std::clamp(Progress, 0.f, 1.f));
	const float TurnTime = Travels ? AimAlign.RestTime / std::max(Start.speed_power.x, EPS) : m_zoom_params.m_fZoomRotateTime;
	const bool AtHip = std::max({ ProgressWeight, AimAlign.TurnRamp, AimAlign.TurnPhase }) <= SnapWeight;
	const bool Snap = !AimAlign.Valid || AimAlign.Gate <= SnapWeight || AtHip;

	if (Found)
	{
		if (Sight != this)
		{
			HudOffset.z = SightAimBoneZOffset(Sight).value_or(HudOffset.z);
		}

		AimAlign.AimZ = HudOffset.z;
		UpdateAimRestMotion(Item);

		const auto& Rest = Item->m_measures.m_hands_positions.hands_offsets_tune;
		const Fvector RestRot = Fvector(Rest[EHudOffsetAxis::eAxisRot][EHudOffsetType::eDefault]).mul(PI / 180.f);
		Fmatrix Base;
		Base.setHPB(RestRot.x, RestRot.y, RestRot.z);
		Base.c.set(Rest[EHudOffsetAxis::eAxisPos][EHudOffsetType::eDefault]);

		Fmatrix SightOffset = Fidentity;
		Fmatrix Ancor;
		if (g_player_hud->RestAncor(Item, AimAlign.RestMotion, Ancor))
		{
			SightOffset.mulB_43(Ancor);
		}

		SightOffset.mulB_43(Item->m_attach_offset);
		SightOffset.mulB_43(Local);

		const SBlendParams& Idle = m_sAimBlendParams[1];
		Fmatrix Pose = Base;
		if (AlignSight && HasPrimaryLayer && Idle.has_motion)
		{
			// Use the same ADS reference while entering and holding the pose.
			AimAlign.UpdateIdleLayer(Idle.camera_name, Idle.speed_power.y);
			Pose.mulB_43(AimAlign.IdleLayer);
		}
		else if (!AlignSight && LayerHeld)
		{
			Pose.mulB_43(AimAlign.RestLayer);
		}

		Pose.mulB_43(SightOffset);
		Base.mulB_43(SightOffset);

		if (AlignSight)
		{
			// Mount scale affects the bone origin, but the HUD offset is a rigid transform.
			Pose.k.normalize_safe();
			Pose.i.crossproduct(Pose.j, Pose.k).normalize_safe();
			Pose.j.crossproduct(Pose.k, Pose.i);
		}

		Fmatrix Target;
		Found = _valid(Pose) && Target.invert_b(Pose);
		if (Found)
		{
			const Fquaternion TargetRotation = Fquaternion().set(Target);
			const float Step = Snap ? 1.f : HudBlend::Smooth(TargetSmooth, Device.fTimeDelta);
			AimAlign.Rotation.slerp(Fquaternion(AimAlign.Rotation), TargetRotation, Step);
			AimAlign.Position.lerp(Fvector(AimAlign.Position), Target.c, Step);
			AimAlign.HipPoint.lerp(Fvector(AimAlign.HipPoint), Base.c, Step);
			AimAlign.AimPoint.lerp(Fvector(AimAlign.AimPoint), Pose.c, Step);
			AimAlign.Valid = true;
		}
	}

	if (!Found)
	{
		HudOffset.z = _lerp(HudOffset.z, AimAlign.AimZ, AimAlign.Weight);
	}

	if (AtHip && IsZoomed())
	{
		AimAlign.Gate = Found ? 1.f : 0.f;
	}
	else if (IsZoomed())
	{
		AimAlign.Gate = HudBlend::Ramp(AimAlign.Gate, Found, AlignTime, Device.fTimeDelta);
	}

	AimAlign.UpdateTurn(IsZoomed(), TurnTime, Device.fTimeDelta);
	if (IsZoomed())
	{
		AimAlign.PathPhase = std::clamp((AimAlign.TurnPhase - AimAlign.PathFrom) / (1.f - AimAlign.PathFrom), 0.f, 1.f);
		AimAlign.UseTurnProgress = AlignSight && Found;
	}

	// Keep the sight offset on the same phase as its rotation across animation handoff.
	AimAlign.Travel = AimAlign.UseTurnProgress ? AimAlign.TurnPhase : std::clamp(Progress, -0.2f, 1.2f);
	const float Weight = AimAlign.UseTurnProgress ? hud_smooth(AimAlign.TurnPhase) : ProgressWeight;
	AimAlign.Weight = AimAlign.Valid ? AimAlign.Gate * Weight : 0.f;
	AimAlign.Turn = AimAlign.Valid ? AimAlign.Gate * AimAlign.TurnPhase : 0.f;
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
				if (!(flags & CMD_START) && ParentIsActor())
				{
					H_Parent()->cast_actor()->SetActorKeyRepeatFlag(ACTOR_DEFS::kfFIRE, false);
				}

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
					if (CActor* pActor = H_Parent()->cast_actor())
					{
						if (pActor->IsSafemode())
						{
							return false;
						}

						const bool Running = WeaponSprint::IsRunning(*pActor);
						pActor->SetMovementState(eWishful, mcSprint, false);
						if (Running)
						{
							pActor->SetActorKeyRepeatFlag(ACTOR_DEFS::kfFIRE, true);
							return true;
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
			if (flags & CMD_START && !m_sights.empty() && !IsGrenadeMode())
			{
				const PIItem PreviousSight = ActiveSightAttachment();
				if (!IsAltZoomed() && m_sight_idx + 1 < m_sights.size())
				{
					++m_sight_idx;
				}
				else if (!IsAltZoomed() && m_AlterZoomAllowed && !IsAlterZoomBlocked())
				{
					m_zoom_params.m_bIsAltZoomModeNow = true;
					RefreshSightZoom();
					return true;
				}
				else
				{
					m_zoom_params.m_bIsAltZoomModeNow = false;
					m_sight_idx = 0;
				}

				UpdateSight(PreviousSight);
				return true;
			}

			if (flags & CMD_START && m_AlterZoomAllowed && !IsAlterZoomBlocked() && CanSwitchSight())
			{
				m_zoom_params.m_bIsAltZoomModeNow = !m_zoom_params.m_bIsAltZoomModeNow;
				RefreshSightZoom();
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
				if (SafemodeFeedbackDeferred())
				{
					Safemode.TogglePending = !Safemode.TogglePending;
					return true;
				}

				if (CActor* pActor = H_Parent()->cast_actor())
				{
					ToggleSafemode(pActor);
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
			if (CScope* Scope = ActiveSightAttachment() ? ActiveSightAttachment()->cast_addon_scope() : nullptr; Scope && !Scope->MarkTextures.empty() && (flags & CMD_START) && !IsAltZoomed() && IsZoomed() && GetState() == eIdle && !IsActionProcessing())
			{
				const int Last = Scope->MarkIndex;
				Scope->SetMark(Last + (cmd == kBRIGHTNESS_MINUS ? -1 : 1));
				if (Last != Scope->MarkIndex)
				{
					PlaySound(Last > Scope->MarkIndex ? "sndScopeBrightnessMinus" : "sndScopeBrightnessPlus", get_LastFP());
				}
				return true;
			}

			if ((flags & CMD_START) && !IsAltZoomed() && IsZoomEnabled() && IsZoomed() && GetState() == eIdle && !IsActionProcessing())
			{
				if (TScopeBrightness* Brightness = ScopeComponent<TScopeBrightness>())
				{
					const int Last = Brightness->cur_step;
					Brightness->SetStep(Last + (cmd == kBRIGHTNESS_MINUS ? -1 : 1));
					if (Last != Brightness->cur_step)
					{
						PlaySound(Last > Brightness->cur_step ? "sndScopeBrightnessMinus" : "sndScopeBrightnessPlus", get_LastFP());
						UpdateZoomCrosshairUI();
					}
				}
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

void CWeapon::SpawnAmmo(u32 boxCurr, const char* ammoSect, ALife::_OBJECT_ID ParentID) 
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
	if (ParentID != ALife::INVALID_OBJECT_ID)
	{
		parentObj = Level().Objects.net_Find(ParentID);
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
		D->ID						= ALife::INVALID_OBJECT_ID;
		R_ASSERT					(parentObj);
		D->ID_Parent				= parentObj->ID();

		D->ID_Phantom				= ALife::INVALID_OBJECT_ID;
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
			if (EngineExternal()[EEngineExternalSystem::AdvancedSerialization])
			{
				SaveObjectNetPacketHelper::PrepareLocalSpawnPacket(P, *D);
			}
			else
			{
			D->Spawn_Write			(P, true);
			}
			Level().Send			(P,net_flags(true));

			if(boxCurr > l_pA->m_boxSize) 
			{
				boxCurr				-= l_pA->m_boxSize;
			}
			else 
			{
				boxCurr				= 0;
		}
	}
	}
	F_entity_Destroy				(D);
}

void CWeapon::ReturnAmmoToInventory(xr_map<shared_str, u16>& ammo, xr_map<ALife::_OBJECT_ID, u16>* ammos_to_sync)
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
			ALife::_OBJECT_ID parentId = ALife::INVALID_OBJECT_ID;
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

void CWeapon::UpdateScopePosition()
{
	if (bUseAltScope)
	{
		return;
	}

	auto HID = HudItemData();
	if (!HID || !IsScopeAttachable())
	{
		return;
	}

	shared_str& hands_section = HID->m_measures.m_hands_positions.sSection;
	const shared_str& scope_section = !m_scopes.empty() && m_cur_scope < m_scopes.size() ? m_scopes[m_cur_scope] : cNameSect();
	const shared_str& hud_section = HudSection();

	bool is_16x9 = UI().is_widescreen();

	if (IsScopeAttached())
	{
		if (hands_section != scope_section)
		{
			HID->m_measures.m_hands_positions.Load(scope_section, is_16x9);
		}
	}
	else if (hands_section != hud_section)
	{
		HID->m_measures.m_hands_positions.Load(hud_section, is_16x9);
	}
}

static const char* wpn_scope = "wpn_scope";
static const char* wpn_silencer = "wpn_silencer";
static const char* wpn_grenade_launcher = "wpn_launcher";

template <typename TVisitor>
static void VisitAttachedScopeBoneOverrides(const CWeapon& Weapon, const TVisitor& Visitor)
{
	if (!Weapon.IsScopeAttached())
	{
		return;
	}

	const shared_str Scope = Weapon.GetScopeName();
	const shared_str Section = Weapon.cNameSect();
	const xr_string ShowField = xr_string("show_bones_with_scope_") + Scope.c_str();
	const xr_string HideField = xr_string("hide_bones_with_scope_") + Scope.c_str();
	WeaponBoneVisibility::VisitBoneList(Section.c_str(), ShowField.c_str(), true, true, Visitor);
	WeaponBoneVisibility::VisitBoneList(Section.c_str(), HideField.c_str(), false, true, Visitor);
}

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

	bool test = !!(IsScopeAttachable() && IsScopeAttached() || IsScopePermanent());

	HudItemData()->set_bone_visible(wpn_scope, test, true);

	test = !!(IsSilencerAttachable() && IsSilencerAttached() || IsSilencerPermanent());

	HudItemData()->set_bone_visible(wpn_silencer, test, true);

	test = !!(IsGrenadeLauncherAttachable() && IsGrenadeLauncherAttached() || IsGrenadeLauncherPermanent());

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

	for (shared_str& upgrade_sect : m_upgrades)
	{
		const char* section = pSettings->r_string(upgrade_sect, "section");

		if (pSettings->line_exist(section, "show_bones"))
			SetMultipleBonesStatus(section, "show_bones", true);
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

	VisitAttachedScopeBoneOverrides(*this, [&](const shared_str& Bone, bool IsVisible, bool IsRecursive)
	{
		HudItemData()->set_bone_visible(Bone, IsVisible, IsRecursive);
	});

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
	IKinematics* Model = Visual() ? Visual()->dcast_PKinematics() : nullptr;
	if (!Model)
		return;
	Model->CalculateBones_Invalidate();
	if (m_bShowBonesUpgToHide.empty() && m_section_id.size())
	{
		auto Upgrades = pSettings->read_if_exists<str_c>(m_section_id, "upgrades", "");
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
		auto Parameters = pSettings->r_string(Upgrade, "section");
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
	VisitAttachedScopeBoneOverrides(*this, [&](const shared_str& Bone, bool IsVisible, bool IsRecursive)
	{
		WeaponBoneVisibility::SetBone(*Model, Bone, IsVisible, IsRecursive);
	});
	Model->CalculateBones_Invalidate();
	Model->CalculateBones(true);
}

void CWeapon::InitAddons()
{
	CDofManager::LoadScope(DofSource, IsScopeAttached() ? GetScopeName() : shared_str());
	if (IsScopeAttachable())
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

		ScopePictureInPicture = pSettings->read_if_exists<bool>(ReachInAllSections("scope_pip"), "scope_pip", false);
		if (IsScopeAttached())
		{
			const char* scope_sect = m_cur_scope < m_scopes.size() ? *m_scopes[m_cur_scope] : *GetNameWithAttachmentScope();
			if (IsScopePermanent())
			{
				scope_sect = cNameSect().c_str();
			}
			if (scope_sect)
			{
				m_fHudFovZoomFactor = pSettings->read_if_exists<float>(scope_sect, "hud_fov_zoom_factor", m_fHudFovZoomFactor);
				m_fHudFovGLZoomFactor = pSettings->read_if_exists<float>(scope_sect, "hud_fov_gl_zoom_factor", m_fHudFovGLZoomFactor);
				m_AlterZoomAllowed = pSettings->read_if_exists<bool>(scope_sect, "alter_zoom_allowed", m_AlterZoomAllowed);
				m_Allow3DScope = pSettings->read_if_exists<bool>(scope_sect, "allow_3d_scope", m_Allow3DScope);
				ScopePictureInPicture = pSettings->read_if_exists<bool>(scope_sect, "scope_pip", ScopePictureInPicture);
			}
		}
		else
		{
			m_fHudFovZoomFactor = pSettings->read_if_exists<float>(ReachInAllSections("hud_fov_zoom_factor"), "hud_fov_zoom_factor", 1.0f);
			m_fHudFovGLZoomFactor = pSettings->read_if_exists<float>(ReachInAllSections("hud_fov_gl_zoom_factor"), "hud_fov_gl_zoom_factor", 1.0f);
			m_AlterZoomAllowed = pSettings->read_if_exists<bool>(ReachInAllSections("alter_zoom_allowed"), "alter_zoom_allowed", false);
			m_Allow3DScope = pSettings->read_if_exists<bool>(ReachInAllSections("allow_3d_scope"), "allow_3d_scope", false);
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

	if (pActor->IsCarAimBlocked())
	{
		return false;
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
				sect = !m_scopes.empty() && m_cur_scope < m_scopes.size() ? m_scopes[m_cur_scope] : sect;

			if (pSettings->read_if_exists<bool>(sect, "prohibit_aim_for_grenade_mode", false))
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
	if (IsAltZoomed())
	{
		return pSettings->read_if_exists<float>(cNameSect(), "second_scope_zoom_factor", m_zoom_params.m_fIronSightZoomFactor);
	}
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
	if (pActor->Cameras().Rig().PlayAnim(*cam, crcAction, 1.f, hud_affect))
	{
		return;
	}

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

		AimAlign.BeginPath(0.f);
		g_player_hud->UpdateMovementLayers();
		if (CCameraRig::Enabled())
		{
			g_player_hud->TriggerScriptLayersInertia(HudItemData()->Rig.aim_blend_inertia);
		}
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

	if (m_zoom_params.m_bUseDynamicZoom && IsScopeAttached() && !IsAltZoomed())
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
		if (CCameraRig::Enabled())
		{
			g_player_hud->TriggerScriptLayersInertia(HudItemData()->Rig.aim_blend_inertia);
		}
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
	return psDeviceFlags.test(rsR4) && g_3d_scopes && (m_Allow3DScope || ActiveMagnifier() != nullptr);
}

bool CWeapon::UseScopePictureInPicture() const
{
	const PIItem Magnifier = ActiveMagnifier();
	const PIItem Sight = Magnifier ? Magnifier : ActiveSightAttachment();
	if (Sight != nullptr && Sight == m_magnifier && Magnifier == nullptr)
	{
		return false;
	}

	const bool SightPiP = Sight == nullptr || Sight == static_cast<const CInventoryItem*>(this) ? ScopePictureInPicture : pSettings->read_if_exists<bool>(Sight->object().cNameSect(), "scope_pip", false);
	return Allow3DScopes() && SightPiP && Device.ScopeView.IsAvailable() && g_pGameLevel != nullptr && !g_pGameLevel->IsParallel();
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

	if (IsScopeAttachable())
	{
		m_addon_holder_range_modifier = pSettings->read_if_exists<float>(GetScopeName(), "holder_range_modifier", ItemDesc().m_holder_range_modifier);
		m_addon_holder_fov_modifier = pSettings->read_if_exists<float>(GetScopeName(), "holder_fov_modifier", ItemDesc().m_holder_fov_modifier);
	}
	else
	{
		m_addon_holder_range_modifier = ItemDesc().m_holder_range_modifier;
		m_addon_holder_fov_modifier = ItemDesc().m_holder_fov_modifier;
	}

	{
		m_ActiveOffset.StrapPosition = pSettings->r_fvector3(section, "position");
		m_ActiveOffset.StrapRotation = pSettings->r_fvector3(section, "orientation");
	}

	if (BaseSlot() == INV_SLOT_3)
	{
		// Strap bones:
		if (pSettings->line_exist(section, "strap_bone0"))
		{
			m_strap_bone0 = pSettings->r_string(section, "strap_bone0");
		}
		else
		{
			m_strap_bone0 = "bip01_spine2";
		}
		if (pSettings->line_exist(section, "strap_bone1"))
		{
			m_strap_bone1 = pSettings->r_string(section, "strap_bone1");
		}
		else
		{
			m_strap_bone1 = "bip01_spine1";
		}

		// Right shoulder strap coordinates:
		m_StrapOffset = m_ActiveOffset;
		if (pSettings->line_exist(section, "strap_position") &&
			pSettings->line_exist(section, "strap_orientation"))
		{
			m_StrapOffset.StrapPosition = pSettings->r_fvector3(section, "strap_position");
			m_StrapOffset.StrapRotation = pSettings->r_fvector3(section, "strap_orientation");
		}
		else
		{
			m_StrapOffset.StrapPosition = Fvector().set(-0.34f, -0.20f, 0.15f);
			m_StrapOffset.StrapRotation = Fvector().set(0.0f, 0.0f, 84.0f);
		}

		// Left shoulder strap coordinates:
		m_StrapOffsetAlt = m_ActiveOffset;
		if (pSettings->line_exist(section, "strap_position_alt") &&
			pSettings->line_exist(section, "strap_orientation_alt"))
		{
			m_StrapOffsetAlt.StrapPosition = pSettings->r_fvector3(section, "strap_position_alt");
			m_StrapOffsetAlt.StrapRotation = pSettings->r_fvector3(section, "strap_orientation_alt");
		}
		else
		{
			m_StrapOffsetAlt.StrapPosition = Fvector().set(-0.34f, 0.20f, 0.15f);
			m_StrapOffsetAlt.StrapRotation = Fvector().set(0.0f, 0.0f, 94.0f);
		}
	}
	else
	{
		m_can_be_strapped = false;
		m_can_be_strapped_rifle = false;
	}

	m_ef_main_weapon_type = pSettings->read_if_exists<u32>(section, "ef_main_weapon_type", u32(-1));
	m_ef_weapon_type = pSettings->read_if_exists<u32>(section, "ef_weapon_type", u32(-1));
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

	UpdateSafemodeFeedback(pActor);

	attachable_hud_item* hi = HudItemData();
	if (hi == nullptr)
	{
		AimReloadFovOut = 0.f;
		AimReloadFovAdd = 0.f;
		AimReloadLensOut = 0.f;
		return;
	}

	const float aim_reload_pose = g_player_hud != nullptr && g_player_hud->attached_item(0) == hi ? g_player_hud->AimReloadPose() : 0.f;
	const float aim_reload_push = g_player_hud != nullptr && g_player_hud->attached_item(0) == hi ? g_player_hud->AimReloadPush() : 0.f;
	const float aim_reload_drop = g_player_hud != nullptr && g_player_hud->attached_item(0) == hi ? g_player_hud->AimReloadDrop() : 0.f;
	AimReloadFovOut = hi->Rig.aim_reload_zoom_out * aim_reload_pose;
	AimReloadFovAdd = hi->Rig.aim_reload_fov_add * aim_reload_pose;
	AimReloadLensOut = aim_reload_pose;

	const EHudOffsetType idx = GetCurrentHudOffsetIdx();

	Fvector curr_offs = hi->m_measures.m_hands_positions.hands_offsets[EHudOffsetAxis::eAxisPos][idx]; // pos,aim
	Fvector curr_rot = hi->m_measures.m_hands_positions.hands_offsets[EHudOffsetAxis::eAxisRot][idx];  // rot,aim
	Fvector& saved_offs = hi->m_measures.m_hands_positions.hands_offsets_saved[EHudOffsetAxis::eAxisPos];
	Fvector& saved_rot = hi->m_measures.m_hands_positions.hands_offsets_saved[EHudOffsetAxis::eAxisRot];

	if (idx == EHudOffsetType::eDefault)
	{
		curr_offs.set(zero_vel);
		curr_rot.set(zero_vel);
	}
	UpdateBoneAiming(curr_offs);


	float factor = Device.fTimeDelta / m_zoom_params.m_fZoomRotateTime;

	if (idx == EHudOffsetType::eSafemode || m_fSafeModeRotationFactor > 0.0f)
	{
		factor = Device.fTimeDelta / m_fSafeModeRotateTime;
	}

	static constexpr float SPEED_FACTOR = 3.0f;

	const bool safemode_spring = CCameraRig::Enabled() && (idx == EHudOffsetType::eSafemode || m_fSafeModeRotationFactor > 0.0f);
	if (safemode_spring)
	{
		Safemode.Spring(curr_offs, saved_offs, curr_rot, saved_rot, std::max(m_fSafeModeRotateTime * 0.35f, 0.01f));
	}
	else
	{
		Safemode.ResetVelocity();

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
			Fvector angle_difference =
			{
				angle_normalize_signed(angle_difference_signed(curr_rot.x, saved_rot.x)*(factor * SPEED_FACTOR)),
				angle_normalize_signed(angle_difference_signed(curr_rot.y, saved_rot.y)*(factor * SPEED_FACTOR)),
				angle_normalize_signed(angle_difference_signed(curr_rot.z, saved_rot.z)*(factor * SPEED_FACTOR))
			};
			saved_rot.x = angle_normalize_signed(saved_rot.x+angle_difference.x);
			saved_rot.y = angle_normalize_signed(saved_rot.y+angle_difference.y);
			saved_rot.z = angle_normalize_signed(saved_rot.z+angle_difference.z);
		}
	}

	const float sprint_pose = idx == EHudOffsetType::eSafemode && g_player_hud != nullptr && g_player_hud->attached_item(0) == hi ? g_player_hud->SprintPoseWeight() : 0.f;
	const Fvector applied_rot = Fvector(saved_rot).mul(1.f - sprint_pose);
	const Fvector applied_offs = Fvector(saved_offs).mul(1.f - sprint_pose);

	Fmatrix	hud_rotation;
	hud_rotation.identity();
	hud_rotation.rotateX(applied_rot.x);

	Fmatrix	hud_rotation_y;
	hud_rotation_y.identity();
	hud_rotation_y.rotateY(applied_rot.y);
	hud_rotation.mulA_43(hud_rotation_y);

	hud_rotation_y.identity();
	hud_rotation_y.rotateZ(applied_rot.z);
	hud_rotation.mulA_43(hud_rotation_y);
	hud_rotation.translate_over(applied_offs);

	AimAlign.Apply(hud_rotation);
	trans.mulB_43(hud_rotation);

	if (aim_reload_pose > 0.f || aim_reload_push > 0.f || aim_reload_drop > 0.f)
	{
		const Fvector reload_rot = Fvector(hi->Rig.aim_reload_hud_offset_rot).mul(PI / 180.f * aim_reload_pose);
		Fmatrix reload_offset;
		reload_offset.setXYZ(reload_rot);
		const Fvector& reload_pos = hi->Rig.aim_reload_hud_offset_pos;
		reload_offset.translate_over(Fvector().set(reload_pos.x * aim_reload_pose, reload_pos.y * aim_reload_drop, reload_pos.z * aim_reload_pose).mad(hi->Rig.aim_reload_hud_push_pos, aim_reload_push));
		Fmatrix hud_axes = hud_rotation;
		hud_axes.c.set(0.f, 0.f, 0.f);
		trans.mulB_43(Fmatrix().mul_43(Fmatrix().invert(hud_axes), Fmatrix().mul_43(reload_offset, hud_axes)));
	}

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

	m_zoom_params.m_fLensFactor += IsLensedScopeInstalled() ? factor : -factor;
	clamp(m_zoom_params.m_fLensFactor, 0.0f, 1.0f);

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
	AmmoElapsed.MagazineElapsed = ammo_count;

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
			const TScopeBrightness* Brightness = ScopeComponent<TScopeBrightness>();
			NightVision->UpdateScopePostprocess(Brightness ? Brightness->GetPPEFactor() : 1.0f);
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

float CWeapon::Weight() const
{
	float res = CInventoryItemObject::Weight();

	if (IsGrenadeLauncherAttached() && !m_grenade_launcher && GetGrenadeLauncherName().size())
	{
		res += pSettings->r_float(GetGrenadeLauncherName(), "inv_weight");
	}
	
	if (IsScopeAttached() && m_sights.empty() && m_scopes.size())
	{
		res += pSettings->r_float(GetScopeName(), "inv_weight");
	}

	if (IsSilencerAttached() && !m_muzzle && GetSilencerName().size())
	{
		res += pSettings->r_float(GetSilencerName(), "inv_weight");
	}

	for (const auto& Cartridge : m_magazine)
	{
		res += Cartridge.Weight();
	}

	for (const auto& Cartridge : m_chamber)
	{
		res += Cartridge.Weight();
	}

	return res;
}

extern bool hud_adj_crosshair;
bool CWeapon::show_crosshair()
{
	const u8 NextState = GetNextState();
	const bool LaserActive = m_bTacticalLaserStatus || std::any_of(m_flash_lasers.begin(), m_flash_lasers.end(), [](CTacticalFlashLaser* Light) { return Light->LaserStatus && Light->GetComponent<THudLightLaser>() != nullptr; });
	return hud_adj_crosshair || !LaserActive && (!IsPending() || NextState == eFire && !cast_weapon_knife() || NextState == eEmptyClick || NextState == eSprintStart || NextState == eSprintEnd || NextState == ePump || NextState == eSafemodeSwitch) && NextState != eHidden && (!IsZoomed() || !ZoomHideCrosshair());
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
		if (bScopeIsHasTexture && IsScopeAttached() && (ZoomTexture() != nullptr || Allow3DScopes()) && bUseAltScope)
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

bool CWeapon::OverlayAllowed(u8 Base, u8 Host) const
{
	switch (Host)
	{
	case eFire:
	case eFire2:
	case eReload:
	case eMisfire:
	case eSwitchMode:
	case eEmptyClick:
	case eLightMis:
	case eKick:
	case eMagCheck:
	case eFiremodeCheck:
	case eLoadChamber:
	case eUnloadChamber:
	case eChamberCheck:
	case ePump:
	case eSafemodeSwitch:
		break;
	default:
		return false;
	}

	switch (Base)
	{
	case eShowing:
	case eBore:
	case eReload:
	case eMisfire:
	case eSwitchMode:
	case eLightMis:
	case eKick:
	case eMagCheck:
	case eFiremodeCheck:
	case eLoadChamber:
	case eUnloadChamber:
	case eChamberCheck:
	case ePump:
	case eSafemodeSwitch:
		return true;
	default:
		return false;
	}
}

void CWeapon::OnStateSwitch	(u8 S)
{
	inherited::OnStateSwitch(S);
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

		THudCartridges::Update(this, AmmoElapsed.MagazineElapsed, type_to_update);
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

bool CWeapon::NeedBlockSprint() const
{
	const u8 State = GetState();
	const static bool IsDelayedWeaponActions = EngineExternal()[EEngineExternalGame::EnableDelayedWeaponActions];

	const bool layered_action = State == eReload || State == eSwitchMode || State == eSafemodeSwitch || !IsPending() && State != eHiding && State != eHidden;
	if (layered_action && SprintLayered())
	{
		return m_bIsAimAnimationPlaying;
	}

	if (IsDelayedWeaponActions)
	{
		return State != eIdle && State != eSprintStart && State != eSprintEnd || m_bIsAimAnimationPlaying;
	}

	const static bool IsBlockSprintInReload = EngineExternal()[EEngineExternalGame::EnableBlockSprintInReload];

	return IsPending() && (State == eKick || State == eSuicide || State == eSuicideStop || IsBlockSprintInReload && State == eReload) || m_bIsAimAnimationPlaying;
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
	if (CScope* Magnifier = CanUseMagnifier() ? smart_cast<CScope*>(m_magnifier) : nullptr; Magnifier && !Magnifier->MagnifierUp)
	{
		Magnifier->SetMagnifier(true);
		return;
	}

	if (TScopeLensZoom* Lens = ScopeComponent<TScopeLensZoom>(); Lens && Lens->Step(Lens->delta))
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
	if (const PIItem Magnifier = ActiveMagnifier())
	{
		const TScopeLensZoom* MagnifierLens = Magnifier->object().GetComponent<TScopeLensZoom>();
		if (MagnifierLens == nullptr || MagnifierLens->factor_min == MagnifierLens->factor_max || MagnifierLens->target_position <= 0.0f)
		{
			smart_cast<CScope*>(Magnifier)->SetMagnifier(false);
			return;
		}
	}

	if (TScopeLensZoom* Lens = ScopeComponent<TScopeLensZoom>(); Lens && Lens->Step(-Lens->delta))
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

	if (IsGrenadeLauncherAttached() && !m_grenade_launcher && GetGrenadeLauncherName().size())
	{
		res += pSettings->r_u32(GetGrenadeLauncherName(), "cost");
	}
	
	if (IsScopeAttached() && m_sights.empty() && m_scopes.size())
	{
		res += pSettings->r_u32(GetScopeName(), "cost");
	}

	if (IsSilencerAttached() && !m_muzzle && GetSilencerName().size())
	{
		res += pSettings->r_u32(GetSilencerName(), "cost");
	}

	for (const auto& Cartridge : m_magazine)
	{
		res += Cartridge.Cost();
	}

	for (const auto& Cartridge : m_chamber)
	{
		res += Cartridge.Cost();
	}

	return res;
}

float CWeapon::GetHudFov()
{
	float get = inherited::GetHudFov() / HudDesc().m_fHudFovFactor;
	float zoom = m_HudFovZoom ? m_HudFovZoom : Allow3DScopes() && IsLensedScopeInstalled() && !UseScopePictureInPicture() ? get : (get * Device.fFOV / g_fov);
	get += (zoom - get) * m_zoom_params.m_fZoomRotationFactor;

	float hud_fov = HudDesc().m_fHudFovFactor;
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
		return pSettings->read_if_exists<bool>(cNameSect(), "zoom_hide_ui", true);
	}
	else if (IsScopePermanent() && !IsRotatingToZoom())
	{
		return pSettings->read_if_exists<bool>(cNameSect(), "zoom_hide_ui", true);
	}
	else if (IsScopeAttachable() && IsScopeAttached() && !IsRotatingToZoom())
	{
		return pSettings->read_if_exists<bool>(GetScopeName(), "zoom_hide_ui", true);
	}

	return false;
}

bool CWeapon::IsCollimatorInstalled() const
{
	if (!IsScopeAttached() || !IsScopeAttachable())
	{
		return false;
	}

	return pSettings->read_if_exists<bool>(GetScopeName(), "collimator", false);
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
		else */if (IsScopePermanent())
		{
			result = !pSettings->read_if_exists<bool>(cNameSect(), "zoom_hide_ui", false);
		}
		else if (IsScopeAttachable() && IsScopeAttached())
		{
			result = !pSettings->read_if_exists<bool>(GetScopeName(), "zoom_hide_ui", false);
		}
	}

	return result;
}

void CWeapon::LoadScopeXY()
{
	const shared_str sect = bUseAltScope && IsScopeAttached() ? GetNameWithAttachmentScope() : m_cur_scope < m_scopes.size() ? m_scopes[m_cur_scope] : cNameSect();
	m_iScopeX = pSettings->read_if_exists<s32>(sect, "scope_x", m_iScopeX) * ScaleIcon;
	m_iScopeY = pSettings->read_if_exists<s32>(sect, "scope_y", m_iScopeY) * ScaleIcon;
}

void CWeapon::LoadSilencerXY()
{
	m_iSilencerX = pSettings->read_if_exists<s32>(cNameSect(), "silencer_x", m_iSilencerX) * ScaleIcon;
	m_iSilencerY = pSettings->read_if_exists<s32>(cNameSect(), "silencer_y", m_iSilencerY) * ScaleIcon;
}

void CWeapon::LoadGrenadeLauncherXY()
{
	m_iGrenadeLauncherX = pSettings->read_if_exists<s32>(cNameSect(), "grenade_launcher_x", m_iGrenadeLauncherX);
	m_iGrenadeLauncherY = pSettings->read_if_exists<s32>(cNameSect(), "grenade_launcher_y", m_iGrenadeLauncherY);
}

const shared_str CWeapon::GetScopeName() const
{
	if (!m_sights.empty())
	{
		return m_sights[m_sight_idx]->object().cNameSect();
	}

	if (m_cur_scope < m_scopes.size())
	{
		const shared_str& scope = m_scopes[m_cur_scope];
		return bUseAltScope || !pSettings->line_exist(scope, "scope_name") ? scope : shared_str(pSettings->r_string(scope, "scope_name"));
	}

	return m_sScopeName.size() ? m_sScopeName : cNameSect();
}

const shared_str CWeapon::GetGrenadeLauncherName() const
{
	return m_grenade_launcher ? m_grenade_launcher->object().cNameSect() : m_sGrenadeLauncherName;
}

const shared_str CWeapon::GetSilencerName() const
{
	return m_sSilencerName;
}

void CWeapon::UpdateAltScope()
{
	bUpdateHUDBonesVisibility = false;
	if (!IsScopeAttachable())
		return;

	shared_str sectionNeedLoad = IsScopeAttached() ? GetNameWithAttachmentScope() : m_section_id;

	if (!pSettings->section_exist(sectionNeedLoad))
		return;

	if (bUseAltScope)
	{
		shared_str vis = pSettings->r_string(sectionNeedLoad, "visual");

		if (vis != cNameVisual())
		{
			cNameVisual_set(vis);
		}

		// The icon must follow the same section as the world model when scopes replace it.
		m_3d_static_visual_name = pSettings->read_if_exists<str_c>(sectionNeedLoad, "3d_static_visual_name", pSettings->r_string(sectionNeedLoad, "visual"));
	}

	shared_str new_hud = pSettings->read_if_exists<str_c>(sectionNeedLoad, "hud", *hud_sect);

	for (shared_str& upgrade_sect : m_upgrades)
	{
		const char* section = pSettings->r_string(upgrade_sect, "section");
		new_hud = pSettings->read_if_exists<str_c>(section, "hud", *new_hud);
	}

	if (new_hud != hud_sect)
	{
		SetHudSection(new_hud);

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
	shared_str str;
	if (pSettings->line_exist(m_section_id.c_str(), "parent_section"))
	{
		shared_str parent = pSettings->r_string(m_section_id.c_str(), "parent_section");
		str.printf("%s_%s", parent.c_str(), GetScopeName().c_str());
	}
	else
	{
		str.printf("%s_%s", m_section_id.c_str(), GetScopeName().c_str());
	}
	return str;
}

bool CWeapon::bReloadSectionScope(const char* section)
{
	if (!pSettings->line_exist(section, "scopes"))
		return false;

	if (pSettings->r_string(section, "scopes") == nullptr)
		return false;

	if (xr_strcmp(pSettings->r_string(section, "scopes"), "none") == 0)
		return false;

	return true;
}

bool CWeapon::bLoadAltScopesParams(const char* section)
{
	if (!pSettings->line_exist(section, "scopes"))
		return false;

	if (pSettings->r_string(section, "scopes") == nullptr)
		return false;

	if (xr_strcmp(pSettings->r_string(section, "scopes"), "none") == 0)
		return false;

	if (IsScopeAttachable())
	{
		const char* str = pSettings->r_string(section, "scopes");
		for (int i = 0, count = _GetItemCount(str); i < count; ++i)
		{
			string128 scope_section;
			_GetItem(str, i, scope_section);
			m_scopes.push_back(scope_section);
		}
	}
	else if (IsScopePermanent())
	{
		LoadCurrentScopeParams(section);
	}

	return true;
}

void CWeapon::LoadOriginalScopesParams(const char* section)
{
	if (IsScopeAttachable())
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
	else if (IsScopePermanent())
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
	const shared_str OpticalSection = IsScopePermanent() ? cNameSect() : shared_str(Section);
	const float WeaponAberration = pSettings->read_if_exists<float>(cNameSect(), "scope_abberation", 0.0f);
	ScopeAberration = pSettings->read_if_exists<float>(OpticalSection, "scope_abberation", WeaponAberration);
	const shared_str WeaponDetector = pSettings->read_if_exists<str_c>(cNameSect(), "scope_alive_detector", nullptr);
	const shared_str WeaponNightVision = pSettings->read_if_exists<str_c>(cNameSect(), "scope_nightvision", nullptr);
	const bool HasDynamicZoom = pSettings->read_if_exists<bool>(cNameSect(), "scope_dynamic_zoom", false);
	m_zoom_params.m_sUseBinocularVision = pSettings->read_if_exists<str_c>(Section, "scope_alive_detector", WeaponDetector.c_str());
	m_zoom_params.m_sUseZoomPostprocess = pSettings->read_if_exists<str_c>(Section, "scope_nightvision", WeaponNightVision.c_str());
	m_zoom_params.m_bUseDynamicZoom = pSettings->read_if_exists<bool>(Section, "scope_dynamic_zoom", HasDynamicZoom);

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
	if (IGame_ObjectPool::IsParallelLoad())
	{
		IGame_ObjectPool::RunOnPrimaryThread([this]() { RefreshScopeNightVision(); });
		return;
	}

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
	CDofManager::LoadScope(DofSource, section);
	shared_str scope_tex_name = "none";
	bScopeIsHasTexture = false;
	if (pSettings->line_exist(section, "scope_texture"))
	{
		scope_tex_name = pSettings->r_string(section, "scope_texture");
		if (xr_strcmp(scope_tex_name, "none") != 0)
		{
			bScopeIsHasTexture = true;
		}
	}

	m_zoom_params.m_fScopeZoomFactor = pSettings->r_float(section, "scope_zoom_factor");

	LoadScopeEffects(section);

	if (m_UIScope)
	{
		xr_delete(m_UIScope);
	}

	if (!g_dedicated_server && bScopeIsHasTexture)
	{
		const bool IsDeferred = IGame_ObjectPool::IsParallelLoad();
		IGame_ObjectPool::RunOnPrimaryThread([this, scope_tex_name, IsDeferred]()
		{
			CreateScopeUI(scope_tex_name);
			if (IsDeferred)
			{
				UpdateZoomCrosshairUI();
			}
		});
	}
}

void CWeapon::CreateScopeUI(const shared_str& scope_tex_name)
{
	xr_delete(m_UIScope);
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

		THudCartridges::Update(this, AmmoElapsed.MagazineElapsed, AmmoType.MagazineType);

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

	THudCartridges::Update(this, AmmoElapsed.MagazineElapsed, m_ChamberAmmoType);

	if (TLiteAmmoBones* LiteAmmoBones = GetComponent<TLiteAmmoBones>())
	{
		LiteAmmoBones->UpdateLiteAmmoBones(this, GetCurrentElapsed() + iAmmoChamberElapsed);
	}

	m_pCurrentAmmo = nullptr;

	VERIFY((u32)iAmmoChamberElapsed == m_chamber.size());
}

bool CWeapon::GetScopeBack()
{
	if (bUseAltScope && !IsScopePermanent() && IsScopeAttached())
	{
		return !!pSettings->read_if_exists<bool>(GetNameWithAttachmentScope(), "scope_back", false);
	}

	return !!pSettings->read_if_exists<bool>(IsScopeAttachable() ? GetScopeName() : cNameSect(), "scope_back", false);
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

Fvector CWeapon::ReloadShellBinding::WorldDirection(CWeapon& Weapon, const Fmatrix& Pose, const Fvector& Linear) const
{
	if (Speed && *Speed == 0.f)
	{
		return zero_vel;
	}
	if (!Speed || Direction.square_magnitude() <= EPS_S)
	{
		return Linear.square_magnitude() > EPS_S ? Fvector().normalize_safe(Linear) : Pose.k;
	}
	Fvector Result;
	Weapon.get_ParticlesXFORM().transform_dir(Result, Direction);
	return Result.normalize_safe();
}

void CWeapon::SpawnAnimatedShell(const shared_str& Section, const Fmatrix& Pose, const Fvector& Linear, const Fvector& Angular,
	const ReloadShellBinding* Binding)
{
	if (!Binding || !Binding->Speed)
	{
		SpawnShell(Section, {.Pose = Pose, .LinearVelocity = Fvector().add(Linear, ParentLinearVelocity()),
			.AngularVelocity = Angular});
		return;
	}

	const Fvector Direction = Binding->WorldDirection(*this, Pose, Linear);
	SpawnShell(Section, {.Pose = Pose, .LinearVelocity = ParentLinearVelocity(), .Direction = Direction,
		.Speed = *Binding->Speed, .Dispersion = Binding->Dispersion});
}

shared_str CWeapon::CasingSection(bool Fired)
{
	if (m_ShellMeshes.empty())
	{
		return {};
	}
	const u8 Ammo = Fired && !m_chamber.empty() ? m_chamber.back().m_LocalAmmoType :
		Fired && !m_magazine.empty() ? m_magazine.back().m_LocalAmmoType : GetAmmoType();
	const auto It = m_ShellMeshes.find(Ammo);
	return (It == m_ShellMeshes.end() ? m_ShellMeshes.begin() : It)->second;
}

const CWeapon::ReloadShellBinding* CWeapon::ShotCasing(const attachable_hud_item& Hud, const shared_str& Alias,
	const CMotionDef& Def, float Duration, float& Time) const
{
	for (const auto& Binding : ReloadShellBindings)
	{
		if (Binding.Animation != Alias || Binding.ShellSection.size() || Binding.Speed || Hud.m_model->LL_BoneID(Binding.Bone) == BI_NONE)
		{
			continue;
		}
		for (const auto& Mark : Def.marks)
		{
			if (Mark.name == Binding.Mark && !Mark.is_empty())
			{
				const float Start = Mark.intervals.front().first;
				if (_valid(Start) && Start > 0.f && Start <= Duration)
				{
					Time = Start;
					return &Binding;
				}
			}
		}
	}
	return nullptr;
}

bool CWeapon::ScheduleShotCasing(const shared_str& Section)
{
	auto* Hud = HudItemData();
	if (!Hud || !GetHUDmode() || !m_bStopAtEndAnimIsRunning || !m_current_motion_def || !m_current_motion.size() ||
		!IsShotCasing(*m_current_motion))
	{
		return false;
	}
	float Time = 0.f;
	const auto* Binding = ShotCasing(*Hud, m_current_motion, *m_current_motion_def, (m_dwMotionEndTm - m_dwMotionStartTm) * .001f, Time);
	if (!Binding)
	{
		return false;
	}
	// The next shot may have replaced this clip when the callback runs.
	g_pGameLevel->schedule_callback(this, iCeil(Time * 1000.f),
		[this, Section, Time, Alias = Binding->Animation, Name = Binding->Bone, Variant = m_started_rnd_anim_idx, HudName = HudSection()]()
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

void CWeapon::EjectReloadShells(const motion_marks& Mark, float Time)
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

	const shared_str Casing = CasingSection(false);
	for (const ReloadShellBinding& Binding : ReloadShellBindings)
	{
		if (Binding.Animation != m_current_motion || Binding.Mark != Mark.name)
		{
			continue;
		}

		const shared_str& ShellSection = Binding.ShellSection.size() ? Binding.ShellSection : Casing;
		const u16 Bone = Hud->m_model->LL_BoneID(Binding.Bone);
		if (!ShellSection.size() || Bone == BI_NONE)
		{
			continue;
		}

		Hud->update(false);
		Fmatrix Pose;
		Hud->m_model->LL_GetBoneWorldTransform(Bone, g_player_hud->ToWorld(Hud->m_item_transform), Pose);
		Device.transform_hud2world(Pose);
		// Remove projection scale before extracting the bone rotation.
		Pose.k.normalize_safe();
		Pose.i.crossproduct(Pose.j, Pose.k).normalize_safe();
		Pose.j.crossproduct(Pose.k, Pose.i);

		Fvector Linear = zero_vel, Angular = zero_vel;
		if (!Binding.Speed || (*Binding.Speed > 0.f && Binding.Direction.square_magnitude() == 0.f))
		{
			g_player_hud->ShellMotion(*Hud, Binding.Animation, m_started_rnd_anim_idx, Bone, Time, Linear, Angular, Binding.Speed ? nullptr : &Pose);
		}
		SpawnAnimatedShell(ShellSection, Pose, Linear, Angular, &Binding);
	}
}

void CWeapon::OnMotionMark(u8 state, const motion_marks& mark)
{
	inherited::OnMotionMark(state, mark);

	bool for_grenade = IsGrenadeMode();

	if (state == eReload && !m_bTriStateReload && mark.name == "Left")
	{
		u32 current_configuration = FakeReload();

		if (TAmmoBones* AmmoBones = GetComponent<TAmmoBones>())
		{
			AmmoBones->UpdateAmmoBones(this, current_configuration, GetTargetAmmoType());
		}

		THudCartridges::Update(this, current_configuration, GetTargetAmmoType());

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

bool CWeapon::ScopeFit(CScope* pScope) const
{
	if (!pScope)
	{
		return false;
	}

	for (const shared_str& scope : m_scopes)
	{
		if (scope == pScope->cNameSect() || (pSettings->line_exist(scope, "scope_name") && pSettings->r_string(scope, "scope_name") == pScope->cNameSect()))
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

	return size;
}

bool CWeapon::IsActionProcessing() const
{
	const static bool is_suicide = false;
	return is_suicide;
}

bool CWeapon::IsLensedScopeInstalled() const
{
	const TScopeLensZoom* Lens = ScopeComponent<TScopeLensZoom>();
	return Lens && Lens->need_lens_frame;
}

bool CWeapon::DoesLensFrameAffectSensitivity() const
{
	const TScopeLensZoom* Lens = ScopeComponent<TScopeLensZoom>();
	return !Lens || Lens->AffectsSensitivity;
}

float CWeapon::GetLensFOV() const
{
	const TScopeLensZoom* Lens = ScopeComponent<TScopeLensZoom>();
	return Lens ? Lens->GetFOV() : g_fov;
}

bool CWeapon::CanUseMagnifier() const
{
	if (m_magnifier == nullptr || IsAltZoomed())
	{
		return false;
	}

	const PIItem Sight = ActiveSightAttachment();
	if (Sight == m_magnifier)
	{
		return true;
	}

	const CInventoryItem* Self = this;
	const TScopeLensZoom* Lens = Sight && Sight != Self ? Sight->object().GetComponent<TScopeLensZoom>() : const_cast<CWeapon*>(this)->GetComponent<TScopeLensZoom>();
	return Lens == nullptr || !Lens->need_lens_frame;
}

PIItem CWeapon::ActiveMagnifier() const
{
	const CScope* Magnifier = CanUseMagnifier() ? smart_cast<CScope*>(m_magnifier) : nullptr;
	return Magnifier && Magnifier->MagnifierUp ? m_magnifier : nullptr;
}

float CWeapon::GetLensHudClip() const
{
	const PIItem Magnifier = ActiveMagnifier();
	const PIItem Sight = Magnifier ? Magnifier : ActiveSightAttachment();
	const shared_str Section = Sight ? Sight->object().cNameSect() : cNameSect();
	return pSettings->read_if_exists<float>(Section, "scope_pip_hud_clip", 0.2f);
}

void CWeapon::UpdateZoomCrosshairUI()
{
	const TScopeBrightness* Brightness = ScopeComponent<TScopeBrightness>();
	if (m_UIScope != nullptr && Brightness && m_UIScope->WindowName() == "switchable_zoom_wnd")
	{
		for (int i = 0; i <= Brightness->steps; ++i)
		{
			static shared_str child_name;
			child_name.printf("auto_static_%d", i);
			if (CUIWindow* child = m_UIScope->FindChild(child_name))
			{
				child->Show(i == Brightness->cur_step);
			}
		}
	}
}

void CWeapon::MakeWeaponKick(Fvector& pos, Fvector& dir)
{
	CCartridge c;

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

	THudCartridges::Update(this, AmmoElapsed.MagazineElapsed, GetTargetAmmoType());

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

#include "ai/stalker/ai_stalker.h"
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

static bool is_visible_by_thermovisor(const CObject* pointer)
{
	auto mut = const_cast<CObject*>(pointer);
	if (smart_cast<CAI_Crow*>(mut))
	{
		return true;
	}

	if (smart_cast<CAI_Bloodsucker*>(mut))
	{
		return false;
	}

	return ((pointer != nullptr) ? (bool)(mut->cast_entity_alive()) : false);
}

bool CWeapon::IsAutoAimHaveTarget()
{
	Fvector pos = get_LastFP(), dir = get_LastFD();

	collide::rq_result rqr;

	bool is_aim_exist = Level().ObjectSpace.RayPick(pos, dir, 1000.0f, collide::rq_target::rqtObject, rqr, H_Parent());

	if (m_bAutoAimOnlyAlive && (!rqr.valid() || !is_visible_by_thermovisor(rqr.GetDynamic())))
	{
		is_aim_exist = false;
	}

	CEntityAlive* entity_alive = rqr.valid() && !rqr.IsStatic() ? const_cast<CObject*>(rqr.GetDynamic())->cast_entity_alive() : nullptr;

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
	return m_bAllowSafemode && !IsZoomed() && (state == eIdle || !IsPending() || state == eSafemodeSwitch || state == eSwitchMode);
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

		PlaySafemodeFeedback(false);
	}
}

void CWeapon::ToggleSafemode(CActor* pActor)
{
	if (!pActor->IsSafemode() && g_player_hud != nullptr && HudItemData() != nullptr && HudItemData() == g_player_hud->attached_item(0))
	{
		g_player_hud->CutSprintEnd();
	}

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

		PlaySafemodeFeedback(!cur_status);

		pActor->SetSafemodeStatus(!cur_status);
	}
}

void CWeapon::OnSprintToSafemode()
{
	CActor* pActor = H_Parent() != nullptr ? H_Parent()->cast_actor() : nullptr;
	attachable_hud_item* hi = HudItemData();
	if (pActor == nullptr || hi == nullptr || Safemode.TogglePending || !pActor->IsSafemode())
	{
		return;
	}

	if (IsBlendAnmActive(m_sSafemodeBlendParams[0].camera_name) || IsBlendAnmActive(m_sSafemodeBlendParams[1].camera_name))
	{
		return;
	}

	if (m_sSafemodeBlendParams[0].has_motion && m_sSafemodeBlendParams[1].has_motion && m_sSafemodeBlendParams[2].has_motion)
	{
		PlayBlendAnm(m_sSafemodeBlendParams[0].camera_name, m_sSafemodeBlendParams[0].speed_power.x, m_sSafemodeBlendParams[0].speed_power.y,
			m_sSafemodeBlendParams[0].blend_params, false, true, true, 2, 0, script_layer::EBlendLayers::eSafemodeIn);
	}
}

bool CWeapon::SprintEndsInSafemode() const
{
	CObject* parent = const_cast<CObject*>(H_Parent());
	const CActor* pActor = parent != nullptr ? parent->cast_actor() : nullptr;
	return pActor != nullptr && pActor->IsSafemode() != Safemode.TogglePending;
}

bool CWeapon::SafemodeFeedbackDeferred()
{
	CActor* pActor = H_Parent() != nullptr ? H_Parent()->cast_actor() : nullptr;
	return pActor != nullptr && SprintLayered() && (pActor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal) & ACTOR_DEFS::EMoveCommand::mcSprint) != 0;
}

void CWeapon::PlaySafemodeFeedback(bool entering)
{
	if (SafemodeFeedbackDeferred())
	{
		if (!Safemode.FeedbackPending)
		{
			Safemode.FeedbackPending = true;
			Safemode.FeedbackFrom = !entering;
		}

		return;
	}

	Safemode.FeedbackPending = false;

	if (m_eSoundsFlags2.test(ESoundsFlags2::sf_safemode_in_out))
	{
		PlaySound(entering ? "sndSafemodeIn" : "sndSafemodeOut", get_LastFP());
	}

	if (m_safemode_cams[0].size() > 0 && m_safemode_cams[1].size() > 0)
	{
		StartCamEffector(m_safemode_cams[entering ? 0 : 1]);
	}
}

void CWeapon::UpdateSafemodeFeedback(CActor* pActor)
{
	if (GetState() == eHiding || GetState() == eHidden)
	{
		Safemode.TogglePending = false;
	}

	if (Safemode.TogglePending && !SafemodeFeedbackDeferred())
	{
		Safemode.TogglePending = false;
		if (AllowSafemode())
		{
			ToggleSafemode(pActor);
		}
	}

	if (!Safemode.FeedbackPending || SafemodeFeedbackDeferred())
	{
		return;
	}

	Safemode.FeedbackPending = false;
	if (pActor->IsSafemode() != Safemode.FeedbackFrom)
	{
		PlaySafemodeFeedback(pActor->IsSafemode());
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
