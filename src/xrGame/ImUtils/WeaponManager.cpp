#include "StdAfx.h"
#include "../Actor.h"
#include "../Inventory.h"
#include "../inventory_item.h"
#include "../Weapon.h"
#include "../ui/UIInventoryUtilities.h"
#include "ImUtils.h"
#include "../WeaponKnife.h"
#include "../game_news.h"

enum
{
	inv_cost = 0,
	ammo_mag_size,
	inv_weight,
	fire_distance,
	bullet_speed,
	rpm,
	hit_impulse,
	upgrade_disp_base,
	upgrade_disp_vel_factor,
	upgrade_disp_accel_factor,
	upgrade_disp_crouch,
	upgrade_disp_crouch_no_acc,
	fire_dispersion_condition_factor,
	fire_dispersion_base,
	control_inertion_factor,
	crosshair_inertion,
	hit_power,
	hit_power_critical,
	inv_grid_x,
	inv_grid_y,
	inv_grid_width,
	inv_grid_height,
	scope_x,
	scope_y,
	silencer_x,
	silencer_y,
	glauncher_x,
	glauncher_y,

	hit_impulse_2,
	hit_power_2,
	hit_power_critical_2,
	splash1_direction,
	splash2_direction,
	splash1_dist,
	splash2_dist,
	splash1_radius,
	splash2_radius,
	splash1_hits_count,
	splash1_pervictim_hcount,
	splash2_hits_count,
	splash_hit_divide_factor,

	max_count
};

struct WeaponIcon
{
	float inv_scale{};
	u32 inv_grid_x{};
	u32 inv_grid_y{};
	u32 inv_grid_width{};
	u32 inv_grid_height{};
	const char* p_section_name{};
	shared_str ui_icon_name{};
	IRender_interface::SurfaceParams ui_icons;
};

struct
{
	bool init{};

	bool can_show[max_count]{};

	bool modal_icon_selection_window{};

	ALife::_OBJECT_ID weapon_id{ ALife::INVALID_OBJECT_ID };

	int inv_cost{};
	int cfg_inv_cost{};

	int ammo_mag_size{};
	int cfg_ammo_mag_size{};

	float inv_weight{};
	float cfg_inv_weight{};

	float fire_distance{};
	float cfg_fire_distance{};

	float bullet_speed{};
	float cfg_bullet_speed{};

	float rpm{};
	float cfg_rpm{};

	float hit_impulse{};
	float cfg_hit_impulse{};

	float upgrade_disp_base{};
	float cfg_upgrade_disp_base{};

	float upgrade_disp_vel_factor{};
	float cfg_upgrade_disp_vel_factor{};

	float upgrade_disp_accel_factor{};
	float cfg_upgrade_disp_accel_factor{};

	float upgrade_disp_crouch{};
	float cfg_upgrade_disp_crouch{};

	float upgrade_disp_crouch_no_acc{};
	float cfg_upgrade_disp_crouch_no_acc{};

	float fire_dispersion_condition_factor{};
	float cfg_fire_dispersion_condition_factor{};

	float fire_dispersion_base{};
	float cfg_fire_dispersion_base{};

	float control_inertion_factor{};
	float cfg_control_inertion_factor{};

	float crosshair_inertion{};
	float cfg_crosshair_inertion{};

	float inv_scale {};
	float cfg_inv_scale {};

	int inv_grid_width{};
	u32 cfg_inv_grid_width{};

	int inv_grid_height{};
	u32 cfg_inv_grid_height{};

	int inv_grid_x{};
	u32 cfg_inv_grid_x{};

	int inv_grid_y{};
	u32 cfg_inv_grid_y{};

	int scope_x{};
	int cfg_scope_x{};

	int scope_y{};
	int cfg_scope_y{};

	int silencer_x{};
	int cfg_silencer_x{};

	int silencer_y{};
	int cfg_silencer_y{};

	int glauncher_x{};
	int cfg_glauncher_x{};

	int glauncher_y{};
	int cfg_glauncher_y{};

	Fvector4 hit_power;
	Fvector4 cfg_hit_power;

	Fvector4 hit_power_critical;
	Fvector4 cfg_hit_power_critical;

	float hit_impulse_2{};
	float cfg_hit_impulse_2{};

	Fvector4 hit_power_2;
	Fvector4 cfg_hit_power_2;

	Fvector4 hit_power_critical_2;
	Fvector4 cfg_hit_power_critical_2;

	Fvector3 splash1_direction;
	Fvector3 cfg_splash1_direction;

	Fvector3 splash2_direction;
	Fvector3 cfg_splash2_direction;

	float splash1_dist{};
	float cfg_splash1_dist{};

	float splash2_dist{};
	float cfg_splash2_dist{};

	float splash1_radius{};
	float cfg_splash1_radius{};

	float splash2_radius{};
	float cfg_splash2_radius{};

	int splash1_hits_count{};
	u32 cfg_splash1_hits_count{};

	int splash1_pervictim_hcount{};
	u32 cfg_splash1_pervictim_hcount{};

	int splash2_hits_count{};
	u32 cfg_splash2_hits_count{};

	float splash_hit_divide_factor{};
	float cfg_splash_hit_divide_factor{};

	IRender_interface::SurfaceParams ui_icons;
	shared_str ui_icon_name{};
	shared_str cfg_ui_icon_name{};

	// id for string table
	string128 inv_name{};
	// id for string table
	string128 inv_short_name{};

	xr_vector<WeaponIcon> icons{};
	void Reset()
	{
		for (int i = 0; i < max_count; i++)
		{
			can_show[i] = false;
		}
	}
}
imgui_weapon_manager;


struct SRecoilParam
{
	const char* Key;
	float CameraRecoil::* Value;
	float Min;
	float Max;
	bool Angle;
};

struct SPatternParam
{
	const char* Key;
	float CameraRecoil::PatternParams::* Value;
	float Min;
	float Max;
};

struct SPatternFlag
{
	const char* Key;
	bool CameraRecoil::PatternParams::* Value;
};

static const SRecoilParam RecoilParams[] =
{
	{ "cam_relax_speed", &CameraRecoil::RelaxSpeed, 0.001f, 360.0f, true },
	{ "cam_relax_speed_ai", &CameraRecoil::RelaxSpeed_AI, 0.001f, 360.0f, true },
	{ "cam_dispersion", &CameraRecoil::Dispersion, 0.0f, 10.0f, true },
	{ "cam_dispersion_inc", &CameraRecoil::DispersionInc, 0.0f, 10.0f, true },
	{ "cam_dispersion_frac", &CameraRecoil::DispersionFrac, 0.0f, 1.0f, false },
	{ "cam_max_angle", &CameraRecoil::MaxAngleVert, 0.001f, 90.0f, true },
	{ "cam_max_angle_horz", &CameraRecoil::MaxAngleHorz, 0.001f, 90.0f, true },
	{ "cam_step_angle_horz", &CameraRecoil::StepAngleHorz, -10.0f, 10.0f, true },
};

static const SPatternParam PatternParams[] =
{
	{ "pattern_factor", &CameraRecoil::PatternParams::Factor, 0.0f, 1.0f },
	{ "pattern_factor_agility", &CameraRecoil::PatternParams::FactorAgility, 0.0f, 10.0f },
	{ "pattern_factor_agility_vel", &CameraRecoil::PatternParams::FactorAgilityVel, 0.0f, 10.0f },
	{ "pattern_factor_agility_accel", &CameraRecoil::PatternParams::FactorAgilityAccel, 0.0f, 10.0f },
	{ "pattern_factor_agility_crouch", &CameraRecoil::PatternParams::FactorAgilityCrouch, 0.0f, 10.0f },
	{ "pattern_factor_agility_crouch_no_acc", &CameraRecoil::PatternParams::FactorAgilityCrouchNoAcc, 0.0f, 10.0f },
	{ "pattern_stiffness", &CameraRecoil::PatternParams::Stiffness, 0.0f, 5000.0f },
	{ "pattern_damping", &CameraRecoil::PatternParams::Damping, 0.0f, 500.0f },
	{ "pattern_impulse", &CameraRecoil::PatternParams::Impulse, 0.0f, 500.0f },
	{ "pattern_return_speed", &CameraRecoil::PatternParams::ReturnSpeed, 0.0f, 100.0f },
};

static const SPatternFlag PatternFlags[] =
{
	{ "pattern_loop", &CameraRecoil::PatternParams::Loop },
	{ "pattern_return_enable", &CameraRecoil::PatternParams::ReturnEnable },
	{ "pattern_random_enable", &CameraRecoil::PatternParams::RandomOffsetEnable },
};

static void WeaponManagerSave(CInventoryItem* pItem)
{
	string_path FileName = {};
	FS.update_path(FileName, "$app_data_root$", "weapon_manager\\saved.ltx");
	CInifile File(FileName, false, true, true);
	File.set_override_names(true);

	const auto& Manager = imgui_weapon_manager;
	const char* Section = pItem->m_section_id.c_str();
	CShootingObject* pSO = smart_cast<CShootingObject*>(pItem);
	CWeapon* pWeapon = smart_cast<CWeapon*>(pItem);
	CWeaponKnife* pKnife = smart_cast<CWeaponKnife*>(pItem);

	if (Manager.can_show[inv_cost])
	{
		File.w_s32(Section, "cost", Manager.inv_cost);
	}

	if (Manager.can_show[inv_weight])
	{
		File.w_float(Section, "inv_weight", Manager.inv_weight);
	}

	if (Manager.can_show[control_inertion_factor])
	{
		File.w_float(Section, "control_inertion_factor", Manager.control_inertion_factor);
	}

	if (Manager.can_show[inv_grid_x] && Manager.can_show[inv_grid_y] && Manager.can_show[inv_grid_width] && Manager.can_show[inv_grid_height])
	{
		File.w_s32(Section, "inv_grid_x", Manager.inv_grid_x);
		File.w_s32(Section, "inv_grid_y", Manager.inv_grid_y);
		File.w_s32(Section, "inv_grid_width", Manager.inv_grid_width);
		File.w_s32(Section, "inv_grid_height", Manager.inv_grid_height);
	}

	File.w_float(Section, "inv_scale", Manager.inv_scale);
	File.w_string(Section, "icons_texture", Manager.ui_icon_name.c_str());

	if (pSO)
	{
		if (Manager.can_show[hit_impulse])
		{
			File.w_float(Section, "hit_impulse", Manager.hit_impulse);
		}

		if (Manager.can_show[hit_power])
		{
			File.w_fvector4(Section, "hit_power", Manager.hit_power);
		}

		if (Manager.can_show[hit_power_critical])
		{
			File.w_fvector4(Section, "hit_power_critical", Manager.hit_power_critical);
		}
	}

	if (pKnife)
	{
		if (Manager.can_show[hit_impulse_2])
		{
			File.w_float(Section, "hit_impulse_2", Manager.hit_impulse_2);
		}

		if (Manager.can_show[hit_power_2])
		{
			File.w_fvector4(Section, "hit_power_2", Manager.hit_power_2);
		}

		if (Manager.can_show[hit_power_critical_2])
		{
			File.w_fvector4(Section, "hit_power_critical_2", Manager.hit_power_critical_2);
		}

		if (Manager.can_show[splash1_direction])
		{
			File.w_fvector3(Section, "splash1_direction", Manager.splash1_direction);
		}

		if (Manager.can_show[splash2_direction])
		{
			File.w_fvector3(Section, "splash2_direction", Manager.splash2_direction);
		}

		if (Manager.can_show[splash1_dist])
		{
			File.w_float(Section, "spash1_dist", Manager.splash1_dist);
		}

		if (Manager.can_show[splash2_dist])
		{
			File.w_float(Section, "spash2_dist", Manager.splash2_dist);
		}

		if (Manager.can_show[splash1_radius])
		{
			File.w_float(Section, "spash1_radius", Manager.splash1_radius);
		}

		if (Manager.can_show[splash2_radius])
		{
			File.w_float(Section, "spash2_radius", Manager.splash2_radius);
		}

		if (Manager.can_show[splash1_hits_count])
		{
			File.w_s32(Section, "splash1_hits_count", Manager.splash1_hits_count);
		}

		if (Manager.can_show[splash1_pervictim_hcount])
		{
			File.w_s32(Section, "splash1_pervictim_hcount", Manager.splash1_pervictim_hcount);
		}

		if (Manager.can_show[splash2_hits_count])
		{
			File.w_s32(Section, "splash2_hits_count", Manager.splash2_hits_count);
		}

		if (Manager.can_show[splash_hit_divide_factor])
		{
			File.w_float(Section, "splash_hit_divide_factor", Manager.splash_hit_divide_factor);
		}
	}
	else if (pWeapon)
	{
		if (Manager.can_show[fire_distance])
		{
			File.w_float(Section, "fire_distance", Manager.fire_distance);
		}

		if (Manager.can_show[bullet_speed])
		{
			File.w_float(Section, "bullet_speed", Manager.bullet_speed);
		}

		if (Manager.can_show[rpm])
		{
			File.w_float(Section, "rpm", Manager.rpm / pSettings->read_if_exists<float>(Section, "rpm_mult", 1.0f));
		}

		if (Manager.can_show[fire_dispersion_base])
		{
			File.w_float(Section, "fire_dispersion_base", Manager.fire_dispersion_base / pSettings->read_if_exists<float>(Section, "fire_dispersion_base_mult", 1.0f));
		}

		if (Manager.can_show[ammo_mag_size])
		{
			File.w_s32(Section, "ammo_mag_size", Manager.ammo_mag_size);
		}

		if (Manager.can_show[crosshair_inertion])
		{
			File.w_float(Section, "crosshair_inertion", Manager.crosshair_inertion);
		}

		if (Manager.can_show[upgrade_disp_base])
		{
			File.w_float(Section, "PDM_disp_base", Manager.upgrade_disp_base);
		}

		if (Manager.can_show[upgrade_disp_vel_factor])
		{
			File.w_float(Section, "PDM_disp_vel_factor", Manager.upgrade_disp_vel_factor);
		}

		if (Manager.can_show[upgrade_disp_accel_factor])
		{
			File.w_float(Section, "PDM_disp_accel_factor", Manager.upgrade_disp_accel_factor);
		}

		if (Manager.can_show[upgrade_disp_crouch])
		{
			File.w_float(Section, "PDM_disp_crouch", Manager.upgrade_disp_crouch);
		}

		if (Manager.can_show[upgrade_disp_crouch_no_acc])
		{
			File.w_float(Section, "PDM_disp_crouch_no_acc", Manager.upgrade_disp_crouch_no_acc);
		}

		if (Manager.can_show[fire_dispersion_condition_factor])
		{
			File.w_float(Section, "fire_dispersion_condition_factor", Manager.fire_dispersion_condition_factor);
		}

		File.w_s32(Section, "scope_x", s32(Manager.scope_x / pItem->ScaleIcon));
		File.w_s32(Section, "scope_y", s32(Manager.scope_y / pItem->ScaleIcon));
		File.w_s32(Section, "silencer_x", s32(Manager.silencer_x / pItem->ScaleIcon));
		File.w_s32(Section, "silencer_y", s32(Manager.silencer_y / pItem->ScaleIcon));
		File.w_s32(Section, "grenade_launcher_x", Manager.glauncher_x);
		File.w_s32(Section, "grenade_launcher_y", Manager.glauncher_y);

		const CameraRecoil& Recoil = pWeapon->getCameraRecoil();
		const CameraRecoil& ZoomRecoil = pWeapon->getCameraZoomRecoil();

		for (const SRecoilParam& Param : RecoilParams)
		{
			File.w_float(Section, Param.Key, Param.Angle ? rad2deg(Recoil.*Param.Value) : Recoil.*Param.Value);

			string128 ZoomKey;
			xr_sprintf(ZoomKey, "zoom_%s", Param.Key);
			if (pSettings->line_exist(Section, ZoomKey))
			{
				File.w_float(Section, ZoomKey, Param.Angle ? rad2deg(ZoomRecoil.*Param.Value) : ZoomRecoil.*Param.Value);
			}
		}

		if (Recoil.LegacyRecoil)
		{
			File.w_float(Section, "cam_dispertion_frac", Recoil.DispersionFrac);
		}

		File.w_u8(Section, "cam_return", Recoil.ReturnMode);

		auto WritePattern = [&File, Section](const char* Prefix, const CameraRecoil::PatternParams& Pattern)
		{
			string128 Key;
			for (const SPatternParam& Param : PatternParams)
			{
				xr_sprintf(Key, "%s%s", Prefix, Param.Key);
				File.w_float(Section, Key, Pattern.*Param.Value);
			}

			for (const SPatternFlag& Flag : PatternFlags)
			{
				xr_sprintf(Key, "%s%s", Prefix, Flag.Key);
				File.w_bool(Section, Key, Pattern.*Flag.Value);
			}

			if (Pattern.RandomOffsetEnable)
			{
				xr_sprintf(Key, "%spattern_random_x", Prefix);
				File.w_fvector2(Section, Key, Pattern.RandomOffsetX);
				xr_sprintf(Key, "%spattern_random_y", Prefix);
				File.w_fvector2(Section, Key, Pattern.RandomOffsetY);
			}
		};

		WritePattern("", Recoil.Pattern);
		WritePattern("zoom_", ZoomRecoil.Pattern);
	}

	GAME_NEWS_DATA NewsData;
	NewsData.m_type = GAME_NEWS_DATA::ENewsKind::eNews;
	NewsData.news_caption = "Saved result to:";
	NewsData.news_text = FileName;
	NewsData.show_time = 5000;
	NewsData.texture_name = "ui_iconsTotal_bar_darklab_documents2";
	Actor()->AddGameNews(NewsData);
}

void RenderWeaponManagerWindow()
{
	if (!Engine.External.EditorStates[static_cast<u8>(EditorUI::Game_WeaponManager)])
	{
		return;
	}

	if (!g_pGameLevel)
		return;

	if (!ai().get_alife())
		return;

	auto draw_item = [](CInventoryItem* pItem) {
		if (pItem)
		{
			CShootingObject* pSO = dynamic_cast<CShootingObject*>(pItem);
			CWeapon* pWeapon = pItem->cast_weapon();
			CWeaponKnife* pKnife = pItem->cast_weapon_knife();

			if (imgui_weapon_manager.weapon_id != pItem->object_id())
				imgui_weapon_manager.init = false;

			if (!imgui_weapon_manager.init)
			{
				// clear bool flags that line_exist checking for correct init/uninit cycle
				imgui_weapon_manager.Reset();
				imgui_weapon_manager.cfg_ui_icon_name = pSettings->read_if_exists<str_c>(pItem->m_section_id, "icons_texture", "ui\\ui_icon_equipment");
				imgui_weapon_manager.ui_icon_name = pItem->IconsTexture.size() ? pItem->IconsTexture : imgui_weapon_manager.cfg_ui_icon_name;
				imgui_weapon_manager.ui_icons = Render->getSurface(imgui_weapon_manager.ui_icon_name.c_str());

				imgui_weapon_manager.weapon_id = pItem->object_id();

				imgui_weapon_manager.inv_cost = pItem->Cost();
				imgui_weapon_manager.inv_weight = pItem->Weight();
				imgui_weapon_manager.control_inertion_factor = pItem->GetControlInertionFactor();
				imgui_weapon_manager.inv_scale = pItem->ScaleIcon;
				imgui_weapon_manager.inv_grid_x = pItem->GetInvGridRect().x1;
				imgui_weapon_manager.inv_grid_y = pItem->GetInvGridRect().y1;
				imgui_weapon_manager.inv_grid_width = pItem->GetInvGridRect().x2;
				imgui_weapon_manager.inv_grid_height = pItem->GetInvGridRect().y2;

				if (pSO)
				{
					imgui_weapon_manager.hit_impulse = pSO->getHitImpulse();
					imgui_weapon_manager.hit_power = pSO->getHitPower();
					imgui_weapon_manager.hit_power_critical = pSO->getHitPowerCritical();
				}
				if (pKnife)
				{
					imgui_weapon_manager.splash1_direction = pKnife->GetHit1SplashDir();
					imgui_weapon_manager.splash2_direction = pKnife->GetHit2SplashDir();
					imgui_weapon_manager.splash1_dist = pKnife->GetHit1Dist();
					imgui_weapon_manager.splash2_dist = pKnife->GetHit2Dist();
					imgui_weapon_manager.splash1_radius = pKnife->GetHit1SplashRadius();
					imgui_weapon_manager.splash2_radius = pKnife->GetHit2SplashRadius();
					imgui_weapon_manager.splash1_hits_count = pKnife->GetSplash1HitsCount();
					imgui_weapon_manager.splash1_pervictim_hcount = pKnife->GetSplash1PerVictimsHCount();
					imgui_weapon_manager.splash2_hits_count = pKnife->GetSplash2HitsCount();
					imgui_weapon_manager.splash_hit_divide_factor = pKnife->GetNextHitDivideFactor();
				}
				if (pSO && !pKnife)
				{
					imgui_weapon_manager.fire_distance = pSO->getFireDistance();
					imgui_weapon_manager.bullet_speed = pSO->getStartBulletSpeed();
					imgui_weapon_manager.rpm = 60.0f / pSO->getRPM();
					imgui_weapon_manager.fire_dispersion_base = rad2deg(pSO->getFireDispersionBase());
				}

				if (pWeapon && !pKnife)
				{
					imgui_weapon_manager.ammo_mag_size = pWeapon->GetAmmoMagSize();
					imgui_weapon_manager.crosshair_inertion = pWeapon->GetCrosshairInertion();
					imgui_weapon_manager.upgrade_disp_base = pWeapon->Get_PDM_Base();
					imgui_weapon_manager.upgrade_disp_vel_factor = pWeapon->Get_PDM_Vel_F();
					imgui_weapon_manager.upgrade_disp_accel_factor = pWeapon->Get_PDM_Accel_F();
					imgui_weapon_manager.upgrade_disp_crouch = pWeapon->Get_PDM_Crouch();
					imgui_weapon_manager.upgrade_disp_crouch_no_acc = pWeapon->Get_PDM_Crouch_NA();
					imgui_weapon_manager.fire_dispersion_condition_factor = pWeapon->getFireDispersionConditionFactor();
					imgui_weapon_manager.scope_x = pWeapon->GetScopeX();
					imgui_weapon_manager.scope_y = pWeapon->GetScopeY();
					imgui_weapon_manager.silencer_x = pWeapon->GetSilencerX();
					imgui_weapon_manager.silencer_y = pWeapon->GetSilencerY();
					imgui_weapon_manager.glauncher_x = pWeapon->GetGrenadeLauncherX();
					imgui_weapon_manager.glauncher_y = pWeapon->GetGrenadeLauncherY();
				}

				if (imgui_weapon_manager.icons.empty())
				{
					for (CInifile::Sect& Section : pSettings->sections())
					{
						if (!Section.line_exist("inv_grid_x") || !Section.line_exist("inv_grid_y") || !Section.line_exist("inv_grid_width") || !Section.line_exist("inv_grid_height"))
						{
							continue;
						}

						const char* name = Section.Name.c_str();
						WeaponIcon& icon = imgui_weapon_manager.icons.emplace_back();
						icon.inv_scale = pSettings->read_if_exists<float>(name, "inv_scale", 1.0f);
						icon.inv_grid_x = pSettings->r_u32(name, "inv_grid_x");
						icon.inv_grid_y = pSettings->r_u32(name, "inv_grid_y");
						icon.inv_grid_width = pSettings->r_u32(name, "inv_grid_width");
						icon.inv_grid_height = pSettings->r_u32(name, "inv_grid_height");
						icon.p_section_name = name;
						icon.ui_icon_name = pSettings->read_if_exists<str_c>(name, "icons_texture", "ui\\ui_icon_equipment");
						icon.ui_icons = Render->getSurface(icon.ui_icon_name.c_str());
					}
				}

				// defaults
				if (pSettings)
				{
					if (pSettings->section_exist(pItem->m_section_id.c_str()))
					{
						const char* pSectionName = pItem->m_section_id.c_str();

						if (pSettings->line_exist(pSectionName, "cost"))
						{
							imgui_weapon_manager.can_show[inv_cost] = true;
							imgui_weapon_manager.cfg_inv_cost = pSettings->r_u32(pSectionName, "cost");
						}

						if (pSettings->line_exist(pSectionName, "inv_weight"))
						{
							imgui_weapon_manager.can_show[inv_weight] = true;
							imgui_weapon_manager.cfg_inv_weight = pSettings->r_float(pSectionName, "inv_weight");
						}

						if (pSettings->line_exist(pSectionName, "fire_distance"))
						{
							imgui_weapon_manager.can_show[fire_distance] = true;
							imgui_weapon_manager.cfg_fire_distance = pSettings->r_float(pSectionName, "fire_distance");
						}

						if (pSettings->line_exist(pSectionName, "bullet_speed"))
						{
							imgui_weapon_manager.can_show[bullet_speed] = true;
							imgui_weapon_manager.cfg_bullet_speed = pSettings->r_float(pSectionName, "bullet_speed");
						}

						if (pSettings->line_exist(pSectionName, "rpm"))
						{
							imgui_weapon_manager.can_show[rpm] = true;
							imgui_weapon_manager.cfg_rpm = pSettings->r_float(pSectionName, "rpm") * pSettings->read_if_exists<float>(pSectionName, "rpm_mult", 1.0f);
						}

						if (pSettings->line_exist(pSectionName, "hit_impulse"))
						{
							imgui_weapon_manager.can_show[hit_impulse] = true;
							imgui_weapon_manager.cfg_hit_impulse = pSettings->r_float(pSectionName, "hit_impulse");
						}

						if (pSettings->line_exist(pSectionName, "hit_power"))
						{
							imgui_weapon_manager.can_show[hit_power] = true;
							imgui_weapon_manager.cfg_hit_power = pSettings->r_fvector4(pSectionName, "hit_power");
						}

						if (pSettings->line_exist(pSectionName, "hit_power_critical"))
						{
							imgui_weapon_manager.can_show[hit_power_critical] = true;
							imgui_weapon_manager.cfg_hit_power_critical = pSettings->r_fvector4(pSectionName, "hit_power_critical");
						}
						
						if (pSettings->line_exist(pSectionName, "hit_impulse_2"))
						{
							imgui_weapon_manager.can_show[hit_impulse_2] = true;
							imgui_weapon_manager.cfg_hit_impulse_2 = pSettings->r_float(pSectionName, "hit_impulse_2");
						}

						if (pSettings->line_exist(pSectionName, "hit_power_2"))
						{
							imgui_weapon_manager.can_show[hit_power_2] = true;
							imgui_weapon_manager.cfg_hit_power_2 = pSettings->r_fvector4(pSectionName, "hit_power_2");
						}

						if (pSettings->line_exist(pSectionName, "hit_power_critical_2"))
						{
							imgui_weapon_manager.can_show[hit_power_critical_2] = true;
							imgui_weapon_manager.cfg_hit_power_critical_2 = pSettings->r_fvector4(pSectionName, "hit_power_critical_2");
						}

						if (pSettings->line_exist(pSectionName, "splash1_direction"))
						{
							imgui_weapon_manager.can_show[splash1_direction] = true;
							imgui_weapon_manager.cfg_splash1_direction = pSettings->r_fvector3(pSectionName, "splash1_direction");
						}

						if (pSettings->line_exist(pSectionName, "splash2_direction"))
						{
							imgui_weapon_manager.can_show[splash2_direction] = true;
							imgui_weapon_manager.cfg_splash2_direction = pSettings->r_fvector3(pSectionName, "splash2_direction");
						}

						// DO NOT FIX TYPOS!!!!!! THOSE ARE INTENTIONAL
						if (pSettings->line_exist(pSectionName, "spash1_dist"))
						{
							imgui_weapon_manager.can_show[splash1_dist] = true;
							imgui_weapon_manager.cfg_splash1_dist = pSettings->r_float(pSectionName, "spash1_dist");
						}

						if (pSettings->line_exist(pSectionName, "spash2_dist"))
						{
							imgui_weapon_manager.can_show[splash2_dist] = true;
							imgui_weapon_manager.cfg_splash2_dist = pSettings->r_float(pSectionName, "spash2_dist");
						}

						if (pSettings->line_exist(pSectionName, "spash1_radius"))
						{
							imgui_weapon_manager.can_show[splash1_radius] = true;
							imgui_weapon_manager.cfg_splash1_radius = pSettings->r_float(pSectionName, "spash1_radius");
						}

						if (pSettings->line_exist(pSectionName, "spash2_radius"))
						{
							imgui_weapon_manager.can_show[splash2_radius] = true;
							imgui_weapon_manager.cfg_splash2_radius = pSettings->r_float(pSectionName, "spash2_radius");
						}

						if (pSettings->line_exist(pSectionName, "splash1_hits_count"))
						{
							imgui_weapon_manager.can_show[splash1_hits_count] = true;
							imgui_weapon_manager.cfg_splash1_hits_count = pSettings->r_u32(pSectionName, "splash1_hits_count");
						}

						if (pSettings->line_exist(pSectionName, "splash1_pervictim_hcount"))
						{
							imgui_weapon_manager.can_show[splash1_pervictim_hcount] = true;
							imgui_weapon_manager.cfg_splash1_pervictim_hcount = pSettings->r_u32(pSectionName, "splash1_pervictim_hcount");
						}

						if (pSettings->line_exist(pSectionName, "splash2_hits_count"))
						{
							imgui_weapon_manager.can_show[splash2_hits_count] = true;
							imgui_weapon_manager.cfg_splash2_hits_count = pSettings->r_u32(pSectionName, "splash2_hits_count");
						}

						if (pSettings->line_exist(pSectionName, "splash_hit_divide_factor"))
						{
							imgui_weapon_manager.can_show[splash_hit_divide_factor] = true;
							imgui_weapon_manager.cfg_splash_hit_divide_factor = pSettings->r_float(pSectionName, "splash_hit_divide_factor");
						}

						if (pSettings->line_exist(pSectionName, "ammo_mag_size"))
						{
							imgui_weapon_manager.can_show[ammo_mag_size] = true;
							imgui_weapon_manager.cfg_ammo_mag_size = pSettings->r_u32(pSectionName, "ammo_mag_size");
						}

						if (pSettings->line_exist(pSectionName, "PDM_disp_accel_factor"))
						{
							imgui_weapon_manager.can_show[upgrade_disp_accel_factor] = true;
							imgui_weapon_manager.cfg_upgrade_disp_accel_factor = pSettings->r_float(pSectionName, "PDM_disp_accel_factor");
						}

						if (pSettings->line_exist(pSectionName, "PDM_disp_base"))
						{
							imgui_weapon_manager.can_show[upgrade_disp_base] = true;
							imgui_weapon_manager.cfg_upgrade_disp_base = pSettings->r_float(pSectionName, "PDM_disp_base");
						}

						if (pSettings->line_exist(pSectionName, "PDM_disp_crouch"))
						{
							imgui_weapon_manager.can_show[upgrade_disp_crouch] = true;
							imgui_weapon_manager.cfg_upgrade_disp_crouch = pSettings->r_float(pSectionName, "PDM_disp_crouch");
						}

						if (pSettings->line_exist(pSectionName, "PDM_disp_crouch_no_acc"))
						{
							imgui_weapon_manager.can_show[upgrade_disp_crouch_no_acc] = true;
							imgui_weapon_manager.cfg_upgrade_disp_crouch_no_acc = pSettings->r_float(pSectionName, "PDM_disp_crouch_no_acc");
						}

						if (pSettings->line_exist(pSectionName, "PDM_disp_vel_factor"))
						{
							imgui_weapon_manager.can_show[upgrade_disp_vel_factor] = true;
							imgui_weapon_manager.cfg_upgrade_disp_vel_factor = pSettings->r_float(pSectionName, "PDM_disp_vel_factor");
						}

						if (pSettings->line_exist(pSectionName, "fire_dispersion_base"))
						{
							imgui_weapon_manager.can_show[fire_dispersion_base] = true;
							imgui_weapon_manager.cfg_fire_dispersion_base = pSettings->r_float(pSectionName, "fire_dispersion_base") * pSettings->read_if_exists<float>(pSectionName, "fire_dispersion_base_mult", 1.0f);
						}

						if (pSettings->line_exist(pSectionName, "control_inertion_factor"))
						{
							imgui_weapon_manager.can_show[control_inertion_factor] = true;
							imgui_weapon_manager.cfg_control_inertion_factor = pSettings->r_float(pSectionName, "control_inertion_factor");
						}

						if (pSettings->line_exist(pSectionName, "crosshair_inertion"))
						{
							imgui_weapon_manager.can_show[crosshair_inertion] = true;
							imgui_weapon_manager.cfg_crosshair_inertion = pSettings->r_float(pSectionName, "crosshair_inertion");
						}

						if (pSettings->line_exist(pSectionName, "fire_dispersion_condition_factor"))
						{
							imgui_weapon_manager.can_show[fire_dispersion_condition_factor] = true;
							imgui_weapon_manager.cfg_fire_dispersion_condition_factor = pSettings->r_float(pSectionName, "fire_dispersion_condition_factor");
						}

						imgui_weapon_manager.cfg_inv_scale = pSettings->read_if_exists<float>(pSectionName, "inv_scale", 1.0f);

						if (pSettings->line_exist(pSectionName, "inv_grid_x"))
						{
							imgui_weapon_manager.can_show[inv_grid_x] = true;
							imgui_weapon_manager.cfg_inv_grid_x = pSettings->r_u32(pSectionName, "inv_grid_x");
						}

						if (pSettings->line_exist(pSectionName, "inv_grid_y"))
						{
							imgui_weapon_manager.can_show[inv_grid_y] = true;
							imgui_weapon_manager.cfg_inv_grid_y = pSettings->r_u32(pSectionName, "inv_grid_y");
						}

						if (pSettings->line_exist(pSectionName, "inv_grid_width"))
						{
							imgui_weapon_manager.can_show[inv_grid_width] = true;
							imgui_weapon_manager.cfg_inv_grid_width = pSettings->r_u32(pSectionName, "inv_grid_width");
						}

						if (pSettings->line_exist(pSectionName, "inv_grid_height"))
						{
							imgui_weapon_manager.can_show[inv_grid_height] = true;
							imgui_weapon_manager.cfg_inv_grid_height = pSettings->r_u32(pSectionName, "inv_grid_height");
						}
						if (pWeapon)
						{
							pWeapon->LoadScopeXY();
							pWeapon->LoadSilencerXY();
							pWeapon->LoadGrenadeLauncherXY();

							imgui_weapon_manager.can_show[scope_x] = true;
							imgui_weapon_manager.cfg_scope_x = pWeapon->GetScopeX();
							imgui_weapon_manager.can_show[scope_y] = true;
							imgui_weapon_manager.cfg_scope_y = pWeapon->GetScopeY();

							imgui_weapon_manager.can_show[silencer_x] = true;
							imgui_weapon_manager.cfg_silencer_x = pWeapon->GetSilencerX();
							imgui_weapon_manager.can_show[silencer_y] = true;
							imgui_weapon_manager.cfg_silencer_y = pWeapon->GetSilencerY();

							imgui_weapon_manager.can_show[glauncher_x] = true;
							imgui_weapon_manager.cfg_glauncher_x = pWeapon->GetGrenadeLauncherX();
							imgui_weapon_manager.can_show[glauncher_y] = true;
							imgui_weapon_manager.cfg_glauncher_y = pWeapon->GetGrenadeLauncherY();

							pWeapon->SetScopeX(imgui_weapon_manager.scope_x);
							pWeapon->SetScopeY(imgui_weapon_manager.scope_y);
							pWeapon->SetSilencerX(imgui_weapon_manager.silencer_x);
							pWeapon->SetSilencerY(imgui_weapon_manager.silencer_y);
							pWeapon->SetGrenadeLauncherX(imgui_weapon_manager.glauncher_x);
							pWeapon->SetGrenadeLauncherY(imgui_weapon_manager.glauncher_y);
						}
					}
				}

				imgui_weapon_manager.init = true;
			}

			if (imgui_weapon_manager.init)
			{
				constexpr const char* pModalIconSelectionName = "Select Icon...##Editing";

				if (imgui_weapon_manager.modal_icon_selection_window && !ImGui::IsPopupOpen(pModalIconSelectionName))
					ImGui::OpenPopup(pModalIconSelectionName);

				if (ImGui::BeginPopupModal(pModalIconSelectionName, &imgui_weapon_manager.modal_icon_selection_window, ImGuiWindowFlags_AlwaysAutoResize))
				{
					constexpr int kWeaponManagerTableColumnSize = 5;

					static_assert(kWeaponManagerTableColumnSize > 0 && "specify positive number");

					if (ImGui::BeginTable("icons##Editing_WeaponManager", kWeaponManagerTableColumnSize, ImGuiTableFlags_Borders))
					{
						const int row_max = (int(imgui_weapon_manager.icons.size()) + kWeaponManagerTableColumnSize - 1) / kWeaponManagerTableColumnSize;

						for (int row = 0; row < row_max; ++row)
						{
							ImGui::TableNextRow();
							for (int column = 0; column < kWeaponManagerTableColumnSize; ++column)
							{
								int current_icon_index = row * kWeaponManagerTableColumnSize + column;

								if (current_icon_index < imgui_weapon_manager.icons.size())
								{
									ImGui::TableSetColumnIndex(column);
									const auto& icon = imgui_weapon_manager.icons[current_icon_index];
									float scaleIcon = icon.inv_scale;
									float x = icon.inv_grid_x * INV_GRID_WIDTH(scaleIcon);
									float y = icon.inv_grid_y * INV_GRID_HEIGHT(scaleIcon);
									float w = icon.inv_grid_width * INV_GRID_WIDTH(scaleIcon);
									float h = icon.inv_grid_height * INV_GRID_HEIGHT(scaleIcon);

									string64 button_name{};
									xr_sprintf(button_name, sizeof(button_name), "%s%d", "WeaponIconButton_", current_icon_index);

									bool is_pressed_icon = ImGui::ImageButton(button_name, icon.ui_icons.Surface, { w,h }, { x / icon.ui_icons.w, y / icon.ui_icons.h }, { (x + w) / icon.ui_icons.w, (y + h) / icon.ui_icons.h });

									if (ImGui::BeginItemTooltip())
									{
										if (icon.p_section_name)
										{
											ImGui::Text("[%s]", icon.p_section_name);
										}
										ImGui::Text("Grid X: %d", icon.inv_grid_x);
										ImGui::Text("Grid Y: %d", icon.inv_grid_y);
										ImGui::Text("Grid Width: %d", icon.inv_grid_width);
										ImGui::Text("Grid Height: %d", icon.inv_grid_height);
										ImGui::Text("Grid Scale: %.1f", icon.inv_scale);
										ImGui::Text("Grid Texture: %s", icon.ui_icon_name.c_str());

										ImGui::EndTooltip();
									}

									if (is_pressed_icon)
									{
										imgui_weapon_manager.inv_grid_x = icon.inv_grid_x;
										imgui_weapon_manager.inv_grid_y = icon.inv_grid_y;
										imgui_weapon_manager.inv_grid_width = icon.inv_grid_width;
										imgui_weapon_manager.inv_grid_height = icon.inv_grid_height;
										imgui_weapon_manager.inv_scale = icon.inv_scale;
										imgui_weapon_manager.ui_icon_name = icon.ui_icon_name;
										imgui_weapon_manager.ui_icons = Render->getSurface(icon.ui_icon_name.c_str());

										pItem->SetInvGridRect(icon.inv_grid_x, icon.inv_grid_y, icon.inv_grid_width, icon.inv_grid_height);
										pItem->ScaleIcon = icon.inv_scale;
										pItem->IconsTexture = icon.ui_icon_name;

										imgui_weapon_manager.modal_icon_selection_window = false;
										ImGui::CloseCurrentPopup();
									}
								}
							}
						}

						ImGui::EndTable();
					}

					ImGui::EndPopup();
				}

				ImGui::Text("section name: [%s]", pItem->m_section_id.c_str());
				if (ImGui::Button("Save"))
				{
					WeaponManagerSave(pItem);
				}

				ImGui::SameLine();

				if (ImGui::Button("Reset to defaults"))
				{
					auto& Manager = imgui_weapon_manager;

					if (Manager.can_show[inv_cost])
					{
						pItem->setCost(Manager.inv_cost = Manager.cfg_inv_cost);
					}

					if (Manager.can_show[inv_weight])
					{
						pItem->setWeight(Manager.inv_weight = Manager.cfg_inv_weight);
					}

					if (Manager.can_show[control_inertion_factor])
					{
						pItem->setControlInertionFactor(Manager.control_inertion_factor = Manager.cfg_control_inertion_factor);
					}

					if (Manager.can_show[inv_grid_x] && Manager.can_show[inv_grid_y] && Manager.can_show[inv_grid_width] && Manager.can_show[inv_grid_height])
					{
						Manager.inv_grid_x = Manager.cfg_inv_grid_x;
						Manager.inv_grid_y = Manager.cfg_inv_grid_y;
						Manager.inv_grid_width = Manager.cfg_inv_grid_width;
						Manager.inv_grid_height = Manager.cfg_inv_grid_height;
						pItem->SetInvGridRect(Manager.inv_grid_x, Manager.inv_grid_y, Manager.inv_grid_width, Manager.inv_grid_height);
					}

					pItem->ScaleIcon = Manager.inv_scale = Manager.cfg_inv_scale;
					pItem->IconsTexture = Manager.ui_icon_name = Manager.cfg_ui_icon_name;
					Manager.ui_icons = Render->getSurface(Manager.ui_icon_name.c_str());

					if (pKnife)
					{
						if (Manager.can_show[hit_impulse])
						{
							pSO->setHitImpulse(Manager.hit_impulse = Manager.cfg_hit_impulse);
						}

						if (Manager.can_show[hit_power])
						{
							pSO->setHitPower(Manager.hit_power = Manager.cfg_hit_power);
						}

						if (Manager.can_show[hit_power_critical])
						{
							pSO->setHitPowerCritical(Manager.hit_power_critical = Manager.cfg_hit_power_critical);
						}

						if (Manager.can_show[hit_impulse_2])
						{
							pKnife->setHitImpulse_2(Manager.hit_impulse_2 = Manager.cfg_hit_impulse_2);
						}

						if (Manager.can_show[hit_power_2])
						{
							pKnife->setHitPower_2(Manager.hit_power_2 = Manager.cfg_hit_power_2);
						}

						if (Manager.can_show[hit_power_critical_2])
						{
							pKnife->setHitPowerCritical_2(Manager.hit_power_critical_2 = Manager.cfg_hit_power_critical_2);
						}

						if (Manager.can_show[splash1_direction])
						{
							pKnife->SetHit1SplashDir(Manager.splash1_direction = Manager.cfg_splash1_direction);
						}

						if (Manager.can_show[splash1_dist])
						{
							pKnife->SetHit1Dist(Manager.splash1_dist = Manager.cfg_splash1_dist);
						}

						if (Manager.can_show[splash1_radius])
						{
							pKnife->SetHit1SplashRadius(Manager.splash1_radius = Manager.cfg_splash1_radius);
						}

						if (Manager.can_show[splash1_hits_count])
						{
							pKnife->SetSplash1HitsCount(Manager.splash1_hits_count = Manager.cfg_splash1_hits_count);
						}

						if (Manager.can_show[splash1_pervictim_hcount])
						{
							pKnife->SetSplash1PerVictimsHCount(Manager.splash1_pervictim_hcount = Manager.cfg_splash1_pervictim_hcount);
						}

						if (Manager.can_show[splash2_direction])
						{
							pKnife->SetHit2SplashDir(Manager.splash2_direction = Manager.cfg_splash2_direction);
						}

						if (Manager.can_show[splash2_dist])
						{
							pKnife->SetHit2Dist(Manager.splash2_dist = Manager.cfg_splash2_dist);
						}

						if (Manager.can_show[splash2_radius])
						{
							pKnife->SetHit2SplashRadius(Manager.splash2_radius = Manager.cfg_splash2_radius);
						}

						if (Manager.can_show[splash2_hits_count])
						{
							pKnife->SetSplash2HitsCount(Manager.splash2_hits_count = Manager.cfg_splash2_hits_count);
						}

						if (Manager.can_show[splash_hit_divide_factor])
						{
							pKnife->SetNextHitDivideFactor(Manager.splash_hit_divide_factor = Manager.cfg_splash_hit_divide_factor);
						}
					}
					else if (pWeapon)
					{
						pWeapon->ReloadConfig();
						pWeapon->SetScopeX(Manager.cfg_scope_x);
						pWeapon->SetScopeY(Manager.cfg_scope_y);
						pWeapon->SetSilencerX(Manager.cfg_silencer_x);
						pWeapon->SetSilencerY(Manager.cfg_silencer_y);
						pWeapon->SetGrenadeLauncherX(Manager.cfg_glauncher_x);
						pWeapon->SetGrenadeLauncherY(Manager.cfg_glauncher_y);
						Manager.init = false;
					}
				}

				const ImGuiSliderFlags flags = ImGuiSliderFlags_AlwaysClamp;
				const ImGuiSliderFlags log_flags = ImGuiSliderFlags_AlwaysClamp | ImGuiSliderFlags_Logarithmic;

				if (ImGui::TreeNode("Inventory##Editing"))
				{
					if (imgui_weapon_manager.can_show[inv_cost])
					{
						if (ImGui::SliderInt("Cost##Editing", &imgui_weapon_manager.inv_cost, 0, 100000, "%d", log_flags))
						{
							pItem->setCost(imgui_weapon_manager.inv_cost);
						}
					}

					if (imgui_weapon_manager.can_show[inv_weight])
					{
						if (ImGui::SliderFloat("Weight##Editing", &imgui_weapon_manager.inv_weight, 0.0f, 100000.0f, "%.3f", log_flags))
						{
							pItem->setWeight(imgui_weapon_manager.inv_weight);
						}
					}

					if (imgui_weapon_manager.can_show[control_inertion_factor])
					{
						if (ImGui::SliderFloat("Control inertion factor##Editing", &imgui_weapon_manager.control_inertion_factor, 0.0f, 100.0f, "%.3f", flags))
						{
							pItem->setControlInertionFactor(imgui_weapon_manager.control_inertion_factor);
						}
					}

					if (ImGui::TreeNode("Icon##Editing"))
					{
						if (imgui_weapon_manager.can_show[inv_grid_height] && imgui_weapon_manager.can_show[inv_grid_width] && imgui_weapon_manager.can_show[inv_grid_x] && imgui_weapon_manager.can_show[inv_grid_y])
						{
							if (ImGui::SliderInt("Grid X##Editing", &imgui_weapon_manager.inv_grid_x, 0, 16000, "%d", flags))
							{
								const Irect& rect = pItem->GetInvGridRect();
								pItem->SetInvGridRect(imgui_weapon_manager.inv_grid_x, rect.y1, rect.x2, rect.y2);
							}

							if (ImGui::SliderInt("Grid Y##Editing", &imgui_weapon_manager.inv_grid_y, 0, 16000, "%d", flags))
							{
								const Irect& rect = pItem->GetInvGridRect();
								pItem->SetInvGridRect(rect.x1, imgui_weapon_manager.inv_grid_y, rect.x2, rect.y2);
							}

							if (ImGui::SliderInt("Grid Width##Editing", &imgui_weapon_manager.inv_grid_width, 0, 16000, "%d", flags))
							{
								const Irect& rect = pItem->GetInvGridRect();
								pItem->SetInvGridRect(rect.x1, rect.y1, imgui_weapon_manager.inv_grid_width, rect.y2);
							}

							if (ImGui::SliderInt("Grid Height##Editing", &imgui_weapon_manager.inv_grid_height, 0, 16000, "%d", flags))
							{
								const Irect& rect = pItem->GetInvGridRect();
								pItem->SetInvGridRect(rect.x1, rect.y1, rect.x2, imgui_weapon_manager.inv_grid_height);
							}

							if (ImGui::SliderFloat("Grid Scale##Editing", &imgui_weapon_manager.inv_scale, 0.1f, 4.f, "%.1f", flags))
							{
								pItem->ScaleIcon = imgui_weapon_manager.inv_scale;
							}

							if (imgui_weapon_manager.ui_icons.Surface)
							{
								float scaleIcon = imgui_weapon_manager.inv_scale;
								float x = imgui_weapon_manager.inv_grid_x * INV_GRID_WIDTH(scaleIcon);
								float y = imgui_weapon_manager.inv_grid_y * INV_GRID_HEIGHT(scaleIcon);
								float w = imgui_weapon_manager.inv_grid_width * INV_GRID_WIDTH(scaleIcon);
								float h = imgui_weapon_manager.inv_grid_height * INV_GRID_HEIGHT(scaleIcon);

								bool is_pressed = ImGui::ImageButton("WeaponIconInWeaponManager##Editing", imgui_weapon_manager.ui_icons.Surface, { w,h }, { x / imgui_weapon_manager.ui_icons.w, y / imgui_weapon_manager.ui_icons.h }, { (x + w) / imgui_weapon_manager.ui_icons.w, (y + h) / imgui_weapon_manager.ui_icons.h });

								if (is_pressed)
								{
									imgui_weapon_manager.modal_icon_selection_window = true;
								}
							}
						}

						if (ImGui::TreeNode("Addons"))
						{
							if (imgui_weapon_manager.can_show[scope_x])
							{
								if (ImGui::SliderInt("Scope X##Editing", &imgui_weapon_manager.scope_x, -4096, 4096, "%d", flags))
								{
									if (pWeapon && !pKnife)
									{
										pWeapon->SetScopeX(imgui_weapon_manager.scope_x);
									}
								}
							}
							if (imgui_weapon_manager.can_show[scope_y])
							{
								if (ImGui::SliderInt("Scope Y##Editing", &imgui_weapon_manager.scope_y, -4096, 4096, "%d", flags))
								{
									if (pWeapon && !pKnife)
									{
										pWeapon->SetScopeY(imgui_weapon_manager.scope_y);
									}
								}
							}

							if (imgui_weapon_manager.can_show[silencer_x])
							{
								if (ImGui::SliderInt("Silencer X##Editing", &imgui_weapon_manager.silencer_x, -4096, 4096, "%d", flags))
								{
									if (pWeapon && !pKnife)
									{
										pWeapon->SetSilencerX(imgui_weapon_manager.silencer_x);
									}
								}
							}
							if (imgui_weapon_manager.can_show[silencer_y])
							{
								if (ImGui::SliderInt("Silencer Y##Editing", &imgui_weapon_manager.silencer_y, -4096, 4096, "%d", flags))
								{
									if (pWeapon && !pKnife)
									{
										pWeapon->SetSilencerY(imgui_weapon_manager.silencer_y);
									}
								}
							}

							if (imgui_weapon_manager.can_show[glauncher_x])
							{
								if (ImGui::SliderInt("Glauncher X##Editing", &imgui_weapon_manager.glauncher_x, -4096, 4096, "%d", flags))
								{
									if (pWeapon && !pKnife)
									{
										pWeapon->SetGrenadeLauncherX(imgui_weapon_manager.glauncher_x);
									}
								}
							}
							if (imgui_weapon_manager.can_show[glauncher_y])
							{
								if (ImGui::SliderInt("Glauncher Y##Editing", &imgui_weapon_manager.glauncher_y, -4096, 4096, "%d", flags))
								{
									if (pWeapon && !pKnife)
									{
										pWeapon->SetGrenadeLauncherY(imgui_weapon_manager.glauncher_y);
									}
								}
							}

							ImGui::TreePop();
						}

						ImGui::TreePop();
					}


					ImGui::TreePop();
				}

				if (pSO && !pKnife)
				{
					if (ImGui::TreeNode("Ballistic##Editing"))
					{
						if (imgui_weapon_manager.can_show[fire_distance])
						{
							if (ImGui::SliderFloat("Fire distance##Editing", &imgui_weapon_manager.fire_distance, 0.0f, 10000.0f, "%.3f", log_flags))
							{
								pSO->setFireDistance(imgui_weapon_manager.fire_distance);
							}
						}

						if (imgui_weapon_manager.can_show[bullet_speed])
						{
							if (ImGui::SliderFloat("Bullet speed##Editing", &imgui_weapon_manager.bullet_speed, 0.0f, 10000.0f, "%.3f", log_flags))
							{
								pSO->setStartBulletSpeed(imgui_weapon_manager.bullet_speed);
							}
						}

						if (imgui_weapon_manager.can_show[rpm])
						{
							if (ImGui::SliderFloat("RPM##Editing", &imgui_weapon_manager.rpm, 1.0f, 3000.0f, "%.0f", flags))
							{
								pSO->setRPM(60.0f / imgui_weapon_manager.rpm);
							}
						}

						ImGui::TreePop();
					}
				}
				if (pSO)
				{
					if (ImGui::TreeNode("Hit##Editing"))
					{
						if (imgui_weapon_manager.can_show[hit_impulse])
						{
							if (ImGui::SliderFloat("Hit impulse##Editing", &imgui_weapon_manager.hit_impulse, 0.0f, 10000.0f, "%.3f", log_flags))
							{
								pSO->setHitImpulse(imgui_weapon_manager.hit_impulse);
							}
						}

						if (imgui_weapon_manager.can_show[hit_power])
						{
							if (ImGui::SliderFloat4("Hit power##Editing", &imgui_weapon_manager.hit_power.x, 0.0f, 10000.0f, "%.3f", log_flags))
							{
								pSO->setHitPower(imgui_weapon_manager.hit_power);
							}
						}

						if (imgui_weapon_manager.can_show[hit_power_critical])
						{
							if (ImGui::SliderFloat4("Hit power critical##Editing", &imgui_weapon_manager.hit_power_critical.x, 0.0f, 10000.0f, "%.3f", log_flags))
							{
								pSO->setHitPowerCritical(imgui_weapon_manager.hit_power_critical);
							}
						}

						if (pKnife)
						{
							if (imgui_weapon_manager.can_show[hit_impulse_2])
							{
								if (ImGui::SliderFloat("Hit impulse 2##Editing", &imgui_weapon_manager.hit_impulse_2, 0.0f, 10000.0f, "%.3f", log_flags))
								{
									pKnife->setHitImpulse_2(imgui_weapon_manager.hit_impulse_2);
								}
							}

							if (imgui_weapon_manager.can_show[hit_power_2])
							{
								if (ImGui::SliderFloat4("Hit power 2##Editing", &imgui_weapon_manager.hit_power_2.x, 0.0f, 10000.0f, "%.3f", log_flags))
								{
									pKnife->setHitPower_2(imgui_weapon_manager.hit_power_2);
								}
							}

							if (imgui_weapon_manager.can_show[hit_power_critical_2])
							{
								if (ImGui::SliderFloat4("Hit power critical 2##Editing", &imgui_weapon_manager.hit_power_critical_2.x, 0.0f, 10000.0f, "%.3f", log_flags))
								{
									pKnife->setHitPowerCritical_2(imgui_weapon_manager.hit_power_critical_2);
								}
							}
						}
						ImGui::TreePop();
					}
				}

				if (pWeapon && !pKnife)
				{
					if (ImGui::TreeNode("Recoil##Editing"))
					{
						auto Label = [](const char* Prefix, const char* Key)
						{
							static string128 Buffer;
							xr_sprintf(Buffer, "%s%s", Prefix, Key);
							for (char* Char = Buffer; *Char; ++Char)
							{
								if (*Char == '_')
								{
									*Char = ' ';
								}
							}
							return Buffer;
						};

						auto SliderRecoil = [flags](const char* Name, float& Value, const SRecoilParam& Param)
						{
							float Shown = Param.Angle ? rad2deg(Value) : Value;
							if (!ImGui::SliderFloat(Name, &Shown, Param.Min, Param.Max, "%.3f", flags))
							{
								return false;
							}

							Value = Param.Angle ? deg2rad(Shown) : Shown;
							return true;
						};

						auto PatternNode = [&Label, flags](const char* Prefix, CameraRecoil::PatternParams& Pattern)
						{
							if (!ImGui::TreeNode(Label(Prefix, "pattern")))
							{
								return;
							}

							for (const SPatternParam& Param : PatternParams)
							{
								ImGui::SliderFloat(Label(Prefix, Param.Key), &(Pattern.*Param.Value), Param.Min, Param.Max, "%.3f", flags);
							}

							for (const SPatternFlag& Flag : PatternFlags)
							{
								ImGui::Checkbox(Label(Prefix, Flag.Key), &(Pattern.*Flag.Value));
							}

							if (Pattern.RandomOffsetEnable)
							{
								ImGui::DragFloat2(Label(Prefix, "pattern_random_x"), &Pattern.RandomOffsetX.x, 0.001f);
								ImGui::DragFloat2(Label(Prefix, "pattern_random_y"), &Pattern.RandomOffsetY.x, 0.001f);
							}

							ImGui::TreePop();
						};

						CameraRecoil& Recoil = pWeapon->getCameraRecoil();
						CameraRecoil& ZoomRecoil = pWeapon->getCameraZoomRecoil();

						if (ImGui::TreeNode("cam##Recoil"))
						{
							for (const SRecoilParam& Param : RecoilParams)
							{
								string128 ZoomKey;
								xr_sprintf(ZoomKey, "zoom_%s", Param.Key);
								if (SliderRecoil(Label("", Param.Key), Recoil.*Param.Value, Param) && !pSettings->line_exist(pItem->m_section_id, ZoomKey))
								{
									ZoomRecoil.*Param.Value = Recoil.*Param.Value;
								}
							}

							if (ImGui::Checkbox("cam return", &Recoil.ReturnMode))
							{
								ZoomRecoil.ReturnMode = Recoil.ReturnMode;
							}

							PatternNode("", Recoil.Pattern);
							ImGui::TreePop();
						}

						if (ImGui::TreeNode("zoom cam##Recoil"))
						{
							for (const SRecoilParam& Param : RecoilParams)
							{
								string128 ZoomKey;
								xr_sprintf(ZoomKey, "zoom_%s", Param.Key);
								ImGui::BeginDisabled(!pSettings->line_exist(pItem->m_section_id, ZoomKey));
								SliderRecoil(Label("", ZoomKey), ZoomRecoil.*Param.Value, Param);
								ImGui::EndDisabled();
							}

							PatternNode("zoom_", ZoomRecoil.Pattern);
							ImGui::TreePop();
						}

						ImGui::TreePop();
					}

					if (ImGui::TreeNode("Ammunition##Editing"))
					{
						if (imgui_weapon_manager.can_show[ammo_mag_size])
						{
							if (ImGui::SliderInt("Magazine size##Editing", &imgui_weapon_manager.ammo_mag_size, 0, 10000, "%d", flags))
							{
								pWeapon->SetAmmoMagSize(imgui_weapon_manager.ammo_mag_size);
							}
						}

						// todo: implement changing calibers and calibers section names
						// add dropdown menu with parsed all ammos that game supports

						ImGui::TreePop();
					}

					if (ImGui::TreeNode("Dispersion##Editing"))
					{
						if (imgui_weapon_manager.can_show[fire_dispersion_base])
						{
							if (ImGui::SliderFloat("Fire dispersion base (deg)##Editing", &imgui_weapon_manager.fire_dispersion_base, 0.0f, 10.0f, "%.3f", flags))
							{
								pWeapon->setFireDispersionBase(deg2rad(imgui_weapon_manager.fire_dispersion_base));
							}
						}

						if (imgui_weapon_manager.can_show[crosshair_inertion])
						{
							if (ImGui::SliderFloat("Crosshair inertion", &imgui_weapon_manager.crosshair_inertion, 0.0f, 100.0f, "%.3f", flags))
							{
								pWeapon->setCrosshairInertion(imgui_weapon_manager.crosshair_inertion);
							}
						}

						if (imgui_weapon_manager.can_show[upgrade_disp_base])
						{
							if (ImGui::SliderFloat("Upgrade dispersion base", &imgui_weapon_manager.upgrade_disp_base, 0.0f, 100.0f, "%.3f", flags))
							{
								pWeapon->Set_PDM_Base(imgui_weapon_manager.upgrade_disp_base);
							}
						}

						if (imgui_weapon_manager.can_show[upgrade_disp_vel_factor])
						{
							if (ImGui::SliderFloat("Upgrade dispersion velocity factor", &imgui_weapon_manager.upgrade_disp_vel_factor, 0.0f, 100.0f, "%.3f", flags))
							{
								pWeapon->Set_PDM_Vel_F(imgui_weapon_manager.upgrade_disp_vel_factor);
							}
						}

						if (imgui_weapon_manager.can_show[upgrade_disp_accel_factor])
						{
							if (ImGui::SliderFloat("Upgrade dispersion acceleration factor", &imgui_weapon_manager.upgrade_disp_accel_factor, 0.0f, 100.0f, "%.3f", flags))
							{
								pWeapon->Set_PDM_Accel_F(imgui_weapon_manager.upgrade_disp_accel_factor);
							}
						}

						if (imgui_weapon_manager.can_show[upgrade_disp_crouch])
						{
							if (ImGui::SliderFloat("Upgrade dispersion crouch", &imgui_weapon_manager.upgrade_disp_crouch, 0.0f, 100.0f, "%.3f", flags))
							{
								pWeapon->Set_PDM_Crouch(imgui_weapon_manager.upgrade_disp_crouch);
							}
						}

						if (imgui_weapon_manager.can_show[upgrade_disp_crouch_no_acc])
						{
							if (ImGui::SliderFloat("Upgrade dispersion crouch no acceleration", &imgui_weapon_manager.upgrade_disp_crouch_no_acc, 0.0f, 100.0f, "%.3f", flags))
							{
								pWeapon->Set_PDM_Crouch_NA(imgui_weapon_manager.upgrade_disp_crouch_no_acc);
							}
						}

						if (imgui_weapon_manager.can_show[fire_dispersion_condition_factor])
						{
							if (ImGui::SliderFloat("Dispersion factor when weapon is damaged/broken", &imgui_weapon_manager.fire_dispersion_condition_factor, 0.0f, 100.0f, "%.3f", flags))
							{
								pWeapon->setFireDispersionConditionFactor(imgui_weapon_manager.fire_dispersion_condition_factor);
							}
						}

						ImGui::TreePop();
					}
				}
				if (pKnife)
				{
					if (ImGui::TreeNode("Knife params##Editing"))
					{
						if (imgui_weapon_manager.can_show[splash1_direction])
						{
							if (ImGui::SliderFloat3("Splash direction 1##Editing", &imgui_weapon_manager.splash1_direction.x, -10.0f, 10.0f, "%.3f", flags))
							{
								pKnife->SetHit1SplashDir(imgui_weapon_manager.splash1_direction);
							}
						}
						if (imgui_weapon_manager.can_show[splash1_dist])
						{
							if (ImGui::SliderFloat("Splash distance 1##Editing", &imgui_weapon_manager.splash1_dist, 0.0f, 1000.0f, "%.3f", flags))
							{
								pKnife->SetHit1Dist(imgui_weapon_manager.splash1_dist);
							}
						}
						if (imgui_weapon_manager.can_show[splash1_radius])
						{
							if (ImGui::SliderFloat("Splash radius 1##Editing", &imgui_weapon_manager.splash1_radius, 0.0f, 1000.0f, "%.3f", flags))
							{
								pKnife->SetHit1SplashRadius(imgui_weapon_manager.splash1_radius);
							}
						}
						if (imgui_weapon_manager.can_show[splash1_hits_count])
						{
							if (ImGui::SliderInt("Splash hits count 1##Editing", &imgui_weapon_manager.splash1_hits_count, 0, 1000, "%d", flags))
							{
								pKnife->SetSplash1HitsCount(imgui_weapon_manager.splash1_hits_count);
							}
						}
						if (imgui_weapon_manager.can_show[splash1_pervictim_hcount])
						{
							if (ImGui::SliderInt("Splash hits per victim##Editing", &imgui_weapon_manager.splash1_pervictim_hcount, 0, 1000, "%d", flags))
							{
								pKnife->SetSplash1PerVictimsHCount(imgui_weapon_manager.splash1_pervictim_hcount);
							}
						}
						if (imgui_weapon_manager.can_show[splash2_direction])
						{
							if (ImGui::SliderFloat3("Splash direction 2##Editing", &imgui_weapon_manager.splash2_direction.x, -10.0f, 10.0f, "%.3f", flags))
							{
								pKnife->SetHit2SplashDir(imgui_weapon_manager.splash2_direction);
							}
						}
						if (imgui_weapon_manager.can_show[splash2_dist])
						{
							if (ImGui::SliderFloat("Splash distance 2##Editing", &imgui_weapon_manager.splash2_dist, 0.0f, 1000.0f, "%.3f", flags))
							{
								pKnife->SetHit2Dist(imgui_weapon_manager.splash2_dist);
							}
						}
						if (imgui_weapon_manager.can_show[splash2_radius])
						{
							if (ImGui::SliderFloat("Splash radius 2##Editing", &imgui_weapon_manager.splash2_radius, 0.0f, 1000.0f, "%.3f", flags))
							{
								pKnife->SetHit2SplashRadius(imgui_weapon_manager.splash2_radius);
							}
						}
						if (imgui_weapon_manager.can_show[splash2_hits_count])
						{
							if (ImGui::SliderInt("Splash hits count 2##Editing", &imgui_weapon_manager.splash2_hits_count, 0, 1000, "%d", flags))
							{
								pKnife->SetSplash2HitsCount(imgui_weapon_manager.splash2_hits_count);
							}
						}
						if (imgui_weapon_manager.can_show[splash_hit_divide_factor])
						{
							if (ImGui::SliderFloat("Splash hit divide factor##Editing", &imgui_weapon_manager.splash_hit_divide_factor, 0.0f, 1000.0f, "%.3f", flags))
							{
								pKnife->SetNextHitDivideFactor(imgui_weapon_manager.splash_hit_divide_factor);
							}
						}
						ImGui::TreePop();
					}
				}
			}
		}
		};

	ImGui::PushStyleColor(ImGuiCol_WindowBg, ImVec4(0.0f, 0.0f, 0.0f, kGeneralAlphaLevelForImGuiWindows));
	if (ImGui::Begin("Weapon Manager", &Engine.External.EditorStates[static_cast<u8>(EditorUI::Game_WeaponManager)]))
	{
		CActor* pActor = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_actor() : nullptr;
		if (CInventoryItem* pItem = pActor != nullptr ? pActor->inventory().ActiveItem() : nullptr)
		{
			draw_item(pItem);
		}
		else
		{
			ImGui::TextUnformatted("No active item");
		}
	}

	ImGui::End();
	ImGui::PopStyleColor(1);
}
