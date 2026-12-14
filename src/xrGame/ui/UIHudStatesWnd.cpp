#include "StdAfx.h"
#include "UIHudStatesWnd.h"
#include "UIHudGroupCatalog.h"
#include "../HudAmmoClass.h"
#include "../../xrUI/UIVectorBinding.h"

#include "../Actor.h"
#include "../ActorStateEffects/ActorStateEffects.h"
#include "../ActorCondition.h"
#include "../EntityCondition.h"
#include "../CustomOutfit.h"
#include "../ActorHelmet.h"
#include "../Inventory.h"
#include "../RadioactiveZone.h"
#include "../../xrUI/UIFontDefines.h"
#include "../Grenade.h"
#include "../../xrUI/UITextureMaster.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include "../../xrUI/Widgets/UI3dStatic.h"
#include "../../xrUI/Widgets/UIProgressBar.h"
#include "../../xrUI/Widgets/UIProgressShape.h"
#include "../../xrUI/UIXmlInit.h"
#include "../../xrUI/UIHelper.h"
#include "../../xrUI/Widgets/UIArrow.h"
#include "UIInventoryUtilities.h"
#include "../CustomDetectorZones.h"
#include "../ai/monsters/basemonster/base_monster.h"
#include "../PDA.h"
#include "WeaponMagazinedWGrenade.h"
#include "../Weapon.h"
#include "../WeaponKnife.h"
#include "../WeaponBinoculars.h"
#include "../Bolt.h"
#include "../../xrEngine/string_table.h"
#include "../../xrEngine/CustomHUD.h"

namespace
{

bool IsWpnIconModeAttrib(CUIXml& xml, XML_NODE* root, int index, const char* value)
{
    const char* mode = xml.ReadAttrib(root, "static_wpn_icon", index, "mode", nullptr);
    return mode && xr_strcmp(mode, value) == 0;
}

int PickStaticWpnIconXmlIndex(CUIXml& xml)
{
    XML_NODE* root = xml.GetLocalRoot() ? xml.GetLocalRoot() : xml.GetRoot();
    const int count = xml.GetNodesNum(root, "static_wpn_icon");
    if (count <= 0)
    {
        return 0;
    }
    for (int i = count - 1; i >= 0; --i)
    {
        if (xml.ReadAttribInt(root, "static_wpn_icon", i, "caliber", 0) == 1 || IsWpnIconModeAttrib(xml, root, i, "caliber"))
        {
            return i;
        }
    }
    for (int i = count - 1; i >= 0; --i)
    {
        const char* dm = xml.ReadAttrib(root, "static_wpn_icon", i, "display_mode", nullptr);
        if ((dm && xr_strcmp(dm, "text") == 0) || IsWpnIconModeAttrib(xml, root, i, "ammo_text"))
        {
            return i;
        }
    }
    for (int i = count - 1; i >= 0; --i)
    {
        const char* mode = xml.ReadAttrib(root, "static_wpn_icon", i, "mode", nullptr);
        if (mode && mode[0])
        {
            return i;
        }
    }
    return 0;
}

bool HudApplyCatalogIconTexture(CUIStatic& wnd, const shared_str& textureId)
{
    if (!textureId.size())
    {
        return false;
    }
    const TEX_INFO texInfo = CUITextureMaster::FindItem(textureId);
    if (!texInfo.file.size())
    {
        return false;
    }
    wnd.TextureOn();
    wnd.SetTextureColor(color_rgba(255, 255, 255, 255));
    wnd.SetShader(InventoryUtilities::GetEquipmentIconsShader(texInfo.get_file_name()));
    wnd.SetTextureRect(texInfo.rect);
    wnd.SetStretchTexture(true);
    wnd.GetUIStaticItem().SetSize(Fvector2().set(texInfo.rect.width(), texInfo.rect.height()));
    return true;
}

bool HudApplyCatalogGroupIcon(CUIStatic& wnd, const SHudGroupDesc& group)
{
    if (group.IconSvg.size())
    {
        wnd.TextureOn();
        wnd.SetTextureColor(color_rgba(255, 255, 255, 255));
        SVGTintRGBA tint;
        tint.SetFromColourDword(group.Tint);
        CUIVectorBinding::ApplyVectorPathToStatic(wnd, xr_string_view(group.IconSvg.c_str()), wnd.GetWidth(), wnd.GetHeight(), tint);
        wnd.SetStretchTexture(true);
        return true;
    }
    if (!HudApplyCatalogIconTexture(wnd, group._iconTexture))
    {
        return false;
    }
    wnd.SetTextureColor(group.Tint);
    return true;
}

bool ApplyCaliberCatalogWeaponRow(
    const SHudItemBadge& badge,
    CUIStatic* uiCaliberText,
    CUIStatic* uiWeaponIcon,
    CUIStatic* uiCaliberIcon)
{
    if (!badge.Group && !badge.Label.size())
    {
        return false;
    }
    const shared_str labelId = (badge.Label.size() || !badge.Group) ? badge.Label : badge.Group->_shortLabel;
    const STRING_VALUE labelText = g_pStringTable->translate(labelId);
    CUIStatic* const textWnd = uiCaliberText ? uiCaliberText : uiWeaponIcon;
    if (textWnd)
    {
        textWnd->SetText(labelText.c_str());
        textWnd->Show(true);
    }
    if (uiCaliberIcon)
    {
        uiCaliberIcon->Show(badge.Group && HudApplyCatalogGroupIcon(*uiCaliberIcon, *badge.Group));
    }
    return true;
}

void ApplyCaliberCatalogGadgetLine(
    const CUIHudGroupCatalog& catalog,
    const shared_str& sectionId,
    CUIStatic* uiCaliberText,
    CUIStatic* uiWeaponIcon,
    CUIStatic* uiCaliberIcon,
    const char* nameShortFallback)
{
    shared_str sectionLabel;
    const bool hasCatalogText = catalog.FindSectionLabel(sectionId, sectionLabel) && sectionLabel.size();
    CUIStatic* const textWnd = uiCaliberText ? uiCaliberText : uiWeaponIcon;
    if (textWnd)
    {
        if (hasCatalogText)
        {
            const STRING_VALUE labelText = g_pStringTable->translate(sectionLabel);
            textWnd->SetText(labelText.c_str());
        }
        else
        {
            textWnd->SetText(nameShortFallback);
        }
        textWnd->Show(true);
    }
    if (uiCaliberIcon)
    {
        uiCaliberIcon->Show(false);
    }
}
} // namespace

u32 g_HudWeaponBadgeMode = 0;
u32 g_HudWeaponFireModeView = 0;
u32 g_HudWeaponAmmoReserve = 0;

CUIHudStatesWnd::CUIHudStatesWnd()
    : m_b_force_update(true),
    m_timer_1sec(0),
    m_last_health(0.0f),
    m_radia_self(0.0f),
    m_radia_hit(0.0f)
{
    LoadCallbackGlobals(m_isZoneTouch, m_onZoneTouch, "OnZoneTouch");

    for (int i = 0; i < ALife::infl_max_count; ++i)
    {
        m_zone_cur_power[i] = 0.0f;
//--        m_zone_max_power[i] = 1.0f;
        m_zone_feel_radius[i] = 1.0f;
        m_zone_threshold[i] = 0.0f;
    }
    m_zone_hit_type[ALife::infl_rad ] = ALife::eHitTypeRadiation;
    m_zone_hit_type[ALife::infl_fire] = ALife::eHitTypeBurn;
    m_zone_hit_type[ALife::infl_acid] = ALife::eHitTypeChemicalBurn;
    m_zone_hit_type[ALife::infl_psi ] = ALife::eHitTypeTelepatic;
    m_zone_hit_type[ALife::infl_electra] = ALife::eHitTypeShock;

    m_zone_feel_radius_max = 0.0f;

    m_health_blink = READ_IF_EXISTS(pSettings, r_float, "actor_condition", "hud_health_blink", 0.f);
    clamp( m_health_blink, 0.0f, 1.0f );

    m_fake_indicators_update = false;
    m_arrow = nullptr;
    m_arrow_shadow = nullptr;
    UIStackPanelDangers = nullptr;
    //- Load_section();
}

CUIHudStatesWnd::~CUIHudStatesWnd()
{
    xr_delete(m_hud_group_catalog);
}

void CUIHudStatesWnd::reset_ui()
{
    if (g_pGameLevel)
    {
        Level().hud_zones_list->clear();
    }
}

ALife::EInfluenceType CUIHudStatesWnd::get_indik_type( ALife::EHitType hit_type )
{
    ALife::EInfluenceType iz_type = ALife::infl_max_count;
    switch (hit_type)
    {
    case ALife::eHitTypeRadiation:      iz_type = ALife::infl_rad;      break;
    case ALife::eHitTypeLightBurn:
    case ALife::eHitTypeBurn:           iz_type = ALife::infl_fire;     break;
    case ALife::eHitTypeChemicalBurn:   iz_type = ALife::infl_acid;     break;
    case ALife::eHitTypeTelepatic:      iz_type = ALife::infl_psi;      break;
    case ALife::eHitTypeShock:          iz_type = ALife::infl_electra;  break;// it hasnt CStatic

    case ALife::eHitTypeStrike:
    case ALife::eHitTypeWound:
    case ALife::eHitTypeExplosion:
    case ALife::eHitTypeFireWound:
    case ALife::eHitTypeWound_2:
    case ALife::eHitTypePhysicStrike:
        return ALife::infl_max_count;
    default:
        NODEFAULT;
    }
    return iz_type;
}

void CUIHudStatesWnd::InitFromXml( CUIXml& xml, const char* path )
{
	GroupAmmoReserves = xml.ReadAttribInt(path, 0, "group_ammo_reserves", 0) != 0;
    XML_NODE* stored_root = xml.GetLocalRoot();
    if (xml.NavigateToNode(path))
    {
        CUIXmlInit::InitWindow(xml, path, 0, this);
        XML_NODE* new_root = xml.NavigateToNode(path, 0);
        xml.SetLocalRoot(new_root);
    }

    m_back            = UIHelper::CreateStatic( xml, "back", this, false );

    m_static_weapon = UIHelper::CreateStatic(xml, "static_weapon", this, false);
	if (m_static_weapon)
	{
		GadgetText = UIHelper::CreateStatic(xml, "static_weapon:gadget_text", m_static_weapon, false);
		if (GadgetText)
		{
			GadgetText->SetEllipsis(1, 0);
			GadgetText->Show(false);
		}
	}

    CUIWindow* healthBarParent = this;
    m_static_health = UIHelper::CreateStatic(xml, "static_health", this, false);
	if (m_static_health)
	{
		healthBarParent = m_static_health;
	}

    HealthTrail.Load(xml, "progress_bar_health_trail", healthBarParent);
    m_ui_health_bar   = UIHelper::CreateProgressBar( xml, "progress_bar_health", healthBarParent, false);
	if (m_ui_health_bar)
	{
		m_ui_health_bar->IsExpressionSystem = xml.ReadAttrib("progress_bar_health", 0, "expression", nullptr) != nullptr;
	}
    HealthSteps.Load(xml, "progress_bar_health");

    m_back_v = UIHelper::CreateStatic(xml, "back_v", this, false);
    m_static_armor = UIHelper::CreateStatic(xml, "static_armor", this, false);

    m_resist_back[ALife::infl_rad]  = UIHelper::CreateStatic( xml, "resist_back_rad", this, false );
    m_resist_back[ALife::infl_fire] = UIHelper::CreateStatic( xml, "resist_back_fire", this, false );
    m_resist_back[ALife::infl_acid] = UIHelper::CreateStatic( xml, "resist_back_acid", this, false );
    m_resist_back[ALife::infl_psi]  = UIHelper::CreateStatic( xml, "resist_back_psi", this, false );
    m_resist_back_starvation = UIHelper::CreateStatic(xml, "resist_back_starvation", this, false);
    m_resist_back_thirst = UIHelper::CreateStatic(xml, "resist_back_thirst", this, false);
    m_resist_back_sleepiness = UIHelper::CreateStatic(xml, "resist_back_sleepiness", this, false);
    m_resist_back_intoxication = UIHelper::CreateStatic(xml, "resist_back_intoxication", this, false);
	// electra = no has CStatic!!

    UIStackPanelDangers = UIHelper::CreateStackPanel(xml, "indik_stack_panel", this, false);

    CUIWindow* indicatorParent = this;
    if (UIStackPanelDangers)
    {
        indicatorParent = UIStackPanelDangers;
    }

    m_indik[ALife::infl_rad]  = UIHelper::CreateStatic( xml, "indik_rad", indicatorParent, false);
    m_indik[ALife::infl_fire] = UIHelper::CreateStatic( xml, "indik_fire", indicatorParent, false);
    m_indik[ALife::infl_acid] = UIHelper::CreateStatic( xml, "indik_acid", indicatorParent, false);
    m_indik[ALife::infl_psi]  = UIHelper::CreateStatic( xml, "indik_psi", indicatorParent, false);
    m_ind_starvation = UIHelper::CreateStatic(xml, "indicator_starvation", indicatorParent, false);
    m_ind_thirst = UIHelper::CreateStatic(xml, "indicator_thirst", indicatorParent, false);
    m_ind_sleepiness = UIHelper::CreateStatic(xml, "indicator_sleepiness", indicatorParent, false);
    m_ind_intoxication = UIHelper::CreateStatic(xml, "indicator_intoxication", indicatorParent, false);

    m_lanim_name                = xml.ReadAttrib( "indik_rad", 0, "light_anim", "" );

    CUIWindow* ammoSignParent = this;
    if (m_static_weapon)
    {
        ammoSignParent = m_static_weapon;
    }

    m_ui_weapon_sign_ammo = UIHelper::CreateStatic(xml, "static_ammo", ammoSignParent, false);

    m_ui_weapon_cur_ammo = UIHelper::CreateStatic(xml, "static_cur_ammo", this, false);

    m_ui_weapon_fmj_ammo = UIHelper::CreateStatic(xml, "static_fmj_ammo", this, false);
    m_ui_weapon_ap_ammo = UIHelper::CreateStatic(xml, "static_ap_ammo", this, false);

    //Alundaio: Option to display a third ammo type
    m_ui_weapon_third_ammo = UIHelper::CreateStatic(xml, "static_third_ammo", this, false);
    //-Alundaio

    m_use_adaptive_ammo_widget = false;
    if (xml.NavigateToNode("static_ammo_adaptive", 0))
    {
        m_use_adaptive_ammo_widget = true;
        xr_strcpy(m_adaptive_total_separator, xml.ReadAttrib("static_ammo_adaptive", 0, "separator", "/"));
        XmlAmmoReserve = xr_strcmp(xml.ReadAttrib("static_ammo_adaptive", 0, "reserve", "rounds"), "mags") == 0 ? EAmmoReserveView::Mags : EAmmoReserveView::Rounds;
        MagsSuffix = xml.ReadAttrib("static_ammo_adaptive", 0, "mags_suffix", "");
        CUIWindow* adaptiveContainer = new CUIWindow();
        adaptiveContainer->SetAutoDelete(true);
        CUIXmlInit::InitWindow(xml, "static_ammo_adaptive", 0, adaptiveContainer);
        AttachChild(adaptiveContainer);
        m_ui_adaptive_clip = UIHelper::CreateStatic(xml, "static_ammo_adaptive:clip_text", adaptiveContainer);
        m_ui_adaptive_total = UIHelper::CreateStatic(xml, "static_ammo_adaptive:total_text", adaptiveContainer);
        HideLegacyAmmoWidgets(false);
    }

    m_ui_weapon_ammo_color_active = CUIXmlInit::GetColor(xml, "active_ammo_color", 0, color_rgba(238, 155, 23, 255));
    const u32 DefaultInactiveAmmoColor = color_rgba(238, 155, 23, 150);
    m_ui_weapon_ammo_color_inactive = DefaultInactiveAmmoColor;
    if (xml.NavigateToNode("inactive_ammo_color", 0))
    {
        m_ui_weapon_ammo_color_inactive = CUIXmlInit::GetColor(xml, "inactive_ammo_color", 0, DefaultInactiveAmmoColor);
    }

    InitFireModeFromXml(xml);

    m_ui_grenade = UIHelper::CreateStatic(xml, "static_grenade", this, false);
    if (m_use_adaptive_ammo_widget && m_ui_grenade)
    {
        m_ui_grenade->Show(false);
    }

    CUIWindow* wpnIconParent = this;
    if (m_static_weapon)
    {
        wpnIconParent = m_static_weapon;
    }
    InitWeaponBadgeFromXml(xml, wpnIconParent);

    CUIWindow* armorBarParent = this;
    if (xml.GetLocalRoot() == stored_root)
    {
        armorBarParent = m_static_armor;
    }

    m_ui_armor_bar = UIHelper::CreateProgressBar(xml, "progress_bar_armor", armorBarParent, false);
	if (m_ui_armor_bar)
    {
        m_ui_armor_bar->IsExpressionSystem = xml.ReadAttrib("progress_bar_armor", 0, "expression", nullptr) != nullptr;
    }
    ArmorSteps.Load(xml, "progress_bar_armor");

    if (xml.NavigateToNode("progress", 0))
    {
        m_progress_self = new CUIProgressShape();
        m_progress_self->SetAutoDelete(true);
        AttachChild(m_progress_self);
        CUIXmlInit::InitProgressShape(xml, "progress", 0, m_progress_self);
    }

    if (xml.NavigateToNode("arrow", 0))
    {
        m_arrow = new CUIArrow();
        m_arrow->init_from_xml(xml, "arrow", this);
    }

    if (xml.NavigateToNode("arrow_shadow", 0))
    {
        m_arrow_shadow = new CUIArrow();
        m_arrow_shadow->init_from_xml(xml, "arrow_shadow", this);
    }

    m_back_over_arrow = UIHelper::CreateStatic(xml, "back_over_arrow", this, false);

    m_ui_stamina_bar = UIHelper::CreateProgressBar(xml, "progress_bar_stamina", this, false);
	if (m_ui_stamina_bar)
	{
		m_ui_stamina_bar->IsExpressionSystem = xml.ReadAttrib("progress_bar_stamina", 0, "expression", nullptr) != nullptr;
	}
    StaminaSteps.Load(xml, "progress_bar_stamina");
    StaminaVisibility.Load(xml, "progress_bar_stamina");

    if (xml.NavigateToNode("bleeding", 0))
    {
        m_bleeding = UIHelper::CreateStatic(xml, "bleeding", this);
        m_bleeding->Show(false);
    }

    ThreatLadder.Load(xml, "threat_ladder", this);
    if (ThreatLadder.IsLoaded())
    {
        BleedingFull = std::max(xml.ReadAttribFlt("threat_ladder", 0, "bleeding_full", BleedingFull), EPS);
    }
    EventCaption.Load(xml, "event_caption", this);
    for (int i = 0; i < it_max; ++i)
    {
        m_cur_state_LA[i] = true;
        SwitchLA(false, static_cast<ALife::EInfluenceType>(i));
    }

    LoadContextualDisplaySettings(xml, path);
    BuildWeaponContextStatics(xml);

    SHudWeaponWidgets extrasWidgets;
    extrasWidgets.Owner = this;
    extrasWidgets.CounterContainer = m_ui_adaptive_clip ? m_ui_adaptive_clip->GetParent() : nullptr;
    extrasWidgets.ClipText = m_ui_adaptive_clip;
    extrasWidgets.Badge = m_ui_weapon_icon;
    extrasWidgets.BadgeText = m_ui_weapon_icon;
    extrasWidgets.CaliberText = m_ui_caliber_text;
    extrasWidgets.BadgeXmlIndex = WpnIconXmlIndex;
    extrasWidgets.FireModes = &FireModeTable;
    WeaponExtras.LoadFromXml(xml, extrasWidgets);
    LastScriptFlash = HudWeaponScript::Get().FlashRequest;

    if (m_back)
    {
        m_back_base_color = m_back->GetTextureColor();
    }
    if (m_bleeding)
    {
        m_bleeding_base_color = m_bleeding->GetTextureColor();
    }

    CaptureContextualBaseColors();

    xml.SetLocalRoot( stored_root );
}

void CUIHudStatesWnd::on_connected()
{
    Load_section();
    CaptureContextualBaseColors();
}

void CUIHudStatesWnd::Load_section()
{
    VERIFY( g_pGameLevel );
    if ( !Level().hud_zones_list )
    {
        Level().create_hud_zones_list();
        VERIFY( Level().hud_zones_list );
    }

//  m_actor_radia_factor = pSettings->r_float( "radiation_zone_detector", "actor_radia_factor" );
    Level().hud_zones_list->load( "all_zone_detector", "zone" );

    Load_section_type( ALife::infl_rad,     "radiation_zone_detector" );
    Load_section_type( ALife::infl_fire,    "fire_zone_detector" );
    Load_section_type( ALife::infl_acid,    "acid_zone_detector" );
    Load_section_type( ALife::infl_psi,     "psi_zone_detector" );
    Load_section_type( ALife::infl_electra, "electra_zone_detector" );  //no uistatic
}

void CUIHudStatesWnd::Load_section_type( ALife::EInfluenceType type, const char* section )
{
    if (!pSettings->section_exist(section))
    {
        return;
    }

    /*m_zone_max_power[type] = pSettings->r_float( section, "max_power" );
    if ( m_zone_max_power[type] <= 0.0f )
    {
        m_zone_max_power[type] = 1.0f;
    }*/
    m_zone_feel_radius[type] = pSettings->r_float( section, "zone_radius" );
    if ( m_zone_feel_radius[type] <= 0.0f )
    {
        m_zone_feel_radius[type] = 1.0f;
    }
    if ( m_zone_feel_radius_max < m_zone_feel_radius[type] )
    {
        m_zone_feel_radius_max = m_zone_feel_radius[type];
    }
    m_zone_threshold[type] = pSettings->r_float( section, "threshold" );
}

void CUIHudStatesWnd::Update()
{
    CActor* actor = Level().CurrentViewEntity() ? Level().CurrentViewEntity()->cast_actor() : nullptr;
    if ( !actor )
    {
        return;
    }

    UpdateContextualTriggers(actor);

    if (IsScriptHidden && HudWeaponScript::Get().Visible)
    {
        IsScriptHidden = false;
        for (CUIWindow* wnd : ScriptHiddenWindows)
        {
            wnd->Show(true);
        }
        ScriptHiddenWindows.clear();
    }

    const u32 flashRequest = HudWeaponScript::Get().FlashRequest;
    if (flashRequest != LastScriptFlash)
    {
        LastScriptFlash = flashRequest;
        TriggerWeaponContext();
        WeaponExtras.TriggerPunch();
    }

    UpdateHealth( actor );
    UpdateActiveItemInfo( actor );
    UpdateIndicators( actor );
    UpdateThreats( actor );

    UpdateZones();

    TickContextualDisplay();

    inherited::Update();

    ApplyContextualAlpha();
    UpdateWeaponExtras(actor);
    UpdateWeaponCaptions();
    ApplyVitalsAlpha();
    ApplyScriptVisibility();
}

void CUIHudStatesWnd::UpdateHealth( CActor* actor )
{
	if (m_ui_health_bar && !m_ui_health_bar->IsExpressionSystem)
    {
        float cur_health = actor->GetfHealth();
        m_ui_health_bar->SetProgressPos(HealthSteps.Pos(*m_ui_health_bar, cur_health));
        HealthTrail.Update(cur_health, HealthSteps);
        if (std::abs(cur_health - m_last_health) > m_health_blink)
        {
            m_last_health = cur_health;
            m_ui_health_bar->m_UIProgressItem.ResetColorAnimation();
        }
    }

    if (m_ui_stamina_bar && !m_ui_stamina_bar->IsExpressionSystem)
    {
        float cur_stamina = actor->conditions().GetPower();
        m_ui_stamina_bar->SetProgressPos(StaminaSteps.Pos(*m_ui_stamina_bar, cur_stamina));
        StaminaAlpha = StaminaVisibility.Update(cur_stamina);
        if (!actor->conditions().IsCantSprint())
        {
            m_ui_stamina_bar->m_UIProgressItem.ResetColorAnimation();
        }
    }

    if (m_ui_armor_bar && !m_ui_armor_bar->IsExpressionSystem)
    {
        float cur_armor = 0.f;
        if (actor->GetOutfit() != nullptr && actor->GetHelmet() != nullptr)
        {
            cur_armor = (actor->GetOutfit()->GetCondition() * 0.5f) + (actor->GetHelmet()->GetCondition() * 0.5f);
        }
        else if (actor->GetOutfit() != nullptr)
        {
            cur_armor = actor->GetOutfit()->GetCondition();
        }
        else if (actor->GetHelmet() != nullptr)
        {
            cur_armor = actor->GetHelmet()->GetCondition();
        }

        m_ui_armor_bar->SetProgressPos(ArmorSteps.Pos(*m_ui_armor_bar, cur_armor));
    }

    CCustomOutfit* outfit = actor->GetOutfit();
    CHelmet* helmet = actor->GetHelmet();
    if ((outfit || helmet) && m_static_armor && m_ui_armor_bar)
    {
        m_static_armor->Show(true);
        m_ui_armor_bar->Show(true);
    }
    else if (m_static_armor && m_ui_armor_bar)
    {
        m_static_armor->Show(false);
        m_ui_armor_bar->Show(false);
    }

    if (actor->conditions().BleedingSpeed() > 0.01f && m_bleeding)
    {
        m_bleeding->Show(true);
    }
    else if (m_bleeding)
    {
        m_bleeding->Show(false);
    }
    if (m_progress_self)
    {
        m_progress_self->SetPos(m_radia_self);
    }
}

void CUIHudStatesWnd::InitFireModeFromXml(CUIXml& xml)
{
    XML_NODE* fireModeNode = xml.NavigateToNode("static_fire_mode", 0);
    if (!fireModeNode)
    {
        return;
    }

    m_fire_mode = UIHelper::CreateStatic(xml, "static_fire_mode", this);
    m_ui_fire_mode_icon = UIHelper::CreateStatic(xml, "static_fire_mode", this);
    m_ui_fire_mode_icon->SetShader(InventoryUtilities::GetEquipmentIconsShader());
    m_ui_fire_mode_icon->Show(false);

    const char* mode = xml.ReadAttrib("static_fire_mode", 0, "mode", nullptr);
    if (mode && mode[0])
    {
        if (xr_strcmp(mode, "label") == 0)
        {
            XmlFireModeView = EFireModeView::Label;
        }
        else if (xr_strcmp(mode, "icon") == 0)
        {
            XmlFireModeView = EFireModeView::Icon;
        }
        else
        {
            XmlFireModeView = EFireModeView::Raw;
        }
    }
    else if (xml.ReadAttribInt("static_fire_mode", 0, "use_text_labels", 0) == 1)
    {
        XmlFireModeView = EFireModeView::Label;
    }
    else if (xml.ReadAttribInt("static_fire_mode", 0, "use_icon", 0) == 1)
    {
        XmlFireModeView = EFireModeView::Icon;
    }
    else
    {
        XmlFireModeView = EFireModeView::Raw;
    }

    if (XmlFireModeView == EFireModeView::Icon)
    {
        m_fire_mode->Show(false);
    }

    FireModeTable.LoadFromXml(xml, fireModeNode);
}

void CUIHudStatesWnd::InitWeaponBadgeFromXml(CUIXml& xml, CUIWindow* parent)
{
    const int wpnIconXmlIdx = PickStaticWpnIconXmlIndex(xml);
    WpnIconXmlIndex = wpnIconXmlIdx;
    m_ui_weapon_icon = UIHelper::Create3dStatic(xml, "static_wpn_icon", parent, false, wpnIconXmlIdx);
    if (m_ui_weapon_icon)
    {
        m_ui_weapon_icon->SetShader(InventoryUtilities::GetEquipmentIconsShader());
        if (xml.NavigateToNode("static_wpn_icon:ammo_text:text", wpnIconXmlIdx))
        {
            CUIXmlInit::InitText(xml, "static_wpn_icon:ammo_text:text", wpnIconXmlIdx, m_ui_weapon_icon);
        }
        m_ui_weapon_icon_rect = m_ui_weapon_icon->GetWndRect();
    }

    m_weapon_icon_show_weapon_name = (xml.ReadAttribInt("static_wpn_icon", wpnIconXmlIdx, "show_weapon_name", 0) != 0);

    const char* displayMode = xml.ReadAttrib("static_wpn_icon", wpnIconXmlIdx, "display_mode", nullptr);
    const bool isTextDisplay = displayMode && xr_strcmp(displayMode, "text") == 0;
    const char* mode = xml.ReadAttrib("static_wpn_icon", wpnIconXmlIdx, "mode", nullptr);
    if (mode && mode[0])
    {
        if (xr_strcmp(mode, "caliber") == 0)
        {
            XmlBadgeMode = EWpnIconHudMode::Caliber;
        }
        else if (xr_strcmp(mode, "ammo_text") == 0)
        {
            XmlBadgeMode = EWpnIconHudMode::AmmoText;
        }
        else
        {
            XmlBadgeMode = EWpnIconHudMode::Legacy;
        }
    }
    else if (xml.ReadAttribInt("static_wpn_icon", wpnIconXmlIdx, "caliber", 0) == 1)
    {
        XmlBadgeMode = EWpnIconHudMode::Caliber;
    }
    else
    {
        XmlBadgeMode = isTextDisplay ? EWpnIconHudMode::AmmoText : EWpnIconHudMode::Legacy;
    }

    const char* explicitCatalog = xml.ReadAttrib("static_wpn_icon", wpnIconXmlIdx, "hud_group_catalog", nullptr);
    if (!explicitCatalog || !explicitCatalog[0])
    {
        explicitCatalog = xml.ReadAttrib("static_wpn_icon", wpnIconXmlIdx, "caliber_config", nullptr);
    }
    if (explicitCatalog && explicitCatalog[0])
    {
        HudGroupCatalogFile = explicitCatalog;
    }
    else if (!HudAmmoClass::IsDefined())
    {
        HudGroupCatalogFile = "hud_group_catalog.xml";
    }

    if (m_ui_weapon_icon)
    {
        m_ui_caliber_text = UIHelper::CreateStatic(xml, "static_wpn_icon:caliber_text", m_ui_weapon_icon, false, wpnIconXmlIdx);
        m_ui_caliber_icon = UIHelper::CreateStatic(xml, "static_wpn_icon:caliber_icon", m_ui_weapon_icon, false, wpnIconXmlIdx);
        if (m_ui_caliber_text)
        {
            m_ui_caliber_text->Show(false);
        }
        if (m_ui_caliber_icon)
        {
            m_ui_caliber_icon->Show(false);
        }
    }

    if (XmlBadgeMode == EWpnIconHudMode::Caliber)
    {
        if (!m_ui_weapon_icon)
        {
            XmlBadgeMode = isTextDisplay ? EWpnIconHudMode::AmmoText : EWpnIconHudMode::Legacy;
        }
        else if (!EnsureHudGroupCatalog())
        {
            Msg("! Caliber HUD: cannot load [%s] (configs\\ui\\); falling back to ammo name text on weapon icon",
                HudGroupCatalogFile.c_str());
            XmlBadgeMode = EWpnIconHudMode::AmmoText;
        }
    }

    m_wpnIconHudMode = XmlBadgeMode;
}

bool CUIHudStatesWnd::EnsureHudGroupCatalog()
{
    if (m_hud_group_catalog)
    {
        return true;
    }
    if (IsHudGroupCatalogFailed)
    {
        return false;
    }

    CUIHudGroupCatalog* catalog = new CUIHudGroupCatalog();
    if (HudGroupCatalogFile.size())
    {
        catalog->Load(HudGroupCatalogFile.c_str());
    }
    if (!catalog->IsUsable())
    {
        xr_delete(catalog);
        IsHudGroupCatalogFailed = true;
        return false;
    }

    m_hud_group_catalog = catalog;
    return true;
}

CUIHudStatesWnd::EWpnIconHudMode CUIHudStatesWnd::ResolveBadgeMode() const
{
    switch (g_HudWeaponBadgeMode)
    {
    case 1:
        return EWpnIconHudMode::Legacy;
    case 2:
        return EWpnIconHudMode::AmmoText;
    case 3:
        return EWpnIconHudMode::Caliber;
    default:
        return XmlBadgeMode;
    }
}

CUIHudStatesWnd::EFireModeView CUIHudStatesWnd::ResolveFireModeView() const
{
    switch (g_HudWeaponFireModeView)
    {
    case 1:
        return EFireModeView::Raw;
    case 2:
        return EFireModeView::Label;
    case 3:
        return m_ui_fire_mode_icon ? EFireModeView::Icon : XmlFireModeView;
    default:
        return XmlFireModeView;
    }
}

void CUIHudStatesWnd::ApplyBadgeModeTransition()
{
    EWpnIconHudMode mode = ResolveBadgeMode();
    if (mode == EWpnIconHudMode::Caliber && (!m_ui_weapon_icon || !EnsureHudGroupCatalog()))
    {
        mode = XmlBadgeMode;
    }
    if (mode == m_wpnIconHudMode)
    {
        return;
    }

    HideCaliberHudWidgets();
    m_wpnIconHudMode = mode;
    if (m_ui_weapon_icon)
    {
        m_ui_weapon_icon->SetText("");
        m_ui_weapon_icon->SetVisual(nullptr);
        m_ui_weapon_icon->TextureOn();
        m_ui_weapon_icon->SetTextureColor(color_rgba(255, 255, 255, 255));
    }
}

void CUIHudStatesWnd::HideCaliberHudWidgets()
{
    if (m_ui_caliber_text)
    {
        m_ui_caliber_text->Show(false);
    }
    if (m_ui_caliber_icon)
    {
        m_ui_caliber_icon->Show(false);
    }
    if (!m_ui_caliber_text && m_ui_weapon_icon && m_wpnIconHudMode == EWpnIconHudMode::Caliber)
    {
        m_ui_weapon_icon->SetText("");
    }
}

void CUIHudStatesWnd::HideFireModeWidgets()
{
    if (m_fire_mode)
    {
        m_fire_mode->Show(false);
    }
    if (m_ui_fire_mode_icon)
    {
        m_ui_fire_mode_icon->Show(false);
    }
}

void CUIHudStatesWnd::HideLegacyAmmoWidgets(bool includeSign)
{
    for (CUIStatic* wnd : {m_ui_weapon_cur_ammo, m_ui_weapon_fmj_ammo, m_ui_weapon_ap_ammo, m_ui_weapon_third_ammo, m_ui_grenade})
    {
        if (wnd)
        {
            wnd->Show(false);
        }
    }
    if (includeSign && m_ui_weapon_sign_ammo)
    {
        m_ui_weapon_sign_ammo->Show(false);
    }
}

void CUIHudStatesWnd::HideAdaptiveAmmoWidgets()
{
    for (CUIStatic* wnd : {m_ui_adaptive_clip, m_ui_adaptive_total})
    {
        if (wnd)
        {
            wnd->SetText("");
            wnd->Show(false);
        }
    }
}

void CUIHudStatesWnd::UpdateCaliberHudForItem(CInventoryItem* item)
{
    if (m_wpnIconHudMode != EWpnIconHudMode::Caliber || !m_hud_group_catalog)
    {
        return;
    }

    CWeapon* wpn = item ? item->cast_weapon() : nullptr;
    if (!wpn || wpn->cast_weapon_knife() || wpn->cast_weapon_binoculars() || wpn->m_ammoTypes.empty())
    {
        HideCaliberHudWidgets();
        return;
    }

    const u8 ammoType = wpn->GetAmmoType();
    if (ammoType >= wpn->m_ammoTypes.size())
    {
        HideCaliberHudWidgets();
        return;
    }

    SHudItemBadge badge;
    if (!m_hud_group_catalog->Resolve(wpn->m_ammoTypes[ammoType], badge) ||
        !ApplyCaliberCatalogWeaponRow(badge, m_ui_caliber_text, m_ui_weapon_icon, m_ui_caliber_icon))
    {
        HideCaliberHudWidgets();
        return;
    }

    if (badge.Group && m_ui_caliber_icon)
    {
        SetWeaponContextTexture(m_ui_caliber_icon, badge.Group->IconSvg.size() ? color_rgba(255, 255, 255, 255) : badge.Group->Tint);
    }
}

CUIHudStatesWnd::EHudItemKind CUIHudStatesWnd::ClassifyHudItem(CInventoryItem* item) const
{
    if (!item)
    {
        return EHudItemKind::None;
    }
    if (item->cast_bolt() || item->cast_custom_detector() ||
        (m_use_adaptive_ammo_widget && (item->cast_weapon_knife() || item->cast_weapon_binoculars())))
    {
        return EHudItemKind::Gadget;
    }
    if (item->cast_weapon_knife())
    {
        return EHudItemKind::Knife;
    }
    if (item->cast_grenade())
    {
        return EHudItemKind::Grenade;
    }
    CWeapon* weapon = item->cast_weapon();
    if (weapon && !weapon->cast_weapon_binoculars())
    {
        return EHudItemKind::Firearm;
    }
    return EHudItemKind::Other;
}

void CUIHudStatesWnd::UpdateAmmoReserveCounters(const CWeaponMagazined* Weapon)
{
	const u8 ActiveAmmoType = Weapon ? Weapon->AmmoType.MagazineType : u8(CWeapon::undefined_ammo_type);
	const bool ShowPrimaryCounters = m_wpnIconHudMode != EWpnIconHudMode::Caliber;
	const bool GroupReserves = GroupAmmoReserves && ShowPrimaryCounters && Weapon;
	const char* FirstReserve = m_item_info.fmj_ammo.c_str();
	const char* SecondReserve = m_item_info.ap_ammo.c_str();
	string32 ActiveReserveText = {};
	string32 AlternativeReserveText = {};

	if (GroupReserves && xr_strcmp(m_item_info.total_ammo.c_str(), "∞") != 0)
	{
		// The reserve counters track the primary weapon in both firing modes.
		const auto& AmmoTypes = Weapon->getAmmoTypes(false);
		const u8 PrimaryAmmoType = Weapon->GetAmmoType(false);
		if (PrimaryAmmoType < AmmoTypes.size())
		{
			xr_sprintf(ActiveReserveText, "%d", Weapon->GetAmmoCount_forType(AmmoTypes[PrimaryAmmoType]));
			int AlternativeReserve = 0;
			for (u32 Index = 0; Index < AmmoTypes.size(); ++Index)
			{
				if (Index != PrimaryAmmoType)
				{
					AlternativeReserve += Weapon->GetAmmoCount_forType(AmmoTypes[Index]);
				}
			}
			if (AmmoTypes.size() > 1)
			{
				xr_sprintf(AlternativeReserveText, "%d", AlternativeReserve);
			}
			FirstReserve = ActiveReserveText;
			SecondReserve = AlternativeReserveText;
		}
	}

	const auto SetCounter = [this](CUIStatic* Counter, bool Visible, const char* Text, bool Active)
	{
		if (Counter)
		{
			Counter->Show(Visible);
			if (Visible)
			{
				Counter->SetText(Text);
				Counter->SetTextColor(Active ? m_ui_weapon_ammo_color_active : m_ui_weapon_ammo_color_inactive);
			}
		}
	};

	const bool HighlightFirstReserve = GroupReserves ? !Weapon->IsGrenadeMode() : ActiveAmmoType == 0;
	SetCounter(m_ui_weapon_fmj_ammo, ShowPrimaryCounters, FirstReserve, HighlightFirstReserve);
	SetCounter(m_ui_weapon_ap_ammo, ShowPrimaryCounters, SecondReserve, !GroupReserves && ActiveAmmoType == 1);
	SetCounter(m_ui_weapon_third_ammo, !GroupReserves, m_item_info.third_ammo.c_str(), ActiveAmmoType == 2);
}

void CUIHudStatesWnd::UpdateActiveItemInfo(CActor* actor)
{
    ApplyBadgeModeTransition();

    PIItem item = actor->inventory().ActiveItem();
    const EHudItemKind kind = ClassifyHudItem(item);
	if (GadgetText && kind != EHudItemKind::Gadget)
	{
		GadgetText->Show(false);
	}
    switch (kind)
    {
    case EHudItemKind::None:
        ShowNoActiveItem();
        break;
    case EHudItemKind::Gadget:
        ShowGadgetItem(*item);
        break;
    case EHudItemKind::Knife:
        ShowKnifeItem(*item);
        break;
    default:
        ShowEquippedItem(*item, kind);
        break;
    }
}

void CUIHudStatesWnd::ShowNoActiveItem()
{
    if (m_ui_weapon_icon)
    {
        m_ui_weapon_icon->Show(false);
    }
    HideCaliberHudWidgets();
    HideLegacyAmmoWidgets(true);
    HideAdaptiveAmmoWidgets();
    HideFireModeWidgets();
    if (m_static_weapon)
    {
        m_static_weapon->SetText("");
    }
}

void CUIHudStatesWnd::ShowGadgetItem(CInventoryItem& item)
{
    if (m_ui_weapon_icon)
    {
        m_ui_weapon_icon->SetText("");
        m_ui_weapon_icon->SetVisual(nullptr);
        m_ui_weapon_icon->TextureOff();
        m_ui_weapon_icon->SetTextureColor(color_rgba(255, 255, 255, 0));
        m_ui_weapon_icon->Show(true);
    }

    HideFireModeWidgets();
    HideLegacyAmmoWidgets(true);
    HideAdaptiveAmmoWidgets();
    HideCaliberHudWidgets();

    if (m_wpnIconHudMode == EWpnIconHudMode::Caliber && m_hud_group_catalog && m_ui_weapon_icon)
    {
        ApplyCaliberCatalogGadgetLine(*m_hud_group_catalog,
            item.m_section_id,
            GadgetText ? GadgetText : m_ui_caliber_text,
            m_ui_weapon_icon,
            m_ui_caliber_icon,
            item.NameShort());
    }
	else if (GadgetText)
	{
		GadgetText->Show(false);
	}

    if (m_static_weapon)
    {
        m_static_weapon->SetText(GadgetText && GadgetText->IsShown() ? "" : item.NameShort());
    }
}

void CUIHudStatesWnd::ShowKnifeItem(CInventoryItem& item)
{
    m_item_info.clear();
    if (m_ui_weapon_icon)
    {
        m_ui_weapon_icon->TextureOn();
        m_ui_weapon_icon->SetText("");
        m_ui_weapon_icon->SetTextureColor(color_rgba(255, 255, 255, 255));
        SetAmmoIcon(item.m_section_id);
    }
    if (m_static_weapon)
    {
        m_static_weapon->SetText(item.NameShort());
    }

    HideFireModeWidgets();
    HideLegacyAmmoWidgets(true);
    HideAdaptiveAmmoWidgets();
    HideCaliberHudWidgets();
}

void CUIHudStatesWnd::ShowEquippedItem(CInventoryItem& item, EHudItemKind kind)
{
    if (m_b_force_update)
    {
        if (item.cast_weapon())
        {
            item.cast_weapon()->ForceUpdateAmmo();
        }
        m_b_force_update = false;
    }

    item.GetBriefInfo(m_item_info);

    if (m_static_weapon)
    {
        string256 ammoName;
        if (m_item_info.fire_mode.size())
        {
            xr_sprintf(ammoName, sizeof(ammoName), "%s (%s)", m_item_info.name.c_str(), m_item_info.fire_mode.c_str());
        }
        else
        {
            xr_sprintf(ammoName, "%s", m_item_info.name.c_str());
        }
        m_static_weapon->SetText(ammoName);
    }

    UpdateFireModeWidgets(item);
    UpdateWeaponBadge(item);

    if (m_use_adaptive_ammo_widget && m_ui_adaptive_clip && m_ui_adaptive_total)
    {
        UpdateAdaptiveAmmo(item, kind);
        return;
    }

    UpdateLegacyAmmo(item);
    UpdateCaliberHudForItem(&item);
}

shared_str CUIHudStatesWnd::ResolveFireModeCode(CInventoryItem& item) const
{
    CWeaponMagazinedWGrenade* wpnGL = item.cast_weapon_magazined_w_grenade();
    if (wpnGL && wpnGL->m_bGrenadeMode && FireModeTable.HasGrenadeLauncher())
    {
        return HudFireMode::GrenadeLauncherCode;
    }
    return m_item_info.fire_mode;
}

void CUIHudStatesWnd::UpdateFireModeWidgets(CInventoryItem& item)
{
    if (!m_fire_mode)
    {
        return;
    }

    const shared_str code = ResolveFireModeCode(item);
    const EFireModeView view = ResolveFireModeView();
    if (view == EFireModeView::Icon && m_ui_fire_mode_icon)
    {
        shared_str iconName;
        if (FireModeTable.FindIcon(code, iconName) && CUITextureMaster::ItemExist(iconName.c_str()))
        {
            m_ui_fire_mode_icon->InitTexture(iconName.c_str());
            m_ui_fire_mode_icon->SetStretchTexture(true);
            m_ui_fire_mode_icon->Show(true);
            m_fire_mode->Show(false);
            return;
        }
    }

    shared_str labelId;
    if (view == EFireModeView::Label && code.size() && g_pStringTable && FireModeTable.FindLabel(code, labelId))
    {
        m_fire_mode->SetText(g_pStringTable->translate(labelId).c_str());
    }
    else
    {
        m_fire_mode->SetText(code.c_str());
    }
    m_fire_mode->Show(true);
    if (m_ui_fire_mode_icon)
    {
        m_ui_fire_mode_icon->Show(false);
    }
}

void CUIHudStatesWnd::UpdateWeaponBadge(CInventoryItem& item)
{
    if (!m_ui_weapon_icon)
    {
        return;
    }

    if (m_wpnIconHudMode == EWpnIconHudMode::AmmoText)
    {
        shared_str displayText;
        CWeapon* weapon = item.cast_weapon();
        if (item.cast_weapon_binoculars() || item.cast_grenade() || item.cast_bolt())
        {
            displayText._set(item.NameShort());
        }
        else if (weapon)
        {
            if (m_weapon_icon_show_weapon_name)
            {
                displayText._set(item.NameShort());
            }
            else if (weapon->m_ammoTypes.size() > 0)
            {
                const u8 currAmmoType = weapon->GetAmmoType();
                if (currAmmoType < weapon->m_ammoTypes.size())
                {
                    const char* ammoSection = weapon->m_ammoTypes[currAmmoType].c_str();
                    if (pSettings->section_exist(ammoSection))
                    {
                        const shared_str invNameShortId = pSettings->r_string(ammoSection, "inv_name_short");
                        displayText._set(g_pStringTable->translate(invNameShortId));
                    }
                }
            }
        }

        if (displayText.size())
        {
            m_ui_weapon_icon->SetTextureColor(color_rgba(255, 255, 255, 0));
            m_ui_weapon_icon->SetText(displayText.c_str());
            m_ui_weapon_icon->Show(true);
        }
        else
        {
            m_ui_weapon_icon->Show(false);
        }
        return;
    }

    if (m_wpnIconHudMode == EWpnIconHudMode::Caliber)
    {
        m_ui_weapon_icon->SetText("");
        m_ui_weapon_icon->SetVisual(nullptr);
        m_ui_weapon_icon->TextureOff();
        m_ui_weapon_icon->SetTextureColor(color_rgba(255, 255, 255, 0));
        m_ui_weapon_icon->Show(true);
        return;
    }

    m_ui_weapon_icon->TextureOn();
    m_ui_weapon_icon->SetText("");
    m_ui_weapon_icon->SetTextureColor(color_rgba(255, 255, 255, 255));
    SetAmmoIcon(m_item_info.icon.c_str());
}

void CUIHudStatesWnd::UpdateAdaptiveAmmo(CInventoryItem& item, EHudItemKind kind)
{
    if (kind == EHudItemKind::Grenade)
    {
        SHudAmmoCount count;
        count.Clip = 1;
        count.TotalInfinity = (xr_strcmp(m_item_info.cur_ammo.c_str(), "∞") == 0);
        count.Total = m_item_info.cur_ammo.size() ? std::max(atoi(m_item_info.cur_ammo.c_str()), 0) : 0;
        SetAdaptiveAmmoText(count);
        HideLegacyAmmoWidgets(false);
        HideCaliberHudWidgets();
        return;
    }

    if (kind == EHudItemKind::Firearm)
    {
        SHudAmmoCount count;
        ComputeFirearmAmmo(item, count);
        SetAdaptiveAmmoText(count);
        HideLegacyAmmoWidgets(false);
        UpdateCaliberHudForItem(&item);
        return;
    }

    HideAdaptiveAmmoWidgets();
    HideCaliberHudWidgets();
}

void CUIHudStatesWnd::ComputeFirearmAmmo(CInventoryItem& item, SHudAmmoCount& outCount) const
{
    bool isMagazineReserve = false;
    int magazineSize = 0;

    CWeaponMagazinedWGrenade* wpnGL = item.cast_weapon_magazined_w_grenade();
    if (wpnGL && wpnGL->m_bGrenadeMode)
    {
        outCount.ClipInfinity = (xr_strcmp(m_item_info.cur_ammo.c_str(), "∞") == 0);
        outCount.TotalInfinity = (xr_strcmp(m_item_info.grenade.c_str(), "∞") == 0);
        if (!outCount.ClipInfinity)
        {
            outCount.Clip = m_item_info.cur_ammo.size() ? atoi(m_item_info.cur_ammo.c_str()) : 0;
        }
        if (!outCount.TotalInfinity)
        {
            outCount.Total = m_item_info.grenade.size() ? atoi(m_item_info.grenade.c_str()) : 0;
        }
    }
    else if (CWeaponMagazined* wpnM = item.cast_weapon_magazined())
    {
        outCount.ClipInfinity = (xr_strcmp(m_item_info.cur_ammo.c_str(), "∞") == 0);
        if (!outCount.ClipInfinity)
        {
            if (m_item_info.cur_ammo.size())
            {
                outCount.Clip = atoi(m_item_info.cur_ammo.c_str());
            }
            else
            {
                outCount.Clip = wpnM->GetAmmoElapsed() + wpnM->GetAmmoChamberElapsed();
            }
        }

        const char* ammoStr = nullptr;
        if (wpnM->AmmoType.MagazineType == 0 && m_item_info.fmj_ammo.size())
        {
            ammoStr = m_item_info.fmj_ammo.c_str();
        }
        else if (wpnM->AmmoType.MagazineType == 1 && m_item_info.ap_ammo.size())
        {
            ammoStr = m_item_info.ap_ammo.c_str();
        }
        else if (wpnM->AmmoType.MagazineType == 2 && m_item_info.third_ammo.size())
        {
            ammoStr = m_item_info.third_ammo.c_str();
        }
        if (ammoStr)
        {
            outCount.TotalInfinity = (xr_strcmp(ammoStr, "∞") == 0);
            if (!outCount.TotalInfinity)
            {
                outCount.Total = atoi(ammoStr);
            }
        }

        isMagazineReserve = IsMagazineReserve();
        magazineSize = wpnM->GetAmmoMagSize();
        outCount.Chamber = wpnM->GetAmmoChamberElapsed();
    }

    if (CWeapon* weapon = item.cast_weapon())
    {
        outCount.MagSize = weapon->GetAmmoMagSize();
    }

    outCount.Clip = std::max(outCount.Clip, 0);
    outCount.Total = std::max(outCount.Total, 0);

    if (isMagazineReserve && !outCount.TotalInfinity && magazineSize > 0)
    {
        outCount.Total = (outCount.Total + magazineSize - 1) / magazineSize;
        outCount.IsMags = true;
    }
}

bool CUIHudStatesWnd::IsMagazineReserve() const
{
    if (g_HudWeaponAmmoReserve == 1)
    {
        return false;
    }
    if (g_HudWeaponAmmoReserve == 2)
    {
        return true;
    }
    return XmlAmmoReserve == EAmmoReserveView::Mags;
}

void CUIHudStatesWnd::SetAdaptiveAmmoText(const SHudAmmoCount& count)
{
    string64 clipBuf;
    string64 totalBuf;
    const bool hasSeparator = m_adaptive_total_separator[0] != 0;

    if (count.ClipInfinity)
    {
        xr_strcpy(clipBuf, "∞");
    }
    else
    {
        xr_sprintf(clipBuf, "%d", count.Clip);
    }

    if (count.TotalInfinity)
    {
        if (hasSeparator)
        {
            xr_sprintf(totalBuf, "%s %s", m_adaptive_total_separator, "∞");
        }
        else
        {
            xr_strcpy(totalBuf, "∞");
        }
    }
    else if (hasSeparator)
    {
        xr_sprintf(totalBuf, "%s %d", m_adaptive_total_separator, count.Total);
    }
    else
    {
        xr_sprintf(totalBuf, "%d", count.Total);
    }

    if (count.IsMags && MagsSuffix.size())
    {
        xr_strcat(totalBuf, " ");
        xr_strcat(totalBuf, g_pStringTable->translate(MagsSuffix).c_str());
    }

    m_ui_adaptive_clip->SetText(clipBuf);
    m_ui_adaptive_clip->Show(true);
    m_ui_adaptive_total->SetText(totalBuf);
    m_ui_adaptive_total->Show(true);
}

void CUIHudStatesWnd::UpdateLegacyAmmo(CInventoryItem& item)
{
    if (m_ui_weapon_cur_ammo)
    {
        m_ui_weapon_cur_ammo->Show(true);
        m_ui_weapon_cur_ammo->SetText(m_item_info.cur_ammo.c_str());
    }

	UpdateAmmoReserveCounters(item.cast_weapon_magazined());

    if (m_ui_weapon_sign_ammo)
    {
        if (m_item_info.cur_ammo.size())
        {
            string64 temp;
            if (item.cast_missile() && item.cast_missile()->cast_grenade())
            {
                xr_sprintf(temp, "%s", m_item_info.cur_ammo.c_str());
            }
            else
            {
                xr_sprintf(temp, "%s/%s", m_item_info.cur_ammo.c_str(), m_item_info.total_ammo.c_str());
            }
            m_ui_weapon_sign_ammo->Show(true);
            m_ui_weapon_sign_ammo->SetText(temp);
        }
        else
        {
            m_ui_weapon_sign_ammo->Show(false);
        }
    }

    if (m_ui_grenade)
    {
        m_ui_grenade->Show(true);
        m_ui_grenade->SetText(m_item_info.grenade.c_str());

        CWeaponMagazinedWGrenade* wpn = item.cast_weapon_magazined_w_grenade();
        m_ui_grenade->SetTextColor((wpn && wpn->m_bGrenadeMode) ? m_ui_weapon_ammo_color_active : m_ui_weapon_ammo_color_inactive);
    }
}

void CUIHudStatesWnd::SetAmmoIcon(const shared_str& sect_name)
{
    if (!m_ui_weapon_icon)
    {
		return;
    }

    if (!sect_name.size())
    {
        m_ui_weapon_icon->Show(false);
        return;
    }
    m_ui_weapon_icon->Show(true);

    InventoryUtilities::InventoryIconParams icons_struct =
        InventoryUtilities::GetInventoryIconParams(sect_name.c_str());
	static const bool enable3DIcons = EngineExternal()[EEngineExternalGame::Enable3DIcons];
	if (enable3DIcons)
    {
        m_ui_weapon_icon->SetVisual(icons_struct._3d_static_visual);
        m_ui_weapon_icon->SetXYZ(icons_struct._3d_static_rotate);
        m_ui_weapon_icon->SetScaleFactor(icons_struct._3d_static_scale);
        m_ui_weapon_icon->SetIconOffset(icons_struct.IconOffset);
    }
    else
    {
        m_ui_weapon_icon->SetVisual(nullptr);
    }

    Frect texture_rect;
    float scaleIcon = icons_struct.scaleIcon;
    texture_rect.x1 = icons_struct.inv_grid_x * INV_GRID_WIDTH(scaleIcon);
    texture_rect.y1 = icons_struct.inv_grid_y * INV_GRID_HEIGHT(scaleIcon);
    texture_rect.x2 = icons_struct.inv_grid_width * INV_GRID_WIDTH(scaleIcon);
    texture_rect.y2 = icons_struct.inv_grid_height * INV_GRID_HEIGHT(scaleIcon);
    texture_rect.rb.add             (texture_rect.lt);
    m_ui_weapon_icon->GetUIStaticItem().SetTextureRect(texture_rect);
    m_ui_weapon_icon->SetStretchTexture(true);

    if (enable3DIcons)
    {
        m_ui_weapon_icon->SetVisual(icons_struct._3d_static_visual);

        m_ui_weapon_icon->SetScaleFactor(icons_struct._3d_static_scale);
        m_ui_weapon_icon->SetIconOffset(icons_struct.IconOffset);
        Fvector fRot = icons_struct._3d_static_rotate;
        m_ui_weapon_icon->SetXYZ(fRot);
    }
    else
    {
        m_ui_weapon_icon->SetVisual(nullptr);
    }

    m_ui_weapon_icon->SetShader(InventoryUtilities::GetEquipmentIconsShader(icons_struct.icons_texture));

    float h = texture_rect.height() * EngineExternal().GetWeaponIconScaling();
    float w = texture_rect.width() * EngineExternal().GetWeaponIconScaling();

    // now perform only width scale for ammo, which (W)size >2
    if (texture_rect.width() > 2.01f * INV_GRID_WIDTH(scaleIcon))
    {
        w = INV_GRID_WIDTH(scaleIcon) * 1.5f;
    }

    m_ui_weapon_icon->SetWidth(w * UI().get_current_kx() / scaleIcon);
    m_ui_weapon_icon->SetHeight(h / scaleIcon);
}
// ------------------------------------------------------------------------------------------------
void CUIHudStatesWnd::UpdateZones()
{
    //float actor_radia = m_actor->conditions().GetRadiation() * m_actor_radia_factor;
    //m_radia_hit = _max( m_zone_cur_power[it_rad], actor_radia );

    CActor* actor = Level().CurrentViewEntity() ? Level().CurrentViewEntity()->cast_actor() : nullptr;
    if ( !actor )
    {
        return;
    }
    CPda* const pda = actor->GetPDA();
    if (pda)
    {
        for (CObject* O : pda->feel_touch)
        {
            CBaseMonster* monster = O&&O->cast_game_object() ? O->cast_game_object()->cast_base_monster() : nullptr;
            if (!monster || !monster->g_Alive())
            {
                continue;
            }

            monster->play_detector_sound();
        }
    }


    m_radia_self = actor->conditions().GetRadiation();

    float zone_max_power = actor->conditions().GetZoneMaxPower(ALife::infl_rad);
    float power          = actor->conditions().GetInjuriousMaterialDamage();
    power = power / zone_max_power;
    clamp( power, 0.0f, 1.1f );
    if ( m_zone_cur_power[ALife::infl_rad] < power )
    {
        m_zone_cur_power[ALife::infl_rad] = power;
    }
    m_radia_hit = m_zone_cur_power[ALife::infl_rad];

/*  if ( Device.dwFrame % 20 == 0 )
    {
        Msg(" self = %.2f   hit = %.2f", m_radia_self, m_radia_hit );
    }*/
    float detectRadZonePower = std::max(actor->conditions().m_fRadiationZonePower, power * 10);
    if (m_arrow)
    {
        m_arrow->SetNewValue(detectRadZonePower);
    }
    if (m_arrow_shadow && m_arrow)
    {
        m_arrow_shadow->SetPos( m_arrow->GetPos() );
    }
/*
    power = actor->conditions().GetPsy();
    clamp( power, 0.0f, 1.1f );
    if ( m_zone_cur_power[ALife::infl_psi] < power )
    {
        m_zone_cur_power[ALife::infl_psi] = power;
    }
*/

    if ( !Level().hud_zones_list )
    {
        return;
    }

    for (int i = 0; i < ALife::infl_max_count; ++i)
    {
        if ( Device.fTimeDelta < 1.0f )
        {
            m_zone_cur_power[i] *= 0.9f * (1.0f - Device.fTimeDelta);
        }
        if ( m_zone_cur_power[i] < 0.01f )
        {
            m_zone_cur_power[i] = 0.0f;
        }
    }

    Fvector posf;
    posf.set(Level().CurrentControlEntity()->Position());
    Level().hud_zones_list->feel_touch_update( posf, m_zone_feel_radius_max );

    if ( Level().hud_zones_list->m_ItemInfos.size() == 0 )
    {
        return;
    }

    CZoneList::ItemsMapIt itb   = Level().hud_zones_list->m_ItemInfos.begin();
    CZoneList::ItemsMapIt ite   = Level().hud_zones_list->m_ItemInfos.end();
    for ( ; itb != ite; ++itb )
    {
        CAnomalyZone*       pZone = itb->first;
        ITEM_INFO&          zone_info = itb->second;
        ITEM_TYPE*          zone_type = zone_info.curr_ref;

        ALife::EHitType         hit_type = pZone->GetHitType();
        ALife::EInfluenceType   z_type = get_indik_type( hit_type );
/*      if ( z_type == indik_type_max )
        {
            continue;
        }
*/

        Fvector P           = Level().CurrentControlEntity()->Position();
        P.y                 -= 0.5f;
        float dist_to_zone  = 0.0f;
        float rad_zone      = 0.0f;
        pZone->CalcDistanceTo( P, dist_to_zone, rad_zone );
        clamp( dist_to_zone, 0.0f, flt_max * 0.5f );

        float fRelPow = ( dist_to_zone / (rad_zone + ((z_type==ALife::infl_max_count) ? 5.0f : m_zone_feel_radius[z_type]) + 0.1f) ) - 0.1f;

        zone_max_power = actor->conditions().GetZoneMaxPower(z_type);
        power = pZone->Power( dist_to_zone, rad_zone );
        //power = power / zone_max_power;
        clamp( power, 0.0f, 1.1f );

        if ( (z_type!=ALife::infl_max_count) && (m_zone_cur_power[z_type] < power) ) //max
        {
            m_zone_cur_power[z_type] = power;
        }

        if ( dist_to_zone < rad_zone + 0.9f * ((z_type==ALife::infl_max_count)?5.0f:m_zone_feel_radius[z_type]) )
        {
            fRelPow *= 0.6f;
            if ( dist_to_zone < rad_zone )
            {
                fRelPow *= 0.3f;
                fRelPow *= ( 2.5f - 2.0f * power ); // звук зависит от силы зоны
            }
        }
        clamp( fRelPow, 0.0f, 1.0f );

        //определить текущую частоту срабатывания сигнала
        zone_info.cur_period = zone_type->freq.x + (zone_type->freq.y - zone_type->freq.x) * (fRelPow * fRelPow);

        if (zone_info.snd_time > zone_info.cur_period)
        {
            zone_info.snd_time = 0.0f;

            bool UseTochSound = true;
            if (m_isZoneTouch)
            {
                luabind::functor<bool> funct;
                R_ASSERT2(ai().script_engine().functor(m_onZoneTouch, funct), "Not found callback: OnZoneTouch");
                UseTochSound = funct(pZone->lua_game_object());
            }

            if (UseTochSound)
            {
                HUD_SOUND_ITEM::PlaySound(zone_type->detect_snds, Fvector().set(0, 0, 0), nullptr, true, false);

                if (hit_type == ALife::eHitTypeRadiation && actor->GetStateEffects())
                {
                    actor->GetStateEffects()->OnGeigerClick(1.0f - fRelPow);
                }
            }
        }
        else
        {
            zone_info.snd_time += Device.fTimeDelta;
        }
    }
}

void CUIHudStatesWnd::UpdateIndicators( CActor* actor )
{
    if (m_fake_indicators_update)
    {
        return;
    }

    UpdateSatiety(actor);
	UpdateThirst(actor);
	UpdateSleepiness(actor);
	UpdateIntoxication(actor);

    for ( int i = 0; i < it_max ; ++i ) // it_max = ALife::infl_max_count-1
    {
        if (!m_indik[i])
        {
            return;
        }

        UpdateIndicatorType( actor, (ALife::EInfluenceType)i );
    }
}

void CUIHudStatesWnd::UpdateSatiety(CActor* actor) 
{
    float satiety = actor->conditions().GetSatiety();
    float satiety_critical = actor->conditions().SatietyCritical();
    float satiety_koef = (satiety - satiety_critical) / (satiety >= satiety_critical ? 1 - satiety_critical : satiety_critical);

    if (m_ind_starvation && satiety_koef > 0.5)
    {
        m_ind_starvation->SetTextureColor(color_rgba(255, 255, 255, 255));
    }
    else if (m_ind_starvation)
    {
        if (satiety_koef > 0.0f)
        {
            m_ind_starvation->SetTextureColor(color_rgba(0, 255, 0, 255));
        }
        else if (satiety_koef > -0.5f) 
        {
            m_ind_starvation->SetTextureColor(color_rgba(255, 255, 0, 255));
        }
        else 
        {
            m_ind_starvation->SetTextureColor(color_rgba(255, 0, 0, 255));
        }
    }
}

void CUIHudStatesWnd::UpdateThirst(CActor* actor)
{
	const static bool EnableThirst = EngineExternal()[EEngineExternalGame::EnableThirst];
    if (!EnableThirst)
    {
		return;
    }

	float thirst = actor->conditions().GetThirst();
	float thirst_critical = actor->conditions().ThirstCritical();
	float thirst_koef = (thirst - thirst_critical) / (thirst >= thirst_critical ? 1 - thirst_critical : thirst_critical);

	if (m_ind_thirst && thirst_koef > 0.5)
	{
		m_ind_thirst->SetTextureColor(color_rgba(255, 255, 255, 255));
	}
	else if (m_ind_thirst)
	{
		if (thirst_koef > 0.0f)
		{
			m_ind_thirst->SetTextureColor(color_rgba(0, 255, 0, 255));
		}
		else if (thirst_koef > -0.5f)
		{
			m_ind_thirst->SetTextureColor(color_rgba(255, 255, 0, 255));
		}
		else
		{
			m_ind_thirst->SetTextureColor(color_rgba(255, 0, 0, 255));
		}
	}
}

void CUIHudStatesWnd::UpdateSleepiness(CActor* actor)
{
	const static bool EnableSleepiness = EngineExternal()[EEngineExternalGame::EnableSleepiness];
	if (!EnableSleepiness)
    {
		return;
    }

	float sleepiness = actor->conditions().GetSleepiness();
	float sleepiness_critical = actor->conditions().SleepinessCritical();
	float sleepiness_koef = (sleepiness - sleepiness_critical) / (sleepiness >= sleepiness_critical ? 1 - sleepiness_critical : sleepiness_critical);

	if (m_ind_sleepiness && sleepiness_koef > 0.5)
	{
		m_ind_sleepiness->SetTextureColor(color_rgba(255, 255, 255, 255));
	}
	else if (m_ind_sleepiness)
	{
		if (sleepiness_koef > 0.0f)
		{
			m_ind_sleepiness->SetTextureColor(color_rgba(0, 255, 0, 255));
		}
		else if (sleepiness_koef > -0.5f)
		{
			m_ind_sleepiness->SetTextureColor(color_rgba(255, 255, 0, 255));
		}
		else
		{
			m_ind_sleepiness->SetTextureColor(color_rgba(255, 0, 0, 255));
		}
	}
}

void CUIHudStatesWnd::UpdateIntoxication(CActor* actor)
{
	const static bool EnableMedIntoxication = EngineExternal()[EEngineExternalGame::EnableMedIntoxication];
	if (!EnableMedIntoxication)
	{
		return;
	}

	float intoxication = actor->conditions().GetIntoxication();
	float intoxication_critical = actor->conditions().IntoxicationCritical();
	float intoxication_koef = (intoxication - intoxication_critical) / (intoxication >= intoxication_critical ? 1 - intoxication_critical : intoxication_critical);

	if (m_ind_intoxication && intoxication_koef > 0.5)
	{
		m_ind_intoxication->SetTextureColor(color_rgba(255, 255, 255, 255));
	}
	else if (m_ind_intoxication)
	{
		if (intoxication_koef > 0.0f)
		{
			m_ind_intoxication->SetTextureColor(color_rgba(0, 255, 0, 255));
		}
		else if (intoxication_koef > -0.5f)
		{
			m_ind_intoxication->SetTextureColor(color_rgba(255, 255, 0, 255));
		}
		else
		{
			m_ind_intoxication->SetTextureColor(color_rgba(255, 0, 0, 255));
		}
	}
}

void CUIHudStatesWnd::UpdateIndicatorType( CActor* actor, ALife::EInfluenceType type )
{
    if ( type < ALife::infl_rad || ALife::infl_psi < type )
    {
        VERIFY2( 0, "Failed EIndicatorType for CStatic!" );
        return;
    }
    if (!m_indik[type])
    {
        return;
    }

    constexpr u32 c_white  = color_rgba( 255, 255, 255, 255 );
    constexpr u32 c_green  = color_rgba( 0, 255, 0, 255 );
    constexpr u32 c_yellow = color_rgba( 255, 255, 0, 255 );
    constexpr u32 c_red    = color_rgba( 255, 0, 0, 255 );

    const char* texture = "";
    string256 str;
    switch (type)
    {
        case ALife::infl_rad: texture = "ui_inGame2_triangle_Radiation_"; break;
        case ALife::infl_fire: texture = "ui_inGame2_triangle_Fire_"; break;
        case ALife::infl_acid: texture = "ui_inGame2_triangle_Biological_"; break;
        case ALife::infl_psi: texture = "ui_inGame2_triangle_Psy_"; break;
        default: NODEFAULT;
    }
    float           hit_power = m_zone_cur_power[type];
    ALife::EHitType hit_type  = m_zone_hit_type[type];
    const float     protect   = GetZoneProtection(actor, hit_type);

//  float max_power = actor->conditions().GetZoneMaxPower( hit_type );
//  protect = protect / max_power; // = 0..1
    m_indik[type]->Show(true);

    if (hit_power < EPS)
    {
        string256 greenTexture;
        // If we have green texture and white is missing
        // Assume it's CoP and use it's standard scheme
        xr_sprintf(greenTexture, sizeof(greenTexture), "%s%s", texture, "green");

        SwitchLA(false, type);
        xr_sprintf(str, sizeof(str), "%s%s", texture, "white");
        texture = str;

        if (CUITextureMaster::ItemExist(texture))
        {
            m_indik[type]->InitTexture(texture);
        }
        else if (CUITextureMaster::ItemExist(greenTexture))
            m_indik[type]->Show(false); // Use standard CoP scheme
        else
        {
            m_indik[type]->SetTextureColor(c_white);
        }

        actor->conditions().SetZoneDanger(0.0f, type);
        return;
    }

    m_indik[type]->Show(true);
    if ( hit_power <= protect )
    {
        SwitchLA( false, type );
        xr_sprintf(str, sizeof(str), "%s%s", texture, "green");
        texture = str;

        if (CUITextureMaster::ItemExist(texture))
        {
            m_indik[type]->InitTexture(texture);
        }
        else
        {
            m_indik[type]->SetTextureColor(c_green);
        }

        actor->conditions().SetZoneDanger( 0.0f, type );
        return;
    }
    if ( hit_power - protect < m_zone_threshold[type] )
    {
        SwitchLA( false, type );
        xr_sprintf(str, sizeof(str), "%s%s", texture, "yellow");
        texture = str;

        if (CUITextureMaster::ItemExist(texture))
        {
            m_indik[type]->InitTexture(texture);
        }
        else
        {
            m_indik[type]->SetTextureColor(c_yellow);
        }

        actor->conditions().SetZoneDanger( 0.0f, type );
        return;
    }
    SwitchLA( true, type );
    xr_sprintf(str, sizeof(str), "%s%s", texture, "red");
    texture = str;

    if (CUITextureMaster::ItemExist(texture))
    {
        m_indik[type]->InitTexture(texture);
    }
    else
    {
        m_indik[type]->SetTextureColor(c_red);
    }

    VERIFY(actor->conditions().GetZoneMaxPower(hit_type));
    actor->conditions().SetZoneDanger((hit_power-protect)/actor->conditions().GetZoneMaxPower(hit_type), type);
}

float CUIHudStatesWnd::GetZoneProtection(CActor* actor, ALife::EHitType hit_type) const
{
    CCustomOutfit* outfit = actor->GetOutfit();
    CHelmet* helmet = actor->GetHelmet();
    float protect = (outfit) ? outfit->GetDefHitTypeProtection( hit_type ) : 0.0f;
    protect += (helmet) ? helmet->GetDefHitTypeProtection(hit_type) : 0.0f;
    protect += actor->GetProtection_ArtefactsOnBelt( hit_type );

    EBoostParams boost = eBoostMaxCount;
    switch (hit_type)
    {
    case ALife::eHitTypeChemicalBurn:   boost = eBoostChemicalBurnProtection;   break;
    case ALife::eHitTypeRadiation:      boost = eBoostRadiationProtection;      break;
    case ALife::eHitTypeTelepatic:      boost = eBoostTelepaticProtection;      break;
    default:                                                                    break;
    }

    if (boost != eBoostMaxCount)
    {
        const CEntityCondition::BOOSTER_MAP& cur_booster_influences = actor->conditions().GetCurBoosterInfluences();
        CEntityCondition::BOOSTER_MAP::const_iterator it = cur_booster_influences.find(boost);
        if (it != cur_booster_influences.end())
        {
            protect += it->second.fBoostValue;
        }
    }
    return protect;
}

void CUIHudStatesWnd::SwitchLA( bool state, ALife::EInfluenceType type )
{
    if ( state == m_cur_state_LA[type] || !m_indik[type])
    {
        return;
    }

    if ( state )
    {
        m_indik[type]->SetColorAnimation( m_lanim_name.c_str(), LA_CYCLIC|LA_TEXTURECOLOR);
        m_cur_state_LA[type] = true;
    }
    else
    {
        m_indik[type]->SetColorAnimation( nullptr, 0);//off
        m_cur_state_LA[type] = false;
    }
}

float CUIHudStatesWnd::get_zone_cur_power( ALife::EHitType hit_type )
{
    ALife::EInfluenceType iz_type = get_indik_type( hit_type );
    if ( iz_type == ALife::infl_max_count )
    {
        return 0.0f;
    }
    return m_zone_cur_power[iz_type];
}

void CUIHudStatesWnd::DrawZoneIndicators()
{
    CActor* actor = Level().CurrentViewEntity() ? Level().CurrentViewEntity()->cast_actor() : nullptr;
    if (!actor)
    {
        return;
    }

    UpdateIndicators(actor);

    for (int i = 0; i < it_max; ++i) // it_max = ALife::infl_max_count-1
    {
        if (m_indik[i] && m_indik[i]->IsShown())
        {
            m_indik[i]->Draw();
        }
    }
}

void CUIHudStatesWnd::FakeUpdateIndicatorType(u8 t, float power)
{
    ALife::EInfluenceType type = (ALife::EInfluenceType)t;
    if ( type < ALife::infl_rad || ALife::infl_psi < type )
    {
        VERIFY2( 0, "Failed EIndicatorType for CStatic!" );
        return;
    }

    CActor* actor = Level().CurrentViewEntity() ? Level().CurrentViewEntity()->cast_actor() : nullptr;
    if (!actor)
    {
        return;
    }

    const char* texture = "";
    string128 str;
    switch (type)
    {
        case ALife::infl_rad: texture = "ui_inGame2_triangle_Radiation_"; break;
        case ALife::infl_fire: texture = "ui_inGame2_triangle_Fire_"; break;
        case ALife::infl_acid: texture = "ui_inGame2_triangle_Biological_"; break;
        case ALife::infl_psi: texture = "ui_inGame2_triangle_Psy_"; break;
        default: NODEFAULT;
    }
    float           hit_power = power;
    ALife::EHitType hit_type  = m_zone_hit_type[type];

    CCustomOutfit* outfit = actor->GetOutfit();
    CHelmet* helmet = actor->GetHelmet();
    float protect = (outfit) ? outfit->GetDefHitTypeProtection( hit_type ) : 0.0f;
    protect += (helmet) ? helmet->GetDefHitTypeProtection(hit_type) : 0.0f;
    protect += actor->GetProtection_ArtefactsOnBelt( hit_type );

    CEntityCondition::BOOSTER_MAP cur_booster_influences = actor->conditions().GetCurBoosterInfluences();
    CEntityCondition::BOOSTER_MAP::const_iterator it;
    if (hit_type == ALife::eHitTypeChemicalBurn)
    {
        it = cur_booster_influences.find(eBoostChemicalBurnProtection);
        if (it != cur_booster_influences.end())
        {
            protect += it->second.fBoostValue;
        }
    }
    else if (hit_type == ALife::eHitTypeRadiation)
    {
        it = cur_booster_influences.find(eBoostRadiationProtection);
        if (it != cur_booster_influences.end())
        {
            protect += it->second.fBoostValue;
        }
    }
    else if (hit_type == ALife::eHitTypeTelepatic)
    {
        it = cur_booster_influences.find(eBoostTelepaticProtection);
        if (it != cur_booster_influences.end())
        {
            protect += it->second.fBoostValue;
        }
    }

    float max_power = actor->conditions().GetZoneMaxPower( hit_type );
    protect = protect / max_power; // = 0..1

    if ( hit_power < EPS )
    {
        m_indik[type]->Show(false);
        actor->conditions().SetZoneDanger( 0.0f, type );
        return;
    }

    m_indik[type]->Show(true);
    if ( hit_power < protect )
    {
        xr_sprintf(str, sizeof(str), "%s%s", texture, "green");
        texture = str;
        m_indik[type]->InitTexture(texture);
        actor->conditions().SetZoneDanger( 0.0f, type );
        return;
    }
    if ( hit_power - protect < m_zone_threshold[type] )
    {
        xr_sprintf(str, sizeof(str), "%s%s", texture, "yellow");
        texture = str;
        m_indik[type]->InitTexture(texture);
        actor->conditions().SetZoneDanger( 0.0f, type );
        return;
    }
    xr_sprintf(str, sizeof(str), "%s%s", texture, "red");
    texture = str;
    m_indik[type]->InitTexture(texture);
    actor->conditions().SetZoneDanger( hit_power - protect, type );
}

void CUIHudStatesWnd::EnableFakeIndicators(bool enable)
{
    m_fake_indicators_update = enable;
}

bool CUIHudStatesWnd::IsContextualDisplayEnabled() const
{
    return psHUD_Flags.test(HUD_CONTEXTUAL_STATUS);
}

void CUIHudStatesWnd::LoadContextualDisplaySettings(CUIXml& xml, const char* path)
{
    string256 contextualPath;
    xr_sprintf(contextualPath, "%s:contextual_display", path);
    if (!xml.NavigateToNode(contextualPath, 0))
    {
        return;
    }

    m_context_show_speed = std::max(xml.ReadAttribFlt(contextualPath, 0, "show_speed", m_context_show_speed), 0.1f);
    m_context_hide_speed = std::max(xml.ReadAttribFlt(contextualPath, 0, "hide_speed", m_context_hide_speed), 0.1f);
    m_context_hide_delay = std::max(xml.ReadAttribFlt(contextualPath, 0, "hide_delay", m_context_hide_delay), 0.1f);
    m_context_health_threshold = std::max(xml.ReadAttribFlt(contextualPath, 0, "health_threshold", m_context_health_threshold), EPS);
    ContextIdleAlpha = clampr(xml.ReadAttribFlt(contextualPath, 0, "idle_alpha", ContextIdleAlpha), 0.f, 1.f);
    ContextWeaponIdleAlpha = clampr(xml.ReadAttribFlt(contextualPath, 0, "weapon_idle_alpha", ContextIdleAlpha), 0.f, 1.f);
}

void CUIHudStatesWnd::TriggerHealthContext()
{
    if (!IsContextualDisplayEnabled())
    {
        return;
    }

    m_health_context_active = true;
    m_health_context_last_time = Device.fTimeGlobal;
}

void CUIHudStatesWnd::TriggerWeaponContext()
{
    if (!IsContextualDisplayEnabled())
    {
        return;
    }

    m_weapon_context_active = true;
    m_weapon_context_last_time = Device.fTimeGlobal;
}

void CUIHudStatesWnd::UpdateContextualTriggers(CActor* actor)
{
    if (!IsContextualDisplayEnabled())
    {
        return;
    }

    const float curHealth = actor->GetfHealth();
    const float curStamina = actor->conditions().GetPower();

    if (m_context_stamina_for_track < 0.f)
    {
        m_last_health = curHealth;
        m_context_stamina_for_track = curStamina;
    }
    else
    {
        if (std::abs(curHealth - m_last_health) > m_context_health_threshold)
        {
            TriggerHealthContext();
            m_last_health = curHealth;
        }

        if (std::abs(curStamina - m_context_stamina_for_track) > m_context_health_threshold)
        {
            TriggerHealthContext();
            m_context_stamina_for_track = curStamina;
        }
    }

    PIItem activeItem = actor->inventory().ActiveItem();
    const shared_str activeSect = activeItem ? activeItem->m_section_id : shared_str();

    if (activeSect != m_context_active_item_sect)
    {
        m_context_active_item_sect = activeSect;
        if (activeItem && activeItem->cast_weapon())
        {
            TriggerWeaponContext();
        }
    }

    CWeapon* weapon = activeItem ? activeItem->cast_weapon() : nullptr;
    if (weapon)
    {
        const u8 weaponState = weapon->GetState();
        if (weaponState != m_context_weapon_state)
        {
            switch (weaponState)
            {
            case CWeapon::eFire:
            case CWeapon::eFire2:
            case CWeapon::eReload:
            case CWeapon::eSwitch:
            case CWeapon::eSwitchMode:
            case CWeapon::eFiremodeCheck:
                TriggerWeaponContext();
                break;
            default:
                break;
            }
            m_context_weapon_state = weaponState;
        }

        II_BriefInfo briefInfo;
        weapon->GetBriefInfo(briefInfo);

        string64 ammoSignature = {};
        xr_sprintf(ammoSignature, sizeof(ammoSignature), "%s|%s|%s|%s|%s",
            briefInfo.cur_ammo.c_str(),
            briefInfo.fmj_ammo.c_str(),
            briefInfo.ap_ammo.c_str(),
            briefInfo.total_ammo.c_str(),
            briefInfo.fire_mode.c_str());

        if (xr_strcmp(ammoSignature, m_context_ammo_signature) != 0)
        {
            if (m_context_ammo_signature[0] != 0)
            {
                TriggerWeaponContext();
            }
            xr_strcpy(m_context_ammo_signature, ammoSignature);
        }

        if (briefInfo.fire_mode != m_context_fire_mode)
        {
            if (m_context_fire_mode.size())
            {
                TriggerWeaponContext();
            }
            m_context_fire_mode = briefInfo.fire_mode;
        }
    }
    else
    {
        m_context_weapon_state = 0xff;
        m_context_ammo_signature[0] = 0;
        m_context_fire_mode = shared_str();
    }

    if (actor->IsActionKeyPressedInGame(kWPN_RELOAD))
    {
        PIItem peekItem = actor->inventory().ActiveItem();
        if (peekItem && peekItem->cast_weapon())
        {
            TriggerWeaponContext();
        }
    }
}

void CUIHudStatesWnd::TickContextualDisplay()
{
    const bool isContextual = IsContextualDisplayEnabled();
    if (isContextual != m_contextual_was_enabled)
    {
        if (isContextual)
        {
            m_health_block_alpha = 0.f;
            m_weapon_block_alpha = 0.f;
            m_health_context_active = false;
            m_weapon_context_active = false;
        }
        else
        {
            m_health_block_alpha = 1.f;
            m_weapon_block_alpha = 1.f;
            m_health_context_active = false;
            m_weapon_context_active = false;
            RestoreContextualColorsFromCache();
        }
        m_contextual_was_enabled = isContextual;
    }

    if (!isContextual)
    {
        m_health_block_alpha = 1.f;
        m_weapon_block_alpha = 1.f;
        return;
    }

    const float dt = Device.fTimeDelta;
    if (dt <= 0.f)
    {
        return;
    }

    if (m_health_context_active &&
        (Device.fTimeGlobal - m_health_context_last_time) >= m_context_hide_delay)
    {
        m_health_context_active = false;
    }

    if (m_weapon_context_active &&
        (Device.fTimeGlobal - m_weapon_context_last_time) >= m_context_hide_delay)
    {
        m_weapon_context_active = false;
    }

    const float healthTarget = m_health_context_active ? 1.f : ContextIdleAlpha;
    const float weaponTarget = m_weapon_context_active ? 1.f : ContextWeaponIdleAlpha;
    const float healthSpeed = m_health_context_active ? m_context_show_speed : m_context_hide_speed;
    const float weaponSpeed = m_weapon_context_active ? m_context_show_speed : m_context_hide_speed;

    if (m_health_block_alpha < healthTarget)
    {
        m_health_block_alpha += healthSpeed * dt;
        if (m_health_block_alpha > healthTarget)
        {
            m_health_block_alpha = healthTarget;
        }
    }
    else if (m_health_block_alpha > healthTarget)
    {
        m_health_block_alpha -= healthSpeed * dt;
        if (m_health_block_alpha < healthTarget)
        {
            m_health_block_alpha = healthTarget;
        }
    }

    if (m_weapon_block_alpha < weaponTarget)
    {
        m_weapon_block_alpha += weaponSpeed * dt;
        if (m_weapon_block_alpha > weaponTarget)
        {
            m_weapon_block_alpha = weaponTarget;
        }
    }
    else if (m_weapon_block_alpha > weaponTarget)
    {
        m_weapon_block_alpha -= weaponSpeed * dt;
        if (m_weapon_block_alpha < weaponTarget)
        {
            m_weapon_block_alpha = weaponTarget;
        }
    }
}

void CUIHudStatesWnd::CaptureStaticColorCache(CUIStatic* wnd, SContextualColorCache& cache) const
{
    if (!wnd)
    {
        return;
    }

    cache.texture = wnd->GetTextureColor();
    cache.text = wnd->GetTextColor();
}

void CUIHudStatesWnd::CaptureProgressColorCache(CUIProgressBar* bar, SContextualColorCache& progress, SContextualColorCache& background) const
{
    if (!bar)
    {
        return;
    }

    progress.texture = bar->m_UIProgressItem.GetTextureColor();
    background.texture = bar->m_UIBackgroundItem.GetTextureColor();
}

void CUIHudStatesWnd::CaptureContextualBaseColors()
{
    CaptureProgressColorCache(m_ui_health_bar, m_cache_health_progress, m_cache_health_background);
    CaptureProgressColorCache(m_ui_stamina_bar, m_cache_stamina_progress, m_cache_stamina_background);
    CaptureProgressColorCache(m_ui_armor_bar, m_cache_armor_progress, m_cache_armor_background);
    CaptureStaticColorCache(m_static_health, m_cache_static_health);
    CaptureStaticColorCache(m_static_armor, m_cache_static_armor);
    for (SContextualStatic& entry : WeaponContextStatics)
    {
        CaptureStaticColorCache(entry.Wnd, entry.Cache);
    }
}

void CUIHudStatesWnd::BuildWeaponContextStatics(CUIXml& xml)
{
    WeaponContextStatics.clear();
    const auto addStatic = [this, &xml](CUIStatic* wnd, bool isDynamic, const char* node, int index = 0)
    {
        if (!wnd)
        {
            return;
        }
        const char* contextual = xml.NavigateToNode(node, index) ? xml.ReadAttrib(node, index, "contextual", nullptr) : nullptr;
        SContextualStatic entry;
        entry.Wnd = wnd;
        entry.IsDynamic = isDynamic;
        entry.IsAlwaysVisible = contextual && xr_strcmp(contextual, "always") == 0;
        WeaponContextStatics.push_back(entry);
    };

    addStatic(m_static_weapon, false, "static_weapon");
	addStatic(GadgetText, false, "static_weapon");
    addStatic(m_ui_weapon_cur_ammo, true, "static_cur_ammo");
    addStatic(m_ui_weapon_fmj_ammo, true, "static_fmj_ammo");
    addStatic(m_ui_weapon_ap_ammo, true, "static_ap_ammo");
    addStatic(m_ui_weapon_third_ammo, true, "static_third_ammo");
    addStatic(m_ui_weapon_sign_ammo, true, "static_ammo");
    addStatic(m_ui_adaptive_clip, false, "static_ammo_adaptive");
    addStatic(m_ui_adaptive_total, false, "static_ammo_adaptive");
    addStatic(m_ui_grenade, true, "static_grenade");
    addStatic(m_fire_mode, false, "static_fire_mode");
    addStatic(m_ui_fire_mode_icon, false, "static_fire_mode");
    addStatic(m_ui_caliber_text, false, "static_wpn_icon", WpnIconXmlIndex);
    addStatic(m_ui_caliber_icon, false, "static_wpn_icon", WpnIconXmlIndex);
    addStatic(m_ui_weapon_icon, false, "static_wpn_icon", WpnIconXmlIndex);
}

float CUIHudStatesWnd::GetWeaponWidgetAlpha(CUIStatic* wnd) const
{
    if (!IsContextualDisplayEnabled())
    {
        return 1.f;
    }
    for (const SContextualStatic& entry : WeaponContextStatics)
    {
        if (entry.Wnd == wnd)
        {
            return entry.IsAlwaysVisible ? 1.f : m_weapon_block_alpha;
        }
    }
    return m_weapon_block_alpha;
}

void CUIHudStatesWnd::SetWeaponContextTexture(CUIStatic* wnd, u32 color)
{
    for (SContextualStatic& entry : WeaponContextStatics)
    {
        if (entry.Wnd == wnd)
        {
            entry.Cache.texture = color;
            return;
        }
    }
}

void CUIHudStatesWnd::UpdateWeaponExtras(CActor* actor)
{
    SHudWeaponFrame frame;
    frame.Actor = actor;

    PIItem item = actor->inventory().ActiveItem();
    if (item && ClassifyHudItem(item) == EHudItemKind::Firearm)
    {
        SHudAmmoCount count;
        ComputeFirearmAmmo(*item, count);
        CWeaponMagazinedWGrenade* wpnGL = item->cast_weapon_magazined_w_grenade();

        frame.Item = item;
        frame.ItemId = item->object_id();
        frame.Weapon = item->cast_weapon();
        frame.Magazined = item->cast_weapon_magazined();
        frame.IsFirearm = frame.Weapon != nullptr;
        frame.IsGrenadeMode = wpnGL && wpnGL->m_bGrenadeMode;
        frame.ClipInfinity = count.ClipInfinity;
        frame.Clip = count.Clip;
        frame.Chamber = count.Chamber;
        frame.MagSize = count.MagSize;
        frame.FireMode = ResolveFireModeCode(*item);
    }

    frame.BlockAlpha = IsContextualDisplayEnabled() ? m_weapon_block_alpha : 1.f;
    frame.CounterAlpha = GetWeaponWidgetAlpha(m_ui_adaptive_clip);
    frame.BadgeAlpha = GetWeaponWidgetAlpha(m_ui_weapon_icon);
    WeaponExtras.Update(frame);
}

void CUIHudStatesWnd::ApplyScriptVisibility()
{
    if (HudWeaponScript::Get().Visible)
    {
        return;
    }

    if (!IsScriptHidden)
    {
        IsScriptHidden = true;
        ScriptHiddenWindows.clear();
        for (const SContextualStatic& entry : WeaponContextStatics)
        {
            if (entry.Wnd->IsShown())
            {
                ScriptHiddenWindows.push_back(entry.Wnd);
            }
        }
    }

    for (const SContextualStatic& entry : WeaponContextStatics)
    {
        entry.Wnd->Show(false);
    }
    WeaponExtras.Hide();
}

void CUIHudStatesWnd::SyncDynamicWeaponColorCaches()
{
    if (!IsContextualDisplayEnabled() || m_use_adaptive_ammo_widget)
    {
        return;
    }

    for (SContextualStatic& entry : WeaponContextStatics)
    {
        if (entry.IsDynamic)
        {
            CaptureStaticColorCache(entry.Wnd, entry.Cache);
        }
    }
}

void CUIHudStatesWnd::ApplyStaticFromColorCache(CUIStatic* wnd, const SContextualColorCache& cache, float blockAlpha) const
{
    if (!wnd)
    {
        return;
    }

    if (blockAlpha <= 0.001f)
    {
        wnd->Show(false);
        return;
    }

    if (!wnd->IsShown())
    {
        return;
    }

    const u32 textureAlpha = (u32)clampr(iFloor(color_get_A(cache.texture) * blockAlpha), 0, 255);
    wnd->SetTextureColor(subst_alpha(cache.texture, textureAlpha));

    const u32 textAlpha = (u32)clampr(iFloor(color_get_A(cache.text) * blockAlpha), 0, 255);
    wnd->SetTextColor(subst_alpha(cache.text, textAlpha));
}

void CUIHudStatesWnd::ApplyProgressFromColorCache(
    CUIProgressBar* bar,
    const SContextualColorCache& progress,
    const SContextualColorCache& background,
    float blockAlpha) const
{
    if (!bar)
    {
        return;
    }

    if (blockAlpha <= 0.001f)
    {
        bar->Show(false);
        return;
    }

    bar->Show(true);

    const u32 progressColor = bar->m_bUseColor ? bar->GetFillColor() : progress.texture;
    const u32 progressAlpha = (u32)clampr(iFloor(color_get_A(progressColor) * blockAlpha), 0, 255);
    bar->m_UIProgressItem.SetTextureColor(subst_alpha(progressColor, progressAlpha));

    if (bar->IsShownBackground())
    {
        const u32 backgroundAlpha = (u32)clampr(iFloor(color_get_A(background.texture) * blockAlpha), 0, 255);
        bar->m_UIBackgroundItem.SetTextureColor(subst_alpha(background.texture, backgroundAlpha));
    }
}

void CUIHudStatesWnd::RestoreContextualColorsFromCache()
{
    if (m_back)
    {
        m_back->SetTextureColor(m_back_base_color);
        m_back->Show(true);
    }

    if (m_ui_health_bar)
    {
        m_ui_health_bar->Show(true);
        m_ui_health_bar->m_UIProgressItem.SetTextureColor(m_ui_health_bar->m_bUseColor ? m_ui_health_bar->GetFillColor() : m_cache_health_progress.texture);
        if (m_ui_health_bar->IsShownBackground())
        {
            m_ui_health_bar->m_UIBackgroundItem.SetTextureColor(m_cache_health_background.texture);
        }
    }

    if (m_ui_stamina_bar)
    {
        m_ui_stamina_bar->Show(true);
        m_ui_stamina_bar->m_UIProgressItem.SetTextureColor(m_ui_stamina_bar->m_bUseColor ? m_ui_stamina_bar->GetFillColor() : m_cache_stamina_progress.texture);
        if (m_ui_stamina_bar->IsShownBackground())
        {
            m_ui_stamina_bar->m_UIBackgroundItem.SetTextureColor(m_cache_stamina_background.texture);
        }
    }

    auto restoreStatic = [](CUIStatic* wnd, const SContextualColorCache& cache)
    {
        if (!wnd)
        {
            return;
        }

        wnd->SetTextureColor(cache.texture);
        wnd->SetTextColor(cache.text);
    };

    restoreStatic(m_static_health, m_cache_static_health);
    restoreStatic(m_static_armor, m_cache_static_armor);

    if (m_ui_armor_bar)
    {
        m_ui_armor_bar->m_UIProgressItem.SetTextureColor(m_ui_armor_bar->m_bUseColor ? m_ui_armor_bar->GetFillColor() : m_cache_armor_progress.texture);
        if (m_ui_armor_bar->IsShownBackground())
        {
            m_ui_armor_bar->m_UIBackgroundItem.SetTextureColor(m_cache_armor_background.texture);
        }
    }

    if (m_bleeding)
    {
        m_bleeding->SetTextureColor(m_bleeding_base_color);
    }

    for (const SContextualStatic& entry : WeaponContextStatics)
    {
        restoreStatic(entry.Wnd, entry.Cache);
    }
}

void CUIHudStatesWnd::ApplyContextualAlpha()
{
    if (!IsContextualDisplayEnabled())
    {
        return;
    }

    SyncDynamicWeaponColorCaches();

    const float backAlpha = m_health_block_alpha;
    if (m_back)
    {
        if (backAlpha <= 0.001f)
        {
            m_back->Show(false);
        }
        else
        {
            m_back->Show(true);
            const u32 channelAlpha = (u32)clampr(iFloor(backAlpha * color_get_A(m_back_base_color)), 0, 255);
            m_back->SetTextureColor(subst_alpha(m_back_base_color, channelAlpha));
        }
    }

    ApplyProgressFromColorCache(m_ui_health_bar, m_cache_health_progress, m_cache_health_background, m_health_block_alpha);
    ApplyProgressFromColorCache(m_ui_stamina_bar, m_cache_stamina_progress, m_cache_stamina_background, m_health_block_alpha * StaminaAlpha);
    ApplyStaticFromColorCache(m_static_health, m_cache_static_health, m_health_block_alpha);
    ApplyStaticFromColorCache(m_static_armor, m_cache_static_armor, m_health_block_alpha);
    ApplyProgressFromColorCache(m_ui_armor_bar, m_cache_armor_progress, m_cache_armor_background, m_health_block_alpha);

    if (m_bleeding)
    {
        if (m_health_block_alpha <= 0.001f)
        {
            m_bleeding->Show(false);
        }
        else if (m_bleeding->IsShown())
        {
            const u32 channelAlpha = (u32)clampr(iFloor(m_health_block_alpha * color_get_A(m_bleeding_base_color)), 0, 255);
            m_bleeding->SetTextureColor(subst_alpha(m_bleeding_base_color, channelAlpha));
        }
    }

    for (const SContextualStatic& entry : WeaponContextStatics)
    {
        ApplyStaticFromColorCache(entry.Wnd, entry.Cache, entry.IsAlwaysVisible ? 1.f : m_weapon_block_alpha);
    }
}

void CUIHudStatesWnd::UpdateThreats(CActor* actor)
{
    if (!ThreatLadder.IsLoaded() && !EventCaption.IsLoaded())
    {
        return;
    }

    constexpr EHudCaptionEvent zoneEvents[it_max] =
    {
        EHudCaptionEvent::Radiation,
        EHudCaptionEvent::Fire,
        EHudCaptionEvent::Acid,
        EHudCaptionEvent::Psi,
    };

    float danger = 0.f;
    bool isCritical = false;
    bool isCaptionPushed = false;
    for (int type = 0; type < it_max; ++type)
    {
        u8 state = 0;
        float typeDanger = 0.f;
        const float hitPower = m_zone_cur_power[type];
        if (hitPower >= EPS)
        {
            const ALife::EHitType hitType = m_zone_hit_type[type];
            const float excess = hitPower - GetZoneProtection(actor, hitType);
            const float threshold = m_zone_threshold[type];
            if (excess > 0.f)
            {
                if (threshold > EPS && excess < threshold)
                {
                    state = 1;
                    typeDanger = 0.2f * excess / threshold;
                }
                else
                {
                    state = 2;
                    const float range = actor->conditions().GetZoneMaxPower(hitType) - threshold;
                    typeDanger = 0.2f + 0.8f * (range > EPS ? clampr((excess - threshold) / range, 0.f, 1.f) : 1.f);
                }
            }
        }

        danger = std::max(danger, typeDanger);
        isCritical = isCritical || state == 2;
        if (state > ThreatStates[type])
        {
            const EHudCaptionPriority priority = state == 2 ? EHudCaptionPriority::Critical : EHudCaptionPriority::Warning;
            if (EventCaption.Push(zoneEvents[type], priority))
            {
                isCaptionPushed = true;
            }
        }
        ThreatStates[type] = state;
    }

    const float bleeding = actor->conditions().BleedingSpeed();
    const bool isBleeding = bleeding > 0.01f;
    if (isBleeding)
    {
        danger = std::max(danger, clampr(bleeding / BleedingFull, 0.01f, 1.f));
        isCritical = true;
        if (!WasBleeding && EventCaption.Push(EHudCaptionEvent::Bleeding, EHudCaptionPriority::Critical))
        {
            isCaptionPushed = true;
        }
    }
    WasBleeding = isBleeding;

    const float radiation = actor->conditions().GetRadiation();
    if (radiation > 0.05f)
    {
        danger = std::max(danger, clampr(radiation, 0.f, 1.f));
    }

    const float health = actor->GetfHealth();
    const float healthLow = EventCaption.GetHealthLow();
    if (health < healthLow && !WasHealthLow)
    {
        WasHealthLow = true;
        if (EventCaption.Push(EHudCaptionEvent::HealthLow, EHudCaptionPriority::Critical))
        {
            isCaptionPushed = true;
        }
    }
    else if (health > healthLow + 0.02f)
    {
        WasHealthLow = false;
    }

    ThreatLadder.SetDanger(danger, isCritical);

    if (isCaptionPushed || (isCritical && danger > EPS))
    {
        TriggerHealthContext();
    }
}

void CUIHudStatesWnd::UpdateWeaponCaptions()
{
    if (!EventCaption.IsLoaded())
    {
        return;
    }

    const SHudWeaponEvents& events = WeaponExtras.GetEvents();
    bool isCaptionPushed = false;
    if (events.IsAmmoEmpty)
    {
        isCaptionPushed = EventCaption.Push(EHudCaptionEvent::AmmoEmpty, EHudCaptionPriority::Warning) || isCaptionPushed;
    }
    else if (events.IsAmmoLow)
    {
        isCaptionPushed = EventCaption.Push(EHudCaptionEvent::AmmoLow, EHudCaptionPriority::Warning) || isCaptionPushed;
    }
    if (events.IsMisfire)
    {
        isCaptionPushed = EventCaption.Push(EHudCaptionEvent::Misfire, EHudCaptionPriority::Warning) || isCaptionPushed;
    }
    if (events.IsFireModeChanged)
    {
        isCaptionPushed = EventCaption.Push(EHudCaptionEvent::FireMode, EHudCaptionPriority::Info, events.FireModeText.c_str()) || isCaptionPushed;
    }

    if (isCaptionPushed)
    {
        TriggerWeaponContext();
    }
}

void CUIHudStatesWnd::ApplyVitalsAlpha()
{
    const bool isContextual = IsContextualDisplayEnabled();
    const float healthAlpha = isContextual ? m_health_block_alpha : 1.f;
    HealthTrail.ApplyAlpha(healthAlpha);
    ThreatLadder.ApplyAlpha(healthAlpha);

    if (!isContextual && StaminaVisibility.IsEnabled() && m_ui_stamina_bar)
    {
        const bool isShown = StaminaAlpha > 0.001f;
        m_ui_stamina_bar->Show(isShown);
        if (isShown)
        {
            const auto scaleAlpha = [this](CUIStatic& item, u32 baseColor)
            {
                const u32 channelAlpha = (u32)clampr(iFloor(color_get_A(baseColor) * StaminaAlpha), 0, 255);
                item.SetTextureColor(subst_alpha(baseColor, channelAlpha));
            };
            scaleAlpha(m_ui_stamina_bar->m_UIProgressItem, m_ui_stamina_bar->m_bUseColor ? m_ui_stamina_bar->GetFillColor() : m_cache_stamina_progress.texture);
            if (m_ui_stamina_bar->IsShownBackground())
            {
                scaleAlpha(m_ui_stamina_bar->m_UIBackgroundItem, m_cache_stamina_background.texture);
            }
        }
    }

    EventCaption.Update();
}

