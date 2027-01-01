#pragma once
#include "UIGameLog.h"

#include "../HudSound.h"
#include "../../xrEngine/AI/alife_space.h"
#include "../EntityCondition.h"
#include "UICarPanel.h"
#include "../../xrUI/Widgets/UI3dStatic.h"

#include "UINavigationHudTypes.h"

class	CUIPdaMsgListItem;
class	CLAItem;
class CUIZoneMap;
class CUICompassBar;
class	CUIScrollView;
struct	GAME_NEWS_DATA;
class	CMissile;
class	CInventoryItem;
class	CUIHudStatesWnd;
class	CUIMotionIcon;
class	CUIArtefactPanel;
class	CUIStackPanel;
class	CUI3dStatic;
class	CUINavigationHudController;

class CUIMainIngameWnd final :
	public CUIWindow
{
public:
	CUIMainIngameWnd();
	virtual ~CUIMainIngameWnd() override;

	virtual void Init();
	virtual void Draw() override;
	virtual void Update() override;

	virtual CUIWindow* ui_cast_window() override { return this; }

protected:

	CUIStatic* m_ind_sleepiness = nullptr;
	CUIStatic* m_ind_thirst = nullptr;
	CUIStatic* m_ind_intoxication = nullptr;

	CUIStatic* m_icon_microphone = nullptr;
	CUIStatic*			m_voice_distance = nullptr;
public:
	CUIStatic* m_ind_boost_psy = nullptr;
	CUIStatic* m_ind_boost_radia = nullptr;
	CUIStatic* m_ind_boost_chem = nullptr;
	CUIStatic* m_ind_boost_wound = nullptr;
	CUIStatic* m_ind_boost_weight = nullptr;
	CUIStatic* m_ind_boost_health = nullptr;
	CUIStatic* m_ind_boost_power = nullptr;
	CUIStatic* m_ind_boost_rad = nullptr;

	CUIStatic* m_ind_weapon_broken = nullptr;
	CUIStatic* m_ind_helmet_broken = nullptr;
	CUIStatic* m_ind_outfit_broken = nullptr;
	CUIStatic* m_ind_overweight = nullptr;
	CUIStatic* m_ind_overvolume = nullptr;

	CUIStatic* m_ind_bleeding = nullptr;
	CUIStatic* m_ind_radiation = nullptr;
	CUIStatic* m_ind_starvation = nullptr;
	CUIStatic* m_ind_psy = nullptr;

	CUIStatic* UIStaticDiskIO;
	CUIStatic* UIStaticQuickHelp = nullptr;
	CUIMotionIcon* UIMotionIcon = nullptr;
	CUIZoneMap* UIZoneMap;
	CUICompassBar* UICompassBar;

	CUIStackPanel* UIStackPanelBoosters;
	CUIStackPanel* UIStackPanelIndicators;

	//иконка, показывающая количество активных PDA
	CUIStatic*			UIPdaOnline;

	CUIHudStatesWnd* m_ui_hud_states = nullptr;

public:
	void			ShowZoneMap(bool status);
	void			DrawZoneMap();
	void			UpdateZoneMap();

	void			SetNavigationMode(ENavigationHudMode mode);
	void			SetNavigationModeBool(bool compassBar);
	bool			IsCompassBarMode() const;
	ENavigationHudState NavigationState() const;

	bool			ValidateNavigationOwnership(shared_str& outError) const;
	bool			RunNavigationOwnershipSmoke(u32 toggleCount = 20);

	void			DrawMainIndicatorsForInventory();

	// Quick slots panel visibility / fade control
	void			ShowQuickSlotsPanel();
	void			HideQuickSlotsPanelImmediate();
	void			TickQuickSlotsPanelFade();
	void			SetQuickSlotsPanelVisible(bool visible);

	CUIHudStatesWnd* get_hud_states() { return m_ui_hud_states; } //temp
	void				OnSectorChanged(int sector);

	xr_vector<CUI3dStatic* > m_quick_slots_icons;
	xr_vector<u32> m_quick_slots_counter_base_color;
	CUIStatic* m_QuickSlotText1 = nullptr;
	CUIStatic* m_QuickSlotText2 = nullptr;
	CUIStatic* m_QuickSlotText3 = nullptr;
	CUIStatic* m_QuickSlotText4 = nullptr;

protected:
	struct QuickSlotPlacement
	{
		CUIWindow* Window;
		Fvector2 BasePosition;
	};
	xr_vector<QuickSlotPlacement> QuickSlotPlacements;
	float AppliedQuickSlotsOffsetY = 0.0f;
	void UpdateQuickSlotsLayout();
	Fvector2 MotionIconBasePosition = {};
	bool MotionIconShifted = false;
	void UpdateMotionIconLayout();

// Panel fade state
	bool				m_quick_slots_visible = false;                 // Temporary visibility (auto-hides after delay)
	bool				m_quick_slots_force_visible = false;           // Forced visibility (manual toggle, blocks auto-hide)
	bool				m_quick_slots_force_visible_by_key = false;    // Track if force visibility was set by key press
	float				m_quick_slots_alpha = 0.0f;                    // Alpha value for fade effect (0.0 = transparent, 1.0 = opaque)
	float				m_quick_slots_last_interaction_time = 0.0f;    // Timestamp of last interaction for auto-hide timer
	float				m_quick_slots_show_speed = 3.0f;               // Speed of panel appearance
	float				m_quick_slots_hide_speed = 4.0f;               // Speed of panel disappearance
	float				m_quick_slots_hide_delay = 2.0f;               // Delay before auto-hide in seconds
	bool				m_quick_slots_auto_hide_active = false;        // Tracks auto-hide mode for runtime toggles
	bool				m_quick_slots_empty_red_glow_counter = true;   // Enable red glow for empty slot counter
	bool				m_quick_slots_empty_red_glow_icon = true;      // Enable red glow for empty slot icon
	float				m_quick_slots_empty_red_intensity = 1.0f;      // Red color intensity for empty slots (0.0 - 1.0)

protected:

	// 5 статиков для отображения иконок:
	// - сломанного оружия(only mp)
	// - радиации
	// - ранения
	// - голода
	// - усталости
	CUIStatic* 			UIWeaponJammedIcon;
	CUIStatic*			UIRadiaitionIcon;
	CUIStatic*			UIWoundIcon;
	CUIStatic*			UIStarvationIcon;
	CUIStatic*			UIPsyHealthIcon;
	CUIStatic* 			UIInvincibleIcon;
//	CUIStatic			UISleepIcon;
	CUIStatic* 			UIArtefactIcon;
	CUIStatic* 			UIThirstIcon = nullptr;
	CUIStatic* 			UISleepinessIcon = nullptr;
	CUIStatic* 			UIIntoxicationIcon = nullptr;

	CUIScrollView* m_UIIcons = nullptr;
	CUIWindow* m_pMPChatWnd;
	CUIWindow* m_pMPLogWnd;
	bool				useLegacyIndicators;
	CUINavigationHudController* m_navigationHud = nullptr;

protected:
	bool				EnsureCompassBar();
	bool				IsCompassBarInitialized() const;
	bool				IsCompassBarActive() const;
	void				SyncNavigationVisibility();
	void				UpdateNavigationHud();
	void				DrawNavigationHud();
	void				RebindNavigationChildren();
	void				PersistNavigationMode(ENavigationHudMode mode);
	void				SettleNavigationState(ENavigationHudState state, ENavigationHudMode mode);

	// Car
	CUICarPanel UICarPanel;


	bool m_ind_bleeding_svg_inited;
	bool m_ind_weapon_broken_svg_inited;
	bool m_ind_helmet_broken_svg_inited;
	bool m_ind_outfit_broken_svg_inited;
	bool m_ind_overweight_svg_inited;
	bool m_ind_overvolume_svg_inited;
	bool m_ind_radiation_svg_inited;
	bool m_ind_starvation_svg_inited;

	bool m_ind_boost_psy_svg_inited;
	bool m_ind_boost_radia_svg_inited;
	bool m_ind_boost_chem_svg_inited;
	bool m_ind_boost_wound_svg_inited;
	bool m_ind_boost_weight_svg_inited;
	bool m_ind_boost_health_svg_inited;
	bool m_ind_boost_power_svg_inited;
	bool m_ind_boost_rad_svg_inited;
public:
	CUIArtefactPanel* m_artefactPanel = nullptr;

	// Енумы соответсвующие предупреждающим иконкам 
	enum EWarningIcons
	{
		ewiAll = 0,
		ewiWeaponJammed,
		ewiRadiation,
		ewiWound,
		ewiStarvation,
		ewiPsyHealth,
//		ewiSleep,
		ewiInvincible,
		ewiArtefact,
		ewiThirst,
		ewiSleepiness,
		ewiIntoxication,
		ewiCount
	};

	void				SetMPChatLog(CUIWindow* pChat, CUIWindow* pLog);

	// Задаем цвет соответствующей иконке
	void				SetWarningIconColor(EWarningIcons icon, const u32 cl);
	void				TurnOffWarningIcon(EWarningIcons icon);

	// Пороги изменения цвета индикаторов, загружаемые из system.ltx
	typedef				xr_map<EWarningIcons, xr_vector<float> >	Thresholds;
	typedef				Thresholds::iterator						Thresholds_it;
	Thresholds			m_Thresholds;

	// Енум перечисления возможных мигающих иконок
	enum EFlashingIcons
	{
		efiPdaTask = 0,
		efiMail
	};

	void				SetFlashIconState_(EFlashingIcons type, bool enable);

	void				AnimateContacts(bool b_snd);
	HUD_SOUND_ITEM		m_contactSnd;

	void				ReceiveNews(GAME_NEWS_DATA* news);
	void				UpdateMainIndicators();
	void				UpdateBoosterIndicators(const xr_map<EBoostParams, SBooster> influences);

	void				SetActiveVoiceIcon(bool active);
	void				SetVoiceDistance(u8 distance);

protected:
	void				UpdateQuickSlots();
	void				SetWarningIconColorUI(CUIStatic* s, const u32 cl);
	void				InitFlashingIcons(CUIXml* node);
	void				DestroyFlashingIcons();
	void				UpdateFlashingIcons();
	//	void				UpdateActiveItemInfo			();

	//	void				SetAmmoIcon						(const shared_str& seсt_name);

		// first - иконка, second - анимация
	using FlashingIcons = xr_map<EFlashingIcons, CUIStatic*>;
	using FlashingIcons_it = FlashingIcons::iterator;

	FlashingIcons		m_FlashingIcons;

	//	CMissile*			m_pGrenade;
	//	CInventoryItem*		m_pItem;

		// Отображение подсказок при наведении прицела на объект
	void				RenderQuickInfos();

public:
	CUICarPanel& CarPanel() { return UICarPanel; };
	CUIMotionIcon* MotionIcon() { return UIMotionIcon; }
	void				OnConnected();
	void				reset_ui();

protected:
	CInventoryItem* m_pPickUpItem;
	CUI3dStatic* UIPickUpItemIcon = nullptr;

	float				m_iPickUpItemIconX;
	float				m_iPickUpItemIconY;
	float				m_iPickUpItemIconWidth;
	float				m_iPickUpItemIconHeight;

	void				UpdatePickUpItem();
public:
	void				SetPickUpItem(CInventoryItem* PickUpItem);
#ifdef DEBUG
	void				draw_adjust_mode();
#endif
};
