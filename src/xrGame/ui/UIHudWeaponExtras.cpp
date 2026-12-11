#include "StdAfx.h"
#include "UIHudWeaponExtras.h"

#include "UIInventoryUtilities.h"
#include "../Actor.h"
#include "../Weapon.h"
#include "../WeaponMagazined.h"
#include "../WeaponMagazinedWGrenade.h"
#include "../WeaponAmmo.h"
#include "../inventory_item.h"
#include "../../xrEngine/string_table.h"
#include "../../xrUI/xrUIXmlParser.h"
#include "../../xrUI/UIXmlInit.h"
#include "../../xrUI/UIHelper.h"
#include "../../xrUI/UITextureMaster.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include "../../xrUI/Widgets/UIProgressBar.h"
#include "../../xrUI/Widgets/UIProgressShape.h"

namespace HudWeaponExtrasDetail
{
	constexpr u32 MaxPips = 64;
	constexpr u32 MaxFireModeSlots = 8;

	u32 LerpColor(u32 From, u32 To, float Factor)
	{
		const float K = clampr(Factor, 0.f, 1.f);
		const auto Mix = [K](u32 A, u32 B)
		{
			return u32(iFloor(float(A) + (float(B) - float(A)) * K + 0.5f));
		};
		return color_argb(
			Mix(color_get_A(From), color_get_A(To)),
			Mix(color_get_R(From), color_get_R(To)),
			Mix(color_get_G(From), color_get_G(To)),
			Mix(color_get_B(From), color_get_B(To)));
	}

	u32 ScaleAlpha(u32 Color, float Alpha)
	{
		return subst_alpha(Color, u32(clampr(iFloor(float(color_get_A(Color)) * Alpha), 0, 255)));
	}

	float Pulse(float Hz)
	{
		if (Hz <= 0.f)
		{
			return 1.f;
		}
		return 0.55f + 0.45f * std::cos(PI_MUL_2 * Hz * Device.fTimeGlobal);
	}

	bool ReadColor(CUIXml& Xml, const char* Path, int Index, u32& OutColor)
	{
		if (!Xml.NavigateToNode(Path, Index))
		{
			return false;
		}
		OutColor = CUIXmlInit::GetColor(Xml, Path, Index, OutColor);
		return true;
	}

	void MakeMarkup(u32 Color, float Alpha, xr_string& OutMarkup)
	{
		const u32 Scaled = ScaleAlpha(Color, Alpha);
		string64 Buffer;
		xr_sprintf(Buffer, "%%c[%u,%u,%u,%u]", color_get_A(Scaled), color_get_R(Scaled), color_get_G(Scaled), color_get_B(Scaled));
		OutMarkup = Buffer;
	}

	int FindNextAmmoType(const CWeapon& Weapon)
	{
		const int Count = int(Weapon.m_ammoTypes.size());
		if (Count < 2)
		{
			return -1;
		}
		const int Current = int(Weapon.GetAmmoType());
		for (int Step = 1; Step < Count; ++Step)
		{
			const int Index = (Current + Step) % Count;
			if (Weapon.GetAmmoCount_forType(Weapon.m_ammoTypes[Index]) > 0)
			{
				return Index;
			}
		}
		return -1;
	}

	bool IsCompatibleAmmo(CWeapon& Weapon, const shared_str& Section)
	{
		if (std::find(Weapon.m_ammoTypes.begin(), Weapon.m_ammoTypes.end(), Section) != Weapon.m_ammoTypes.end())
		{
			return true;
		}
		const CWeaponMagazinedWGrenade* Launcher = Weapon.cast_weapon_magazined_w_grenade();
		return Launcher && std::find(Launcher->m_ammoTypes2.begin(), Launcher->m_ammoTypes2.end(), Section) != Launcher->m_ammoTypes2.end();
	}

	void ResolveFireModeText(const CUIHudFireModeTable* Table, const shared_str& Code, bool IsLabel, xr_string& OutText)
	{
		shared_str LabelId;
		if (IsLabel && Table && g_pStringTable && Table->FindLabel(Code, LabelId))
		{
			OutText = g_pStringTable->translate(LabelId).c_str();
			return;
		}
		OutText = Code.c_str();
	}
} // namespace HudWeaponExtrasDetail

namespace HudWeaponLabel
{
	shared_str AmmoShortLabel(const shared_str& AmmoSection)
	{
		if (!AmmoSection.size() || !pSettings->section_exist(AmmoSection))
		{
			return AmmoSection;
		}
		if (pSettings->line_exist(AmmoSection, "hud_label"))
		{
			return g_pStringTable->translate(pSettings->r_string(AmmoSection, "hud_label"));
		}
		if (pSettings->line_exist(AmmoSection, "inv_name_short"))
		{
			return g_pStringTable->translate(pSettings->r_string(AmmoSection, "inv_name_short"));
		}
		return AmmoSection;
	}
} // namespace HudWeaponLabel

bool CUIHudWeaponExtras::ReadAlways(CUIXml& Xml, const char* Path, int Index, bool Default)
{
	const char* Value = Xml.ReadAttrib(Path, Index, "contextual", nullptr);
	if (!Value || !Value[0])
	{
		return Default;
	}
	return xr_strcmp(Value, "always") == 0;
}

CUIHudWeaponExtras::SFxStatic CUIHudWeaponExtras::MakeFx(CUIStatic* Wnd, bool IsAlwaysVisible)
{
	SFxStatic Fx;
	Fx.Wnd = Wnd;
	Fx.IsAlwaysVisible = IsAlwaysVisible;
	if (Wnd)
	{
		Fx.Text = Wnd->GetTextColor();
		Fx.Texture = Wnd->GetTextureColor();
		Wnd->Show(false);
	}
	return Fx;
}

float CUIHudWeaponExtras::PickAlpha(const SFxStatic& Fx, float BlockAlpha)
{
	return Fx.IsAlwaysVisible ? 1.f : BlockAlpha;
}

void CUIHudWeaponExtras::Paint(const SFxStatic& Fx, u32 Text, u32 Texture, float Alpha)
{
	if (!Fx.Wnd)
	{
		return;
	}
	if (Alpha <= 0.001f)
	{
		Fx.Wnd->Show(false);
		return;
	}
	Fx.Wnd->Show(true);
	Fx.Wnd->SetTextColor(HudWeaponExtrasDetail::ScaleAlpha(Text, Alpha));
	Fx.Wnd->SetTextureColor(HudWeaponExtrasDetail::ScaleAlpha(Texture, Alpha));
}

void CUIHudWeaponExtras::PaintBase(const SFxStatic& Fx, float Alpha)
{
	Paint(Fx, Fx.Text, Fx.Texture, Alpha);
}

void CUIHudWeaponExtras::HideFx(const SFxStatic& Fx)
{
	if (Fx.Wnd)
	{
		Fx.Wnd->Show(false);
	}
}

CUIStatic* CUIHudWeaponExtras::CreateSlot(CUIWindow* Parent, const Frect& Rect)
{
	CUIStatic* Slot = new CUIStatic();
	Slot->SetAutoDelete(true);
	Slot->SetWndRect(Rect);
	Parent->AttachChild(Slot);
	return Slot;
}

void CUIHudWeaponExtras::LoadFromXml(CUIXml& Xml, const SHudWeaponWidgets& InWidgets)
{
	Widgets = InWidgets;
	LoadCounter(Xml);
	LoadBadge(Xml);
	LoadFireMode(Xml);
	LoadEvents(Xml);
}

void CUIHudWeaponExtras::LoadCounter(CUIXml& Xml)
{
	constexpr const char* Node = "static_ammo_adaptive";
	if (!Widgets.CounterContainer || !Widgets.ClipText || !Xml.NavigateToNode(Node, 0))
	{
		return;
	}

	Counter.ClipBaseColor = Widgets.ClipText->GetTextColor();
	Counter.ClipBasePos = Widgets.ClipText->GetWndPos();

	const char* Chamber = Xml.ReadAttrib(Node, 0, "chamber", "sum");
	if (xr_strcmp(Chamber, "separate") == 0)
	{
		Counter.Chamber = EChamberView::Separate;
	}
	else if (xr_strcmp(Chamber, "dot") == 0)
	{
		Counter.Chamber = EChamberView::Dot;
	}

	Counter.Low = Xml.ReadAttribFlt(Node, 0, "low", -1.f);
	Counter.Empty = Xml.ReadAttribInt(Node, 0, "empty", -1);
	Counter.BlinkHz = Xml.ReadAttribFlt(Node, 0, "blink", 0.f);
	Counter.EmptyText = Xml.ReadAttrib(Node, 0, "empty_text", "");
	Counter.HasLowColor = HudWeaponExtrasDetail::ReadColor(Xml, "static_ammo_adaptive:low_color", 0, Counter.LowColor);
	Counter.HasEmptyColor = HudWeaponExtrasDetail::ReadColor(Xml, "static_ammo_adaptive:empty_color", 0, Counter.EmptyColor);

	constexpr const char* AnimNode = "static_ammo_adaptive:anim";
	if (Xml.NavigateToNode(AnimNode, 0))
	{
		Counter.IsPunchOnShot = xr_strcmp(Xml.ReadAttrib(AnimNode, 0, "on_shot", ""), "punch") == 0;
		Counter.IsRollOnReload = xr_strcmp(Xml.ReadAttrib(AnimNode, 0, "on_reload", ""), "roll") == 0;
		Counter.PunchTime = std::max(Xml.ReadAttribFlt(AnimNode, 0, "punch_time", Counter.PunchTime), 0.01f);
		Counter.RollTime = std::max(Xml.ReadAttribFlt(AnimNode, 0, "roll_time", Counter.RollTime), 0.01f);
		Counter.PunchOffset.x = Xml.ReadAttribFlt(AnimNode, 0, "punch_x", Counter.PunchOffset.x);
		Counter.PunchOffset.y = Xml.ReadAttribFlt(AnimNode, 0, "punch_y", Counter.PunchOffset.y);
		Counter.HasPunchColor = HudWeaponExtrasDetail::ReadColor(Xml, "static_ammo_adaptive:anim:punch_color", 0, Counter.PunchColor);
	}

	Counter.IsEnabled = Counter.Chamber != EChamberView::Sum || Counter.IsRollOnReload || Counter.EmptyText.size();

	ChamberDot = MakeFx(UIHelper::CreateStatic(Xml, "static_ammo_adaptive:chamber_dot", Widgets.CounterContainer, false), false);

	constexpr const char* PipsNode = "static_ammo_adaptive:ammo_pips";
	if (Xml.NavigateToNode(PipsNode, 0))
	{
		Pips.Root = new CUIWindow();
		Pips.Root->SetAutoDelete(true);
		CUIXmlInit::InitWindow(Xml, PipsNode, 0, Pips.Root);
		Widgets.CounterContainer->AttachChild(Pips.Root);

		const u32 MaxCount = (u32)clampr(Xml.ReadAttribInt(PipsNode, 0, "max", 10), 1, int(HudWeaponExtrasDetail::MaxPips));
		const float PipWidth = Xml.ReadAttribFlt(PipsNode, 0, "pip_width", 4.f);
		const float PipHeight = Xml.ReadAttribFlt(PipsNode, 0, "pip_height", Pips.Root->GetHeight());
		const float Spacing = Xml.ReadAttribFlt(PipsNode, 0, "spacing", 2.f);
		const bool IsVertical = Xml.ReadAttribInt(PipsNode, 0, "vertical", 0) != 0;
		const char* Texture = Xml.ReadAttrib(PipsNode, 0, "texture", nullptr);
		Pips.IsReplaceText = Xml.ReadAttribInt(PipsNode, 0, "replace_text", 1) != 0;
		HudWeaponExtrasDetail::ReadColor(Xml, "static_ammo_adaptive:ammo_pips:active_color", 0, Pips.ActiveColor);
		HudWeaponExtrasDetail::ReadColor(Xml, "static_ammo_adaptive:ammo_pips:spent_color", 0, Pips.SpentColor);
		const bool HasText = Xml.NavigateToNode("static_ammo_adaptive:ammo_pips:text", 0) != nullptr;

		Pips.Items.reserve(MaxCount);
		for (u32 Index = 0; Index < MaxCount; ++Index)
		{
			const float Step = float(Index) * ((IsVertical ? PipHeight : PipWidth) + Spacing);
			Frect Rect;
			Rect.set(IsVertical ? 0.f : Step, IsVertical ? Step : 0.f, (IsVertical ? 0.f : Step) + PipWidth, (IsVertical ? Step : 0.f) + PipHeight);
			CUIStatic* Pip = CreateSlot(Pips.Root, Rect);
			if (Texture && Texture[0])
			{
				Pip->InitTexture(Texture, false);
				Pip->SetStretchTexture(true);
			}
			else
			{
				Pip->TextureOff();
				if (HasText)
				{
					CUIXmlInit::InitText(Xml, "static_ammo_adaptive:ammo_pips:text", 0, Pip);
				}
				Pip->SetText("|");
			}
			Pips.Items.push_back(MakeFx(Pip, false));
		}
		Pips.Root->Show(false);
	}
}

void CUIHudWeaponExtras::LoadBadge(CUIXml& Xml)
{
	if (!Widgets.Badge)
	{
		return;
	}

	const int Index = Widgets.BadgeXmlIndex;
	const bool IsBadgeAlways = ReadAlways(Xml, "static_wpn_icon", Index, false);

	NextAmmo = MakeFx(UIHelper::CreateStatic(Xml, "static_wpn_icon:next_ammo", Widgets.Badge, false, Index), IsBadgeAlways);
	if (NextAmmo.Wnd)
	{
		NextAmmoPrefix = Xml.ReadAttrib("static_wpn_icon:next_ammo", Index, "prefix", "> ");
	}

	HasNoAmmoColor = HudWeaponExtrasDetail::ReadColor(Xml, "static_wpn_icon:no_ammo_color", Index, NoAmmoColor);
	if (Widgets.BadgeText)
	{
		BadgeTextBaseColor = Widgets.BadgeText->GetTextColor();
	}
	if (Widgets.CaliberText)
	{
		CaliberTextBaseColor = Widgets.CaliberText->GetTextColor();
	}
	NoAmmoText = MakeFx(UIHelper::CreateStatic(Xml, "static_wpn_icon:no_ammo", Widgets.Badge, false, Index), IsBadgeAlways);

	constexpr const char* ConditionNode = "static_wpn_icon:condition_bar";
	if (Xml.NavigateToNode(ConditionNode, Index))
	{
		ConditionBar = new CUIProgressBar();
		ConditionBar->SetAutoDelete(true);
		Widgets.Badge->AttachChild(ConditionBar);
		CUIXmlInit::InitProgressBar(Xml, ConditionNode, Index, ConditionBar);
		ConditionBar->Show(false);
		IsConditionBarAlways = IsBadgeAlways;
	}

	BrokenIcon = MakeFx(UIHelper::CreateStatic(Xml, "static_wpn_icon:broken_icon", Widgets.Badge, false, Index), IsBadgeAlways);
}

void CUIHudWeaponExtras::LoadFireMode(CUIXml& Xml)
{
	constexpr const char* StripNode = "fire_mode_strip";
	if (Widgets.Owner && Xml.NavigateToNode(StripNode, 0))
	{
		FireModeStrip.Root = new CUIWindow();
		FireModeStrip.Root->SetAutoDelete(true);
		CUIXmlInit::InitWindow(Xml, StripNode, 0, FireModeStrip.Root);
		Widgets.Owner->AttachChild(FireModeStrip.Root);

		const char* View = Xml.ReadAttrib(StripNode, 0, "view", "icon");
		if (xr_strcmp(View, "label") == 0)
		{
			FireModeStrip.View = EFireModeSlotView::Label;
		}
		else if (xr_strcmp(View, "icon") == 0)
		{
			FireModeStrip.View = EFireModeSlotView::Icon;
		}
		FireModeStrip.IsHideSingle = Xml.ReadAttribInt(StripNode, 0, "hide_single", 1) != 0;
		FireModeStrip.IsAlwaysVisible = ReadAlways(Xml, StripNode, 0, false);
		HudWeaponExtrasDetail::ReadColor(Xml, "fire_mode_strip:active_color", 0, FireModeStrip.ActiveColor);
		HudWeaponExtrasDetail::ReadColor(Xml, "fire_mode_strip:inactive_color", 0, FireModeStrip.InactiveColor);

		const float ItemWidth = Xml.ReadAttribFlt(StripNode, 0, "item_width", 16.f);
		const float ItemHeight = Xml.ReadAttribFlt(StripNode, 0, "item_height", FireModeStrip.Root->GetHeight());
		const float Spacing = Xml.ReadAttribFlt(StripNode, 0, "spacing", 2.f);
		const bool IsVertical = Xml.ReadAttribInt(StripNode, 0, "vertical", 0) != 0;
		const bool HasText = Xml.NavigateToNode("fire_mode_strip:text", 0) != nullptr;

		for (u32 Index = 0; Index < HudWeaponExtrasDetail::MaxFireModeSlots; ++Index)
		{
			const float Step = float(Index) * ((IsVertical ? ItemHeight : ItemWidth) + Spacing);
			Frect Rect;
			Rect.set(IsVertical ? 0.f : Step, IsVertical ? Step : 0.f, (IsVertical ? 0.f : Step) + ItemWidth, (IsVertical ? Step : 0.f) + ItemHeight);
			CUIStatic* Slot = CreateSlot(FireModeStrip.Root, Rect);
			if (HasText)
			{
				CUIXmlInit::InitText(Xml, "fire_mode_strip:text", 0, Slot);
			}
			Slot->SetShader(InventoryUtilities::GetEquipmentIconsShader());
			Slot->TextureOff();
			SFxStatic Fx = MakeFx(Slot, FireModeStrip.IsAlwaysVisible);
			Fx.Text = 0xffffffff;
			Fx.Texture = 0xffffffff;
			FireModeStrip.Slots.push_back(Fx);
		}
		FireModeStrip.Root->Show(false);
	}

	constexpr const char* HintNode = "static_fire_mode:hint";
	if (Widgets.Owner && Xml.NavigateToNode(HintNode, 0))
	{
		FireModeHint.Wnd = MakeFx(UIHelper::CreateStatic(Xml, HintNode, Widgets.Owner, false), ReadAlways(Xml, HintNode, 0, true));
		FireModeHint.Duration = std::max(Xml.ReadAttribFlt(HintNode, 0, "duration", FireModeHint.Duration), 0.05f);
		FireModeHint.IsLabel = xr_strcmp(Xml.ReadAttrib(HintNode, 0, "view", "label"), "raw") != 0;
	}
}

void CUIHudWeaponExtras::LoadEvents(CUIXml& Xml)
{
	if (!Widgets.Owner)
	{
		return;
	}

	AmmoTypes.Wnd = MakeFx(UIHelper::CreateStatic(Xml, "static_ammo_types", Widgets.Owner, false), ReadAlways(Xml, "static_ammo_types", 0, false));
	if (AmmoTypes.Wnd.Wnd)
	{
		AmmoTypes.Separator = Xml.ReadAttrib("static_ammo_types", 0, "separator", "  ");
		AmmoTypes.MinTypes = (u32)std::max(Xml.ReadAttribInt("static_ammo_types", 0, "min_types", 2), 1);
		AmmoTypes.ActiveColor = AmmoTypes.Wnd.Text;
		AmmoTypes.InactiveColor = subst_alpha(AmmoTypes.Wnd.Text, color_get_A(AmmoTypes.Wnd.Text) / 2);
		HudWeaponExtrasDetail::ReadColor(Xml, "static_ammo_types:active_color", 0, AmmoTypes.ActiveColor);
		HudWeaponExtrasDetail::ReadColor(Xml, "static_ammo_types:inactive_color", 0, AmmoTypes.InactiveColor);
	}

	Misfire = MakeFx(UIHelper::CreateStatic(Xml, "static_misfire", Widgets.Owner, false), ReadAlways(Xml, "static_misfire", 0, true));
	if (Misfire.Wnd)
	{
		MisfireBlinkHz = Xml.ReadAttribFlt("static_misfire", 0, "blink", MisfireBlinkHz);
	}

	if (Xml.NavigateToNode("reload_progress", 0))
	{
		ReloadProgress = new CUIProgressShape();
		ReloadProgress->SetAutoDelete(true);
		Widgets.Owner->AttachChild(ReloadProgress);
		CUIXmlInit::InitProgressShape(Xml, "reload_progress", 0, ReloadProgress);
		ReloadProgress->Show(false);
		IsReloadProgressAlways = ReadAlways(Xml, "reload_progress", 0, true);
	}

	AmmoPickup = MakeFx(UIHelper::CreateStatic(Xml, "static_ammo_pickup", Widgets.Owner, false), ReadAlways(Xml, "static_ammo_pickup", 0, true));
	if (AmmoPickup.Wnd)
	{
		AmmoPickupFormat = Xml.ReadAttrib("static_ammo_pickup", 0, "format", "+%d");
		IsAmmoPickupNamed = Xml.ReadAttribInt("static_ammo_pickup", 0, "show_name", 0) != 0;
	}
}

void CUIHudWeaponExtras::TriggerPunch()
{
	CounterState.PunchStart = Device.fTimeGlobal;
}

void CUIHudWeaponExtras::Hide()
{
	HideFx(ChamberDot);
	if (Pips.Root)
	{
		Pips.Root->Show(false);
	}
	HideFx(AmmoTypes.Wnd);
	HideFx(NextAmmo);
	HideFx(NoAmmoText);
	if (ConditionBar)
	{
		ConditionBar->Show(false);
	}
	HideFx(BrokenIcon);
	if (FireModeStrip.Root)
	{
		FireModeStrip.Root->Show(false);
	}
	HideFx(FireModeHint.Wnd);
	FireModeHint.Start = -1.f;
	HideFx(Misfire);
	if (ReloadProgress)
	{
		ReloadProgress->Show(false);
	}
	HideFx(AmmoPickup);

	if (Widgets.ClipText && IsClipTouched)
	{
		IsClipTouched = false;
		Widgets.ClipText->SetWndPos(Counter.ClipBasePos);
		Widgets.ClipText->SetTextColor(HudWeaponExtrasDetail::ScaleAlpha(Counter.ClipBaseColor, LastCounterAlpha));
	}
	if (IsBadgeTouched)
	{
		IsBadgeTouched = false;
		if (Widgets.BadgeText)
		{
			Widgets.BadgeText->SetTextColor(HudWeaponExtrasDetail::ScaleAlpha(BadgeTextBaseColor, LastBadgeAlpha));
		}
		if (Widgets.CaliberText)
		{
			Widgets.CaliberText->SetTextColor(HudWeaponExtrasDetail::ScaleAlpha(CaliberTextBaseColor, LastBadgeAlpha));
		}
	}
	CounterState.PunchStart = -1.f;
	CounterState.RollStart = -1.f;
}

void CUIHudWeaponExtras::Update(const SHudWeaponFrame& Frame)
{
	LastCounterAlpha = Frame.CounterAlpha;
	LastBadgeAlpha = Frame.BadgeAlpha;
	Events = {};
	if (!Frame.IsFirearm || !Frame.Weapon)
	{
		Hide();
		FireModeItemId = u16(-1);
		LastFireMode = nullptr;
		CounterState.ItemId = u16(-1);
		WasMisfire = false;
		return;
	}

	UpdateCounter(Frame);
	UpdateAmmoTypes(Frame);
	UpdateBadge(Frame);
	UpdateFireModeStrip(Frame);
	UpdateFireModeHint(Frame);
	UpdateEvents(Frame);
}

void CUIHudWeaponExtras::UpdateCounter(const SHudWeaponFrame& Frame)
{
	if (!Widgets.ClipText)
	{
		return;
	}

	const float Now = Device.fTimeGlobal;
	const bool IsChamberSplit = Counter.Chamber != EChamberView::Sum && !Frame.IsGrenadeMode && !Frame.ClipInfinity;
	const int Chamber = IsChamberSplit ? Frame.Chamber : 0;
	const int Rounds = std::max(Frame.Clip - Chamber, 0);

	SCounterState& State = CounterState;
	const bool IsFresh = State.ItemId != Frame.ItemId;
	if (IsFresh)
	{
		const float PunchStart = State.PunchStart;
		State = {};
		State.ItemId = Frame.ItemId;
		State.LastDisplay = Rounds;
		State.WasGrenadeMode = Frame.IsGrenadeMode;
		State.PunchStart = PunchStart;
	}
	else if (State.LastClip >= 0 && !Frame.ClipInfinity)
	{
		if (State.WasGrenadeMode != Frame.IsGrenadeMode)
		{
			if (Counter.IsRollOnReload)
			{
				State.RollFrom = State.LastDisplay;
				State.RollStart = Now;
			}
		}
		else if (Frame.Clip < State.LastClip)
		{
			if (Counter.IsPunchOnShot)
			{
				State.PunchStart = Now;
			}
		}
		else if (Frame.Clip > State.LastClip && Counter.IsRollOnReload)
		{
			State.RollFrom = State.LastDisplay;
			State.RollStart = Now;
		}
	}
	State.WasGrenadeMode = Frame.IsGrenadeMode;
	State.LastClip = Frame.Clip;

	int Display = Rounds;
	if (State.RollStart >= 0.f)
	{
		const float Factor = (Now - State.RollStart) / Counter.RollTime;
		if (Factor >= 1.f)
		{
			State.RollStart = -1.f;
		}
		else
		{
			Display = iFloor(float(State.RollFrom) + float(Rounds - State.RollFrom) * Factor + 0.5f);
		}
	}
	State.LastDisplay = Display;

	const bool IsEmpty = Counter.Empty >= 0 && !Frame.ClipInfinity && Frame.Clip <= Counter.Empty;
	const bool IsLow = !IsEmpty && Counter.Low >= 0.f && !Frame.ClipInfinity && Frame.MagSize > 0 &&
		float(Frame.Clip) <= Counter.Low * float(Frame.MagSize);
	const bool IsWarning = IsLow || IsEmpty;
	if (IsWarning && !State.WasLow && !IsFresh)
	{
		HudWeaponScript::FireAmmoLow(Frame.ItemId, Frame.Clip);
		Events.IsAmmoLow = IsLow;
	}
	if (IsEmpty && !State.WasEmpty && !IsFresh)
	{
		Events.IsAmmoEmpty = true;
	}
	State.WasLow = IsWarning;
	State.WasEmpty = IsEmpty;

	if (Counter.IsEnabled)
	{
		string64 Text;
		if (Frame.ClipInfinity)
		{
			xr_strcpy(Text, "∞");
		}
		else if (IsEmpty && Counter.EmptyText.size())
		{
			xr_strcpy(Text, g_pStringTable->translate(Counter.EmptyText).c_str());
		}
		else if (Counter.Chamber == EChamberView::Separate && Chamber > 0)
		{
			xr_sprintf(Text, "%d+%d", Display, Chamber);
		}
		else
		{
			xr_sprintf(Text, "%d", Display);
		}
		Widgets.ClipText->SetText(Text);
	}

	const bool IsPunching = State.PunchStart >= 0.f;
	const bool IsColorFx = Counter.HasLowColor || Counter.HasEmptyColor || Counter.BlinkHz > 0.f;
	if (IsColorFx || IsPunching)
	{
		u32 Color = Counter.ClipBaseColor;
		if (IsEmpty && Counter.HasEmptyColor)
		{
			Color = Counter.EmptyColor;
		}
		else if (IsWarning && Counter.HasLowColor)
		{
			Color = Counter.LowColor;
		}

		float Alpha = Frame.CounterAlpha;
		if (IsWarning)
		{
			Alpha *= HudWeaponExtrasDetail::Pulse(Counter.BlinkHz);
		}

		Fvector2 Pos = Counter.ClipBasePos;
		if (IsPunching)
		{
			const float Factor = (Now - State.PunchStart) / Counter.PunchTime;
			if (Factor >= 1.f)
			{
				State.PunchStart = -1.f;
			}
			else
			{
				const float Strength = 1.f - Factor;
				if (Counter.HasPunchColor)
				{
					Color = HudWeaponExtrasDetail::LerpColor(Color, Counter.PunchColor, Strength);
				}
				Pos.x += Counter.PunchOffset.x * Strength;
				Pos.y += Counter.PunchOffset.y * Strength;
			}
		}

		IsClipTouched = true;
		Widgets.ClipText->SetWndPos(Pos);
		if (Widgets.ClipText->IsShown())
		{
			Widgets.ClipText->SetTextColor(HudWeaponExtrasDetail::ScaleAlpha(Color, Alpha));
		}
	}

	if (ChamberDot.Wnd)
	{
		if (Counter.Chamber == EChamberView::Dot && Chamber > 0)
		{
			PaintBase(ChamberDot, Frame.CounterAlpha);
		}
		else
		{
			HideFx(ChamberDot);
		}
	}

	UpdatePips(Frame, Rounds);
}

void CUIHudWeaponExtras::UpdatePips(const SHudWeaponFrame& Frame, int Rounds)
{
	if (!Pips.Root)
	{
		return;
	}

	const int Count = Frame.MagSize;
	const bool IsShown = !Frame.IsGrenadeMode && !Frame.ClipInfinity && Count > 0 && Count <= int(Pips.Items.size()) && Frame.CounterAlpha > 0.001f;
	Pips.Root->Show(IsShown);
	if (!IsShown)
	{
		return;
	}

	if (Pips.IsReplaceText)
	{
		Widgets.ClipText->Show(false);
	}

	for (int Index = 0; Index < int(Pips.Items.size()); ++Index)
	{
		const SFxStatic& Pip = Pips.Items[Index];
		if (Index >= Count)
		{
			HideFx(Pip);
			continue;
		}
		const u32 Color = Index < Rounds ? Pips.ActiveColor : Pips.SpentColor;
		Paint(Pip, Color, Color, Frame.CounterAlpha);
	}
}

void CUIHudWeaponExtras::UpdateAmmoTypes(const SHudWeaponFrame& Frame)
{
	if (!AmmoTypes.Wnd.Wnd)
	{
		return;
	}

	const CWeapon& Weapon = *Frame.Weapon;
	const float Alpha = PickAlpha(AmmoTypes.Wnd, Frame.BlockAlpha);
	if (Weapon.m_ammoTypes.size() < AmmoTypes.MinTypes || Alpha <= 0.001f)
	{
		HideFx(AmmoTypes.Wnd);
		return;
	}

	xr_string ActiveMarkup;
	xr_string InactiveMarkup;
	HudWeaponExtrasDetail::MakeMarkup(AmmoTypes.ActiveColor, Alpha, ActiveMarkup);
	HudWeaponExtrasDetail::MakeMarkup(AmmoTypes.InactiveColor, Alpha, InactiveMarkup);

	const u32 Current = Weapon.GetAmmoType();
	xr_string Text;
	for (u32 Index = 0; Index < Weapon.m_ammoTypes.size(); ++Index)
	{
		const shared_str& Section = Weapon.m_ammoTypes[Index];
		if (Index)
		{
			Text += AmmoTypes.Separator;
		}
		Text += Index == Current ? ActiveMarkup : InactiveMarkup;
		Text += HudWeaponLabel::AmmoShortLabel(Section).c_str();
		string16 Count;
		xr_sprintf(Count, " %d", Weapon.GetAmmoCount_forType(Section));
		Text += Count;
	}

	AmmoTypes.Wnd.Wnd->Show(true);
	if (Text != AmmoTypes.LastText)
	{
		AmmoTypes.LastText = Text;
		AmmoTypes.Wnd.Wnd->SetText(Text.c_str());
	}
}

void CUIHudWeaponExtras::UpdateBadge(const SHudWeaponFrame& Frame)
{
	if (!Widgets.Badge)
	{
		return;
	}

	CWeapon& Weapon = *Frame.Weapon;
	const bool IsBadgeVisible = Widgets.Badge->IsShown();

	if (NextAmmo.Wnd)
	{
		const int Next = IsBadgeVisible ? HudWeaponExtrasDetail::FindNextAmmoType(Weapon) : -1;
		if (Next >= 0)
		{
			xr_string Text = NextAmmoPrefix;
			Text += HudWeaponLabel::AmmoShortLabel(Weapon.m_ammoTypes[Next]).c_str();
			NextAmmo.Wnd->SetText(Text.c_str());
			PaintBase(NextAmmo, PickAlpha(NextAmmo, Frame.BadgeAlpha));
		}
		else
		{
			HideFx(NextAmmo);
		}
	}

	const bool IsNoAmmo = !Frame.ClipInfinity && Weapon.GetSuitableAmmoTotal() <= 0;
	if (HasNoAmmoColor)
	{
		IsBadgeTouched = true;
		const auto PaintText = [&](CUIStatic* Wnd, u32 BaseColor)
		{
			if (Wnd && Wnd->IsShown())
			{
				Wnd->SetTextColor(HudWeaponExtrasDetail::ScaleAlpha(IsNoAmmo ? NoAmmoColor : BaseColor, Frame.BadgeAlpha));
			}
		};
		PaintText(Widgets.BadgeText, BadgeTextBaseColor);
		PaintText(Widgets.CaliberText, CaliberTextBaseColor);
	}
	if (NoAmmoText.Wnd)
	{
		if (IsNoAmmo && IsBadgeVisible)
		{
			PaintBase(NoAmmoText, PickAlpha(NoAmmoText, Frame.BadgeAlpha));
		}
		else
		{
			HideFx(NoAmmoText);
		}
	}

	if (ConditionBar)
	{
		const float Alpha = IsConditionBarAlways ? 1.f : Frame.BadgeAlpha;
		ConditionBar->Show(IsBadgeVisible && Alpha > 0.001f);
		ConditionBar->SetProgressPos(Weapon.GetCondition());
	}

	if (BrokenIcon.Wnd)
	{
		if (IsBadgeVisible && Weapon.GetConditionMisfireProbability() > 0.f)
		{
			PaintBase(BrokenIcon, PickAlpha(BrokenIcon, Frame.BadgeAlpha));
		}
		else
		{
			HideFx(BrokenIcon);
		}
	}

	const shared_str& Override = HudWeaponScript::Get().BadgeOverride;
	if (Override.size())
	{
		CUIStatic* Target = Widgets.CaliberText && Widgets.CaliberText->IsShown() ? Widgets.CaliberText : Widgets.BadgeText;
		if (Target)
		{
			Target->SetText(g_pStringTable->translate(Override).c_str());
		}
	}
}

void CUIHudWeaponExtras::UpdateFireModeStrip(const SHudWeaponFrame& Frame)
{
	if (!FireModeStrip.Root)
	{
		return;
	}

	const float Alpha = FireModeStrip.IsAlwaysVisible ? 1.f : Frame.BlockAlpha;
	const xr_vector<s8>* Modes = Frame.Magazined ? &Frame.Magazined->GetFireModes() : nullptr;
	const u32 MinModes = FireModeStrip.IsHideSingle ? 2 : 1;
	if (!Modes || Frame.IsGrenadeMode || Modes->size() < MinModes || Alpha <= 0.001f)
	{
		FireModeStrip.Root->Show(false);
		return;
	}

	const u32 Count = std::min<u32>(u32(Modes->size()), u32(FireModeStrip.Slots.size()));
	const u32 Current = Frame.Magazined->GetCurFireModeIndex();
	const u32 Signature = (u32(Frame.ItemId) << 16) | (Count << 8) | Current;
	if (FireModeStrip.ItemId != Frame.ItemId || FireModeStrip.Signature != Signature)
	{
		FireModeStrip.ItemId = Frame.ItemId;
		FireModeStrip.Signature = Signature;
		for (u32 Index = 0; Index < Count; ++Index)
		{
			CUIStatic* Slot = FireModeStrip.Slots[Index].Wnd;
			string16 CodeText;
			HudFireMode::FormatCode((*Modes)[Index], CodeText);
			const shared_str Code = CodeText;

			shared_str IconName;
			if (FireModeStrip.View == EFireModeSlotView::Icon && Widgets.FireModes && Widgets.FireModes->FindIcon(Code, IconName) &&
				CUITextureMaster::ItemExist(IconName.c_str()))
			{
				Slot->InitTexture(IconName.c_str());
				Slot->SetStretchTexture(true);
				Slot->TextureOn();
				Slot->SetText("");
				continue;
			}

			xr_string Text;
			HudWeaponExtrasDetail::ResolveFireModeText(Widgets.FireModes, Code, FireModeStrip.View != EFireModeSlotView::Raw, Text);
			Slot->TextureOff();
			Slot->SetText(Text.c_str());
		}
	}

	FireModeStrip.Root->Show(true);
	for (u32 Index = 0; Index < FireModeStrip.Slots.size(); ++Index)
	{
		const SFxStatic& Slot = FireModeStrip.Slots[Index];
		if (Index >= Count)
		{
			HideFx(Slot);
			continue;
		}
		const u32 Color = Index == Current ? FireModeStrip.ActiveColor : FireModeStrip.InactiveColor;
		Paint(Slot, Color, Color, Alpha);
	}
}

void CUIHudWeaponExtras::UpdateFireModeHint(const SHudWeaponFrame& Frame)
{
	const bool IsChanged = FireModeItemId == Frame.ItemId && LastFireMode.size() && Frame.FireMode.size() && LastFireMode != Frame.FireMode;
	FireModeItemId = Frame.ItemId;
	LastFireMode = Frame.FireMode;

	if (IsChanged)
	{
		HudWeaponScript::FireFireModeChanged(Frame.ItemId, Frame.FireMode.c_str());
		Events.IsFireModeChanged = true;
		HudWeaponExtrasDetail::ResolveFireModeText(Widgets.FireModes, Frame.FireMode, true, Events.FireModeText);
		if (FireModeHint.Wnd.Wnd)
		{
			xr_string Text;
			HudWeaponExtrasDetail::ResolveFireModeText(Widgets.FireModes, Frame.FireMode, FireModeHint.IsLabel, Text);
			FireModeHint.Wnd.Wnd->SetText(Text.c_str());
			FireModeHint.Start = Device.fTimeGlobal;
		}
	}

	if (!FireModeHint.Wnd.Wnd)
	{
		return;
	}
	if (FireModeHint.Start < 0.f)
	{
		HideFx(FireModeHint.Wnd);
		return;
	}

	const float Factor = (Device.fTimeGlobal - FireModeHint.Start) / FireModeHint.Duration;
	if (Factor >= 1.f)
	{
		FireModeHint.Start = -1.f;
		HideFx(FireModeHint.Wnd);
		return;
	}

	constexpr float FadeStart = 0.6f;
	const float Fade = Factor < FadeStart ? 1.f : 1.f - (Factor - FadeStart) / (1.f - FadeStart);
	PaintBase(FireModeHint.Wnd, PickAlpha(FireModeHint.Wnd, Frame.BlockAlpha) * Fade);
}

void CUIHudWeaponExtras::UpdateEvents(const SHudWeaponFrame& Frame)
{
	CWeapon& Weapon = *Frame.Weapon;

	const bool IsMisfire = Weapon.IsMisfire();
	Events.IsMisfire = IsMisfire && !WasMisfire;
	WasMisfire = IsMisfire;

	if (Misfire.Wnd)
	{
		if (IsMisfire)
		{
			PaintBase(Misfire, PickAlpha(Misfire, Frame.BlockAlpha) * HudWeaponExtrasDetail::Pulse(MisfireBlinkHz));
		}
		else
		{
			HideFx(Misfire);
		}
	}

	if (ReloadProgress)
	{
		const float Alpha = IsReloadProgressAlways ? 1.f : Frame.BlockAlpha;
		const bool IsReloading = Weapon.GetState() == CWeapon::eReload && Alpha > 0.001f;
		ReloadProgress->Show(IsReloading);
		if (IsReloading)
		{
			float Progress = 0.f;
			if (Weapon.IsTriStateReload() && Frame.MagSize > 0)
			{
				Progress = float(Frame.Clip) / float(Frame.MagSize);
			}
			else if (Weapon.m_dwMotionEndTm > Weapon.m_dwMotionStartTm)
			{
				const u32 Elapsed = Device.dwTimeGlobal > Weapon.m_dwMotionStartTm ? Device.dwTimeGlobal - Weapon.m_dwMotionStartTm : 0;
				Progress = float(Elapsed) / float(Weapon.m_dwMotionEndTm - Weapon.m_dwMotionStartTm);
			}
			ReloadProgress->SetPos(clampr(Progress, 0.f, 1.f));
		}
	}

	if (AmmoPickup.Wnd)
	{
		CGameObject* Target = Frame.Actor ? Frame.Actor->ObjectWeLookingAt() : nullptr;
		CInventoryItem* TargetItem = Target ? Target->cast_inventory_item() : nullptr;
		CWeaponAmmo* Ammo = TargetItem ? TargetItem->cast_weapon_ammo() : nullptr;
		if (Ammo && Ammo->m_boxCurr > 0 && HudWeaponExtrasDetail::IsCompatibleAmmo(Weapon, Ammo->m_section_id))
		{
			string16 Count;
			xr_sprintf(Count, "%d", int(Ammo->m_boxCurr));
			xr_string Line = AmmoPickupFormat;
			const size_t Token = Line.find("%d");
			if (Token != xr_string::npos)
			{
				Line.replace(Token, 2, Count);
			}
			else
			{
				Line += Count;
			}
			xr_string Text;
			if (IsAmmoPickupNamed)
			{
				Text = HudWeaponLabel::AmmoShortLabel(Ammo->m_section_id).c_str();
				Text += " ";
			}
			Text += Line;
			AmmoPickup.Wnd->SetText(Text.c_str());
			PaintBase(AmmoPickup, PickAlpha(AmmoPickup, Frame.BlockAlpha));
		}
		else
		{
			HideFx(AmmoPickup);
		}
	}
}
