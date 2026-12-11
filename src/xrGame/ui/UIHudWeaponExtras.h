#pragma once

#include "UIHudFireModeTable.h"

class CUIXml;
class CUIWindow;
class CUIStatic;
class CUIProgressBar;
class CUIProgressShape;
class CInventoryItem;
class CWeapon;
class CWeaponMagazined;
class CActor;
struct lua_State;

struct SHudWeaponFrame final
{
	CActor* Actor = nullptr;
	CInventoryItem* Item = nullptr;
	CWeapon* Weapon = nullptr;
	CWeaponMagazined* Magazined = nullptr;
	u16 ItemId = u16(-1);
	bool IsFirearm = false;
	bool IsGrenadeMode = false;
	bool ClipInfinity = false;
	int Clip = 0;
	int Chamber = 0;
	int MagSize = 0;
	shared_str FireMode;
	float BlockAlpha = 1.f;
	float CounterAlpha = 1.f;
	float BadgeAlpha = 1.f;
};

struct SHudWeaponWidgets final
{
	CUIWindow* Owner = nullptr;
	CUIWindow* CounterContainer = nullptr;
	CUIStatic* ClipText = nullptr;
	CUIWindow* Badge = nullptr;
	CUIStatic* BadgeText = nullptr;
	CUIStatic* CaliberText = nullptr;
	int BadgeXmlIndex = 0;
	const CUIHudFireModeTable* FireModes = nullptr;
};

namespace HudWeaponScript
{
	struct SState final
	{
		bool Visible = true;
		u32 FlashRequest = 0;
		shared_str BadgeOverride;
		shared_str OnAmmoLow;
		shared_str OnFireModeChanged;
	};

	SState& Get();
	void FireAmmoLow(u16 ItemId, int Clip);
	void FireFireModeChanged(u16 ItemId, const char* Code);
	void Register(lua_State* L);
} // namespace HudWeaponScript

namespace HudWeaponLabel
{
	shared_str AmmoShortLabel(const shared_str& AmmoSection);
} // namespace HudWeaponLabel

struct SHudWeaponEvents final
{
	bool IsAmmoLow = false;
	bool IsAmmoEmpty = false;
	bool IsMisfire = false;
	bool IsFireModeChanged = false;
	xr_string FireModeText;
};

class CUIHudWeaponExtras final
{
public:
	void LoadFromXml(CUIXml& Xml, const SHudWeaponWidgets& Widgets);
	void Update(const SHudWeaponFrame& Frame);
	void Hide();
	void TriggerPunch();
	bool HasFireModeStrip() const { return FireModeStrip.Root != nullptr; }
	const SHudWeaponEvents& GetEvents() const { return Events; }

private:
	enum class EChamberView : u8
	{
		Sum,
		Separate,
		Dot,
	};

	enum class EFireModeSlotView : u8
	{
		Raw,
		Label,
		Icon,
	};

	struct SFxStatic final
	{
		CUIStatic* Wnd = nullptr;
		u32 Text = 0xffffffff;
		u32 Texture = 0xffffffff;
		bool IsAlwaysVisible = false;
	};

	struct SCounterFx final
	{
		EChamberView Chamber = EChamberView::Sum;
		bool IsPunchOnShot = false;
		bool IsRollOnReload = false;
		float PunchTime = 0.15f;
		Fvector2 PunchOffset = {0.f, -3.f};
		bool HasPunchColor = false;
		u32 PunchColor = 0xffffffff;
		float RollTime = 0.35f;
		float Low = -1.f;
		int Empty = -1;
		bool HasLowColor = false;
		u32 LowColor = 0xffffffff;
		bool HasEmptyColor = false;
		u32 EmptyColor = 0xffffffff;
		float BlinkHz = 0.f;
		shared_str EmptyText;
		u32 ClipBaseColor = 0xffffffff;
		Fvector2 ClipBasePos = {0.f, 0.f};
		bool IsEnabled = false;
	};

	struct SCounterState final
	{
		u16 ItemId = u16(-1);
		int LastClip = -1;
		int LastDisplay = 0;
		bool WasGrenadeMode = false;
		bool WasLow = false;
		bool WasEmpty = false;
		float PunchStart = -1.f;
		float RollStart = -1.f;
		int RollFrom = 0;
		int RollTo = 0;
	};

	struct SPips final
	{
		CUIWindow* Root = nullptr;
		xr_vector<SFxStatic> Items;
		u32 ActiveColor = 0xffffffff;
		u32 SpentColor = color_rgba(255, 255, 255, 60);
		bool IsReplaceText = true;
	};

	struct SFireModeStrip final
	{
		CUIWindow* Root = nullptr;
		xr_vector<SFxStatic> Slots;
		EFireModeSlotView View = EFireModeSlotView::Raw;
		u32 ActiveColor = 0xffffffff;
		u32 InactiveColor = color_rgba(255, 255, 255, 90);
		bool IsHideSingle = true;
		bool IsAlwaysVisible = false;
		u16 ItemId = u16(-1);
		u32 Signature = 0;
	};

	struct SAmmoTypes final
	{
		SFxStatic Wnd;
		xr_string Separator = "  ";
		u32 ActiveColor = 0xffffffff;
		u32 InactiveColor = 0xffffffff;
		u32 MinTypes = 2;
		xr_string LastText;
	};

	struct SFireModeHint final
	{
		SFxStatic Wnd;
		float Duration = 0.6f;
		float Start = -1.f;
		bool IsLabel = true;
	};

	void LoadCounter(CUIXml& Xml);
	void LoadBadge(CUIXml& Xml);
	void LoadFireMode(CUIXml& Xml);
	void LoadEvents(CUIXml& Xml);

	void UpdateCounter(const SHudWeaponFrame& Frame);
	void UpdatePips(const SHudWeaponFrame& Frame, int Rounds);
	void UpdateAmmoTypes(const SHudWeaponFrame& Frame);
	void UpdateBadge(const SHudWeaponFrame& Frame);
	void UpdateFireModeStrip(const SHudWeaponFrame& Frame);
	void UpdateFireModeHint(const SHudWeaponFrame& Frame);
	void UpdateEvents(const SHudWeaponFrame& Frame);

	static bool ReadAlways(CUIXml& Xml, const char* Path, int Index, bool Default);
	static SFxStatic MakeFx(CUIStatic* Wnd, bool IsAlwaysVisible);
	static void Paint(const SFxStatic& Fx, u32 Text, u32 Texture, float Alpha);
	static void PaintBase(const SFxStatic& Fx, float Alpha);
	static float PickAlpha(const SFxStatic& Fx, float BlockAlpha);
	static void HideFx(const SFxStatic& Fx);
	static CUIStatic* CreateSlot(CUIWindow* Parent, const Frect& Rect);

	SHudWeaponWidgets Widgets;

	SCounterFx Counter;
	SCounterState CounterState;
	SFxStatic ChamberDot;
	SPips Pips;
	SAmmoTypes AmmoTypes;

	SFxStatic NextAmmo;
	xr_string NextAmmoPrefix = "> ";
	bool HasNoAmmoColor = false;
	u32 NoAmmoColor = 0xffffffff;
	u32 BadgeTextBaseColor = 0xffffffff;
	u32 CaliberTextBaseColor = 0xffffffff;
	SFxStatic NoAmmoText;
	CUIProgressBar* ConditionBar = nullptr;
	bool IsConditionBarAlways = false;
	SFxStatic BrokenIcon;
	bool IsBadgeTouched = false;
	bool IsClipTouched = false;
	float LastCounterAlpha = 1.f;
	float LastBadgeAlpha = 1.f;

	SFireModeStrip FireModeStrip;
	SFireModeHint FireModeHint;
	u16 FireModeItemId = u16(-1);
	shared_str LastFireMode;

	SFxStatic Misfire;
	float MisfireBlinkHz = 2.f;
	bool WasMisfire = false;
	SHudWeaponEvents Events;
	CUIProgressShape* ReloadProgress = nullptr;
	bool IsReloadProgressAlways = false;
	SFxStatic AmmoPickup;
	xr_string AmmoPickupFormat = "+%d";
	bool IsAmmoPickupNamed = false;

};
