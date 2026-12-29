#pragma once

class CUIXml;
class CUIStatic;
class CUI3dStatic;
class CActor;

enum class EHudQuickHintKind : u8
{
	Health,
	Bleeding,
	Radiation,
	Psy,
	Power,
	Satiety,
	Thirst,
};

struct SHudQuickHintRule final
{
	EHudQuickHintKind Kind = EHudQuickHintKind::Health;
	float Threshold = 0.f;
};

namespace HudQuickHint
{
	void Parse(const shared_str& Section, xr_vector<SHudQuickHintRule>& OutRules);
	bool IsActive(const xr_vector<SHudQuickHintRule>& Rules, CActor& Actor);
} // namespace HudQuickHint

class CUIHudQuickSlotFx final
{
public:
	void LoadBackFromXml(CUIXml& Xml, const char* SlotPath, CUI3dStatic* Slot);
	void LoadFromXml(CUIXml& Xml, const char* SlotPath, int SlotIndex, CUI3dStatic* Slot, CUIStatic* Counter);

	bool IsIconCached(const shared_str& Section, bool Use3D) const { return IconSection == Section && IconIs3D == Use3D; }
	void SetIconCached(const shared_str& Section, bool Use3D)
	{
		IconSection = Section;
		IconIs3D = Use3D;
	}

	void FormatCounter(u32 Count, string64& OutText) const;
	bool IsCounterVisible(u32 Count) const;
	u32 PickCounterColor(u32 Count, u32 BaseColor) const;

	void Update(CActor& Actor, const shared_str& Section, u32 Count, u32 IconColor);
	void Tick(float Alpha);
	void Reset();

private:
	CUI3dStatic* Slot = nullptr;
	Fvector2 BasePos = {0.f, 0.f};
	shared_str IconSection;
	bool IconIs3D = false;

	bool HasFormat = false;
	xr_string Format;
	bool IsHideSingle = false;
	int Low = -1;
	bool HasLowColor = false;
	u32 LowColor = 0xffffffff;
	bool HasEmptyColor = false;
	u32 EmptyColor = 0xffffffff;

	CUIStatic* Key = nullptr;
	u32 KeyBaseColor = 0xffffffff;
	shared_str KeyStringId;
	bool IsKeyFirstOnly = true;
	xr_string KeyText;

	bool IsUseFxEnabled = false;
	float UseFxTime = 0.2f;
	Fvector2 UseFxOffset = {0.f, -3.f};
	bool HasUseFxColor = false;
	u32 UseFxColor = 0xffffffff;
	float UseFxStart = -1.f;
	shared_str LastSection;
	u32 LastCount = 0;
	bool IsPosTouched = false;
	u32 IconColor = 0xffffffff;
	bool IsActive = false;
	bool IsGlowActive = false;

	CUIStatic* Glow = nullptr;
	u32 GlowBaseColor = 0xffffffff;
	float GlowBlinkHz = 1.5f;
	shared_str HintSection;
	xr_vector<SHudQuickHintRule> HintRules;
};
