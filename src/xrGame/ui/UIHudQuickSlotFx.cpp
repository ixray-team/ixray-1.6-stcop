#include "StdAfx.h"
#include "UIHudQuickSlotFx.h"

#include "../Actor.h"
#include "../ActorCondition.h"
#include "../../xrCore/EngineExternal.h"
#include "../../xrEngine/string_table.h"
#include "../../xrUI/xrUIXmlParser.h"
#include "../../xrUI/UIXmlInit.h"
#include "../../xrUI/UIHelper.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include "../../xrUI/Widgets/UI3dStatic.h"

namespace HudQuickSlotDetail
{
	u32 ScaleAlpha(u32 Color, float Alpha)
	{
		return subst_alpha(Color, u32(clampr(iFloor(float(color_get_A(Color)) * Alpha), 0, 255)));
	}

	u32 LerpRgb(u32 From, u32 To, float Factor)
	{
		const float K = clampr(Factor, 0.f, 1.f);
		const auto Mix = [K](u32 A, u32 B)
		{
			return u32(iFloor(float(A) + (float(B) - float(A)) * K + 0.5f));
		};
		return color_argb(
			color_get_A(From),
			Mix(color_get_R(From), color_get_R(To)),
			Mix(color_get_G(From), color_get_G(To)),
			Mix(color_get_B(From), color_get_B(To)));
	}

	bool ReadColor(CUIXml& Xml, const char* Path, u32& OutColor)
	{
		if (!Xml.NavigateToNode(Path, 0))
		{
			return false;
		}
		OutColor = CUIXmlInit::GetColor(Xml, Path, 0, OutColor);
		return true;
	}

	void Trim(xr_string& Text)
	{
		const size_t Begin = Text.find_first_not_of(" \t");
		if (Begin == xr_string::npos)
		{
			Text.clear();
			return;
		}
		const size_t End = Text.find_last_not_of(" \t");
		Text = Text.substr(Begin, End - Begin + 1);
	}

	bool ParseKind(const xr_string& Name, EHudQuickHintKind& OutKind, float& OutThreshold)
	{
		struct SKindDesc
		{
			const char* Name;
			EHudQuickHintKind Kind;
			float Threshold;
		};
		static const SKindDesc Kinds[] = {
			{"health", EHudQuickHintKind::Health, 0.5f},
			{"bleeding", EHudQuickHintKind::Bleeding, 0.f},
			{"radiation", EHudQuickHintKind::Radiation, 0.1f},
			{"psy", EHudQuickHintKind::Psy, 0.5f},
			{"power", EHudQuickHintKind::Power, 0.3f},
			{"satiety", EHudQuickHintKind::Satiety, 0.3f},
			{"thirst", EHudQuickHintKind::Thirst, 0.3f},
		};
		for (const SKindDesc& Desc : Kinds)
		{
			if (xr_strcmp(Name.c_str(), Desc.Name) == 0)
			{
				OutKind = Desc.Kind;
				OutThreshold = Desc.Threshold;
				return true;
			}
		}
		return false;
	}
} // namespace HudQuickSlotDetail

namespace HudQuickHint
{
	void Parse(const shared_str& Section, xr_vector<SHudQuickHintRule>& OutRules)
	{
		OutRules.clear();
		if (!Section.size() || !pSettings->section_exist(Section) || !pSettings->line_exist(Section, "hud_quick_hint"))
		{
			return;
		}

		const char* Value = pSettings->r_string(Section, "hud_quick_hint");
		const int Count = _GetItemCount(Value);
		for (int Index = 0; Index < Count; ++Index)
		{
			string128 Item;
			_GetItem(Value, Index, Item);
			xr_string Text = Item;
			xr_string Name = Text;
			xr_string Threshold;
			const size_t Colon = Text.find(':');
			if (Colon != xr_string::npos)
			{
				Name = Text.substr(0, Colon);
				Threshold = Text.substr(Colon + 1);
			}
			HudQuickSlotDetail::Trim(Name);
			HudQuickSlotDetail::Trim(Threshold);

			SHudQuickHintRule Rule;
			if (!HudQuickSlotDetail::ParseKind(Name, Rule.Kind, Rule.Threshold))
			{
				Msg("! hud_quick_hint: unknown condition [%s] in [%s]", Name.c_str(), Section.c_str());
				continue;
			}
			if (!Threshold.empty())
			{
				Rule.Threshold = float(atof(Threshold.c_str()));
			}
			OutRules.push_back(Rule);
		}
	}

	bool IsActive(const xr_vector<SHudQuickHintRule>& Rules, CActor& Actor)
	{
		CActorCondition& Conditions = Actor.conditions();
		for (const SHudQuickHintRule& Rule : Rules)
		{
			bool IsMatch = false;
			switch (Rule.Kind)
			{
			case EHudQuickHintKind::Health:
				IsMatch = Conditions.GetHealth() < Rule.Threshold;
				break;
			case EHudQuickHintKind::Bleeding:
				IsMatch = Conditions.BleedingSpeed() > Rule.Threshold;
				break;
			case EHudQuickHintKind::Radiation:
				IsMatch = Conditions.GetRadiation() > Rule.Threshold;
				break;
			case EHudQuickHintKind::Psy:
				IsMatch = Conditions.GetPsyHealth() < Rule.Threshold;
				break;
			case EHudQuickHintKind::Power:
				IsMatch = Conditions.GetPower() < Rule.Threshold;
				break;
			case EHudQuickHintKind::Satiety:
				IsMatch = Conditions.GetSatiety() < Rule.Threshold;
				break;
			case EHudQuickHintKind::Thirst:
				IsMatch = Conditions.GetThirst() < Rule.Threshold;
				break;
			}
			if (IsMatch)
			{
				return true;
			}
		}
		return false;
	}
} // namespace HudQuickHint

void CUIHudQuickSlotFx::LoadBackFromXml(CUIXml& Xml, const char* SlotPath, CUI3dStatic* InSlot)
{
	if (!InSlot)
	{
		return;
	}

	string256 Path;
	xr_sprintf(Path, "%s:hint_glow", SlotPath);
	if (Xml.NavigateToNode(Path, 0))
	{
		Glow = UIHelper::CreateStatic(Xml, Path, InSlot, false);
		if (Glow)
		{
			GlowBaseColor = Glow->GetTextureColor();
			GlowBlinkHz = Xml.ReadAttribFlt(Path, 0, "blink", GlowBlinkHz);
			Glow->Show(false);
		}
	}
}

void CUIHudQuickSlotFx::LoadFromXml(CUIXml& Xml, const char* SlotPath, int SlotIndex, CUI3dStatic* InSlot, CUIStatic* Counter)
{
	Slot = InSlot;
	if (!Slot)
	{
		return;
	}
	BasePos = Slot->GetWndPos();

	string256 Path;
	xr_sprintf(Path, "%s:counter", SlotPath);
	if (Counter && Xml.NavigateToNode(Path, 0))
	{
		const char* CounterFormat = Xml.ReadAttrib(Path, 0, "format", nullptr);
		if (CounterFormat && CounterFormat[0])
		{
			HasFormat = true;
			Format = CounterFormat;
		}
		IsHideSingle = Xml.ReadAttribInt(Path, 0, "hide_single", 0) != 0;
		Low = Xml.ReadAttribInt(Path, 0, "low", -1);
		xr_sprintf(Path, "%s:counter:low_color", SlotPath);
		HasLowColor = HudQuickSlotDetail::ReadColor(Xml, Path, LowColor);
		xr_sprintf(Path, "%s:counter:empty_color", SlotPath);
		HasEmptyColor = HudQuickSlotDetail::ReadColor(Xml, Path, EmptyColor);
	}

	xr_sprintf(Path, "%s:key", SlotPath);
	if (Xml.NavigateToNode(Path, 0))
	{
		Key = UIHelper::CreateStatic(Xml, Path, Slot, false);
		if (Key)
		{
			KeyBaseColor = Key->GetTextColor();
			string64 DefaultId;
			xr_sprintf(DefaultId, "quick_use_str_%d", SlotIndex + 1);
			KeyStringId = Xml.ReadAttrib(Path, 0, "st", DefaultId);
			IsKeyFirstOnly = Xml.ReadAttribInt(Path, 0, "first", 1) != 0;
		}
	}

	xr_sprintf(Path, "%s:use_fx", SlotPath);
	if (Xml.NavigateToNode(Path, 0))
	{
		IsUseFxEnabled = true;
		UseFxTime = std::max(Xml.ReadAttribFlt(Path, 0, "time", UseFxTime), 0.01f);
		UseFxOffset.x = Xml.ReadAttribFlt(Path, 0, "offset_x", UseFxOffset.x);
		UseFxOffset.y = Xml.ReadAttribFlt(Path, 0, "offset_y", UseFxOffset.y);
		xr_sprintf(Path, "%s:use_fx:color", SlotPath);
		HasUseFxColor = HudQuickSlotDetail::ReadColor(Xml, Path, UseFxColor);
	}
}

void CUIHudQuickSlotFx::FormatCounter(u32 Count, string64& OutText) const
{
	string16 Number;
	xr_sprintf(Number, "%u", Count);
	if (!HasFormat)
	{
		xr_sprintf(OutText, "%s%s", EngineExternal().GetInventoryItemCountPrefix().c_str(), Number);
		return;
	}

	xr_string Text = Format;
	const size_t Token = Text.find("%d");
	if (Token != xr_string::npos)
	{
		Text.replace(Token, 2, Number);
	}
	else
	{
		Text += Number;
	}
	xr_strcpy(OutText, Text.c_str());
}

bool CUIHudQuickSlotFx::IsCounterVisible(u32 Count) const
{
	return !IsHideSingle || Count != 1;
}

u32 CUIHudQuickSlotFx::PickCounterColor(u32 Count, u32 BaseColor) const
{
	if (HasEmptyColor && Count == 0)
	{
		return EmptyColor;
	}
	if (HasLowColor && Low >= 0 && Count > 0 && int(Count) <= Low)
	{
		return subst_alpha(LowColor, color_get_A(BaseColor));
	}
	return BaseColor;
}

void CUIHudQuickSlotFx::Update(CActor& Actor, const shared_str& Section, u32 Count, u32 InIconColor)
{
	if (!Slot)
	{
		return;
	}

	IsActive = true;
	IconColor = InIconColor;

	if (Key)
	{
		STRING_VALUE Value = g_pStringTable->FormatObjectHint(KeyStringId);
		xr_string Text = Value.size() ? Value.c_str() : "";
		if (IsKeyFirstOnly)
		{
			const size_t Comma = Text.find(',');
			if (Comma != xr_string::npos)
			{
				Text.resize(Comma);
			}
		}
		if (Text != KeyText)
		{
			KeyText = Text;
			Key->SetText(KeyText.c_str());
		}
	}

	if (IsUseFxEnabled && Section == LastSection && Count < LastCount)
	{
		UseFxStart = Device.fTimeGlobal;
	}
	LastSection = Section;
	LastCount = Count;

	IsGlowActive = false;
	if (Glow)
	{
		if (HintSection != Section)
		{
			HintSection = Section;
			HudQuickHint::Parse(Section, HintRules);
		}
		IsGlowActive = Count > 0 && !HintRules.empty() && HudQuickHint::IsActive(HintRules, Actor);
	}
}

void CUIHudQuickSlotFx::Tick(float Alpha)
{
	if (!Slot || !IsActive || !Slot->IsShown())
	{
		return;
	}

	if (Key)
	{
		const u32 Color = HasEmptyColor && LastCount == 0 ? EmptyColor : KeyBaseColor;
		Key->SetTextColor(HudQuickSlotDetail::ScaleAlpha(Color, Alpha));
	}

	if (IsUseFxEnabled)
	{
		Fvector2 Pos = BasePos;
		u32 Color = IconColor;
		if (UseFxStart >= 0.f)
		{
			const float Factor = (Device.fTimeGlobal - UseFxStart) / UseFxTime;
			if (Factor >= 1.f)
			{
				UseFxStart = -1.f;
			}
			else
			{
				const float Strength = 1.f - Factor;
				Pos.x += UseFxOffset.x * Strength;
				Pos.y += UseFxOffset.y * Strength;
				if (HasUseFxColor)
				{
					Color = HudQuickSlotDetail::LerpRgb(IconColor, UseFxColor, Strength);
				}
			}
		}
		if (UseFxStart >= 0.f || IsPosTouched)
		{
			Slot->SetWndPos(Pos);
			Slot->SetTextureColor(Color);
			IsPosTouched = UseFxStart >= 0.f;
		}
	}

	if (Glow)
	{
		if (IsGlowActive)
		{
			float Pulse = 1.f;
			if (GlowBlinkHz > 0.f)
			{
				Pulse = 0.55f + 0.45f * std::cos(PI_MUL_2 * GlowBlinkHz * Device.fTimeGlobal);
			}
			Glow->Show(true);
			Glow->SetTextureColor(HudQuickSlotDetail::ScaleAlpha(GlowBaseColor, Alpha * Pulse));
		}
		else
		{
			Glow->Show(false);
		}
	}
}

void CUIHudQuickSlotFx::Reset()
{
	IsActive = false;
	IsGlowActive = false;
	IconSection = nullptr;
	LastSection = nullptr;
	LastCount = 0;
	UseFxStart = -1.f;
	if (Slot && IsPosTouched)
	{
		Slot->SetWndPos(BasePos);
		IsPosTouched = false;
	}
	if (Glow)
	{
		Glow->Show(false);
	}
}
