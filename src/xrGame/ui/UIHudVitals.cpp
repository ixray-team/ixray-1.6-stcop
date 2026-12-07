#include "StdAfx.h"
#include "UIHudVitals.h"

#include "../../xrEngine/string_table.h"
#include "../../xrUI/xrUIXmlParser.h"
#include "../../xrUI/UIXmlInit.h"
#include "../../xrUI/UIHelper.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include "../../xrUI/Widgets/UIProgressBar.h"

u32 CUIHudVitalsUtils::ScaleAlpha(u32 Color, float Alpha)
{
	return subst_alpha(Color, u32(clampr(iFloor(float(color_get_A(Color)) * Alpha), 0, 255)));
}

void CUIHudVitalsUtils::ReadColor(CUIXml& Xml, const char* Path, const char* Child, u32& OutColor)
{
	string256 Node;
	xr_sprintf(Node, "%s:%s", Path, Child);
	if (Xml.NavigateToNode(Node, 0))
	{
		OutColor = CUIXmlInit::GetColor(Xml, Node, 0, OutColor);
	}
}

float CUIHudVitalsUtils::Approach(float From, float To, float Speed)
{
	const float Step = Speed * Device.fTimeDelta;
	if (From < To)
	{
		return std::min(From + Step, To);
	}
	return std::max(From - Step, To);
}

void CUIHudBarSteps::Load(CUIXml& Xml, const char* Path)
{
	Steps = 0;
	if (Xml.NavigateToNode(Path, 0))
	{
		Steps = u32(std::max(Xml.ReadAttribInt(Path, 0, "steps", 0), 0));
	}
}

float CUIHudBarSteps::Pos(CUIProgressBar& Bar, float Value) const
{
	if (Steps == 0)
	{
		return iCeil(Value * 100.0f * 35.f) / 35.f;
	}
	const float Clamped = clampr(Value, 0.f, 1.f);
	const float Snapped = float(iCeil(Clamped * float(Steps) - 0.001f)) / float(Steps);
	return Bar.GetRange_min() + (Bar.GetRange_max() - Bar.GetRange_min()) * Snapped;
}

void CUIHudHealthTrail::Load(CUIXml& Xml, const char* Path, CUIWindow* Parent)
{
	Bar = UIHelper::CreateProgressBar(Xml, Path, Parent, false);
	if (!Bar)
	{
		return;
	}
	Delay = std::max(Xml.ReadAttribFlt(Path, 0, "delay", Delay), 0.f);
	Speed = std::max(Xml.ReadAttribFlt(Path, 0, "speed", Speed), 0.01f);
	ProgressColor = Bar->m_UIProgressItem.GetTextureColor();
	BackgroundColor = Bar->m_UIBackgroundItem.GetTextureColor();
}

void CUIHudHealthTrail::Update(float Health, const CUIHudBarSteps& Steps)
{
	if (!Bar)
	{
		return;
	}

	const float Now = Device.fTimeGlobal;
	if (Value < 0.f || Health >= Value)
	{
		Value = Health;
	}
	else
	{
		if (Health < LastHealth - EPS)
		{
			HoldUntil = Now + Delay;
		}
		if (Now >= HoldUntil)
		{
			Value = std::max(Health, Value - Speed * Device.fTimeDelta);
		}
	}
	LastHealth = Health;

	Bar->SetProgressPos(Steps.Pos(*Bar, Value));
	Bar->SnapProgressPos();
}

void CUIHudHealthTrail::ApplyAlpha(float Alpha)
{
	if (!Bar)
	{
		return;
	}
	if (Alpha <= 0.001f)
	{
		Bar->Show(false);
		return;
	}
	Bar->Show(true);
	Bar->m_UIProgressItem.SetTextureColor(CUIHudVitalsUtils::ScaleAlpha(ProgressColor, Alpha));
	if (Bar->IsShownBackground())
	{
		Bar->m_UIBackgroundItem.SetTextureColor(CUIHudVitalsUtils::ScaleAlpha(BackgroundColor, Alpha));
	}
}

void CUIHudHealthTrail::Restore()
{
	ApplyAlpha(1.f);
}

void CUIHudStaminaVisibility::Load(CUIXml& Xml, const char* Path)
{
	if (!Xml.NavigateToNode(Path, 0))
	{
		return;
	}
	IsHideWhenFull = Xml.ReadAttribInt(Path, 0, "hide_when_full", 0) != 0;
	FullDelay = std::max(Xml.ReadAttribFlt(Path, 0, "full_delay", FullDelay), 0.f);
	ShowSpeed = std::max(Xml.ReadAttribFlt(Path, 0, "show_speed", ShowSpeed), 0.1f);
	HideSpeed = std::max(Xml.ReadAttribFlt(Path, 0, "hide_speed", HideSpeed), 0.1f);
}

float CUIHudStaminaVisibility::Update(float Stamina)
{
	if (!IsHideWhenFull)
	{
		return 1.f;
	}

	const float Now = Device.fTimeGlobal;
	bool IsVisible = true;
	if (Stamina >= 0.999f)
	{
		if (FullSince < 0.f)
		{
			FullSince = Now;
		}
		IsVisible = Now - FullSince < FullDelay;
	}
	else
	{
		FullSince = -1.f;
	}

	Alpha = CUIHudVitalsUtils::Approach(Alpha, IsVisible ? 1.f : 0.f, IsVisible ? ShowSpeed : HideSpeed);
	return Alpha;
}

void CUIHudThreatLadder::Load(CUIXml& Xml, const char* Path, CUIWindow* Parent)
{
	if (!Parent || !Xml.NavigateToNode(Path, 0))
	{
		return;
	}

	Root = new CUIWindow();
	Root->SetAutoDelete(true);
	CUIXmlInit::InitWindow(Xml, Path, 0, Root);
	Parent->AttachChild(Root);

	const u32 Count = u32(clampr(Xml.ReadAttribInt(Path, 0, "count", 5), 1, 32));
	const float Gap = Xml.ReadAttribFlt(Path, 0, "gap", 3.f);
	const bool IsHorz = Xml.ReadAttribInt(Path, 0, "horz", 0) != 0;
	CriticalFrom = u32(clampr(Xml.ReadAttribInt(Path, 0, "critical_from", 3), 1, int(Count)));

	CUIHudVitalsUtils::ReadColor(Xml, Path, "off_color", OffColor);
	CUIHudVitalsUtils::ReadColor(Xml, Path, "warning_color", WarningColor);
	CUIHudVitalsUtils::ReadColor(Xml, Path, "critical_color", CriticalColor);

	string256 RungPath;
	xr_sprintf(RungPath, "%s:rung", Path);
	if (!Xml.NavigateToNode(RungPath, 0))
	{
		return;
	}

	const float RootHeight = Root->GetHeight();
	for (u32 Index = 0; Index < Count; ++Index)
	{
		CUIStatic* Rung = UIHelper::CreateStatic(Xml, RungPath, Root);
		const Fvector2 Size = Rung->GetWndSize();
		Fvector2 Pos;
		if (IsHorz)
		{
			Pos.set(float(Index) * (Size.x + Gap), 0.f);
		}
		else
		{
			Pos.set(0.f, RootHeight - Size.y - float(Index) * (Size.y + Gap));
		}
		Rung->SetWndPos(Pos);
		Rungs.push_back(Rung);
	}
}

void CUIHudThreatLadder::SetDanger(float Danger, bool IsCritical)
{
	const u32 Count = u32(Rungs.size());
	if (Count == 0)
	{
		Level = 0;
		IsCriticalState = false;
		return;
	}
	Level = Danger > EPS ? u32(clampr(iCeil(Danger * float(Count) - 0.001f), 1, int(Count))) : 0;
	IsCriticalState = Level > 0 && (IsCritical || Level >= CriticalFrom);
}

void CUIHudThreatLadder::ApplyAlpha(float Alpha)
{
	if (!Root)
	{
		return;
	}
	if (Alpha <= 0.001f)
	{
		Root->Show(false);
		return;
	}
	Root->Show(true);

	const u32 OnColor = IsCriticalState ? CriticalColor : WarningColor;
	for (u32 Index = 0; Index < Rungs.size(); ++Index)
	{
		Rungs[Index]->SetTextureColor(CUIHudVitalsUtils::ScaleAlpha(Index < Level ? OnColor : OffColor, Alpha));
	}
}

void CUIHudEventCaption::Load(CUIXml& Xml, const char* Path, CUIWindow* Parent)
{
	Wnd = UIHelper::CreateStatic(Xml, Path, Parent, false);
	if (!Wnd)
	{
		return;
	}
	Wnd->Show(false);

	Duration = std::max(Xml.ReadAttribFlt(Path, 0, "duration", Duration), 0.1f);
	Fade = clampr(Xml.ReadAttribFlt(Path, 0, "fade", Fade), 0.f, Duration);
	HealthLow = clampr(Xml.ReadAttribFlt(Path, 0, "health_low", HealthLow), 0.f, 1.f);
	IsFireModeEnabled = Xml.ReadAttribInt(Path, 0, "fire_mode", 0) != 0;

	constexpr const char* Attribs[u32(EHudCaptionEvent::Count)] =
	{
		"bleeding",
		"health_low_text",
		"ammo_low",
		"ammo_empty",
		"misfire",
		"",
		"radiation",
		"fire",
		"acid",
		"psi",
	};
	for (u32 Index = 0; Index < u32(EHudCaptionEvent::Count); ++Index)
	{
		if (Attribs[Index][0])
		{
			Messages[Index] = Xml.ReadAttrib(Path, 0, Attribs[Index], "");
		}
	}

	const u32 BaseColor = Wnd->GetTextColor();
	for (u32& Color : Colors)
	{
		Color = BaseColor;
	}
	CUIHudVitalsUtils::ReadColor(Xml, Path, "info_color", Colors[u32(EHudCaptionPriority::Info)]);
	CUIHudVitalsUtils::ReadColor(Xml, Path, "warning_color", Colors[u32(EHudCaptionPriority::Warning)]);
	CUIHudVitalsUtils::ReadColor(Xml, Path, "critical_color", Colors[u32(EHudCaptionPriority::Critical)]);
}

bool CUIHudEventCaption::Push(EHudCaptionEvent Event, EHudCaptionPriority Priority, const char* Text)
{
	if (!Wnd)
	{
		return false;
	}

	SCaption Caption;
	Caption.Priority = Priority;
	if (Event == EHudCaptionEvent::FireMode)
	{
		if (!IsFireModeEnabled || !Text || !Text[0])
		{
			return false;
		}
		Caption.Text = Text;
	}
	else
	{
		const shared_str& Id = Messages[u32(Event)];
		if (!Id.size())
		{
			return false;
		}
		Caption.Text = g_pStringTable ? g_pStringTable->translate(Id).c_str() : Id.c_str();
	}

	const bool IsActive = Active.Start >= 0.f;
	if (!IsActive || Priority >= Active.Priority)
	{
		const bool IsInterrupted = IsActive && Priority > Active.Priority && Active.Text != Caption.Text;
		if (IsInterrupted && (Pending.Text.empty() || Active.Priority >= Pending.Priority))
		{
			Pending = Active;
		}
		Activate(Caption);
		return true;
	}

	if (Pending.Text.empty() || Priority >= Pending.Priority)
	{
		Pending = Caption;
	}
	return true;
}

void CUIHudEventCaption::Activate(const SCaption& Caption)
{
	Active = Caption;
	Active.Start = Device.fTimeGlobal;
	if (Pending.Text == Active.Text)
	{
		Pending = {};
	}
	Wnd->SetText(Active.Text.c_str());
}

u32 CUIHudEventCaption::PickColor(EHudCaptionPriority Priority) const
{
	return Colors[u32(Priority)];
}

void CUIHudEventCaption::Update()
{
	if (!Wnd)
	{
		return;
	}

	if (Active.Start < 0.f)
	{
		Wnd->Show(false);
		return;
	}

	const float Elapsed = Device.fTimeGlobal - Active.Start;
	if (Elapsed >= Duration)
	{
		Active = {};
		if (!Pending.Text.empty())
		{
			const SCaption Next = Pending;
			Pending = {};
			Activate(Next);
		}
		else
		{
			Wnd->Show(false);
			return;
		}
	}

	const float Left = Duration - (Device.fTimeGlobal - Active.Start);
	const float Alpha = Fade > 0.f && Left < Fade ? Left / Fade : 1.f;
	Wnd->Show(true);
	Wnd->SetTextColor(CUIHudVitalsUtils::ScaleAlpha(PickColor(Active.Priority), Alpha));
}
