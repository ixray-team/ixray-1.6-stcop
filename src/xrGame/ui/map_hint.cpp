#include "StdAfx.h"
#include "map_hint.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include "../../xrUI/UIXmlInit.h"
#include "../map_location.h"
#include "../map_spot.h"
#include "../Level.h"
#include "../GametaskManager.h"
#include "../GameTask.h"
#include "UIInventoryUtilities.h"
#include "../../xrEngine/GameFont.h"
#include "../../xrEngine/string_table.h"

CUIStatic* init_static_field(CUIXml& uiXml, const char* path, const char* path2)
{
	CUIStatic* S					= new CUIStatic();
	string512						buff;
	S->SetAutoDelete				(true);
	xr_strconcat(buff,path,":",path2);
	CUIXmlInit::InitStatic			(uiXml,buff,0,S);

	return							S;
}

void CUIMapLocationHint::Init(CUIXml& uiXml, const char* path)
{
	CUIXmlInit						xml_init;

	if (!uiXml.NavigateToNode(path))
	{
		CUIXml xml_new;
		xml_new.Load(CONFIG_PATH, UI_PATH, "hint_item.xml");

		xml_init.InitFrameWindow(xml_new, "hint_item:frame", 0, this);

		CUIStatic* S = nullptr;
		S = init_static_field(xml_new, "hint_item", "description");
		AttachChild(S);
		m_info["simple_text"] = S;
		SimpleTextWidth = S->GetWidth();
		return;
	}

	xml_init.InitFrameWindow		(uiXml,path,0,this);

	CUIStatic* S					= nullptr;

	S = init_static_field			(uiXml, path, "simple_text");
	AttachChild						(S);
	m_info["simple_text"]			= S;
	SimpleTextWidth = S->GetWidth();

	S = init_static_field			(uiXml, path, "t_icon");
	AttachChild						(S);
	m_info["t_icon"]				= S;

	S = init_static_field			(uiXml, path, "t_caption");
	AttachChild						(S);
	m_info["t_caption"]				= S;

	S = init_static_field			(uiXml, path, "t_time");
	AttachChild						(S);
	m_info["t_time"]				= S;

	S = init_static_field			(uiXml, path, "t_time_rem");
	AttachChild						(S);
	m_info["t_time_rem"]			= S;

	S = init_static_field			(uiXml, path, "t_hint_text");
	AttachChild						(S);
	m_info["t_hint_text"]			= S;

	m_posx_icon    = m_info["t_icon"]->GetWndPos().x;
	m_posx_caption = m_info["t_caption"]->GetWndPos().x;
}

void CUIMapLocationHint::SetInfoMode(u8 mode)
{
	m_info["simple_text"]->Show		(mode==1);
	if (m_info["t_icon"])
		m_info["t_icon"]->Show			(mode==2);
	if (m_info["t_caption"])
		m_info["t_caption"]->Show		(mode==2);
	if (m_info["t_time"])
		m_info["t_time"]->Show			(mode==2);
	if (m_info["t_time_rem"])
		m_info["t_time_rem"]->Show		(mode==2);
	if (m_info["t_hint_text"])
		m_info["t_hint_text"]->Show		(mode==2);
}

void CUIMapLocationHint::Draw_()
{
	inherited::Draw			();
}

void CUIMapLocationHint::SetInfoStr(const char* Text)
{
	SetInfoMode(1);
	CUIStatic* SimpleText = m_info["simple_text"];
	SimpleText->SetWidth(SimpleTextWidth);
	SimpleText->TextItemControl()->SetTextST(Text);
}

void CUIMapLocationHint::SetInfoMSpot(CMapSpot* spot)
{
	CMapLocation* ml		= spot->MapLocation();

	CGameTask* gt			= Level().GameTaskManager()->HasGameTask(ml, true);
	if(gt && m_info["t_icon"])
		SetInfoTask			(gt);
	else
		SetInfoStr			(ml->GetHint());
}

void CUIMapLocationHint::SetInfoTask(CGameTask* task)
{
	SetInfoMode						(2);
	CUIStatic* S					= m_info["t_icon"];
	
	S->InitTexture					(task->m_icon_texture_name.c_str());
	S->SetStretchTexture			(true);

	Frect emptyRect = Frect().set(0.f, 0.f, 0.f, 0.f);
	if (!task->m_icon_rect.cmp(emptyRect))
	{
		Frect r						= task->m_icon_rect;
		Frect texture_rect;

		texture_rect.lt.set			(r.x1, r.y1);
		texture_rect.rb.set			(r.x2, r.y2);
		texture_rect.rb.add			(texture_rect.lt);
		S->SetTextureRect			(texture_rect);
	}

	CUIStatic* Caption = m_info["t_caption"];
	CUIStatic* Time = m_info["t_time"];
	CUIStatic* TimeRemaining = m_info["t_time_rem"];
	CUIStatic* Description = m_info["t_hint_text"];
	Caption->TextItemControl()->SetTextST(g_pStringTable->ParseStringFromScript(task->m_Title).c_str());
	Time->TextItemControl()->SetText(InventoryUtilities::GetTimeAndDateAsString(task->m_ReceiveTime).c_str());
	Description->TextItemControl()->SetTextST(g_pStringTable->ParseStringFromScript(task->m_Description).c_str());

	const bool HasTimeLimit = task->m_ReceiveTime != task->m_TimeToComplete;
	TimeRemaining->Show(HasTimeLimit);
	if (HasTimeLimit)
	{
		string512 TimeRemainingText;
		xr_strconcat(TimeRemainingText, g_pStringTable->translate("ui_st_time_remains").c_str(), " ", task->TimeRemainsText().c_str());
		TimeRemaining->TextItemControl()->SetText(TimeRemainingText);
	}

	const bool ShowIcon = task->GetTaskType() != eTaskTypeAdditional || !Level().GameTaskManager()->IsMultipleTask();
	S->Show(ShowIcon);
	const float TextX = ShowIcon ? m_posx_caption : m_posx_icon;
	Caption->SetWndPos(Fvector2().set(TextX, Caption->GetWndPos().y));
	Caption->SetWidth(ShowIcon ? Time->GetWidth() : Description->GetWidth());
	Time->SetWndPos(Fvector2().set(TextX, Time->GetWndPos().y));
	TimeRemaining->SetWndPos(Fvector2().set(TextX, TimeRemaining->GetWndPos().y));
}

void CUIMapLocationHint::UpdateLayout(const Frect& Bounds)
{
	CUIStatic* SimpleText = m_info["simple_text"];
	const bool IsSimple = SimpleText->IsShown();
	Fvector2& LastMetrics = IsSimple ? SimpleTextMetrics : TaskTextMetrics;
	Fvector2 Metrics = {g_current_font_scale.x, 1.f};
	UI().ClientToScreenScaledWidth(Metrics.y);

	// A cached line break also depends on the font and viewport scales.
	const bool MetricsChanged = !fsimilar(LastMetrics.x, Metrics.x) || !fsimilar(LastMetrics.y, Metrics.y);
	LastMetrics = Metrics;
	const auto MeasureText = [MetricsChanged](CUIStatic& Text)
	{
		if (MetricsChanged)
		{
			Text.TextItemControl()->InvalidateLayout();
		}
		Text.AdjustHeightToText();
	};

	if (IsSimple)
	{
		constexpr float Padding = 20.f;
		const Fvector2 TextPos = SimpleText->GetWndPos();
		const Fvector2 BoundsSize = {Bounds.width(), Bounds.height()};
		const float MaxWidth = std::max(1.f, BoundsSize.x - TextPos.x - Padding);
		const float MaxHeight = BoundsSize.y - TextPos.y - Padding;
		if (MetricsChanged || !SimpleTextBoundsSize.similar(BoundsSize))
		{
			SimpleText->SetWidth(SimpleTextWidth);
			SimpleTextBoundsSize = BoundsSize;
		}
		SimpleText->SetWidth(std::clamp(SimpleText->GetWidth(), 1.f, MaxWidth));
		MeasureText(*SimpleText);
		while (SimpleText->GetHeight() > MaxHeight && SimpleText->GetWidth() < MaxWidth)
		{
			SimpleText->SetWidth(std::min(MaxWidth, SimpleText->GetWidth() * 1.5f));
			SimpleText->AdjustHeightToText();
		}
		SetWndSize(Fvector2().set(
			TextPos.x + SimpleText->GetWidth() + Padding,
			std::max(64.f, TextPos.y + SimpleText->GetHeight() + Padding)));
		return;
	}

	CUIStatic* Icon = m_info["t_icon"];
	CUIStatic* Caption = m_info["t_caption"];
	CUIStatic* Time = m_info["t_time"];
	CUIStatic* TimeRemaining = m_info["t_time_rem"];
	CUIStatic* Description = m_info["t_hint_text"];
	MeasureText(*Caption);
	MeasureText(*Description);

	const float TimeY = Caption->GetWndPos().y + Caption->GetHeight() + 7.f;
	Time->SetWndPos(Fvector2().set(Time->GetWndPos().x, TimeY));
	const float TimeRemainingY = TimeY + Time->GetHeight() + 7.f;
	TimeRemaining->SetWndPos(Fvector2().set(TimeRemaining->GetWndPos().x, TimeRemainingY));

	const CUIStatic* LastTime = TimeRemaining->IsShown() ? TimeRemaining : Time;
	float DescriptionY = LastTime->GetWndPos().y + LastTime->GetHeight() + 10.f;
	if (Icon->IsShown())
	{
		DescriptionY = std::max(DescriptionY, Icon->GetWndPos().y + Icon->GetHeight() + 7.f);
	}
	Description->SetWndPos(Fvector2().set(m_posx_icon, DescriptionY));
	SetWndSize(Fvector2().set(
		m_posx_icon + Description->GetWidth() + 20.f,
		DescriptionY + Description->GetHeight() + 20.f));
}

