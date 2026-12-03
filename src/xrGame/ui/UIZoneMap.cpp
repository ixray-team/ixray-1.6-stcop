#include "StdAfx.h"
#include "UIZoneMap.h"

#include "InfoPortion.h"
#include "PDA.h"

#include "Grenade.h"
#include "Level.h"
#include "game_cl_base.h"

#include "Actor.h"
#include "ai_space.h"
#include "game_graph.h"

#include "ui/UIMap.h"
#include "../../xrUI/UIXmlInit.h"
#include "../../xrUI/UIHelper.h"
#include "ui/UIInventoryUtilities.h"
#include "../map_manager.h"
#include "../game_cl_single.h"
//////////////////////////////////////////////////////////////////////////

namespace
{
constexpr u32 kDefaultMinimapTextureColor = 0x7fffffff;
constexpr LPCSTR kLevelFramePath = "minimap:level_frame";

bool HasLevelFrameColorAttribs(CUIXml& uiXml)
{
	if (!uiXml.NavigateToNode(kLevelFramePath, 0))
		return false;

	if (uiXml.ReadAttrib(kLevelFramePath, 0, "color", nullptr))
		return true;

	if (uiXml.ReadAttribInt(kLevelFramePath, 0, "a", -1) != -1)
		return true;

	if (uiXml.ReadAttribInt(kLevelFramePath, 0, "r", -1) != -1)
		return true;

	if (uiXml.ReadAttribInt(kLevelFramePath, 0, "g", -1) != -1)
		return true;

	return uiXml.ReadAttribInt(kLevelFramePath, 0, "b", -1) != -1;
}
} // namespace

CUIZoneMap::CUIZoneMap()
:m_current_map_idx(u8(-1)),
m_mapTextureColor(kDefaultMinimapTextureColor),
visible(true)
{	
	m_clock_wnd = nullptr;
	m_Counter_text = nullptr;
	m_Counter = nullptr;
	m_pointerDistanceText = nullptr;
	disabled = false;
}

CUIZoneMap::~CUIZoneMap()
{
}

void CUIMiniMapCompass::InitStrip(CUIXml& Xml, const char* Path)
{
	const char* Mode = Xml.ReadAttrib(Path, 0, "mode", nullptr);
	Strip = Mode && !_stricmp(Mode, "strip");
	if (!Strip)
	{
		return;
	}
	StripFov = deg2rad(clampr(Xml.ReadAttribFlt(Path, 0, "fov", 90.f), 1.f, 360.f));
	StripBias = deg2rad(Xml.ReadAttribFlt(Path, 0, "heading_bias_deg", 180.f));
	StripRect = GetUIStaticItem().GetTextureRect();
	EnableHeading(false);
}

void CUIMiniMapCompass::SetCompassHeading(float Angle)
{
	if (Strip)
	{
		StripHeading = Angle;
		return;
	}
	SetHeading(Angle);
}

void CUIMiniMapCompass::Draw()
{
	if (!Strip)
	{
		inherited::Draw();
		return;
	}
	DrawStrip();
}

void CUIMiniMapCompass::DrawStrip()
{
	const float Circumference = StripRect.width();
	if (Circumference <= 0.f)
	{
		return;
	}

	Frect Area;
	GetAbsoluteRect(Area);
	const float Span = Circumference * StripFov / PI_MUL_2;
	float Center = (StripBias + StripHeading + PI) / PI_MUL_2;
	Center -= std::floor(Center);
	float Start = Center * Circumference - Span * 0.5f;
	Start -= std::floor(Start / Circumference) * Circumference;

	CUIStaticItem& Item = GetUIStaticItem();
	const auto DrawPiece = [&](float U0, float U1, float X0, float X1)
	{
		if (X1 - X0 <= 0.f || U1 - U0 <= 0.f)
		{
			return;
		}
		Item.SetPos(X0, Area.y1);
		Item.SetSize(Fvector2().set(X1 - X0, Area.height()));
		Item.SetTextureRect(Frect().set(StripRect.x1 + U0, StripRect.y1, StripRect.x1 + U1, StripRect.y2));
		Item.Render();
	};

	if (Start + Span <= Circumference)
	{
		DrawPiece(Start, Start + Span, Area.x1, Area.x2);
	}
	else
	{
		const float First = Circumference - Start;
		const float Split = Area.x1 + Area.width() * (First / Span);
		DrawPiece(Start, Circumference, Area.x1, Split);
		DrawPiece(0.f, Span - First, Split, Area.x2);
	}
	Item.SetTextureRect(StripRect);
}

void CUIZoneMap::Init()
{
	CUIXml uiXml;
	uiXml.Load						(CONFIG_PATH, UI_PATH, "zone_map.xml");

	CUIXmlInit						xml_init;
	xml_init.InitStatic				(uiXml, "minimap:background",	0, &m_background);
	xml_init.InitWindow				(uiXml, "minimap:level_frame",	0, &m_clipFrame);

	if (HasLevelFrameColorAttribs(uiXml))
		m_mapTextureColor = xml_init.GetColor(uiXml, kLevelFramePath, 0, 0xff);
	else
		m_mapTextureColor = kDefaultMinimapTextureColor;

	xml_init.InitStatic				(uiXml, "minimap:center",		0, &m_center);
	if (m_background.WndSizeIsProbablyRelative())
	{
		m_center.SetWidth(m_center.GetWidth() * UI().get_current_kx());
	}
	
	if (uiXml.NavigateToNode("minimap:clock_wnd", 0))
		m_clock_wnd						= UIHelper::CreateStatic(uiXml, "minimap:clock_wnd", &m_background);

	if (IsGameTypeSingle() && uiXml.NavigateToNode("minimap:background:dist_text", 0))
	{
		m_pointerDistanceText = UIHelper::CreateStatic(uiXml, "minimap:background:dist_text", &m_background);
	}

	m_activeMap						= new CUIMiniMap();
	m_clipFrame.AttachChild			(m_activeMap);
	m_activeMap->SetAutoDelete		(true);

	m_activeMap->EnableHeading		(true);  

	const char* MapShape = uiXml.ReadAttrib("minimap:level_frame", 0, "shape", nullptr);
	const bool RectShape = MapShape && !_stricmp(MapShape, "rect");
	m_activeMap->SetRounded(!RectShape && m_background.WndSizeIsProbablyRelative());

	legacyMapMode = !uiXml.NavigateToNode("minimap:static_counter"); // St4lker0k765: может есть варианты и получше, 
																				   // но пока это единственное что приходит на ум, увы
	xml_init.InitStatic				(uiXml, "minimap:compass", 0, &m_compass);
	m_compass.InitStrip				(uiXml, "minimap:compass");

	if (!legacyMapMode)
		m_background.AttachChild		(&m_compass);

	m_clipFrame.AttachChild			(&m_center);

	visible = true;

	Fvector2 temp;
	const float k = UI().get_current_kx();

	if (m_clipFrame.WndRectIsProbablyRelative())
	{
		temp = m_clipFrame.GetWndSize();
		const float RelativeWidth = temp.x;
		temp.y *= UI_BASE_HEIGHT * k;
		temp.x = RectShape ? RelativeWidth * UI_BASE_HEIGHT : temp.y / k;
		m_clipFrame.SetWndSize(temp);

		temp = m_clipFrame.GetWndPos();
		temp.x *= k;
		m_clipFrame.SetWndPos(temp.mul(UI_BASE_HEIGHT));
	}

	if (m_background.WndSizeIsProbablyRelative())
	{
		const float RelativeBackgroundWidth = m_background.GetWidth();
		m_background.SetHeight(m_background.GetHeight() * UI_BASE_HEIGHT);
		m_background.SetWidth(RectShape ? RelativeBackgroundWidth * UI_BASE_HEIGHT * k : m_background.GetHeight() * k);

		m_clipFrame.GetWndRect().getcenter(temp);
		m_background.SetWndPos(temp);
	}

    temp = m_clipFrame.GetWndSize();
    m_center.SetWndPos(temp.div(2.0f));

    if (m_compass.WndPosIsProbablyRelative())
    {
        temp = m_compass.GetWndPos();
        temp.mul(m_background.GetWndSize());
        m_compass.SetWndPos(temp);
    }

    if (m_clock_wnd && m_clock_wnd->WndPosIsProbablyRelative())
    {
        temp = m_clock_wnd->GetWndPos();
        temp.mul(m_background.GetWndSize());
        m_clock_wnd->SetWndPos(temp);
    }

	if ( IsGameTypeSingleCompatible() )
	{
		if (legacyMapMode)
			return;

		m_Counter = new CUIStatic();
		xml_init.InitStatic			(uiXml, "minimap:static_counter", 0, m_Counter);
		m_background.AttachChild	(m_Counter);

		m_Counter_text = new CUIStatic();
		xml_init.InitStatic		(uiXml, "minimap:static_counter:text_static", 0, m_Counter_text);
		m_Counter_text->SetText( "" );
		m_Counter->AttachChild		(m_Counter_text);

        if (m_Counter->WndPosIsProbablyRelative())
        {
            temp = m_Counter->GetWndPos();
            temp.mul(m_background.GetWndSize());
            m_Counter->SetWndPos(temp);
        }
	}

}

void CUIZoneMap::Render			()
{
	if ( !visible || disabled )
		return;

	xrCriticalSectionGuard guard(Level().MapManager().UpdateCS);

	m_clipFrame.Draw	();
	m_background.Draw	();
	if (!m_compass.GetParent())
	{
		m_compass.Draw();
	}
}

void CUIZoneMap::Update()
{
	if (disabled)
	{
		return;
	}

	CObject* obj = Level().CurrentViewEntity();
	CActor* pActor = obj != nullptr ? obj->cast_actor() : nullptr;
	if (pActor == nullptr)
	{
		return;
	}

	const static bool noHUDonMaster = EngineExternal()[EEngineExternalUI::DisableHudRenderingOnMaster];
	bool renderHUD = noHUDonMaster ? g_SingleGameDifficulty <= egdVeteran : true;
	if (!(Device.dwFrame % 20) && IsGameTypeSingleCompatible() && renderHUD)
	{
		string16	text_str;
		xr_strcpy(text_str, sizeof(text_str), "");

		CPda* pda = pActor->GetPDA();
		if (pda)
		{
			u32 cn = pda->ActiveContactsNum();
			if (cn > 0)
			{
				xr_sprintf(text_str, sizeof(text_str), "%d", cn);
			}
		}
		if (m_Counter_text)
			m_Counter_text->SetText(text_str);
	}
	if (!renderHUD && m_Counter_text)
		m_Counter_text->SetText("");

	UpdateRadar(Device.vCameraPosition);
	float h, p;
	Device.vCameraDirection.getHP(h, p);
	SetHeading(-h);

	if (m_clock_wnd)
		m_clock_wnd->TextItemControl()->SetText(InventoryUtilities::GetGameTimeAsString(InventoryUtilities::etpTimeToMinutes).c_str());
}

void CUIZoneMap::SetHeading		(float angle)
{
	m_activeMap->SetHeading(angle);
	m_compass.SetCompassHeading(angle);
};

void CUIZoneMap::UpdateRadar		(Fvector pos)
{
	m_clipFrame.Update();
	m_background.Update();
	m_activeMap->SetActivePoint( pos );

	if (m_pointerDistanceText)
	{
		if (m_activeMap->GetPointerDistance() > 0.5f)
		{
			string64 str;
			if (legacyMapMode)
				xr_sprintf(str, "%.1f m.", m_activeMap->GetPointerDistance());
			else
				xr_sprintf(str, "%.0f m", m_activeMap->GetPointerDistance());
			m_pointerDistanceText->SetText(str);
		}
		else
		{
			m_pointerDistanceText->SetText("");
		}
	}
}

bool CUIZoneMap::ZoomIn()
{
	return true;
}

bool CUIZoneMap::ZoomOut()
{
	return true;
}

void CUIZoneMap::SetupCurrentMap()
{
	m_activeMap->Initialize			(Level().name(), "hud\\default");

	Frect r;
	m_clipFrame.GetAbsoluteRect		(r);	
	m_activeMap->WorkingArea().set	(r);
	
	Fvector2						wnd_size;
	float zoom_factor				= float(m_clipFrame.GetWidth())/100.0f;

	const char* ln						= Level().name().c_str();
	if(	pGameIni->section_exist(ln) )
	{
		if(pGameIni->line_exist(ln, "minimap_zoom"))
			zoom_factor *= pGameIni->r_float(ln, "minimap_zoom");
	}else
	if(g_pGameLevel->pLevel->section_exist("minimap_zoom"))
	{
		zoom_factor *= g_pGameLevel->pLevel->r_float("minimap_zoom", "value");
	}
	wnd_size.x						= m_activeMap->BoundRect().width()*zoom_factor;
	wnd_size.y						= m_activeMap->BoundRect().height()*zoom_factor;
	m_activeMap->SetWndSize			(wnd_size);
	m_activeMap->SetTextureColor	(m_mapTextureColor);
}

void CUIZoneMap::OnSectorChanged(int sector)
{
	if(!g_pGameLevel->pLevel->section_exist("sub_level_map") )
		return;
	u8			map_idx = u8(-1);
	string64	s_sector;
	xr_sprintf	(s_sector, "%d", sector);
	
	if(!g_pGameLevel->pLevel->line_exist("sub_level_map", s_sector) )
		return;

	map_idx		= g_pGameLevel->pLevel->r_u8("sub_level_map", s_sector);
	if(m_current_map_idx == map_idx)
		return;

	m_current_map_idx = map_idx;

	string_path sub_texture;
	xr_sprintf(sub_texture,"%s#%d", m_activeMap->m_texture.c_str(), m_current_map_idx);
	
	if(map_idx==u8(-1))
		xr_sprintf(sub_texture,"%s", m_activeMap->m_texture.c_str());

	m_activeMap->InitTextureEx(sub_texture, m_activeMap->m_shader_name.c_str());
}

void CUIZoneMap::Counter_ResetClrAnimation()
{
	if (m_Counter_text)
		m_Counter_text->ResetColorAnimation();
}
