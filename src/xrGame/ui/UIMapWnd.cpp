#include "StdAfx.h"
#include "UIMapWnd.h"
#include "UIMap.h"
#include "../../xrUI/UIXmlInit.h"

#include "../Actor.h"
#include "../map_manager.h"
#include "UIInventoryUtilities.h"
#include "../map_spot.h"
#include "../map_location.h"
#include "../ai_space.h"
#ifndef MASTER_GOLD
#include "UIGameCustom.h"
#include "../alife_simulator.h"
#include "../alife_object_registry.h"
#include "../game_graph.h"
#include "xrServer_Objects_ALife.h"
#endif
#include "../../xrScripts/script_engine.h"

#include "../xrEngine/string_table.h"
#include "../xrEngine/xr_input.h"
#include "../../xrUI/UIHelper.h"
#include "../../xrUI/Widgets/UIFrameWindow.h"
#include "../../xrUI/Widgets/UIFrameLineWnd.h"
#include "../../xrUI/Widgets/UITabControl.h"
#include "../../xrUI/Widgets/UI3tButton.h"
#include "../../xrUI/Widgets/UIHint.h"
#include "map_hint.h"
#include "../../xrUI/UICursor.h"
#include "UIPdaSpot.h"
#include "PdaUiSound.h"
#include "UIMapZoomScale.h"

#include "../../xrUI/Widgets/UIPropertiesBox.h"
#include "../../xrUI/Widgets/UIListBoxItem.h"
#include "../HudPdaAnimator.h"
#include "../../xrUI/Widgets/UIScrollBar.h"

#ifndef MASTER_GOLD
namespace DebugMapTeleport
{
constexpr u32 MenuTag = u32(-1);

class PendingTeleport
{
public:
	shared_str LevelName;
	Fvector Position;
	u32 RequestedAt = 0;
	bool Active = false;
};

static PendingTeleport g_PendingTeleport;

static bool Enabled()
{
	luabind::functor<luabind::object> GetRegistryValue;
	if (!ai().script_engine().functor("GetRegistryValue", GetRegistryValue))
	{
		return false;
	}

	const luabind::object Value = GetRegistryValue("ixray_global_options", "debug_map_teleport", false);
	return Value.type() == LUA_TBOOLEAN && luabind::object_cast<bool>(Value);
}

static bool PlaceActor(const Fvector& Position)
{
	if (!Actor() || !ai().get_level_graph())
	{
		return false;
	}

	const ILevelGraph& Graph = ai().level_graph();
	if (!Graph.valid_vertex_position(Position))
	{
		return false;
	}

	const u32 VertexId = Graph.vertex_id(Position);
	if (!Graph.valid_vertex_id(VertexId))
	{
		return false;
	}

	Actor()->SetActorPosition(Graph.vertex_position(VertexId));
	return true;
}

void Update()
{
	if (!g_PendingTeleport.Active)
	{
		return;
	}
	if (Device.dwTimeContinual - g_PendingTeleport.RequestedAt > 300000)
	{
		g_PendingTeleport.Active = false;
		return;
	}
	if (Level().name() != g_PendingTeleport.LevelName || !Actor() || !ai().get_level_graph())
	{
		return;
	}

	g_PendingTeleport.Active = false;
	if (!PlaceActor(g_PendingTeleport.Position))
	{
		Msg("! [debug map teleport] No navigation vertex at the selected spot; using the nearest game vertex");
	}
}

static bool Teleport(CMapLocation& Location)
{
	if (!IsGameTypeSingle() || !Actor() || !ai().get_alife() || !ai().get_game_graph())
	{
		return false;
	}

	const IGameGraph& Graph = ai().game_graph();
	const shared_str LevelName = Location.GetLevelName();
	const GameGraph::SLevel* TargetLevel = nullptr;
	for (const auto& Entry : Graph.header().levels())
	{
		if (Entry.second.name() == LevelName)
		{
			TargetLevel = &Entry.second;
			break;
		}
	}
	if (!TargetLevel)
	{
		Msg("! [debug map teleport] Level for the selected spot is not in the game graph");
		return false;
	}

	Location.CalcPosition();
	Fvector Position = Location.GetLastPosition();
	CSE_ALifeDynamicObject* Object = Location.IsUserDefined() ? nullptr : ai().alife().objects().object(Location.ObjectID(), true);
	GameGraph::_GRAPH_ID GameVertexId = GameGraph::_GRAPH_ID(-1);
	if (Object && Graph.valid_vertex_id(Object->m_tGraphID) && Graph.vertex(Object->m_tGraphID)->level_id() == TargetLevel->id())
	{
		GameVertexId = Object->m_tGraphID;
	}
	else
	{
		float BestDistance = flt_max;
		for (u32 Index = 0; Index < Graph.header().vertex_count(); ++Index)
		{
			const auto* Vertex = Graph.vertex(GameGraph::_GRAPH_ID(Index));
			if (Vertex->level_id() != TargetLevel->id())
			{
				continue;
			}
			const float Distance = Vertex->level_point().distance_to_xz_sqr(Position);
			if (Distance < BestDistance)
			{
				BestDistance = Distance;
				GameVertexId = GameGraph::_GRAPH_ID(Index);
			}
		}
	}
	if (!Graph.valid_vertex_id(GameVertexId))
	{
		Msg("! [debug map teleport] No game vertex for the selected spot");
		return false;
	}

	g_PendingTeleport.Active = false;
	const auto* Vertex = Graph.vertex(GameVertexId);
	if (Location.IsUserDefined())
	{
		Position.y = Vertex->level_point().y;
	}
	if (Level().name() == LevelName)
	{
		if (Object)
		{
			Actor()->SetActorPosition(Position);
		}
		else if (!PlaceActor(Position))
		{
			Actor()->SetActorPosition(Vertex->level_point());
		}
		return true;
	}

	const bool HasObjectVertex = Object && Object->m_tGraphID == GameVertexId && Object->m_tNodeID != u32(-1);
	const u32 LevelVertexId = HasObjectVertex ? Object->m_tNodeID : Vertex->level_vertex_id();
	const Fvector Destination = HasObjectVertex ? Position : Vertex->level_point();
	if (!HasObjectVertex)
	{
		g_PendingTeleport.LevelName = LevelName;
		g_PendingTeleport.Position = Position;
		g_PendingTeleport.RequestedAt = Device.dwTimeContinual;
		g_PendingTeleport.Active = true;
	}

	NET_Packet Packet;
	Packet.w_begin(M_CHANGE_LEVEL);
	Packet.w(&GameVertexId, sizeof(GameVertexId));
	Packet.w(&LevelVertexId, sizeof(LevelVertexId));
	Packet.w_vec3(Destination);
	Packet.w_vec3(Fvector().set(0.f, 0.f, 0.f));
	Level().Send(Packet, net_flags(true));
	return true;
}
}
#endif

namespace
{
bool resolveMapZoomScaleXmlPath(CUIXml& uiXml, const char* startFrom, string512& pathOut)
{
	xr_strconcat(pathOut, startFrom, ":zoom_scale");
	if (uiXml.NavigateToNode(pathOut))
	{
		return true;
	}
	xr_strconcat(pathOut, startFrom, ":main_wnd:zoom_scale");
	return uiXml.NavigateToNode(pathOut);
}
} // namespace

CUIMapWnd* g_map_wnd = nullptr; // quick temporary solution -(
CUIMapWnd* GetMapWnd()
{
	return g_map_wnd;
}

CUIMapWnd::CUIMapWnd()
{
	LoadCallbackGlobals(m_isPropertyBoxClicked, m_onPropertyBoxClicked, "OnPropertyBoxClicked");
	LoadCallbackGlobals(m_isPropertyBoxAddProperties, m_onPropertyBoxAddProperties, "OnPropertyBoxAddProperties");
	m_tgtMap				= nullptr;
	m_GlobalMap				= nullptr;
	m_view_actor			= false;
	m_prev_actor_pos.set	(0,0);
	m_currentZoom			= 1.0f;
	m_map_location_hint		= nullptr;
	m_map_move_step			= 10.0f;
	m_UserSpotWnd			= nullptr;
	m_cur_location			= nullptr;
	UIMainMapHeader			= nullptr;

	m_scroll_mode			= false;
	m_nav_timing			= Device.dwTimeGlobal;
	hint_wnd				= nullptr;
	m_text_hint				= nullptr;
	g_map_wnd				= this;

	for (u8 i = 0; i < max_btn_nav; ++i)
		m_btn_nav[i] = nullptr;

	ActionRepeaters()->Register(this, kPDA_TASKS_MAP_ZOOM_IN, 1, 1);
	ActionRepeaters()->Register(this, kPDA_TASKS_MAP_ZOOM_OUT, 1, 1);
}

CUIMapWnd::~CUIMapWnd()
{
	delete_data( m_GameMaps );
	delete_data( m_map_location_hint );
	delete_data( m_text_hint );
	xr_delete( _zoomScale );

	g_map_wnd				= nullptr;
}


void CUIMapWnd::Init(const char* xml_name, const char* start_from)
{
	CUIXml uiXml;
	uiXml.Load						(CONFIG_PATH, UI_PATH, xml_name);

	string512						pth;
	CUIXmlInit						xml_init;
	xr_strconcat(pth,start_from,":main_wnd");
	xml_init.InitWindow				(uiXml, pth, 0, this);

	m_map_move_step					= uiXml.ReadAttribFlt( start_from, 0, "map_move_step", 10.0f );

	m_UIMainFrame					= new CUIFrameWindow(); m_UIMainFrame->SetAutoDelete(true);
	AttachChild						(m_UIMainFrame);
	xr_strconcat(pth,start_from,":main_map_frame");

	m_use_legacy_map = false;
	if (!uiXml.NavigateToNode(pth))
	{
		m_use_legacy_map = true;
		xr_strconcat(pth, start_from, ":main_wnd:main_map_frame");
	}
	xml_init.InitFrameWindow		(uiXml, pth, 0, m_UIMainFrame);

	m_UILevelFrame					= new CUIWindow(); m_UILevelFrame->SetAutoDelete(true);

	CUIWindow* levelFrameParent = this;
	CUIWindow* scrollParent = this;
	xr_strconcat(pth,start_from,":level_frame");
	if (m_use_legacy_map)
	{
		xr_strconcat(pth, start_from, ":main_wnd:main_map_frame:level_frame");
		levelFrameParent = m_UIMainFrame;
		scrollParent = m_UIMainFrame;
	}
	xml_init.InitWindow				(uiXml, pth, 0, m_UILevelFrame);
	levelFrameParent->AttachChild		(m_UILevelFrame);

	if (m_use_legacy_map)
	{
		xr_strconcat(pth, start_from, ":main_wnd:map_header_frame_line");
		UIMainMapHeader = UIHelper::CreateFrameLine(uiXml, pth, m_UIMainFrame);
	}

	m_scroll_mode = (uiXml.ReadAttribInt(start_from, 0, "scroll_enable", 0) == 1) || m_use_legacy_map ? true : false;

	if ( m_scroll_mode )
	{
		float dx, dy, sx, sy;
		xr_strconcat(pth,start_from,":main_map_frame");
		dx = uiXml.ReadAttribFlt( pth, 0, "dx", 0.0f );
		dy = uiXml.ReadAttribFlt( pth, 0, "dy", 0.0f );
		sx = uiXml.ReadAttribFlt( pth, 0, "sx", -5.0f );
		sy = uiXml.ReadAttribFlt( pth, 0, "sy", -5.0f );

		CUIWindow* rect_parent			= m_use_legacy_map ? m_UILevelFrame : m_UIMainFrame;
		Frect r							= rect_parent->GetWndRect();

		const Fvector2 scrollHPos = Fvector2().set(r.left + dx, r.bottom - sy);
		const float scrollHLength = r.right - r.left - dx * 2.0f - sx;
		const Fvector2 scrollVPos = Fvector2().set(r.right - sx, r.top + dy);
		const float scrollVLength = r.bottom - r.top - dy * 2.0f;

		m_UIMainScrollH = new CUIScrollBar();
		CUIScrollBar::InitForProfile(*m_UIMainScrollH, scrollHPos, scrollHLength, true, "pda");

		m_UIMainScrollH->SetStepSize	(std::max( 1, (int)(m_UILevelFrame->GetWidth()*0.1f) ) );
		m_UIMainScrollH->SetPageSize	( (int)m_UILevelFrame->GetWidth() ); // iFloor
		m_UIMainScrollH->SetAutoDelete(true);
		scrollParent->AttachChild		(m_UIMainScrollH);
		Register						(m_UIMainScrollH);
		AddCallback						(m_UIMainScrollH, SCROLLBAR_HSCROLL,CUIWndCallback::void_function(this,&CUIMapWnd::OnScrollH));

		m_UIMainScrollV = new CUIScrollBar();
		CUIScrollBar::InitForProfile(*m_UIMainScrollV, scrollVPos, scrollVLength, false, "pda");

		m_UIMainScrollV->SetStepSize	(std::max( 1, (int)(m_UILevelFrame->GetHeight()*0.1f) ) );
		m_UIMainScrollV->SetPageSize	( (int)m_UILevelFrame->GetHeight() );
		m_UIMainScrollV->SetAutoDelete(true);
		scrollParent->AttachChild		(m_UIMainScrollV);
		Register						(m_UIMainScrollV);
		AddCallback						(m_UIMainScrollV,SCROLLBAR_VSCROLL,CUIWndCallback::void_function(this,&CUIMapWnd::OnScrollV));

		float needW = scrollParent->GetWidth();
		float needH = scrollParent->GetHeight();
		if (m_UIMainScrollH)
		{
			needW = std::max(needW, m_UIMainScrollH->GetWndPos().x + m_UIMainScrollH->GetWidth());
			needH = std::max(needH, m_UIMainScrollH->GetWndPos().y + m_UIMainScrollH->GetHeight());
		}
		if (m_UIMainScrollV)
		{
			needW = std::max(needW, m_UIMainScrollV->GetWndPos().x + m_UIMainScrollV->GetWidth());
			needH = std::max(needH, m_UIMainScrollV->GetWndPos().y + m_UIMainScrollV->GetHeight());
		}
		if (needW > scrollParent->GetWidth() || needH > scrollParent->GetHeight())
		{
			scrollParent->SetWndSize(Fvector2().set(needW, needH));
		}
	}

	xr_strconcat(pth,start_from,":map_hint_item");
	m_map_location_hint = new CUIMapLocationHint();
	m_map_location_hint->Init(uiXml, pth);
	m_map_location_hint->SetAutoDelete(false);

	xr_strconcat(pth, start_from, ":main_wnd:text_hint");
	if (uiXml.NavigateToNode(pth))
	{
		m_text_hint = new CUIStatic();
		xml_init.InitStatic(uiXml, pth, 0, m_text_hint);
	}

// Load maps

	m_GlobalMap								= new CUIGlobalMap(this);
	m_GlobalMap->SetAutoDelete				(true);
	m_GlobalMap->Initialize					();

	m_UILevelFrame->AttachChild				(m_GlobalMap);
	m_GlobalMap->OptimalFit					(m_UILevelFrame->GetWndRect());
	m_GlobalMap->SetMinZoom					(m_GlobalMap->GetCurrentZoom().x);
	m_currentZoom							= m_GlobalMap->GetCurrentZoom().x;
	
	init_xml_nav( uiXml, start_from );

	// initialize local maps
	xr_string sect_name;
	if( IsGameTypeSingle() )
		sect_name = "level_maps_single";
	else
		sect_name = "level_maps_mp";

	if (pGameIni->section_exist(sect_name.c_str()))
	{
		CInifile::Sect& S		= pGameIni->r_section(sect_name.c_str());
		CInifile::SectCIt	it	= S.Data.begin(), end = S.Data.end();
		for (;it!=end; it++)
		{
			shared_str map_name		= it->first;
			xr_strlwr				(map_name);

			if (!pGameIni->line_exist(map_name, "global_rect"))
				continue;

			R_ASSERT2				(m_GameMaps.end() == m_GameMaps.find(map_name), "Duplicate level name not allowed");
			
			CUICustomMap*& l		= m_GameMaps[map_name];

			l						= new CUILevelMap(this);
			R_ASSERT2				(pGameIni->section_exist(map_name),map_name.c_str());
			l->Initialize			(map_name, "hud\\default");

			l->OptimalFit			( m_UILevelFrame->GetWndRect() );
		}
	}

#ifdef DEBUG
	GameMaps::iterator it = m_GameMaps.begin();
	GameMaps::iterator it2;
	for(;it!=m_GameMaps.end();++it){
		CUILevelMap* l = smart_cast<CUILevelMap*>(it->second);VERIFY(l);
		for(it2=it; it2!=m_GameMaps.end();++it2){
			if(it==it2) continue;
			CUILevelMap* l2 = smart_cast<CUILevelMap*>(it2->second);VERIFY(l2);
			if(l->GlobalRect().intersected(l2->GlobalRect())){
				Msg(" --error-incorrect map definition global rect of map [%s] intersects with [%s]", *l->MapName(), *l2->MapName());
			}
		}
		if(false == l->GlobalRect().intersected(GlobalMap()->BoundRect())){
			Msg(" --error-incorrect map definition map [%s] places outside global map", *l->MapName());
		}

	}
#endif

	Register				(m_GlobalMap);
	m_view_actor			= true;

	m_UIPropertiesBox = new CUIPropertiesBox();
	m_UIPropertiesBox->SetAutoDelete(true);
	m_UIPropertiesBox->InitPropertiesBox(Fvector2().set(0, 0), Fvector2().set(300, 300));

	AttachChild(m_UIPropertiesBox);
	m_UIPropertiesBox->Hide();
	m_UIPropertiesBox->SetWindowName("property_box");

	auto initMapPatternOverlayLambda = [this, &uiXml, &xml_init, &pth, start_from]()
	{
		xr_strconcat(pth, start_from, ":map_pattern_overlay");
		if (!uiXml.NavigateToNode(pth))
		{
			return;
		}

		m_mapPatternOverlay = new CUIStatic();
		m_mapPatternOverlay->SetAutoDelete(true);
		xml_init.InitStatic(uiXml, pth, 0, m_mapPatternOverlay);
		m_UILevelFrame->AttachChild(m_mapPatternOverlay);
		// Disabled for hit-testing only; still draws above the map, below m_controller_cursor.
		m_mapPatternOverlay->Enable(false);
	};
	initMapPatternOverlayLambda();

	if (resolveMapZoomScaleXmlPath(uiXml, start_from, pth))
	{
		_zoomScale = new UIMapZoomScale();
		_zoomScale->InitFromXml(uiXml, pth);
		AttachChild(_zoomScale);
	}

	m_controller_cursor = new CUIStatic();
	m_controller_cursor->InitTexture("ui_cur_task");
	m_controller_cursor->SetWndSize(Fvector2().set(19.f, 19.f));
	m_controller_cursor->SetStretchTexture(true);
	m_controller_cursor->SetWidth(m_controller_cursor->GetWidth()*CHudPdaAnimator::GetPDAScreen_kx());
	m_controller_cursor->SetCustomDraw(true);
	AttachChild(m_controller_cursor);

	m_UserSpotWnd = new CUIPdaSpot();
	m_UserSpotWnd->SetAutoDelete(true);
	m_UserSpotWnd->SetUiSounds(m_pUiSounds);

	if (!xr_strcmp(xml_name, "pda_map.xml"))
		m_gamepad_legend = UIHelper::CreateGamepadLegend(uiXml, "gamepad_legend", this, false);

	if (m_pUiSounds)
	{
		m_pUiSounds->LoadMapWindow(uiXml, start_from);
	}
}

void CUIMapWnd::Show(bool status)
{
	inherited::Show(status);
	if (_zoomScale)
	{
		_zoomScale->Show(status);
	}
	if (!status)
	{
		SetPersonalSpotPlacement(false);
	}
	if (!m_view_actor)
	{
		Activated();
	}
	if ( GlobalMap() )
	{
		m_GlobalMap->DetachAll();
		m_GlobalMap->Show( false );
	}
	GameMaps::iterator	it = m_GameMaps.begin();
	for ( ; it != m_GameMaps.end(); ++it )
	{
		it->second->DetachAll();
	}

	if ( status )
	{
		m_GlobalMap->Show				(true);
		m_GlobalMap->WorkingArea().set	(ActiveMapRect());
		GameMaps::iterator	it_			= m_GameMaps.begin();
		GameMaps::iterator	it_e		= m_GameMaps.end();
		for(;it_!=it_e;++it_)
		{
			m_GlobalMap->AttachChild		(it_->second);
			it_->second->Show				(true);
			it_->second->WorkingArea().set	(ActiveMapRect());
		}

		if(	m_view_actor )
		{
			inherited::Update		();// only maps, not action planner
			ViewActor				();
			m_view_actor			= false;
		}
		InventoryUtilities::SendInfoToActor("ui_pda_map_local");
	}
	HideCurHint();

	m_UserSpotWnd->Exit();
}

void CUIMapWnd::Activated()
{
	Fvector v					= Level().CurrentEntity()->Position();
	Fvector2 v2;
	v2.set						(v.x,v.z);
	if ( v2.distance_to( m_prev_actor_pos ) > 3.0f )
	{
		ViewActor				();
	}
}

void CUIMapWnd::AddMapToRender			(CUICustomMap* m)
{
	Register							( m );
	m_UILevelFrame->AttachChild			( m );
	m->Show								( true );
	m->WorkingArea().set				( ActiveMapRect() );
}

void CUIMapWnd::RemoveMapToRender		(CUICustomMap* m)
{
	if( m!=GlobalMap() )
		m_UILevelFrame->DetachChild			(smart_cast<CUIWindow*>(m));
}

void CUIMapWnd::SetTargetMap			(const shared_str& name, const Fvector2& pos, bool bZoomIn)
{
	u16	idx								= GetIdxByName			(name);
	if (idx!=u16(-1)){
		CUICustomMap* lm				= GetMapByIdx			(idx);
		SetTargetMap					(lm, pos, bZoomIn);
	}
}

void CUIMapWnd::SetTargetMap			(const shared_str& name, bool bZoomIn)
{
	u16	idx								= GetIdxByName			(name);
	if (idx!=u16(-1)){
		CUICustomMap* lm				= GetMapByIdx			(idx);
		SetTargetMap					(lm, bZoomIn);
	}
}

void CUIMapWnd::SetTargetMap			(CUICustomMap* m, bool bZoomIn)
{
	m_tgtMap							= m;
	Fvector2							pos;
	Frect r								= m->BoundRect();
	r.getcenter							(pos);
	SetTargetMap						(m, pos, bZoomIn);
}

void CUIMapWnd::SetTargetMap			(CUICustomMap* m, const Fvector2& pos, bool bZoomIn)
{
	m_tgtMap							= m;

	if ( m==GlobalMap() )
	{
		CUIGlobalMap* gm				= GlobalMap();
		SetZoom							(gm->GetMinZoom());
		Frect vis_rect					= ActiveMapRect		();
		vis_rect.getcenter				(m_tgtCenter);
		Fvector2						_p;
		gm->GetAbsolutePos				(_p);
		m_tgtCenter.sub					(_p);
		m_tgtCenter.div					(gm->GetCurrentZoom());
 	}
	else
	{
		if (bZoomIn)
		{
			SetZoom(GlobalMap()->GetMaxZoom());
		}

		m_tgtCenter						= m->ConvertRealToLocal(pos, true);
		m_tgtCenter.add					(m->GetWndPos()).div(GlobalMap()->GetCurrentZoom());
	}
	ResetActionPlanner();
}

void CUIMapWnd::MoveMap( Fvector2 const& pos_delta )
{
	if (m_pUiSounds && !pos_delta.similar({ 0.f, 0.f }, EPS_L))
	{
		m_pUiSounds->Play(EPdaUiSound::MapPan, true);
	}

	GlobalMap()->MoveWndDelta		(pos_delta);
	UpdateScroll					();
	HideCurHint						();

	// gamepad cursor pos sync
	ActiveMapRect().getcenter		(m_tgtCenter);

	Fvector2						pos;
	CUIGlobalMap* gm				= GlobalMap();
	gm->GetAbsolutePos				(pos);
	m_tgtCenter.sub					(pos);
	m_tgtCenter.div					(gm->GetCurrentZoom());
}

void CUIMapWnd::MoveControllerCursor( Fvector2 const& pos_delta )
{
	if (m_pUiSounds && !pos_delta.similar({0.f, 0.f}, EPS_L))
	{
		m_pUiSounds->Play(EPdaUiSound::MapPan, true);
	}

	// Move target center
	m_tgtCenter.x += pos_delta.x;
	m_tgtCenter.y += pos_delta.y;
	clamp<float>(m_tgtCenter.x, 0.0f, m_GlobalMap->BoundRect().width());
	clamp<float>(m_tgtCenter.y, 0.0f, m_GlobalMap->BoundRect().height());

	m_zoom_end_moving_time = Device.fTimeGlobal;

	UpdateMapToMapCursor();
}

void CUIMapWnd::UpdateMapToMapCursor()
{
	Frect new_rect;
	m_GlobalMap->CalcOpenRect(m_tgtCenter, new_rect, GetZoom());
	m_GlobalMap->SetWndRect(new_rect);

	m_GlobalMap->Update();
	UpdateScroll();
}

void CUIMapWnd::Draw()
{
	inherited::Draw();
	
	if (pInput->GetControllerMode())
	{
		UI().PushScissor(m_GlobalMap->WorkingArea());
		m_controller_cursor->Draw();
		UI().PopScissor();
	}

	if (m_text_hint)
	{
		m_text_hint->Draw();
	}
}

void CUIMapWnd::MapLocationRelcase(CMapLocation* ml)
{
	if (m_cur_location == ml)
	{
		m_cur_location = nullptr;
		m_UIPropertiesBox->Hide();
	}

	CUIWindow*	owner = m_map_location_hint->GetOwner();
	if (owner)
	{
		CMapSpot* ms = smart_cast<CMapSpot*>(owner);
		if(ms && ms->MapLocation()==ml) //CUITaskItem also can be a HintOwner
			m_map_location_hint->SetOwner(nullptr);
	}
}

void CUIMapWnd::DrawHint()
{
	CUIWindow* Owner = m_map_location_hint->GetOwner();
	if (!Owner)
	{
		return;
	}

	CMapSpot* Spot = smart_cast<CMapSpot*>(Owner);
	if (Spot && (!Spot->MapLocation() || !Spot->MapLocation()->HintEnabled()))
	{
		return;
	}

	// Measure and place the hint in the same font context used to draw it.
	const Frect Bounds = GetHintBounds();
	const Fvector2 PreviousSize = m_map_location_hint->GetWndSize();
	m_map_location_hint->UpdateLayout(Bounds);
	const Fvector2 Size = m_map_location_hint->GetWndSize();
	if (HintNeedsPlacement || !fsimilar(PreviousSize.x, Size.x) || !fsimilar(PreviousSize.y, Size.y))
	{
		if (!fit_in_rect(m_map_location_hint, Bounds))
		{
			HideCurHint();
			return;
		}

		// A tall hint may fit inside the map without fitting in any quadrant around the cursor.
		const Fvector2 Position = m_map_location_hint->GetWndPos();
		m_map_location_hint->SetWndPos(Fvector2().set(
			std::clamp(Position.x, Bounds.left, std::max(Bounds.left, Bounds.right - Size.x)),
			std::clamp(Position.y, Bounds.top, std::max(Bounds.top, Bounds.bottom - Size.y))));
		HintNeedsPlacement = false;
	}
	m_map_location_hint->Draw_();
}

bool CUIMapWnd::OnKeyboardHold(int dik)
{
	switch(dik)
	{
		case SDL_SCANCODE_UP:
		case SDL_SCANCODE_DOWN:
		case SDL_SCANCODE_LEFT:
		case SDL_SCANCODE_RIGHT:
			{
				Fvector2 pos_delta;
				pos_delta.set(0.0f, 0.0f);

				if(dik== SDL_SCANCODE_UP)				pos_delta.y	+= m_map_move_step;
				if(dik== SDL_SCANCODE_DOWN)				pos_delta.y	-= m_map_move_step;
				if(dik== SDL_SCANCODE_LEFT)				pos_delta.x	+= m_map_move_step;
				if(dik== SDL_SCANCODE_RIGHT)			pos_delta.x	-= m_map_move_step;
				MoveMap							(pos_delta);
				return true;
			}break;
	}
	return inherited::OnKeyboardHold(dik);
}

void CUIMapWnd::SetPersonalSpotPlacement(bool isActive)
{
	m_personalSpotPlacement = isActive;
}

bool CUIMapWnd::OnKeyboardAction				(int dik, EUIMessages keyboard_action)
{
	if (keyboard_action == WINDOW_KEY_PRESSED && dik == SDL_SCANCODE_ESCAPE && m_personalSpotPlacement)
	{
		SetPersonalSpotPlacement(false);
		return true;
	}
	switch(dik){
		case SDL_SCANCODE_KP_MINUS:
			{
				UpdateZoom( false );
				return true;
			}break;
		case SDL_SCANCODE_KP_PLUS:
			{
				UpdateZoom( true );
				return true;
			}break;
	}
	
	return inherited::OnKeyboardAction	(dik, keyboard_action);
}

bool CUIMapWnd::ApplyMouseWheelZoom(EUIMessages mouse_action)
{
	if (mouse_action != WINDOW_MOUSE_WHEEL_DOWN && mouse_action != WINDOW_MOUSE_WHEEL_UP)
	{
		return false;
	}

	if (!GlobalMap() || GlobalMap()->Locked())
	{
		return false;
	}

	Fvector2 cursor_pos = GetUICursor().GetCursorPosition();
	Frect map_rect = ActiveMapRect();
	if (!map_rect.in(cursor_pos))
	{
		return false;
	}

	const float prev_zoom = GetZoom();
	const bool zoom_in = mouse_action == WINDOW_MOUSE_WHEEL_DOWN;
	UpdateZoom(zoom_in, false);
	return !fsimilar(prev_zoom, GetZoom());
}

bool CUIMapWnd::OnMouseAction(float x, float y, EUIMessages mouse_action)
{
	if (ApplyMouseWheelZoom(mouse_action))
	{
		return true;
	}

	if ( inherited::OnMouseAction(x,y,mouse_action) /*|| m_btn_nav_parent->OnMouseAction(x,y,mouse_action)*/ )
	{
		return true;
	}

	Fvector2 cursor_pos1			= GetUICursor().GetCursorPosition();

	if(GlobalMap() && !GlobalMap()->Locked() && ActiveMapRect().in( cursor_pos1 ) )
	{
		switch ( mouse_action )
		{
		case WINDOW_RBUTTON_UP:
			ActivatePropertiesBox(GetCurrentMouseHandler());
			break;
		case WINDOW_MOUSE_MOVE:
			if( pInput->LeftMouseButtonPressed() )
			{
				MoveMap(GetUICursor().GetCursorPositionDelta());
				return true;
			}
		break;
		}//switch	
	};

	return false;
}

bool CUIMapWnd::OnGamepadKeyAction				(int id, EUIMessages gamepad_action)
{
	if (gamepad_action == WINDOW_KEY_PRESSED)
	{
		switch (get_binded_action(id, agUITaskMenu))
		{
			case kPDA_TASKS_MAP_ZOOM_IN:
			{
				if (!any_binded_key_for_action_pressed_c(kPDA_TASKS_MAP_ZOOM_OUT))
					UpdateZoom(true, false);
				ActionRepeaters()->SetActionStarted(this, kPDA_TASKS_MAP_ZOOM_IN);
				return true;
			}
			case kPDA_TASKS_MAP_ZOOM_OUT:
			{
				if (!any_binded_key_for_action_pressed_c(kPDA_TASKS_MAP_ZOOM_IN))
					UpdateZoom(false, false);
				ActionRepeaters()->SetActionStarted(this, kPDA_TASKS_MAP_ZOOM_OUT);
				return true;
			}
		}
	}
	
	return inherited::OnGamepadKeyAction	(id, gamepad_action);
}

bool CUIMapWnd::OnGamepadStickAction(int key, Fvector2 value, EUIMessages gamepad_action)
{
	if (key == 1)
	{
		Fvector2 valReal = value;

		valReal.mul(m_map_move_step * Device.fTimeDelta * 16.f);

		if (!fis_zero(value.x) || !fis_zero(value.y))
		{
			MoveControllerCursor(valReal);
		}
	}
	return inherited::OnGamepadStickAction(key, value, gamepad_action);
}


bool CUIMapWnd::OnGamepadKeyHold(int id)
{
	switch (get_binded_action(id, agUITaskMenu))
	{
		case kPDA_TASKS_MAP_ZOOM_IN:
		{
			if (ActionRepeaters()->CanRepeatActionNow(this, kPDA_TASKS_MAP_ZOOM_IN) && !any_binded_key_for_action_pressed_c(kPDA_TASKS_MAP_ZOOM_OUT))
				UpdateZoom(true, true);
			return true;
		}
		case kPDA_TASKS_MAP_ZOOM_OUT:
		{
			if (ActionRepeaters()->CanRepeatActionNow(this, kPDA_TASKS_MAP_ZOOM_OUT) && !any_binded_key_for_action_pressed_c(kPDA_TASKS_MAP_ZOOM_IN))
				UpdateZoom(false, true);
			return true;
		}
	}

	return inherited::OnGamepadKeyHold(id);
}

bool CUIMapWnd::UpdateZoom( bool b_zoom_in, bool b_use_dt )
{
	float prev_zoom = GetZoom();
	float z = 0.0f;
	if ( b_zoom_in )
	{	
		if (!b_use_dt)
			z = GetZoom() * 1.2f;
		else
			z = GetZoom() * (1 + 0.6f * Device.fTimeDelta);
		SetZoom( z );
	}
	else					
	{
		if (!b_use_dt)
			z = GetZoom() / 1.2f;
		else
			z = GetZoom() * (1 - 0.6f * Device.fTimeDelta);
		SetZoom( z );
	}

	
	if ( !fsimilar( prev_zoom, GetZoom() ) )
	{
		if (m_pUiSounds)
		{
			m_pUiSounds->PlayMapZoom(b_zoom_in, b_use_dt);
		}
//		m_tgtCenter.set( 0, 0 );// = cursor_pos;
		Frect vis_rect					= ActiveMapRect();
		vis_rect.getcenter				(m_tgtCenter);

		Fvector2						pos;
		CUIGlobalMap* gm				= GlobalMap();
		gm->GetAbsolutePos				(pos);
		m_tgtCenter.sub					(pos);
		m_tgtCenter.div					(gm->GetCurrentZoom());
		
		ResetActionPlanner();
		HideCurHint();
		return false;
	}
	return true;
}

void CUIMapWnd::SendMessage(CUIWindow* pWnd, s16 msg, void* pData)
{
//	inherited::SendMessage( pWnd, msg, pData);
	CUIWndCallback::OnEvent(pWnd, msg, pData);

	if (pWnd == m_UIPropertiesBox && msg == PROPERTY_CLICKED && m_UIPropertiesBox->GetClickedItem())
	{
#ifndef MASTER_GOLD
		if (m_UIPropertiesBox->GetClickedItem()->GetTAG() == DebugMapTeleport::MenuTag)
		{
			if (m_cur_location && DebugMapTeleport::Enabled() && DebugMapTeleport::Teleport(*m_cur_location))
			{
				if (auto* GameUI = CurrentGameUI())
				{
					GameUI->HidePdaMenu();
				}
			}
			return;
		}
#endif

		if (m_isPropertyBoxClicked)
		{
			luabind::functor<void> funct;
			R_ASSERT2(ai().script_engine().functor(m_onPropertyBoxClicked, funct), "failed to get OnPropertyBoxClicked functor");
			funct(m_UIPropertiesBox);
		}

		//-----------------------
		switch (m_UIPropertiesBox->GetClickedItem()->GetTAG())
		{
			case MAP_CHANGE_SPOT_HINT_ACT:
			{
				ShowSettingsWindow(m_cur_location->ObjectID(), m_cur_location->GetLastPosition(), m_cur_location->GetLevelName());
				break;
			}
			case MAP_REMOVE_SPOT_ACT:
			{
				Level().MapManager().RemoveMapLocation(m_cur_location);
				m_cur_location = nullptr;
				break;
			}
			case MAP_SET_NAV_SPOT_ACT:
			{
				Level().MapManager().SetActiveUserNavigationLocation(m_cur_location);
				break;
			}
			case MAP_UNSET_NAV_SPOT_ACT:
			{
				Level().MapManager().ClearActiveUserNavigationLocation();
				break;
			}
		}
	}
}

void CUIMapWnd::ActivatePropertiesBox(CUIWindow* w)
{
	m_UIPropertiesBox->RemoveAll();

	CMapSpot* sp = nullptr;
	CUIWindow* currentWindow = w;
	while (currentWindow)
	{
		sp = smart_cast<CMapSpot*>(currentWindow);
		if (sp)
			break;

		currentWindow = currentWindow->GetParent();
	}

	if (!sp)
	{
		return;
	}

	m_cur_location = sp->MapLocation();

	if (m_isPropertyBoxAddProperties)
	{
		luabind::functor<void> funct;

		R_ASSERT2(ai().script_engine().functor(m_onPropertyBoxAddProperties, funct), "failed to get OnPropertyBoxAddProperties functor");
		funct(m_UIPropertiesBox, m_cur_location->ObjectID(), (const char*)m_cur_location->GetLevelName().c_str());
	}

	if (m_cur_location->IsUserDefined())
	{
		m_UIPropertiesBox->AddItem("st_pda_change_spot_hint", NULL, MAP_CHANGE_SPOT_HINT_ACT);
		m_UIPropertiesBox->AddItem("st_pda_delete_spot", NULL, MAP_REMOVE_SPOT_ACT);
		if (Level().MapManager().IsUserNavigationLocation(m_cur_location))
			m_UIPropertiesBox->AddItem("st_pda_unset_navigation_spot", NULL, MAP_UNSET_NAV_SPOT_ACT);
		else
			m_UIPropertiesBox->AddItem("st_pda_set_navigation_spot", NULL, MAP_SET_NAV_SPOT_ACT);
	}
#ifndef MASTER_GOLD
	if (IsGameTypeSingle() && DebugMapTeleport::Enabled())
	{
		m_UIPropertiesBox->AddItem("st_ixr_debug_map_teleport", nullptr, DebugMapTeleport::MenuTag);
	}
#endif

	if (m_UIPropertiesBox->GetItemsCount() > 0)
	{
		m_UIPropertiesBox->AutoUpdateSize();

		Fvector2 cursor_pos;
		Frect vis_rect;

		GetAbsoluteRect(vis_rect);
		cursor_pos = GetUICursor().GetCursorPosition();
		cursor_pos.sub(vis_rect.lt);
		m_UIPropertiesBox->Show(vis_rect, cursor_pos);
	}
}

CUICustomMap* CUIMapWnd::GetMapByIdx(u16 idx)
{
	VERIFY							(idx!=u16(-1));
	GameMapsPairIt it				= m_GameMaps.begin();
	std::advance					(it, idx);
	return							it->second;
}

u16 CUIMapWnd::GetIdxByName(const shared_str& map_name)
{
	GameMapsPairIt it				= m_GameMaps.find(map_name);
	if(it==m_GameMaps.end()){	
		Msg							("~ Level Map '%s' not registered",map_name.c_str());
		return						u16(-1);
	}
	return (u16)std::distance		(m_GameMaps.begin(),it);
}

void CUIMapWnd::UpdateScroll()
{
	if ( m_scroll_mode )
	{
		Fvector2 w_pos					= GlobalMap()->GetWndPos();
		m_UIMainScrollV->SetRange(m_UIMainScrollV->GetMinRange(),iFloor(GlobalMap()->GetHeight()));
		m_UIMainScrollH->SetRange(m_UIMainScrollV->GetMinRange(),iFloor(GlobalMap()->GetWidth()));

		m_UIMainScrollV->SetScrollPos	(iFloor(-w_pos.y));
		m_UIMainScrollH->SetScrollPos	(iFloor(-w_pos.x));
	}

}

void CUIMapWnd::OnScrollV(CUIWindow*, void*)
{
	if ( m_scroll_mode && GlobalMap())
	{
		MoveScrollV( -1.0f * float(m_UIMainScrollV->GetScrollPos()));
	}
}

void CUIMapWnd::OnScrollH(CUIWindow*, void*)
{
	if ( m_scroll_mode && GlobalMap())
	{
		MoveScrollH( -1.0f * float(m_UIMainScrollH->GetScrollPos()) );
	}
}

void CUIMapWnd::MoveScrollV( float dy )
{
	Fvector2 w_pos				= GlobalMap()->GetWndPos();
	GlobalMap()->SetWndPos		( Fvector2().set( w_pos.x, dy ) );
}

void CUIMapWnd::MoveScrollH( float dx )
{
	Fvector2 w_pos				= GlobalMap()->GetWndPos();
	GlobalMap()->SetWndPos		( Fvector2().set( dx , w_pos.y ) );
}

void CUIMapWnd::Update()
{
	if (m_GlobalMap)
	{
		m_GlobalMap->WorkingArea().set(ActiveMapRect());
	}
	ZoomUpdateLogic();
	if (_zoomScale && m_GlobalMap)
	{
		_zoomScale->SyncFromMap(
			m_GlobalMap->GetMinZoom(),
			m_GlobalMap->GetMaxZoom(),
			m_GlobalMap->GetCurrentZoom().x);
	}
	inherited::Update			();
	UpdateNav					();
	UpdateControllerCursorStatic();
}

void CUIMapWnd::UpdateControllerCursorStatic()
{
	Fvector2 controllerCursorPos = GetMapCursorAbsPos();

	Fvector2 apos;
	GetAbsolutePos(apos);
	controllerCursorPos.sub(apos);

	controllerCursorPos.sub(Fvector2().set(m_controller_cursor->GetWidth() / 2, m_controller_cursor->GetHeight() / 2));
	m_controller_cursor->SetWndPos(controllerCursorPos);

	if (pInput->GetControllerMode())
	{
		Fvector2 cursorPos;
		m_controller_cursor->GetAbsolutePos(cursorPos);
		cursorPos.add(Fvector2().set(m_controller_cursor->GetWidth() / 2, m_controller_cursor->GetHeight() / 2));
		GetUICursor().SetUICursorPosition(cursorPos);
	}
}

void CUIMapWnd::SetZoom(float value)
{
	m_currentZoom	= value;
	clamp			(m_currentZoom, GlobalMap()->GetMinZoom(), GlobalMap()->GetMaxZoom());
}

void CUIMapWnd::ViewGlobalMap()
{
	if (GlobalMap()->Locked())			return;
	SetTargetMap(GlobalMap());
}

void CUIMapWnd::ResetActionPlanner()
{
	m_zoom_state = zoom_initialize;
}

void CUIMapWnd::ViewZoomIn()
{
	if (GlobalMap()->Locked())		return;
	UpdateZoom( true );
}

void CUIMapWnd::ViewZoomOut()
{
	if (GlobalMap()->Locked())		return;
	UpdateZoom( false );
}

void CUIMapWnd::ViewActor()
{
	if (GlobalMap()->Locked())			return;

	Fvector v					= Level().CurrentEntity()->Position();
	m_prev_actor_pos.set		(v.x,v.z);

	CUICustomMap* lm			= nullptr;
	u16	idx						= GetIdxByName( Level().name() );
	if ( idx != u16(-1) )
	{
		lm						= GetMapByIdx( idx );
	}
	else
	{
		lm						= GlobalMap();
	}

	SetTargetMap				(lm, m_prev_actor_pos, true);

	if (m_pUiSounds)
	{
		m_pUiSounds->Play(EPdaUiSound::MapCenter);
	}
}

void CUIMapWnd::ShowHintStr(CUIWindow* parent, const char* text) //map name
{
	if(m_map_location_hint->GetOwner())
		return;

	m_map_location_hint->SetInfoStr		(text);
	m_map_location_hint->SetOwner		(parent);
	ShowHint							();
}

void CUIMapWnd::ShowHintSpot( CMapSpot* spot )
{
	// do not show any hints until finished zooming
	if (m_zoom_state != CUIMapWnd::zoom_idle)
	{
		HideCurHint();
		return;
	}

	CUIWindow* owner = m_map_location_hint->GetOwner();
	if ( !owner )
	{
		m_map_location_hint->SetInfoMSpot( spot );
		m_map_location_hint->SetOwner( spot );
		ShowHint();
		return;
	}

	CMapSpot* prev_spot = smart_cast<CMapSpot*>( owner );
	if ( prev_spot && ( prev_spot->get_location_level() < spot->get_location_level() ) )
	{
		m_map_location_hint->SetInfoMSpot( spot );
		m_map_location_hint->SetOwner( spot );
		ShowHint();
		return;
	}
}

void CUIMapWnd::ShowHintTask( CGameTask* task, CUIWindow* owner )
{
	if ( task && m_zoom_state == CUIMapWnd::zoom_idle )
	{
		m_map_location_hint->SetInfoTask( task );
		m_map_location_hint->SetOwner( owner );
		ShowHint( true );
		return;
	}
	HideCurHint();
}

bool CUIMapWnd::GetSpotHintRect(CMapSpot& Spot, Frect& Rect)
{
	if (HintNeedsPlacement || m_map_location_hint->GetOwner() != &Spot || !Spot.MapLocation()->HintEnabled())
	{
		return false;
	}

	m_map_location_hint->GetAbsoluteRect(Rect);
	return true;
}

void CUIMapWnd::ShowHint(bool UseScreenBounds)
{
	HintUsesScreenBounds = UseScreenBounds;
	HintNeedsPlacement = true;
	const Fvector2 CursorPos = GetUICursor().GetCursorPosition();
	if (!GetHintBounds().in(CursorPos.x, CursorPos.y))
	{
		HideCurHint();
	}
}

Frect CUIMapWnd::GetHintBounds()
{
	if (HintUsesScreenBounds)
	{
		return Frect().set(0.f, 0.f, UI_BASE_WIDTH, UI_BASE_HEIGHT);
	}
	return ActiveMapRect();
}

void CUIMapWnd::HideHint(CUIWindow* parent)
{
	if(m_map_location_hint->GetOwner() == parent)
	{
		HideCurHint();
	}
}

void CUIMapWnd::HideCurHint()
{
	m_map_location_hint->SetOwner( nullptr );
}

void CUIMapWnd::Hint(const shared_str& text)
{
	if (m_text_hint)
		m_text_hint->SetTextST(*text);
}

void CUIMapWnd::Reset()
{
	inherited::Reset			();
	ResetActionPlanner			();
	m_view_actor = true;
}

#include "../GametaskManager.h"
#include "../Actor.h"
#include "../map_spot.h"
#include "../GameTask.h"

void CUIMapWnd::SpotSelected( CUIWindow* w )
{
	CMapSpot* sp	= smart_cast<CMapSpot*>( w );
	if ( !sp )
	{
		return;
	}
	
	CGameTask* t	= Level().GameTaskManager()->HasGameTask( sp->MapLocation(), true );
	if ( t )
	{
		Level().MapManager().ClearActiveUserNavigationLocation();
		Level().GameTaskManager()->SetActiveTask( t );
	}
}

// -------------------------------------------------------------
// qweasdd: Following functions from Lost Alpha
// Convert relative cursor coordinates using the same world bounds as map spots.
bool CUIMapWnd::ConvertCursorPosToMap(Fvector* return_position, CUILevelMap* curr_map)
{
	Fvector2 cursor_pos = GetUICursor().GetCursorPosition();
	Frect box_rect;
	curr_map->GetAbsoluteRect(box_rect);
	if (!box_rect.in(cursor_pos))
		return false;

	cursor_pos.sub(box_rect.lt);

	Frect bound_rect = curr_map->BoundRect();
	bound_rect.lt.x /= CHudPdaAnimator::GetPDAScreen_kx();
	bound_rect.rb.x /= CHudPdaAnimator::GetPDAScreen_kx();
	const Fvector2 WorldPosition = curr_map->ConvertLocalToReal(cursor_pos, bound_rect);
	return_position->x = WorldPosition.x;
	return_position->y = 0.f;
	return_position->z = WorldPosition.y;

	return true;
}

// -------------------------------------------------------------
void CUIMapWnd::ShowSettingsWindow(u16 id, Fvector pos, shared_str levelName)
{
	m_UserSpotWnd->Init(id, levelName.c_str(), pos, false);
	m_UserSpotWnd->ShowDialog(true);
}

// -------------------------------------------------------------
CMapLocation* CUIMapWnd::UnderSpot(Fvector RealPosition, CUILevelMap* curr_map)
{
	Fvector2 RealPositionXZ;
	RealPositionXZ.set(RealPosition.x, RealPosition.z);

	Locations Spots = Level().MapManager().Locations();
	Locations_it it;
	Fvector2 m_position_on_map;
	Fvector2 m_position_mouse = curr_map->ConvertRealToLocal(RealPositionXZ, false);
	float TargetLocationDistance = 100.0f;
	CMapLocation* ml = NULL;

	for (it = Spots.begin(); it != Spots.end(); ++it)
	{
		if ((*it).location->IsUserDefined())
		{
			Msg("qweasdd: CUIMapWnd::UnderSpot map loc is user defined!");
			m_position_on_map = curr_map->ConvertRealToLocal((*it).location->CalcPosition(), false);

			float distance = m_position_on_map.distance_to(m_position_mouse);

			Fvector2 FvectorSize = (*it).location->SpotSize();
			float size = (FvectorSize.x + FvectorSize.y) / 2;

			if ((distance < size) && (distance < TargetLocationDistance))
			{
				TargetLocationDistance = distance;
				ml = (*it).location;

			}
		}
	}

	return ml;
}

// -------------------------------------------------------------
void CUIMapWnd::CreateSpotWindow(Fvector RealPosition, shared_str map_name)
{
	m_UserSpotWnd->Init(u16(-1), map_name.c_str(), RealPosition, true);
	m_UserSpotWnd->ShowDialog(true);
}

Fvector2 CUIMapWnd::GetMapCursorAbsPos()
{
	Fvector2 absPos = m_tgtCenter;
	ConvertGlobalMapSpaceToAbsWndSpace(absPos);
	return absPos;
}

void CUIMapWnd::ConvertGlobalMapSpaceToAbsWndSpace(Fvector2& pos)
{
	pos.mul(m_GlobalMap->GetCurrentZoom());

	Fvector2 globMapAbs;
	m_GlobalMap->GetAbsolutePos(globMapAbs);

	pos.add(globMapAbs);
}

constexpr float MapResizeSpeed = 350.f;
constexpr float MapZoomTime = 0.5f;
constexpr float MinMoveTime = 0.25f;

void CUIMapWnd::ZoomUpdateLogic()
{
	switch (m_zoom_state)
	{
		case zoom_initialize:
		{
			m_target_zoom = GlobalMap()->GetMinZoom();
			ZoomStart();
			m_zoom_end_moving_time = Device.fTimeGlobal + MapZoomTime;
			m_zoom_state = zoom_search_level_map;
			break;
		}
		case zoom_search_level_map:
		{
			ZoomMoveMap();
			if (ZoomTargetMapShown())
			{
				m_zoom_state = zoom_restart;
				UpdateScroll();
			}
			break;
		}
		case zoom_restart:
		{
			m_target_zoom = GetZoom();
			ZoomStart();
			m_zoom_state = zoom_update_fly;
			break;
		}
		case zoom_update_fly:
		{
			ZoomMoveMap();
			break;
		}
	}
}

bool CUIMapWnd::ZoomTargetMapShown()
{
	Fvector2 Point = m_tgtCenter;
	Point.mul(m_GlobalMap->GetCurrentZoom());
	Fvector2 AbsolutePosition;
	m_GlobalMap->GetAbsolutePos(AbsolutePosition);
	Point.add(AbsolutePosition);
	Frect Rect = ActiveMapRect();
	Rect.grow(Rect.width(), Rect.height());
	if (Rect.in(Point))
	{
		return true;
	}
	return false;
}

void CUIMapWnd::ZoomStart()
{
	float Distance = m_GlobalMap->CalcOpenRect(m_tgtCenter, m_desired_map_rect, m_target_zoom);
	bool NeedMove = !fis_zero(Distance, EPS_L);
	bool NeedZoom = !fsimilar(m_target_zoom, GlobalMap()->GetCurrentZoom().x, EPS_L);

	m_zoom_end_moving_time = Device.fTimeGlobal;

	if (NeedZoom && NeedMove)
	{
		m_zoom_end_moving_time += std::max(MapZoomTime, Distance / MapResizeSpeed);
	}
	else if (NeedZoom)
	{
		m_zoom_end_moving_time += MapZoomTime;
	}
	else if (NeedMove)
	{
		m_zoom_end_moving_time += std::max(Distance / MapResizeSpeed, MinMoveTime);
	}
}

void CUIMapWnd::ZoomMoveMap()
{
	float CurMapZoom = GetZoom();
	if (!fsimilar(CurMapZoom, m_target_zoom))
	{
		m_target_zoom = CurMapZoom;
		ZoomStart();
	}

	float GlobalTime = Device.fTimeGlobal;
	float TimeTo = m_zoom_end_moving_time - GlobalTime;
	float DeltaTime = std::min(Device.fTimeDelta, TimeTo);
	if (m_zoom_end_moving_time > Device.fTimeGlobal)
	{
		Frect CurrentRect = m_GlobalMap->GetWndRect();
		CurrentRect.x1 += ((m_desired_map_rect.x1 - CurrentRect.x1) / TimeTo) * DeltaTime;
		CurrentRect.y1 += ((m_desired_map_rect.y1 - CurrentRect.y1) / TimeTo) * DeltaTime;
		CurrentRect.x2 += ((m_desired_map_rect.x2 - CurrentRect.x2) / TimeTo) * DeltaTime;
		CurrentRect.y2 += ((m_desired_map_rect.y2 - CurrentRect.y2) / TimeTo) * DeltaTime;
		m_GlobalMap->SetWndRect(CurrentRect);
	}
	else
	{
		m_GlobalMap->SetWndRect(m_desired_map_rect);
		m_zoom_state = zoom_idle;
	}

	m_GlobalMap->Update();
	UpdateScroll();
}
