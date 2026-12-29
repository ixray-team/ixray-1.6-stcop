#include "StdAfx.h"
#include "../Level.h"
#include "../map_location.h"
#include "../map_manager.h"
#include "../map_spot.h"
#include "UIMap.h"
#include "UIMapWnd.h"
#include "../../xrEngine/xr_input.h"		//remove me !!!
#include "../HudPdaAnimator.h"

const u32			activeLocalMapColor			= 0xffffffff;//0xffc80000;
const u32			inactiveLocalMapColor		= 0xffffffff;//0xff438cd1;
const u32			ourLevelMapColor			= 0xffffffff;


CUICustomMap::CUICustomMap ()
{
	m_BoundRect_.set		(0,0,0,0);
	SetWindowName			("map");
	m_flags.zero			();
	SetPointerDistance		(0.0f);
}

void CUICustomMap::Initialize(shared_str name, const char* sh_name)
{
	CInifile* levelIni = nullptr;
	if (name == g_pGameLevel->name())
	{
		levelIni = g_pGameLevel->pLevel;
	}
	else
	{
		string_path					map_cfg_fn;
		string_path					fname;
		xr_strconcat(fname, name.c_str(), "\\level.ltx");
		FS.update_path(map_cfg_fn, _game_levels_, fname);
		levelIni = new CInifile(map_cfg_fn);
	}

	if (levelIni->section_exist("level_map") && levelIni->line_exist("level_map", "bound_rect")) // Step 1: Try to read from level.ltx (CS/CoP)
	{
		Init_internal(name, *levelIni, "level_map", sh_name);
	}
	else if (pGameIni->section_exist(name)) // Step 2: If level_map not exists in level.ltx, try to read from game.ltx instead (SoC)
	{
		Init_internal(name, *pGameIni, name.c_str(), sh_name);
	}
	else
	{
		const char* LevelConfig = levelIni->fname();
		Msg("! [UIMap] Map shader '%s' was not created for level '%s' (PIE=%d). No texture selected. "
			"Missing [level_map] bound_rect in '%s' and no [%s] in '%s'.",
			sh_name, *name, Device.IsEditorMode(), *LevelConfig ? LevelConfig : "<in-memory level config>", *name, pGameIni->fname());
	}

	if (levelIni != g_pGameLevel->pLevel)
	{
		xr_delete(levelIni);
	}
}

CUICustomMap::~CUICustomMap()
{}

void CUICustomMap::Update()
{
	SetPointerDistance		(0.0f);
	if(!Locked())
		UpdateSpots			();

	CUIStatic::Update		();
}

void CUICustomMap::Draw()
{
	UI().PushScissor		(WorkingArea());
	CUIStatic::Draw			();
	UI().PopScissor			();
}


void CUICustomMap::Init_internal(const shared_str& name, CInifile& pLtx, const shared_str& sect_name, const char* sh_name)
{
	m_name					= name;
	Fvector4				tmp;
	const char* tex;

	if( pLtx.line_exist(sect_name,"texture") )
	{
		tex			= pLtx.r_string(sect_name,"texture");
		tmp		= pLtx.r_fvector4(sect_name,"bound_rect");
	}
	else
	{
		Msg("! default LevelMap used for level[%s], config[%s]", name.c_str(), pLtx.fname());
		tex = "ui\\ui_nomap2";
		tmp.set(-10000.0f,-10000.0f,10000.0f,10000.0f);
	}
	m_texture				= tex;
	m_shader_name			= sh_name;
	
	if(!Heading())
	{
		tmp.x					*= CHudPdaAnimator::GetPDAScreen_kx();
		tmp.z					*= CHudPdaAnimator::GetPDAScreen_kx();
	}

	m_BoundRect_.set		(tmp.x, tmp.y, tmp.z, tmp.w);

	Fvector2 sz;
	m_BoundRect_.getsize	(sz);
	CUIStatic::SetWndSize	(sz);
	CUIStatic::SetWndPos	(Fvector2().set(0,0));
	CUIStatic::InitTextureEx(m_texture.c_str(), m_shader_name.c_str());
	if (!GetShader() || !GetShader()->inited())
	{
		Msg("! [UIMap] Failed to initialize map shader '%s' for level '%s'. Texture='%s', config='%s', section=[%s]",
			sh_name, *name, tex, pLtx.fname(), *sect_name);
	}
	
	SetStretchTexture		(true);
}

void rotation_(float x, float y, const float angle, float& x_, float& y_, float kx)
{
	float _sc 		= std::cos(angle);
	float _sn 		= std::sin(angle);
	x_				= x*_sc+y*_sn;
	y_				= y*_sc-x*_sn;
	x_				*= kx;
}

Fvector2 CUICustomMap::ConvertLocalToReal(const Fvector2& src, Frect const& bound_rect)
{
	const float ScaleX = GetWidth() / bound_rect.width();
	const float ScaleY = GetHeight() / bound_rect.height();
	Fvector2 res;
	res.x = bound_rect.lt.x + src.x / ScaleX;
	res.y = bound_rect.rb.y - src.y / ScaleY;

	return res;
}

Fvector2 CUICustomMap::ConvertRealToLocal  (const Fvector2& src, bool for_drawing)// meters->pixels (relatively own left-top pos)
{
	Fvector2 res;
	if( !Heading() )
	{
		Frect bound_rect	= BoundRect();
		bound_rect.x1		/= CHudPdaAnimator::GetPDAScreen_kx();
		bound_rect.x2		/= CHudPdaAnimator::GetPDAScreen_kx();
		res					= ConvertRealToLocalNoTransform(src, bound_rect);
	}else
	{
		Fvector2 heading_pivot = GetStaticItem()->GetHeadingPivot();
	
		res						= ConvertRealToLocalNoTransform(src, BoundRect());
		res.sub					(heading_pivot);
		rotation_				(res.x, res.y, GetHeading(), res.x, res.y, for_drawing?UI().get_current_kx():1.0f);
		
		res.add					(heading_pivot);
	};
	return res;
}

Fvector2 CUICustomMap::ConvertRealToLocalNoTransform  (const Fvector2& src, Frect const& bound_rect)// meters->pixels (relatively own left-top pos)
{
	Fvector2 res;
	// Match the texture stretch independently on both axes. The supplied bounds
	// already account for the PDA aspect correction when the map is not rotating.
	const float ScaleX = GetWidth() / bound_rect.width();
	const float ScaleY = GetHeight() / bound_rect.height();
	res.x = (src.x - bound_rect.lt.x) * ScaleX;
	res.y = (bound_rect.rb.y - src.y) * ScaleY;

	return res;
}

//position and heading for drawing pointer to src pos
bool CUICustomMap::GetPointerTo(const Fvector2& src, float item_radius, Fvector2& pos, float& heading)
{
	Frect		clip_rect_abs			= WorkingArea(); //absolute rect coords
	Frect		map_rect_abs;
	GetAbsoluteRect(map_rect_abs);

	Frect		rect;
	bool res = rect.intersection(clip_rect_abs, map_rect_abs);
	if(!res) return false;
	
	rect = clip_rect_abs;
	rect.sub(map_rect_abs.lt.x,map_rect_abs.lt.y);

	Fbox2 f_clip_rect_local;
	f_clip_rect_local.set(rect.x1, rect.y1, rect.x2, rect.y2 );

	Fvector2 f_center;
	f_clip_rect_local.getcenter(f_center);

	Fvector2 f_dir, f_src;

	f_src.set(src.x, src.y );
	f_dir.sub(f_center, f_src );
	f_dir.normalize_safe();
	Fvector2 f_intersect_point;
	res = f_clip_rect_local.Pick2(f_src,f_dir,f_intersect_point);
	if(!res)
		return false;


	heading = -f_dir.getH();

	f_intersect_point.mad(f_intersect_point,f_dir,item_radius );

	pos.set( iFloor(f_intersect_point.x), iFloor(f_intersect_point.y) );
	return true;
}


void CUICustomMap::FitToWidth(float width)
{
	float k			= m_BoundRect_.width()/m_BoundRect_.height();
	float w			= width;
	float h			= width/k;
	SetWndRect		(Frect().set(0.0f,0.0f,w,h));
}

void CUICustomMap::FitToHeight(float height)
{
	float k			= m_BoundRect_.width()/m_BoundRect_.height();
	float h			= height;
	float w			= k*height;

	SetWndRect		(Frect().set(0.0f,0.0f,w,h));
}


void CUICustomMap::OptimalFit(const Frect& r)
{
	if ((BoundRect().height()/r.height())<(BoundRect().width()/r.width()))
		FitToHeight	(r.height());
	else
		FitToWidth	(r.width());
}

// try to positioning clipRect center to vNewPoint
void CUICustomMap::SetActivePoint(const Fvector &vNewPoint)
{
	const Frect& Bound = BoundRect();
	if (Bound.width() <= 0.0f || Bound.height() <= 0.0f || !_valid(vNewPoint.x) || !_valid(vNewPoint.z))
	{
		return;
	}

	Fvector2 Position;
	Position.set(clampr(vNewPoint.x, Bound.x1, Bound.x2), clampr(vNewPoint.z, Bound.y1, Bound.y2));

	Fvector2	pos_on_map		= ConvertRealToLocalNoTransform(Position, Bound);
	Frect		map_abs_rect;
	GetAbsoluteRect(map_abs_rect);
	Fvector2	pos_abs;

	pos_abs.set(map_abs_rect.lt);
	pos_abs.add(pos_on_map);

	Fvector2					clip_center;
	WorkingArea().getcenter		(clip_center);
	clip_center.sub				(pos_abs);
	MoveWndDelta				(clip_center);
	SetHeadingPivot				(pos_on_map, Fvector2().set(0,0), false);
}

bool CUICustomMap::IsRectVisible(Frect r)
{
	Fvector2 pos;
	GetAbsolutePos(pos);
	r.add(pos.x,pos.y);

	return !!WorkingArea().intersected(r);
}

bool CUICustomMap::NeedShowPointer(Frect r)
{
	Frect map_visible_rect = WorkingArea();
	map_visible_rect.shrink(5,5);
	Fvector2 pos;
	GetAbsolutePos(pos);
	r.add(pos.x,pos.y);

	return !map_visible_rect.intersected(r);
}

void	CUICustomMap::SendMessage			(CUIWindow* pWnd, s16 msg, void* pData)
{
	CUIWndCallback::OnEvent(pWnd, msg, pData);
}

bool CUIGlobalMap::OnMouseAction	(float x, float y, EUIMessages mouse_action)
{
	if(inherited::OnMouseAction(x,y,mouse_action)) return true;
	if(mouse_action==WINDOW_MOUSE_MOVE && (!pInput->LeftMouseButtonPressed()))
	{
		if( MapWnd() )
		{
			MapWnd()->Hint	(MapName());
			return			true;
		}
	}
	return false;
}


CUIGlobalMap::CUIGlobalMap(CUIMapWnd*	pMapWnd)
{
	m_mapWnd				= pMapWnd;
	m_minZoom				= 1.f;
	Show					(false);
}



CUIGlobalMap::~CUIGlobalMap()
{}

void CUIGlobalMap::Initialize()
{
	Init_internal("global_map", *pGameIni, "global_map", "hud\\default");
}

void CUIGlobalMap::Init_internal(const shared_str& name, CInifile& pLtx, const shared_str& sect_name, const char* sh_name)
{
	inherited::Init_internal(name, pLtx, sect_name, sh_name);
//	Fvector2 size = CUIStatic::GetWndSize();
	SetMaxZoom				(pLtx.r_float(m_name,"max_zoom"));
}

void CUIGlobalMap::Update()
{
	xrCriticalSectionGuard guard(csUi);
	for(WINDOW_LIST_it it = m_ChildWndList.begin(); m_ChildWndList.end()!=it; ++it){
		CUICustomMap* m = smart_cast<CUICustomMap*>(*it);
		if (!m)					continue;
		m->DetachAll			();
	}
	inherited::Update();
}


void CUIGlobalMap::ClipByVisRect()
{
	Frect r					= GetWndRect();
	Frect clip				= WorkingArea();
	if (r.x2<clip.width())	r.x1 += clip.width()-r.x2;
	if (r.y2<clip.height())	r.y1 += clip.height()-r.y2;
	if (r.x1>0.0f)			r.x1 = 0.0f;
	if (r.y1>0.0f)			r.y1 = 0.0f;
	SetWndPos				(r.lt);
}

Fvector2 CUIGlobalMap::ConvertRealToLocal(const Fvector2& src, bool for_drawing)// pixels->pixels (relatively own left-top pos)
{
	Fvector2 res;
	res.x = (src.x-BoundRect().lt.x) * GetCurrentZoom().x;
	res.y = (src.y-BoundRect().lt.y) * GetCurrentZoom().x;
	return res;
}

void CUIGlobalMap::MoveWndDelta(const Fvector2& d)
{
	inherited::MoveWndDelta	(d);
	ClipByVisRect			();
	m_mapWnd->UpdateScroll	();
}

float CUIGlobalMap::CalcOpenRect(const Fvector2& center_point, Frect& map_desired_rect, float tgt_zoom)
{
    Fvector2                    new_center_pt;
	// calculate desired rect in new zoom
	map_desired_rect.set		(0.0f, 0.0f, BoundRect().width()*tgt_zoom, BoundRect().height()*tgt_zoom);
	
	// calculate center point in new zoom (center_point is in identity global map space)
    new_center_pt.set           (center_point.x*tgt_zoom, center_point.y*tgt_zoom);
	// get vis width & height
	Frect vis_abs_rect			= m_mapWnd->ActiveMapRect();
	float vis_w					= vis_abs_rect.width();
	float vis_h					= vis_abs_rect.height();
	// calculate center delta from vis rect
	Fvector2 delta_pos;
	delta_pos.set				(new_center_pt.x-vis_w*0.5f, new_center_pt.y-vis_h*0.5f);
	
	// correct desired rect
	map_desired_rect.sub		(delta_pos.x, delta_pos.y);
	// clamp pos by vis rect
	const Frect& r				= map_desired_rect;
	Fvector2 np					= r.lt;
	if (r.x2<vis_w)	np.x		+= vis_w-r.x2;
	if (r.y2<vis_h)	np.y		+= vis_h-r.y2;
	if (r.x1>0.0f)	np.x		= 0.0f;
	if (r.y1>0.0f)	np.y		= 0.0f;
	np.sub						(r.lt);
	map_desired_rect.add		(np.x,np.y);
	// calculate max way dist
	float dist					= 0.f;

	Frect s_rect,t_rect;
	s_rect.div					(GetWndRect(), GetCurrentZoom().x, GetCurrentZoom().x);
	t_rect.div					(map_desired_rect, tgt_zoom, tgt_zoom);

	Fvector2 cpS,cpT;
	s_rect.getcenter			(cpS);
	t_rect.getcenter			(cpT);

	dist						= cpS.distance_to(cpT);

	return dist;
}

CUILevelMap::CUILevelMap(CUIMapWnd* p)
{
	SpotScaling			= eScalingDefault;
	m_mapWnd			= p;
	Show				(false);
}

CUILevelMap::~CUILevelMap()
{}

void CUILevelMap::Draw()
{
	if(MapWnd())
	{
		float gmz			= MapWnd()->GlobalMap()->GetCurrentZoom().x;
		xrCriticalSectionGuard guard(csUi);
		for(WINDOW_LIST_it it = m_ChildWndList.begin(); m_ChildWndList.end() != it; ++it)
		{
			CMapSpot* sp			= smart_cast<CMapSpot*>((*it));
			if(sp)
			{
				if(sp->m_bScale)
				{
					Fvector2 sz			= sp->m_originSize;
					if (SpotScaling == eScalingDefault)
					{
						float k				= gmz;

						if(gmz>sp->m_scale_bounds.y)
						k				= sp->m_scale_bounds.y;
						else
						if(gmz<sp->m_scale_bounds.x)
							k = sp->m_scale_bounds.x;

						sz.mul				(k);
						sp->SetWndSize		(sz);
					}
					else if (SpotScaling == eScalingCS)
					{
						if (gmz > sp->m_scale_bounds.x && gmz < sp->m_scale_bounds.y)
						{
							float k = (gmz - sp->m_scale_bounds.x) / (sp->m_scale_bounds.y - sp->m_scale_bounds.x);
							sz.mul(k);
							sp->SetWndSize(sz);
						}
						else if (gmz > sp->m_scale_bounds.y)
						{
							sp->SetWndSize(sz);
						}
					}
					else
					{
						sz.mul(gmz);
						sp->SetWndSize(sz);
					}
				}
				else if(SpotScaling == eScalingDefault && sp->m_scale_bounds.x > 0.0f)
					sp->SetVisible		(sp->m_scale_bounds.x<gmz);
			}

		}
	}
	inherited::Draw();
}

void CUILevelMap::Init_internal	(const shared_str& name, CInifile& pLtx, const shared_str& sect_name, const char* sh_name)
{
	inherited::Init_internal(name, pLtx, sect_name, sh_name);
	Fvector4 tmp			= pGameIni->r_fvector4(MapName(),"global_rect");

	tmp.x					*= CHudPdaAnimator::GetPDAScreen_kx();
	tmp.z					*= CHudPdaAnimator::GetPDAScreen_kx();
	m_GlobalRect.set		(tmp.x, tmp.y, tmp.z, tmp.w);

	if (EngineExternal().ClearSkyMode())
		SpotScaling = eScalingCS;
	else if (EngineExternal().ShadowOfChernobylMode())
		SpotScaling = eScalingSoC;
}



void CUILevelMap::UpdateSpots()
{
	DetachAll			();

//.	if( fsimilar(MapWnd()->GlobalMap()->GetCurrentZoom(),MapWnd()->GlobalMap()->GetMinZoom(),EPS_L ) ) return;
	
	Frect				_r;
	GetAbsoluteRect		(_r);

	if( false==MapWnd()->ActiveMapRect().intersected(_r)) return;

	Locations& ls		= Level().MapManager().Locations();
	Locations_it it		= ls.begin();
	Locations_it it_e	= ls.end();

	for(u32 idx=0; it!=it_e;++it,++idx)
	{
		if( (*it).actual && MapName() == (*it).location->GetLevelName() )
		{
			(*it).location->UpdateLevelMap(this);
		}
	}
}

Frect CUILevelMap::CalcWndRectOnGlobal	()
{
	Frect res;
	CUIGlobalMap* globalMap			= MapWnd()->GlobalMap();

	res.lt							= globalMap->ConvertRealToLocal(GlobalRect().lt, false);
	res.rb							= globalMap->ConvertRealToLocal(GlobalRect().rb, false);
	res.add							(globalMap->GetWndPos().x, globalMap->GetWndPos().y);

	return res;
}

void CUILevelMap::Show( bool status )
{
	inherited::Show( status );
}

void CUILevelMap::Update()
{
	CUIGlobalMap*	w				= MapWnd()->GlobalMap();
	Frect			rect;
	Fvector2		tmp;

	tmp								= w->ConvertRealToLocal(GlobalRect().lt, false);
	rect.lt							= tmp;
	tmp								= w->ConvertRealToLocal(GlobalRect().rb, false);
	rect.rb							= tmp;

	SetWndRect						(rect);

	inherited::Update				();

	if (m_bCursorOverWindow && MapWnd()->m_zoom_state == CUIMapWnd::zoom_idle)
	{
		VERIFY(m_dwFocusReceiveTime>=0);
		if( Device.dwTimeContinual > (m_dwFocusReceiveTime + 500) )
		{
			if(fsimilar(MapWnd()->GlobalMap()->GetCurrentZoom().x, MapWnd()->GlobalMap()->GetMinZoom(),EPS_L ))
				MapWnd()->ShowHintStr(this, MapName().c_str());
			else
				MapWnd()->HideHint(this);
		}
	}
}

bool CUILevelMap::OnMouseAction(float x, float y, EUIMessages mouse_action)
{
	if (inherited::OnMouseAction(x,y,mouse_action))	return true;
	if (MapWnd()->GlobalMap()->Locked())		return true;

	if (MapWnd()->IsPersonalSpotPlacement())
	{
		if (MapWnd()->IsPersonalSpotRmbMode())
		{
			if (mouse_action == WINDOW_RBUTTON_UP)
			{
				Fvector RealPosition;
				if (MapWnd()->ConvertCursorPosToMap(&RealPosition, this))
				{
					CMapLocation* under = MapWnd()->UnderSpot(RealPosition, this);
					if (under == nullptr)
					{
						MapWnd()->CreateSpotWindow(RealPosition, MapName());
					}
					MapWnd()->SetPersonalSpotPlacement(false);
					return true;
				}
			}
			else if (mouse_action == WINDOW_LBUTTON_DB_CLICK)
			{
				MapWnd()->SetPersonalSpotPlacement(false);
				return true;
			}
		}
		else if (mouse_action == WINDOW_LBUTTON_UP)
		{
			Fvector RealPosition;
			if (MapWnd()->ConvertCursorPosToMap(&RealPosition, this))
			{
				CMapLocation* under = MapWnd()->UnderSpot(RealPosition, this);
				if (under == nullptr)
				{
					MapWnd()->CreateSpotWindow(RealPosition, MapName());
				}
				MapWnd()->SetPersonalSpotPlacement(false);
				return true;
			}
		}
		else if (mouse_action == WINDOW_LBUTTON_DB_CLICK)
		{
			MapWnd()->SetPersonalSpotPlacement(false);
			return false;
		}
	}

	if (!MapWnd()->IsPersonalSpotRmbMode() && mouse_action == WINDOW_LBUTTON_DB_CLICK)
	{
		Fvector RealPosition;

		if (MapWnd()->ConvertCursorPosToMap(&RealPosition, this))
		{
			CMapLocation* _mapLoc = MapWnd()->UnderSpot(RealPosition, this);

			if (_mapLoc == nullptr)
			{
				MapWnd()->CreateSpotWindow(RealPosition, MapName());
				return true;
			}
			else if (_mapLoc->IsUserDefined())
			{
				Level().MapManager().RemoveMapLocation(_mapLoc);
				return true;
			}
		}
	}

	if(mouse_action==WINDOW_MOUSE_MOVE && (!pInput->LeftMouseButtonPressed()) )
	{
		if( MapWnd() )
		{
			MapWnd()->Hint	(MapName());
			return			true;
		}
	}
	return false;
}

void CUILevelMap::SendMessage(CUIWindow* pWnd, s16 msg, void* pData)
{
	inherited::SendMessage(pWnd, msg, pData);

	if(msg==MAP_SHOW_HINT)
	{
		CMapSpot* sp			= smart_cast<CMapSpot*>(pWnd);
		VERIFY					(sp);
		if ( sp )
		{
			MapWnd()->ShowHintSpot( sp );
		}
	}else
	if(msg==MAP_HIDE_HINT)
	{
		MapWnd()->HideHint	(pWnd);
	}else
	if(msg==MAP_SELECT_SPOT)
		MapWnd()->SpotSelected	(pWnd);
}

void CUILevelMap::OnFocusLost()
{
	inherited::OnFocusLost		();
	MapWnd()->HideHint			(this);
}

CUIMiniMap::CUIMiniMap()
{
	SetRounded(true);
}

CUIMiniMap::~CUIMiniMap()
{}

void CUIMiniMap::Init_internal(const shared_str& name, CInifile& pLtx, const shared_str& sect_name, const char* sh_name)
{
	inherited::Init_internal	(name, pLtx, sect_name, sh_name);
}

void CUIMiniMap::UpdateSpots()
{
	DetachAll					();
	Locations& ls = Level().MapManager().Locations();
	for(Locations_it it=ls.begin(); it!=ls.end(); ++it)
		(*it).location->UpdateMiniMap(this);
}

void  CUIMiniMap::Draw()
{
	if (!IsRounded() || !GetShader() || !GetShader()->inited())
	{
		inherited::Draw();
		return;
	}

	u32	segments_count			= 20;

	UIRender->SetShader			(*m_UIStaticItem.GetShader());
	UIRender->StartPrimitive	(segments_count*3, IUIRender::ptTriList, UI().m_currentPointType);

	u32 color					= m_UIStaticItem.GetTextureColor();
	float angle					= GetHeading();



	float kx =	UI().get_current_kx();

	// clip poly
	sPoly2D					S;
	S.resize				(segments_count);
	float segment_ang		= PI_MUL_2/segments_count;
	float pt_radius			= WorkingArea().width()/2.0f;
	Fvector2				center;
	WorkingArea().getcenter	(center);

	float tt_radius			= pt_radius/GetWidth();
	float k_tt_height		= GetWidth()/GetHeight();
							
	Fvector2 tt_offset;
	tt_offset.set			(m_UIStaticItem.vHeadingPivot);
	tt_offset.x				/= GetWidth();
	tt_offset.y				/= GetHeight();
	
	Fvector2				m_scale_;	
	m_scale_.set			( float(Device.TargetWidth)/UI_BASE_WIDTH, float(Device.TargetHeight)/UI_BASE_HEIGHT );
	
	for(u32 idx=0; idx<segments_count;++idx)
	{
		float cosPT			= std::cos(segment_ang*idx + angle);
		float sinPT			= std::sin(segment_ang*idx + angle);

		float cosTX			= std::cos(segment_ang*idx);
		float sinTX			= std::sin(segment_ang*idx);

		S[idx].pt.set		(pt_radius*cosPT*kx,		-pt_radius*sinPT);
		S[idx].uv.set		(tt_radius*cosTX,			-tt_radius*sinTX*k_tt_height);
		S[idx].uv.add		(tt_offset);
		S[idx].pt.add		(center);

		S[idx].pt.x			*= m_scale_.x;
		S[idx].pt.y			*= m_scale_.y;
	}

	for (u32 idx=0; idx<segments_count-2; ++idx)
	{
		UIRender->PushPoint(S[0+0].pt.x,	S[0+0].pt.y,	0, color, S[0+0].uv.x,		S[0+0].uv.y);
		UIRender->PushPoint(S[idx+2].pt.x,	S[idx+2].pt.y,	0, color, S[idx+2].uv.x,	S[idx+2].uv.y);
		UIRender->PushPoint(S[idx+1].pt.x,	S[idx+1].pt.y,	0, color, S[idx+1].uv.x,	S[idx+1].uv.y);
	}

	UIRender->FlushPrimitive	();


//------------
	CUIWindow::Draw(); //draw childs
}

bool CUIMiniMap::GetPointerTo(const Fvector2& src, float item_radius, Fvector2& pos, float& heading)
{
	if (!IsRounded())
	{
		return inherited::GetPointerTo(src, item_radius, pos, heading);
	}

	Fvector2 clip_center = GetStaticItem()->GetHeadingPivot();
	float map_radius	= WorkingArea().width()/2.0f;
	Fvector2			direction;

	direction.sub		(clip_center, src);
	heading				= -direction.getH();

	float kx			= UI().get_current_kx();
	float cosPT			= std::cos(heading);
	float sinPT			= std::sin(heading);
	pos.set				(-map_radius*sinPT*kx,		-map_radius*cosPT);
	pos.add				(clip_center);

	return				true;
}

bool CUIMiniMap::NeedShowPointer(Frect r)
{
	if (!IsRounded())
	{
		return inherited::NeedShowPointer(r);
	}
	Fvector2 clip_center = GetStaticItem()->GetHeadingPivot();

	Fvector2			spot_pos;
	r.getcenter			(spot_pos);
	float dist			=clip_center.distance_to(spot_pos);
	float spot_radius	= r.width() / 2.0f;
	return				(dist+spot_radius > WorkingArea().width()/2.0f);
}

bool CUIMiniMap::IsRectVisible(Frect r)
{
	if (!IsRounded())
	{
		return inherited::IsRectVisible(r);
	}
	Fvector2 clip_center	= GetStaticItem()->GetHeadingPivot();
	float vis_radius		= WorkingArea().width() / 2.0f;
	Fvector2				rect_center;
	r.getcenter				(rect_center);
	float spot_radius		= r.width() / 2.0f;
	return clip_center.distance_to(rect_center)+spot_radius < vis_radius; //assume that all minimap spots are circular
}
