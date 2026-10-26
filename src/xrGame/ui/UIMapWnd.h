#pragma once

#include "../../xrUI/Widgets/UIWindow.h"
#include "../../xrUI/Widgets/UIWndCallback.h"
class CPdaUiSounds;


class CUICustomMap;
class CUIGlobalMap;
class CUIFrameWindow;
class CUIScrollBar;
class CUIFrameLineWnd;
class CUITabControl;
class CUIStatic;
class CUI3tButton;
class CUILevelMap;
class CUIMapLocationHint;
class CMapLocation;
class CMapSpot;
class CGameTask;
class CUIXml;
class UIHint;
class CUIPdaSpot;
class CUIPropertiesBox;
class CUIGamepadLegend;
class UIMapZoomScale;
class CUIMapActorCompass;

using GameMaps = xr_map<shared_str, CUICustomMap*>;
using GameMapsPairIt = GameMaps::iterator;

class CUIMapWnd final : public CUIWindow, public CUIWndCallback
{
	typedef CUIWindow inherited;
private:
	bool						m_view_actor;
	Fvector2					m_prev_actor_pos;

private:
	bool m_isPropertyBoxClicked = false;
	const char* m_onPropertyBoxClicked = {};
	
	bool m_isPropertyBoxAddProperties = false;
	const char* m_onPropertyBoxAddProperties = {};

	float						m_map_move_step;
	bool						m_use_legacy_map;

	float						m_currentZoom;
	CUIGlobalMap*				m_GlobalMap;
	GameMaps					m_GameMaps;

	CUIFrameWindow* m_UIMainFrame = nullptr;
	bool						m_scroll_mode;
	CUIScrollBar* m_UIMainScrollV = nullptr;
	CUIScrollBar* m_UIMainScrollH = nullptr;
	CUIWindow* m_UILevelFrame = nullptr;
	CUIFrameLineWnd*			UIMainMapHeader;

	CUIMapLocationHint*			m_map_location_hint;
	CUIStatic*					m_text_hint;

	enum EBtnPos
	{
		btn_legend		= 0,
		btn_up			= 1,
		btn_zoom_more	= 2,
		btn_left		= 3,
		btn_actor		= 4,
		btn_right		= 5,
		btn_zoom_less	= 6,
		btn_down		= 7,
		btn_zoom_reset	= 8,
		max_btn_nav		= 9
	};
	CUI3tButton*				m_btn_nav[max_btn_nav];
	CUI3tButton*				m_btn_nav_task_focus = nullptr;
	CUIStatic*					m_btn_nav_parent = nullptr;
	CUIStatic*					m_controller_cursor = nullptr;
	// Optional XML: map_pattern_overlay (drawn above map; non-interactive).
	CUIStatic*					m_mapPatternOverlay = nullptr;
	UIMapZoomScale*				_zoomScale = nullptr;
	CUIMapActorCompass*			ActorCompass = nullptr;
	CPdaUiSounds*				m_pUiSounds = nullptr;
	u32							m_nav_timing;

	bool						m_personalSpotPlacement = false;
	bool						m_personalSpotRmbMode = false;

	void						UpdateNav				();
	void						RegisterNavButtonByName	(CUI3tButton* btn);
	void						InitPersonalSpotRmbMode	(CUIXml& xml, const char* buttonPath, CUI3tButton* btn);

	void 				OnBtnLegend_Push		(CUIWindow*, void*);
	void 				OnBtnUp_Push			(CUIWindow*, void*);
	void 				OnBtnZoomMore_Push		(CUIWindow*, void*);

	void 				OnBtnLeft_Push			(CUIWindow*, void*);
	void 				OnBtnActor_Push			(CUIWindow*, void*);
	void 				OnBtnRight_Push			(CUIWindow*, void*);

	void 				OnBtnZoomLess_Push		(CUIWindow*, void*);
	void 				OnBtnDown_Push			(CUIWindow*, void*);
	void 				OnBtnZoomReset_Push		(CUIWindow*, void*);
	void 				OnBtnPersonalSpot_Push	(CUIWindow*, void*);
	void 				OnBtnNavTaskFocus_Push	(CUIWindow*, void*);

private:
	void 				OnScrollV				(CUIWindow*, void*);
	void 				OnScrollH				(CUIWindow*, void*);
	
	void						OnToolNextMapClicked	(CUIWindow*, void*);
	void						OnToolPrevMapClicked	(CUIWindow*, void*);

	void						ResetActionPlanner		();
	void						UpdateControllerCursorStatic();

	CMapLocation* m_cur_location;
	CUIPropertiesBox* m_UIPropertiesBox = nullptr;

public:

	// qweasdd: from lost alpha
	bool						ConvertCursorPosToMap(Fvector*, CUILevelMap*);
	void						CreateSpotWindow(Fvector, shared_str);
	void						ShowSettingsWindow(ALife::_OBJECT_ID id, Fvector position, shared_str levelName);
	CMapLocation*				UnderSpot(Fvector RealPosition, CUILevelMap*);
	//-qweasdd

	bool						PlacePersonalSpotAtCursor();
	bool						PlacePersonalSpotAtActor();
	bool						RemovePersonalSpotAtCursor();
	bool						TogglePersonalSpotNavigation();
	bool						FocusPersonalSpot(bool Next);

private:
	CUILevelMap*				FindLevelMapUnderCursor(Fvector& RealPosition);
	ALife::_OBJECT_ID			LastFocusedPersonalSpotId = ALife::INVALID_OBJECT_ID;

public:

	void						ViewGlobalMap	();
	void						ViewActor		();
	void						ViewZoomIn		();
	void						ViewZoomOut		();

	void						MoveScrollV		( float dy );
	void						MoveScrollH		( float dx );
	void 						ActivatePropertiesBox(CUIWindow* w);

	virtual CUIWindow* ui_cast_window() override { return this; }

public:
	CUICustomMap*				m_tgtMap;
	Fvector2					m_tgtCenter;
	UIHint*						hint_wnd;
	CUIGamepadLegend*			m_gamepad_legend = nullptr;
	CUIPdaSpot*					m_UserSpotWnd;

	enum EMapZoomState : u8
	{
		zoom_initialize = 0,
		zoom_search_level_map = 1,
		zoom_restart = 2,
		zoom_update_fly = 3,
		zoom_idle = 4
	};
	EMapZoomState m_zoom_state = zoom_initialize;
	float m_zoom_end_moving_time = 0.0f;

protected:
	void						init_xml_nav			(CUIXml& xml, const char* start_from);
	void						ShowHint				(bool extra = false);
	void						Activated				();
	Fvector2					GetMapCursorAbsPos		();
	void						ConvertGlobalMapSpaceToAbsWndSpace(Fvector2& pos);
	void						UpdateMapToMapCursor	();

public:
								CUIMapWnd				();
	virtual ~CUIMapWnd				() override;

	virtual void				Init					(const char* xml_name, const char* start_from);
	virtual void				Show					(bool status) override;
	virtual void				Draw					() override;
	virtual void				Reset					() override;
	virtual void				Update					() override;
			void				DrawHint				();

		
			void				MoveMap					(Fvector2 const& pos_delta);
			void				MoveControllerCursor	(Fvector2 const& pos_delta);
			float				GetZoom					()	{return m_currentZoom;}
			void				SetZoom					(float value);
			bool				UpdateZoom				(bool b_zoom_in, bool b_use_dt = false);

			void				SetPersonalSpotPlacement	(bool isActive);
			bool				IsPersonalSpotPlacement	() const { return m_personalSpotPlacement; }
			bool				IsPersonalSpotRmbMode	() const { return m_personalSpotRmbMode; }
			void				UpdateNavTaskFocusVisibility(CGameTask* primaryTask);

			void				ShowHintStr				(CUIWindow* parent, const char* text);
			void				ShowHintSpot			(CMapSpot* spot);
			void				ShowHintTask			(CGameTask* task, CUIWindow* owner);

			void				SpotSelected			(CUIWindow* spot);

			void				HideHint				(CUIWindow* parent);
			void				HideCurHint				();
			void				Hint					(const shared_str& text);
			bool				ApplyMouseWheelZoom		(EUIMessages mouse_action);
			void				SetUiSounds				(CPdaUiSounds* uiSounds) { m_pUiSounds = uiSounds; }
	virtual bool				OnMouseAction					(float x, float y, EUIMessages mouse_action) override;
	virtual bool				OnKeyboardAction				(int dik, EUIMessages keyboard_action) override;
	virtual bool				OnKeyboardHold			(int dik) override;
	virtual bool				OnGamepadKeyAction		(int id, EUIMessages gamepad_action) override;
	virtual bool				OnGamepadKeyHold		(int id) override;
	virtual bool				OnGamepadStickAction	(int id, Fvector2 value, EUIMessages gamepad_action) override;

	virtual void				SendMessage				(CUIWindow* pWnd, s16 msg, void* pData = NULL) override;

	void						SetTargetMap			(CUICustomMap* m, bool bZoomIn = false);
	void						SetTargetMap			(CUICustomMap* m, const Fvector2& pos, bool bZoomIn = false);
	void						SetTargetMap			(const shared_str& name, const Fvector2& pos, bool bZoomIn = false);
	void						SetTargetMap			(const shared_str& name, bool bZoomIn = false);

	void						MapLocationRelcase				(CMapLocation* ml);

	Frect						ActiveMapRect			()		{Frect r; m_UILevelFrame->GetAbsoluteRect(r); return r;};
	bool						HidesActorSpot			() const;
	void						AddMapToRender			(CUICustomMap*);
	void						RemoveMapToRender		(CUICustomMap*);
	CUIGlobalMap*				GlobalMap				()		{return m_GlobalMap;};
	const GameMaps&				GameMaps				()		{return m_GameMaps;};	
	CUICustomMap*				GetMapByIdx				(u16 idx);
	u16							GetIdxByName			(const shared_str& map_name);
	void						UpdateScroll			();
	shared_str					cName					() const	{return "ui_map_wnd";};

protected:
	float m_target_zoom = 0.0f;
	Frect m_desired_map_rect;

	void ZoomUpdateLogic();
	void ZoomStart();
	bool ZoomTargetMapShown();
	void ZoomMoveMap();
};
