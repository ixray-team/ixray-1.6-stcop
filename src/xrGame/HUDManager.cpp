#include "StdAfx.h"
#include "HUDManager.h"
#include "HUDTarget.h"
#include "map_manager.h"
#include "Actor.h"
#include "../xrEngine/IGame_Level.h"
#include "../xrEngine/xr_input.h"
#include "GamePersistent.h"
#include "MainMenu.h"
#include "Grenade.h"
#include "Spectator.h"
#include "Vehicles/Car/Car.h"
#include "UIGameCustom.h"
#include "../../xrUI/UICursor.h"
#include "../xrEngine/string_table.h"
#include "game_cl_base.h"
#include "../xrScripts/script_engine.h"
#ifdef	DEBUG
#include "PHDebug.h"
#endif
#include "../../xrUI/UIFontDefines.h"
#include "../../xrUI/UIHelper.h"
#include "Cutscenes/CutsceneManager.h"
#include "ImUtils/ImUtils.h"

extern CUIGameCustom* CurrentGameUI() { return g_hud ? ((CHUDManager*)g_hud)->GetGameUI() : nullptr; }

//--------------------------------------------------------------------
bool CHUDManager::ReadyForFrame() const
{
	return b_online && g_pGameLevel != nullptr && g_pGameLevel->bReady &&
		(PrimaryContext ? !g_pGameLevel->IsParallel() : g_pGameLevel == OwnerLevel);
}

CHUDManager::CHUDManager() : pUIGame(nullptr), m_pHUDTarget(new CHUDTarget()), b_online(false),
	OwnerLevel(g_pGameLevel), PrimaryContext(g_pGameLevel == nullptr || !g_pGameLevel->IsParallel())
{ 
}
//--------------------------------------------------------------------
CHUDManager::~CHUDManager()
{
	OnDisconnected();

	if(pUIGame)		
		pUIGame->UnLoad	();

	xr_delete		(pUIGame);
	xr_delete		(m_pHUDTarget);
}
#include "GametaskManager.h"
//--------------------------------------------------------------------
void CHUDManager::OnFrame()
{
	if(!ReadyForFrame())
		return;

	PROF_EVENT("CHUDManager::OnFrame");
	m_pHUDTarget->CursorOnFrame();

	if (Device.IsEditorMode())
	{
		OnFrameMT();
	}
}

xrCriticalSection ui_lock;
void CHUDManager::OnFrameMT()
{
	if(!ReadyForFrame())
		return;
	PROF_EVENT("CHUDManager::OnFrameMT");

	CCutsceneManager::GetInstance().Update();

	xrCriticalSectionGuard guard(&ui_lock);
	xrCriticalSectionGuard mapGuard(Level().MapManager().UpdateCS);
	if (Device.dwPrecacheFrame == 0 && g_ai_space != nullptr && ai().get_alife() != nullptr)
		Level().GameTaskManager()->UpdateTasks();

	if (pUIGame) 
		pUIGame->OnFrame();
}
//--------------------------------------------------------------------

ENGINE_API extern float psHUD_FOV;

void CHUDManager::Render_First()
{
	if (!ReadyForFrame())
		return;
	if (!psHUD_Flags.is(HUD_WEAPON|HUD_WEAPON_RT|HUD_WEAPON_RT2|HUD_DRAW_RT2))
	{
		return;
	}

	if (pUIGame == nullptr)
	{
		return;
	}

	CObject* O = g_pGameLevel->CurrentViewEntity();
	if (O == nullptr)
	{
		return;
	}

	CActor* A = O->cast_actor();
	if (A == nullptr)
	{
		return;
	}

	if (!A->HUDview())
	{
		return;
	}

	// only shadow 
	::Render->set_Invisible			(true);
	::Render->set_Object			(O->H_Root());
	O->renderable_Render			();
	::Render->set_Invisible			(false);
}

bool need_render_hud()
{
	CObject* O = g_pGameLevel != nullptr ? g_pGameLevel->CurrentViewEntity() : nullptr;
	if (O == nullptr)
		return false;

	if (CActor* A = O->cast_actor())
	{
		if (!A->HUDview() || !A->g_Alive())
		{
			return false;
		}
	}

	if (O->cast_car() || O->cast_spectator())
	{
		return false;
	}

	return true;
}

void CHUDManager::Render_Last()
{
	if (!ReadyForFrame())
		return;
	CinemaFilmMaker_Render();

	CObject* O = g_pGameLevel->CurrentViewEntity();
	if (!O)
	{
		return;
	}
	::Render->set_Object(O->H_Root());
	CCutsceneManager::GetInstance().Render();

	if (!psHUD_Flags.is(HUD_WEAPON|HUD_WEAPON_RT|HUD_WEAPON_RT2|HUD_DRAW_RT2))return;
	// A HUD-less parallel session still renders its hands through g_player_hud;
	// when a game UI exists it belongs to this level, not the primary session.
	if (0==pUIGame && !(g_pGameLevel && g_pGameLevel->IsParallel()))	return;

	if(!need_render_hud())			return;

	// hud itself
	::Render->set_HUD				(true);
	::Render->set_Object			(O->H_Root());
	O->OnHUDDraw					(this);
	::Render->set_HUD				(false);
}

#include "player_hud.h"
bool   CHUDManager::RenderActiveItemUIQuery()
{
	if (!ReadyForFrame())
		return false;
	if (!psHUD_Flags.is(HUD_DRAW_RT2))	
		return false;

	if (!psHUD_Flags.is(HUD_WEAPON|HUD_WEAPON_RT|HUD_WEAPON_RT2))return false;

	if(!need_render_hud())			return false;

	return (g_player_hud && g_player_hud->render_item_ui_query() );
}

void   CHUDManager::RenderActiveItemUI()
{
	if (!ReadyForFrame())
		return;
	if (!psHUD_Flags.is(HUD_DRAW_RT2))	
		return;

	if (!g_player_hud)
		return;

	g_player_hud->render_item_ui		();
}

bool   CHUDManager::RenderWorldItemUIQuery()
{
	// A detector mounted in a car has a world-space panel. It is drawn by the
	// renderer with the normal camera, not by the camera-relative HUD pass.
	if (!ReadyForFrame())
		return false;
	if (!psHUD_Flags.is(HUD_DRAW_RT2))
		return false;
	if (!psHUD_Flags.is(HUD_WEAPON|HUD_WEAPON_RT|HUD_WEAPON_RT2))
		return false;

	return g_player_hud && g_player_hud->CarDetectorUiQuery();
}

void   CHUDManager::RenderWorldItemUI()
{
	if (g_player_hud)
	{
		g_player_hud->RenderCarDetectorUi();
	}
}

extern ENGINE_API bool bShowPauseString;
//отрисовка элементов интерфейса
void  CHUDManager::RenderUI()
{
	if (!psHUD_Flags.is(HUD_DRAW_RT2))	
		return;

	if(!ReadyForFrame())					return;
	PROF_EVENT("CHUDManager::RenderUI");
	if (true /*|| psHUD_Flags.is(HUD_DRAW | HUD_DRAW_RT)*/)
	{
		HitMarker.Render			();
		if(pUIGame)
		{
			xrCriticalSectionGuard guard(&ui_lock);
			pUIGame->Render();
		}

		m_pHUDTarget->Render();
	}

	if( Device.Paused() && bShowPauseString)
	{
		if (m_pPauseStatic)
		{
			m_pPauseStatic->Draw();
		}
		else
		{
			CGameFont* pFont = UI().Font().GetFont(GRAFFITI50_FONT_NAME);
			pFont->SetColor(0x80FF0000);
			const char* _str = g_pStringTable->translate("st_game_paused").c_str();

			Fvector2 _pos;
			_pos.set(UI_BASE_WIDTH / 2.0f, UI_BASE_HEIGHT / 2.0f);
			UI().ClientToScreenScaled(_pos);
			pFont->SetAligment(CGameFont::alCenter);
			pFont->Out(_pos.x, _pos.y, _str);
			pFont->OnRender();
		}
	}
	UI().RenderFont();
}

void CHUDManager::OnEvent(EVENT E, u64 P1, u64 P2)
{
}

collide::rq_result&	CHUDManager::GetCurrentRayQuery	() 
{
	return m_pHUDTarget->GetRQ();
}

float CHUDManager::GetWeaponAimRange() const
{
	return m_pHUDTarget->GetWeaponAimRange();
}

#if defined(IXRAY_UNIT_TEST)
u32 CHUDManager::TestTextTarget() const
{
	return m_pHUDTarget->TestTextTarget;
}
#endif

void CHUDManager::SetCrosshairDisp	(float dispf, float disps)
{	
	m_pHUDTarget->GetHUDCrosshair().SetDispersion(psHUD_Flags.test(HUD_CROSSHAIR_DYNAMIC) ? dispf : disps);
}

#ifdef DEBUG
void CHUDManager::SetFirstBulletCrosshairDisp(float fbdispf)
{
	m_pHUDTarget->GetHUDCrosshair().SetFirstBulletDispertion(fbdispf);
}
#endif

void  CHUDManager::ShowCrosshair(bool show)
{
	m_pHUDTarget->ShowCrosshair	(show);
}

void CHUDManager::HitMarked( int idx, float power, const Fvector& dir )
{
	HitMarker.Hit			(dir);
	clamp					(power,0.0f,1.0f);
}

bool CHUDManager::AddGrenade_ForMark( CGrenade* grn )
{
	return HitMarker.AddGrenade_ForMark( grn );
}

void CHUDManager::Update_GrenadeView( Fvector& pos_actor )
{
	HitMarker.Update_GrenadeView( pos_actor );
}

void CHUDManager::SetHitmarkType( const char* tex_name )
{
	HitMarker.InitShader( tex_name );
}

void CHUDManager::SetGrenadeMarkType( const char* tex_name )
{
	HitMarker.InitShader_Grenade( tex_name );
}

// ------------------------------------------------------------------------------------

#include "ui/UIMainIngameWnd.h"
extern CUIXml*			pWpnScopeXml;

void CHUDManager::Load()
{
	if (!pUIGame)
	{
		pUIGame				= Game().createGameUI();
	} else
	{
		pUIGame->SetClGame	(&Game());
	}
	g_pGameCustom = pUIGame;
	InitializePauseStatic();
}

void CHUDManager::InitializePauseStatic()
{
	CUIXml xml;
	if (xml.Load(CONFIG_PATH, UI_PATH, "backend\\pause.xml"))
	{
		m_pPauseStatic = UIHelper::CreateStatic(xml, "pause_static", nullptr);
	}
}

void CHUDManager::OnScreenResolutionChanged()
{
	pUIGame->HideShownDialogs			();
	xr_delete							(m_pPauseStatic);
	InitializePauseStatic				();

	xr_delete							(pWpnScopeXml);

	pUIGame->UnLoad						();
	pUIGame->Load						();

	pUIGame->OnConnected				();

	if (pUIGame)
		Game().OnScreenResolutionChanged();
}

void CHUDManager::OnDisconnected()
{
	b_online				= false;
}

void CHUDManager::OnConnected()
{
	if(b_online)			return;
	b_online				= true;
}

void CHUDManager::net_Relcase( CObject* obj )
{
	HitMarker.net_Relcase		( obj );
	
	VERIFY						( m_pHUDTarget );
	m_pHUDTarget->net_Relcase	( obj );
#ifdef	DEBUG
	DBG_PH_NetRelcase( obj );
#endif
}