#include "StdAfx.h"
#include "pch_script.h"
#include "UIGameCustom.h"
#include "Level.h"
#include "GameTask.h"
#include "GametaskManager.h"
#include "UIHelperGame.h"
#include "../xrUI/Widgets/UIStatic.h"
#include "../xrUI/Widgets/UIDialogWnd.h"
#include "../xrUI/Widgets/UIGamepadLegend.h"
#include "object_broker.h"
#include "../xrEngine/string_table.h"
#include "UIRadialMenuWeapon.h"
#include "InventoryOwner.h"
#include "ui/UIActorMenu.h"
#include "ui/UIPdaWnd.h"
#include "ui/UIMainIngameWnd.h"
#include "ui/UIMessagesWindow.h"
#include "ui/UIHudStatesWnd.h"
#include "ui/UITalkWnd.h"
#include "Actor.h"
#include "Inventory.h"
#include "UIInventoryWnd.h"
#include "game_cl_base.h"
#include "UICarBodyWnd.h"
#include "UITradeWnd.h"
#include "../xrEngine/x_ray.h"
#include "ui/UICellItem.h"
#include "ui/UITalkDialogWnd.h"
#include "ui/UISleepWnd.h"
#include "ActorHelmet.h"
#include "UIUpgradeWnd.h"
#include "../inventory_upgrade_manager.h"

EGameIDs ParseStringToGameType(const char* str);

struct predicate_find_stat 
{
	const char*	m_id;
	predicate_find_stat(const char* id):m_id(id)	{}
	bool	operator() (SDrawStaticStruct* s) 
	{
		return ( s->m_name==m_id );
	}
};

CUIGameCustom::CUIGameCustom()
	: 
	m_msgs_xml(nullptr),		
	m_pgameCaptions(nullptr),
	m_ActorMenu(nullptr),
	m_InventoryMenu(nullptr),
	m_CarBodyMenu(nullptr),
	m_TradeMenu(nullptr),
	m_UpgradeMenu(nullptr),
	m_PdaMenu(nullptr),
	m_window(nullptr), 
	UIMainIngameWnd(nullptr), 
	m_pMessagesWnd(nullptr), 
	m_RadialMenuWeapon(nullptr),
	TalkMenu(nullptr)
{
	ShowGameIndicators		(true);
	ShowCrosshair			(true);

	g_pGameCustom = this;
}

bool g_b_ClearGameCaptions = false;

CUIGameCustom::~CUIGameCustom()
{
	delete_data(m_custom_statics);
	g_b_ClearGameCaptions	= false;
	delete_data(TalkMenu);
	g_pGameCustom = nullptr;
}

bool CUIGameCustom::HasShownDialogs()
{
	return GetActiveInventoryWindow() != nullptr || PdaMenu()->IsShown();
}

void CUIGameCustom::OnFrame()
{
	PROF_EVENT("CUIGameCustom::OnFrame");

	CDialogHolder::OnFrame();

	xrCriticalSectionGuard guard(ui_lock);

	{
		std::erase_if(m_custom_statics, [](SDrawStaticStruct* Static)
		{
			if (Static->IsActual())
			{
				return false;
			}

			delete_data(Static);
			return true;
		});

		for (SDrawStaticStruct* Static : m_custom_statics)
		{
			Static->Update();
		}

		if (g_b_ClearGameCaptions)
		{
			delete_data(m_custom_statics);
			g_b_ClearGameCaptions = false;
		}
	}
	m_window->Update();

	//update windows
	UIMainIngameWnd->Update();
	m_pMessagesWnd->Update();
}

void CUIGameCustom::Render()
{
	PROF_EVENT("CUIGameCustom::Render");
	// Single-player HUD can render between actor destruction and respawn on load.
	CActor* Player = IsGameTypeSingle() ? g_actor : Actor();
	if (Player && Player->GetNightVisionEffector())
	{
		Player->GetNightVisionEffector()->UpdateMask(*this);
	}
	else
	{
		RemoveCustomStatic("nv_tunnel");
	}
	GameCaptions()->Draw();
	
	{
		xrCriticalSectionGuard guard(ui_lock);
		for (auto& it : m_custom_statics)
		{
			if (it != nullptr)
			{
				it->Draw();
			}
		}
	}

	m_window->Draw();

	CEntity* pEntity = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_entity() : nullptr;
	if (pEntity != nullptr)
	{
		CActor* pActor = pEntity->cast_actor();
		if(pActor && pActor->g_Alive() && psHUD_Flags.is(HUD_WEAPON|HUD_WEAPON_RT|HUD_WEAPON_RT2))
		{
			u16 ISlot = pActor->inventory().FirstSlot();
			u16 ESlot = pActor->inventory().LastSlot();

			for( ; ISlot<=ESlot; ++ISlot)
			{
				PIItem itm			= pActor->inventory().ItemFromSlot(ISlot);
				if(itm && itm->render_item_ui_query())
					itm->render_item_ui();
			}
		}

		const static bool noHUDonMaster = EngineExternal()[EEngineExternalUI::DisableHudRenderingOnMaster];
		bool renderHUD = noHUDonMaster ? (g_SingleGameDifficulty != egdMaster || (pActor && pActor->GetHelmet() && !fis_zero(pActor->GetHelmet()->m_fShowNearestEnemiesDistance))) : true;

		if( GameIndicatorsShown() && psHUD_Flags.is(HUD_DRAW | HUD_DRAW_RT) && renderHUD )
			UIMainIngameWnd->Draw();
	}

	if (psHUD_Flags.is(HUD_DRAW))
		m_pMessagesWnd->Draw();

	DoRenderDialogs();
}

void CUIGameCustom::AddCustomMessage		(const char* id, float x, float y, float font_size, CGameFont *pFont, u16 alignment, u32 color/* const char* def_text*/ )
{
	GameCaptions()->addCustomMessage(id,x,y,font_size,pFont,(CGameFont::EAligment)alignment,color,"");
}

void CUIGameCustom::AddCustomMessage		(const char* id, float x, float y, float font_size, CGameFont *pFont, u16 alignment, u32 color, /*const char* def_text,*/ float flicker )
{
	AddCustomMessage(id,x,y,font_size, pFont, alignment, color);
	GameCaptions()->customizeMessage(id, CUITextBanner::tbsFlicker)->fPeriod = flicker;
}

void CUIGameCustom::CustomMessageOut(const char* id, const char* msg, u32 color)
{
	GameCaptions()->setCaption(id,msg,color,true);
}

void CUIGameCustom::RemoveCustomMessage		(const char* id)
{
	GameCaptions()->removeCustomMessage(id);
}

SDrawStaticStruct* CUIGameCustom::AddCustomStatic(const char* id, bool bSingleInstance, float ttlDefault)
{
	xrCriticalSectionGuard guard(ui_lock);

	if(bSingleInstance)
	{
		st_vec::iterator it = std::find_if(m_custom_statics.begin(),m_custom_statics.end(), predicate_find_stat(id) );
		if(it!=m_custom_statics.end())
			return (*it);
	}
	
	CUIXmlInit xml_init;
	m_custom_statics.push_back		( new SDrawStaticStruct() );
	SDrawStaticStruct* sss			= m_custom_statics.back();

	sss->m_static					= new CUIStatic();
	sss->m_name						= id;
	xml_init.InitStatic				(*m_msgs_xml, id, 0, sss->m_static);
	float ttl						= m_msgs_xml->ReadAttribFlt(id, 0, "ttl", ttlDefault);
	if(ttl>0.0f)
		sss->m_endTime				= Device.fTimeGlobal + ttl;

	return sss;
}

bool CUIGameCustom::ShowActiveTask()
{
	auto* TaskManager = Level().GameTaskManager();
	if (!TaskManager || !m_msgs_xml || !m_msgs_xml->NavigateToNode("main_task"))
	{
		return false;
	}

	auto* StoryTask = TaskManager->ActiveTask(eTaskTypeStoryline);
	auto* AdditionalTask = TaskManager->ActiveTask(eTaskTypeAdditional);
	auto* Task = StoryTask ? StoryTask : AdditionalTask;
	auto* MainText = AddCustomStatic("main_task", true)->wnd();
	if (!Task)
	{
		MainText->SetTextST("st_no_active_task");
		RemoveCustomStatic("secondary_task");
		return true;
	}

	if (m_msgs_xml->NavigateToNode("secondary_task"))
	{
		const bool ShowBothTasks = TaskManager->IsMultipleTask() && StoryTask && AdditionalTask;
		const auto& SecondaryText = ShowBothTasks ? AdditionalTask->m_Title : Task->m_Description;
		MainText->SetTextST(g_pStringTable->ParseStringFromScript(Task->m_Title).c_str());
		AddCustomStatic("secondary_task", true)->wnd()->SetTextST(
			g_pStringTable->ParseStringFromScript(SecondaryText).c_str());
	}
	else
	{
		const auto& Description = Task->ActiveObjective().m_Description;
		MainText->SetTextST(g_pStringTable->ParseStringFromScript(Description).c_str());
		RemoveCustomStatic("secondary_task");
	}

	return true;
}

SDrawStaticStruct * CUIGameCustom::AddHudMessage(const char* text, const char* text2, const char* id, bool trnslate_second_text, float time, bool bSingleInstance) {
	VERIFY(text);

	SDrawStaticStruct* HudMessage = AddCustomStatic(id ? id : "hud_message", bSingleInstance);
	HudMessage->m_endTime = Device.fTimeGlobal + time;

	string1024 str;

	if (text2) {
		xr_sprintf(str, "%s : %s", *g_pStringTable->translate(text), trnslate_second_text ? *g_pStringTable->translate(text2) : text2);
	} else {
		xr_sprintf(str, "%s", *g_pStringTable->translate(text));
	}

	HudMessage->wnd()->TextItemControl()->SetText(str);
	return HudMessage;
}

SDrawStaticStruct* CUIGameCustom::GetCustomStatic(const char* id)
{
	xrCriticalSectionGuard guard(ui_lock);
	st_vec::iterator it = std::find_if(m_custom_statics.begin(),m_custom_statics.end(), predicate_find_stat(id));
	if(it!=m_custom_statics.end())
		return (*it);

	return nullptr;
}

void CUIGameCustom::RemoveCustomStatic(const char* id)
{
	xrCriticalSectionGuard guard(ui_lock);
	st_vec::iterator it = std::find_if(m_custom_statics.begin(),m_custom_statics.end(), predicate_find_stat(id) );
	if(it!=m_custom_statics.end())
	{
		delete_data				(*it);
		m_custom_statics.erase	(it);
	}
}

void CUIGameCustom::OnInventoryAction(PIItem item, u16 action_type)
{
	if (GetActiveInventoryWindow())
	{
		GetActiveInventoryWindow()->OnInventoryAction(item, action_type);
	}
}

#include "ui/UIGameTutorial.h"

extern CUISequencer* g_tutorial;
extern CUISequencer* g_tutorial2;

bool CUIGameCustom::ShowActorMenu()
{
	if (m_ActorMenu)
	{
		if (m_ActorMenu->IsShown())
		{
			m_ActorMenu->HideDialog();
		}
		else
		{
			HidePdaMenu();
			CInventoryOwner* pIOActor	= Level().CurrentViewEntity() != nullptr ? Level().CurrentViewEntity()->cast_inventory_owner() : nullptr;
			VERIFY(pIOActor);
			m_ActorMenu->SetActor(pIOActor);
			m_ActorMenu->SetMenuMode(mmInventory);
			m_ActorMenu->ShowDialog(true);
		}
	}
	else
	{
		if (m_InventoryMenu->IsShown())
			m_InventoryMenu->HideDialog();
		else
		{
			HidePdaMenu();
			m_InventoryMenu->ShowDialog(true);
		}
	}
	return true;
}

void CUIGameCustom::HideActorMenu()
{
	if (GetActiveInventoryWindow())
	{
		GetActiveInventoryWindow()->HideDialog();
	}

	CInventoryOwner* pIOActor = Level().CurrentViewEntity() != nullptr ? Level().CurrentViewEntity()->cast_inventory_owner() : nullptr;
	if (pIOActor && pIOActor->IsTalking())
	{
		TalkMenu->UITalkDialogWnd->Show();
	}
}

//Alundaio:
void CUIGameCustom::UpdateActorMenu()
{
	if (m_ActorMenu && m_ActorMenu->IsShown())
	{
		m_ActorMenu->UpdateActor();
	}

	if (GetActiveInventoryWindow())
	{
		GetActiveInventoryWindow()->RefreshCurrentItemCell();
	}
}

CScriptGameObject* CUIGameCustom::CurrentItemAtCell()
{
	if (!GetActiveInventoryWindow())
		return (0);

	CUICellItem* itm = GetActiveInventoryWindow()->CurrentItem();
	if (!itm->m_pData)
	{
		return 0;
	}

	PIItem IItm = (PIItem)itm->m_pData;
	if (!IItm)
	{
		return 0;
	}

	CGameObject* GO = IItm->cast_game_object();

	if (GO != nullptr)
	{
		return GO->lua_game_object();
	}

	return 0;
}
//-Alundaio

void CUIGameCustom::HideMessagesWindow()
{
	if ( m_pMessagesWnd->IsShown() )
		m_pMessagesWnd->Show(false);
}

void CUIGameCustom::ShowMessagesWindow()
{
	if ( !m_pMessagesWnd->IsShown() )
		m_pMessagesWnd->Show(true);
}

bool CUIGameCustom::ShowPdaMenu()
{
	HideActorMenu();
	m_PdaMenu->ShowDialog(true);
	return true;
}

void CUIGameCustom::HidePdaMenu()
{
	if ( m_PdaMenu->IsShown() )
	{
		m_PdaMenu->HideDialog();
	}
}

bool CUIGameCustom::ShowRadialMenuWeapon()
{
	if (!m_RadialMenuWeapon->isInitialized)
		return false;

	HidePdaMenu();
	HideActorMenu();
	m_RadialMenuWeapon->ShowDialog(true);
	return true;
}

void CUIGameCustom::HideRadialMenuWeapon()
{
	if ( m_RadialMenuWeapon->IsShown() )
	{
		m_RadialMenuWeapon->HideDialog();
	}
}

void  CUIGameCustom::StartTrade(CInventoryOwner* pActorInv, CInventoryOwner* pOtherOwner)
{
	//.	if( MainInputReceiver() )	return;
	if (m_ActorMenu)
	{
		m_ActorMenu->SetActor(pActorInv);
		m_ActorMenu->SetPartner(pOtherOwner);

		m_ActorMenu->SetMenuMode(mmTrade);
		m_ActorMenu->ShowDialog(true);
	}
	else if (m_TradeMenu)
	{
		m_TradeMenu->InitTrade(pActorInv, pOtherOwner);
		m_TradeMenu->StartTrade();
		m_TradeMenu->ShowDialog(true);
	}
}

void  CUIGameCustom::StartUpgrade(CInventoryOwner* pActorInv, CInventoryOwner* pMech, bool SelfMechanic)
{
	if (g_pGameLevel && Level().m_upgrade_manager)
	{
		Level().m_upgrade_manager->SetSelfMechanic(SelfMechanic);
	}

	if (m_ActorMenu)
	{
		m_ActorMenu->SetActor(pActorInv);
		m_ActorMenu->SetPartner(pMech);

		m_ActorMenu->SetMenuMode(mmUpgrade);
		m_ActorMenu->ShowDialog(true);
	}
	else
	{
		m_UpgradeMenu->StartUpgrade(pActorInv, pMech);
		m_UpgradeMenu->ShowDialog(true);
	}
}

void CUIGameCustom::StartTalk(bool disable_break)
{
	RemoveCustomStatic("main_task");
	RemoveCustomStatic("secondary_task");

	TalkMenu->b_disable_break = disable_break;
	TalkMenu->ShowDialog(true);
}

void CUIGameCustom::ResetDialogsForLoad()
{
	// Quickload keeps the HUD but destroys the Lua state that owns script windows.
	while (CUIDialogWnd* Dialog = TopInputReceiver())
	{
		StopDialog(Dialog);
	}

	// Render-only windows have no input receiver.
	CleanInternals();
}

void CUIGameCustom::HideShownDialogs()
{
	HideActorMenu();
	HidePdaMenu();
	if (SleepWnd && SleepWnd->IsShown())
		SleepWnd->HideDialog();
	CUIDialogWnd* mir = TopInputReceiver();
	if (mir && mir == TalkMenu)
	{
		mir->HideDialog();
	}
}

bool CUIGameCustom::StartCarBody(CInventoryOwner* pActorInv, CInventoryOwner* pOtherOwner) //Deadbody search
{
	if (TopInputReceiver())
	{
		return false;
	}
	CBackpackAnimator* backpack_animator = pActorInv->cast_actor()->HudAnimator()->BackpackAnimator();

	if (backpack_animator != nullptr
		&& backpack_animator->GetState() != CHudStateAnimator::EAnimatorStates::eHidden
		&& backpack_animator->GetState() != CHudStateAnimator::EAnimatorStates::eHiding)
	{
		backpack_animator->SetState(CHudStateAnimator::EAnimatorStates::eHiding);
	}

	if (m_ActorMenu)
	{
		m_ActorMenu->SetActor(pActorInv);
		m_ActorMenu->SetPartner(pOtherOwner);

		m_ActorMenu->SetMenuMode(mmDeadBodySearch);
		m_ActorMenu->ShowDialog(true);
	}
	else if (m_CarBodyMenu)
	{
		m_CarBodyMenu->InitCarBody(pActorInv, pOtherOwner);
		m_CarBodyMenu->ShowDialog(true);
	}
	return true;
}

bool CUIGameCustom::StartCarBody(CInventoryOwner* pActorInv, CInventoryBox* pBox) //Deadbody search
{
	if (TopInputReceiver())
	{
		return false;
	}
	CBackpackAnimator* backpack_animator = pActorInv->cast_actor()->HudAnimator()->BackpackAnimator();

	if (backpack_animator != nullptr
		&& backpack_animator->GetState() != CHudStateAnimator::EAnimatorStates::eHidden
		&& backpack_animator->GetState() != CHudStateAnimator::EAnimatorStates::eHiding)
	{
		backpack_animator->SetState(CHudStateAnimator::EAnimatorStates::eHiding);
	}
	VERIFY(pBox);
	if (m_ActorMenu)
	{
		m_ActorMenu->SetActor(pActorInv);
		m_ActorMenu->SetInvBox(pBox);

		m_ActorMenu->SetMenuMode(mmDeadBodySearch);
		m_ActorMenu->ShowDialog(true);
	}
	else if (m_CarBodyMenu)
	{
		m_CarBodyMenu->InitCarBody(pActorInv, pBox);
		m_CarBodyMenu->ShowDialog(true);
	}
	return true;
}

void CUIGameCustom::SetClGame(game_cl_GameState* g)
{
	g->SetGameUI(this);
}

void CUIGameCustom::UnLoad()
{
	xr_delete					(m_msgs_xml);
	xr_delete					(m_pgameCaptions);
	xr_delete					(m_ActorMenu);
	xr_delete					(m_InventoryMenu);
	xr_delete					(m_CarBodyMenu);
	xr_delete					(m_TradeMenu);
	xr_delete					(m_UpgradeMenu);
	xr_delete					(TalkMenu);
	xr_delete					(m_PdaMenu);
	xr_delete					(m_window);
	xr_delete					(UIMainIngameWnd);
	xr_delete					(m_pMessagesWnd);
	xr_delete					(m_RadialMenuWeapon);
	xr_delete					(SleepWnd);
}

void CUIGameCustom::Load()
{
	if(g_pGameLevel)
	{
		R_ASSERT				(nullptr==m_msgs_xml);
		m_msgs_xml				= new CUIXml();
		m_msgs_xml->Load		(CONFIG_PATH, UI_PATH, "ui_custom_msgs.xml");

		R_ASSERT				(nullptr== m_pgameCaptions);
		m_pgameCaptions			= new CUICaption();

		CUIXml inventoryXml;
		if (inventoryXml.Load(CONFIG_PATH, UI_PATH, "actor_menu.xml"))
		{
			m_ActorMenu				= new CUIActorMenu		();
		}
		else
		{
			m_CarBodyMenu			= new CUICarBodyWnd		();
			m_InventoryMenu			= new CUIInventoryWnd	();
			m_TradeMenu				= new CUITradeWnd		();
			m_UpgradeMenu			= new CUIUpgradeWnd		();
		}
		
		R_ASSERT				(nullptr==TalkMenu);
		TalkMenu				= new CUITalkWnd();

		R_ASSERT				(nullptr==m_PdaMenu);
		m_PdaMenu				= new CUIPdaWnd			();
		
		R_ASSERT				(nullptr==m_window);
		m_window				= new CUIWindow			();

		R_ASSERT				(nullptr==UIMainIngameWnd);
		UIMainIngameWnd			= new CUIMainIngameWnd	();
		UIMainIngameWnd->Init	();

		R_ASSERT				(nullptr==m_pMessagesWnd);
		m_pMessagesWnd			= new CUIMessagesWindow();

		R_ASSERT				(nullptr==m_RadialMenuWeapon);
		m_RadialMenuWeapon		= new CUIRadialMenuWeapon();

		R_ASSERT				(nullptr==SleepWnd);
		SleepWnd				= new CUISleepWnd();
		
		Init					(0);
		Init					(1);
		Init					(2);
	}
}

void CUIGameCustom::OnConnected()
{
	if(g_pGameLevel)
	{
		if(!UIMainIngameWnd)
			Load();

		UIMainIngameWnd->OnConnected();
	}
}

void CUIGameCustom::CommonMessageOut(const char* text)
{
	m_pMessagesWnd->AddLogMessage(text);
}
void CUIGameCustom::UpdatePda()
{
	PdaMenu()->UpdatePda();
}

void CUIGameCustom::update_fake_indicators(u8 type, float power)
{
	UIMainIngameWnd->get_hud_states()->FakeUpdateIndicatorType(type, power);
}

void CUIGameCustom::enable_fake_indicators(bool enable)
{
	UIMainIngameWnd->get_hud_states()->EnableFakeIndicators(enable);
}

void CUIGameCustom::ReloadGamepadLegends() 
{
	// Inventory
	if (m_ActorMenu)
	{
		m_ActorMenu->ReloadGamepadLegend();
	}
	if (m_CarBodyMenu)
	{
		m_CarBodyMenu->ReloadGamepadLegend();
	}
	if (m_InventoryMenu)
	{
		m_InventoryMenu->ReloadGamepadLegend();
	}
	if (m_TradeMenu)
	{
		m_TradeMenu->ReloadGamepadLegend();
	}
	if (m_UpgradeMenu)
	{
		m_UpgradeMenu->ReloadGamepadLegend();
	}
	// Talk menu
	if (TalkMenu)
	{
		if (TalkMenu->UITalkDialogWnd->m_gamepad_legend)
		{
			TalkMenu->UITalkDialogWnd->m_gamepad_legend->ReloadLegend();
		}
	}
	// PDA
	if (m_PdaMenu)
	{
		m_PdaMenu->ReloadGamepadLegends();
	}
	// Radial menu
	if (m_RadialMenuWeapon)
	{
		if (m_RadialMenuWeapon->m_pGamepadLegend)
		{
			m_RadialMenuWeapon->m_pGamepadLegend->ReloadLegend();
		}
	}
}

CUIActorMenuBase* CUIGameCustom::GetInventoryMenu()
{
	if (m_ActorMenu)
	{
		return m_ActorMenu;
	}
	else
	{
		return m_InventoryMenu;
	}
}

CUIActorMenuBase* CUIGameCustom::GetCarbodyMenu()
{
	if (m_ActorMenu)
	{
		return m_ActorMenu;
	}
	else
	{
		return m_CarBodyMenu;
	}
}

CUIActorMenuBase* CUIGameCustom::GetTradeMenu()
{
	if (m_ActorMenu)
	{
		return m_ActorMenu;
	}
	else
	{
		return m_TradeMenu;
	}
}

// Get any inventory window opened for now
// You can't have more than one window opened, isn't it?
CUIActorMenuBase* CUIGameCustom::GetActiveInventoryWindow()
{
	if (m_ActorMenu && m_ActorMenu->IsShown())
	{
		return m_ActorMenu;
	}
	else if (m_InventoryMenu && m_InventoryMenu->IsShown())
	{
		return m_InventoryMenu;
	}
	else if (m_CarBodyMenu && m_CarBodyMenu->IsShown())
	{
		return m_CarBodyMenu;
	}
	else if (m_TradeMenu && m_TradeMenu->IsShown())
	{
		return m_TradeMenu;
	}
	else if (m_UpgradeMenu && m_UpgradeMenu->IsShown())
	{
		return m_UpgradeMenu;
	}
	return nullptr;
}

SDrawStaticStruct::SDrawStaticStruct	()
{
	m_static	= nullptr;
	m_endTime	= -1.0f;	
}

void SDrawStaticStruct::destroy()
{
	delete_data(m_static);
}

bool SDrawStaticStruct::IsActual() const
{
	if(m_endTime<0)			return true;
	return (Device.fTimeGlobal < m_endTime);
}

void SDrawStaticStruct::SetText(const char* text)
{
	m_static->Show(text!=nullptr);
	if(text)
	{
		m_static->TextItemControl()->SetTextST(text);
		m_static->ResetColorAnimation();
	}
}

void SDrawStaticStruct::Draw()
{
	if(m_static != nullptr && m_static->IsShown())
		m_static->Draw();
}

void SDrawStaticStruct::Update()
{
	if(IsActual() && m_static->IsShown())	
		m_static->Update();
}

CMapListHelper	gMapListHelper;
extern xr_token game_types[];

void CMapListHelper::LoadMapInfo(const char* map_cfg_fn, const xr_string& map_name, const char* map_ver)
{
	CInifile	ini				(map_cfg_fn);

	shared_str _map_name		= map_name.substr(0,map_name.find('\\')).c_str();
	shared_str _map_ver			= map_ver;

	if(ini.section_exist("map_usage"))
	{
		if(ini.line_exist("map_usage","ver") && !map_ver)
			_map_ver				= ini.r_string("map_usage", "ver");

		CInifile::Sect S			= ini.r_section("map_usage");
		CInifile::SectCIt si		= S.Data.begin();
		CInifile::SectCIt si_e		= S.Data.end();
		for( ;si!=si_e; ++si)
		{
			const shared_str& game_type = (*si).first;
			
			if(game_type=="ver")		continue;

			SGameTypeMaps* M			= GetMapListInt(game_type);
			if(!M)
			{
				Msg						("--unknown game type-%s",game_type.c_str());
				m_storage.resize		(m_storage.size()+1);
				SGameTypeMaps&	Itm		= m_storage.back();
				Itm.m_game_type_name	= game_type;
				Itm.m_game_type_id		= ParseStringToGameType(game_type.c_str());
				M						= &m_storage.back();
			}
			
			SGameTypeMaps::SMapItm	Itm;
			Itm.map_name				= _map_name;
			Itm.map_ver					= _map_ver;
			
			if(M->m_map_names.end()!=std::find(M->m_map_names.begin(),M->m_map_names.end(),Itm))
			{
				Msg("! duplicate map found [%s] [%s]", _map_name.c_str(), _map_ver.c_str());
			}else
			{
#ifndef MASTER_GOLD
				Msg("added map [%s] [%s]", _map_name.c_str(), _map_ver.c_str());
#endif // #ifndef MASTER_GOLD
				M->m_map_names.push_back	(Itm);
			}
		}			
	}

}

void CMapListHelper::Load()
{
	string_path					fn;
	FS.update_path				(fn, _game_config_, "mp\\map_list.ltx");
	CInifile map_list_cfg		(fn);

	//read weathers set
	CInifile::Sect w			= map_list_cfg.r_section("weather");
	CInifile::SectCIt wi		= w.Data.begin();
	CInifile::SectCIt wi_e		= w.Data.end();
	for( ;wi!=wi_e; ++wi)
	{
		m_weathers.resize		(m_weathers.size()+1);
		SGameWeathers& gw		= m_weathers.back();
		gw.m_weather_name		= (*wi).first;
		gw.m_start_time			= (*wi).second;
	}
	
	//read original maps from config
	CInifile::Root& sections = map_list_cfg.sections();
	for(CInifile::Sect& sect : sections)
	{
		m_storage.resize		(m_storage.size()+1);
		SGameTypeMaps&	M		= m_storage.back();
		M.m_game_type_name	= sect.Name;
		M.m_game_type_id		= (EGameIDs)get_token_id(game_types, M.m_game_type_name.c_str() );

		CInifile::Items& items = sect.Data;
		M.m_map_names.reserve(items.size());
		for(CInifile::Item& item : items)
			M.m_map_names.push_back({ item.first, "1.0" });
	}
	// scan for additional maps
	FS_FileSet			fset;
	FS.file_list		(fset,_game_levels_,FS_ListFiles,"*level.ltx");

	FS_FileSetIt fit	= fset.begin();
	FS_FileSetIt fit_e	= fset.end();

	for( ;fit!=fit_e; ++fit)
	{
		string_path					map_cfg_fn;
		FS.update_path				(map_cfg_fn, _game_levels_, (*fit).name.c_str());
		LoadMapInfo					(map_cfg_fn, (*fit).name);
	}
	//scan all not laoded archieves
	const char* tmp_entrypoint			= "temporary_gamedata\\";
	FS_Path* game_levels			= FS.get_path(_game_levels_);
	xr_string prev_root				= game_levels->m_Root;
	game_levels->_set_root			(tmp_entrypoint);

	CLocatorAPI::archives_it arch_it		= FS.m_archives.begin();
	CLocatorAPI::archives_it arch_it_e	= FS.m_archives.end();

	for(; arch_it != arch_it_e;++arch_it)
	{
		CLocatorAPI::archive& A		= *arch_it;
		if(A.hSrcFile)				continue;

		const char* ln					= A.header->r_string("header", "level_name");
		const char* lv					= A.header->r_string("header", "level_ver");
		FS.LoadArchive				(A, tmp_entrypoint);

		string_path					map_cfg_fn;
		FS.update_path				(map_cfg_fn, _game_levels_, ln);

		
		xr_strcat					(map_cfg_fn,"\\level.ltx");
		LoadMapInfo					(map_cfg_fn, ln, lv);
		FS.unload_archive			(A);
	}
	game_levels->_set_root			(prev_root.c_str());


	R_ASSERT2	(m_storage.size(), "unable to fill map list");
	R_ASSERT2	(m_weathers.size(), "unable to fill weathers list");
}


const SGameTypeMaps& CMapListHelper::GetMapListFor(const shared_str& game_type)
{
	if( !m_storage.size() )
		Load		();

	return *GetMapListInt(game_type);
}

SGameTypeMaps* CMapListHelper::GetMapListInt(const shared_str& game_type)
{

	TSTORAGE_CIT it		= m_storage.begin();
	TSTORAGE_CIT it_e	= m_storage.end();
	for( ;it!=it_e; ++it)
	{
		if(game_type==(*it).m_game_type_name )
			return &(*it);
	}
	return nullptr;
}

const SGameTypeMaps& CMapListHelper::GetMapListFor(const EGameIDs game_id)
{
	if( !m_storage.size() )
	{
		Load		();
		R_ASSERT2	(m_storage.size(), "unable to fill map list");
	}
	TSTORAGE_CIT it		= m_storage.begin();
	TSTORAGE_CIT it_e	= m_storage.end();
	for( ;it!=it_e; ++it)
	{
		if(game_id==(*it).m_game_type_id )
			return (*it);
	}
	return m_storage[0];
}

const GAME_WEATHERS& CMapListHelper::GetGameWeathers() 
{
	if(!m_weathers.size())
		Load();

	return m_weathers;
}

// Change Level Wnd

extern ENGINE_API bool bShowPauseString;
void CUIGameCustom::ChangeLevel(GameGraph::_GRAPH_ID game_vert_id,
	u32 level_vert_id,
	Fvector pos,
	Fvector ang,
	Fvector pos2,
	Fvector ang2,
	bool b_use_position_cancel,
	const shared_str& message_str,
	bool b_allow_change_level)
{
	if (TopInputReceiver() != UIChangeLevelWnd)
	{
		if (GetActiveInventoryWindow())
		{
			HideActorMenu();
		}

		UIChangeLevelWnd->m_game_vertex_id = game_vert_id;
		UIChangeLevelWnd->m_level_vertex_id = level_vert_id;
		UIChangeLevelWnd->m_position = pos;
		UIChangeLevelWnd->m_angles = ang;
		UIChangeLevelWnd->m_position_cancel = pos2;
		UIChangeLevelWnd->m_angles_cancel = ang2;
		UIChangeLevelWnd->m_b_position_cancel = b_use_position_cancel;
		UIChangeLevelWnd->m_b_allow_change_level = b_allow_change_level;
		UIChangeLevelWnd->m_message_str = message_str;

		UIChangeLevelWnd->ShowDialog(true);
	}
}

void CUIGameCustom::ShowSleepDialog()
{
	if (SleepWnd == nullptr)
	{
		Msg("! [sleep] SleepWnd is null");
		return;
	}
	if (!SleepWnd->HasInitializedLayout())
	{
		Msg("! [sleep] SleepWnd layout not initialized (ui_sleep_dialog.xml?)");
		return;
	}
	SleepWnd->ShowSleepDialog();
}

void CUIGameCustom::ShowSleepDialogAtHour(int hours)
{
	if (SleepWnd != nullptr && SleepWnd->HasInitializedLayout())
		SleepWnd->ShowSleepDialog(hours);
}

void CUIGameCustom::SetSleepHourPresets(xr_vector<int> hours)
{
	if (SleepWnd != nullptr)
		SleepWnd->SetHourPresets(std::move(hours));
}

void CUIGameCustom::ClearSleepHourPresets()
{
	if (SleepWnd != nullptr)
		SleepWnd->ClearHourPresets();
}

bool CUIGameCustom::IsSleepDialogReady() const
{
	return SleepWnd != nullptr && SleepWnd->IsSleepDialogReady();
}

bool CUIGameCustom::IsSleepDialogShown() const
{
	return SleepWnd != nullptr && SleepWnd->IsSleepDialogShown();
}

void CUIGameCustom::HideSleepDialog()
{
	if (SleepWnd != nullptr)
		SleepWnd->HideSleepDialog();
}

void CUIGameCustom::CancelSleepDialog()
{
	if (SleepWnd != nullptr)
		SleepWnd->CancelSleepDialog();
}

bool CUIGameCustom::ConfirmSleep()
{
	return SleepWnd != nullptr && SleepWnd->ConfirmSleep();
}

void CUIGameCustom::ForceSleep(int hours)
{
	if (SleepWnd != nullptr)
		SleepWnd->ForceSleep(hours);
}

bool CUIGameCustom::AbortSleep()
{
	return SleepWnd != nullptr && SleepWnd->AbortSleep();
}

int CUIGameCustom::GetSleepSelectedHours() const
{
	return SleepWnd != nullptr ? SleepWnd->GetSleepSelectedHours() : 1;
}

void CUIGameCustom::SetSleepSelectedHours(int hours)
{
	if (SleepWnd != nullptr)
		SleepWnd->SetSleepSelectedHours(hours);
}

bool CUIGameCustom::IsActorSleeping() const
{
	return SleepWnd != nullptr && SleepWnd->IsActorSleeping();
}

u8 CUIGameCustom::GetSleepPhase() const
{
	return SleepWnd != nullptr ? SleepWnd->GetSleepPhase() : 0;
}

void CUIGameCustom::SetSleepHoursRange(int minHours, int maxHours)
{
	if (SleepWnd != nullptr)
		SleepWnd->SetSleepHoursRange(minHours, maxHours);
}

void CUIGameCustom::ClearSleepHoursRange()
{
	if (SleepWnd != nullptr)
		SleepWnd->ClearSleepHoursRange();
}

void CUIGameCustom::SetSleepAllowBleeding(bool allow)
{
	if (SleepWnd != nullptr)
		SleepWnd->SetSleepAllowBleeding(allow);
}

void CUIGameCustom::ClearSleepAllowBleeding()
{
	if (SleepWnd != nullptr)
		SleepWnd->ClearSleepAllowBleeding();
}

void CUIGameCustom::SetSleepRestorePower(float power)
{
	if (SleepWnd != nullptr)
		SleepWnd->SetSleepRestorePower(power);
}

void CUIGameCustom::ClearSleepRestorePower()
{
	if (SleepWnd != nullptr)
		SleepWnd->ClearSleepRestorePower();
}

void CUIGameCustom::SetSleepMute(bool muteMusic, bool muteEffects)
{
	if (SleepWnd != nullptr)
		SleepWnd->SetSleepMute(muteMusic, muteEffects);
}

void CUIGameCustom::ClearSleepMute()
{
	if (SleepWnd != nullptr)
		SleepWnd->ClearSleepMute();
}

void CUIGameCustom::ClearSleepSessionOverrides()
{
	if (SleepWnd != nullptr)
		SleepWnd->ClearSleepSessionOverrides();
}

void CUIGameCustom::SetSleepBlocked(bool blocked, LPCSTR warningText)
{
	if (SleepWnd != nullptr)
		SleepWnd->SetSleepBlocked(blocked, warningText);
}

#include "ui/UIMessageBox.h"

CChangeLevelWnd::CChangeLevelWnd()
{
	m_messageBox = new CUIMessageBox();
	m_messageBox->SetAutoDelete(true);
	AttachChild(m_messageBox);
}

void CChangeLevelWnd::SendMessage(CUIWindow* pWnd, s16 msg, void* pData)
{
	if (pWnd == m_messageBox) {
		if (msg == MESSAGE_BOX_YES_CLICKED) {
			OnOk();
		}
		else
			if (msg == MESSAGE_BOX_NO_CLICKED || msg == MESSAGE_BOX_OK_CLICKED)
			{
				OnCancel();
			}
	}
	else
		inherited::SendMessage(pWnd, msg, pData);
}

void CChangeLevelWnd::OnOk()
{
	HideDialog();
	NET_Packet								p;
	p.w_begin(M_CHANGE_LEVEL);
	p.w(&m_game_vertex_id, sizeof(m_game_vertex_id));
	p.w(&m_level_vertex_id, sizeof(m_level_vertex_id));
	p.w_vec3(m_position);
	p.w_vec3(m_angles);

	Level().Send(p, net_flags(true));
}

void CChangeLevelWnd::OnCancel()
{
	HideDialog();
	if (m_b_position_cancel)
		Actor()->MoveActor(m_position_cancel, m_angles_cancel);
}

bool CChangeLevelWnd::OnKeyboardAction(int dik, EUIMessages keyboard_action)
{
	if (keyboard_action == WINDOW_KEY_PRESSED)
	{
		if (is_binded(kUI_ACCEPT, dik))
		{
			if (m_b_allow_change_level)
			{
				OnOk();
			}
			else
			{
				OnCancel();
			}
			return true;
		}
		if (is_binded(kQUIT, dik))
		{
			OnCancel();
			return true;
		}
	}
	return inherited::OnKeyboardAction(dik, keyboard_action);
}

bool CChangeLevelWnd::OnGamepadKeyAction(int id, EUIMessages gamepad_action)
{
	if (gamepad_action == WINDOW_KEY_PRESSED)
	{
		switch (get_binded_action(id, agUIGeneral))
		{
			case kUI_ACCEPT:
			{
				if (m_b_allow_change_level)
				{
					OnOk();
				}
				else
				{
					OnCancel();
				}
				return true;
			}
			case kUI_BACK:
			{
				OnCancel();
				return true;
			}
		}

		if (is_binded(kQUIT, id))
		{
			OnCancel();
			return true;
		}
	}
	return inherited::OnGamepadKeyAction(id, gamepad_action);
}

bool g_block_pause = false;
void CChangeLevelWnd::Show(bool status)
{
	inherited::Show(status);

	if (status)
	{
		m_messageBox->InitMessageBox(m_b_allow_change_level ? "message_box_change_level" : "message_box_change_level_disabled");
		SetWndPos(m_messageBox->GetWndPos());
		m_messageBox->SetWndPos(Fvector2().set(0.0f, 0.0f));
		SetWndSize(m_messageBox->GetWndSize());

		m_messageBox->SetText(m_message_str.c_str());

		g_block_pause = true;
		Device.Pause(true, true, true, "CChangeLevelWnd_show");
		bShowPauseString = false;
	}
	else {
		g_block_pause = false;
		Device.Pause(false, true, true, "CChangeLevelWnd_hide");
	}
}
