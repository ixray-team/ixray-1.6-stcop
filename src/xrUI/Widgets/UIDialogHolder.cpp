#include "stdafx.h"
#include "UIDialogHolder.h"
#include "UIDialogWnd.h"
#include "UICursor.h"
#include "../../xrEngine/IGame_Level.h"
#include "../../xrEngine/IGame_Actor.h"
#include "../../xrEngine/IGame_UICustom.h"
#include "../xrEngine/xr_level_controller.h"
#include "../xrEngine/CustomHUD.h"
#include "../xrEngine/xr_object.h"
#include "../../xrEngine/GamepadService.h"
#include "Widgets/UIStatic.h"

dlgItem::dlgItem(CUIWindow* pWnd)
{
	wnd		= pWnd;
	enabled = true;
}

bool dlgItem::operator < (const dlgItem& itm) const
{
	return (int)enabled > (int)itm.enabled;
}

bool operator == (const dlgItem& i1, const dlgItem& i2)
{
	return (i1.wnd == i2.wnd) && (i1.enabled == i2.enabled);
}

recvItem::recvItem(CUIDialogWnd* r)
{
	m_item			= r;
	m_flags.zero	();
}
bool operator == (const recvItem& i1, const recvItem& i2)
{
	return i1.m_item == i2.m_item;
}

CDialogHolder::CDialogHolder()
{
	m_b_in_update			= false;
}

CDialogHolder::~CDialogHolder()
{
	ClearDialogs();
}

void CDialogHolder::ReleaseWindowIfUnused(CUIWindow* Window)
{
	for (const auto& Receiver : m_input_receivers)
	{
		if (Receiver.m_item == Window)
		{
			return;
		}
	}
	for (const auto* Dialogs : {&m_dialogsToRender, &m_dialogsToRender_new})
	{
		for (const auto& Item : *Dialogs)
		{
			if (Item.enabled && Item.wnd == Window)
			{
				return;
			}
		}
	}
	Window->UnregisterDialogHolder(this);
}

void CDialogHolder::OnWindowDestroyed(CUIWindow* Window)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	// The object's destructor is running: never call its virtual methods here.
	for (auto* Dialogs : {&m_dialogsToRender, &m_dialogsToRender_new})
	{
		for (auto& Item : *Dialogs)
		{
			if (Item.wnd == Window)
			{
				Item.wnd = nullptr;
				Item.enabled = false;
			}
		}
	}
	for (size_t Index = m_input_receivers.size(); Index > 0; --Index)
	{
		const size_t Removed = Index - 1;
		if (m_input_receivers[Removed].m_item != Window)
		{
			continue;
		}
		if (Index < m_input_receivers.size())
		{
			m_input_receivers[Index].m_flags = m_input_receivers[Removed].m_flags;
		}
		m_input_receivers[Removed].m_item->SetHolder(nullptr);
		m_input_receivers.erase(m_input_receivers.begin() + Removed);
	}
}

void CDialogHolder::ClearDialogs()
{
	xrCriticalSectionGuard Guard(DialogsLock);
	xr_vector<CUIWindow*> Windows;
	for (const auto& Receiver : m_input_receivers)
	{
		Receiver.m_item->SetHolder(nullptr);
		Windows.push_back(Receiver.m_item);
	}
	for (const auto* Dialogs : {&m_dialogsToRender, &m_dialogsToRender_new})
	{
		for (const auto& Item : *Dialogs)
		{
			if (Item.enabled && Item.wnd && std::find(Windows.begin(), Windows.end(), Item.wnd) == Windows.end())
			{
				Windows.push_back(Item.wnd);
			}
		}
	}
	m_input_receivers.clear();
	m_dialogsToRender.clear();
	m_dialogsToRender_new.clear();
	for (CUIWindow* Window : Windows)
	{
		Window->UnregisterDialogHolder(this);
		Window->Show(false);
		Window->Enable(false);
	}
}

void CDialogHolder::StartMenu(CUIDialogWnd* pDialog, bool bDoHideIndicators)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	if (!pDialog || pDialog->IsShown())
	{
		return;
	}

	SetMainInputReceiver			(pDialog, false);

	if(UseIndicators())
	{
		bool b = !!psHUD_Flags.test(HUD_CROSSHAIR_RT);
		m_input_receivers.back().m_flags.set(recvItem::eCrosshair, b);

		b = g_pGameCustom->GameIndicatorsShown();
		m_input_receivers.back().m_flags.set(recvItem::eIndicators, b);
		
		if(bDoHideIndicators){
			psHUD_Flags.set				(HUD_CROSSHAIR_RT, false);
			g_pGameCustom->ShowGameIndicators(false);
		}
	}
	pDialog->SetHolder				(this);
	pDialog->GetHotkeyLayer().SetActive(g_pGameLevel == nullptr || !g_pGameLevel->IsParallel());
	AddDialogToRender(pDialog);

	// Show callbacks may reject or close the dialog during initialization.
	if (!pDialog->IsShown() || pDialog->GetHolder() != this)
	{
		if (pDialog->GetHolder() == this)
		{
			StopMenu(pDialog);
		}
		else
		{
			pDialog->GetHotkeyLayer().SetActive(false);
		}
		return;
	}

	if( pDialog->NeedCursor() )
		GetUICursor().Show();

	if (g_pGameLevel && GActorInterface)
	{	
		if (pDialog->StopAnyMove())
		{
			GActorInterface->StopAnyMove();
		}

		GActorInterface->IR_OnKeyboardRelease(get_action_dik(kWPN_ZOOM));
		GActorInterface->IR_OnKeyboardRelease(get_action_dik(kWPN_FIRE));
	}
}

void CDialogHolder::StartStopMenu(CUIDialogWnd* pDialog, bool bDoHideIndicators)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	if (pDialog->IsShown())
		StopMenu(pDialog);
	else
	{
		if (pDialog && pDialog->NeedCenterCursor())
		{
			GetUICursor().SetUICursorPosition(Fvector2().set(512.0f, 384.0f));
		}
		StartMenu(pDialog, bDoHideIndicators);
	}

}

void CDialogHolder::StopMenu(CUIDialogWnd* pDialog)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	if (!pDialog || pDialog->GetHolder() != this)
	{
		return;
	}

	if( TopInputReceiver()==pDialog )
	{
		if(UseIndicators())
		{
			bool b					= !!m_input_receivers.back().m_flags.test(recvItem::eCrosshair);
			psHUD_Flags.set			(HUD_CROSSHAIR_RT, b);
			b						= !!m_input_receivers.back().m_flags.test(recvItem::eIndicators);
			g_pGameCustom->ShowGameIndicators(b);
		}
		
		SetMainInputReceiver	(nullptr, false);
	}else
		SetMainInputReceiver	(pDialog, true);

	RemoveDialogToRender	(pDialog);
	pDialog->GetHotkeyLayer().SetActive(false);
	pDialog->SetHolder		(nullptr);

	GetUICursor().m_static_text->SetText("");
	if(!TopInputReceiver() || !TopInputReceiver()->NeedCursor() )
		GetUICursor().Hide();
}

void CDialogHolder::AddDialogToRender(CUIWindow* pDialog)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	if (!pDialog)
	{
		return;
	}
	dlgItem itm		(pDialog);
	itm.enabled		= true;

	bool bAdd		= (m_dialogsToRender_new.end() == std::find(m_dialogsToRender_new.begin(),m_dialogsToRender_new.end(),itm));
	if(!bAdd)		return;
	
	bAdd			= (m_dialogsToRender.end() == std::find(m_dialogsToRender.begin(),m_dialogsToRender.end(),itm));
	if(!bAdd)		return;

	if(m_b_in_update)
		m_dialogsToRender_new.push_back(itm);
	else
		m_dialogsToRender.push_back(itm);

	pDialog->RegisterDialogHolder(this);
	pDialog->Show(true);
}

void CDialogHolder::RemoveDialogToRender(CUIWindow* pDialog)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	bool WasRemoved = false;
	for (auto* Dialogs : {&m_dialogsToRender, &m_dialogsToRender_new})
	{
		for (auto& Item : *Dialogs)
		{
			if (Item.wnd == pDialog && Item.enabled)
			{
				Item.enabled = false;
				Item.wnd = nullptr;
				WasRemoved = true;
			}
		}
	}
	if (WasRemoved)
	{
		pDialog->Show(false);
		pDialog->Enable(false);
		ReleaseWindowIfUnused(pDialog);
	}
}


void CDialogHolder::DoRenderDialogs()
{
	xrCriticalSectionGuard Guard(DialogsLock);
	// Draw callbacks may add dialogs and reallocate the vector.
	const auto DialogCount = m_dialogsToRender.size();
	for (size_t Index = 0; Index < DialogCount && Index < m_dialogsToRender.size(); ++Index)
	{
		const dlgItem Item = m_dialogsToRender[Index];
		if (Item.enabled && Item.wnd != nullptr && Item.wnd->IsShown())
		{
			Item.wnd->Draw();
		}
	}
}

void  CDialogHolder::OnExternalHideIndicators()
{
	xrCriticalSectionGuard Guard(DialogsLock);
	xr_vector<recvItem>::iterator it = m_input_receivers.begin();
	xr_vector<recvItem>::iterator it_e = m_input_receivers.end();
	for(;it!=it_e;++it)
	{
		(*it).m_flags.set(recvItem::eIndicators, false);
		(*it).m_flags.set(recvItem::eCrosshair, false);
	}
}

CUIDialogWnd* CDialogHolder::TopInputReceiver()
{ 
	xrCriticalSectionGuard Guard(DialogsLock);
	if ( !m_input_receivers.empty() ) 
		return m_input_receivers.back().m_item; 
	return nullptr; 
};

void CDialogHolder::SetMainInputReceiver	(CUIDialogWnd* ir, bool _find_remove)	
{ 
	xrCriticalSectionGuard Guard(DialogsLock);
	if( TopInputReceiver() == ir ) return;

	if(!ir || _find_remove){
		if(m_input_receivers.empty())	return;

		if(!ir)
		{
			CUIDialogWnd* Previous = m_input_receivers.back().m_item;
			m_input_receivers.pop_back();
			ReleaseWindowIfUnused(Previous);
		}
		else{
			VERIFY(ir && _find_remove);

			u32 cnt = (u32)m_input_receivers.size();
			for(;cnt>0;--cnt)
				if( m_input_receivers[cnt-1].m_item == ir ){
					m_input_receivers[cnt].m_flags.set(recvItem::eCrosshair, m_input_receivers[cnt-1].m_flags.test(recvItem::eCrosshair) );
					m_input_receivers[cnt].m_flags.set(recvItem::eIndicators, m_input_receivers[cnt-1].m_flags.test(recvItem::eIndicators) );
					xr_vector<recvItem>::iterator it = m_input_receivers.begin();
					std::advance			(it,cnt-1);
					m_input_receivers.erase	(it);
					ReleaseWindowIfUnused(ir);
					break;
				}
			
		}

	}else{
		ir->RegisterDialogHolder(this);
		m_input_receivers.push_back(recvItem(ir));
	}
};

void CDialogHolder::StartDialog(CUIDialogWnd* pDialog, bool bDoHideIndicators)
{
	u32 screenWidth = psCurrentVidMode[0];
	u32 screenHeight = psCurrentVidMode[1];

	if (pDialog && pDialog->NeedCenterCursor())
	{
		GetUICursor().SetUICursorPosition	(Fvector2().set(512.0f,384.0f));
		if (!Core.ParamsData.test(ECoreParams::autotest) && (g_pGameLevel == nullptr || !g_pGameLevel->IsParallel()))
		{
			SDL_WarpMouseInWindow(g_AppInfo.Window, screenWidth / 2, screenHeight / 2);
		}
	}
	StartMenu(pDialog, bDoHideIndicators);
}

void CDialogHolder::StopDialog(CUIDialogWnd* pDialog)
{
	StopMenu(pDialog);
}

void CDialogHolder::OnFrame()
{
	xrCriticalSectionGuard Guard(DialogsLock);
	m_b_in_update = true;
	CUIDialogWnd* wnd = TopInputReceiver();
	if ( wnd && wnd->IsEnabled() )
	{
		wnd->Update();
	}
	//else
	{
		const auto DialogCount = m_dialogsToRender.size();
		for (size_t Index = 0; Index < DialogCount && Index < m_dialogsToRender.size(); ++Index)
		{
			const dlgItem Item = m_dialogsToRender[Index];
			if (Item.enabled && Item.wnd != nullptr && Item.wnd->IsEnabled())
			{
				Item.wnd->Update();
			}
		}
	}

	m_b_in_update = false;
	if(!m_dialogsToRender_new.empty())
	{
		m_dialogsToRender.insert	(m_dialogsToRender.end(),m_dialogsToRender_new.begin(),m_dialogsToRender_new.end());
		m_dialogsToRender_new.clear	();
	}

	std::sort			(m_dialogsToRender.begin(), m_dialogsToRender.end());
	while (!m_dialogsToRender.empty() && (!m_dialogsToRender[m_dialogsToRender.size()-1].enabled)) 
		m_dialogsToRender.pop_back();
}

void CDialogHolder::CleanInternals()
{
	ClearDialogs();
	GetUICursor().Hide		();
}

bool CDialogHolder::IR_UIOnKeyboardPress(int dik)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	CUIDialogWnd*	TIR = TopInputReceiver();
	if(!TIR)				return false;
	if(!TIR->IR_process())	return false;
	//mouse click
	if(dik==MOUSE_1 || dik==MOUSE_2 || dik==MOUSE_3)
	{
		Fvector2 cp = GetUICursor().GetCursorPosition();
		EUIMessages action = (dik==MOUSE_1)?WINDOW_LBUTTON_DOWN :(dik==MOUSE_2)?WINDOW_RBUTTON_DOWN:WINDOW_CBUTTON_DOWN;
		if (TIR->OnMouseAction(cp.x,cp.y, action))
            return true;
	}

	if (TIR->OnKeyboardAction(dik,	WINDOW_KEY_PRESSED))
		return true;

	if (!TIR->StopAnyMove() && g_pGameLevel)
	{
		CObject* O = g_pGameLevel->CurrentEntity();
		if (O)
		{
			IInputReceiver* IR = O->GetIIR();
			if (IR)
			{
				EGameActions action = get_binded_action(dik);
				if (action != kQUICK_USE_1 && action != kQUICK_USE_2 && action != kQUICK_USE_3 && action != kQUICK_USE_4
					&& action != kUP && action != kDOWN && action != kLEFT && action != kRIGHT && action != kUSE_MEDKIT && action != kUSE_BANDAGE)
					IR->IR_OnKeyboardPress(dik);
			}
			return false;
		}
	}
	return true;
}

bool CDialogHolder::IR_UIOnGamepadKeyPress(int id)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	CUIDialogWnd*	TIR = TopInputReceiver();
	if(!TIR)				
		return false;

	if(!TIR->IR_process())	
		return false;

	if (TIR->OnGamepadKeyAction(id, WINDOW_KEY_PRESSED))
	{
		return true;
	}
	return true;
};

bool CDialogHolder::IR_UIOnGamepadUpdateStick(int id, Fvector2 value)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	CUIDialogWnd*	TIR = TopInputReceiver();
	if(!TIR)				
		return false;

	if(!TIR->IR_process())	
		return false;

	if (TIR->OnGamepadStickAction(id, value, WINDOW_KEY_PRESSED))
		return true;

	if (!TIR->StopAnyMove() && g_pGameLevel)
	{
		CObject* O = g_pGameLevel->CurrentEntity();
		if (O)
		{
			IInputReceiver* IR = O->GetIIR();
			if (IR)
			{
				IR->IR_GamepadUpdateStick(id, value);
			}
			return false;
		}
	}
	return true;
};

bool CDialogHolder::IR_UIOnGamepadKeyHold(int id)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	CUIDialogWnd* TIR = TopInputReceiver();
	if (!TIR)				
		return false;

	if (!TIR->IR_process())	
		return false;

	if (TIR->OnGamepadKeyHold(id))
		return true;

	// TODO: add customizable bindings for gamepad
	return true;
}

bool CDialogHolder::IR_UIOnKeyboardRelease(int dik)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	CUIDialogWnd* TIR		= TopInputReceiver();
	if(!TIR)				return false;
	if(!TIR->IR_process())	return false;
	
	//mouse click
	if(dik==MOUSE_1 || dik==MOUSE_2 || dik==MOUSE_3)
	{
		Fvector2 cp = GetUICursor().GetCursorPosition();
		EUIMessages action = (dik==MOUSE_1)?WINDOW_LBUTTON_UP :(dik==MOUSE_2)?WINDOW_RBUTTON_UP:WINDOW_CBUTTON_UP;
		if (TIR->OnMouseAction(cp.x, cp.y, action))
            return true;
	}

	if (TIR->OnKeyboardAction(dik,	WINDOW_KEY_RELEASED))
		return true;

	if( !TIR->StopAnyMove() && g_pGameLevel )
	{
		CObject* O = g_pGameLevel->CurrentEntity();
		if( O )
		{
			IInputReceiver* IR = O->GetIIR();
			if (IR)
				IR->IR_OnKeyboardRelease(dik);
			return			(false);
		}
	}
	return true;
}

bool CDialogHolder::IR_UIOnKeyboardHold(int dik)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	CUIDialogWnd* TIR		= TopInputReceiver();
	if(!TIR)				return false;
	if(!TIR->IR_process())	return false;

	if(TIR->OnKeyboardHold(dik)) 
		return true;

	if(!TIR->StopAnyMove() && g_pGameLevel )
	{
		CObject* O = g_pGameLevel->CurrentEntity();
		if(O)
		{
			IInputReceiver* IR = O->GetIIR();
			if(IR)
				IR->IR_OnKeyboardHold(dik);
			return		false;
		}
	}
	return true;
}

bool CDialogHolder::IR_UIOnMouseWheel (int direction)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	CUIDialogWnd* TIR		= TopInputReceiver();
	if(!TIR)				return false;
	if(!TIR->IR_process())	return false;

	Fvector2 pos			= GetUICursor().GetCursorPosition();

	TIR->OnMouseAction		(pos.x,pos.y,(direction>0)?WINDOW_MOUSE_WHEEL_UP:WINDOW_MOUSE_WHEEL_DOWN);
	return					true;
}

bool CDialogHolder::IR_UIOnMouseMove(int dx, int dy)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	CUIDialogWnd* TIR		= TopInputReceiver();
	if(!TIR)				return false;
	if(!TIR->IR_process())	return false;
	if (GetUICursor().IsVisible() || TIR->ForceCursorInput())
	{ 
		GetUICursor().UpdateCursorPosition(dx, dy);
		Fvector2 cPos			= GetUICursor().GetCursorPosition();
		TIR->OnMouseAction		(cPos.x, cPos.y , WINDOW_MOUSE_MOVE);
	}else 
	if(!TIR->StopAnyMove() && g_pGameLevel )
	{
		CObject* O				= g_pGameLevel->CurrentEntity();
		if(O)
		{
			IInputReceiver* IR = O->GetIIR();
			if (IR)
				IR->IR_OnMouseMove	(dx,dy);
			return			false;
		}
	};
	return true;
}

bool CDialogHolder::IR_UIOnGyroscopeMove(Fvector3 value)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	CUIDialogWnd* TIR = TopInputReceiver();
	if (!TIR)
	{
		return false;
	}
	if (!TIR->IR_process())
	{
		return false;
	}

	if (TIR->OnGyroscopeAction(value))
	{
		return true;
	}

	if (!TIR->StopAnyMove() && g_pGameLevel)
	{
		CObject* O = g_pGameLevel->CurrentEntity();
		if (O)
		{
			IInputReceiver* IR = O->GetIIR();
			if (IR)
			{
				IR->IR_OnGyroscopeMove(value);
			}
			return false;
		}
	};
	return true;
}

bool CDialogHolder::IR_UIOnTouchpadMove(Fvector2 value)
{
	xrCriticalSectionGuard Guard(DialogsLock);
	CUIDialogWnd* TIR = TopInputReceiver();
	if (!TIR)
	{
		return false;
	}
	if (!TIR->IR_process())
	{
		return false;
	}

	if (TIR->OnTouchpadAction(value))
	{
		return true;
	}

	if (!TIR->StopAnyMove() && g_pGameLevel)
	{
		CObject* O = g_pGameLevel->CurrentEntity();
		if (O)
		{
			IInputReceiver* IR = O->GetIIR();
			if (IR)
			{
				IR->IR_OnTouchpadMove(value);
			}
			return false;
		}
	};
	return true;
}
