#include "StdAfx.h"
#include "MainMenu.h"
#include "../../xrUI/Widgets/UIDialogWnd.h"
#include "ui/UIMessageBoxEx.h"
#include "../xrEngine/XR_IOConsole.h"
#include "../xrEngine/IGame_Level.h"
#include "../xrEngine/CameraManager.h"
#include "../xrEngine/xr_level_controller.h"
#include "../../xrUI/UITextureMaster.h"
#include "../../xrUI/UIXmlInit.h"
#include "../../xrUI/Widgets/UIBtnHint.h"
#include "../../xrUI/UICursor.h"
#include "gamespy/GameSpy_Full.h"
#include "gamespy/GameSpy_HTTP.h"
#include "gamespy/GameSpy_Available.h"
#include "gamespy/CdkeyDecode/cdkeydecode.h"
#include "../xrEngine/string_table.h"
#include "../xrCore/os_clipboard.h"

#include "DemoInfo.h"
#include "DemoInfo_Loader.h"

#include "ui/UICDkey.h"

#include "object_broker.h"

#include "../xrCore/discord/discord.h"
#include <Level.h>
#include <GamePersistent.h>

#include "../xrCore/git_version.h"
#include "ImUtils/ImUtils.h"

#ifdef XR_MP_BUILD
#	include <shellapi.h>
#endif

#include "../xrEngine/GamepadService.h"
//#define DEMO_BUILD

string128	ErrMsgBoxTemplate	[]	= {
		"message_box_invalid_pass",
		"message_box_invalid_host",
		"message_box_session_full",
		"message_box_server_reject",
		"message_box_cdkey_in_use",
		"message_box_cdkey_disabled",
		"message_box_cdkey_invalid",
		"message_box_different_version",
		"message_box_gs_service_not_available",
		"message_box_sb_master_server_connect_failed",
		"msg_box_no_new_patch",
		"msg_box_new_patch",
		"msg_box_patch_download_error",		
		"msg_box_patch_download_success",
		"msg_box_connect_to_master_server",
		"msg_box_kicked_by_server",
		"msg_box_error_loading",
		"message_box_download_level"
};

extern bool b_shniaganeed_pp;

CMainMenu*	MainMenu()	{return (CMainMenu*)g_pGamePersistent->m_pMainMenu; };
//----------------------------------------------------------------------------------
#define INIT_MSGBOX(_box, _template)	{ _box = new CUIMessageBoxEx(); _box->InitMessageBox(_template);}
//----------------------------------------------------------------------------------

CMainMenu::CMainMenu	()
{
	pCGameFont = g_FontManager->GetFont("ui_font_console");
	commiter_font = g_FontManager->CloneFont("ui_font_console");

	m_Flags.zero					();
	m_startDialog					= nullptr;
	m_screenshotFrame				= u32(-1);
	g_pGamePersistent->m_pMainMenu	= this;
	if (Device.b_is_Ready)			OnDeviceCreate();  	
	ReadTextureInfo					();
	CUIXmlInit::InitColorDefs		();
	g_btnHint						= nullptr;
	g_statHint						= nullptr;
	m_deactivated_frame				= 0;	
	
	m_sPatchURL						= "";
	m_pGameSpyFull					= nullptr;

	m_sPDProgress.IsInProgress		= false;
	m_downloaded_mp_map_url._set	("");

	//-------------------------------------------

	m_NeedErrDialog					= ErrNoError;
	m_start_time					= 0;

	GetPlayerName					();
	GetCDKeyFromRegistry			();
	m_demo_info_loader				= nullptr;

	if(!g_dedicated_server)
	{
		g_btnHint						= new CUIButtonHint();
		g_statHint						= new CUIButtonHint();
		
		for (u32 i=0; i<u32(ErrMax); i++)
		{
			CUIMessageBoxEx*			pNewErrDlg;
			INIT_MSGBOX					(pNewErrDlg, ErrMsgBoxTemplate[i]);
			m_pMB_ErrDlgs.push_back		(pNewErrDlg);
		}

		m_pGameSpyFull					= new CGameSpy_Full();
		m_pMB_ErrDlgs[PatchDownloadSuccess]->AddCallbackStr("button_yes", MESSAGE_BOX_YES_CLICKED, CUIWndCallback::void_function(this, &CMainMenu::OnRunDownloadedPatch));
		m_pMB_ErrDlgs[PatchDownloadSuccess]->AddCallbackStr("button_yes", MESSAGE_BOX_OK_CLICKED, CUIWndCallback::void_function(this, &CMainMenu::OnConnectToMasterServerOkClicked));

		m_pMB_ErrDlgs[DownloadMPMap]->AddCallbackStr("button_copy", MESSAGE_BOX_COPY_CLICKED, CUIWndCallback::void_function(this, &CMainMenu::OnDownloadMPMap_CopyURL));
		m_pMB_ErrDlgs[DownloadMPMap]->AddCallbackStr("button_yes", MESSAGE_BOX_YES_CLICKED, CUIWndCallback::void_function(this, &CMainMenu::OnDownloadMPMap));
	}
	
	Device.seqFrame.Add		(this,REG_PRIORITY_LOW-1000);
}

CMainMenu::~CMainMenu	()
{
	Device.seqFrame.Remove			(this);
	xr_delete						(g_btnHint);
	xr_delete						(g_statHint);
	xr_delete						(m_startDialog);
	g_pGamePersistent->m_pMainMenu	= nullptr;
	
	xr_delete						(m_pGameSpyFull);

	xr_delete						(m_demo_info_loader);
	delete_data						(m_pMB_ErrDlgs);	
}

void CMainMenu::ReadTextureInfo()
{
	FS_FileSet fset;
	FS.file_list(fset, _game_config_, FS_ListFiles,"ui\\textures_descr\\*.xml");
	FS_FileSetIt fit	= fset.begin();
	FS_FileSetIt fit_e	= fset.end();

	for( ;fit!=fit_e; ++fit)
	{
    	string_path	fn1, fn2,fn3;
        _splitpath	((*fit).name.c_str(),fn1,fn2,fn3,0);
		xr_strcat(fn3,".xml");

		CUITextureMaster::ParseShTexInfo(fn3);
	}
	if (pSettings->section_exist("texture_desc"))
	{
		shared_str itemsList = pSettings->r_string("texture_desc", "files");
		if (itemsList.size() == 0)
		{
			return;
		}
		int itemsCount = _GetItemCount(itemsList.c_str());

		string256 single_item;
		for (int i = 0; i < itemsCount; i++)
		{
			_GetItem(itemsList.c_str(), i, single_item);
			strcat(single_item, ".xml");
			CUITextureMaster::ParseShTexInfoLegacy(single_item);
		}
	}
}

extern ENGINE_API bool	bShowPauseString;
extern bool				IsGameTypeSingle();
static xr_string StrMainMenu = g_pStringTable->translate("st_discord_menu").c_str();

void CMainMenu::Activate	(bool bActivate)
{
	if (	!!m_Flags.test(flActive) == bActivate)		return;
	if (	m_Flags.test(flGameSaveScreenshot)	)		return;
	if (	(m_screenshotFrame == Device.dwFrame)	||
		(m_screenshotFrame == Device.dwFrame-1) ||
		(m_screenshotFrame == Device.dwFrame+1))	return;

	bool b_is_single				= IsGameTypeSingle();

	if(g_dedicated_server && bActivate) return;

	if(bActivate)
	{
		GGamepadService->ClearTriggerEffect(true);
		GGamepadService->ClearTriggerEffect(false);

		b_shniaganeed_pp			= true;
		Device.Pause				(true, false, true, "mm_activate1");
		m_Flags.set					(flActive|flNeedChangeCapture,true);

		m_Flags.set					(flRestoreCursor,GetUICursor().IsVisible());

		if(!ReloadUI())				return;

		m_Flags.set					(flRestoreConsole,Console->bVisible);

		if(b_is_single)	m_Flags.set	(flRestorePause,Device.Paused());

		Console->Hide				();


		if(b_is_single)
		{
			m_Flags.set					(flRestorePauseStr, bShowPauseString);
			bShowPauseString			= false;
			if(!m_Flags.test(flRestorePause))
				Device.Pause			(true, true, false, "mm_activate2");
		}

		if(g_pGameLevel)
		{
			if(b_is_single){
				Device.seqFrame.Remove		(g_pGameLevel);
			}
			Device.seqRender.Remove			(g_pGameLevel);
			CCameraManager::ResetPP			();
		}
		
		Device.seqRender.Add				(this, UI_MAIN_MENU); // 1-console 2-cursor 3-tutorial
		//Console->Execute					("stat_memory");

		g_Discord.SetPhase(StrMainMenu);
	}else{
		m_deactivated_frame					= Device.dwFrame;
		m_Flags.set							(flActive,				false);
		m_Flags.set							(flNeedChangeCapture,	true);

		Device.seqRender.Remove				(this);

		bool b = !!Console->bVisible;
		if(b){
			Console->Hide					();
		}

		IR_Release							();
		if(b){
			Console->Show					();
		}

		if(m_startDialog->IsShown())
			m_startDialog->HideDialog		();

		CleanInternals						();
		if(g_pGameLevel)
		{
			if(b_is_single){
				Device.seqFrame.Add			(g_pGameLevel);

			}
			Device.seqRender.Add			(g_pGameLevel);
		};
		if(m_Flags.test(flRestoreConsole))
			Console->Show			();

		if(b_is_single)
		{
			if(!m_Flags.test(flRestorePause))
				Device.Pause			(false, true, false, "mm_deactivate1");

			bShowPauseString			= m_Flags.test(flRestorePauseStr);
		}	

		if(m_Flags.test(flRestoreCursor))
			GetUICursor().Show			();

		Device.Pause					(false, true, true, "mm_deactivate2");

		if(m_Flags.test(flNeedVidRestart))
		{
			m_Flags.set			(flNeedVidRestart, false);
			Console->Execute	("vid_restart");
		}

		GamePersistent().SetDiscordStatus();
	}
}

bool CMainMenu::ReloadUI()
{
	if(m_startDialog)
	{
		if(m_startDialog->IsShown())
			m_startDialog->HideDialog		();
		CleanInternals						();
	}
	DLL_Pure* dlg = NEW_INSTANCE(TEXT2CLSID("MAIN_MNU"));
	if(!dlg) 
	{
		m_Flags.set				(flActive|flNeedChangeCapture,false);
		return false;
	}
	xr_delete					(m_startDialog);
	m_startDialog				= smart_cast<CUIDialogWnd*>(dlg);
	VERIFY						(m_startDialog);
	m_startDialog->m_bWorkInPause= true;
	m_startDialog->ShowDialog	(true);

	m_activatedScreenRatio.set((float)Device.TargetWidth, (float)Device.TargetHeight);
	return true;
}

bool CMainMenu::IsActive()
{
	return !!m_Flags.test(flActive);
}

bool CMainMenu::CanSkipSceneRendering()
{
	return IsActive() && !m_Flags.test(flGameSaveScreenshot);
}

//IInputReceiver
static int mouse_button_2_keys []	=	{MOUSE_1,MOUSE_2,MOUSE_3, MOUSE_4 , MOUSE_5 };
void	CMainMenu::IR_OnMousePress				(int btn)	
{	
	if(!IsActive()) return;

	IR_OnKeyboardPress(mouse_button_2_keys[btn]);
};

void	CMainMenu::IR_OnMouseRelease(int btn)	
{
	if(!IsActive()) return;

	IR_OnKeyboardRelease(mouse_button_2_keys[btn]);
};

void	CMainMenu::IR_OnMouseHold(int btn)	
{
	if(!IsActive()) return;

	IR_OnKeyboardHold(mouse_button_2_keys[btn]);

};

void	CMainMenu::IR_OnMouseMove(int x, int y)
{
	if(!IsActive()) return;
	CDialogHolder::IR_UIOnMouseMove(x, y);
};

void	CMainMenu::IR_OnMouseStop(int x, int y)
{
};

void CMainMenu::IR_OnMouseWheel(int direction)
{
	if (!IsActive())
	{
		return;
	}

	CDialogHolder::IR_UIOnMouseWheel(direction);
}

void CMainMenu::IR_OnKeyboardPress(int dik)
{
	if (!IsActive()) 
		return;
	
	if (is_binded(kCONSOLE, dik) && !EngineExternal()[EEngineExternalSystem::DisableConsole])
	{
		Console->Show();
		return;
	}
	
	if (SDL_SCANCODE_F12 == dik)
	{
		Render->Screenshot();
		return;
	}

	CDialogHolder::IR_UIOnKeyboardPress(dik);
};

void	CMainMenu::IR_OnKeyboardRelease			(int dik)
{
	if(!IsActive()) return;
	
	CDialogHolder::IR_UIOnKeyboardRelease(dik);
};

void	CMainMenu::IR_OnKeyboardHold(int dik)	
{
	if(!IsActive()) return;
	
	CDialogHolder::IR_UIOnKeyboardHold(dik);
};

void CMainMenu::IR_GamepadKeyPress(int id)
{
	if (!IsActive()) 
		return;

	CDialogHolder::IR_UIOnGamepadKeyPress(id);
}

void CMainMenu::IR_GamepadKeyHold(int id)
{
	if (!IsActive())
		return;

	CDialogHolder::IR_UIOnGamepadKeyHold(id);
}

void CMainMenu::IR_GamepadUpdateStick(int id, Fvector2 value)
{
	if (!IsActive()) 
		return;

	CDialogHolder::IR_UIOnGamepadUpdateStick(id, value);
}

void	CMainMenu::IR_OnGyroscopeMove(Fvector3 value)
{
	if (!IsActive())
	{
		return;
	}
	CDialogHolder::IR_UIOnGyroscopeMove(value);
};

void	CMainMenu::IR_OnTouchpadMove(Fvector2 value)
{
	if (!IsActive())
	{
		return;
	}
	CDialogHolder::IR_UIOnTouchpadMove(value);
};

bool CMainMenu::OnRenderPPUI_query()
{
	return IsActive() && !m_Flags.test(flGameSaveScreenshot) && b_shniaganeed_pp;
}


extern UI_API  void draw_wnds_rects();
void CMainMenu::OnRender	()
{
	if(m_Flags.test(flGameSaveScreenshot))
		return;

	if(g_pGameLevel)
		Render->Calculate			();

	Render->Render				();
	if(!OnRenderPPUI_query())
	{
		DoRenderDialogs();
		UI().RenderFont();
		draw_wnds_rects();
	}
}

void CMainMenu::OnRenderPPUI_main	()
{
	if(!IsActive()) return;

	if(m_Flags.test(flGameSaveScreenshot))
		return;

	UI().pp_start();

	if(OnRenderPPUI_query())
	{
		DoRenderDialogs();
		UI().RenderFont();
	}

	UI().pp_stop();

	commiter_font->SetAligment(CGameFont::alRight);
	commiter_font->SetHeight(0.022f);
	commiter_font->SetColor(color_rgba(245, 245, 220, 255));
	commiter_font->SetOutline(true);
	commiter_font->SetOutlineColor(color_rgba(0, 0, 0, 255 / 2));
	commiter_font->Out(Device.TargetWidth - pCGameFont->GetHeight(), (Device.TargetHeight - pCGameFont->GetHeight()), "%s " _VER " Branch[" _BRANCH "] Hash[" _HASH "] Platform [%s]", "IX-Ray", EngineExternal().GetCurrentPlatformFullName());
	
	pCGameFont->OnRender();
	commiter_font->OnRender();
}

void CMainMenu::OnRenderPPUI_PP	()
{
	if ( !IsActive() ) return;

	if(m_Flags.test(flGameSaveScreenshot))	return;

	UI().pp_start();
	
	xr_vector<CUIWindow*>::iterator it = m_pp_draw_wnds.begin();
	for(; it!=m_pp_draw_wnds.end();++it)
	{
		(*it)->Draw();
	}
	UI().pp_stop();
}
/*
void CMainMenu::StartStopMenu(CUIDialogWnd* pDialog, bool bDoHideIndicators)
{
	pDialog->m_bWorkInPause = true;
	CDialogHolder::StartStopMenu(pDialog, bDoHideIndicators);
}*/

//pureFrame
void CMainMenu::OnFrame()
{
	if (m_Flags.test(flNeedChangeCapture))
	{
		m_Flags.set					(flNeedChangeCapture,false);
		if (m_Flags.test(flActive))	IR_Capture();
		else						IR_Release();
	}
	CDialogHolder::OnFrame		();


	if (IsGameSaveScreenshotActive() && !HasPendingGameSaveScreenshots() && Device.dwFrame > m_screenshotFrame)
	{
		CancelPendingGameSaveScreenshots();
	}

	if(IsActive() || m_sPDProgress.IsInProgress)
	{
		m_pGameSpyFull->Update();
	}

	if(IsActive())
	{
		CheckForErrorDlg();
		Fvector2 newRatio	= Fvector2().set((float)Device.TargetWidth, (float)Device.TargetHeight);
		if(!newRatio.similar(m_activatedScreenRatio))
		{
			ReloadUI();
			m_startDialog->SendMessage(m_startDialog, MAIN_MENU_RELOADED, nullptr);
		}
	}
}

void CMainMenu::OnDeviceCreate()
{
}


void CMainMenu::Screenshot(IRender_interface::ScreenshotMode Mode, const char* Name)
{
	if (Mode != IRender_interface::SM_FOR_GAMESAVE)
	{
		::Render->Screenshot(Mode, Name);
		return;
	}

	if (!Name || !*Name)
	{
		return;
	}

	const bool NeedsFrame = PendingGameSaveScreenshots.empty();
	PendingGameSaveScreenshots.emplace_back(Name);
	if (!m_Flags.test(flGameSaveScreenshot))
	{
		m_Flags.set(flGameSaveScreenshot, true);
		if (g_pGameLevel && m_Flags.test(flActive))
		{
			Device.seqFrame.Add(g_pGameLevel);
			Device.seqRender.Add(g_pGameLevel);
		}
		m_Flags.set(flRestoreConsole, Console->bVisible);
		Console->Hide();
	}
	if (NeedsFrame)
	{
		m_screenshotFrame = Device.dwFrame + 1;
	}
}

void CMainMenu::SubmitGameSaveScreenshots()
{
	if (!HasPendingGameSaveScreenshots() || Device.dwFrame < m_screenshotFrame)
	{
		return;
	}

	// The renderer stages the old world's pixels at the end of this render phase.
	for (const auto& Name : PendingGameSaveScreenshots)
	{
		::Render->Screenshot(IRender_interface::SM_FOR_GAMESAVE, Name.c_str());
	}
	PendingGameSaveScreenshots.clear();
	m_screenshotFrame = Device.dwFrame;
}

void CMainMenu::CancelPendingGameSaveScreenshots()
{
	if (!m_Flags.test(flGameSaveScreenshot))
	{
		return;
	}

	m_Flags.set(flGameSaveScreenshot, false);
	m_screenshotFrame = u32(-1);
	PendingGameSaveScreenshots.clear();
	if (g_pGameLevel && m_Flags.test(flActive))
	{
		Device.seqFrame.Remove(g_pGameLevel);
		Device.seqRender.Remove(g_pGameLevel);
	}
	if (m_Flags.test(flRestoreConsole))
	{
		Console->Show();
	}
}

void CMainMenu::RegisterPPDraw(CUIWindow* w)
{
	UnregisterPPDraw				(w);
	m_pp_draw_wnds.push_back		(w);
}

void CMainMenu::UnregisterPPDraw				(CUIWindow* w)
{
	m_pp_draw_wnds.erase(
		std::remove(
			m_pp_draw_wnds.begin(),
			m_pp_draw_wnds.end(),
			w
		),
		m_pp_draw_wnds.end()
	);
}

void CMainMenu::SetErrorDialog					(EErrorDlg ErrDlg)	
{ 
	m_NeedErrDialog = ErrDlg;
};

void CMainMenu::CheckForErrorDlg()
{
	if (m_NeedErrDialog == ErrNoError)	return;
	m_pMB_ErrDlgs[m_NeedErrDialog]->ShowDialog(false);
	m_NeedErrDialog						= ErrNoError;
};

void CMainMenu::SwitchToMultiplayerMenu()
{
	m_startDialog->Dispatch				(2,1);
};

void CMainMenu::DestroyInternal(bool bForce)
{
	if (!m_startDialog)
	{
		return;
	}
	if (IsActive())
	{
		if (!bForce)
		{
			return;
		}
		// Async loading can destroy the menu while it still owns input and render callbacks.
		Activate(false);
		if (IsActive())
		{
			return;
		}
	}
	if (m_deactivated_frame < Device.dwFrame + 4 || bForce)
	{
		CleanInternals();
		xr_delete(m_startDialog);
	}
}

void CMainMenu::OnNewPatchFound(const char* VersionName, const char* URL)
{
	if (m_sPDProgress.IsInProgress) return;
	
	if (m_pMB_ErrDlgs[NewPatchFound])	
	{
		delete_data(m_pMB_ErrDlgs[NewPatchFound]);
		m_pMB_ErrDlgs[NewPatchFound] = nullptr;
	}
	if (!m_pMB_ErrDlgs[NewPatchFound])
	{
		INIT_MSGBOX(m_pMB_ErrDlgs[NewPatchFound], "msg_box_new_patch");

		shared_str tmpText;
		tmpText.printf(m_pMB_ErrDlgs[NewPatchFound]->GetText(), VersionName, URL);
		m_pMB_ErrDlgs[NewPatchFound]->SetText(*tmpText);		
	}
	m_sPatchURL = URL;
	
	Register						(m_pMB_ErrDlgs[NewPatchFound]);
	m_pMB_ErrDlgs[NewPatchFound]->AddCallbackStr	("button_yes", MESSAGE_BOX_YES_CLICKED, CUIWndCallback::void_function(this, &CMainMenu::OnDownloadPatch));
	m_pMB_ErrDlgs[NewPatchFound]->ShowDialog(false);
};

void CMainMenu::OnNoNewPatchFound()
{
	m_pMB_ErrDlgs[NoNewPatch]->ShowDialog(false);
}

void CMainMenu::OnDownloadPatch(CUIWindow*, void*)
{
#ifdef IXR_WINDOWS
	CGameSpy_Available GSA;
	shared_str result_string;
	if (!GSA.CheckAvailableServices(result_string))
	{
		Msg(*result_string);
		return;
	};
	
	const char* fileName = *m_sPatchURL;
	if (!fileName) return;

	string4096 FilePath = "";
	char* FileName = nullptr;
	GetFullPathNameA(fileName, 4096, FilePath, &FileName);

	string_path		fname;
	if (FS.path_exist("$downloads$"))
	{
		FS.update_path(fname, "$downloads$", FileName);
		m_sPatchFileName = fname;
	}
	else
		m_sPatchFileName.printf	("downloads\\%s", FileName);	
	
	m_sPDProgress.IsInProgress	= true;
	m_sPDProgress.Progress		= 0;
	m_sPDProgress.FileName		= m_sPatchFileName;
	m_sPDProgress.Status		= "";

	m_pGameSpyFull->GetGameSpyHTTP()->DownloadFile(*m_sPatchURL, *m_sPatchFileName);
#endif
}

void	CMainMenu::OnDownloadPatchError()
{
	m_sPDProgress.IsInProgress	= false;
	m_pMB_ErrDlgs[PatchDownloadError]->ShowDialog(false);
};

void	CMainMenu::OnDownloadPatchSuccess			()
{
	m_sPDProgress.IsInProgress	= false;
	
	m_pMB_ErrDlgs[PatchDownloadSuccess]->ShowDialog(false);
}

void	CMainMenu::OnSessionTerminate				(const char* reason)
{
	if ( m_NeedErrDialog == SessionTerminate && (Device.dwTimeGlobal - m_start_time) < 8000 )
		return;

	m_start_time = Device.dwTimeGlobal;
	const char* str = g_pStringTable->translate("ui_st_kicked_by_server").c_str();
	string256 text;

	if ( reason && xr_strlen(reason) && reason[0] == '@' )
	{
		xr_strconcat(text, reason + 1 );
	}
	else
	{
		xr_strconcat(text, str, " ", reason );
	}
	
	m_pMB_ErrDlgs[SessionTerminate]->SetText(g_pStringTable->translate(text).c_str());
	SetErrorDialog(CMainMenu::SessionTerminate);
}

void	CMainMenu::OnLoadError				(const char* module)
{
	const char* str = g_pStringTable->translate("ui_st_error_loading").c_str();
	string1024 Text;
	xr_strconcat(Text,str," ");
	xr_strcat(Text,sizeof(Text),module);
	m_pMB_ErrDlgs[LoadingError]->SetText(Text);
	SetErrorDialog(CMainMenu::LoadingError);
}

void	CMainMenu::OnDownloadPatchProgress			(u64 bytesReceived, u64 totalSize)
{
	m_sPDProgress.Progress = (float(bytesReceived)/float(totalSize))*100.0f;
};

extern ENGINE_API string512  g_sLaunchOnExit_app;
extern ENGINE_API string512  g_sLaunchOnExit_params;
extern ENGINE_API string_path	g_sLaunchWorkingFolder;
void	CMainMenu::OnRunDownloadedPatch			(CUIWindow*, void*)
{
	xr_strcpy					(g_sLaunchOnExit_app,*m_sPatchFileName);
	xr_strcpy					(g_sLaunchOnExit_params,"");
	xr_strcpy					(g_sLaunchWorkingFolder, "");
	Console->Execute		("quit");
}

void CMainMenu::CancelDownload()
{
	m_pGameSpyFull->GetGameSpyHTTP()->StopDownload();
	m_sPDProgress.IsInProgress	= false;
}

void CMainMenu::SetNeedVidRestart()
{
	m_Flags.set(flNeedVidRestart,true);
}

void CMainMenu::OnDeviceReset()
{
	if(IsActive() && g_pGameLevel)
		SetNeedVidRestart();
}

// -------------------------------------------------------------------------------------------------

const char* AddHyphens( const char* c )
{
	static string64 buf;

	u32 sz = xr_strlen(c);
	u32 j = 0; 

	for ( u32 i = 1; i <= 3; ++i )
	{
		buf[i*5 - 1] = '-';
	}

	for ( u32 i = 0; i < sz; ++i )
	{
		j = i + iFloor(i/4.0f);
		buf[j] = c[i];		
	}
	buf[sz + iFloor(sz/4.0f)] = 0;

	return buf;
}

const char* DelHyphens( const char* c )
{
	static string64 buf;

	u32 sz = xr_strlen( c );
	u32 sz1 = std::min( iFloor(sz/4.0f), 3 );

	u32 j = 0; 
	for ( u32 i = 0; i < sz - sz1; ++i )
	{
		j = i + iFloor( i/4.0f );
		buf[i] = c[j];		
	}
	buf[sz - sz1] = 0;
	
	return buf;
}

//extern	int VerifyClientCheck(const char *key, unsigned short cskey);

bool CMainMenu::IsCDKeyIsValid()
{
	return true;
}

bool		CMainMenu::ValidateCDKey					()
{
	if (IsCDKeyIsValid()) return true;
	SetErrorDialog(CMainMenu::ErrCDKeyInvalid);
	return false;
}

void		CMainMenu::Show_CTMS_Dialog				()
{
	if (!m_pMB_ErrDlgs[ConnectToMasterServer]) return;
	if (m_pMB_ErrDlgs[ConnectToMasterServer]->IsShown()) return;
	m_pMB_ErrDlgs[ConnectToMasterServer]->ShowDialog(false);
}

void		CMainMenu::Hide_CTMS_Dialog()
{
	if (!m_pMB_ErrDlgs[ConnectToMasterServer]) return;
	if (!m_pMB_ErrDlgs[ConnectToMasterServer]->IsShown()) return;
	m_pMB_ErrDlgs[ConnectToMasterServer]->HideDialog();
}

void CMainMenu::OnConnectToMasterServerOkClicked(CUIWindow*, void*)
{
	Hide_CTMS_Dialog();
}

const char* CMainMenu::GetGSVer()
{
	static string256	buff;
	if(m_pGameSpyFull && Engine.External.hGameSpy != 0)
	{
		xr_strcpy(buff, m_pGameSpyFull->GetGameVersion());
	}
	else
	{
		xr_strcpy(buff, "1.6.02");
	}

	return buff;
}

const char* CMainMenu::GetPlayerName()
{
	string512 name;
	GetPlayerName_FromRegistry( name, sizeof(name) );
	m_player_name = name;
	return m_player_name.c_str();
}

const char* CMainMenu::GetCDKeyFromRegistry()
{
	string512 key;
	GetCDKey_FromRegistry( key );
	m_cdkey._set( key );
	return m_cdkey.c_str();
}

void CMainMenu::Show_DownloadMPMap(const char* text, const char* url)
{
	VERIFY( m_pMB_ErrDlgs[DownloadMPMap] );

	m_downloaded_mp_map_url._set( url );

	m_pMB_ErrDlgs[DownloadMPMap]->SetText(text);
	m_pMB_ErrDlgs[DownloadMPMap]->SetTextEditURL(url);

	m_pMB_ErrDlgs[DownloadMPMap]->ShowDialog(false);
}

void CMainMenu::OnDownloadMPMap_CopyURL(CUIWindow* w, void* d)
{
	const char* url = m_downloaded_mp_map_url.c_str();
	os_clipboard::copy_to_clipboard( url );
}

void CMainMenu::OnDownloadMPMap(CUIWindow* w, void* d)
{
#ifdef XR_MP_BUILD
	const char* url = m_downloaded_mp_map_url.c_str();
	string256 params = {};
	xr_strconcat(params, "/C start ", url);
	ShellExecuteA(0, "open", "cmd.exe", params, nullptr, SW_SHOW);
#endif
}

demo_info const * CMainMenu::GetDemoInfo(const char* file_name)
{
	if (!m_demo_info_loader)
	{
		m_demo_info_loader = new demo_info_loader();
	}
	return m_demo_info_loader->get_demofile_info(file_name);
}

void CMainMenu::ReloadLegend()
{
	m_startDialog->Dispatch(1, 1);
};
