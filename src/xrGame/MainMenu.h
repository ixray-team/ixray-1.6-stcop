#pragma once

class CUIWindow;
class CUIDialogWnd;
class CUICursor;
class CUIMessageBoxEx;
class CGameSpy_HTTP;
class CGameSpy_Full;

class demo_info_loader;

#include "../xrEngine/IInputReceiver.h"
#include "../xrEngine/IGame_Persistent.h"
#include "../xrEngine/IGame_Menu.h"
#include "../../xrUI/Widgets/UIDialogHolder.h"
#include "../../xrUI/Widgets/UIWndCallback.h"
#include "../xrUI/ui_base.h"
#include "DemoInfo.h"

struct  Patch_Dawnload_Progress{
	bool		IsInProgress;
	float		Progress;
	shared_str	Status;
	shared_str	FileName;

	bool		GetInProgress	(){return IsInProgress;};
	float		GetProgress		(){return Progress;};
	const char*		GetStatus		(){return Status.c_str();};
	const char*		GetFlieName		(){return FileName.c_str();};
};

class CMainMenu :
	public IMainMenu,
	public IInputReceiver,
	public pureRender,
	public CDialogHolder,
	public CUIWndCallback,
	public CDeviceResetNotifier

{
	CUIDialogWnd*		m_startDialog;
	

	enum{
		flRestoreConsole	= (1<<0),
		flRestorePause		= (1<<1),
		flRestorePauseStr	= (1<<2),
		flActive			= (1<<3),
		flNeedChangeCapture	= (1<<4),
		flRestoreCursor		= (1<<5),
		flGameSaveScreenshot= (1<<6),
		flNeedVidRestart	= (1<<7),
	};
	Flags16			m_Flags;
	xr_vector<xr_string> PendingGameSaveScreenshots;
	u32				m_screenshotFrame;
	void						ReadTextureInfo		();


	xr_vector<CUIWindow*>				m_pp_draw_wnds;

	CGameSpy_Full*						m_pGameSpyFull;

	demo_info_loader*					m_demo_info_loader;

	CGameFont* pCGameFont;
	CGameFont* commiter_font;
public:
	enum	EErrorDlg 
	{
		ErrInvalidPassword,
		ErrInvalidHost,
		ErrSessionFull,
		ErrServerReject,
		ErrCDKeyInUse,
		ErrCDKeyDisabled,
		ErrCDKeyInvalid,
		ErrDifferentVersion,
		ErrGSServiceFailed,
		ErrMasterServerConnectFailed,
		NoNewPatch,
		NewPatchFound,
		PatchDownloadError,
		PatchDownloadSuccess,
		ConnectToMasterServer,
		SessionTerminate,
		LoadingError,
		DownloadMPMap,
		ErrMax,
		ErrNoError = ErrMax,
	};

	Patch_Dawnload_Progress		m_sPDProgress;
	Patch_Dawnload_Progress*	GetPatchProgress	() {return &m_sPDProgress;}
	void						CancelDownload		();
	
	CGameSpy_Full*						GetGS			()	{return m_pGameSpyFull;};
protected:
	EErrorDlg		m_NeedErrDialog;	
	u32				m_start_time;

	shared_str		m_sPatchURL;
	shared_str		m_sPatchFileName;
	shared_str		m_downloaded_mp_map_url;
	shared_str		m_player_name;
	shared_str		m_cdkey;
	
	xr_vector<CUIMessageBoxEx*>	m_pMB_ErrDlgs;
	bool			ReloadUI						();
public:
	u32				m_deactivated_frame;
	Fvector2		m_activatedScreenRatio;
	virtual void	DestroyInternal					(bool bForce);
					CMainMenu						();
	virtual			~CMainMenu						();

	virtual void	Activate						(bool bActive); 
	virtual	bool	IsActive						(); 
	virtual	bool	CanSkipSceneRendering			(); 

	virtual bool	IgnorePause						()	{return true;}


	virtual void	IR_OnMousePress					(int btn);
	virtual void	IR_OnMouseRelease				(int btn);
	virtual void	IR_OnMouseHold					(int btn);
	virtual void	IR_OnMouseMove					(int x, int y);
	virtual void	IR_OnMouseStop					(int x, int y);
	virtual void	IR_OnMouseWheel					(int direction)	;

	virtual void	IR_OnKeyboardPress				(int dik);
	virtual void	IR_OnKeyboardRelease			(int dik);
	virtual void	IR_OnKeyboardHold				(int dik);

	virtual void	IR_GamepadKeyPress				(int id);
	virtual void	IR_GamepadKeyHold				(int id);
	virtual void	IR_GamepadUpdateStick			(int id, Fvector2 value);
	virtual void	IR_OnGyroscopeMove				(Fvector3 value);
	virtual void	IR_OnTouchpadMove				(Fvector2 value);

	bool			OnRenderPPUI_query				();
	void			OnRenderPPUI_main				();
	void			OnRenderPPUI_PP					();

	virtual void			OnRender						();
	virtual void	_BCL	OnFrame							(void);

	virtual bool	UseIndicators					()						{return false;}

	virtual CDialogHolder* GetDialogHolder() override { return this; }
	void			OnDeviceCreate					();

	void			Screenshot						(IRender_interface::ScreenshotMode mode=IRender_interface::SM_NORMAL, const char* name = 0);
	bool IsGameSaveScreenshotActive() const { return m_Flags.test(flGameSaveScreenshot); }
	bool HasPendingGameSaveScreenshots() const { return !PendingGameSaveScreenshots.empty(); }
	void SubmitGameSaveScreenshots();
	void CancelPendingGameSaveScreenshots();
	virtual void	RegisterPPDraw					(CUIWindow* w) override;
	virtual void	UnregisterPPDraw				(CUIWindow* w) override;

	void			SetErrorDialog					(EErrorDlg ErrDlg);
	EErrorDlg		GetErrorDialogType				() const { return m_NeedErrDialog; } ;
	void			CheckForErrorDlg				();
	void			SwitchToMultiplayerMenu			();
	void			OnNewPatchFound					(const char* VersionName, const char* URL);
	void			OnNoNewPatchFound				();
	void  OnDownloadPatch					(CUIWindow*, void*);
	void  OnConnectToMasterServerOkClicked(CUIWindow*, void*);

	void			Show_DownloadMPMap				(const char* text, const char* url);
	void  OnDownloadMPMap_CopyURL			(CUIWindow*, void*);
	void  OnDownloadMPMap					(CUIWindow*, void*);

	void			OnSessionTerminate				(const char* reason);
	void			OnLoadError						(const char* module);
	void			OnDownloadPatchError			();
	void			OnDownloadPatchSuccess			();
	void			OnDownloadPatchProgress			(u64 bytesReceived, u64 totalSize);
	void  OnRunDownloadedPatch			(CUIWindow*, void*);
	void			Show_CTMS_Dialog				();
	void			Hide_CTMS_Dialog				();
	void			SetNeedVidRestart				();
	virtual void	OnDeviceReset					();
	const char*			GetGSVer						();

			bool	IsCDKeyIsValid					();
			bool	ValidateCDKey					();

	const char*			GetPlayerName					();
	const char*			GetCDKeyFromRegistry			();
	
	demo_info const *	GetDemoInfo					(const char* file_name);
	virtual void ReloadLegend();
};

extern CMainMenu*	MainMenu();