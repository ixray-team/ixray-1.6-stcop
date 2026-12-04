#include "StdAfx.h"
#include "Level.h"
#include "Level_Bullet_Manager.h"
#include "xrServer.h"
#include "game_cl_base.h"
#include "xrMessages.h"
#include "xrGameSpyServer.h"
#include "../xrEngine/x_ray.h"
#include "../xrEngine/device.h"
#include "../xrEngine/IGame_Persistent.h"
#include "GamePersistent.h"
#include "LevelStartInfo.h"
#include "MainMenu.h"
#include "../xrEngine/XR_IOConsole.h"
#include "MainMenu.h"
#include "../xrEngine/string_table.h"
#include "UIGameCustom.h"
#include "ui/UICDkey.h"
#include "object_factory.h"
#include "../xrCore/StackTrace/StackTrace.h"

// lua to cpp
#include "ScriptsSubsystems/Condlist/script_xr_conditions.h"
#include "ScriptsSubsystems/Condlist/script_xr_effects.h"
#include "ScriptsSubsystems/Condlist/script_xr_logic.h"

extern XRCORE_API bool g_allow_heap_min;

shared_str CLevel::OpenDemoFile(const char* demo_file_name)
{
	PrepareToPlayDemo(demo_file_name);
	return m_demo_server_options;
}
void CLevel::net_StartPlayDemo()
{
	net_Start(m_demo_server_options.c_str(), "localhost");
}

bool CLevel::net_Start	( const char* op_server, const char* op_client )
{
	PROF_EVENT("CLevel::net_Start");
	object_factory();
	WorldTeardown = false;

	net_start_result_total				= true;

	if (!LevelDesc.Parallel)
		pApp->LoadBegin				();

	string64	player_name;
	GetPlayerName_FromRegistry( player_name, sizeof(player_name) );

	if ( xr_strlen(player_name) == 0 )
	{
		xr_strcpy( player_name, xr_strlen(Core.UserName) ? Core.UserName : Core.CompName );
	}
	VERIFY( xr_strlen(player_name) );

	//make Client Name if options doesn't have it
	const char*	NameStart	= strstr(op_client,"/name=");
	if (!NameStart)
	{
		string512 tmp;
		xr_strcpy(tmp, op_client);
		xr_strcat(tmp, "/name=");
		xr_strcat(tmp, player_name);
		m_caClientOptions			= tmp;
	} else {
		string1024	ret="";
		const char*		begin	= NameStart + xr_strlen("/name="); 
		sscanf			(begin, "%1023[^/]",ret);
		if (!xr_strlen(ret))
		{
			string1024 tmpstr;
			xr_strcpy(tmpstr, op_client);
			*(strstr(tmpstr, "name=")+5) = 0;
			xr_strcat(tmpstr, player_name);
			const char* ptmp = strstr(strstr(op_client, "name="), "/");
			if (ptmp)
				xr_strcat(tmpstr, ptmp);
			m_caClientOptions = tmpstr;
		}
		else
		{
			m_caClientOptions			= op_client;
		};
	};
	m_caServerOptions			    = op_server;
	SetDirectConnection(UseDirectConnection());
	//---------------------------------------------------------------------
	if (!IsDemoPlay())
	{
		const char* pdemosave = strstr(op_client, "/mpdemosave=");
		bool is_single = m_caServerOptions.size() != 0 ? 
			(strstr(m_caServerOptions.c_str(), "single") != nullptr) :
			false;
		int save_demo = DemoSave;
		if (pdemosave != nullptr)
		{
			sscanf(pdemosave, "/mpdemosave=%d", &save_demo);
		}
		if (!is_single && save_demo)
		{
			PrepareToSaveDemo();
		}
	}
	//---------------------------------------------------------------------------
	if (!loading_save_timer_started && !LevelDesc.Parallel) {
		loading_save_timer.Start();
		loading_save_timer_started = true;
		Msg("* Game Loading Timer: Started from net_Start");
	}

	if (LevelDesc.Parallel)
	{
		// Parallel (viewer-driven) session: keep the stock stages, in the stock
		// order (net_start4's queue surgery inlined), but let the owner pump them.
		SandboxStages.clear();
		SandboxStages.reserve(12);
		SandboxStages.push_back(xr_make_delegate(this, &CLevel::net_start1));
		SandboxStages.push_back(xr_make_delegate(this, &CLevel::net_start2));
		SandboxStages.push_back(xr_make_delegate(this, &CLevel::net_start3));
		SandboxStages.push_back(xr_make_delegate(this, &CLevel::net_start_client1));
		SandboxStages.push_back(xr_make_delegate(this, &CLevel::net_start_client2));
		SandboxStages.push_back(xr_make_delegate(this, &CLevel::net_start_client3));
		SandboxStages.push_back(xr_make_delegate(this, &CLevel::net_start_client4));
		SandboxStages.push_back(xr_make_delegate(this, &CLevel::net_start_client5));
		SandboxStages.push_back(xr_make_delegate(this, &CLevel::net_start_client6));
		SandboxStages.push_back(xr_make_delegate(this, &CLevel::net_start5));
		SandboxStages.push_back(xr_make_delegate(this, &CLevel::net_start6));
		SandboxStageIndex = 0;
		return net_start_result_total;
	}

	g_loading_events.push_back	(LOADING_EVENT(this,&CLevel::net_start1));
	g_loading_events.push_back	(LOADING_EVENT(this,&CLevel::net_start2));
	g_loading_events.push_back	(LOADING_EVENT(this,&CLevel::net_start3));
	g_loading_events.push_back	(LOADING_EVENT(this,&CLevel::net_start4));
	g_loading_events.push_back	(LOADING_EVENT(this,&CLevel::net_start5));
	g_loading_events.push_back	(LOADING_EVENT(this,&CLevel::net_start6));

	return net_start_result_total;
}

shared_str level_version(const shared_str &server_options);
shared_str level_name(const shared_str &server_options);
bool CLevel::net_start1				()
{
	PROF_EVENT("CLevel::net_start1");
	GamePersistent().IsLoadTipShown = false;
	shared_str TipLevelName;
	if (!g_dedicated_server && LevelStartInfo::Find(g_pGamePersistent->m_game_params, TipLevelName))
	{
		GamePersistent().ShowLoadTip(TipLevelName, true);
	}

	// Start client and server if need it
	if (m_caServerOptions.size())
	{
		g_pGamePersistent->SetLoadStageTitle("st_server_starting");

		typedef IGame_Persistent::params params;
		params							&p = g_pGamePersistent->m_game_params;
		// Connect
		if (!xr_strcmp(p.m_game_type,"single"))
		{
			Server					= new xrServer();
		} else
		{
			g_allow_heap_min		= false;
			Server					= new xrGameSpyServer();
		}
		Server->SetDirectConnection(UseDirectConnection());
		SetDirectConnection(UseDirectConnection());

		if (xr_strcmp(p.m_alife,"alife"))
		{
			shared_str l_ver			= game_sv_GameState::parse_level_version(m_caServerOptions);

			map_data.m_name				= game_sv_GameState::parse_level_name(m_caServerOptions);

			if (!g_dedicated_server && !LevelDesc.Parallel)
				g_pGamePersistent->LoadTitle(true, map_data.m_name);

			int							id = pApp->Level_ID(map_data.m_name.c_str(), l_ver.c_str(), true);

			if (id<0) {
				Msg("! Can't find level: %s", map_data.m_name.c_str());
				net_start_result_total	= false;
				return true;
			}
		}
	} else
	{
		g_allow_heap_min = false;
	}
	return true;
}

bool g_MtAsyncLoad = true;

void CLevel::ConnectServer()
{
	PROF_EVENT("CLevel::ConnectServer");
	GameDescriptionData game_descr;
	try
	{
		m_connect_server_err = Server->Connect(m_caServerOptions, game_descr, this);
	}
	catch (const std::exception& error)
	{
		Msg("! Failed to connect server: %s", error.what());
		xrLogger::FlushLog();
		m_connect_server_err = xrServer::ErrConnect;
	}
	catch (...)
	{
		Msg("! Failed to connect server: unknown exception");
		xrLogger::FlushLog();
		m_connect_server_err = xrServer::ErrConnect;
	}
	if (m_connect_server_err != xrServer::ErrNoError)
	{
		extern void WaitLevelLoad();
		WaitLevelLoad();
		net_start_result_total = false;
		Msg("! Failed to start server.");
		return;
	}
	Server->SLS_Default();
	map_data.m_name = Server->level_name(m_caServerOptions);
}

void CLevel::FinishConnectServer()
{
	if (net_start_result_total && !g_dedicated_server)
		g_pGamePersistent->LoadTitle(!GamePersistent().IsLoadTipShown, map_data.m_name);
}

bool CLevel::net_start2				()
{
	PROF_EVENT("CLevel::net_start2");
	if (!net_start_result_total || !m_caServerOptions.size())
	{
		return true;
	}

	if (!g_MtAsyncLoad || g_dedicated_server)
	{
		ConnectServer();
		FinishConnectServer();
		return true;
	}

	if (!IsAsyncConnectStarted)
	{
		if (LevelDesc.Parallel)
		{
			ConnectServer();
			return true;
		}

		MainMenu()->DestroyInternal(true);
		IsAsyncConnectDone.store(false, std::memory_order_relaxed);
		IsAsyncConnectStarted = true;
		AsyncConnectTask.run([this]()
		{
			PROF_EVENT("CLevel::ConnectServer task");
			g_AppInfo.SetAsyncLoadThread(true);
			ConnectServer();
			g_AppInfo.SetAsyncLoadThread(false);
			IsAsyncConnectDone.store(true, std::memory_order_release);
		});
		return false;
	}

	CTimer FrameTimer;
	FrameTimer.Start();
	while (!IsAsyncConnectDone.load(std::memory_order_acquire) && FrameTimer.GetElapsed_ms() < 15)
	{
		Sleep(1);
	}

	if (!IsAsyncConnectDone.load(std::memory_order_acquire))
	{
		return false;
	}

	AsyncConnectTask.wait();
	IsAsyncConnectStarted = false;
	FinishConnectServer();
	return true;
}

bool CLevel::net_start3				()
{
	PROF_EVENT("CLevel::net_start3");
	if(!net_start_result_total) return true;
	//add server port if don't have one in options
	if (!strstr(m_caClientOptions.c_str(), "port=") && Server)
	{
		string64	PortStr;
		xr_sprintf(PortStr, "/port=%d", Server->GetPort());

		string4096	tmp;
		xr_strcpy(tmp, m_caClientOptions.c_str());
		xr_strcat(tmp, PortStr);

		m_caClientOptions = tmp;
	}
	//add password string to client, if don't have one
	if(m_caServerOptions.size()){
		if (strstr(m_caServerOptions.c_str(), "psw=") && !strstr(m_caClientOptions.c_str(), "psw="))
		{
			string64	PasswordStr = "";
			const char* PSW = strstr(m_caServerOptions.c_str(), "psw=") + 4;
			if (strchr(PSW, '/'))
				strncpy_s(PasswordStr, PSW, strchr(PSW, '/') - PSW);
			else
				xr_strcpy(PasswordStr, PSW);

			string4096	tmp;
			xr_sprintf(tmp, "%s/psw=%s", m_caClientOptions.c_str(), PasswordStr);
			m_caClientOptions = tmp;
		};
	};
	//setting players GameSpy CDKey if it comes from command line
	if (strstr(m_caClientOptions.c_str(), "/cdkey="))
	{
		string64 CDKey = {};
		const char* start = strstr(m_caClientOptions.c_str(),"/cdkey=") +xr_strlen("/cdkey=");
		sscanf			(start, "%63[^/]",CDKey);
		string128 cmd;
		xr_sprintf(cmd, "cdkey %s", _strupr(CDKey));
		Console->Execute			(cmd);
	}
	return true;
}

bool CLevel::net_start4				()
{
	PROF_EVENT("CLevel::net_start4");
	if(!net_start_result_total) return true;

	g_loading_events.pop_front();

	g_loading_events.push_front	(LOADING_EVENT(this,&CLevel::net_start_client6));
	g_loading_events.push_front	(LOADING_EVENT(this,&CLevel::net_start_client5));
	g_loading_events.push_front	(LOADING_EVENT(this,&CLevel::net_start_client4));
	g_loading_events.push_front	(LOADING_EVENT(this,&CLevel::net_start_client3));
	g_loading_events.push_front	(LOADING_EVENT(this,&CLevel::net_start_client2));
	g_loading_events.push_front	(LOADING_EVENT(this,&CLevel::net_start_client1));

	return false;
}

bool CLevel::net_start5				()
{
	PROF_EVENT("CLevel::net_start5");
	if (net_start_result_total)
	{
		if (game && game->local_player)
		{
			NET_Packet		NP;
			NP.w_begin		(M_CLIENTREADY);
			game->local_player->net_Export(NP, true);
			Send			(NP,net_flags(true,true));
		}
		else
		{
			Msg("! net_start5: no local player state (degraded load), skipping M_CLIENTREADY payload");
		}

		if (OnClient() && Server)
		{
			Server->SLS_Clear();
		};
	};
	return true;
}
bool CLevel::net_start6				()
{
	PROF_EVENT("CLevel::net_start6");
	//init bullet manager
	BulletManager().Clear		();
	BulletManager().Load		();

	if (!LevelDesc.Parallel)
		pApp->LoadEnd			();

	if(net_start_result_total){
		if (strstr(Core.Params,"-$")) {
			string512 buf;
			string256 cmd = {}, param = {};
			sscanf					(strstr(Core.Params,"-$")+2,"%255[^ ] %255[^ ] ",cmd,param);
			xr_strconcat(buf,cmd," ",param);
			Console->Execute		(buf);
		}
	}else{
		Msg				("! Failed to start client. Check the connection or level existance.");

		if (LevelDesc.Parallel)
		{
			// Parallel sessions are owned by their driver (viewer); never touch
			// g_pGameLevel or the main menu here.
			return true;
		}

		if (m_connect_server_err==xrServer::ErrConnect&&!UseDirectConnection() && !g_dedicated_server)
		{
			DEL_INSTANCE	(g_pGameLevel);
			Console->Execute("main_menu on");

			MainMenu()->SwitchToMultiplayerMenu();
		}
		else
		if (!map_data.m_map_loaded && map_data.m_name.size() && m_bConnectResult)	//if (map_data.m_name == "") - level not loaded, see CLevel::net_start_client3
		{
			string256 level_id_string = {};
			string256 dialog_string = {};
			const char* download_url = !!map_data.m_map_download_url ? map_data.m_map_download_url.c_str() : "";
			const char* tmp_map_ver = !!map_data.m_map_version ? map_data.m_map_version.c_str() : "";
			
			xr_strconcat(level_id_string, g_pStringTable->translate("st_level").c_str(), ":",
				map_data.m_name.c_str(), "(", tmp_map_ver, "). ");
			xr_strconcat(dialog_string, level_id_string, g_pStringTable->translate("ui_st_map_not_found").c_str());

			DEL_INSTANCE	(g_pGameLevel);
			Console->Execute("main_menu on");

			if	(!g_dedicated_server)
			{
				MainMenu()->SwitchToMultiplayerMenu();
				MainMenu()->Show_DownloadMPMap(dialog_string, download_url);
			}
		}
		else
		if (map_data.IsInvalidClientChecksum())
		{
			string256 level_id_string = {};
			string256 dialog_string = {};
			const char* download_url = !!map_data.m_map_download_url ? map_data.m_map_download_url.c_str() : "";
			const char* tmp_map_ver = !!map_data.m_map_version ? map_data.m_map_version.c_str() : "";

			xr_strconcat(level_id_string, g_pStringTable->translate("st_level").c_str(), ":",
				map_data.m_name.c_str(), "(", tmp_map_ver, "). ");
			xr_strconcat(dialog_string, level_id_string, g_pStringTable->translate("ui_st_map_data_corrupted").c_str());

			g_pGameLevel->net_Stop();
			DEL_INSTANCE	(g_pGameLevel);
			Console->Execute("main_menu on");
			if	(!g_dedicated_server)
			{
				MainMenu()->SwitchToMultiplayerMenu();
				MainMenu()->Show_DownloadMPMap(dialog_string, download_url);
			}
		}
		else
		{
			DEL_INSTANCE	(g_pGameLevel);
			Console->Execute("main_menu on");
		}

		return true;
	}

	if	(!g_dedicated_server)
	{
		if (CurrentGameUI())
			CurrentGameUI()->OnConnected();
	}

	return true;
}

void CLevel::InitializeClientGame	(NET_Packet& P)
{
	PROF_EVENT("CLevel::InitializeClientGame");
	string256 game_type_name;
	P.r_stringZ(game_type_name);
	if(game && !xr_strcmp(game_type_name, game->type_name()) )
		return;

	xr_delete(game);
#ifdef DEBUG
	Msg("- Game configuring : Started ");
#endif // #ifdef DEBUG
	CLASS_ID clsid			= game_GameState::getCLASS_ID(game_type_name,false);
	game					= smart_cast<game_cl_GameState*> ( NEW_INSTANCE ( clsid ) );
	game->set_type_name		(game_type_name);
	game->Init				();
	m_bGameConfigStarted	= true;

#if defined(IXRAY_USE_LUA_AND_CPP_IMPLEMENTATION) || \
	defined(IXRAY_USE_CPP_ONLY_IMPLEMENTATION)
	if (m_pScriptXRCondition)
	{
		m_pScriptXRCondition->initialize(this);
	}

	if (m_pScriptXREffects)
	{
		m_pScriptXREffects->initialize(this);
	}

	if (m_pScriptXRParser)
	{
		m_pScriptXRParser->initialize(this, m_pScriptXRCondition, m_pScriptXREffects);
	}
#endif

	if (!IsGameTypeSingle())
	{
		init_compression();
	}

	R_ASSERT				(Load_GameSpecific_After ());
}
#ifdef _WIN32
void SandboxLogStackTrace(EXCEPTION_POINTERS* ep)
{
	CONTEXT save = *ep->ContextRecord;
	for (const std::string& frame : StackTrace::BuildStackTrace(ep->ContextRecord, 64))
		Msg("! [sandbox]   %s", frame.c_str());
	*ep->ContextRecord = save;
	xrLogger::FlushLog();
}

static LONG LogStageCrash(EXCEPTION_POINTERS* ep, u32 stageIndex, u32 stageCount)
{
	Msg("! [sandbox] stage %u of %u crashed: code 0x%08lX at %p", stageIndex + 1, stageCount,
		ep->ExceptionRecord->ExceptionCode, ep->ExceptionRecord->ExceptionAddress);
	SandboxLogStackTrace(ep);
	return EXCEPTION_EXECUTE_HANDLER;
}
#endif

bool CLevel::PumpSandboxLoading()
{
	if (SandboxLoadingDone())
		return false;

	bool stageDone = false;
	xr_delegate<bool()>& stage = SandboxStages[SandboxStageIndex];
	const u32 stageIndex = SandboxStageIndex;
	Msg("* [sandbox] pump stage %u of %u", stageIndex + 1, unsigned(SandboxStages.size()));
#ifdef _WIN32
	__try
	{
		stageDone = stage();
	}
	__except (LogStageCrash(GetExceptionInformation(), stageIndex, u32(SandboxStages.size())))
	{
		net_start_result_total = false;
		SandboxStageIndex = u32(SandboxStages.size());
		return false;
	}
#else
	try
	{
		stageDone = stage();
	}
	catch (const std::exception& error)
	{
		Msg("! [sandbox] stage %u of %u failed: %s", stageIndex + 1, unsigned(SandboxStages.size()), error.what());
		net_start_result_total = false;
		SandboxStageIndex = u32(SandboxStages.size());
		return false;
	}
	catch (...)
	{
		Msg("! [sandbox] stage %u of %u failed with an unknown exception", stageIndex + 1, unsigned(SandboxStages.size()));
		net_start_result_total = false;
		SandboxStageIndex = u32(SandboxStages.size());
		return false;
	}
#endif
	Msg("* [sandbox] stage %u %s", stageIndex + 1, stageDone ? "done" : "waiting");
	if (stageDone)
		++SandboxStageIndex;
	return !SandboxLoadingDone();
}
