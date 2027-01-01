#include "StdAfx.h"
#include "DofManager.h"
#include "FlashlightBeam.h"
#include "EffectorNightVision.h"
#include "pch_script.h"
#include "../xrEngine/xr_ioc_cmd.h"
#include "../xrCore/CharConv.h"
#include "../xrEngine/CustomHUD.h"
#include "../FDemoRecord.h"
#include "../FDemoPlay.h"
#include "xrMessages.h"
#include "xrServer.h"
#include "Level.h"
#include "../xrCore/Kernel/EngineExternal.h"
#include "ai_debug.h"
#include "alife_simulator.h"
#include "game_cl_base.h"
#include "game_cl_single.h"
#include "Hit.h"
#include "PHDestroyable.h"
#include "BreakableObject.h"
#include "Explosive.h"
#include "Actor.h"
#include "Actor_Flags.h"
#include "Vehicles/Car/Car.h"
#include "game_sv_single.h"
#include "ExplosiveRocket.h"
#include "AnomalyZone.h"
#include "../xrScripts/script_engine.h"
#include "../xrScripts/script_engine_space.h"
#include "../xrScripts/script_process.h"
#include "xrServer_Objects.h"
#include "ui/UIMainIngameWnd.h"
#include "../xrPhysics/IPHWorld.h"
#include "../xrPhysics/PhysicsCommon.h"
#include "../xrEngine/string_table.h"
#include "autosave_manager.h"
#include "ai_space.h"
#include "ai/monsters/basemonster/base_monster.h"
#include "../xrEngine/date_time.h"
#include "ui/UIOptConCom.h"
#include "UIGameSP.h"
#include "ui/UIActorMenu.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include "zone_effector.h"
#include "GameTask.h"
#include "MainMenu.h"
#include "saved_game_wrapper.h"
#include "level_graph.h"
#include "cameralook.h"
#include "character_hit_animations_params.h"
#include "inventory_upgrade_manager.h"
#include "FreeMP/game_sv_freemp.h"
#include "ParticlesObject.h"
#include "Weapon.h"
#include "HUDCrosshair.h"
#include "gamespy/GameSpy_Full.h"
#include "../xrCore/discord/discord.h"
#include "../xrCore/FormatParsers/XML/xrXMLParser.h"
#include "ai_debug_variables.h"
#include "CharacterPhysicsSupport.h"
#include "../xrPhysics/console_vars.h"
#ifdef DEBUG
#	include "PHDebug.h"
#	include "ui/UIDebugFonts.h" 
#	include "game_graph.h"
#	include "CharacterPhysicsSupport.h"
#endif // DEBUG
#include "ui/UITradeWnd.h"
#include "ai_object_location.h"
#include "xrServer_Objects_ALife_Monsters.h"

string_path		g_last_saved_game;

#ifdef DEBUG
extern float air_resistance_epsilon;
#endif // #ifdef DEBUG

extern	u64		g_qwStartGameTime;
extern	u64		g_qwEStartGameTime;

ENGINE_API extern  float psHUD_FOV_def;
ENGINE_API extern  bool  ui_3d_cursor;
ENGINE_API extern  bool  g_3d_scopes;
extern	float	psSqueezeVelocity;
extern	int		psLUA_GCSTEP;

extern	int		x_m_x;
extern	int		x_m_z;
extern	bool	net_cl_inputguaranteed;
extern	bool	net_sv_control_hit;
extern	int		g_dwInputUpdateDelta;
#ifdef DEBUG
extern	bool	g_ShowAnimationInfo;
#endif // DEBUG
extern	bool	g_bShowHitSectors;
//extern	bool	g_bDebugDumpPhysicsStep	;
extern	ESingleGameDifficulty g_SingleGameDifficulty;
extern	UI_API bool	g_show_wnd_rect2;
//-----------------------------------------------------------
extern	float	g_fTimeFactor;
extern	bool	b_toggle_weapon_aim;

extern float	g_smart_cover_factor;
extern int		g_upgrades_log;
extern float	g_smart_cover_animation_speed_factor;

extern	bool	g_ai_use_old_vision;
float			g_aim_predict_time = 0;
int				g_keypress_on_start = 1;

extern	bool	g_fight_fast_respawn;

extern float g_bobbing_factor;
extern int g_camera_rig;
extern bool g_camera_anims;

extern ENGINE_API int m_look_cam_fp_zoom;

int m_iQuickSave = 0;
u32 m_iQuickSavesCount = 5;

xr_token quicksave_count_token[] =
{
	{ "1",	1 },
	{ "5",	5 },
	{ "10",	10 },
	{ "20",	20 },
	{ nullptr,	 0 }
};

u32 crosshair_mode = DEFAULT;
float crosshair_inertia_factor = .9f;

xr_token hud_crosshair_modes[] =
{
	{"default", DEFAULT},
	{"inertia", INERTIA},
	{"extended", EXTENDED},
	{nullptr, 0}
};

extern float	_delta_pos;
extern float	_delta_rot;
extern float g_Adjust3dIconValue;
extern bool g_Adjust3dIcon;

ENGINE_API extern float	g_console_sensitive;
extern	bool	g_b_COD_PickUpMode;

extern bool g_artefacts_on_hud;

u32 particles_workers_count = 1;

extern bool g_autosaves_enabled;
#include "DynamicAnomalies/DynamicAnomalyManager.h"
extern int g_autosaves_interval;

void register_mp_console_commands();
//-----------------------------------------------------------

bool	g_bCheckTime = false;
int		net_cl_inputupdaterate = 50;
#ifdef DEBUG_DRAW
Flags32	dbg_net_Draw_Flags = {};
#endif

#ifdef DEBUG
bool	g_bDebugNode = false;
u32		g_dwDebugNodeSource = 0;
u32		g_dwDebugNodeDest = 0;
extern	bool	g_bDrawFirstBulletCrosshair;

float	debug_on_frame_gather_stats_frequency = 0.f;
#endif
#ifdef DEBUG 
extern LPSTR	dbg_stalker_death_anim;
extern bool		death_anim_debug;
extern bool		dbg_imotion_draw_skeleton;
extern bool		dbg_imotion_draw_velocity;
extern bool		dbg_imotion_collide_debug;
extern float	dbg_imotion_draw_velocity_scale;
#endif
int g_AI_inactive_time = 0;
Flags32 g_uCommonFlags;
enum E_COMMON_FLAGS {
	flAiUseTorchDynamicLights = 1
};

CUIOptConCom g_OptConCom;

#ifndef PURE_ALLOC
#		define SEVERAL_ALLOCATORS
#endif // PURE_ALLOC

typedef void (*full_memory_stats_callback_type) ();
XRCORE_API full_memory_stats_callback_type g_full_memory_stats_callback;

static void full_memory_stats()
{
#ifdef IXR_WINDOWS
	PROF_EVENT("full_memory_stats");
	Memory.mem_compact();
	u32		_process_heap = mem_usage_impl((HANDLE)_get_heap_handle(), 0, 0);
#ifdef SEVERAL_ALLOCATORS
	u32		_render = ::Render->memory_usage();
#endif // SEVERAL_ALLOCATORS
	int		_eco_strings = (int)g_pStringContainer->stat_economy();
	int		_eco_smem = (int)g_pSharedMemoryContainer->stat_economy();
	u32		m_base = 0, c_base = 0, m_lmaps = 0, c_lmaps = 0;

	//if (Device.Resources)	Device.Resources->_GetMemoryUsage	(m_base,c_base,m_lmaps,c_lmaps);
	//	Resource check moved to m_pRender
	if (Device.m_pRender) Device.m_pRender->ResourcesGetMemoryUsage(m_base, c_base, m_lmaps, c_lmaps);

	log_vminfo();

	Msg("* [ D3D ]: textures[%d K]", (m_base + m_lmaps) / 1024);

#ifndef SEVERAL_ALLOCATORS
	Msg("* [x-ray]: process heap[%d K]", _process_heap / 1024);
#else // SEVERAL_ALLOCATORS
	Msg("* [x-ray]: process heap[%d K], render[%d K]", _process_heap / 1024, _render / 1024);
#endif // SEVERAL_ALLOCATORS

	Msg("* [x-ray]: economy: strings[%d K], smem[%d K]", _eco_strings / 1024, _eco_smem);
#endif
}

#ifndef MASTER_GOLD
class CCC_CarParticlesParentMotion final : public CCC_Float
{
public:
	CCC_CarParticlesParentMotion(const char* Name, float* Value, float Min, float Max)
		: CCC_Float(Name, Value, Min, Max)
	{
	}

	void Save(IWriter* F) override {}
};
#endif

class CCC_CarRepair : public IConsole_Command
{
public:
	CCC_CarRepair(const char* N) : IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
	}

	virtual void Execute(const char* args) override
	{
		CCar* car = (g_actor && g_actor->Holder()) ? g_actor->Holder()->cast_car() : nullptr;
		if (!car)
		{
			Msg("! rs_car_repair: sit in a car first");
			return;
		}

		car->ConsoleRepair();
		Msg("* Car repaired");
	}
};

class CCC_CarRefuel : public IConsole_Command
{
public:
	CCC_CarRefuel(const char* N) : IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
	}

	virtual void Execute(const char* args) override
	{
		CCar* car = (g_actor && g_actor->Holder()) ? g_actor->Holder()->cast_car() : nullptr;
		if (!car)
		{
			Msg("! rs_car_refuel: sit in a car first");
			return;
		}

		car->ConsoleRefuel();
		Msg("* Car refueled");
	}
};

class CarRechargeCommand final : public IConsole_Command
{
public:
	explicit CarRechargeCommand(const char* Name)
		: IConsole_Command(Name)
	{
		bEmptyArgsHandled = true;
	}

	void Execute(const char*) override
	{
		CCar* Car = (g_actor && g_actor->Holder()) ? g_actor->Holder()->cast_car() : nullptr;
		if (!Car)
		{
			Msg("! rs_car_recharge: sit in a car first");
			return;
		}

		if (!Car->SetBatteryCharge(1.f))
		{
			Msg("! rs_car_recharge: battery simulation is disabled for this car");
			return;
		}

		Msg("* Car battery recharged");
	}
};

class CCC_MemStats : public IConsole_Command
{
public:
	CCC_MemStats(const char* N) : IConsole_Command(N) {
		bEmptyArgsHandled = true;
		g_full_memory_stats_callback = &full_memory_stats;
	};

	virtual void Execute(const char* args) override
	{
		//full_memory_stats();
	}
};

// console commands
class CCC_GameDifficulty : public CCC_Token {
public:
	CCC_GameDifficulty(const char* N) : CCC_Token(N, (u32*)&g_SingleGameDifficulty, difficulty_type_token) {};

	virtual void Execute(const char* args) override
	{
		CCC_Token::Execute(args);
		if (g_pGameLevel && Level().game) {
			//#ifndef	DEBUG
			if (!IsGameTypeSingle()) {
				Msg("For this game type difficulty level is disabled.");
				return;
			};
			//#endif

			game_cl_Single* game = Level().game->cast_game_cl_single();
			VERIFY(game);
			game->OnDifficultyChanged();
		}
	}

	virtual void	Info(TInfo& I) override
	{
		xr_strcpy(I, "game difficulty");
	}
};

#ifdef DEBUG
class CCC_ALifePath : public IConsole_Command {
public:
	CCC_ALifePath(const char* N) : IConsole_Command(N) { };

	virtual void Execute(const char* args) override
	{
		if (!ai().get_level_graph())
			Msg("! there is no graph!");
		else {
			int id1 = -1, id2 = -1;
			sscanf(args, "%d %d", &id1, &id2);
			if ((-1 != id1) && (-1 != id2))
				if (std::max(id1, id2) > (int)ai().game_graph().header().vertex_count() - 1)
					Msg("! there are only %d vertexes!", ai().game_graph().header().vertex_count());
				else
					if (std::min(id1, id2) < 0)
						Msg("! invalid vertex number (%d)!", std::min(id1, id2));
					else {
						//						Sleep				(1);
						//						CTimer				timer;
						//						timer.Start			();
						//						float				fValue = ai().m_tpAStar->ffFindMinimalPath(id1,id2);
						//						Msg					("* %7.2f[%d] : %11I64u cycles (%.3f microseconds)",fValue,ai().m_tpAStar->m_tpaNodes.size(),timer.GetElapsed_ticks(),timer.GetElapsed_ms()*1000.f);
					}
			else
				Msg("! not enough parameters!");
		}
	}
};
#endif // DEBUG

class CCC_ALifeTimeFactor : public IConsole_Command {
public:
	CCC_ALifeTimeFactor(const char* N) : IConsole_Command(N) { };

	virtual void Execute(const char* args) override
	{
		float id1 = 0.0f;
		sscanf(args, "%f", &id1);
		if (id1 < EPS_L)
			Msg("Invalid time factor! (%.4f)", id1);
		else {
			if (!OnServer())
				return;

			Level().SetGameTimeFactor(id1);
		}
	}

	virtual void	Save(IWriter* F) override {};

	virtual void	Status(TStatus& S) override
	{
		if (!g_pGameLevel)	return;

		float v = Level().GetGameTimeFactor();
		xr_sprintf(S, sizeof(S), "%3.5f", v);
		while (xr_strlen(S) && ('0' == S[xr_strlen(S) - 1]))	S[xr_strlen(S) - 1] = 0;
	}

	virtual void	Info(TInfo& I) override
	{
		if (!g_pGameLevel)  return;
		if (!OnServer())	return;
		float v = Level().GetGameTimeFactor();
		xr_sprintf(I, sizeof(I), " value = %3.5f", v);
	}

	virtual void	fill_tips(vecTips& tips, u32 mode) override
	{
		if (!OnServer())	return;
		float v = Level().GetGameTimeFactor();

		TStatus  str;
		xr_sprintf(str, sizeof(str), "%3.5f  (current)  [0.0,1000.0]", v);
		tips.push_back(str);
		IConsole_Command::fill_tips(tips, mode);
	}
};

class CCC_ALifeSwitchDistance : public IConsole_Command {
public:
	CCC_ALifeSwitchDistance(const char* N) : IConsole_Command(N) { };

	virtual void Execute(const char* args) override
	{
		if ((IsGameTypeSingle()) && ai().get_alife()) {
			float id1 = 0.0f;
			sscanf(args, "%f", &id1);
			if (id1 < 2.0f)
				Msg("Invalid online distance! (%.4f)", id1);
			else {
				NET_Packet		P;
				P.w_begin(M_SWITCH_DISTANCE);
				P.w_float(id1);
				Level().Send(P, net_flags(true, true));
			}
		}
		else
			Log("!Not a single player game!");
	}
};

class CCC_ALifeProcessTime : public IConsole_Command {
public:
	CCC_ALifeProcessTime(const char* N) : IConsole_Command(N) { };

	virtual void Execute(const char* args) override
	{
		if ((IsGameTypeSingle()) && ai().get_alife()) 
		{
			int id1 = 0;
			sscanf(args, "%d", &id1);
			if (id1 < 1)
				Msg("Invalid process time! (%d)", id1);
			else
				Level().Server->game->alife().set_process_time(id1);
		}
		else
			Log("!Not a single player game!");
	}

};

class CCC_ALifeObjectsPerUpdate : public IConsole_Command {
public:
	CCC_ALifeObjectsPerUpdate(const char* N) : IConsole_Command(N) { };

	virtual void Execute(const char* args) override
	{
		if ((IsGameTypeSingle()) && ai().get_alife()) {
			int id1 = 0;
			sscanf(args, "%d", &id1);
			Level().Server->game->alife().objects_per_update(id1);
		}
		else
			Log("!Not a single player game!");
	}
};

class CCC_ALifeSwitchFactor : public IConsole_Command {
public:
	CCC_ALifeSwitchFactor(const char* N) : IConsole_Command(N) { };

	virtual void Execute(const char* args) override
	{
		if ((IsGameTypeSingle()) && ai().get_alife()) {
			float id1 = 0;
			sscanf(args, "%f", &id1);
			clamp(id1, .1f, 1.f);
			Level().Server->game->alife().set_switch_factor(id1);
		}
		else
			Log("!Not a single player game!");
	}
};

//-----------------------------------------------------------------------
class CCC_DemoRecord : public IConsole_Command
{
public:

	CCC_DemoRecord(const char* N) : IConsole_Command(N) {};

	virtual void Execute(const char* args) override
	{
		if (!g_pGameLevel) // level not loaded
		{
			Msg("! Demo Record is disabled when level is not loaded.");
			return;
		}

		Console->Hide();

		// close main menu if it is open
		if (MainMenu()->IsActive())
			MainMenu()->Activate(false);

		string256			fn_;
		xr_strconcat(fn_, args, ".xrdemo");
		string_path		fn;
		FS.update_path(fn, "$game_saves$", fn_);

		g_pGameLevel->Cameras().AddCamEffector(new CDemoRecord(fn));
		if(g_actor)
			g_pGameLevel->Cameras().UpdateFromCamera(g_actor->cam_Active());
	}
};

class CCC_DemoRecordSetPos : public CCC_Vector3
{
	static Fvector p;
public:

	CCC_DemoRecordSetPos(const char* N) : CCC_Vector3(N, &p, Fvector().set(-FLT_MAX, -FLT_MAX, -FLT_MAX), Fvector().set(FLT_MAX, FLT_MAX, FLT_MAX)) {};

	virtual void Execute(const char* args) override
	{
		CDemoRecord::GetGlobalPosition(p);
		CCC_Vector3::Execute(args);
		CDemoRecord::SetGlobalPosition(p);
	}

	virtual void	Save(IWriter* F) override { ; }

};
Fvector CCC_DemoRecordSetPos::p = { 0,0,0 };

class CCC_DemoPlay : public IConsole_Command
{
public:
	CCC_DemoPlay(const char* N) :
		IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
	};

	virtual void Execute(const char* args) override
	{
		if (0 == g_pGameLevel)
		{
			Msg("! There are no level(s) started");
		}
		else {
			Console->Hide();
			string_path			fn;
			u32		loops = 0;
			LPSTR		comma = strchr(const_cast<LPSTR>(args), ',');
			if (comma) {
				loops = atoi(comma + 1);
				*comma = 0;	//. :)
			}
			xr_strconcat(fn, args, ".xrdemo");
			FS.update_path(fn, "$game_saves$", fn);
			g_pGameLevel->Cameras().AddCamEffector(new CDemoPlay(fn, 1.0f, loops));
			if (g_actor)
				g_pGameLevel->Cameras().UpdateFromCamera(g_actor->cam_Active());
		}
	}
};

// helper functions --------------------------------------------

bool valid_saved_game_name(const char* file_name)
{
	const char*		I = file_name;
	const char*		E = file_name + xr_strlen(file_name);
	for (; I != E; ++I) {
		if (!strchr("/\\:*?\"<>|^%", *I))
			continue;

		return	(false);
	};

	return		(true);
}

void get_files_list(xr_vector<shared_str>& files, const char* dir, const char* file_ext)
{
	VERIFY(dir && file_ext);
	files.clear();

	string256 fext;
	xr_strconcat(fext, "*", file_ext);

	FS_FileSet files_set;
	FS.file_list(files_set, dir, FS_ListFiles, fext);
	u32 len_str_ext = xr_strlen(file_ext);

	files.reserve(files_set.size());
	string_path fn;
	for (const FS_File& file : files_set)
	{
		const char* fn_ext = file.name.c_str();
		VERIFY(xr_strlen(fn_ext) > len_str_ext);
		
		strncpy_s(fn, sizeof(fn), fn_ext, xr_strlen(fn_ext) - len_str_ext);
		files.push_back(fn);
	}
}

#include "UIGameCustom.h"
#include "HUDManager.h"

class CCC_ALifeSave : public IConsole_Command
{
private:
	bool m_isSaveStatus = false;
	const char* m_onSaveStatus = {};
public:
	CCC_ALifeSave(const char* N) : IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
		LoadCallbackGlobals(m_isSaveStatus, m_onSaveStatus, "OnSaveStatus");
	};

	virtual void Execute(const char* args) override
	{

#if 0
		if (!Level().autosave_manager().ready_for_autosave()) {
			Msg("! Cannot save the game right now!");
			return;
		}
#endif
		if (!IsGameTypeSingle()) {
			Msg("for single-mode only");
			return;
		}
		if (!g_actor || !Actor()->g_Alive())
		{
			Msg("cannot make saved game because actor is dead :(");
			return;
		}

		luabind::functor<bool> savesFunctor;
		if (m_isSaveStatus)
		{
			R_ASSERT2(ai().script_engine().functor(m_onSaveStatus, savesFunctor), "Failed to get functor <OnSaveStatus>");
			if (!savesFunctor())
				return;
		}

//		Console->Execute("stat_memory");

		string_path				S = {}, S1 = {};
		strncpy_s(S, sizeof(S), args, _MAX_PATH - 1);

#ifdef DEBUG
		CTimer					timer;
		timer.Start();
#endif
		if (!xr_strlen(S)) {

			++m_iQuickSave;
			xr_sprintf(S, "%s - %s [%i]", Core.UserName, g_pStringTable->translate("quicksave").c_str(), m_iQuickSave);
			if (m_iQuickSave >= m_iQuickSavesCount)
			{
				m_iQuickSave = 0;
			}

			NET_Packet			net_packet;
			net_packet.w_begin(M_SAVE_GAME);
			net_packet.w_stringZ(S);
			net_packet.w_u8(0);
			Level().Send(net_packet, net_flags(true));
		}
		else {
			if (!valid_saved_game_name(S)) {
				Msg("! Save failed: invalid file name - %s", S);
				return;
			}

			NET_Packet			net_packet;
			net_packet.w_begin(M_SAVE_GAME);
			net_packet.w_stringZ(S);
			net_packet.w_u8(1);
			Level().Send(net_packet, net_flags(true));
		}
#ifdef DEBUG
		Msg("Game save overhead  : %f milliseconds", timer.GetElapsed_sec() * 1000.f);
#endif

		if (EngineExternal()[EEngineExternalUI::UseSavedGameStatic])
		{
			CUIGameCustom* gameUI = CurrentGameUI();
			SDrawStaticStruct* _s = gameUI != nullptr ? gameUI->AddCustomStatic("game_saved", true, 3.0f) : nullptr;
			if (_s != nullptr)
			{
				string256 save_name;
				xr_strconcat(save_name, g_pStringTable->translate("st_game_saved").c_str(), ": ", S);
				_s->wnd()->TextItemControl()->SetText(save_name);
			}
		}

		xr_strcat(S, ".dds");
		FS.update_path(S1, "$game_saves$", S);

#ifdef DEBUG
		timer.Start();
#endif
		MainMenu()->Screenshot(IRender_interface::SM_FOR_GAMESAVE, S1);

#ifdef DEBUG
		Msg("Screenshot overhead : %f milliseconds", timer.GetElapsed_sec() * 1000.f);
#endif

		Console->Execute("cfg_save");
	}//virtual void Execute

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
			get_files_list(tips, "$game_saves$", IXRAY_DEF_SAVE_EXTENSION);
	}

};//CCC_ALifeSave

class CCC_ALifeLoadFrom : public IConsole_Command {
public:
	CCC_ALifeLoadFrom(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char* args) override
	{
		string_path				saved_game;
		strncpy_s(saved_game, sizeof(saved_game), args, _MAX_PATH - 1);

		if (!ai().get_alife()) {
			Log("! ALife simulator has not been started yet");
			return;
		}

		if (!xr_strlen(saved_game)) {
			Log("! Specify file name!");
			return;
		}

		if (!CSavedGameWrapper::saved_game_exist(saved_game)) {
			Msg("! Cannot find saved game %s", saved_game);
			return;
		}

		if (!CSavedGameWrapper::valid_saved_game(saved_game)) {
			Msg("! Cannot load saved game %s, version mismatch or saved game is corrupted", saved_game);
			return;
		}

		if (!valid_saved_game_name(saved_game))
		{
			Msg("! Cannot load saved game %s, invalid file name", saved_game);
			return;
		}

		if (MainMenu()->IsActive())
			MainMenu()->Activate(false);

//		Console->Execute("stat_memory");

		if (Device.Paused())
			Device.Pause(false, true, true, "CCC_ALifeLoadFrom");

		NET_Packet					net_packet;
		net_packet.w_begin(M_LOAD_GAME);
		net_packet.w_stringZ(saved_game);
		Level().Send(net_packet, net_flags(true));
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
			get_files_list(tips, "$game_saves$", IXRAY_DEF_SAVE_EXTENSION);
	}

};//CCC_ALifeLoadFrom

class CCC_LoadLastSave : public IConsole_Command {
public:
	CCC_LoadLastSave(const char* N) : IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
	}

	virtual void	Execute(const char* args) override
	{
		string_path				saved_game = "";
		if (args)
		{
			strncpy_s(saved_game, sizeof(saved_game), args, _MAX_PATH - 1);
		}

		if (*saved_game)
		{
			xr_strcpy(g_last_saved_game, saved_game);

			return;
		}

		if (!*g_last_saved_game) {
			Msg("! cannot load last saved game since it hasn't been specified");
			return;
		}

		if (!CSavedGameWrapper::saved_game_exist(g_last_saved_game)) {
			Msg("! Cannot find saved game %s", g_last_saved_game);
			return;
		}

		if (!CSavedGameWrapper::valid_saved_game(g_last_saved_game)) {
			Msg("! Cannot load saved game %s, version mismatch or saved game is corrupted", g_last_saved_game);
			return;
		}

		if (!valid_saved_game_name(g_last_saved_game))
		{
			Msg("! Cannot load saved game %s, invalid file name", g_last_saved_game);
			return;
		}

		string256 command;
		if (ai().get_alife()) {
			xr_strconcat(command, "load ", g_last_saved_game);
			Console->Execute(command);
			return;
		}

		xr_strconcat(command, "start server(", g_last_saved_game, "/single/alife/load)");
		Console->Execute(command);
	}

	virtual void	Save(IWriter* F) override
	{
		if (!*g_last_saved_game)
			return;

		F->w_printf("%s %s\r\n", cName, g_last_saved_game);
	}
};

class CCC_FlushLog : public IConsole_Command {
public:
	CCC_FlushLog(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char* /**args/**/) override
	{
		xrLogger::FlushLog();
	}
};

class CCC_ClearLog : public IConsole_Command {
public:
	CCC_ClearLog(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char*) override
	{
		Console->ClearLog();
		xrLogger::FlushLog();
	}
};

#ifndef MASTER_GOLD
class CCC_HudNavOwnershipSmoke : public IConsole_Command
{
public:
	CCC_HudNavOwnershipSmoke(const char* N) : IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
	}

	virtual void Execute(const char* args) override
	{
		CUIGameCustom* ui = CurrentGameUI();
		if (!ui || !ui->UIMainIngameWnd)
		{
			Msg("! hud_nav_ownership_smoke: no main ingame wnd");
			return;
		}

		u32 toggles = 20;
		if (args && args[0])
		{
			sscanf(args, "%u", &toggles);
		}

		if (ui->UIMainIngameWnd->RunNavigationOwnershipSmoke(toggles))
		{
			Msg("* hud_nav_ownership_smoke: passed (%u toggles)", toggles);
		}
		else
		{
			Msg("! hud_nav_ownership_smoke: failed");
		}
	}

	virtual void Info(TInfo& I) override
	{
		xr_strcpy(I, "smoke navigation/motion icon ownership (optional toggle count)");
	}
};
#endif

class CCC_FloatBlock : public CCC_Float {
public:
	CCC_FloatBlock(const char* N, float* V, float _min = 0, float _max = 1) :
		CCC_Float(N, V, _min, _max)
	{};

	virtual void	Execute(const char* args) override
	{
#ifdef _DEBUG
		CCC_Float::Execute(args);
#else
		if (!g_pGameLevel || IsGameTypeSingle())
			CCC_Float::Execute(args);
		else
		{
			Msg("! Command disabled for this type of game");
		}
#endif
	}
};

class CCC_Net_CL_InputUpdateRate : public CCC_Integer {
protected:
	int* value_blin;
public:
	CCC_Net_CL_InputUpdateRate(const char* N, int* V, int _min = 0, int _max = 999) :
		CCC_Integer(N, V, _min, _max),
		value_blin(V)
	{};

	virtual void	Execute(const char* args) override
	{
		CCC_Integer::Execute(args);
		if ((*value_blin > 0) && g_pGameLevel)
		{
			g_dwInputUpdateDelta = 1000 / (*value_blin);
		};
	}
};

#ifdef DEBUG

class CCC_DrawGameGraphAll : public IConsole_Command {
public:
	CCC_DrawGameGraphAll(const char* N) : IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
	}

	virtual void Execute(const char* args) override
	{
		if (!ai().get_level_graph() || dynamic_cast<CLevelGraph*>(&ai().level_graph()))
			return;

		dynamic_cast<CLevelGraph*>(&ai().level_graph())->setup_current_level(-1);
	}
};

class CCC_DrawGameGraphCurrent : public IConsole_Command {
public:
	CCC_DrawGameGraphCurrent(const char* N) : IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
	}

	virtual void Execute(const char* args) override
	{
		if (!ai().get_level_graph() || dynamic_cast<CLevelGraph*>(&ai().level_graph()) == nullptr)
			return;

		dynamic_cast<CLevelGraph*>(&ai().level_graph())->setup_current_level(
			ai().level_graph().level_id()
		);
	}
};

class CCC_DrawGameGraphLevel : public IConsole_Command {
public:
	CCC_DrawGameGraphLevel(const char* N) : IConsole_Command(N)
	{
	}

	virtual void Execute(const char* args) override
	{
		if (!ai().get_level_graph() || dynamic_cast<CLevelGraph*>(&ai().level_graph()) == nullptr)
			return;

		if (!*args) {
			dynamic_cast<CLevelGraph*>(&ai().level_graph())->setup_current_level(-1);
			return;
		}

		const GameGraph::SLevel* level = ai().game_graph().header().level(args, true);
		if (!level) {
			Msg("! There is no level %s in the game graph", args);
			return;
		}

		dynamic_cast<CLevelGraph*>(&ai().level_graph())->setup_current_level(level->id());
	}
};

class CCC_DumpInfos : public IConsole_Command {
public:
	CCC_DumpInfos(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void	Execute(const char* args) override
	{
		CActor* A = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_actor() : nullptr;
		if (A)
			A->DumpInfo();
	}

	virtual void	Info(TInfo& I) override
	{
		xr_strcpy(I, "dumps all infoportions that actor have");
	}
};
class CCC_DumpTasks : public IConsole_Command {
public:
	CCC_DumpTasks(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void	Execute(const char* args) override
	{
		CActor* A = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_actor() : nullptr;
		if (A)
			A->DumpTasks();
	}

	virtual void	Info(TInfo& I) override
	{
		xr_strcpy(I, "dumps all tasks that actor have");
	}
};
#include "map_manager.h"
class CCC_DumpMap : public IConsole_Command {
public:
	CCC_DumpMap(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void	Execute(const char* args) override
	{
		Level().MapManager().Dump();
	}

	virtual void	Info(TInfo& I) override
	{
		xr_strcpy(I, "dumps all currentmap locations");
	}

};

#include "alife_graph_registry.h"
class CCC_DumpCreatures : public IConsole_Command {
public:
	CCC_DumpCreatures(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void	Execute(const char* args) override
	{

		typedef CSafeMapIterator<ALife::_OBJECT_ID, CSE_ALifeDynamicObject>::_REGISTRY::const_iterator const_iterator;

		const_iterator I = ai().alife().graph().level().objects().begin();
		const_iterator E = ai().alife().graph().level().objects().end();
		for (; I != E; ++I) {
			CSE_ALifeCreatureAbstract* obj = smart_cast<CSE_ALifeCreatureAbstract*>(I->second);
			if (obj) {
				Msg("\"%s\",", obj->name_replace());
			}
		}

	}

	virtual void	Info(TInfo& I) override
	{
		xr_strcpy(I, "dumps all creature names");
	}

};

class CCC_DebugFonts : public IConsole_Command {
public:
	CCC_DebugFonts(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; }

	virtual void Execute(const char* args) override
	{
		(new CUIDebugFonts())->ShowDialog(true);
	}
};

class CCC_DebugNode : public IConsole_Command {
public:
	CCC_DebugNode(const char* N) : IConsole_Command(N) { };

	virtual void Execute(const char* args) override
	{

		string128 param1, param2;
		VERIFY(xr_strlen(args) < sizeof(string128));

		_GetItem(args, 0, param1, ' ');
		_GetItem(args, 1, param2, ' ');

		u32 value1;
		u32 value2;

		sscanf(param1, "%u", &value1);
		sscanf(param2, "%u", &value2);

		if ((value1 > 0) && (value2 > 0)) {
			g_bDebugNode = true;
			g_dwDebugNodeSource = value1;
			g_dwDebugNodeDest = value2;
		}
		else {
			g_bDebugNode = false;
		}
	}
};

class CCC_ShowMonsterInfo : public IConsole_Command {
public:
	CCC_ShowMonsterInfo(const char* N) : IConsole_Command(N) { };

	virtual void Execute(const char* args) override
	{

		string128 param1, param2;
		VERIFY(xr_strlen(args) < sizeof(string128));

		_GetItem(args, 0, param1, ' ');
		_GetItem(args, 1, param2, ' ');

		CObject* obj = Level().Objects.FindObjectByName(param1);
		CBaseMonster* monster = obj != nullptr ? obj->cast_base_monster() : nullptr;
		if (!monster)	return;

		u32				value2;

		sscanf(param2, "%u", &value2);
		monster->set_show_debug_info(u8(value2));
	}
};

void PH_DBG_SetTrackObject();
extern string64 s_dbg_trace_obj_name;
class CCC_DbgPhTrackObj : public CCC_String {
public:
	CCC_DbgPhTrackObj(const char* N) : CCC_String(N, s_dbg_trace_obj_name, sizeof(s_dbg_trace_obj_name)) { };

	virtual void Execute(const char* args/**/) override
	{
		CCC_String::Execute(args);
		if (!xr_strcmp(args, "none"))
		{
			ph_dbg_draw_mask1.set(ph_m1_DbgTrackObject, false);
			return;
		}
		ph_dbg_draw_mask1.set(ph_m1_DbgTrackObject, true);
		PH_DBG_SetTrackObject();
		//CObject* O= Level().Objects.FindObjectByName(args);
		//if(O)
		//{
		//	PH_DBG_SetTrackObject(*(O->cName()));
		//	ph_dbg_draw_mask1.set(ph_m1_DbgTrackObject,true);
		//}

	}

	//virtual void	Info	(TInfo& I)		
	//{
	//	xr_strcpy(I,"restart game fast"); 
	//}
};
#endif

#include "ImUtils/ImUtils.h"
#include "PlayerHudUtils.h"
struct CCC_ReloadSystemLtx : public IConsole_Command 
{
	CCC_ReloadSystemLtx(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char* args) override
	{
		if (!pSettings->Reload())
		{
			return;
		}

		ResetHudRetargetSources();

#ifdef DEBUG_DRAW
		DestroySpawnManagerWindow();
		InitSections();
#endif

		u32 ReloadedWeapons = 0;
		if (g_pGameLevel)
		{
			for (u32 Index = 0; Index < Level().Objects.o_count(); ++Index)
			{
				CObject* Object = Level().Objects.o_get_by_iterator(Index);
				CWeapon* Weapon = smart_cast<CWeapon*>(Object);
				if (Weapon && !Weapon->getDestroy())
				{
					Weapon->ReloadConfig();
					++ReloadedWeapons;
				}
			}
		}
		Msg("system.ltx was reloaded. Updated %u weapon(s).", ReloadedWeapons);
	}
};

class CCC_ReloadCar : public IConsole_Command
{
public:
	CCC_ReloadCar(const char* N) : IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
	}

	virtual void Execute(const char* args) override
	{
		if (!g_pGameLevel || Level().Server == nullptr || Level().Server->game == nullptr)
		{
			return;
		}

		if (!IsGameTypeSingle() || !Level().CurrentControlEntity() || Actor() == nullptr)
		{
			return;
		}

		game_sv_Single* Game = smart_cast<game_sv_Single*>(Level().Server->game);
		if (Game == nullptr)
		{
			return;
		}

		collide::rq_result Pick;
		if (!Level().ObjectSpace.RayPick(Device.vCameraPosition, Device.vCameraDirection, 1000.f, collide::rqtBoth, Pick, Level().CurrentControlEntity()))
		{
			Msg("! rs_car_reload: nothing under the crosshair");
			return;
		}

		CCar* Car = nullptr;
		if (!Pick.IsStatic())
		{
			Car = smart_cast<CCar*>(const_cast<CObject*>(Pick.GetDynamic()));
		}
		if (Car == nullptr)
		{
			Msg("! rs_car_reload: aim at a car");
			return;
		}

		CSE_ALifeCar* OldCar = smart_cast<CSE_ALifeCar*>(Game->get_entity_from_eid(Car->ID()));
		if (OldCar == nullptr)
		{
			return;
		}

		if (OldCar->m_story_id != INVALID_STORY_ID || OldCar->m_script_story_ID.size() != 0)
		{
			Msg("! rs_car_reload: story vehicles cannot be reloaded");
			return;
		}

		CCC_ReloadSystemLtx("").Execute("");
		Level().net_Update();
		Level().ClientSave();
		Level().ClientReceive();

		// ClientReceive may have replaced the entity, so fetch it again before
		// taking the snapshot that the new server object will inherit.
		OldCar = smart_cast<CSE_ALifeCar*>(Game->get_entity_from_eid(Car->ID()));
		if (OldCar == nullptr)
		{
			return;
		}

		xr_vector<CSE_ALifeCar::SDoorState> DoorStates = OldCar->door_states;
		xr_vector<CSE_ALifeCar::SWheelState> WheelStates = OldCar->wheel_states;
		xr_vector<SPHNetState> StateVector = OldCar->StateVec;
		xr_vector<ALife::_OBJECT_ID> Children = OldCar->children;
		SPHBonesData SavedBones = OldCar->saved_bones;
		Flags8 PhysicsFlags = OldCar->_flags;

		CSE_Abstract* NewEntity = Game->alife().spawn_item(OldCar->s_name.c_str(), OldCar->o_Position, OldCar->m_tNodeID, OldCar->m_tGraphID, ALife::INVALID_OBJECT_ID);
		CSE_ALifeCar* NewCar = smart_cast<CSE_ALifeCar*>(NewEntity);
		if (NewCar == nullptr)
		{
			Msg("! rs_car_reload: failed to spawn a new vehicle");
			return;
		}

		NewCar->o_Angle = OldCar->o_Angle;
		NewCar->door_states = DoorStates;
		NewCar->wheel_states = WheelStates;
		NewCar->health = OldCar->health;
		NewCar->fuel = OldCar->fuel;
		NewCar->Engine = OldCar->Engine;
		NewCar->Light = OldCar->Light;
		NewCar->Exploded = OldCar->Exploded;
		NewCar->ExplosionPending = OldCar->ExplosionPending;
		NewCar->ExplosionTime = OldCar->ExplosionTime;
		NewCar->Owner = OldCar->Owner;
		NewCar->Transmission = OldCar->Transmission;
		NewCar->Seat = OldCar->Seat;
		NewCar->StateVec = StateVector;

		NewCar->saved_bones = SavedBones;
		NewCar->_flags = PhysicsFlags;
		NewCar->_flags.set(CSE_PHSkeleton::flSpawnCopy, false);
		NewCar->source_id = ALife::INVALID_OBJECT_ID;

		for (ALife::_OBJECT_ID ChildId : Children)
		{
			CObject* Child = Level().Objects.net_Find(ChildId);
			if (Child == nullptr || smart_cast<CExplosiveRocket*>(Child) != nullptr)
			{
				continue;
			}

			Game->alife().spawn_item(Child->cNameSect_str(), OldCar->o_Position, OldCar->m_tNodeID, OldCar->m_tGraphID, NewCar->ID);
		}

		CCar::RequestUserDataReload(NewCar->ID);

		const ALife::_OBJECT_ID OldId = Car->ID();
		const ALife::_OBJECT_ID NewId = NewCar->ID;
		const shared_str Section = NewCar->s_name;

		if (Car->m_pPhysicsShell)
		{
			Car->m_pPhysicsShell->Disable();
			Car->m_pPhysicsShell->DisableCollision();
		}
		Car->DestroyObject();

		Msg("* rs_car_reload: %s respawned (%u -> %u)", Section.c_str(), OldId, NewId);
	}
};

#if !defined(IXRAY_PHYSICS_BOX3D) && (defined(DEBUG) || defined(DEBUG_DRAW))
class CCC_PhFixes final : public CCC_Integer
{
	int Enabled;
	void (*SetEnabled)(bool);

public:
	CCC_PhFixes(const char* Name, bool InitialValue, void (*Setter)(bool)) :
		CCC_Integer(Name, &Enabled, 0, 1),
		Enabled(InitialValue ? 1 : 0),
		SetEnabled(Setter)
	{
	}

	void Execute(const char* Args) override
	{
		CCC_Integer::Execute(Args);
		SetEnabled(Enabled != 0);
	}
};

class CCC_PhResetPenetration final : public IConsole_Command
{
public:
	explicit CCC_PhResetPenetration(const char* Name) : IConsole_Command(Name)
	{
		bEmptyArgsHandled = true;
	}

	void Execute(const char*) override
	{
		CCar* Car = g_actor ? g_actor->GetCar() : nullptr;
		auto* Shell = Car ? Car->PPhysicsShell() : nullptr;
		if (!Shell)
		{
			Msg("! ph_reset_penetration: enter a vehicle first");
			return;
		}
		const int Count = ph_console::ResetPenetration(*Shell);
		if (Count < 0)
		{
			Msg("! ph_reset_penetration: physics step in progress, retry later");
			return;
		}
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
		CarCollisionDebug::ResetEvent(*Car, Count);
#endif
		Msg("* ph_reset_penetration: cleared vehicle history (%d shapes with saved contacts) step=%llu", Count,
			static_cast<unsigned long long>(physics_world()->StepsNum()));
	}
	void Save(IWriter*) override {}
};

#ifdef DEBUG_DRAW
class CCC_CarCollisionDebug final : public CCC_Integer
{
	int Mode;

public:
	explicit CCC_CarCollisionDebug(const char* Name) : CCC_Integer(Name, &Mode, 0, 3), Mode(ph_console::CarCollisionDebug()) {}
	void Execute(const char* Args) override
	{
		CCC_Integer::Execute(Args);
		ph_console::SetCarCollisionDebug(Mode);
	}
	void Save(IWriter*) override {}
};
#endif

class CCC_PhLCPDebug final : public CCC_Integer
{
	int LevelValue;

public:
	explicit CCC_PhLCPDebug(const char* Name) :
		CCC_Integer(Name, &LevelValue, 0, 2),
		LevelValue(ph_console::GetLCPDebug())
	{
	}

	void Execute(const char* Args) override
	{
		CCC_Integer::Execute(Args);
		ph_console::SetLCPDebug(LevelValue);
	}

	// Keep diagnostics local to this session when builds share user.ltx.
	void Save(IWriter*) override {}
};
#endif

class CCC_PHIterations : public CCC_Integer {
public:
	CCC_PHIterations(const char* N) :
		CCC_Integer(N, &phIterations, 15, 50)
	{};

	virtual void	Execute(const char* args) override
	{
		CCC_Integer::Execute(args);
		if (physics_world())
			physics_world()->StepNumIterations(phIterations);
	}
};

#ifndef MASTER_GOLD
class CCC_PHGravity : public IConsole_Command {
public:
	CCC_PHGravity(const char* N) :
		IConsole_Command(N)
	{};

	virtual void	Execute(const char* args) override
	{
		if (!physics_world())
			return;
#ifndef DEBUG
		if (g_pGameLevel && Level().game && !IsGameTypeSingle())
		{
			Msg("Command is not available in Multiplayer");
			return;
		}
#endif
		physics_world()->SetGravity(float(atof(args)));
	}

	virtual void	Status(TStatus& S) override
	{
		if (physics_world())
			xr_sprintf(S, "%3.5f", physics_world()->Gravity());
		else
			xr_sprintf(S, "%3.5f", default_world_gravity);
		while (xr_strlen(S) && ('0' == S[xr_strlen(S) - 1]))	S[xr_strlen(S) - 1] = 0;
	}

};
#endif // DEBUG

class CCC_PHFps : public IConsole_Command {
public:
	CCC_PHFps(const char* N) :
		IConsole_Command(N)
	{};

	virtual void	Execute(const char* args) override
	{
		float				step_count = (float)atof(args);
#ifndef		DEBUG
		clamp(step_count, 50.f, 200.f);
#endif
		//IPHWorld::SetStep(1.f/step_count);
		ph_console::ph_step_time = 1.f / step_count;
		//physics_world()->SetStep(1.f/step_count);
		if (physics_world())
			physics_world()->SetStep(ph_console::ph_step_time);
	}

	virtual void	Status(TStatus& S) override
	{
		xr_sprintf(S, "%3.5f", 1.f / ph_console::ph_step_time);
	}

};

//#ifndef MASTER_GOLD
#	include "game_graph.h"
struct CCC_JumpToLevel : public IConsole_Command {
	CCC_JumpToLevel(const char* N) : IConsole_Command(N) {};

	virtual void Execute(const char* level) override
	{
		if (!ai().get_alife())
		{
			Msg("! ALife simulator is needed to perform specified command!");
			return;
		}

		GameGraph::LEVEL_MAP::const_iterator	I = ai().game_graph().header().levels().begin();
		GameGraph::LEVEL_MAP::const_iterator	E = ai().game_graph().header().levels().end();
		for (; I != E; ++I)
			if (!xr_strcmp((*I).second.name(), level))
			{
				ai().alife().jump_to_level(level);
				return;
			}
		Msg("! There is no level \"%s\" in the game graph!", level);
	}

	virtual void	Save(IWriter* F) override {};

	virtual void	fill_tips(vecTips& tips, u32 mode) override
	{
		if (!ai().get_alife())
		{
			Msg("! ALife simulator is needed to perform specified command!");
			return;
		}

		GameGraph::LEVEL_MAP::const_iterator	itb = ai().game_graph().header().levels().begin();
		GameGraph::LEVEL_MAP::const_iterator	ite = ai().game_graph().header().levels().end();
		for (; itb != ite; ++itb)
		{
			tips.push_back((*itb).second.name());
		}
	}

};

//#ifndef MASTER_GOLD
class CCC_Script : public IConsole_Command {
public:
	CCC_Script(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = false; };

	virtual void Execute(const char* args) override
	{
		if (!xr_strlen(args))
		{
			Log("* Specify script name!");
		}
		else
		{
			// run script
			if (ai().script_engine().script_process(ScriptEngine::eScriptProcessorLevel))
				ai().script_engine().script_process(ScriptEngine::eScriptProcessorLevel)->add_script(args, false, true);
		}
	}

	virtual void Status(TStatus& S) override
	{
		xr_strcpy(S, "<script_name> (Specify script name!)");
	}

	virtual void Save(IWriter* F) override {}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
		get_files_list(tips, "$game_scripts$", ".script");
	}

};

class CCC_ScriptCommand : public IConsole_Command {
public:
	CCC_ScriptCommand(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = false; };

	virtual void	Execute(const char* args) override
	{
		if (!xr_strlen(args))
			Log("* Specify string to run!");
		else {
			if (ai().script_engine().script_process(ScriptEngine::eScriptProcessorLevel)) {
				ai().script_engine().script_process(ScriptEngine::eScriptProcessorLevel)->add_script(args, true, true);
				return;
			}

			string4096		S;
			shared_str		m_script_name = "console command";
			xr_sprintf(S, "%s\n", args);
			int				l_iErrorCode = luaL_loadbuffer(ai().script_engine().lua(), S, xr_strlen(S), "@console_command");
			if (!l_iErrorCode) {
				l_iErrorCode = lua_pcall(ai().script_engine().lua(), 0, 0, 0);
				if (l_iErrorCode) {
					ai().script_engine().print_output(ai().script_engine().lua(), *m_script_name, l_iErrorCode);
					ai().script_engine().on_error(ai().script_engine().lua());
					return;
				}
			}

			ai().script_engine().print_output(ai().script_engine().lua(), *m_script_name, l_iErrorCode);
		}
	}//void	Execute

	virtual void Status(TStatus& S) override
	{
		xr_strcpy(S, "<script_name.function()> (Specify script and function name!)");
	}

	virtual void Save(IWriter* F) override {}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
		if (mode == 1)
		{
			get_files_list(tips, "$game_scripts$", ".script");
			return;
		}

		IConsole_Command::fill_tips(tips, mode);
	}
};

class CCC_TimeFactor : public IConsole_Command {
public:
	CCC_TimeFactor(const char* N) : IConsole_Command(N) {}

	virtual void	Execute(const char* args) override
	{
		float				time_factor = (float)atof(args);
		clamp(time_factor, EPS, 1000.f);
		Device.time_factor(time_factor);
	}

	virtual void	Status(TStatus& S) override
	{
		xr_sprintf(S, sizeof(S), "%f", Device.time_factor());
	}

	virtual void	Info(TInfo& I) override
	{
		xr_strcpy(I, "[0.001 - 1000.0]");
	}

	virtual void	fill_tips(vecTips& tips, u32 mode) override
	{
		TStatus  str;
		xr_sprintf(str, sizeof(str), "%3.3f  (current)  [0.001 - 1000.0]", Device.time_factor());
		tips.push_back(str);
		IConsole_Command::fill_tips(tips, mode);
	}
};

//#endif // MASTER_GOLD

class CCC_UI_Reload : public IConsole_Command {
public:
	CCC_UI_Reload(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char* args) override
	{
		CXml::InvalidateCache();
		if (g_pGamePersistent && g_pGameLevel && Level().game)
		{
			HUD().OnScreenResolutionChanged();
		}
	}
};

#include "GamePersistent.h"
#include "ImUtils/Viewer/ViewerSession.h"

class CCC_MainMenu : public IConsole_Command {
public:
	CCC_MainMenu(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char* args) override
	{

		bool bWhatToDo = true;
		if (0 == xr_strlen(args)) {
			bWhatToDo = !MainMenu()->IsActive();
		};

		if (EQ(args, "on") || EQ(args, "1"))
			bWhatToDo = true;

		if (EQ(args, "off") || EQ(args, "0"))
			bWhatToDo = false;

		if (Device.IsEditorMode())
		{
			if (bWhatToDo)
			{
				EditorScene->Stop();
			}
			return;
		}
		ImUtils::Viewer::RestoreViewerPrimaryContext();
		MainMenu()->Activate(bWhatToDo);
	}
};

struct CCC_StartTimeSingle : public IConsole_Command {
	CCC_StartTimeSingle(const char* N) : IConsole_Command(N) {};

	virtual void	Execute(const char* args) override
	{
		u32 year = 1, month = 1, day = 1, hours = 0, mins = 0, secs = 0, milisecs = 0;
		sscanf(args, "%u.%u.%u %u:%u:%u.%u", &year, &month, &day, &hours, &mins, &secs, &milisecs);
		year = std::max(year, 1u);
		month = std::max(month, 1u);
		day = std::max(day, 1u);
		g_qwStartGameTime = generate_time(year, month, day, hours, mins, secs, milisecs);

		if (!g_pGameLevel)
			return;

		if (!Level().Server)
			return;

		if (!Level().Server->game)
			return;

		Level().SetGameTimeFactor(g_qwStartGameTime, g_fTimeFactor);
	}

	virtual void	Status(TStatus& S) override
	{
		u32 year = 1, month = 1, day = 1, hours = 0, mins = 0, secs = 0, milisecs = 0;
		split_time(g_qwStartGameTime, year, month, day, hours, mins, secs, milisecs);
		xr_sprintf(S, "%d.%d.%d %d:%d:%d.%d", year, month, day, hours, mins, secs, milisecs);
	}
};

struct CCC_TimeFactorSingle : public CCC_Float {
	CCC_TimeFactorSingle(const char* N, float* V, float _min = 0.f, float _max = 1.f) : CCC_Float(N, V, _min, _max) {};

	virtual void	Execute(const char* args) override
	{
		CCC_Float::Execute(args);

		if (!g_pGameLevel)
			return;

		if (!Level().Server)
			return;

		if (!Level().Server->game)
			return;

		Level().SetGameTimeFactor(g_fTimeFactor);
	}

};

class CCC_Crash : public IConsole_Command {
public:
	CCC_Crash(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char* /**args/**/) override
	{
		VERIFY3(false, "This is a test crash", "Do not post it as a bug");
		int* pointer = 0;
		*pointer = 0;
	}
};

#ifdef DEBUG
class CCC_RadioGroupMask2;
class CCC_RadioMask :public CCC_Mask32
{
	CCC_RadioGroupMask2* group;
public:
	CCC_RadioMask(const char* N, Flags32* V, u32 M) :
		CCC_Mask32(N, V, M)
	{
		group = nullptr;
	}
	void	SetGroup(CCC_RadioGroupMask2* G)
	{
		group = G;
	}

	virtual void	Execute(const char* args) override;

	IC		void	Set(bool V)
	{
		value->set(mask, V);
	}

};

class CCC_RadioGroupMask2
{
	CCC_RadioMask* mask0;
	CCC_RadioMask* mask1;
public:
	CCC_RadioGroupMask2(CCC_RadioMask* m0, CCC_RadioMask* m1)
	{
		mask0 = m0; mask1 = m1;
		mask0->SetGroup(this);
		mask1->SetGroup(this);
	}
	void	Execute(CCC_RadioMask& m, const char* args)
	{
		bool value = m.GetValue();
		if (value)
		{
			mask0->Set(!value); mask1->Set(!value);
		}
		m.Set(value);
	}
};

void	CCC_RadioMask::Execute(const char* args)
{
	CCC_Mask32::Execute(args);
	VERIFY2(group, "CCC_RadioMask: group not set");
	group->Execute(*this, args);
}

#define CMD_RADIOGROUPMASK2(p1,p2,p3,p4,p5,p6)		\
{\
static CCC_RadioMask x##CCC_RadioMask1(p1,p2,p3);		Console->AddCommand(&x##CCC_RadioMask1);\
static CCC_RadioMask x##CCC_RadioMask2(p4,p5,p6);		Console->AddCommand(&x##CCC_RadioMask2);\
static CCC_RadioGroupMask2 x##CCC_RadioGroupMask2(&x##CCC_RadioMask1,&x##CCC_RadioMask2);\
}


class CCC_DumpModelBones : public IConsole_Command {
public:
	CCC_DumpModelBones(const char* N) : IConsole_Command(N)
	{
	}

	virtual void Execute(const char* arguments) override
	{
		if (!arguments || !*arguments) {
			Msg("! no arguments passed");
			return;
		}

		string256 name;

		if (0 == strext(arguments))
			xr_strconcat(name, arguments, ".ogf");
		else
			xr_strconcat(name, arguments);

		string_path				fn;

		if (!FS.exist(arguments) && !FS.exist(fn, "$level$", name) && !FS.exist(fn, _game_meshes_, name)) {
			Msg("! Cannot find visual \"%s\"", arguments);
			return;
		}

		IRenderVisual* visual = Render->model_Create(arguments);
		IKinematics* kinematics = PKinematics(visual);
		if (!kinematics) {
			Render->model_Delete(visual);
			Msg("! Invalid visual type \"%s\" (not a IKinematics)", arguments);
			return;
		}

		Msg("bones for model \"%s\"", arguments);
		for (u16 i = 0, n = kinematics->LL_BoneCount(); i < n; ++i)
			Msg("%s", *kinematics->LL_GetData(i).name);

		Render->model_Delete(visual);
	}
};

extern void show_animation_stats();

class CCC_ShowAnimationStats : public IConsole_Command {
public:
	CCC_ShowAnimationStats(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char*) override
	{
		show_animation_stats();
	}
};

class CCC_InvUpgradesHierarchy : public IConsole_Command
{
public:
	CCC_InvUpgradesHierarchy(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char* args) override
	{
		if (ai().get_alife())
		{
			Level().m_upgrade_manager->log_hierarchy();
		}
	}

};

class CCC_InvUpgradesCurItem : public IConsole_Command
{
public:
	CCC_InvUpgradesCurItem(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char* args) override
	{
		if (!g_pGameLevel || !CurrentGameUI())
		{
			return;
		}
 
		PIItem item = CurrentGameUI()->ActorMenu()->get_upgrade_item();
		if (item)
		{
			item->log_upgrades();
		}
		else
		{
			Msg("- Current item in ActorMenu is unknown!");
		}
	}
};

class CCC_InvDropAllItems : public IConsole_Command
{
public:
	CCC_InvDropAllItems(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char* args) override
	{
		if (!g_pGameLevel || !CurrentGameUI())
		{
			return;
		}
  
		int d = 0;
		sscanf(args, "%d", &d);
		if (CurrentGameUI()->ActorMenu()->DropAllItemsFromRuck(d == 1))
		{
			Msg("- All items from ruck of Actor is dropping now.");
		}
		else
		{
			Msg("! ActorMenu is not in state `Inventory`");
		}
	}
}; // CCC_InvDropAllItems

#endif // DEBUG

#ifndef MASTER_GOLD
#include "attachable_item.h"
#include "attachment_owner.h"
#include "InventoryOwner.h"
#include "Inventory.h"
class CCC_TuneAttachableItem : public IConsole_Command
{
public:
	CCC_TuneAttachableItem(const char* N) :IConsole_Command(N) {};

	virtual void	Execute(const char* args) override
	{
		if (CAttachableItem::m_dbgItem) {
			CAttachableItem::m_dbgItem = nullptr;
			Msg("CCC_TuneAttachableItem switched to off");
			return;
		};

		CObject* obj = Level().CurrentViewEntity();	VERIFY(obj);
		shared_str ssss = args;

		CAttachmentOwner* owner = obj->cast_attachment_owner();
		CAttachableItem* itm = owner->attachedItem(ssss);
		if (itm)
		{
			CAttachableItem::m_dbgItem = itm;
		}
		else
		{
			CInventoryOwner* iowner = obj->cast_inventory_owner();
			PIItem active_item = iowner->m_inventory->ActiveItem();
			if (active_item && active_item->object().cNameSect() == ssss)
			{
				CAttachableItem::m_dbgItem = active_item->cast_attachable_item();
			}
		}

		if (CAttachableItem::m_dbgItem)
			Msg("CCC_TuneAttachableItem switched to ON for [%s]", args);
		else
			Msg("CCC_TuneAttachableItem cannot find attached item [%s]", args);
	}

	virtual void	Info(TInfo& I) override
	{
		xr_sprintf(I, "allows to change bind rotation and position offsets for attached item, <section_name> given as arguments");
	}
};
#endif

class CCC_DumpObjects : public IConsole_Command {
public:
	CCC_DumpObjects(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char*) override
	{
		Level().Objects.dump_all_objects();
	}
};

class CCC_Net_SV_GuaranteedPacketMode : public CCC_Integer {
protected:
	int* value_blin;
public:
	CCC_Net_SV_GuaranteedPacketMode(const char* N, int* V, int _min = 0, int _max = 2) :
		CCC_Integer(N, V, _min, _max),
		value_blin(V)
	{};

	virtual void	Execute(const char* args) override
	{
		CCC_Integer::Execute(args);
	}
};
#ifdef	DEBUG
void DBG_CashedClear();
class CCC_DBGDrawCashedClear : public IConsole_Command {
public:
	CCC_DBGDrawCashedClear(const char* N) :IConsole_Command(N) { bEmptyArgsHandled = true; }
private:
	virtual void	Execute(const char* args) override
	{

		DBG_CashedClear();
	}
};

#endif

class CCC_DbgVar : public IConsole_Command {
public:
	CCC_DbgVar(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = false; };

	virtual void Execute(const char* arguments) override
	{
		if (!arguments || !*arguments)
		{
			return;
		}

		if (_GetItemCount(arguments, ' ') == 1)
		{
			ai_dbg::show_var(arguments);
		}
		else
		{
			char  name[1024];
			float f;
			if (sscanf(arguments, "%1023s %f", name, &f) == 2)
				ai_dbg::set_var(name, f);
		}

	}
};

class CCC_SetWeather : public IConsole_Command {
public:
	CCC_SetWeather(const char* N) : IConsole_Command(N) {
	}

	virtual void Execute(const char* weather_name) override
	{
		if (!g_pGamePersistent && !OnServer()) {
			return;
		}

		if (weather_name && weather_name[0]) {
			g_pGamePersistent->Environment().SetWeather(weather_name, IsGameTypeSingle());
		}
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
		auto& cycles = g_pGamePersistent->Environment().WeatherCycles;
		for (auto& cycle : cycles) {
			tips.push_back(cycle.first);
		}

		IConsole_Command::fill_tips(tips, mode);
	}

	virtual void Info(TInfo& I) override
	{
		xr_strcpy(I, "Set new weather");
	}
};

class CCC_SetActorPosition : public IConsole_Command {
public:
	CCC_SetActorPosition(const char* N) : IConsole_Command(N) {
	}

	virtual void Execute(const char* pos_str) override
	{
		if (!g_pGamePersistent && !OnServer()) {
			return;
		}

		if (GActorInterface == nullptr)
			return;

		CActor* pActor = Actor();

		if (pActor)
		{
			Fvector position;
			int sc = sscanf_s(pos_str, "%f,%f,%f",&position.x, &position.y, &position.z);

			if (sc > 3 || sc < 3)
			{
				Msg("! failed to parse string (x,y,z), must pass three coordinates");
				return;
			}

			if (pActor->g_Alive())
			{
				Fmatrix m = pActor->XFORM();
				m.c = position;

				pActor->ForceTransform(m);
			};
		}
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
		tips.push_back("0.0,0.0,0.0");
		IConsole_Command::fill_tips(tips, mode);
	}

	virtual void Info(TInfo& I) override
	{
		xr_strcpy(I, "Set position to actor");
	}
};

class CCC_ReceiveInfo : public IConsole_Command {
public:
	CCC_ReceiveInfo(const char* N) : IConsole_Command(N) {
	}

	virtual void Execute(const char* info_id) override {
		if (!g_pGameLevel) {
			return;
		}

		if (CActor* actor = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_actor() : nullptr)
		{
			actor->OnReceiveInfo(info_id);
		}
	}
};

class CCC_DisableInfo : public IConsole_Command {
public:
	CCC_DisableInfo(const char* N) : IConsole_Command(N) {
	}

	virtual void Execute(const char* info_id) override {
		if (!g_pGameLevel) {
			return;
		}

		if (CActor* actor = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_actor() : nullptr)
		{
			actor->OnDisableInfo(info_id);
		}
	}
};

class CCC_GiveMoney : public IConsole_Command {
public:
	CCC_GiveMoney(const char* N) : IConsole_Command(N) {
	}

	virtual void Execute(const char* money) override 
	{
		if (!g_pGameLevel) 
		{
			return;
		}

		int m = atoi(money);
		if (m == 0)
		{
			Msg("! Must specify an integer value");
			return;
		}

		if (CActor* actor = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_actor() : nullptr)
		{
			actor->set_money(actor->get_money() + m, true);
		}
		if (CurrentGameUI())
		{
			if (CurrentGameUI()->ActorMenu() && CurrentGameUI()->ActorMenu()->IsShown())
			{
				CurrentGameUI()->ActorMenu()->UpdateActor();
			}
			if (CurrentGameUI()->TradeWnd() && CurrentGameUI()->TradeWnd()->IsShown())
			{
				CurrentGameUI()->TradeWnd()->UpdatePrices();
			}
		}
	}
};

extern bool	IsGameTypeSingle();

static bool isValidSection(std::string_view section)
{
	std::string_view visual = pSettings->r_string(section.data(), "visual");
	shared_str full_path;

	if (visual.find(".ogf") == xr_string::npos)
	{
		full_path.printf("%s%s%s", FS.get_path(_game_meshes_)->m_Path, visual.data(), ".ogf");
	}
	else {
		full_path.printf("%s%s", FS.get_path(_game_meshes_)->m_Path, visual.data());
	}

	xr_strlwr(full_path);

	return FS.exist(full_path.c_str());
}

class CCC_DynAnomalies : public IConsole_Command
{
public:
	CCC_DynAnomalies(const char* N) : IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
	}

	virtual void Execute(const char* args) override
	{
		if (g_pGameLevel == nullptr || Level().dynamic_anomaly_manager() == nullptr)
		{
			Msg("! dynano: no level loaded");
			return;
		}
		CDynamicAnomalyManager& Manager = *Level().dynamic_anomaly_manager();

		string128 Command = {};
		string128 Argument = {};
		const int Count = sscanf(args, "%127s %127s", Command, Argument);
		if (Count < 1 || xr_strcmp(Command, "status") == 0)
		{
			Manager.LogStatus();
			return;
		}
		if (xr_strcmp(Command, "list") == 0)
		{
			Manager.LogClusters();
		}
		else if (xr_strcmp(Command, "on") == 0)
		{
			g_dynamic_anomalies = true;
		}
		else if (xr_strcmp(Command, "off") == 0)
		{
			g_dynamic_anomalies = false;
		}
		else if (xr_strcmp(Command, "air") == 0 && Count > 1)
		{
			g_dynamic_anomalies_air = atoi(Argument) != 0;
		}
		else if (xr_strcmp(Command, "artefacts") == 0 && Count > 1)
		{
			g_dynamic_anomalies_artefacts = atoi(Argument) != 0;
		}
		else if (xr_strcmp(Command, "density") == 0 && Count > 1)
		{
			g_dynamic_anomalies_density = std::clamp(static_cast<float>(atof(Argument)), 0.f, 4.f);
		}
		else if (xr_strcmp(Command, "reroll") == 0 || xr_strcmp(Command, "surge") == 0)
		{
			Manager.ForceReroll();
		}
		else if (xr_strcmp(Command, "clear") == 0)
		{
			Manager.ReleaseAll(true);
		}
		else if (xr_strcmp(Command, "reload") == 0)
		{
			Manager.ReloadConfig();
		}
		else
		{
			Info_Print();
			return;
		}
		Manager.LogStatus();
	}

	void Info_Print() const
	{
		Msg("dynano status | list | on | off | air <0/1> | artefacts <0/1> | density <0..4> | reroll (same as a surge) | clear (remove all until the next surge) | reload (re-read config)");
	}

	virtual void Info(TInfo& I) override
	{
		xr_strcpy(I, "status | list | on | off | air <0/1> | artefacts <0/1> | density <0..4> | reroll | surge | clear | reload");
	}
};

class CCC_GSpawn : public IConsole_Command {
public:
	CCC_GSpawn(const char* N) : IConsole_Command(N) {
	}

	virtual void Execute(const char* args) override {

		if (IsGameTypeSingle())
		{
			CActor* actor = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_actor() : nullptr;
			if (actor == nullptr)
			{
				return;
			}

			int count = 1;
			string128 nameSection = {};
			auto sc = sscanf_s(args, "%s %d", nameSection, (unsigned)sizeof(nameSection), &count);
			if (sc > 2) {
				Msg("! Failed to parse input");
				return;
			}

			if (!pSettings->section_exist(nameSection))
			{
				Msg("! Can't find section: %s", nameSection);
				return;
			}

			if (pSettings->line_exist(nameSection, "visual"))
			{
				if (!isValidSection(nameSection))
				{
					std::string_view visual = pSettings->r_string(nameSection, "visual");
					Msg("! Failed insert [%s] visual not found", nameSection);
					return;
				}
			}

			Fvector point;
			point.mad(Device.vCameraPosition, Device.vCameraDirection, HUD().GetCurrentRayQuery().range);

			for (size_t i = 0; i < count; i++) {
				auto item = Level().Server->game->alife().spawn_item(nameSection, point, 0, actor->ai_location().game_vertex_id(), ALife::INVALID_OBJECT_ID);
				item->cast_alife_object()->use_ai_locations(false);

				auto anomaly = item->cast_anomalous_zone();
				if (anomaly != nullptr) {
					CShapeData::shape_def _shape{};
					_shape.data.sphere.P.set(0.0f, 0.0f, 0.0f);
					_shape.data.sphere.R = 3;
					_shape.type = CShapeData::cfSphere;

					anomaly->assign_shapes(&_shape, 1);
					anomaly->m_owner_id = u32(-1);
					anomaly->m_space_restrictor_type = RestrictionSpace::eRestrictorTypeNone;
				}

				if (auto weapon = item->cast_item_weapon())
				{
					if (weapon->m_scope_status == ALife::eAddonAttachable)
					{
						weapon->m_addon_flags.set(CSE_ALifeItemWeapon::eWeaponAddonScope, true);
					}
					if (weapon->m_silencer_status == ALife::eAddonAttachable)
					{
						weapon->m_addon_flags.set(CSE_ALifeItemWeapon::eWeaponAddonSilencer, true);
					}
					if (weapon->m_grenade_launcher_status == ALife::eAddonAttachable)
					{
						weapon->m_addon_flags.set(CSE_ALifeItemWeapon::eWeaponAddonGrenadeLauncher, true);
					}
				}
			}
		}

		else 
		{
			string128 nameSection = {};
			int count = 1;
			auto sc = sscanf_s(args, "%s %d", nameSection, (unsigned)sizeof(nameSection), &count);
			if (sc > 2) {
				Msg("! Failed to parse input");
				return;
			}

			if (pSettings->section_exist(nameSection))
			{
				Fvector madPos;
				madPos.mad(Device.vCameraPosition, Device.vCameraDirection, HUD().GetCurrentRayQuery().range);

				NET_Packet		P;
				P.w_begin(M_REMOTE_CONTROL_CMD);
				string128 str;
				xr_sprintf(str, "spawn_on_position %s %f %f %f %d", nameSection, madPos.x, madPos.y, madPos.z, count);
				P.w_stringZ(str);
				Level().Send(P, net_flags(true, true));
			}
			else
			{
				Msg("! ERROR: bad command parameters.");
				Msg("Spawn item. Format: \"g_spawn <item section> <count>\"");
				return;
			}
		}
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override {

		if (IsGameTypeSingle())
		{
			if (!ai().get_alife())
			{
				Msg("! ALife simulator is needed to perform specified command!");
				return;
			}
		}

		for (CInifile::Sect& sect : pSettings->sections())
		{
			if (sect.line_exist("class"))
			{
				tips.push_back(sect.Name.c_str());
			}
		}
	}
};

class CCC_GSpawnOnDistance : public IConsole_Command
{
public:
	CCC_GSpawnOnDistance(const char* N)
		: IConsole_Command(N)
	{
	}

	virtual void Execute(const char* args) override
	{
		if (!g_pGameLevel || !IsGameTypeSingle() || !ai().get_alife() || !Level().Server || !Level().Server->game)
		{
			return;
		}

		CActor* actor = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_actor() : nullptr;
		if (actor == nullptr)
		{
			return;
		}

		int count = 1;
		float distance = -1.f;
		string128 nameSection = {};
		xr_string Arguments;
		// _GetItem uses a single separator; collapse whitespace before splitting.
		for (const char* Cursor = args ? args : ""; *Cursor; ++Cursor)
		{
			if (u8(*Cursor) <= u8(' '))
			{
				if (!Arguments.empty() && Arguments.back() != ' ')
				{
					Arguments += ' ';
				}
			}
			else
			{
				Arguments += *Cursor;
			}
		}
		_TrimRight(Arguments);
		const int ArgumentCount = _GetItemCount(Arguments.c_str(), ' ');
		xr_string Section;
		_GetItem(Arguments.c_str(), 0, Section, ' ');
		bool IsParsed = ArgumentCount >= 1 && ArgumentCount <= 3 && Section.size() < sizeof(nameSection);
		auto ParseNumberLambda = [](const xr_string& Token, auto& Value)
		{
			const char* First = Token.c_str();
			const char* Last = First + Token.size();
			if (First != Last && *First == '+')
			{
				++First;
				if (First != Last && (*First == '+' || *First == '-'))
				{
					return false;
				}
			}
			const auto Result = CharConv::FromChars(First, Last, Value);
			return Result.ec == std::errc{} && Result.ptr == Last;
		};
		if (IsParsed && ArgumentCount >= 2)
		{
			xr_string Token;
			_GetItem(Arguments.c_str(), 1, Token, ' ');
			IsParsed = ParseNumberLambda(Token, count);
			if (IsParsed && ArgumentCount == 3)
			{
				_GetItem(Arguments.c_str(), 2, Token, ' ');
				IsParsed = ParseNumberLambda(Token, distance);
			}
		}
		if (!IsParsed || count < 1 || count > 256 || !_valid(distance) ||
			(distance != -1.f && (distance <= 0.f || distance > 5000.f)))
		{
			Msg("! Format: g_spawn_on_distance <section> [count: 1..256] [distance in metres: 0..5000]");
			return;
		}
		xr_strcpy(nameSection, Section.c_str());

		if (!pSettings->section_exist(nameSection) || !pSettings->line_exist(nameSection,"class"))
		{
			Msg("! Can't find section: %s", nameSection);
			return;
		}

		if (pSettings->line_exist(nameSection, "visual"))
		{
			if (!isValidSection(nameSection))
			{
				std::string_view visual = pSettings->r_string(nameSection, "visual");
				Msg("! Failed insert [%s] visual not found", nameSection);
				return;
			}
		}

		Fvector direction = Device.vCameraDirection;
		if (!_valid(Device.vCameraPosition) || !_valid(direction) || direction.square_magnitude() < EPS_L)
		{
			Msg("! Cannot spawn: invalid camera position/direction");
			return;
		}
		direction.normalize();
		float dst = distance == -1.f ? 500.f : distance;
		collide::rq_result hit;
		if (Level().ObjectSpace.RayPick(Device.vCameraPosition,direction,dst,collide::rqtBoth,hit,actor))
			dst = hit.range;
		Fvector point;
		point.mad(Device.vCameraPosition,direction,dst);
		const u32 vertex = actor->ai_location().level_vertex_id();
		if (!_valid(point) || !ai().level_graph().valid_vertex_id(vertex))
		{
			Msg("! Cannot spawn: invalid position or actor AI vertex");
			return;
		}

		for (int i = 0; i < count; ++i)
		{
			auto item = Level().Server->game->alife().spawn_item(nameSection, point, vertex, actor->ai_location().game_vertex_id(), ALife::INVALID_OBJECT_ID);
			if (!item || !item->cast_alife_object())
			{
				Msg("! Cannot spawn ALife object: %s",nameSection);
				return;
			}
			item->cast_alife_object()->use_ai_locations(false);

			auto anomaly = item->cast_anomalous_zone();
			if (anomaly != nullptr)
			{
				CShapeData::shape_def _shape{};
				_shape.data.sphere.P.set(0.0f, 0.0f, 0.0f);
				_shape.data.sphere.R = 3;
				_shape.type = CShapeData::cfSphere;

				anomaly->assign_shapes(&_shape, 1);
				anomaly->m_owner_id = u32(-1);
				anomaly->m_space_restrictor_type = RestrictionSpace::eRestrictorTypeNone;
			}
		}
		
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
		if (IsGameTypeSingle())
		{
			if (!ai().get_alife())
			{
				Msg("! ALife simulator is needed to perform specified command!");
				return;
			}
		}

		for (CInifile::Sect& sect : pSettings->sections())
		{
			if (sect.line_exist("class"))
			{
				tips.push_back(sect.Name.c_str());
			}
		}
	}
};

#include "MonsterLogicTestSpawn.h"

#include "alife_smart_terrain_registry.h"
class CCC_SpawnSquad : public IConsole_Command {
public:
	CInifile* l_tpIniFile = NULL;
	vecTips m_tips;
	CCC_SpawnSquad(const char* N) : IConsole_Command(N){	bEmptyArgsHandled = false;};
	virtual ~CCC_SpawnSquad() override
	{
		xr_delete(l_tpIniFile);
	}
	const char* GetNearestSmartName()
	{
		const auto& objects = ai().alife().smart_terrains().objects();

		const auto I = std::min_element(objects.begin(), objects.end(), [](const auto& left, const auto& right)
			{
				if (!left.second->m_bOnline)
					return false;

				const float d1 = left.second->Position().distance_to_sqr(Device.vCameraPosition);
				const float d2 = right.second->Position().distance_to_sqr(Device.vCameraPosition);
				return d1 < d2;
			});

		if (I != objects.end() && I->second->m_bOnline)
			return I->second->name_replace();

		return "no_smarts";
	}

	const char* GetNearestSmartName_compact()
	{
		xr_map<float, const char*> smart_names;
		for (const auto& I : ai().alife().smart_terrains().objects())
		{
			if (I.second->m_bOnline)
				smart_names.insert(std::make_pair(I.second->Position().distance_to_sqr(Device.vCameraPosition), I.second->name_replace()));
		}
		return std::min_element(smart_names.begin(), smart_names.end())->second;
	}

	virtual void	Execute(const char* args) override
	{
		if (!IsGameTypeSingleCompatible())
		{
			Msg("! This command can be executed only in single player or FreeMP mode");
			return;
		}
		int count = 1;
		char nameSection[128] = {};
		auto sc = sscanf_s(args, "%s %d", nameSection, (unsigned)sizeof(nameSection), &count);
		if (sc > 2)
		{
			Msg("! Failed to parse input");
			return;
		}
		for (size_t i = 0; i < count; i++)
		{
			if (ai().script_engine().script_process(ScriptEngine::eScriptProcessorLevel))
			{
				string256 script_command;
				if(l_tpIniFile)
				{
					auto& section = l_tpIniFile->r_section(nameSection);
					if (section.line_exist("faction"))
					{
						xr_sprintf(script_command, "sim_board.get_sim_board():create_squad(\"%s\", sim_squad_scripted.sim_squad_scripted, sim_board.get_sim_board().smarts_by_names[\"%s\"], nil, \"%s\")", l_tpIniFile->r_string(nameSection, "faction"), GetNearestSmartName(), nameSection);
					}
					else
					{
						xr_sprintf(script_command, "xr_effects.create_squad(db.actor,nil,{\"%s\",\"%s\"})", nameSection, GetNearestSmartName());
					}
				}
				else
				{
					xr_sprintf(script_command, "xr_effects.create_squad(db.actor,nil,{\"%s\",\"%s\"})", nameSection, GetNearestSmartName());
				}
				ai().script_engine().script_process(ScriptEngine::eScriptProcessorLevel)->add_script(script_command, true, true);
			}
		}
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
		if (m_tips.empty())
		{
			
			bool has_CS = true;
			for (CInifile::Sect& sect : pSettings->sections())
			{
				if (sect.line_exist("faction") && (sect.line_exist("npc") || sect.line_exist("npc_in_squad")))
				{
					has_CS = false;
					m_tips.push_back(sect.Name);
				}
			}
			if (has_CS && !l_tpIniFile)
			{
				string_path S;
				FS.update_path(S, "$game_config$", "misc\\squad_descr.ltx");
				l_tpIniFile = new CInifile(S);
				for (CInifile::Sect& sect : l_tpIniFile->sections())
				{
					if (sect.line_exist("faction") && (sect.line_exist("npc") || sect.line_exist("npc_in_squad")))
						m_tips.push_back(sect.Name);
				}
			}
		}
		tips = m_tips;
	}
};

class CCC_SetCharComm : public IConsole_Command
{
public:
	CCC_SetCharComm(const char* N) : IConsole_Command(N) { };

	virtual void Execute(const char* args) override
	{
		if (!g_pGameLevel) return;
		if (!Level().CurrentControlEntity()) return;
		if (Level().CurrentControlEntity() && Level().CurrentControlEntity() != Actor()) return;
		int target = 0;
		string256 string;
		string[0] = 0;
		sscanf(args, "%255s %d", string, &target);
		if (target)
		{
			if (HUD().GetCurrentRayQuery().element >= 0 && HUD().GetCurrentRayQuery().valid())
			{
				if (CInventoryOwner* pIO = !HUD().GetCurrentRayQuery().IsStatic() ? const_cast<CObject*>(HUD().GetCurrentRayQuery().GetDynamic())->cast_inventory_owner() : nullptr)
				{
					CHARACTER_COMMUNITY	community_human;
					for (s32 i = 0; i < community_human.GetMaxIndex() + 1; ++i)
					{
						if (!xr_strcmp(community_human.GetByIndex(i)->id.c_str(), string))
						{
							community_human.set(string);
							pIO->SetCommunity(community_human.index());
						}
					}
				}
			}
		}
		else
		{
			if (CActor* pActor = Level().CurrentControlEntity()->cast_actor())
			{
				CHARACTER_COMMUNITY	community_human;
				for (s32 i = 0; i < community_human.GetMaxIndex() + 1; ++i)
				{
					if (!xr_strcmp(community_human.GetByIndex(i)->id.c_str(), string))
					{
						community_human.set(string);
						pActor->SetCommunity(community_human.index());
					}
				}
			}
		}
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
		CHARACTER_COMMUNITY	community_human;
		for (s32 i = 0; i < community_human.GetMaxIndex() + 1; ++i)
			tips.push_back(community_human.GetByIndex(i)->id.c_str());
	}
};
#include "monster_community.h"
class CCC_SetMonstComm : public IConsole_Command
{
public:
	CCC_SetMonstComm(const char* N) : IConsole_Command(N) { };

	virtual void Execute(const char* args) override
	{
		if (!g_pGameLevel) return;
		if (!Level().CurrentControlEntity()) return;
		if (Level().CurrentControlEntity() && Level().CurrentControlEntity() != Actor()) return;
		int target = 0;
		string256 string;
		string[0] = 0;
		sscanf(args, "%255s %d", string, &target);
		if (target)
		{
			if (HUD().GetCurrentRayQuery().element >= 0 && HUD().GetCurrentRayQuery().valid())
			{
				if (CEntityAlive* pEA = !HUD().GetCurrentRayQuery().IsStatic() ? const_cast<CObject*>(HUD().GetCurrentRayQuery().GetDynamic())->cast_entity_alive() : nullptr)
				{
					pEA->monster_community->set(string);
				}
			}
		}
		else
		{
			if (CActor* pActor = Level().CurrentControlEntity()->cast_actor())
			{
				pActor->monster_community->set(string);
			}
		}
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
		MONSTER_COMMUNITY	community_monster;
		for (MONSTER_COMMUNITY_INDEX i = 0; i < community_monster.GetMaxIndex() + 1; ++i)
		{
			tips.push_back(community_monster.GetByIndex(i)->id.c_str());
		}
	}
};

extern CSE_Abstract* CALifeSimulator__spawn_item2(CALifeSimulator* self_, const char* section, const Fvector& position,
	u32 level_vertex_id, GameGraph::_GRAPH_ID game_vertex_id, ALife::_OBJECT_ID id_parent);

class CCC_GSpawnToInventory : public IConsole_Command {
public:
	CCC_GSpawnToInventory(const char* N) : IConsole_Command(N) {
	}

	virtual void Execute(const char* args) override 
	{
		if (g_pGameLevel == nullptr) 
		{
			return;
		}

		CActor* actor = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_actor() : nullptr;
		if (actor == nullptr) 
		{
			return;
		}

		if (!IsGameTypeSingleCompatible())
		{
			Msg("! This command can be executed only in single player or FreeMP mode");
			return;
		}

		int count = 1;
		char nameSection[128] = {};
		auto sc = sscanf_s(args, "%s %d", nameSection, (unsigned)sizeof(nameSection), &count);
		if (sc > 2) 
		{
			Msg("! Failed to parse input");
			return;
		}

		if (!pSettings->section_exist(nameSection)) 
		{
			Msg("! Can't find section: %s", nameSection);
			return;
		}

		if (pSettings->line_exist(nameSection, "visual"))
		{
			if (!isValidSection(nameSection))
			{
				std::string_view visual = pSettings->r_string(nameSection, "visual");
				Msg("! Failed insert [%s] visual not found", nameSection);
				return;
			}
		}

		for (int i = 0; i < count; i++) 
		{
			CALifeSimulator__spawn_item2(&Level().Server->game->alife(), nameSection, actor->Position(), actor->ai_location().level_vertex_id(),
				actor->ai_location().game_vertex_id(), actor->ID());
		}
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override 
	{
		if (!ai().get_alife()) 
		{
			return;
		}

		for (CInifile::Sect& sect : pSettings->sections())
		{
			if (sect.line_exist("visual")
				&& isValidSection(sect.Name.c_str())
				&& sect.line_exist("cost") 
				&& sect.line_exist("inv_weight"))
			{
				tips.push_back(sect.Name.c_str());
			}
		}
	}
};

#include "../Include/xrRender/particles_systems_library_interface.hpp"
#include "../Layers/xrRenderPC_R4/PSLibrary.h"
#include "GamePersistent.h"
class CCC_Particle_TEST : public IConsole_Command
{
public:
	CCC_Particle_TEST(const char* N)
		: IConsole_Command(N) {
		bEmptyArgsHandled = true;
	};

	virtual void Execute(const char* args) override
	{
		if (!g_pGameLevel)
			return;
		if (!Level().CurrentControlEntity())
			return;

		collide::rq_result	l_rq;
		if (Level().ObjectSpace.RayPick(Device.vCameraPosition, Device.vCameraDirection, 1000.f, collide::rqtBoth, l_rq, Level().CurrentControlEntity()))
		{
			int count = 1;
			string256 string;
			string[0] = 0;
			sscanf(args, "%255s %d", string, &count);
			for (int i = 0; i < count; ++i)
			{
				xr_shared_ptr<CParticlesObject> pParticle = Particles::Details::Create(string, false);

				Fmatrix pos;
				pos.identity();
				pos.k.set(Level().CurrentControlEntity()->XFORM().k);
				Fvector::generate_orthonormal_basis_normalized(pos.k, pos.j, pos.i);

				pos.c.set(Fvector(Device.vCameraPosition).add(Fvector(Device.vCameraDirection).mul(l_rq.range)));
				pParticle->UpdateParent(pos, zero_vel);
				GamePersistent().ps_needtoplay.push_back(pParticle);
			}
		}
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
		particles_systems::library_interface const& library = GamePersistent().Environment().m_pRender->particles_systems_library();
		for (auto pi = library.vec_all_particles().begin(); pi != library.vec_all_particles().end(); ++pi)
			tips.push_back(pi->c_str());
	}
};

class CCC_SetGameTime : public IConsole_Command {
public:
	CCC_SetGameTime(const char* N) : IConsole_Command(N) {
	}

	virtual void Execute(const char* args) override
	{
		if (!g_pGamePersistent && !OnServer())
		{
			return;
		}

		u32 new_hours = 0, new_mins = 0;
		int sc = sscanf_s(args, "%u %u", &new_hours, &new_mins);

		if (new_hours > 24 || new_mins > 60)
		{
			Msg("! Time entered incorrectly");
			return;
		}

		luabind::object obj = luabind::newtable(ai().script_engine().lua());
		obj[1] = new_hours;
		obj[2] = new_mins;

		luabind::functor<void> funct;
		if (ai().script_engine().functor("xr_effects.set_game_time", funct))
		{
			funct(0, 0, obj);
		}
	}

	virtual void Info(TInfo& I) override
	{
		xr_strcpy(I, "Set new time");
	}
};
#ifndef MASTER_GOLD
class CCC_ChZLoggerTest : public IConsole_Command {
public:
	CCC_ChZLoggerTest(const char* N) : IConsole_Command(N) {
		bEmptyArgsHandled = true;
	};

	virtual void Execute(const char* args) override
	{

		Msg("======= types =======");
		
		LOG_INFO << "test info" << std::endl;
		LOG_ERROR << "test error" << std::endl;
		LOG_WARN << "test warn" << std::endl;
		LOG_DEBUG << "test dbg" << std::endl;

		Msg("======= data types =======");

		const char* cstr = "OK +_)(*&^%$#@!";
		LOG_INFO << "c_str: " << cstr << std::endl;

		xr_string xstr = "OK +_)(*&^%$#@!";
		LOG_INFO << "xr_str: " << xstr << std::endl;

		Msg("======= format =======");

		LOG_INFO << "IX" << "-" << "RAY" << " ENGINE" << std::endl << "\tHello!!!" << std::endl;
		LOG_INFO << "- HELLO";
		LOG_INFO << " WORLD";

	}
};
class CCC_ConsoleColors : public IConsole_Command {
public:
	CCC_ConsoleColors(const char* N) : IConsole_Command(N) {
		bEmptyArgsHandled = true;
	};

	virtual void Execute(const char* args) override
	{

		LOG_INFO << "Colors:\n";

		LOG_INFO << '~' << " - Example Text";
		LOG_INFO << '!' << " - Example Text";
		LOG_INFO << '@' << " - Example Text";
		LOG_INFO << '#' << " - Example Text";
		LOG_INFO << '$' << " - Example Text";
		LOG_INFO << '%' << " - Example Text";
		LOG_INFO << '^' << " - Example Text";
		LOG_INFO << '&' << " - Example Text";
		LOG_INFO << '*' << " - Example Text";
		LOG_INFO << '-' << " - Example Text";
		LOG_INFO << '+' << " - Example Text";
		LOG_INFO << '=' << " - Example Text";
		LOG_INFO << '/' << " - Example Text";
	}
};

class CCC_NoClip : public CCC_Mask32
{
public:
	CCC_NoClip(const char* N) : CCC_Mask32(N, &psActorFlags, AF_NO_CLIP) { bEmptyArgsHandled = true; }

	virtual void Execute(const char* args) override
	{
		if (xr_strlen(args) > 0)
			CCC_Mask32::Execute(args);
		
		if (!g_pGameLevel)
			return;
		
		if (Actor() &&
			Actor()->character_physics_support() &&
			Actor()->character_physics_support()->movement()->CharacterExist() &&
			!value->test(AF_NO_CLIP))
		{
			Actor()->character_physics_support()->movement()->EnableCharacter();
		}
	}
};

#endif

extern void RefreshNames();
extern void execute_console_command_deferred(CConsole* c, const char* string_to_execute);

class CCC_ChangeLanguage : public CCC_Token
{
	u32 _dummy;
public:
	CCC_ChangeLanguage(const char* N): CCC_Token(N, &_dummy, nullptr)
	{
		bEmptyArgsHandled = false;
	}

	virtual void Execute(const char* args) override
	{
		if (xr_strcmp(args, g_pStringTable->LangName().c_str()) == 0)
		{
			return;
		}

		auto it = std::find_if(g_pStringTable->languages_token.begin(), g_pStringTable->languages_token.end(),
			[args](const xr_token& item)
			{
				if (item.name == nullptr)
				{
					return false;
				}
				return !xr_strcmp(item.name, args);
			});

		if (it == g_pStringTable->languages_token.end())
		{
			return;
		}
		
		// reload language
		g_pStringTable->ReloadLanguage(args);

		g_Discord.SetStatus(g_pStringTable->translate(EngineExternal().GetTitle().c_str()).c_str());

		execute_console_command_deferred(Console, "ui_reload");
		
		if (g_pGamePersistent == nullptr)
		{
			return;
		}
		
		// reload language in menu
		if (MainMenu()->IsActive())
		{
			execute_console_command_deferred(Console, "main_menu 0");
			execute_console_command_deferred(Console, "main_menu 1");
		}
		
		if (g_pGameLevel != nullptr)
		{
			RefreshNames();
		}
	}

	virtual void Status(TStatus& S) override
	{
		xr_sprintf(S, sizeof(S), "%s", g_pStringTable->LangName().c_str());
	}

	virtual xr_token* GetToken() override
	{
		return g_pStringTable->languages_token.data();
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override {
		TStatus  cur;
		Status(cur);
		
		for (size_t i = 0; i < g_pStringTable->languages_token.size() - 1; i++)
		{
			if (g_pStringTable->languages_token[i].name != nullptr || g_pStringTable->languages_token[i].name[0])
			{
				tips.push_back(g_pStringTable->languages_token[i].name);
			}
		}
		IConsole_Command::fill_tips(tips, mode);
	}
};

class CCC_KillAllDestructible : public IConsole_Command
{
public:
	CCC_KillAllDestructible(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; }

	virtual void Execute(const char* args) override
	{
		if (!g_pGameLevel)
		{
			Msg("! kill_all_destructible: no active level");
			return;
		}

		for (u32 i = 0; i < Level().Objects.o_count(); ++i)
		{
			CObject* Object = Level().Objects.o_get_by_iterator(i);
			if (!Object || Object->getDestroy())
			{
				continue;
			}

			if (!Object->H_Parent())
			{
				if (CExplosive* Explosive = Object->cast_explosive())
				{
					if (!Explosive->IsExploding())
					{
						Fvector Normal;
						Explosive->FindNormal(Normal);
						Explosive->GenExplodeEvent(Object->Position(), Normal);
					}
				}
			}

			if (CEntity* Entity = Object->cast_entity())
			{
				if (Actor() && Entity->ID() == Actor()->ID())
				{
					continue;
				}

				if (Entity->g_Alive() && !Entity->AlreadyDie())
				{
					Entity->KillEntity(Entity->ID(), true);
					continue;
				}
			}

			if (CPHDestroyable* Destroyable = smart_cast<CPHDestroyable*>(Object))
			{
				if (Destroyable->CanDestroy())
				{
					Destroyable->Destroy(Object->ID(), "physic_destroyable_object");
					if (CPhysicsShellHolder* Holder = Object->cast_physics_shell_holder())
					{
						Holder->SheduleRegister();
					}
					continue;
				}
			}

			CGameObject* GameObject = Object->cast_game_object();
			CBreakableObject* Breakable = GameObject ? GameObject->cast_breakable_object() : nullptr;
			if (Breakable)
			{
				SHit Hit(1.f, Fvector().set(0.f, -1.f, 0.f), nullptr, BI_NONE, Fvector().set(0.f, 0.f, 0.f), 0.f, ALife::eHitTypeStrike, 0.f, false);
				Breakable->Hit(&Hit);
			}
		}
	}
};

class CCC_DestroyAllObjects : public IConsole_Command
{
public:
	CCC_DestroyAllObjects(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; }

	virtual void Execute(const char* args) override
	{
		if (!g_pGameLevel)
		{
			Msg("! destroy_all_objects: no active level");
			return;
		}

		for (u32 i = 0; i < Level().Objects.o_count(); ++i)
		{
			CObject* Object = Level().Objects.o_get_by_iterator(i);
			if (!Object || Object->getDestroy())
			{
				continue;
			}

			if (Actor() && Object->ID() == Actor()->ID())
			{
				continue;
			}

			if (Object->H_Parent())
			{
				continue;
			}

			if (CGameObject* GameObject = Object->cast_game_object())
			{
				GameObject->DestroyObject();
			}
		}
	}
};

class CCC_DestroyAllParticles : public IConsole_Command
{
public:
	CCC_DestroyAllParticles(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; }

	virtual void Execute(const char* args) override
	{
		CGamePersistent* Persistent = smart_cast<CGamePersistent*>(g_pGamePersistent);
		if (!Persistent)
		{
			Msg("! destroy_all_particles: no game persistent");
			return;
		}

		for (xr_shared_ptr<CParticlesObject>& Particle : Persistent->ps_active)
		{
			if (Particle)
			{
				Particle->Stop(false);
				Particle->Destroy();
			}
		}

		for (xr_shared_ptr<CParticlesObject>& Particle : Persistent->ps_active_deffer)
		{
			if (Particle)
			{
				Particle->Stop(false);
				Particle->Destroy();
			}
		}
	}
};

class CCC_GSpawnDestroyable : public IConsole_Command
{
public:
	CCC_GSpawnDestroyable(const char* N) : IConsole_Command(N) {}

	virtual void Execute(const char* args) override
	{
		if (!g_pGameLevel || !IsGameTypeSingle())
		{
			Msg("! g_spawn_destroyable: single player level required");
			return;
		}

		CActor* CurrentActor = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_actor() : nullptr;
		if (CurrentActor == nullptr)
		{
			return;
		}

		int Count = 1;
		string512 ModelName = {};
		int Parsed = sscanf_s(args, "%s %d", ModelName, (unsigned)sizeof(ModelName), &Count);
		if (Parsed < 1 || Parsed > 2 || Count < 1 || Count > 256)
		{
			Msg("! Format: g_spawn_destroyable <model> [count: 1..256]");
			return;
		}

		Fvector Point;
		Point.mad(Device.vCameraPosition, Device.vCameraDirection, HUD().GetCurrentRayQuery().range);

		for (int i = 0; i < Count; ++i)
		{
			CSE_Abstract* Item = Level().Server->game->alife().spawn_item("physic_destroyable_object", Point, 0, CurrentActor->ai_location().game_vertex_id(), ALife::INVALID_OBJECT_ID);
			if (Item == nullptr)
			{
				Msg("! Cannot spawn physic_destroyable_object");
				continue;
			}

			if (CSE_Visual* Visual = smart_cast<CSE_Visual*>(Item))
			{
				Visual->set_visual(ModelName);
			}

			if (CSE_ALifeObject* AlifeObject = Item->cast_alife_object())
			{
				AlifeObject->use_ai_locations(false);
			}
		}
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
		get_files_list(tips, _game_meshes_, ".ogf");
	}
};

void CCC_RegisterCommands()
{
	// options
	g_OptConCom.Init();
	CMD4(CCC_Integer, "particles_workers_count", &(int&)particles_workers_count, 1, 64);
	extern bool g_MtLevelEarly;
	CMD2(CCC_Boolean, "mt_level_early", &g_MtLevelEarly);
	extern bool g_MtAsyncLoad;
	CMD2(CCC_Boolean, "mt_async_load", &g_MtAsyncLoad);

	CMD1(CCC_ChangeLanguage, "language");

#ifdef DEBUG_DRAW
	CMD1(CCC_SetActorPosition, "set_actor_position");
	CMD1(CCC_SetWeather, "set_weather");
	CMD1(CCC_SetGameTime, "set_game_time");
	CMD1(CCC_ReceiveInfo, "g_info");
	CMD1(CCC_DisableInfo, "d_info");
	CMD1(CCC_GiveMoney, "g_money");
	CMD1(CCC_GSpawn, "g_spawn");
	CMD1(CCC_GSpawnMonsters, "g_spawn_monsters");
	CMD1(CCC_GSpawnOnDistance, "g_spawn_on_distance");
	CMD1(CCC_GSpawnOnDistance, "g_spawn_on_dist");
	CMD1(CCC_GSpawnToInventory, "g_spawn_inv");
	CMD1(CCC_SpawnSquad, "g_spawn_squad");
	CMD1(CCC_SetCharComm, "g_character_community");
	CMD1(CCC_SetMonstComm, "g_monster_community");

	CMD1(CCC_Particle_TEST, "g_ps_test");
	CMD1(CCC_Particle_TEST, "g_spawn_particles");

	CMD3(CCC_Mask32, "dbg_draw_lchangers", &dbg_net_Draw_Flags, dbg_draw_lchangers);

	CMD3(CCC_Mask32, "g_unlimited_fire", &psActorFlags, AF_INFINITE_FIRE);
	CMD3(CCC_Mask32, "g_unlimited_durability", &psActorFlags, AF_INFINITE_DURABILITY);

	CMD1(CCC_ChZLoggerTest, "chZLoggerTest");
	CMD1(CCC_ConsoleColors, "get_console_colors");
#endif
	CMD2(CCC_Boolean, "cl_cod_pickup_mode", &g_b_COD_PickUpMode);
	
	CMD1(CCC_MemStats, "stat_memory");
	// game
	CMD3(CCC_Mask32, "g_crouch_toggle", &psActorFlags, AF_CROUCH_TOGGLE);
	CMD1(CCC_GameDifficulty, "g_game_difficulty");
	CMD1(CCC_KillAllDestructible, "kill_all_destructible");
	CMD1(CCC_DestroyAllObjects, "destroy_all_objects");
	CMD1(CCC_DestroyAllParticles, "destroy_all_particles");
	CMD1(CCC_GSpawnDestroyable, "g_spawn_destroyable");

	CMD3(CCC_Mask32, "g_backrun", &psActorFlags, AF_RUN_BACKWARD);

	CMD4(CCC_Integer, "g_cam_fp_zoom", &m_look_cam_fp_zoom, 0, 1);
	CMD4(CCC_Integer, "g_flashlight_beam", &g_FlashlightBeam, 0, 1);
	CMD4(CCC_Integer, "g_flashlight_interference", &g_FlashlightInterference, 0, 1);
	CMD4(CCC_Integer, "g_nvg_procedural", &g_NightVisionProcedural, 0, 1);

	// alife
#ifdef DEBUG
	CMD1(CCC_ALifePath, "al_path");		// build path

#endif // DEBUG

	if (!Device.IsEditorMode()) {
		CMD1(CCC_ALifeSave, "save");		// save game
		CMD1(CCC_ALifeLoadFrom, "load");		// load game from ...
		CMD1(CCC_LoadLastSave, "load_last_save");		// load last saved game from ...
	}

	CMD1(CCC_FlushLog, "flush");		// flush log
	CMD1(CCC_ClearLog, "clear_log");
	CMD1(CCC_UI_Reload, "ui_reload");

#ifndef MASTER_GOLD
	CMD1(CCC_ALifeTimeFactor, "al_time_factor") // set time factor
	CMD1(CCC_ALifeSwitchDistance, "al_switch_distance") // set switch distance
	CMD1(CCC_ALifeProcessTime, "al_process_time") // set process time
	CMD1(CCC_ALifeObjectsPerUpdate, "al_objects_per_update") // set process time
	CMD1(CCC_ALifeSwitchFactor, "al_switch_factor") // set switch factor
#endif

	CMD3(CCC_Mask32, "hud_weapon", &psHUD_Flags, HUD_WEAPON);
	CMD3(CCC_Mask32, "hud_info", &psHUD_Flags, HUD_INFO);
	CMD3(CCC_Mask32, "hud_draw", &psHUD_Flags, HUD_DRAW);
	CMD3(CCC_Mask32, "hud_minimap", &psHUD_Flags, HUD_MINIMAP);
	CMD3(CCC_Mask32, "hud_hide_quick_slots", &psHUD_Flags, HUD_HIDE_QUICK_SLOTS);
	CMD3(CCC_Mask32, "hud_contextual_status", &psHUD_Flags, HUD_CONTEXTUAL_STATUS);

    // Cursor
    CMD2(CCC_Boolean, "ui_3d_cursor", &ui_3d_cursor);

	// hud
	psHUD_Flags.set(HUD_CROSSHAIR, true);
	psHUD_Flags.set(HUD_WEAPON, true);
	psHUD_Flags.set(HUD_DRAW, true);
	psHUD_Flags.set(HUD_INFO, true);
	psHUD_Flags.set(HUD_MINIMAP, true);

	CMD3(CCC_Mask32, "hud_crosshair", &psHUD_Flags, HUD_CROSSHAIR);
	CMD3(CCC_Mask32, "hud_crosshair_point", &psHUD_Flags, HUD_CROSSHAIR_POINT);
	CMD3(CCC_Mask32, "hud_crosshair_dist", &psHUD_Flags, HUD_CROSSHAIR_DIST);
	CMD3(CCC_Token, "hud_crosshair_mode", &crosshair_mode, hud_crosshair_modes);
	CMD4(CCC_Float, "hud_crosshair_inertia_factor", &crosshair_inertia_factor, 0.f, .999f);

	CMD4(CCC_Float, "hud_fov", &psHUD_FOV_def, 5.0f, 180.0f);
	CMD4(CCC_Float, "fov", &g_base_fov, 5.0f, 180.0f);
	CMD2(CCC_Boolean, "g_3d_scopes", &g_3d_scopes);
	if (EngineExternal().SupportsScopePiP())
	{
		CMD2(CCC_Boolean, "g_scope_pip", &Device.ScopeView.Enabled);
	}

	// Demo
	CMD1(CCC_DemoPlay, "demo_play");
	CMD1(CCC_DemoRecord, "demo_record");
	CMD1(CCC_DemoRecordSetPos, "demo_set_cam_position");

	extern float dr_cam_inert;
	CMD4(CCC_Float, "demo_record_cam_inert", &dr_cam_inert, 0.f, .999f);
	extern float dr_cam_pos_inert;
	CMD4(CCC_Float, "demo_record_cam_pos_inert", &dr_cam_pos_inert, 0.f, .999f);
	extern bool dr_disable_time_factor_influence;
	CMD2(CCC_Boolean, "demo_record_disable_time_factor_influence", &dr_disable_time_factor_influence);

#ifndef MASTER_GOLD
	CMD3(CCC_Mask64, "ai_obstacles_avoiding", &psAI_Flags, aiObstaclesAvoiding);
	CMD3(CCC_Mask64, "ai_obstacles_avoiding_static", &psAI_Flags, aiObstaclesAvoidingStatic);
	CMD3(CCC_Mask64, "ai_use_smart_covers", &psAI_Flags, aiUseSmartCovers);
	CMD3(CCC_Mask64, "ai_use_smart_covers_animation_slots", &psAI_Flags, (u32)aiUseSmartCoversAnimationSlot);
	CMD4(CCC_Float, "ai_smart_factor", &g_smart_cover_factor, 0.f, 1000000.f);
	CMD3(CCC_Mask64, "ai_dbg_lua", &psAI_Flags, aiLua);
	extern bool g_ai_monster_car_debug;
	CMD2(CCC_Boolean, "ai_dbg_car", &g_ai_monster_car_debug);
#endif // MASTER_GOLD

#ifdef DEBUG
	CMD4(CCC_Integer, "lua_gcstep", &psLUA_GCSTEP, 1, 1000);
	CMD3(CCC_Mask64, "ai_debug", &psAI_Flags, aiDebug);
	CMD3(CCC_Mask64, "ai_dbg_brain", &psAI_Flags, aiBrain);
	CMD3(CCC_Mask64, "ai_dbg_motion", &psAI_Flags, aiMotion);
	CMD3(CCC_Mask64, "ai_dbg_frustum", &psAI_Flags, aiFrustum);
	CMD3(CCC_Mask64, "ai_dbg_funcs", &psAI_Flags, aiFuncs);
	CMD3(CCC_Mask64, "ai_dbg_alife", &psAI_Flags, aiALife);
	CMD3(CCC_Mask64, "ai_dbg_goap", &psAI_Flags, aiGOAP);
	CMD3(CCC_Mask64, "ai_dbg_goap_script", &psAI_Flags, aiGOAPScript);
	CMD3(CCC_Mask64, "ai_dbg_goap_object", &psAI_Flags, aiGOAPObject);
	CMD3(CCC_Mask64, "ai_dbg_cover", &psAI_Flags, aiCover);
	CMD3(CCC_Mask64, "ai_dbg_anim", &psAI_Flags, aiAnimation);
	CMD3(CCC_Mask64, "ai_dbg_vision", &psAI_Flags, aiVision);
	CMD3(CCC_Mask64, "ai_dbg_monster", &psAI_Flags, aiMonsterDebug);
	CMD3(CCC_Mask64, "ai_dbg_stalker", &psAI_Flags, aiStalker);
	CMD3(CCC_Mask64, "ai_stats", &psAI_Flags, aiStats);
	CMD3(CCC_Mask64, "ai_dbg_destroy", &psAI_Flags, aiDestroy);
	CMD3(CCC_Mask64, "ai_dbg_serialize", &psAI_Flags, aiSerialize);
	CMD3(CCC_Mask64, "ai_dbg_dialogs", &psAI_Flags, aiDialogs);
	CMD3(CCC_Mask64, "ai_dbg_infoportion", &psAI_Flags, aiInfoPortion);

	CMD3(CCC_Mask64, "ai_draw_game_graph", &psAI_Flags, aiDrawGameGraph);
	CMD3(CCC_Mask64, "ai_draw_game_graph_stalkers", &psAI_Flags, aiDrawGameGraphStalkers);
	CMD3(CCC_Mask64, "ai_draw_game_graph_objects", &psAI_Flags, aiDrawGameGraphObjects);
	CMD3(CCC_Mask64, "ai_draw_game_graph_real_pos", &psAI_Flags, aiDrawGameGraphRealPos);

	CMD3(CCC_Mask64, "ai_nil_object_access", &psAI_Flags, aiNilObjectAccess);

	CMD3(CCC_Mask64, "ai_draw_visibility_rays", &psAI_Flags, aiDrawVisibilityRays);
	CMD3(CCC_Mask64, "ai_animation_stats", &psAI_Flags, aiAnimationStats);

	/////////////////////////////////////////////HIT ANIMATION////////////////////////////////////////////////////
	//float						power_factor				= 2.f;
	//float						rotational_power_factor		= 3.f;
	//float						side_sensitivity_threshold	= 0.2f;
	//float						anim_channel_factor			= 3.f;

	CMD4(CCC_Float, "hit_anims_power", &ghit_anims_params.power_factor, 0.0f, 100.0f);
	CMD4(CCC_Float, "hit_anims_rotational_power", &ghit_anims_params.rotational_power_factor, 0.0f, 100.0f);
	CMD4(CCC_Float, "hit_anims_side_sensitivity_threshold", &ghit_anims_params.side_sensitivity_threshold, 0.0f, 10.0f);
	CMD4(CCC_Float, "hit_anims_channel_factor", &ghit_anims_params.anim_channel_factor, 0.0f, 100.0f);
	//float	block_blend					= 0.1f;
	//float	reduce_blend				= 0.5f;
	//float	reduce_power_factor			= 0.5f;
	CMD4(CCC_Float, "hit_anims_block_blend", &ghit_anims_params.block_blend, 0.f, 1.f);
	CMD4(CCC_Float, "hit_anims_reduce_blend", &ghit_anims_params.reduce_blend, 0.f, 1.f);
	CMD4(CCC_Float, "hit_anims_reduce_blend_factor", &ghit_anims_params.reduce_power_factor, 0.0f, 1.0f);
	CMD4(CCC_Integer, "hit_anims_tune", &tune_hit_anims, 0, 1);
	/////////////////////////////////////////////HIT ANIMATION END////////////////////////////////////////////////////

	CMD1(CCC_DumpModelBones, "debug_dump_model_bones");

	CMD1(CCC_DrawGameGraphAll, "ai_draw_game_graph_all");
	CMD1(CCC_DrawGameGraphCurrent, "ai_draw_game_graph_current_level");
	CMD1(CCC_DrawGameGraphLevel, "ai_draw_game_graph_level");

	CMD4(CCC_Integer, "ai_dbg_inactive_time", &g_AI_inactive_time, 0, 1000000);

	CMD1(CCC_DebugNode, "ai_dbg_node");

	CMD1(CCC_ShowMonsterInfo, "ai_monster_info");
	CMD1(CCC_DebugFonts, "debug_fonts");

	CMD1(CCC_ShowAnimationStats, "ai_show_animation_stats");
#endif // DEBUG

#ifndef MASTER_GOLD
	CMD3(CCC_Mask64, "ai_ignore_actor", &psAI_Flags, aiIgnoreActor);
	CMD1(CCC_TuneAttachableItem, "dbg_adjust_attachable_item");
#endif // MASTER_GOLD

	// Physics
	CMD1(CCC_PHFps, "ph_frequency");
	CMD1(CCC_PHIterations, "ph_iterations");
#if !defined(IXRAY_PHYSICS_BOX3D) && (defined(DEBUG) || defined(DEBUG_DRAW))
	CMD3(CCC_PhFixes, "ph_collision_fixes", ph_console::CollisionFixesEnabled(), ph_console::SetCollisionFixes);
	CMD1(CCC_PhLCPDebug, "ph_lcp_debug");
#ifdef DEBUG_DRAW
	CMD1(CCC_CarCollisionDebug, "rs_car_collision_debug");
#endif
	CMD1(CCC_PhResetPenetration, "ph_reset_penetration");
#endif

#ifndef MASTER_GOLD
	CMD1(CCC_NoClip, "g_no_clip");
	CMD1(CCC_PHGravity, "ph_gravity");
	CMD4(CCC_FloatBlock, "ph_timefactor", &phTimefactor, 0.000001f, 1000.f);
	CMD4(CCC_FloatBlock, "ph_break_common_factor", &ph_console::phBreakCommonFactor, 0.f, 1000000000.f);
	CMD4(CCC_FloatBlock, "ph_rigid_break_weapon_factor", &ph_console::phRigidBreakWeaponFactor, 0.f, 1000000000.f);
	CMD4(CCC_Integer, "ph_tri_clear_disable_count", &ph_console::ph_tri_clear_disable_count, 0, 255);
	CMD4(CCC_FloatBlock, "ph_tri_query_ex_aabb_rate", &ph_console::ph_tri_query_ex_aabb_rate, 1.01f, 3.f);
	extern bool no_amb_effects;
	CMD2(CCC_Boolean, "g_no_amb_effects", &no_amb_effects);
#endif // DEBUG

#ifndef MASTER_GOLD
	CMD1(CCC_JumpToLevel, "jump_to_level");
	CMD3(CCC_Mask32, "g_god", &psActorFlags, AF_GOD_MODE);
	CMD3(CCC_Mask32, "g_unlimited_ammo", &psActorFlags, AF_UNLIMITED_AMMO);
	CMD1(CCC_Script, "run_script");
	CMD1(CCC_ScriptCommand, "run_string");
	CMD1(CCC_TimeFactor, "time_factor");

	CMD4(CCC_Float, "hud_adj_delta_pos", &_delta_pos, 0.0001f, 1.0f);
	CMD4(CCC_Float, "hud_adj_delta_rot", &_delta_rot, 0.0001f, 1.0f);

#endif // MASTER_GOLD

	CMD1(CCC_ReloadSystemLtx, "reload_system_ltx");
	CMD3(CCC_Mask32, "g_autopickup", &psActorFlags, AF_AUTO_PICKUP);
	CMD3(CCC_Mask32, "g_dynamic_music", &psActorFlags, AF_DYNAMIC_MUSIC);
	CMD3(CCC_Mask32, "g_important_save", &psActorFlags, AF_IMPORTANT_SAVE);
	CMD3(CCC_Mask32, "g_hit_slowmo", &psActorFlags, AF_HIT_SLOWMO);
	CMD2(CCC_Boolean, "3d_icons_adjust", &g_Adjust3dIcon);
    CMD4(CCC_Float, "3d_icons_adjust_value", &g_Adjust3dIconValue, 0.f, 10.f);

#ifdef DEBUG
	CMD3(CCC_Mask32, "dbg_draw_actor_alive", &dbg_net_Draw_Flags, dbg_draw_actor_alive);
	CMD3(CCC_Mask32, "dbg_draw_actor_dead", &dbg_net_Draw_Flags, dbg_draw_actor_dead);
	CMD3(CCC_Mask32, "dbg_draw_customzone", &dbg_net_Draw_Flags, dbg_draw_customzone);
	CMD3(CCC_Mask32, "dbg_draw_teamzone", &dbg_net_Draw_Flags, dbg_draw_teamzone);
	CMD3(CCC_Mask32, "dbg_draw_invitem", &dbg_net_Draw_Flags, dbg_draw_invitem);
	CMD3(CCC_Mask32, "dbg_draw_actor_phys", &dbg_net_Draw_Flags, dbg_draw_actor_phys);
	CMD3(CCC_Mask32, "dbg_draw_customdetector", &dbg_net_Draw_Flags, dbg_draw_customdetector);
	CMD3(CCC_Mask32, "dbg_destroy", &dbg_net_Draw_Flags, dbg_destroy);
	CMD3(CCC_Mask32, "dbg_draw_autopickupbox", &dbg_net_Draw_Flags, dbg_draw_autopickupbox);
	CMD3(CCC_Mask32, "dbg_draw_rp", &dbg_net_Draw_Flags, dbg_draw_rp);
	CMD3(CCC_Mask32, "dbg_draw_climbable", &dbg_net_Draw_Flags, dbg_draw_climbable);
	CMD3(CCC_Mask32, "dbg_draw_skeleton", &dbg_net_Draw_Flags, dbg_draw_skeleton);

	CMD3(CCC_Mask32, "dbg_draw_ph_contacts", &ph_dbg_draw_mask, phDbgDrawContacts);
	CMD3(CCC_Mask32, "dbg_draw_ph_enabled_aabbs", &ph_dbg_draw_mask, phDbgDrawEnabledAABBS);
	CMD3(CCC_Mask32, "dbg_draw_ph_intersected_tries", &ph_dbg_draw_mask, phDBgDrawIntersectedTries);
	CMD3(CCC_Mask32, "dbg_draw_ph_saved_tries", &ph_dbg_draw_mask, phDbgDrawSavedTries);
	CMD3(CCC_Mask32, "dbg_draw_ph_tri_trace", &ph_dbg_draw_mask, phDbgDrawTriTrace);
	CMD3(CCC_Mask32, "dbg_draw_ph_positive_tries", &ph_dbg_draw_mask, phDBgDrawPositiveTries);
	CMD3(CCC_Mask32, "dbg_draw_ph_negative_tries", &ph_dbg_draw_mask, phDBgDrawNegativeTries);
	CMD3(CCC_Mask32, "dbg_draw_ph_tri_test_aabb", &ph_dbg_draw_mask, phDbgDrawTriTestAABB);
	CMD3(CCC_Mask32, "dbg_draw_ph_tries_changes_sign", &ph_dbg_draw_mask, phDBgDrawTriesChangesSign);
	CMD3(CCC_Mask32, "dbg_draw_ph_tri_point", &ph_dbg_draw_mask, phDbgDrawTriPoint);
	CMD3(CCC_Mask32, "dbg_draw_ph_explosion_position", &ph_dbg_draw_mask, phDbgDrawExplosionPos);
	CMD3(CCC_Mask32, "dbg_draw_ph_statistics", &ph_dbg_draw_mask, phDbgDrawObjectStatistics);
	CMD3(CCC_Mask32, "dbg_draw_ph_mass_centres", &ph_dbg_draw_mask, phDbgDrawMassCenters);
	CMD3(CCC_Mask32, "dbg_draw_ph_death_boxes", &ph_dbg_draw_mask, phDbgDrawDeathActivationBox);
	CMD3(CCC_Mask32, "dbg_draw_ph_hit_app_pos", &ph_dbg_draw_mask, phHitApplicationPoints);
	CMD3(CCC_Mask32, "dbg_draw_ph_cashed_tries_stats", &ph_dbg_draw_mask, phDbgDrawCashedTriesStat);
	CMD3(CCC_Mask32, "dbg_draw_ph_car_dynamics", &ph_dbg_draw_mask, phDbgDrawCarDynamics);
	CMD3(CCC_Mask32, "dbg_draw_ph_car_plots", &ph_dbg_draw_mask, phDbgDrawCarPlots);
	CMD3(CCC_Mask32, "dbg_ph_ladder", &ph_dbg_draw_mask, phDbgLadder);
	CMD3(CCC_Mask32, "dbg_draw_ph_explosions", &ph_dbg_draw_mask, phDbgDrawExplosions);
	CMD3(CCC_Mask32, "dbg_draw_car_plots_all_trans", &ph_dbg_draw_mask, phDbgDrawCarAllTrnsm);
	CMD3(CCC_Mask32, "dbg_draw_ph_zbuffer_disable", &ph_dbg_draw_mask, phDbgDrawZDisable);
	CMD3(CCC_Mask32, "dbg_ph_obj_collision_damage", &ph_dbg_draw_mask, phDbgDispObjCollisionDammage);
	CMD_RADIOGROUPMASK2("dbg_ph_ai_always_phmove", &ph_dbg_draw_mask, phDbgAlwaysUseAiPhMove, "dbg_ph_ai_never_phmove", &ph_dbg_draw_mask, phDbgNeverUseAiPhMove);
	CMD3(CCC_Mask32, "dbg_ph_ik", &ph_dbg_draw_mask, phDbgIK);
	CMD3(CCC_Mask32, "dbg_ph_ik_off", &ph_dbg_draw_mask1, phDbgIKOff);
	CMD3(CCC_Mask32, "dbg_draw_ph_ik_goal", &ph_dbg_draw_mask, phDbgDrawIKGoal);
	CMD3(CCC_Mask32, "dbg_ph_ik_limits", &ph_dbg_draw_mask, phDbgIKLimits);
	CMD3(CCC_Mask32, "dbg_ph_character_control", &ph_dbg_draw_mask, phDbgCharacterControl);
	CMD3(CCC_Mask32, "dbg_draw_ph_ray_motions", &ph_dbg_draw_mask, phDbgDrawRayMotions);
	CMD4(CCC_Float, "dbg_ph_vel_collid_damage_to_display", &dbg_vel_collid_damage_to_display, 0.f, 1000.f);
	CMD2(CCC_Boolean, "dbg_draw_fb_crosshair", &g_bDrawFirstBulletCrosshair);
	CMD1(CCC_DbgPhTrackObj, "dbg_track_obj");
	CMD3(CCC_Mask32, "dbg_ph_actor_restriction", &ph_dbg_draw_mask1, ph_m1_DbgActorRestriction);
	CMD3(CCC_Mask32, "dbg_draw_ph_hit_anims", &ph_dbg_draw_mask1, phDbgHitAnims);
	CMD3(CCC_Mask32, "dbg_draw_ph_ik_limits", &ph_dbg_draw_mask1, phDbgDrawIKLimits);
	CMD3(CCC_Mask32, "dbg_draw_ph_ik_predict", &ph_dbg_draw_mask1, phDbgDrawIKPredict);
	CMD3(CCC_Mask32, "dbg_draw_ph_ik_collision", &ph_dbg_draw_mask1, phDbgDrawIKCollision);
	CMD3(CCC_Mask32, "dbg_draw_ph_ik_shift_object", &ph_dbg_draw_mask1, phDbgDrawIKSHiftObject);
	extern int ik_shift_object;
	CMD4(CCC_Integer, "ik_shift_object", &ik_shift_object, 0, 1);
	CMD3(CCC_Mask32, "dbg_draw_ph_ik_blending", &ph_dbg_draw_mask1, phDbgDrawIKBlending);
	CMD1(CCC_DBGDrawCashedClear, "dbg_ph_cashed_clear");
	extern bool dbg_draw_character_bones;
	extern bool dbg_draw_character_physics;
	extern bool dbg_draw_character_binds;
	extern bool dbg_draw_character_physics_pones;
	extern bool ik_cam_shift;
	CMD2(CCC_Boolean, "dbg_draw_character_bones", &dbg_draw_character_bones);
	CMD2(CCC_Boolean, "dbg_draw_character_physics", &dbg_draw_character_physics);
	CMD2(CCC_Boolean, "dbg_draw_character_binds", &dbg_draw_character_binds);
	CMD2(CCC_Boolean, "dbg_draw_character_physics_pones", &dbg_draw_character_physics_pones);

	CMD2(CCC_Boolean, "ik_cam_shift", &ik_cam_shift);

	extern	float ik_cam_shift_tolerance;
	CMD4(CCC_Float, "ik_cam_shift_tolerance", &ik_cam_shift_tolerance, 0.f, 2.f);
	extern float ik_cam_shift_speed;
	CMD4(CCC_Float, "ik_cam_shift_speed", &ik_cam_shift_speed, 0.f, 1.f);
	extern	bool dbg_draw_doors;
	CMD2(CCC_Boolean, "dbg_draw_doors", &dbg_draw_doors);

	extern 	bool dbg_draw_ragdoll_spawn;
	CMD2(CCC_Boolean, "dbg_draw_ragdoll_spawn", &dbg_draw_ragdoll_spawn);
	extern bool debug_step_info;
	extern bool debug_step_info_load;
	CMD2(CCC_Boolean, "debug_step_info", &debug_step_info);
	CMD2(CCC_Boolean, "debug_step_info_load", &debug_step_info_load);
	extern bool debug_character_material_load;
	CMD2(CCC_Boolean, "debug_character_material_load", &debug_character_material_load);
	extern XRPHYSICS_API bool dbg_draw_camera_collision;
	CMD2(CCC_Boolean, "dbg_draw_camera_collision", &dbg_draw_camera_collision);
	extern XRPHYSICS_API float	camera_collision_character_skin_depth;
	extern XRPHYSICS_API float	camera_collision_character_shift_z;
	CMD4(CCC_FloatBlock, "camera_collision_character_shift_z", &camera_collision_character_shift_z, 0.f, 1.f);
	CMD4(CCC_FloatBlock, "camera_collision_character_skin_depth", &camera_collision_character_skin_depth, 0.f, 1.f);
	extern bool	dbg_draw_animation_movement_controller;
	CMD2(CCC_Boolean, "dbg_draw_animation_movement_controller", &dbg_draw_animation_movement_controller);

	extern Flags32	dbg_track_obj_flags;
	CMD3(CCC_Mask32, "dbg_track_obj_blends_bp_0", &dbg_track_obj_flags, dbg_track_obj_blends_bp_0);
	CMD3(CCC_Mask32, "dbg_track_obj_blends_bp_1", &dbg_track_obj_flags, dbg_track_obj_blends_bp_1);
	CMD3(CCC_Mask32, "dbg_track_obj_blends_bp_2", &dbg_track_obj_flags, dbg_track_obj_blends_bp_2);
	CMD3(CCC_Mask32, "dbg_track_obj_blends_bp_3", &dbg_track_obj_flags, dbg_track_obj_blends_bp_3);
	CMD3(CCC_Mask32, "dbg_track_obj_blends_motion_name", &dbg_track_obj_flags, dbg_track_obj_blends_motion_name);
	CMD3(CCC_Mask32, "dbg_track_obj_blends_time", &dbg_track_obj_flags, dbg_track_obj_blends_time);

	CMD3(CCC_Mask32, "dbg_track_obj_blends_ammount", &dbg_track_obj_flags, dbg_track_obj_blends_ammount);
	CMD3(CCC_Mask32, "dbg_track_obj_blends_mix_params", &dbg_track_obj_flags, dbg_track_obj_blends_mix_params);
	CMD3(CCC_Mask32, "dbg_track_obj_blends_flags", &dbg_track_obj_flags, dbg_track_obj_blends_flags);
	CMD3(CCC_Mask32, "dbg_track_obj_blends_state", &dbg_track_obj_flags, dbg_track_obj_blends_state);
	CMD3(CCC_Mask32, "dbg_track_obj_blends_dump", &dbg_track_obj_flags, dbg_track_obj_blends_dump);

	CMD1(CCC_DbgVar, "dbg_var");

	extern float	dbg_text_height_scale;
	CMD4(CCC_FloatBlock, "dbg_text_height_scale", &dbg_text_height_scale, 0.2f, 5.f);

	CMD2(CCC_Boolean, "string_table_error_msg", &CStringTable::m_bWriteErrorsToLog);

	CMD1(CCC_DumpInfos, "dump_infos");
	CMD1(CCC_DumpTasks, "dump_tasks");
	CMD1(CCC_DumpMap, "dump_map");
	CMD1(CCC_DumpCreatures, "dump_creatures");
#endif

	CMD3(CCC_Mask32, "cl_dynamiccrosshair", &psHUD_Flags, HUD_CROSSHAIR_DYNAMIC);
	CMD1(CCC_MainMenu, "main_menu");

	CMD2(CCC_Boolean, "enable_dof_reload", &g_DofOptions.Reload);
	CMD2(CCC_Boolean, "r2_dynamic_dof", &g_DofOptions.Dynamic);
	CMD2(CCC_Boolean, "r2_const_zoomdof", &g_DofOptions.ConstantZoom);
	CMD2(CCC_Boolean, "enable_dof_hud_animator", &g_DofOptions.HudAnimator);
	CMD2(CCC_Boolean, "enable_dof_talk", &g_DofOptions.Talk);
	CMD2(CCC_Boolean, "r4_ndof_inventory", &g_DofOptions.Inventory);

#ifndef MASTER_GOLD
	CMD1(CCC_StartTimeSingle, "start_time_single");
	CMD4(CCC_TimeFactorSingle, "time_factor_single", &g_fTimeFactor, 0.f, 10000.0f);
#endif

	g_uCommonFlags.zero();
	g_uCommonFlags.set(flAiUseTorchDynamicLights, true);

	CMD3(CCC_Mask32, "ai_use_torch_dynamic_lights", &g_uCommonFlags, flAiUseTorchDynamicLights);

#ifndef MASTER_GOLD
	CMD4(CCC_Vector3, "psp_cam_offset_r", &CCameraLook2::m_cam_offset_r, Fvector().set(-1000, -1000, -1000), Fvector().set(1000, 1000, 1000));
	CMD4(CCC_Vector3, "psp_cam_offset_l", &CCameraLook2::m_cam_offset_l, Fvector().set(-1000, -1000, -1000), Fvector().set(1000, 1000, 1000));
	// Checks the crash handler and the dumps
	CMD1(CCC_Crash, "crash");
#endif // MASTER_GOLD

#ifdef DEBUG
	CMD1(CCC_DumpObjects, "dump_all_objects");
	CMD3(CCC_String, "stalker_death_anim", dbg_stalker_death_anim, 32);
	CMD2(CCC_Boolean, "death_anim_debug", &death_anim_debug);
	CMD2(CCC_Boolean, "dbg_imotion_draw_velocity", &dbg_imotion_draw_velocity);
	CMD2(CCC_Boolean, "dbg_imotion_collide_debug", &dbg_imotion_collide_debug);

	CMD2(CCC_Boolean, "dbg_imotion_draw_skeleton", &dbg_imotion_draw_skeleton);
	CMD4(CCC_Float, "dbg_imotion_draw_velocity_scale", &dbg_imotion_draw_velocity_scale, 0.0001f, 100.0f);

	CMD2(CCC_Boolean, "show_wnd_rect_all", &g_show_wnd_rect2);
	CMD2(CCC_Boolean, "dbg_show_ani_info", &g_ShowAnimationInfo);
	CMD2(CCC_Boolean, "dbg_dump_physics_step", &ph_console::g_bDebugDumpPhysicsStep);
	CMD1(CCC_InvUpgradesHierarchy, "inv_upgrades_hierarchy");
	CMD1(CCC_InvUpgradesCurItem, "inv_upgrades_cur_item");
	CMD4(CCC_Integer, "inv_upgrades_log", &g_upgrades_log, 0, 1);
	CMD1(CCC_InvDropAllItems, "inv_drop_all_items");

	extern bool dbg_moving_bones_snd_player;
	CMD2(CCC_Boolean, "dbg_bones_snd_player", &dbg_moving_bones_snd_player);
#endif
	CMD4(CCC_Float, "con_sensitive", &g_console_sensitive, 0.01f, 1.0f);
	CMD2(CCC_Boolean, "wpn_aim_toggle", &b_toggle_weapon_aim);

	CMD2(CCC_Boolean, "g_fight_fast_respawn", &g_fight_fast_respawn);

	CMD4(CCC_Float, "g_bobbing_factor", &g_bobbing_factor, 0.f, 1.0f);
	CMD4(CCC_Integer, "g_camera_rig", &g_camera_rig, -1, 1);
	CMD2(CCC_Boolean, "g_camera_anims", &g_camera_anims);

#ifdef DEBUG
	CMD4(CCC_Float, "ai_smart_cover_animation_speed_factor", &g_smart_cover_animation_speed_factor, .1f, 10.f);
	CMD4(CCC_Float, "air_resistance_epsilon", &air_resistance_epsilon, .0f, 1.f);
#endif // #ifdef DEBUG

#if defined(DEBUG) || defined(DEBUG_DRAW)
	extern bool rs_car_anti_gravity;
	CMD2(CCC_Boolean, "rs_car_anti_gravity", &rs_car_anti_gravity);
#endif

	CMD4(CCC_Integer, "g_sleep_time", &psActorSleepTime, 1, 24);
	
	CMD2(CCC_Boolean, "g_artefacts_on_hud", &g_artefacts_on_hud);

	CMD2(CCC_Boolean, "g_autosaves_enabled", &g_autosaves_enabled);

	CMD2(CCC_Boolean, "g_dynamic_anomalies", &g_dynamic_anomalies);
	CMD2(CCC_Boolean, "g_dynamic_anomalies_air", &g_dynamic_anomalies_air);
	CMD2(CCC_Boolean, "g_dynamic_anomalies_artefacts", &g_dynamic_anomalies_artefacts);
	CMD4(CCC_Float, "g_dynamic_anomalies_density", &g_dynamic_anomalies_density, 0.25f, 3.0f);
	CMD1(CCC_DynAnomalies, "dynano");
	CMD4(CCC_Integer, "g_autosaves_interval", &g_autosaves_interval, 1, 120);

#ifndef MASTER_GOLD
	extern bool rs_car_info;
	CMD2(CCC_Boolean, "rs_car_info", &rs_car_info);

	extern bool rs_car_slide_info;
	CMD2(CCC_Boolean, "rs_car_slide_info", &rs_car_slide_info);
#endif

#ifndef MASTER_GOLD
	extern bool rs_car_damage_debug;
	CMD2(CCC_Boolean, "rs_car_damage_debug", &rs_car_damage_debug);
#endif

	extern bool rs_car_auto_transmission;
	CMD2(CCC_Boolean, "rs_car_auto_transmission", &rs_car_auto_transmission);

#ifndef MASTER_GOLD
	extern bool rs_car_unlimitedfuel;
	CMD2(CCC_Boolean, "rs_car_unlimitedfuel", &rs_car_unlimitedfuel);
#endif

#ifndef MASTER_GOLD
	extern float rs_car_steer_factor;
	CMD4(CCC_Float, "rs_car_steer_factor", &rs_car_steer_factor, 0.25f, 3.f);

	extern float g_CarParticlesParentMotion;
	CMD4(CCC_CarParticlesParentMotion, "rs_car_particles_parent_motion", &g_CarParticlesParentMotion, -1.f, 2.f);
#endif

	extern float rs_car_fov_effects;
	CMD4(CCC_Float, "rs_car_fov_effects", &rs_car_fov_effects, 0.f, 2.f);

#ifdef DEBUG_DRAW
	extern float g_CarEnginePowerFactor;
	CMD4(CCC_Float, "rs_car_engine_power_factor", &g_CarEnginePowerFactor, 0.f, 10.f);
#endif

#ifndef MASTER_GOLD
	extern float rs_car_cam_angle;
	CMD4(CCC_Float, "rs_car_cam_angle", &rs_car_cam_angle, 0.f, 90.f);

	extern bool rs_car_god;
	CMD2(CCC_Boolean, "rs_car_god", &rs_car_god);

	extern bool rs_car_death_correction;
	CMD2(CCC_Boolean, "rs_car_death_correction", &rs_car_death_correction);

	CMD1(CCC_CarRepair, "rs_car_repair");
	CMD1(CCC_CarRefuel, "rs_car_refuel");
	CMD1(CarRechargeCommand, "rs_car_recharge");
	CMD1(CCC_ReloadCar, "rs_car_reload");
#endif

	extern float bullet_manager_time_factor;
	CMD4(CCC_Float, "bullet_manager_time_factor", &bullet_manager_time_factor, EPS_L, 10.f);

	extern int bullet_manager_frequency;
	CMD4(CCC_Integer, "bullet_manager_frequency", &bullet_manager_frequency, 10.f, 1000.f);

	extern bool bullet_manager_debug_trajectory;
	CMD2(CCC_Boolean, "bullet_manager_debug_trajectory", &bullet_manager_debug_trajectory);

	extern bool bullet_manager_simulation_stop;
	CMD2(CCC_Boolean, "bullet_manager_simulation_stop", &bullet_manager_simulation_stop);

#ifndef MASTER_GOLD
	CMD1(CCC_HudNavOwnershipSmoke, "hud_nav_ownership_smoke");
#endif

	CMD3(CCC_Token, "g_quicksaves_count", &m_iQuickSavesCount, quicksave_count_token);

#ifdef DEBUG
	extern bool g_ai_dbg_sight;
	CMD2(CCC_Boolean, "ai_dbg_sight", &g_ai_dbg_sight);

	extern bool g_ai_aim_use_smooth_aim;
	CMD2(CCC_Boolean, "ai_aim_use_smooth_aim", &g_ai_aim_use_smooth_aim);

	extern bool g_debug_doors;
	CMD2(CCC_Boolean, "ai_debug_doors", &g_debug_doors);
#endif // #ifdef DEBUG

	* g_last_saved_game = 0;

	CMD3(CCC_String, "slot_0", g_quick_use_slots[0], 32);
	CMD3(CCC_String, "slot_1", g_quick_use_slots[1], 32);
	CMD3(CCC_String, "slot_2", g_quick_use_slots[2], 32);
	CMD3(CCC_String, "slot_3", g_quick_use_slots[3], 32);

	CMD4(CCC_Integer, "keypress_on_start", &g_keypress_on_start, 0, 1);

	extern int ps_events_time_budget_ms;
	CMD4(CCC_Integer, "g_events_time_budget_ms", &ps_events_time_budget_ms, 0, 100);
	extern int ps_precache_events_budget_ms;
	CMD4(CCC_Integer, "g_precache_events_budget_ms", &ps_precache_events_budget_ms, 0, 100);

#ifdef XR_MP_BUILD
	register_mp_console_commands();
#endif // XR_MP_BUILD
}
