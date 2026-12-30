// LevelEditor.cpp : Определяет точку входа для приложения.
//
#include "stdafx.h"
#include "../xrECore/Editor/EditorAutotest.h"

#include "Engine/XrGameManager.h"
#include "Engine/XRayEditor.h"

#include "Editor/Utils/ContentView.h"
#include "Editor/Scene/LEPhysics.h"

#include "../../xrPlay/Splash.h"
#include "../../xrSound/Sound.h"

#include "../../xrEngine/std_classes.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/XR_IOConsole.h"
#include "../../xrEngine/IGame_Level.h"
#include "../../xrEngine/string_table.h"
#include "../../xrEngine/x_ray.h"
#include "../../xrEngine/xr_input.h"
#include "../../xrEngine/FPSCounter.h"

ECORE_API extern bool bIsLevelEditor;
void DragDrop(const xr_string&, int);

namespace
{
	bool IsLevelName(xr_string_view Name)
	{
		return !Name.empty() && Name.size() < 128 && Name.find_first_not_of("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-") == xr_string_view::npos;
	}

	bool BuildLevel(xr_string_view Name, bool SpawnOnly)
	{
		if (!IsLevelName(Name))
		{
			Msg("! [LevelBuild] Invalid scene name");
			return false;
		}

		xr_string File(Name.data(), Name.size());
		File += ".level";
		string_path Path;
		FS.update_path(Path, _maps_, File.c_str());
		Msg("[LevelBuild] Loading %s", Path);
		if (!FS.exist(Path) || !ExecCommand(COMMAND_LOAD, xr_string(Path)) || ELog.BatchError)
		{
			Msg("! [LevelBuild] Failed to load %s", Path);
			return false;
		}

		const char* Output = Scene->m_LevelOp.m_FNLevelPath.c_str();
		// PrepareFolders clears the destination. Only allow a single directory name.
		if (!Output || !IsLevelName(Output))
		{
			Msg("! [LevelBuild] Invalid output folder for %s", Path);
			return false;
		}

		Msg("[LevelBuild] Exporting %s", Output);
		const bool Built = SpawnOnly ? Builder.ExportSpawn() : Builder.Compile(false, false);
		const bool Success = Built && !UI->NeedAbort() && !ELog.BatchError;
		Msg("[LevelBuild] %s %s", Success ? "OK" : "FAILED", Output);
		xrLogger::FlushLog();
		return Success;
	}

	int BuildLevels(xr_string_view Names, bool SpawnOnly)
	{
		Scene->IsValidateAtMake = true;
		while (true)
		{
			const auto Separator = Names.find(',');
			if (!BuildLevel(Names.substr(0, Separator), SpawnOnly))
			{
				return 1;
			}
			if (Separator == xr_string_view::npos)
			{
				return 0;
			}
			Names.remove_prefix(Separator + 1);
		}
	}
}

int APIENTRY WinMain(HINSTANCE hInstance, HINSTANCE hPrevInstance, char* pCmdLine, int nCmdShow)
{
	// PIE runs on the editor loop and never enters CRenderDevice::Run.
	g_AppInfo.MainThread = std::this_thread::get_id();

	const auto Tests = EditorAutotest::ParseMode(pCmdLine);
	const bool Autotest = Tests != EditorAutotest::Mode::Disabled;
	bIsLevelEditor = true;
	constexpr xr_string_view SpawnOption = "-build_spawn_levels ";
	const xr_string_view Arguments(pCmdLine);
	const bool SpawnOnly = Arguments.contains(SpawnOption);
	const xr_string_view BatchOption = SpawnOnly ? SpawnOption : "-build_levels ";
	const auto BatchStart = Arguments.find(BatchOption);
	ELog.BatchMode = Autotest || BatchStart != xr_string_view::npos;
	int ExitCode = 0;
	if (ELog.BatchMode)
	{
		// Batch export needs sound metadata but no simultaneous playback.
		psSoundTargets = 32;
	}

	if (!SDL_Init(SDL_INIT_AUDIO | SDL_INIT_VIDEO | SDL_INIT_EVENTS))
	{
		Msg("! SDL_Init Error: %s", SDL_GetError());
		return ELog.BatchMode ? 1 : 0;
	}

	splash::SetBackground(IDB_LE);
	std::jthread s(splash::Show);

	splash::SetProgressStatus(5, "Initializing Debugger");

	Debug._initialize(false);
	
	splash::SetProgressStatus(10, "Initializing Core System");

	const char* FSName = "fs.ltx";
	const char* fsgame_ltx_name = "-fsltx ";
	string_path fsgame = "";

	if (strstr(pCmdLine, fsgame_ltx_name)) {
		int						sz = xr_strlen(fsgame_ltx_name);
		sscanf(strstr(pCmdLine, fsgame_ltx_name) + sz, "%[^ ] ", fsgame);
	}

	Core._initialize("LevelEditor", ELogCallback, 1, fsgame[0] ? fsgame : FSName);

	splash::SetProgressStatus(20, "Initializing Level Tools");

	Tools = new CLevelTool();
	LTools = static_cast<CLevelTool*>(Tools);

	splash::SetProgressStatus(25, "Registering UI Commands");

	UI = new CLevelMain();
	UI->RegisterCommands();
	UI->GeneralTabs.push_back({ "Scene View", nullptr });

	LUI = static_cast<CLevelMain*>(UI);

	splash::SetProgressStatus(30, "Creating Editor Scene");

	Scene = new EScene();
	EditorScene = Scene;

	splash::SetProgressStatus(25, "Initializing Content View");

	GContentView = new CContentView;

	splash::SetProgressStatus(30, "Creating Main UI Form");

	UIMainForm* MainForm = new UIMainForm();

	pApp = new XRayEditor();
	g_XrGameManager = new XrGameManager();
	g_SEFactoryManager = new XrSEFactoryManager();

	splash::SetProgressStatus(40, "Loading Game Materials");

	// Initialize APP
	GameMaterialLibraryEditors->Load();

	splash::SetProgressStatus(55, "Initializing Game Persistent Objects");

	g_pGamePersistent = static_cast<IGame_Persistent*>(g_XrGameManager->Create(CLSID_GAME_PERSISTANT));
	EDevice->seqAppStart.Process<&pureAppStart::OnAppStart>();

	splash::SetProgressStatus(65, "Setting Up Console");

	Console->Execute("default_controls");

	xr_strcpy(Console->ConfigFile, "user_editor.ltx");

	if (strstr(Core.Params, "-ltx ")) {
		string64 c_name;
		sscanf(strstr(Core.Params, "-ltx ") + 5, "%[^ ] ", c_name);
		xr_strcpy(Console->ConfigFile, c_name);
	}

	Console->ExecuteScript(Console->ConfigFile);

	Console->Hide();

	splash::SetProgressStatus(75, "Performing Final UI Setup");

	::MainForm = MainForm;
	UI->Push(MainForm, false);

	pFPSCounter = new XRay::Hardware::FPSCounter();

	bool NeedExit = false;
	splash::SetProgressStatus(85, "Performing Final Checks");
	MainForm->GetRenderForm()->DragFunctor = DragDrop;
	
	splash::SetProgressStatus(90, "Finalizing UI Setup");
	GContentView->Init();
	UI->PushBegin(GContentView);
	splash::SetProgressStatus(100, "Finalizing");
	splash::Close();
	while (!NeedExit)
	{
		SDL_Event Event;
		while (SDL_PollEvent(&Event))
		{
			switch (Event.type)
			{
			case SDL_EVENT_WINDOW_CLOSE_REQUESTED:
			{
				SDL_WindowID MainWndID = SDL_GetWindowID(g_AppInfo.Window);
				if (Event.window.windowID == MainWndID)
				{
					LUI->LoaderEvent.wait();
					GContentView->Destroy();
					NeedExit = true;
				}

				break;
			}
			case SDL_EVENT_WINDOW_RESIZED:
			{
				SDL_WindowID MainWndID = SDL_GetWindowID(g_AppInfo.Window);
				if (UI && REDevice && Event.window.windowID == MainWndID)
				{
					UI->Resize(Event.window.data1, Event.window.data2, true);
					EPrefs->SaveConfig();
				}
				break;
			}
			case SDL_EVENT_WINDOW_SHOWN:
			case SDL_EVENT_WINDOW_MOUSE_ENTER:
				Device.b_is_Active = true;
				//if (UI) UI->OnAppActivate();

				break;
			case SDL_EVENT_WINDOW_HIDDEN:
			case SDL_EVENT_WINDOW_MOUSE_LEAVE:
				Device.b_is_Active = !!psDeviceFlags.test(rsDeviceActive);
				//if (UI)UI->OnAppDeactivate();
				break;

			case SDL_EVENT_KEY_DOWN:
				if (UI)
				{
					UI->KeyDown(Event.key.scancode, UI->GetShiftState());
					UI->ApplyShortCutInput(Event.key.scancode);

					if (UI->IsPlayInEditor())
					{
						if (pInput->IsAcquire)
						{
							pInput->KeyboardButtonUpdate(Event.key.scancode, true);
						}
						else if (Event.key.scancode == SDL_SCANCODE_LALT)
						{
							pInput->acquire();
							UI->IsEnableInput = false;
							ShowCursor(false);
						}
					}
				}break;
			case SDL_EVENT_KEY_UP:
				if (UI) {
					UI->KeyUp(Event.key.scancode, UI->GetShiftState());
					if(UI->IsPlayInEditor() && pInput->IsAcquire) 
					{
						if (pInput->IsAcquire)
						{
							pInput->KeyboardButtonUpdate(Event.key.scancode, false);
						}
					}
				}
				break;
			case SDL_EVENT_MOUSE_MOTION:
			{
				if (UI->IsPlayInEditor() && !pInput->IsAcquire)
					break;

				pInput->MouseMotion(Event.motion.xrel, Event.motion.yrel);
			} break;
			case SDL_EVENT_MOUSE_WHEEL:
			{
				if (UI->IsPlayInEditor() && !pInput->IsAcquire)
					break;

				pInput->MouseScroll(Event.wheel.y);
			}break;
			case SDL_EVENT_MOUSE_BUTTON_DOWN:
			case SDL_EVENT_MOUSE_BUTTON_UP:
			{
				if (UI->IsPlayInEditor() && !pInput->IsAcquire)
					break;

				int mouse_button = 0;
				if (Event.button.button == SDL_BUTTON_LEFT) { mouse_button = 0; }
				if (Event.button.button == SDL_BUTTON_RIGHT) { mouse_button = 1; }
				if (Event.button.button == SDL_BUTTON_MIDDLE) { mouse_button = 2; }
				if (Event.type == SDL_EVENT_MOUSE_BUTTON_DOWN) {
					pInput->MousePressed(mouse_button);
				}
				else {
					pInput->MouseReleased(mouse_button);
				}
			}
			break;
			}

			if (!UI->ProcessEvent(&Event))
				break;
		}

		MainForm->Frame();

		if (ELog.BatchMode)
		{
			SDL_HideWindow(g_AppInfo.Window);
			if (Autotest)
			{
				ExitCode = !NeedExit && EditorAutotest::Run(Tests) ? 0 : 1;
			}
			else
			{
				const auto Names = Arguments.substr(BatchStart + BatchOption.size());
				ExitCode = NeedExit ? 1 : BuildLevels(Names.substr(0, Names.find(' ')), SpawnOnly);
			}
			if (!NeedExit)
			{
				GContentView->Destroy();
			}
			break;
		}

		if (g_pGamePersistent)
			g_pGamePersistent->UpdateParticles();
	}
	s.join();

	// PIE disconnect processes ownership events that still use physics and ALife.
	Scene->StopPlayInEditorNow();
	xr_delete(g_FontManager);

	g_scene_physics.DestroyAll();
	g_scene_physics.DestroyObjectSpace();

	xr_delete(MainForm);
	//очищение памяти таблицы строк
	CStringTable::Destroy();
	xr_delete(pApp);
	xr_delete(g_XrGameManager);
	xr_delete(g_SEFactoryManager);
	if (Autotest)
	{
		ExitCode = EditorAutotest::Finish(ExitCode == 0);
	}
	Core._destroy();
	return ExitCode;
}
