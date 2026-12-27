// ShaderEditor.cpp : Определяет точку входа для приложения.
//
#include "stdafx.h"
#include "../xrECore/Editor/EditorAutotest.h"
#include "../../xrEngine/xr_input.h"
#include "../xrPlay/Splash.h"

int APIENTRY WinMain(HINSTANCE hInstance, HINSTANCE hPrevInstance, char* pCmdLine, int nCmdShow)
{
	const auto Tests = EditorAutotest::ParseMode(pCmdLine);
	const bool Autotest = Tests != EditorAutotest::Mode::Disabled;
	ELog.BatchMode = Autotest;
	int ExitCode = Autotest ? 1 : 0;

	if (!SDL_Init(SDL_INIT_AUDIO | SDL_INIT_EVENTS))
	{
		Msg("! SDL_Init Error: %s", SDL_GetError());
		return ExitCode;
	}
	splash::SetBackground(IDB_SE);
	std::jthread s(splash::Show);

	splash::SetProgressStatus(5, "Initializing Debugger");

	Debug._initialize(false);

	splash::SetProgressStatus(15, "Initializing Core System");

    const char* FSName = "fs.ltx";
    const char* fsgame_ltx_name = "-fsltx ";
    string_path fsgame = "";

    if (strstr(pCmdLine, fsgame_ltx_name)) {
        int						sz = xr_strlen(fsgame_ltx_name);
        sscanf(strstr(pCmdLine, fsgame_ltx_name) + sz, "%[^ ] ", fsgame);
    }

    Core._initialize("Shader", ELogCallback, 1, fsgame[0] ? fsgame : FSName);

	splash::SetProgressStatus(35, "Initializing Shader Tools");

	Tools = new CShaderTool();
	STools = (CShaderTool*)Tools;

	splash::SetProgressStatus(60, "Registering UI Commands");

	UI = new CShaderMain();
	UI->RegisterCommands();

	splash::SetProgressStatus(85, "Creating Main UI Form");
	UIMainForm* MainForm = new UIMainForm();
	::MainForm = MainForm;
	UI->Push(MainForm, false);

	splash::SetProgressStatus(100, "Finalizing");
	splash::Close();

	bool NeedExit = false;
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
					EPrefs->SaveConfig();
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
				Device.b_is_Active = false;
				//if (UI)UI->OnAppDeactivate();
				break;

			case SDL_EVENT_KEY_DOWN:
				if (UI)UI->KeyDown(Event.key.scancode, UI->GetShiftState());
				break;
			case SDL_EVENT_KEY_UP:
				if (UI)UI->KeyUp(Event.key.scancode, UI->GetShiftState());
				break;

			case SDL_EVENT_MOUSE_MOTION:
				pInput->MouseMotion(Event.motion.xrel, Event.motion.yrel);
				break;
			case SDL_EVENT_MOUSE_WHEEL:
				pInput->MouseScroll(Event.wheel.y);
				break;

			case SDL_EVENT_MOUSE_BUTTON_DOWN:
			case SDL_EVENT_MOUSE_BUTTON_UP:
			{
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
		if (Autotest)
		{
			SDL_HideWindow(g_AppInfo.Window);
			ExitCode = !NeedExit && EditorAutotest::Run(Tests) ? 0 : 1;
			break;
		}
	}
	s.join();
	xr_delete(MainForm);
	if (Autotest)
	{
		ExitCode = EditorAutotest::Finish(ExitCode == 0);
	}
	Core._destroy();
	return ExitCode;
}
