#include "stdafx.h"

#include "../xrCore/_std_extensions.h"
#include "imgui_impl_sdl3.h"
#include "IGame_Level.h"
#include "IGame_Persistent.h"
#include "Autotest.h"

static ERHI_API_LAYER CurrentAPILevel = ERHI_API_LAYER::D3D11;

#ifdef IXR_WINDOWS
extern bool g_BorderlessWindow;

namespace
{
	bool UseBorderlessWindow(SDL_Window* Window, u32 Width, u32 Height)
	{
		// A desktop-sized decorated window can leave the taskbar on top during loading.
		const SDL_DisplayMode* Desktop = SDL_GetDesktopDisplayMode(SDL_GetDisplayForWindow(Window));
		return g_BorderlessWindow || (Desktop && Desktop->w == int(Width) && Desktop->h == int(Height) &&
			!Core.ParamsData.test(ECoreParams::no_center_screen) && !Autotest::Active());
	}
}
#endif

extern ENGINE_API bool g_appLoaded;
void DrawMainViewport()
{
	ImGui::PushStyleVar(ImGuiStyleVar_WindowRounding, 0.0f);
	ImGui::PushStyleVar(ImGuiStyleVar_WindowBorderSize, 0.0f);
	ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(0.0f, 0.0f));

	const ImGuiViewport* Viewport = ImGui::GetMainViewport();
	ImGui::SetNextWindowViewport(Viewport->ID);

	if (g_appLoaded)
	{
		ImGui::SetNextWindowBgAlpha(0.f);
	}

	ImGui::SetNextWindowPos(Viewport->Pos);
	ImGui::SetNextWindowSize(ImVec2((float)Device.TargetWidth, (float)Device.TargetHeight));
	if (ImGui::Begin("Main", nullptr, ImGuiWindowFlags_NoDecoration | ImGuiWindowFlags_NoInputs)) {
		ImGui::SetCursorPos(ImVec2(0, 0));
		ImGui::GetWindowDrawList()->AddRect(Viewport->Pos, ImVec2((float)Device.TargetWidth + Viewport->Pos.x, (float)Device.TargetHeight + Viewport->Pos.y), 0xFFFFFFFF);
		ImGui::SetCursorPos(ImVec2(0, 0));
		ImGui::Image(GRHI->DevicePtr->RenderSRV, ImVec2((float)Device.TargetWidth, (float)Device.TargetHeight));
	}
	ImGui::End();

	ImGui::PopStyleVar();
	ImGui::PopStyleVar();
	ImGui::PopStyleVar();
}

void free_vid_mode_list()
{
	for (int i = 0; vid_mode_token[i].name; i++)
	{
		xr_free(vid_mode_token[i].name);
	}

	xr_free(vid_mode_token);
	vid_mode_token = nullptr;
}

void fill_vid_mode_list()
{
	if (vid_mode_token != nullptr)
		return;

	xr_vector<shared_str> _tmp = GRHI->DisplaySizeArray();
	u32 _cnt = (u32)_tmp.size() + 1;

	vid_mode_token = xr_alloc<xr_token>(_cnt);

	vid_mode_token[_cnt - 1].id = -1;
	vid_mode_token[_cnt - 1].name = nullptr;

	for (u32 i = 0; i < _tmp.size(); ++i)
	{
		vid_mode_token[i].id = i;
		vid_mode_token[i].name = xr_strdup(*_tmp[i]);
	}
}

bool CRenderDevice::InitRenderDeviceEditor()
{
	GRHI = new CRHI;
	fill_vid_mode_list();

	if (!GRHI->CreateDevice(ERHI_API_LAYER::D3D9))
	{
		return false;
	}

	Device.TargetWidth = psCurrentVidMode[0];
	Device.TargetHeight = psCurrentVidMode[1];
	CurrentAPILevel = ERHI_API_LAYER::D3D9;

	return true;
}

bool CRenderDevice::InitRenderDevice(ERHI_API_LAYER API)
{
	PROF_EVENT("InitRenderDevice");
	GRHI = new CRHI;

	fill_vid_mode_list();
#ifdef IXR_WINDOWS
	CImGuiManager& ImManager = CImGuiManager::Instance();

	ImManager.PlatformNewFrameCallback = ImGui_ImplSDL3_NewFrame;
	ImManager.PlatformDestroyCallback = ImGui_ImplSDL3_Shutdown;
	ImManager.PlatformInitCallback = []() { ImGui_ImplSDL3_InitForD3D(g_AppInfo.Window); };

	ImManager.InitPlatform();

	if (API == ERHI_API_LAYER::D3D11 && !Autotest::Active())
	{
		// Set the original window geometry before DXGI saves it for Alt+Tab.
		SDL_Window* Window = g_AppInfo.Window;
		const bool Exclusive = psDeviceFlags.is(rsFullscreen);
		SDL_SetWindowResizable(Window, Exclusive);
		SDL_SetWindowBordered(Window, !Exclusive && !UseBorderlessWindow(Window, psCurrentVidMode[0], psCurrentVidMode[1]));
		SDL_SetWindowSize(Window, psCurrentVidMode[0], psCurrentVidMode[1]);
		if (!Core.ParamsData.test(ECoreParams::no_center_screen))
		{
			SDL_SetWindowPosition(Window, SDL_WINDOWPOS_CENTERED, SDL_WINDOWPOS_CENTERED);
		}
	}

	ImManager.ApplyMainViewport(DrawMainViewport);
	ImManager.Subscribe("Dockspace", CImGuiManager::ERenderPriority::eHight, []()
	{
		auto& States = Engine.External.EditorStates;

		if (ImGui::BeginMainMenuBar()) 
		{
			if (ImGui::BeginMenu("File"))
			 {
				if (ImGui::MenuItem("Exit", "")) 
				{
					g_pEventManager->Event.Defer("KERNEL:disconnect");
					g_pEventManager->Event.Defer("KERNEL:quit");
				}

				ImGui::EndMenu();
			}

			if (ImGui::BeginMenu("View")) {
				ImGui::MenuItem("Actor InfoPortions", nullptr, &States[static_cast<u8>(EditorUI::ActorInfos)]);
				ImGui::MenuItem("Scenes Viewer", nullptr, &States[static_cast<u8>(EditorUI::ScenesViewer)]);

				// TODO: Необходима доработка, лог выводится некорректно
				//ImGui::MenuItem("Console", nullptr, &States[static_cast<u8>(EditorUI::CmdConsole)]);
				
				ImGui::MenuItem("Console variables", nullptr, &States[static_cast<u8>(EditorUI::CmdVars)]);
				
				// TODO: Необходима доработка
				// ImGui::MenuItem("Effectors", nullptr, &States[static_cast<u8>(EditorUI::CameraEffectors)]);

				ImGui::EndMenu();
			}

			if (ImGui::BeginMenu("Game"))
			{
				const bool CanOpenSpawnManager = g_pGameLevel && g_pGameLevel->bReady && g_pGameLevel->CurrentEntity();
				ImGui::MenuItem("Spawn Manager", nullptr, &States[static_cast<u8>(EditorUI::Game_SpawnManager)], CanOpenSpawnManager);
				ImGui::MenuItem("Weapon Manager", nullptr, &States[static_cast<u8>(EditorUI::Game_WeaponManager)]);
				ImGui::MenuItem("Search Manager", nullptr, &States[static_cast<u8>(EditorUI::Game_SearchManager)]);


				//ImGui::MenuItem("Time Manager", nullptr, &States[static_cast<u8>(EditorUI::Game_TimeManager)]);
				ImGui::MenuItem("Hud Adjust", nullptr, &States[static_cast<u8>(EditorUI::Game_HudAdjustManager)]);
				ImGui::MenuItem("Hud Adjust (Legacy)", nullptr, &States[static_cast<u8>(EditorUI::HudAdjust)]);
				ImGui::MenuItem("3rd Adjust", nullptr, &States[static_cast<u8>(EditorUI::Game_3rdAdjust)]);
				ImGui::MenuItem("3D Icons Adjust", nullptr, &States[static_cast<u8>(EditorUI::Game_3DIconAdjust)]);
				ImGui::MenuItem("Actor Animations", nullptr, &States[static_cast<u8>(EditorUI::Game_ActorAnimations)]);
				ImGui::MenuItem("Level Inspector", nullptr, &States[static_cast<u8>(EditorUI::LevelInspector)]);
				ImGui::MenuItem("Demo record", nullptr, &States[static_cast<u8>(EditorUI::Game_DemoRecord)]);
				if (ImGui::BeginMenu("Editors##InGame"))
				{
				ImGui::MenuItem("Weather Editor", nullptr, &States[static_cast<u8>(EditorUI::Weather)]);
				ImGui::MenuItem("Car Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_CarEditor)]);
				ImGui::MenuItem("PPE Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_PostProcessEffectorEditor)]);
				ImGui::SetItemTooltip("Post-Process Effector");

					ImGui::MenuItem("Texture Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_TextureEditor)]);
					ImGui::MenuItem("Quest Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_QuestEditor)]);
					ImGui::MenuItem("OMF", nullptr, &States[static_cast<u8>(EditorUI::Tools_OMFEditor)]);
					ImGui::MenuItem("Input", nullptr, &States[static_cast<u8>(EditorUI::Tools_InputManager)]);

					ImGui::EndMenu();
				}

				ImGui::EndMenu();
			}

			if (ImGui::BeginMenu("Debug"))
			{
				ImGui::MenuItem("UI Debug", nullptr, &States[static_cast<u8>(EditorUI::UI_General)]);
				ImGui::MenuItem("Shader Debug", nullptr, &States[static_cast<u8>(EditorUI::Shaders)]);
				ImGui::MenuItem("Render Debug", nullptr, &States[static_cast<u8>(EditorUI::DebugDraw)]);
				ImGui::MenuItem("ECS Viewer", nullptr, &States[static_cast<u8>(EditorUI::ECSViewer)]);
				ImGui::MenuItem("SVG Storage Viewer Debug", nullptr, &States[static_cast<u8>(EditorUI::Tools_RenderDebug_SVGStorageViewer)]);
			#if defined(IXRAY_PROFILER)
				if (ImGui::MenuItem("Optick Start Capture"))
				{
					PROF_START_CAPTURE();
				}

				if (ImGui::MenuItem("Optick Stop Capture"))
				{
					PROF_STOP_CAPTURE();

					string256 currentDate{};
					string256 currentTime{};

					Time time{};
					xr_strconcat(currentDate, time.GetYearString().c_str(), ".", time.GetMonthString().c_str(), ".", time.GetDayString().c_str());
					xr_strconcat(currentTime, time.GetHoursString().c_str(), ".", time.GetMinutesString().c_str(), ".", time.GetSecondsString().c_str());
					string_path optickFileName{};
					xr_strconcat(optickFileName, "ixray-optick-", currentDate, "-", currentTime, "-", Core.UserName, ".opt");

					PROF_SAVE_CAPTURE(optickFileName);
				}
			#endif
				
				ImGui::EndMenu();
			}

			if (ImGui::BeginMenu("Scripting"))
			{
				ImGui::MenuItem("Lua: Run code", nullptr, &States[static_cast<u8>(EditorUI::LuaCodespace)]);
				ImGui::MenuItem("Lua: Attach to VSCode", nullptr, &States[static_cast<u8>(EditorUI::LuaDebug)]);


				ImGui::EndMenu();
			}

			ImGui::MenuItem("Click `Alt`");
			ImGui::EndMainMenuBar();
		}

		const ImGuiViewport* Viewport = ImGui::GetMainViewport();
		ImGui::SetNextWindowPos(Viewport->WorkPos);
		ImGui::SetNextWindowSize(Viewport->WorkSize);
		ImGui::SetNextWindowViewport(Viewport->ID);
		ImGui::SetNextWindowBgAlpha(0);

		constexpr ImGuiWindowFlags dockspace_window_flags = 0
			| ImGuiWindowFlags_NoTitleBar
			| ImGuiWindowFlags_NoCollapse
			| ImGuiWindowFlags_NoResize
			| ImGuiWindowFlags_NoMove
			| ImGuiWindowFlags_NoDocking
			| ImGuiWindowFlags_NoNavFocus;
		ImGui::PushStyleVar(ImGuiStyleVar_WindowRounding, 0.0f);
		ImGui::PushStyleVar(ImGuiStyleVar_WindowBorderSize, 0.0f);
		ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(0.0f, 0.0f));
		if (ImGui::Begin("DockSpaceViewport_Main", nullptr, dockspace_window_flags)) 
		{
			ImGui::DockSpace(ImGui::GetID("DockSpace"), ImVec2(0.0f, 0.0f), ImGuiDockNodeFlags_PassthruCentralNode);
		}
		ImGui::End();
		ImGui::PopStyleVar();
		ImGui::PopStyleVar();
		ImGui::PopStyleVar();
	});
#endif
	GRHI->CreateDevice(API);

	Device.TargetWidth = psCurrentVidMode[0];
	Device.TargetHeight = psCurrentVidMode[1];
	CurrentAPILevel = API;
	return true;
}

void CRenderDevice::DestroyRenderDevice()
{
	CImGuiManager::Instance().Destroy();
	xr_delete(GRHI);

	free_vid_mode_list();
}

void* CRenderDevice::GetRenderDevice()
{
	if (GRHI == nullptr)
	{
		return nullptr;
	}

	return GRHI->DevicePtr->RawDevice;
}

void* CRenderDevice::GetSwapchain()
{
	return GRHI->GetSwapchain();
}

u32	CRenderDevice::GetSwapchainWidth()
{
	return TargetWidth;
}

u32	CRenderDevice::GetSwapchainHeight()
{
	return TargetHeight;
}

u32 CRenderDevice::GetTimeDeltaSafe(u32 starttime)
{
	u32 curtime = dwTimeGlobal;
	u32 result = curtime - starttime;

	if (result > curtime)
		result = u32(-1) - starttime + curtime;

	return result;
}

u32 CRenderDevice::GetTimeDeltaSafe(u32 starttime, u32 endtime)
{
	u32 result = endtime - starttime;

	if (result > endtime)
		result = u32(-1) - starttime + endtime;

	return result;
}

void CRenderDevice::ResizeBuffers(u32 Width, u32 Height)
{
	GRHI->ResizeBuffers(Width, Height);

	Device.TargetWidth = Width;
	Device.TargetHeight = Height;
}

void CRenderDevice::ResizeWindow(u32 width, u32 height)
{
	SDL_Window* Window = g_AppInfo.Window;
#ifdef IXR_WINDOWS
	if (CurrentAPILevel == ERHI_API_LAYER::D3D11)
	{
		// Leave SDL desktop fullscreen before DXGI takes ownership of the display.
		const SDL_WindowFlags Flags = SDL_GetWindowFlags(Window);
		bool Exclusive = psDeviceFlags.is(rsFullscreen) && !(Flags & SDL_WINDOW_HIDDEN);
		if (Exclusive && (Flags & SDL_WINDOW_FULLSCREEN) && (!SDL_SetWindowFullscreen(Window, false) || !SDL_SyncWindow(Window)))
		{
			Msg("! Could not leave borderless fullscreen: %s", SDL_GetError());
			Exclusive = false;
		}

		// A fixed-size SDL window clamps DXGI's resize to the old client area.
		if (Exclusive)
		{
			SDL_SetWindowResizable(Window, true);
			SDL_SetWindowBordered(Window, false);
		}
		Exclusive = SetD3D11Fullscreen(Exclusive);
		psDeviceFlags.set(rsFullscreen, Exclusive);
		if (Exclusive)
		{
			ResizeBuffers(width, height);
			return;
		}
		SDL_SetWindowResizable(Window, false);
		if (UseBorderlessWindow(Window, width, height))
		{
			int PixelWidth = 0;
			int PixelHeight = 0;
			if (SDL_SetWindowFullscreenMode(Window, nullptr) && SDL_SetWindowFullscreen(Window, true) &&
				SDL_SyncWindow(Window) && (SDL_GetWindowFlags(Window) & SDL_WINDOW_FULLSCREEN) &&
				SDL_GetWindowSizeInPixels(Window, &PixelWidth, &PixelHeight) && PixelWidth > 0 && PixelHeight > 0)
			{
				ResizeBuffers(PixelWidth, PixelHeight);
				return;
			}

			Msg("! Could not enter borderless fullscreen: %s", SDL_GetError());
		}
	}
#endif

	if (psDeviceFlags.is(rsFullscreen))
	{
		SDL_DisplayMode Mode = {};
		if (SDL_GetClosestFullscreenDisplayMode(SDL_GetDisplayForWindow(Window), width, height, 0.f, true, &Mode) &&
			Mode.w == int(width) && Mode.h == int(height) && SDL_SetWindowFullscreenMode(Window, &Mode) &&
			SDL_SetWindowFullscreen(Window, true) && SDL_SyncWindow(Window) && (SDL_GetWindowFlags(Window) & SDL_WINDOW_FULLSCREEN))
		{
			ResizeBuffers(width, height);
			return;
		}

		Msg("! Could not enter fullscreen at %ux%u: %s", width, height, SDL_GetError());
		psDeviceFlags.set(rsFullscreen, false);
	}

	SDL_SetWindowFullscreen(Window, false);
#ifdef IXR_WINDOWS
	if (CurrentAPILevel == ERHI_API_LAYER::D3D11)
	{
		SDL_SetWindowBordered(Window, true);
	}
#endif
	SDL_SetWindowSize(Window, width, height);
	if (!Core.ParamsData.test(ECoreParams::no_center_screen))
	{
		SDL_SetWindowPosition(Window, SDL_WINDOWPOS_CENTERED, SDL_WINDOWPOS_CENTERED);
	}

	ResizeBuffers(width, height);
}

RENDERDOC_API_1_6_0* CRenderDevice::GetRenderDocAPI()
{
	return pRDocAPI;
}

void CRenderDevice::BeginRender()
{
	PROF_EVENT("CRenderDevice::BeginRender");

#ifdef IXR_WINDOWS
	CImGuiManager::Instance().NewPlatformFrame();
	CImGuiManager::Instance().UpdateCapture();
#endif
}

extern int main_menu_fps_limit, fps_limit;

void CRenderDevice::EndRender()
{
	PROF_EVENT("CRenderDevice::EndRender")
    
	using tick = long long;
	using clock = std::chrono::high_resolution_clock;
    
	int TargetFps = fps_limit;
	if (g_pGamePersistent && g_pGamePersistent->m_pMainMenu && g_pGamePersistent->m_pMainMenu->IsActive())
	{
		TargetFps = main_menu_fps_limit;
	}
	else if (!g_dedicated_server && !g_pGameLevel && main_menu_fps_limit > 0)
	{
		// Startup videos play before the main menu opens. Respect both enabled limits.
		if (TargetFps == 0 || main_menu_fps_limit < TargetFps)
		{
			TargetFps = main_menu_fps_limit;
		}
	}

	if (TargetFps > 0)
	{
		static tick prev_ticks = clock::now().time_since_epoch().count();
		tick curr_ticks = clock::now().time_since_epoch().count();
        
		tick current_ticks = curr_ticks - prev_ticks;
		tick target_ticks = 1'000'000'000 / TargetFps;
		
		if (current_ticks < target_ticks)
		{
#if false
			auto ms_sleep = std::chrono::duration_cast<std::chrono::milliseconds>(
				std::chrono::nanoseconds(
						target_ticks - current_ticks
					)
				);

			{
				PROF_EVENT("FPS limiter - sleep")
				std::this_thread::sleep_for(ms_sleep);
			}
#else // precise fps limiter
			long long ticks_wait = curr_ticks + target_ticks - current_ticks;
			{
				PROF_EVENT("FPS limiter - spin wait")
				while (clock::now().time_since_epoch().count() < ticks_wait);
			}
#endif
		}
		prev_ticks = clock::now().time_since_epoch().count();
	}
}

