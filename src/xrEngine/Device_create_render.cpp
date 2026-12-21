#include "stdafx.h"

#include "imgui_impl_sdl3.h"
#include "IGame_Persistent.h"
#include "Autotest.h"
#include <imgui_internal.h>

static ERHI_API_LAYER CurrentAPILevel = ERHI_API_LAYER::D3D11;

extern ENGINE_API bool g_appLoaded;
void DrawProfilerOverlay();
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
	if (ImGui::Begin("Main", nullptr, ImGuiWindowFlags_NoDecoration | ImGuiWindowFlags_NoInputs))
	{
		ImGui::BringWindowToDisplayBack(ImGui::GetCurrentWindow());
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

	if (!GRHI->CreateDevice(ERHI_API_LAYER::D3D11))
	{
		return false;
	}

	Device.TargetWidth = psCurrentVidMode[0];
	Device.TargetHeight = psCurrentVidMode[1];
	CurrentAPILevel = ERHI_API_LAYER::D3D11;

	return true;
}

bool CRenderDevice::InitRenderDevice(ERHI_API_LAYER API)
{
	PROF_EVENT("InitRenderDevice");
	GRHI = new CRHI;

	fill_vid_mode_list();
#ifdef IXR_WINDOWS
	CImGuiManager::Engine().InitPlatform();

	CImGuiWindowRegistry& ImWindows = GImGUIManager->Windows();
	ImWindows.SetMainViewport(DrawMainViewport);
	ImWindows.Subscribe("Dockspace", ImGuiPriority::High, []()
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
				ImGui::MenuItem("Level Inspector", nullptr, &States[static_cast<u8>(EditorUI::LevelInspector)]);
				ImGui::MenuItem("Spawn Manager", nullptr, &States[static_cast<u8>(EditorUI::Game_SpawnManager)]);
				ImGui::MenuItem("DOF setup", nullptr, &States[static_cast<u8>(EditorUI::Game_DofSetup)]);

				if (ImGui::BeginMenu("World##InGame"))
				{
					ImGui::MenuItem("Search Manager", nullptr, &States[static_cast<u8>(EditorUI::Game_SearchManager)]);
					ImGui::MenuItem("Graph Editor", nullptr, &States[static_cast<u8>(EditorUI::Game_GraphEditor)]);

					ImGui::EndMenu();
				}

				if (ImGui::BeginMenu("Weapon & HUD##InGame"))
				{
					ImGui::MenuItem("Weapon Manager", nullptr, &States[static_cast<u8>(EditorUI::Game_WeaponManager)]);
					ImGui::MenuItem("Hud Adjust", nullptr, &States[static_cast<u8>(EditorUI::Game_HudAdjustManager)]);
					if (pSettings->section_exist("camera_rig") && pSettings->read_if_exists<bool>("camera_rig", "enabled", false))
					{
						ImGui::MenuItem("Camera Rig", nullptr, &States[static_cast<u8>(EditorUI::Game_CameraRig)]);
					}
					ImGui::MenuItem("OMF", nullptr, &States[static_cast<u8>(EditorUI::Tools_OMFEditor)]);
					ImGui::MenuItem("Watch Debug", nullptr, &States[static_cast<u8>(EditorUI::Game_WatchDebug)]);

					ImGui::EndMenu();
				}

				if (ImGui::BeginMenu("Actor##InGame"))
				{
					ImGui::MenuItem("Actor Animations", nullptr, &States[static_cast<u8>(EditorUI::Game_ActorAnimations)]);
					ImGui::MenuItem("3rd Adjust", nullptr, &States[static_cast<u8>(EditorUI::Game_3rdAdjust)]);

					ImGui::EndMenu();
				}

				if (ImGui::BeginMenu("UI##InGame"))
				{
					ImGui::MenuItem("3D Icons Adjust", nullptr, &States[static_cast<u8>(EditorUI::Game_3DIconAdjust)]);

					ImGui::EndMenu();
				}

				ImGui::MenuItem("Demo record", nullptr, &States[static_cast<u8>(EditorUI::Game_DemoRecord)]);
				ImGui::MenuItem("Cinema Film Maker Editor", nullptr, &States[static_cast<u8>(EditorUI::Game_CinemaFilmMakerEditor)]);
				ImGui::MenuItem("Cutscene Adjust", nullptr, &States[static_cast<u8>(EditorUI::CutsceneAdjust)]);
				if (ImGui::BeginMenu("Editors##InGame"))
				{
					ImGui::MenuItem("Cinema Editor", nullptr, &States[static_cast<u8>(EditorUI::Game_CinemaEditor)]);
					ImGui::MenuItem("Weather Editor", nullptr, &States[static_cast<u8>(EditorUI::Weather)]);
					ImGui::MenuItem("Detail Layers Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_DetailLayersEditor)]);
					ImGui::MenuItem("AI Grid Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_AIGridEditor)]);
					ImGui::MenuItem("Car Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_CarEditor)]);
					ImGui::MenuItem("PPE Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_PostProcessEffectorEditor)]);
					ImGui::SetItemTooltip("Post-Process Effector");

					ImGui::MenuItem("Texture Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_TextureEditor)]);
					ImGui::MenuItem("Quest Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_QuestEditor)]);
					ImGui::MenuItem("Input", nullptr, &States[static_cast<u8>(EditorUI::Tools_InputManager)]);
					if (ImGui::BeginMenu("Viewers"))
				{
					ImGui::MenuItem("Level Sandbox", nullptr, &States[static_cast<u8>(EditorUI::Tools_LevelViewer)]);
					ImGui::MenuItem("OGF Viewer", nullptr, &States[static_cast<u8>(EditorUI::Tools_OgfViewer)]);
					ImGui::MenuItem("Particle Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_ParticleEditor)]);
					ImGui::MenuItem("AI Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_AiEditor)]);
					ImGui::MenuItem("Material Editor", nullptr, &States[static_cast<u8>(EditorUI::Tools_MaterialEditor)]);
					ImGui::EndMenu();
				}

					ImGui::EndMenu();
				}

				ImGui::EndMenu();
			}

			if (ImGui::BeginMenu("Debug"))
			{
				ImGui::MenuItem("Audio Editor", nullptr, &States[static_cast<u8>(EditorUI::Audio_General)]);
				ImGui::MenuItem("Audio Bus Graph", nullptr, &States[static_cast<u8>(EditorUI::Audio_BusGraph)]);
				ImGui::MenuItem("UI Debug", nullptr, &States[static_cast<u8>(EditorUI::UI_General)]);
				ImGui::MenuItem("Shader Debug", nullptr, &States[static_cast<u8>(EditorUI::Shaders)]);
				ImGui::MenuItem("Render Debug", nullptr, &States[static_cast<u8>(EditorUI::DebugDraw)]);
				ImGui::MenuItem("Components Viewer", nullptr, &States[static_cast<u8>(EditorUI::ComponentsViewer)]);
				ImGui::MenuItem("SVG Storage Viewer Debug", nullptr, &States[static_cast<u8>(EditorUI::Tools_RenderDebug_SVGStorageViewer)]);
				ImGui::MenuItem("Profiler", nullptr, &States[static_cast<u8>(EditorUI::Profiler)]);
			#ifdef IXRAY_TRACE
				const bool Capturing = g_TraceRecorder.IsCapturing();
				if (ImGui::BeginMenu("Trace Capture", !Capturing))
				{
					if (ImGui::MenuItem("CPU + Memory"))
					{
						g_TraceRecorder.Start(Trace::ChannelAll);
					}
					if (ImGui::MenuItem("CPU"))
					{
						g_TraceRecorder.Start(Trace::ChannelCpu);
					}
					if (ImGui::MenuItem("Memory"))
					{
						g_TraceRecorder.Start(Trace::ChannelMemory);
					}
					if (ImGui::MenuItem("CPU + Memory + Call stacks"))
					{
						g_TraceRecorder.Start(Trace::ChannelAll | Trace::ChannelStacks);
					}
					if (ImGui::MenuItem("CPU + Sampling"))
					{
						g_TraceRecorder.Start(Trace::ChannelCpu | Trace::ChannelSamples);
					}
					ImGui::EndMenu();
				}

				if (ImGui::MenuItem("Stop Trace Capture", nullptr, false, Capturing))
				{
					g_TraceRecorder.Stop();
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
			| ImGuiWindowFlags_NoNavFocus
			| ImGuiWindowFlags_NoBringToFrontOnFocus;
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
#ifdef DEBUG_DRAW
	ImWindows.Subscribe("Profiler", ImGuiPriority::Low, DrawProfilerOverlay);
#endif
#endif
	GRHI->CreateDevice(API);

	Device.TargetWidth = psCurrentVidMode[0];
	Device.TargetHeight = psCurrentVidMode[1];
	CurrentAPILevel = API;
	return true;
}

void CRenderDevice::DestroyRenderDevice()
{
	CImGuiManager::Engine().DestroyPlatform();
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
	if (Autotest::Active())
		psDeviceFlags.set(rsFullscreen, FALSE);

	if (psDeviceFlags.is(rsFullscreen)) 
	{
#if defined(IXR_APPLE_SERIES)
		// Do not pin a display mode: SDL3 then uses the current desktop resolution, while a
		// mode that is missing from the list (a fresh install starts from 1024x768) leaves
		// the window windowed.
		SDL_SetWindowFullscreen(g_AppInfo.Window, SDL_WINDOW_FULLSCREEN);
#else
		SDL_DisplayMode displayMode = {};
		const SDL_DisplayID display = SDL_GetDisplayForWindow(g_AppInfo.Window);
		if (display != 0 && SDL_GetClosestFullscreenDisplayMode(display, int(width), int(height), 0.0f, false, &displayMode))
		{
			if (!SDL_SetWindowFullscreenMode(g_AppInfo.Window, &displayMode))
			{
				Msg("! Fullscreen mode %ux%u: %s", width, height, SDL_GetError());
			}
		}
		else
		{
			Msg("! No fullscreen mode %ux%u on the display: %s, using the desktop mode", width, height, SDL_GetError());
			SDL_SetWindowFullscreenMode(g_AppInfo.Window, nullptr);
		}
		if (!SDL_SetWindowFullscreen(g_AppInfo.Window, true))
		{
			Msg("! Fullscreen window: %s", SDL_GetError());
		}
#endif
	}
	else 
	{
		SDL_SetWindowFullscreen(g_AppInfo.Window, 0);
		SDL_SetWindowBordered(g_AppInfo.Window, true);
		SDL_SetWindowSize(g_AppInfo.Window, width, height);

		const bool bCentered = !Core.ParamsData.test(ECoreParams::no_center_screen);
		if (bCentered) {
			SDL_SetWindowPosition(g_AppInfo.Window, SDL_WINDOWPOS_CENTERED, SDL_WINDOWPOS_CENTERED);
		}
	}

	if (!g_dedicated_server && !Autotest::Active())
	{
		SDL_RaiseWindow(g_AppInfo.Window);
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
	CImGuiManager::Engine().NewPlatformFrame();
#endif
}

extern int main_menu_fps_limit, fps_limit;

void CRenderDevice::EndRender()
{
	PROF_EVENT("CRenderDevice::EndRender")
    
	using tick = long long;
	using clock = std::chrono::high_resolution_clock;
    
	bool main_menu_active = g_pGamePersistent						   &&
							g_pGamePersistent->m_pMainMenu			   &&
							g_pGamePersistent->m_pMainMenu->IsActive();

	const int target_fps = s_StartupActive ? 60 : (main_menu_active ? main_menu_fps_limit : fps_limit);
	if (target_fps > 0)
	{
		static tick prev_ticks = clock::now().time_since_epoch().count();
		tick curr_ticks = clock::now().time_since_epoch().count();
        
		tick current_ticks = curr_ticks - prev_ticks;
		tick target_ticks = 1'000'000'000 / target_fps;
		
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
