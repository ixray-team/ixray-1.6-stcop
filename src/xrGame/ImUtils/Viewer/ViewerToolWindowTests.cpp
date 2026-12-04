#include "StdAfx.h"
#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "../../Level.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "imgui_internal.h"

namespace ViewerLifecycleDetail
{
	const char* EditorName(ImUtils::Viewer::EViewerEditorKind kind);

	struct SToolWindowCheck
	{
		EditorUI Slot;
		const char* Name;
		const char* Window;
	};

	constexpr SToolWindowCheck ToolWindows[] =
	{
		{ EditorUI::ActorInfos, "Actor InfoPortions", "Actor InfoPortions" },
		{ EditorUI::ScenesViewer, "Scenes Viewer", "Scenes Viewer" },
		{ EditorUI::CmdVars, "Console variables", "DebugConsoleVars" },
		{ EditorUI::LevelInspector, "Level Inspector", "Level Inspector" },
		{ EditorUI::Game_SpawnManager, "Spawn Manager", "Spawn Manager" },
		{ EditorUI::Game_SearchManager, "Search Manager", "Search Manager" },
		{ EditorUI::Game_GraphEditor, "Graph Editor", "Graph Editor##InGame" },
		{ EditorUI::Game_WeaponManager, "Weapon Manager", "Weapon Manager" },
		{ EditorUI::Game_HudAdjustManager, "Hud Adjust", "Hud Adjust" },
		{ EditorUI::HudAdjust, "Legacy Hud Adjust", "HudAdjust" },
		{ EditorUI::Tools_OMFEditor, "OMF Editor", "OMF Editor##ToolsInGameImGui" },
		{ EditorUI::Game_WatchDebug, "Watch Debug", "Watch Debug" },
		{ EditorUI::Game_ActorAnimations, "Actor Animations", "Actor Animations" },
		{ EditorUI::Game_3rdAdjust, "3rd Person Adjust", "3rd Adjust" },
		{ EditorUI::Game_3DIconAdjust, "3D Icons Adjust", "3D Icons Adjust" },
		{ EditorUI::Game_DemoRecord, "Demo Record", "Demo Record" },
		{ EditorUI::Game_CinemaFilmMakerEditor, "Cinema Film Maker Editor", "Cinema Film Maker Editor###cinema_master" },
		{ EditorUI::CutsceneAdjust, "Cutscene Adjust", "CutsceneAdjust" },
		{ EditorUI::Weather, "Weather Editor", "###Weather" },
		{ EditorUI::Tools_DetailLayersEditor, "Detail Layers Editor", "Detail Layers Editor" },
		{ EditorUI::Tools_AIGridEditor, "AI Grid Editor", "AI Grid Editor" },
		{ EditorUI::Tools_CarEditor, "Car Editor", "Cars Editor" },
		{ EditorUI::Tools_PostProcessEffectorEditor, "PPE Editor", "Editor - [PPE]##ToolsInGameImGui" },
		{ EditorUI::Tools_TextureEditor, "Texture Editor", "Texture Editor" },
		{ EditorUI::Tools_QuestEditor, "Quest Editor", "Quest Editor" },
		{ EditorUI::Tools_InputManager, "Input Manager", "Editor - [Input]##ToolsInGameImGui" },
		{ EditorUI::Game_CameraRig, "Camera Rig", "Camera Rig" },
		{ EditorUI::Audio_General, "Audio Editor", "Audio Editor" },
		{ EditorUI::Audio_BusGraph, "Audio Bus Graph", "Audio Bus Graph" },
		{ EditorUI::UI_General, "UI Debugger", "UI Debugger" },
		{ EditorUI::Shaders, "Shader Debug", "GraphicDebug" },
		{ EditorUI::DebugDraw, "Render Debug", nullptr },
		{ EditorUI::ECSViewer, "ECS Viewer", "ECS Debugger" },
		{ EditorUI::Tools_RenderDebug_SVGStorageViewer, "SVG Storage Viewer", "Render Debug - SVG Storage" },
		{ EditorUI::Profiler, "Profiler", "##Profiler" },
		{ EditorUI::LuaCodespace, "Lua Coder", "Lua Coder" },
	};

	void CloseToolWindows()
	{
		for (const SToolWindowCheck& tool : ToolWindows)
			Engine.External.EditorStates[static_cast<u8>(tool.Slot)] = false;
	}
}

void ImUtils::Viewer::CViewerSession::TickToolWindowChecks()
{
	constexpr u32 count = static_cast<u32>(std::size(ViewerLifecycleDetail::ToolWindows));
	if (Lifecycle.CheckIndex >= count)
	{
		Msg("* [tool-ui] PASS: %u top-bar tools rendered with viewer '%s'", count, ViewerLifecycleDetail::EditorName(Lifecycle.ExpectedEditor));
		SetLifecycleStage(SViewerLifecycleTestState::EStage::NextEditor);
		return;
	}

	const ViewerLifecycleDetail::SToolWindowCheck& tool = ViewerLifecycleDetail::ToolWindows[Lifecycle.CheckIndex];
	if (tool.Slot == EditorUI::Game_CameraRig && !pSettings->read_if_exists<bool>("camera_rig", "enabled", false))
	{
		Msg("* [tool-ui] SKIP: Camera Rig is disabled in the active game configuration");
		++Lifecycle.CheckIndex;
		Lifecycle.CheckWait = 0;
		return;
	}

	bool& open = Engine.External.EditorStates[static_cast<u8>(tool.Slot)];
	if (Lifecycle.CheckWait == 0)
		open = true;
	++Lifecycle.CheckWait;
	if (Lifecycle.CheckWait < 8)
		return;

	bool passed = open;
	if (passed && tool.Window != nullptr)
	{
		const ImGuiWindow* window = ImGui::GetCurrentContext() != nullptr ? ImGui::FindWindowByName(tool.Window) : nullptr;
		passed = window != nullptr && window->WasActive;
	}
	if (!passed && Lifecycle.CheckWait < 600)
		return;

	open = false;
	if (!passed)
	{
		ViewerLifecycleDetail::CloseToolWindows();
		FinishLifecycleTest(false, tool.Name);
		return;
	}

	Msg("* [tool-ui] PASS: %s with viewer '%s'", tool.Name, ViewerLifecycleDetail::EditorName(Lifecycle.ExpectedEditor));
	++Lifecycle.CheckIndex;
	Lifecycle.CheckWait = 0;
}
#endif
