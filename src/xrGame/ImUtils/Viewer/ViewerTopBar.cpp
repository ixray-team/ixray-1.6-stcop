#include "StdAfx.h"
#include "ViewerTopBar.h"
#include "ViewerSession.h"
#include "ViewerSceneStorage.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../../xrCore/FS_internal.h"
#include "../../../xrCore/Kernel/appinfo.h"
#include <imgui_internal.h>
#include <filesystem>

namespace ImUtils::Viewer
{
	namespace ViewerTopBarDetail
	{
		constexpr u32 ShortcutMagic = 0x56534353;
		constexpr u32 ShortcutVersion = 1;
		constexpr u32 ModifierMask = SDL_KMOD_CTRL | SDL_KMOD_ALT | SDL_KMOD_SHIFT;

		const char* ActionLabel(EViewerShortcutAction action)
		{
			constexpr const char* Labels[] = { "Open", "Open recent", "Close", "Simulate", "Settings", "Save scene", "Undo", "Redo" };
			return Labels[u32(action)];
		}

		void ShortcutText(const SViewerShortcut& shortcut, string64& text)
		{
			text[0] = 0;
			if (shortcut.Modifiers & SDL_KMOD_CTRL)
				xr_strcat(text, "Ctrl+");
			if (shortcut.Modifiers & SDL_KMOD_ALT)
				xr_strcat(text, "Alt+");
			if (shortcut.Modifiers & SDL_KMOD_SHIFT)
				xr_strcat(text, "Shift+");
			xr_strcat(text, SDL_GetScancodeName(SDL_Scancode(shortcut.Key)));
		}

		void SettingsPath(EViewerEditorKind kind, string_path& path)
		{
			const char* folder = CViewerSceneStorage::Folder(kind);
			if (folder == nullptr)
			{
				path[0] = 0;
				return;
			}
			const xr_string relative = xr_string(folder) + "\\shortcuts.bin";
			FS.update_path(path, _app_data_root_, relative.c_str());
		}

		void SaveShortcuts(CViewerSession& session)
		{
			const EViewerEditorKind kind = session.ActivePreset().EditorKind;
			string_path path;
			SettingsPath(kind, path);
			if (path[0] == 0)
				return;
			std::error_code error;
			std::filesystem::create_directories(std::filesystem::path(path).parent_path(), error);
			if (error)
				return;
			CFileWriter file(path, EFileWriterMode::Truncate);
			if (!file.valid())
				return;
			const SViewerShortcutSet& shortcuts = session.GetWindowState().Shortcuts[u32(kind)];
			file.w_u32(ShortcutMagic);
			file.w_u32(ShortcutVersion);
			file.w_u32(u32(kind));
			file.w_u32(u32(EViewerShortcutAction::Count));
			for (const SViewerShortcut& shortcut : shortcuts.Bindings)
			{
				file.w_u32(shortcut.Key);
				file.w_u32(shortcut.Modifiers);
			}
			file.flush();
		}

		void LoadShortcuts(CViewerSession& session)
		{
			const EViewerEditorKind kind = session.ActivePreset().EditorKind;
			SViewerWindowState& state = session.GetWindowState();
			state.Shortcuts[u32(kind)] = DefaultViewerShortcuts();
			string_path path;
			SettingsPath(kind, path);
			if (path[0] == 0)
				return;
			IReader* file = FS.r_open(path);
			if (file == nullptr)
				return;
			SViewerShortcutSet candidate;
			const bool valid = file->elapsed() >= 16 && file->r_u32() == ShortcutMagic && file->r_u32() == ShortcutVersion && file->r_u32() == u32(kind) && file->r_u32() == u32(EViewerShortcutAction::Count);
			bool fieldsValid = valid;
			for (SViewerShortcut& shortcut : candidate.Bindings)
			{
				if (!fieldsValid || file->elapsed() < sizeof(SViewerShortcut))
					break;
				shortcut.Key = file->r_u32();
				shortcut.Modifiers = file->r_u32();
				fieldsValid = shortcut.Key < SDL_SCANCODE_COUNT && (shortcut.Modifiers & ~ModifierMask) == 0;
			}
			if (fieldsValid && file->eof())
				state.Shortcuts[u32(kind)] = candidate;
			else
				Msg("! Viewer settings: ignoring malformed shortcuts in '%s'", path);
			FS.r_close(file);
		}

		void EnsureShortcuts(CViewerSession& session)
		{
			const u32 kind = u32(session.ActivePreset().EditorKind);
			SViewerWindowState& state = session.GetWindowState();
			const u32 bit = 1u << kind;
			if (state.ShortcutSetsLoaded & bit)
				return;
			state.ShortcutSetsLoaded |= bit;
			LoadShortcuts(session);
		}

		bool Matches(CViewerSession& session, EViewerShortcutAction action)
		{
			const SViewerShortcut& shortcut = session.GetWindowState().Shortcuts[u32(session.ActivePreset().EditorKind)].Bindings[u32(action)];
			const ImGuiIO& io = ImGui::GetIO();
			return shortcut.Key < SDL_SCANCODE_COUNT && pInput->iGetAsyncKeyState(int(shortcut.Key)) && io.KeyCtrl == ((shortcut.Modifiers & SDL_KMOD_CTRL) != 0) &&
				io.KeyAlt == ((shortcut.Modifiers & SDL_KMOD_ALT) != 0) && io.KeyShift == ((shortcut.Modifiers & SDL_KMOD_SHIFT) != 0);
		}

		void Execute(CViewerSession& session, EViewerShortcutAction action)
		{
			SViewerWindowState& state = session.GetWindowState();
			switch (action)
			{
			case EViewerShortcutAction::Open:
			case EViewerShortcutAction::OpenRecent:
				state.SettingsOpen = false;
				session.OpenSavedScenes(CViewerSceneStorage::Folder(session.ActivePreset().EditorKind));
				break;
			case EViewerShortcutAction::Close:
				if (state.SettingsOpen)
				{
					state.SettingsOpen = false;
					state.ShortcutCapture = -1;
				}
				else
				{
					state.ShowScenePicker = false;
					SetViewerEditorVisible(session.ActivePreset().EditorKind, false);
					SViewerRequest request;
					request.Type = EViewerRequest::StopSession;
					session.PushRequest(request);
				}
				break;
			case EViewerShortcutAction::Simulate:
			{
				if (!session.IsActive() || session.Mode() == nullptr || !session.Mode()->CanSimulate())
					break;
				SViewerRequest request;
				request.Type = EViewerRequest::SetSimulation;
				request.BoolValue = !session.Mode()->IsSimulating();
#if defined(IXRAY_UNIT_TEST)
				Msg("* [viewer-topbar] request Simulate=%d editor=%u", request.BoolValue, u32(session.ActivePreset().EditorKind));
#endif
				session.PushRequest(request);
				break;
			}
			case EViewerShortcutAction::Settings:
				if (state.SettingsOpen)
					state.SettingsOpen = false;
				else
				{
					state.ShowScenePicker = false;
					state.SettingsRequested = true;
				}
				state.ShortcutCapture = -1;
				GImGUIManager->SetCaptureInputs(!(state.SimulationCursorOwned && !state.SettingsOpen));
				break;
			case EViewerShortcutAction::SaveScene:
				if (session.IsActive())
				{
					if (session.ActivePreset().SceneFile.empty())
					{
						state.SaveSceneRequested = true;
						state.SaveSceneDialogOpen = true;
						state.SettingsOpen = false;
						GImGUIManager->SetCaptureInputs(true);
					}
					else
						session.RequestEditorCommand(EViewerEditorCommand::SaveScene);
				}
				break;
			case EViewerShortcutAction::Undo:
				if (session.IsActive() && session.Mode() != nullptr && session.Mode()->CanUndo())
					session.RequestEditorCommand(EViewerEditorCommand::Undo);
				break;
			case EViewerShortcutAction::Redo:
				if (session.IsActive() && session.Mode() != nullptr && session.Mode()->CanRedo())
					session.RequestEditorCommand(EViewerEditorCommand::Redo);
				break;
			default:
				break;
			}
		}

		void CaptureBinding(CViewerSession& session)
		{
			SViewerWindowState& state = session.GetWindowState();
			if (state.ShortcutCapture < 0)
				return;
			if (!state.ShortcutCaptureSeen)
			{
				state.ShortcutCaptureSeen = true;
				return;
			}
			for (u32 key = 1; key < SDL_SCANCODE_COUNT; ++key)
			{
				if (!pInput->iGetAsyncKeyState(int(key)))
					continue;
				if (key == SDL_SCANCODE_ESCAPE)
				{
					state.ShortcutCapture = -1;
					return;
				}
				if (key == SDL_SCANCODE_LCTRL || key == SDL_SCANCODE_RCTRL || key == SDL_SCANCODE_LALT || key == SDL_SCANCODE_RALT || key == SDL_SCANCODE_LSHIFT || key == SDL_SCANCODE_RSHIFT)
					continue;
				const ImGuiIO& io = ImGui::GetIO();
				SViewerShortcut& shortcut = state.Shortcuts[u32(session.ActivePreset().EditorKind)].Bindings[state.ShortcutCapture];
				shortcut.Key = key;
				shortcut.Modifiers = (io.KeyCtrl ? SDL_KMOD_CTRL : 0) | (io.KeyAlt ? SDL_KMOD_ALT : 0) | (io.KeyShift ? SDL_KMOD_SHIFT : 0);
				state.ShortcutCapture = -1;
				SaveShortcuts(session);
				return;
			}
		}

		void UpdateCursor(CViewerSession& session)
		{
			SViewerWindowState& state = session.GetWindowState();
			const bool gameModal = session.HasGameModalUI();
			if (gameModal && !state.GameUIInputActive)
			{
				state.GameUIInputActive = true;
				state.GameUIRestoreCapture = GImGUIManager->IsCapturingInputs();
				GImGUIManager->SetCaptureInputs(false);
			}
			else if (!gameModal && state.GameUIInputActive)
			{
				state.GameUIInputActive = false;
				GImGUIManager->SetCaptureInputs(state.GameUIRestoreCapture || !state.SimulationCursorOwned);
				state.GameUIRestoreCapture = false;
			}
			const bool modal = state.SettingsOpen || state.ShowScenePicker || state.SaveSceneDialogOpen;
			if (modal)
			{
				GImGUIManager->SetCaptureInputs(true);
				state.ModalCaptureActive = true;
			}
			else if (state.ModalCaptureActive)
			{
				state.ModalCaptureActive = false;
				GImGUIManager->SetCaptureInputs(!state.SimulationCursorOwned);
			}
			if (gameModal && !state.SimulationCursorOwned)
				GImGUIManager->SetCaptureInputs(false);
			if (!state.SimulationCursorOwned)
				return;
			const bool relative = session.Mode() != nullptr && session.Mode()->IsSimulating() && !state.SettingsOpen && !state.ShowScenePicker && !GImGUIManager->IsCapturingInputs() && !gameModal;
			GImGUIManager->SetExclusiveMouseCapture(relative);
			if (!relative && !GImGUIManager->IsCapturingInputs())
				SDL_ShowCursor();
		}

		void MenuItem(CViewerSession& session, EViewerShortcutAction action)
		{
			string64 shortcut;
			ShortcutText(session.GetWindowState().Shortcuts[u32(session.ActivePreset().EditorKind)].Bindings[u32(action)], shortcut);
			const bool activated = ImGui::MenuItem(ActionLabel(action), shortcut);
			session.UiProbeObserve(ActionLabel(action), activated);
			if (activated)
				Execute(session, action);
		}

		void DrawShortcutEditor(CViewerSession& session)
		{
			SViewerWindowState& state = session.GetWindowState();
			const bool open = ImGui::CollapsingHeader("Shortcuts");
			session.UiProbeObserve("Shortcuts", ImGui::IsItemActivated());
			session.UiProbeObserve("Shortcuts expanded", open);
			if (!open)
				return;
			for (u32 index = 0; index < u32(EViewerShortcutAction::Count); ++index)
			{
				ImGui::PushID(int(index));
				ImGui::TextUnformatted(ActionLabel(EViewerShortcutAction(index)));
				ImGui::SameLine(180.f);
				string64 shortcut;
				ShortcutText(state.Shortcuts[u32(session.ActivePreset().EditorKind)].Bindings[index], shortcut);
				if (state.ShortcutCapture == int(index))
					xr_strcpy(shortcut, "Press a key...");
				const bool bind = ImGui::SmallButton(shortcut);
				string64 label;
				xr_sprintf(label, "Bind %s", ActionLabel(EViewerShortcutAction(index)));
				session.UiProbeObserve(label, bind);
				if (bind)
				{
					state.ShortcutCapture = int(index);
					state.ShortcutCaptureSeen = false;
				}
				ImGui::SameLine();
				const bool reset = ImGui::SmallButton("Reset");
				session.UiProbeObserve(index == u32(EViewerShortcutAction::Simulate) ? "Reset Simulate shortcut" : "Reset shortcut", reset);
				if (reset)
				{
					state.Shortcuts[u32(session.ActivePreset().EditorKind)].Bindings[index] = DefaultViewerShortcuts().Bindings[index];
					SaveShortcuts(session);
				}
				ImGui::PopID();
			}
			if (state.ShortcutCapture >= 0)
				ImGui::TextDisabled("Press the desired key and modifiers. Escape cancels.");
			if (ImGui::SmallButton("Reset all shortcuts"))
			{
				state.Shortcuts[u32(session.ActivePreset().EditorKind)] = DefaultViewerShortcuts();
				state.ShortcutCapture = -1;
				SaveShortcuts(session);
			}
		}

		void DrawSettings(CViewerSession& session)
		{
			SViewerWindowState& state = session.GetWindowState();
			if (state.SettingsRequested)
			{
				state.SettingsRequested = false;
				state.SettingsOpen = true;
				ImGui::OpenPopup("Viewer settings");
			}
			if (!state.SettingsOpen || state.ShowScenePicker)
				return;
			const ImVec2 available = ImGui::GetMainViewport()->WorkSize;
			ImGui::SetNextWindowSize(ImVec2(std::min(560.f, available.x - 40.f), std::min(700.f, available.y - 40.f)), ImGuiCond_Appearing);
			if (!ImGui::BeginPopupModal("Viewer settings", &state.SettingsOpen, ImGuiWindowFlags_NoSavedSettings))
				return;
			ImGui::Text("Editor: %s", session.Mode() != nullptr ? session.Mode()->Name() : "Viewer");
			ImGui::SameLine();
			ImGui::TextDisabled("Keyboard shortcuts are independent for each viewer.");
			ImGui::BeginChild("ViewerSettingsBody", ImVec2(0.f, -ImGui::GetFrameHeightWithSpacing()), true);
			DrawShortcutEditor(session);
			ImGui::EndChild();
			const bool close = ImGui::Button("Close##ViewerSettings");
			session.UiProbeObserve("Close settings", close);
			if (close)
			{
				state.SettingsOpen = false;
				state.ShortcutCapture = -1;
			}
			ImGui::EndPopup();
		}

		void DrawSaveScene(CViewerSession& session)
		{
			SViewerWindowState& state = session.GetWindowState();
			const bool focusSceneName = state.SaveSceneRequested;
			if (state.SaveSceneRequested)
			{
				state.SaveSceneRequested = false;
				if (state.SaveSceneName[0] == 0)
					xr_strcpy(state.SaveSceneName, "scene");
				ImGui::OpenPopup("Save scene");
			}
			if (!state.SaveSceneDialogOpen)
				return;
			ImGui::SetNextWindowSize(ImVec2(420.f, 0.f), ImGuiCond_Always);
			if (!ImGui::BeginPopupModal("Save scene", &state.SaveSceneDialogOpen, ImGuiWindowFlags_NoSavedSettings))
				return;
			ImGui::Text("Name this scene before saving it.");
			if (focusSceneName)
				ImGui::SetKeyboardFocusHere();
			ImGui::InputText("Scene name##SaveScene", state.SaveSceneName, sizeof(state.SaveSceneName));
			ImGui::BeginDisabled(state.SaveSceneName[0] == 0);
			const bool confirmed = ImGui::Button("Yes, save scene");
			session.UiProbeObserve("Confirm save scene", confirmed);
			if (confirmed)
			{
				session.RequestEditorCommand(EViewerEditorCommand::SaveScene, state.SaveSceneName);
				state.SaveSceneDialogOpen = false;
				ImGui::CloseCurrentPopup();
			}
			ImGui::EndDisabled();
			ImGui::SameLine();
			const bool cancelled = ImGui::Button("No, cancel");
			session.UiProbeObserve("Cancel save scene", cancelled);
			if (cancelled)
			{
				state.SaveSceneDialogOpen = false;
				ImGui::CloseCurrentPopup();
			}
			ImGui::EndPopup();
		}
	}

	SViewerShortcutSet DefaultViewerShortcuts()
	{
		SViewerShortcutSet result;
		result.Bindings[u32(EViewerShortcutAction::Open)] = { SDL_SCANCODE_O, SDL_KMOD_CTRL };
		result.Bindings[u32(EViewerShortcutAction::OpenRecent)] = { SDL_SCANCODE_O, SDL_KMOD_CTRL | SDL_KMOD_SHIFT };
		result.Bindings[u32(EViewerShortcutAction::Close)] = { SDL_SCANCODE_W, SDL_KMOD_CTRL };
		result.Bindings[u32(EViewerShortcutAction::Simulate)] = { SDL_SCANCODE_F5, 0 };
		result.Bindings[u32(EViewerShortcutAction::Settings)] = { SDL_SCANCODE_F10, 0 };
		result.Bindings[u32(EViewerShortcutAction::SaveScene)] = { SDL_SCANCODE_S, SDL_KMOD_CTRL };
		result.Bindings[u32(EViewerShortcutAction::Undo)] = { SDL_SCANCODE_Z, SDL_KMOD_CTRL };
		result.Bindings[u32(EViewerShortcutAction::Redo)] = { SDL_SCANCODE_Y, SDL_KMOD_CTRL };
		return result;
	}

	bool ViewerShortcutConsumesKey(CViewerSession& session, u32 key)
	{
		if (!session.IsActive())
			return false;
		ViewerTopBarDetail::EnsureShortcuts(session);
		const SViewerWindowState& state = session.GetWindowState();
		const ImGuiIO& io = ImGui::GetIO();
		const bool gameInput = state.SimulationCursorOwned && !GImGUIManager->IsCapturingInputs() && session.Mode() != nullptr && session.Mode()->IsSimulating();
		string128 title;
		xr_sprintf(title, "%s##LevelViewer%u", session.Mode() != nullptr ? session.Mode()->Name() : "Viewer", u32(session.Index()));
		const ImGuiWindow* viewerWindow = ImGui::FindWindowByName(title);
		const ImGuiWindow* focusedWindow = ImGui::GetCurrentContext()->NavWindow;
		const bool focused = state.SettingsOpen || state.ShowScenePicker || state.SaveSceneDialogOpen || (viewerWindow != nullptr && focusedWindow != nullptr && viewerWindow->RootWindow == focusedWindow->RootWindow);
		if (io.WantTextInput || (!gameInput && !focused))
			return false;
		for (u32 index = 0; index < u32(EViewerShortcutAction::Count); ++index)
		{
			if (state.Shortcuts[u32(session.ActivePreset().EditorKind)].Bindings[index].Key != key)
				continue;
			const bool allowed = (!state.SettingsOpen && !state.ShowScenePicker && !state.SaveSceneDialogOpen) || index == u32(EViewerShortcutAction::Settings) || index == u32(EViewerShortcutAction::Close);
			if (allowed && ViewerTopBarDetail::Matches(session, EViewerShortcutAction(index)))
				return true;
		}
		return false;
	}

	bool ViewerConsumesPrimaryShortcut(int key)
	{
		if (key < 0 || key >= SDL_SCANCODE_COUNT || ImGui::GetCurrentContext() == nullptr || GImGUIManager == nullptr)
			return false;
		for (u32 index = 0; index < CViewerSessionManager::MaxSessions; ++index)
		{
			CViewerSession* session = ViewerSessionAt(index);
			if (session == nullptr)
				continue;
			if (key == SDL_SCANCODE_ESCAPE && session->GetWindowState().StopEscapePending)
			{
				if (pInput->iGetAsyncKeyState(key))
					return true;
				session->GetWindowState().StopEscapePending = false;
			}
			if (ViewerShortcutConsumesKey(*session, u32(key)))
				return true;
		}
		return false;
	}

	void TickViewerShortcuts(CViewerSession& session)
	{
		ViewerTopBarDetail::EnsureShortcuts(session);
		SViewerWindowState& state = session.GetWindowState();
		ViewerTopBarDetail::CaptureBinding(session);
		if (state.ShortcutCapture >= 0 || state.ShortcutFrame == Device.dwFrame)
			return;
		const ImGuiIO& io = ImGui::GetIO();
		const bool gameInput = state.SimulationCursorOwned && !GImGUIManager->IsCapturingInputs() && session.Mode() != nullptr && session.Mode()->IsSimulating();
		string128 title;
		xr_sprintf(title, "%s##LevelViewer%u", session.Mode() != nullptr ? session.Mode()->Name() : "Viewer", u32(session.Index()));
		const ImGuiWindow* viewerWindow = ImGui::FindWindowByName(title);
		const ImGuiWindow* focusedWindow = ImGui::GetCurrentContext()->NavWindow;
		const bool focused = state.SettingsOpen || state.ShowScenePicker || state.SaveSceneDialogOpen || (viewerWindow != nullptr && focusedWindow != nullptr && viewerWindow->RootWindow == focusedWindow->RootWindow);
		if (io.WantTextInput || (!gameInput && !focused))
			return;
		state.ShortcutFrame = Device.dwFrame;
		for (u32 index = 0; index < u32(EViewerShortcutAction::Count); ++index)
		{
			const EViewerShortcutAction action = EViewerShortcutAction(index);
			const bool allowed = (!state.SettingsOpen && !state.ShowScenePicker && !state.SaveSceneDialogOpen) || index == u32(EViewerShortcutAction::Settings) || index == u32(EViewerShortcutAction::Close);
			const bool matches = allowed && ViewerTopBarDetail::Matches(session, action);
			if (matches && !state.ShortcutDown[index])
				ViewerTopBarDetail::Execute(session, action);
			state.ShortcutDown[index] = matches;
		}
	}

	void DrawViewerTopBar(CViewerSession& session)
	{
		ViewerTopBarDetail::EnsureShortcuts(session);
		ViewerTopBarDetail::UpdateCursor(session);
		if (!ImGui::BeginMenuBar())
			return;
		const bool fileMenu = ImGui::BeginMenu("File");
		session.UiProbeObserve("File", fileMenu);
		if (fileMenu)
		{
			ViewerTopBarDetail::MenuItem(session, EViewerShortcutAction::Open);
			const bool recentMenu = ImGui::BeginMenu("Open recent");
			session.UiProbeObserve("Open recent", recentMenu);
			if (recentMenu)
			{
				session.Scenes().DrawOpenRecent(session);
				ImGui::EndMenu();
			}
			ImGui::Separator();
			ImGui::BeginDisabled(!session.IsActive());
			ViewerTopBarDetail::MenuItem(session, EViewerShortcutAction::SaveScene);
			ImGui::EndDisabled();
			ImGui::Separator();
			ViewerTopBarDetail::MenuItem(session, EViewerShortcutAction::Close);
			ImGui::EndMenu();
		}
		const bool actionsMenu = ImGui::BeginMenu("Actions");
		session.UiProbeObserve("Actions", actionsMenu);
		if (actionsMenu)
		{
			ImGui::BeginDisabled(session.Mode() == nullptr || !session.Mode()->CanUndo());
			ViewerTopBarDetail::MenuItem(session, EViewerShortcutAction::Undo);
			ImGui::EndDisabled();
			ImGui::BeginDisabled(session.Mode() == nullptr || !session.Mode()->CanRedo());
			ViewerTopBarDetail::MenuItem(session, EViewerShortcutAction::Redo);
			ImGui::EndDisabled();
			ImGui::Separator();
			ImGui::BeginDisabled(!session.IsActive());
			bool paused = session.GetState().SimulationPaused;
			if (ImGui::MenuItem("Pause session simulation", nullptr, &paused))
			{
				SViewerRequest request;
				request.Type = EViewerRequest::SetSimulationPaused;
				request.BoolValue = paused;
				session.PushRequest(request);
			}
			ImGui::EndDisabled();
			if (session.Mode() != nullptr)
			{
				ImGui::Separator();
				session.Mode()->DrawTopBarActions(session);
			}
			ImGui::EndMenu();
		}
		ImGui::BeginDisabled(!session.IsActive() || session.Mode() == nullptr || !session.Mode()->CanSimulate());
		const bool simulating = session.Mode() != nullptr && session.Mode()->IsSimulating();
		string64 shortcut;
		ViewerTopBarDetail::ShortcutText(session.GetWindowState().Shortcuts[u32(session.ActivePreset().EditorKind)].Bindings[u32(EViewerShortcutAction::Simulate)], shortcut);
		const ImVec4 previousTextColor = ImGui::GetStyle().Colors[ImGuiCol_Text];
		if (simulating)
			ImGui::GetStyle().Colors[ImGuiCol_Text] = ImVec4(0.35f, 0.95f, 0.35f, 1.f);
		const bool simulateRequested = ImGui::MenuItem("Simulate", shortcut, simulating);
		ImGui::GetStyle().Colors[ImGuiCol_Text] = previousTextColor;
		session.UiProbeObserve("Simulate", simulateRequested);
		if (simulateRequested)
			ViewerTopBarDetail::Execute(session, EViewerShortcutAction::Simulate);
		ImGui::EndDisabled();
		ViewerTopBarDetail::MenuItem(session, EViewerShortcutAction::Settings);
		ImGui::EndMenuBar();
		ViewerTopBarDetail::DrawSettings(session);
		ViewerTopBarDetail::DrawSaveScene(session);
	}
}
