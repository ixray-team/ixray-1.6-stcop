#include "StdAfx.h"

#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "ViewerEditors.h"
#include "../../../xrEngine/Autotest.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../../xrCore/FS_internal.h"
#include "../../../xrCore/Kernel/appinfo.h"
#include <imgui_internal.h>
#include <filesystem>

namespace ImUtils::Viewer
{
	namespace ViewerTopBarTestDetail
	{
		enum class EStage : u32
		{
			Start,
			WaitSandbox,
			OpenFile,
			OpenDialog,
			CloseDialog,
			OpenSettings,
			ExpandShortcuts,
			BindSimulate,
			SendBinding,
			VerifyBinding,
			CloseSettings,
			StartSimulation,
			VerifySimulation,
			VerifyMovement,
			AltRelease,
			AltInputSuspended,
			AltRecapture,
			AltRecaptured,
			AltInputResumed,
			OpenSimulationSettings,
			VerifySimulationSettings,
			CloseSimulationSettings,
			StopSimulationRelease,
			StopSimulation,
			SaveScene,
			ConfirmSaveScene,
			WaitScene,
			SaveAgain,
			WaitSaveAgain,
			OpenRecent,
			HoverRecent,
			CloseRecent,
			CloseRecentUp,
			OpenSaved,
			CheckSavedPreview,
			WaitRestored,
			OpenDeleteDialog,
			DeleteScene,
			ConfirmDeleteScene,
			VerifyDeleted,
			SandboxSettings,
			ExpandSandboxShortcuts,
			RestoreSandboxShortcut,
			CloseSandboxSettings,
			NextEditor,
			WaitEditor,
			ModeSimulate,
			ModeStop,
			ModeResume,
			ModeResumeWait,
			ModeSettings,
			ModeClose,
			CloseFile,
			WaitClosed,
			Finish,
		};

		constexpr EViewerEditorKind EditorOrder[] = { EViewerEditorKind::OgfPreview, EViewerEditorKind::ParticleEditor, EViewerEditorKind::AiEditor, EViewerEditorKind::MaterialEditor };
		constexpr const char* EditorCommands[] = { "ogf", "particle", "ai", "material" };

		bool PreviewMatchesViewport(CViewerSession& session, const char* path)
		{
			std::error_code error;
			if (!std::filesystem::is_regular_file(path, error) || error || std::filesystem::file_size(path, error) < 26 || error)
				return false;
			CFileReader file(path);
			const bool bmp = file.r_u8() == 'B' && file.r_u8() == 'M';
			file.seek(18);
			const s32 width = file.r_s32();
			const s32 height = file.r_s32();
			Msg("* [viewer-topbar] viewport BMP %d x %d, target %u x %u", width, height, session.Renderer.ViewportWidth(), session.Renderer.ViewportHeight());
			return bmp && width == s32(session.Renderer.ViewportWidth()) && std::abs(height) == s32(session.Renderer.ViewportHeight());
		}

		bool VerifyLegacyModeState()
		{
			CMemoryWriter state;
			state.w_stringZ("actors\\bandit\\stalker_bandit_1.ogf");
			state.w_float(0.25f);
			state.w_float(-0.5f);
			IReader reader(state.pointer(), state.size());
			CViewerOgfEditor editor;
			return editor.ReadModeStateForTest(reader) && reader.eof() && !editor.IsSimulating() && editor.RotationYawAngle() == 0.25f && editor.RotationPitchAngle() == -0.5f;
		}

		bool DefaultSimulateShortcutPersisted()
		{
			string_path path;
			FS.update_path(path, _app_data_root_, "level_sandbox\\shortcuts.bin");
			std::error_code error;
			if (!std::filesystem::is_regular_file(path, error) || error)
				return false;
			CFileReader file(path);
			if (file.length() < 48)
				return false;
			file.seek(40);
			return file.r_u32() == SDL_SCANCODE_F5 && file.r_u32() == 0;
		}
	}

	void CViewerSession::StartViewerTopBarTest()
	{
		Autotest::DeferCompletion();
		TopBarTest = {};
		TopBarTest.Active = true;
		TopBarTest.StageStartMs = Device.TimerAsync_MMT();
		TopBarTest.RestoreCapture = GImGUIManager != nullptr && !GImGUIManager->IsCapturingInputs();
		SDL_GetGlobalMouseState(&TopBarTest.OriginalPointer.x, &TopBarTest.OriginalPointer.y);
		SDL_GetWindowPosition(g_AppInfo.Window, &TopBarTest.WindowX, &TopBarTest.WindowY);
		SDL_GetWindowSizeInPixels(g_AppInfo.Window, &TopBarTest.WindowWidth, &TopBarTest.WindowHeight);
		TopBarTest.RestoreHiddenWindow = (SDL_GetWindowFlags(g_AppInfo.Window) & SDL_WINDOW_HIDDEN) != 0;
		if (Autotest::Active())
		{
			SDL_SetWindowSize(g_AppInfo.Window, 1024, 768);
			SDL_SetWindowPosition(g_AppInfo.Window, -3000, -3000);
			SDL_ShowWindow(g_AppInfo.Window);
			SDL_RaiseWindow(g_AppInfo.Window);
		}
		Lifecycle.Ui = {};
		Lifecycle.ExpectedEditor = EViewerEditorKind::LevelSandbox;
		FS.update_path(TopBarTest.ScenePath, _app_data_root_, "level_sandbox\\scenes\\scene.scene");
		std::error_code error;
		std::filesystem::path preview = TopBarTest.ScenePath;
		preview.replace_extension(".bmp");
		std::filesystem::path history = TopBarTest.ScenePath;
		history.replace_extension(".history");
		std::filesystem::path scene = TopBarTest.ScenePath;
		for (const std::filesystem::path* path : { &preview, &history, &scene })
			std::filesystem::remove(*path, error);
		Msg("* [viewer-topbar] starting real menu, shortcut, simulation and scene-preview checks");
	}

	void CViewerSession::TickViewerTopBarTest()
	{
		using namespace ViewerTopBarTestDetail;
		SViewerTopBarTestState& test = TopBarTest;
		if (!test.Active)
			return;
		CLevelSlotGuard guard(this, GetLevel(), ViewerState.Primary);
		auto finish = [this](bool passed, const char* reason)
		{
			if (!TopBarTest.Active)
				return;
			if (!passed)
			{
				const ImGuiContext& context = *ImGui::GetCurrentContext();
				const ImGuiWindow* nav = context.NavWindow;
				string128 title;
				xr_sprintf(title, "%s##LevelViewer%u", Mode() != nullptr ? Mode()->Name() : "Viewer", Index());
				const ImGuiWindow* viewer = ImGui::FindWindowByName(title);
				Msg("! [viewer-topbar] failure stage=%u state=%u active=%d sim=%d can=%d window='%s' nav='%s' viewer='%s' active=%d hidden=%d flags=0x%x popups=%d",
					TopBarTest.Stage, u32(GetState().Session), IsActive(), Mode() != nullptr && Mode()->IsSimulating(), Mode() != nullptr && Mode()->CanSimulate(),
					Lifecycle.Ui.Window, nav != nullptr ? nav->Name : "<none>", title, viewer != nullptr && viewer->Active, viewer != nullptr && viewer->Hidden,
					viewer != nullptr ? viewer->Flags : 0, context.OpenPopupStack.Size);
				Msg("! [viewer-topbar] mode-started=%d stop-confirmed=%d", TopBarTest.ModeStarted, TopBarTest.ModeStopConfirmed);
			}
			Lifecycle.Ui.Active = false;
			WindowState.SettingsOpen = false;
			WindowState.ShowScenePicker = false;
			WindowState.SimulationCursorOwned = false;
			if (ModeInstance != nullptr)
				ModeInstance->SetSimulating(*this, false);
			SDL_SetWindowRelativeMouseMode(g_AppInfo.Window, false);
			if (GImGUIManager != nullptr)
			{
				GImGUIManager->SetCaptureInputs(!TopBarTest.RestoreCapture);
				GImGUIManager->SetExclusiveMouseCapture(false);
			}
			SDL_WarpMouseGlobal(TopBarTest.OriginalPointer.x, TopBarTest.OriginalPointer.y);
			SDL_SetWindowPosition(g_AppInfo.Window, TopBarTest.WindowX, TopBarTest.WindowY);
			SDL_SetWindowSize(g_AppInfo.Window, TopBarTest.WindowWidth, TopBarTest.WindowHeight);
			if (TopBarTest.RestoreHiddenWindow)
				SDL_HideWindow(g_AppInfo.Window);
			Msg("* [viewer-topbar] %s: %s", passed ? "PASS" : "FAIL", reason);
			TopBarTest.Active = false;
			Autotest::Complete(passed);
		};
		auto next = [this, &test](EStage stage)
		{
			Msg("* [viewer-topbar] stage %u -> %u editor=%u started=%d stop-confirmed=%d", test.Stage, u32(stage), u32(ActivePreset().EditorKind), test.ModeStarted, test.ModeStopConfirmed);
			Lifecycle.Ui.Active = false;
			Lifecycle.Ui.Activated = false;
			test.Stage = u32(stage);
			test.StageStartMs = Device.TimerAsync_MMT();
			test.Wait = 0;
		};
		if (Device.TimerAsync_MMT() - test.StageStartMs > 60000u)
		{
			finish(false, "stage wall-clock timeout");
			return;
		}
		auto click = [this, &test](const char* control, const char* parent = nullptr)
		{
			Lifecycle.ExpectedEditor = ActivePreset().EditorKind;
			UiProbeStart(control, nullptr, parent);
			test.Wait = 0;
		};
		if (Lifecycle.Ui.Active && !Lifecycle.Ui.Activated)
		{
			if (++test.Wait > 900)
				finish(false, Lifecycle.Ui.Control);
			return;
		}
		const bool activated = Lifecycle.Ui.Active && Lifecycle.Ui.Activated;
		if (activated)
			Lifecycle.Ui.Active = false;
		if (++test.Wait > 1800)
		{
			const SViewerUiProbeState& probe = Lifecycle.Ui;
			Msg("! [viewer-topbar] timeout stage=%u control='%s' probe=%d/%d rect=%d hover=%d pressed=%d center=[%.1f %.1f] window='%s'",
				test.Stage, probe.Control, probe.Active, probe.Activated, probe.RectangleSeen, probe.Hovered, probe.Pressed, probe.Center.x, probe.Center.y, probe.Window);
			Msg("! [viewer-topbar] settings=%d modal=%d sim=%d input=%d gui=%d relative=%d exclusive=%d cursor=%d mouse=[%.1f %.1f] down=%d",
				WindowState.SettingsOpen, WindowState.ModalCaptureActive, Mode() != nullptr && Mode()->IsSimulating(), GetState().InputCapture,
				GImGUIManager != nullptr && GImGUIManager->IsCapturingInputs(), SDL_GetWindowRelativeMouseMode(g_AppInfo.Window),
				pInput != nullptr && pInput->ExclusiveInputReceiver() == &ExclusiveInput, WindowState.SimulationCursorOwned,
				ImGui::GetIO().MousePos.x, ImGui::GetIO().MousePos.y, ImGui::GetIO().MouseDown[0]);
			finish(false, "stage timeout");
			return;
		}
		switch (EStage(test.Stage))
		{
		case EStage::Start:
			if (!VerifyLegacyModeState())
			{
				finish(false, "legacy OGF history must reach the exact end of its state");
				break;
			}
			Console->Execute("viewer_editor sandbox on");
			next(EStage::WaitSandbox);
			break;
		case EStage::WaitSandbox:
			if (WindowState.ShowScenePicker)
				click("New scene");
			else if (IsActive() && ActivePreset().EditorKind == EViewerEditorKind::LevelSandbox)
				next(EStage::OpenFile);
			break;
		case EStage::OpenFile:
			if (!activated)
				click("File");
			else
				next(EStage::OpenDialog);
			break;
		case EStage::OpenDialog:
			if (!activated)
				click("Open");
			else
				next(EStage::CloseDialog);
			break;
		case EStage::CloseDialog:
			if (activated)
			{
				if (!WindowState.ShowScenePicker)
					next(EStage::OpenSettings);
			}
			else if (WindowState.ShowScenePicker)
				click("Cancel");
			break;
		case EStage::OpenSettings:
			if (!activated)
				click("Settings");
			else
				next(EStage::ExpandShortcuts);
			break;
		case EStage::ExpandShortcuts:
			if (!WindowState.SettingsOpen)
				break;
			if (!activated)
				click("Shortcuts expanded");
			else
				next(EStage::BindSimulate);
			break;
		case EStage::BindSimulate:
			if (!activated)
				click("Bind Simulate");
			else
				next(EStage::SendBinding);
			break;
		case EStage::SendBinding:
			if (WindowState.ShortcutCapture == int(EViewerShortcutAction::Simulate))
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_F6, true);
			next(EStage::VerifyBinding);
			break;
		case EStage::VerifyBinding:
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_F6, false);
			if (WindowState.Shortcuts[u32(EViewerEditorKind::LevelSandbox)].Bindings[u32(EViewerShortcutAction::Simulate)].Key == SDL_SCANCODE_F6 && WindowState.ShortcutCapture < 0)
			{
				test.ShortcutBound = true;
				next(EStage::CloseSettings);
			}
			break;
		case EStage::CloseSettings:
			if (!activated)
				click("Close settings");
			else if (!WindowState.SettingsOpen)
				next(EStage::StartSimulation);
			break;
		case EStage::StartSimulation:
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_F6, true);
			next(EStage::VerifySimulation);
			break;
		case EStage::VerifySimulation:
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_F6, false);
			if (GetState().HasActor && Mode() != nullptr && Mode()->IsSimulating() && GetState().InputCapture && SDL_GetWindowRelativeMouseMode(g_AppInfo.Window))
			{
				BeginActorMovementTest();
				next(EStage::VerifyMovement);
			}
			else if (test.Wait % 120 == 0)
			{
				const bool relative = SDL_GetWindowRelativeMouseMode(g_AppInfo.Window);
				const bool supported = SDL_SetWindowRelativeMouseMode(g_AppInfo.Window, relative);
				Msg("* [viewer-topbar] actor=%d sim=%d input=%d relative=%d supported=%d gui=%d owned=%d settings=%d picker=%d sdl='%s'", GetState().HasActor,
					Mode() != nullptr && Mode()->IsSimulating(), GetState().InputCapture, relative, supported, GImGUIManager->IsCapturingInputs(), WindowState.SimulationCursorOwned, WindowState.SettingsOpen, WindowState.ShowScenePicker, SDL_GetError());
			}
			break;
		case EStage::VerifyMovement:
			if (ActorMovementPassed())
			{
				Msg("* [viewer-topbar] stock actor movement %.3f m", ActorMovementDistance());
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_LALT, true);
				next(EStage::AltRelease);
			}
			break;
		case EStage::AltRelease:
			if (GImGUIManager->IsCapturingInputs() && !SDL_GetWindowRelativeMouseMode(g_AppInfo.Window))
				next(EStage::AltInputSuspended);
			break;
		case EStage::AltInputSuspended:
			if (test.Wait == 15)
			{
				test.AltOrigin = SessionActor->Position();
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_W, true);
			}
			if (test.Wait < 45)
				break;
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_W, false);
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_LALT, false);
			{
				const float distance = SessionActor->Position().distance_to(test.AltOrigin);
				const bool suspended = distance < 0.05f && pInput->ExclusiveInputReceiver() == nullptr && !CapturedKeys[SDL_SCANCODE_W] && Mode() != nullptr && Mode()->IsSimulating() && GetState().InputCapture;
				if (!suspended)
				{
					Msg("! [viewer-topbar] Alt input suspension failed: distance=%.4f exclusive=%p captured=%d sim=%d input=%d", distance, pInput->ExclusiveInputReceiver(), CapturedKeys[SDL_SCANCODE_W], Mode() != nullptr && Mode()->IsSimulating(), GetState().InputCapture);
					finish(false, "Alt must suspend game input without stopping Simulate");
					break;
				}
			}
			next(EStage::AltRecapture);
			break;
		case EStage::AltRecapture:
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_LALT, true);
			next(EStage::AltRecaptured);
			break;
		case EStage::AltRecaptured:
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_LALT, false);
			if (!GImGUIManager->IsCapturingInputs() && SDL_GetWindowRelativeMouseMode(g_AppInfo.Window) && pInput->ExclusiveInputReceiver() == &ExclusiveInput)
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_W, true);
				next(EStage::AltInputResumed);
			}
			break;
		case EStage::AltInputResumed:
			if (test.Wait < 15)
				break;
			{
				const bool delivered = CapturedKeys[SDL_SCANCODE_W] && pInput->ExclusiveInputReceiver() == &ExclusiveInput;
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_W, false);
				if (!delivered)
				{
					finish(false, "second Alt must resume real SDL game input while Simulate remains active");
					break;
				}
			}
			next(EStage::OpenSimulationSettings);
			break;
		case EStage::OpenSimulationSettings:
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_F10, true);
			next(EStage::VerifySimulationSettings);
			break;
		case EStage::VerifySimulationSettings:
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_F10, false);
			if (WindowState.SettingsOpen && GImGUIManager->IsCapturingInputs() && !SDL_GetWindowRelativeMouseMode(g_AppInfo.Window))
			{
				next(EStage::CloseSimulationSettings);
				click("Close settings");
			}
			break;
		case EStage::CloseSimulationSettings:
			if (Lifecycle.Ui.Activated && !WindowState.SettingsOpen && Mode() != nullptr && Mode()->IsSimulating() && GetState().InputCapture && !GImGUIManager->IsCapturingInputs() && SDL_GetWindowRelativeMouseMode(g_AppInfo.Window))
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_LALT, true);
				next(EStage::StopSimulationRelease);
			}
			break;
		case EStage::StopSimulationRelease:
			if (GImGUIManager->IsCapturingInputs() && !SDL_GetWindowRelativeMouseMode(g_AppInfo.Window))
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_LALT, false);
				next(EStage::StopSimulation);
			}
			break;
		case EStage::StopSimulation:
			if (!activated)
				click("Simulate");
			else if (Mode() != nullptr && !Mode()->IsSimulating() && !GetState().InputCapture && !SDL_GetWindowRelativeMouseMode(g_AppInfo.Window))
				next(EStage::SaveScene);
			break;
		case EStage::SaveScene:
			if (!GetState().HasActor)
			{
				finish(false, "Simulate must not remove the actor");
				break;
			}
			if (!activated)
				click("Save scene", "File");
			else
				next(EStage::ConfirmSaveScene);
			break;
		case EStage::ConfirmSaveScene:
			if (activated && !WindowState.SaveSceneDialogOpen)
				next(EStage::WaitScene);
			else if (WindowState.SaveSceneDialogOpen && !activated)
				click("Confirm save scene");
			break;
		case EStage::WaitScene:
		{
			std::filesystem::path preview = test.ScenePath;
			preview.replace_extension(".bmp");
			SViewerPreset saved;
			const bool presetValid = CViewerSceneStorage::ReadPreset(test.ScenePath, saved, u32(EViewerEditorKind::LevelSandbox));
			const bool previewValid = PreviewMatchesViewport(*this, preview.string().c_str());
			if (test.Wait % 120 == 0)
				Msg("* [viewer-topbar] waiting for scene: preset=%d preview=%d path='%s'", presetValid, previewValid, test.ScenePath);
			if (presetValid && previewValid)
			{
				Msg("* [viewer-topbar] scene and viewport preview saved with actor=%d", saved.SpawnActor);
				next(EStage::SaveAgain);
			}
			break;
		}
		case EStage::SaveAgain:
			if (!activated)
				click("Save scene", "File");
			else
				next(EStage::WaitSaveAgain);
			break;
		case EStage::WaitSaveAgain:
			if (WindowState.SaveSceneDialogOpen)
			{
				finish(false, "saving a named scene must not request its name again");
				break;
			}
			if (test.Wait >= 10 && ActivePreset().SceneFile == test.ScenePath)
				next(EStage::OpenRecent);
			break;
		case EStage::OpenRecent:
			if (!activated)
				click("Open recent", "File");
			else
				next(EStage::HoverRecent);
			break;
		case EStage::HoverRecent:
			if (!activated)
			{
				Lifecycle.ExpectedEditor = ActivePreset().EditorKind;
				UiProbeHover("Open recent entry");
			}
			else if (Scenes().PreviewReadyForTest())
				next(EStage::CloseRecent);
			break;
		case EStage::CloseRecent:
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_ESCAPE, true);
			next(EStage::CloseRecentUp);
			break;
		case EStage::CloseRecentUp:
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_ESCAPE, false);
			next(EStage::OpenSaved);
			break;
		case EStage::OpenSaved:
			if (!activated)
				click("Open", "File");
			else
				next(EStage::CheckSavedPreview);
			break;
		case EStage::CheckSavedPreview:
			if (activated)
				next(EStage::WaitRestored);
			else if (WindowState.ShowScenePicker && Scenes().PreviewReadyForTest())
				click("Open selected scene");
			break;
		case EStage::WaitRestored:
			if (IsActive() && ActivePreset().EditorKind == EViewerEditorKind::LevelSandbox && GetState().HasActor)
			{
				Msg("* [viewer-topbar] sandbox actor restored through the ordinary scene path");
				next(EStage::OpenDeleteDialog);
			}
			break;
		case EStage::OpenDeleteDialog:
			if (!activated)
				click("Open", "File");
			else
				next(EStage::DeleteScene);
			break;
		case EStage::DeleteScene:
			if (activated)
				next(EStage::ConfirmDeleteScene);
			else if (WindowState.ShowScenePicker)
				click("Delete selected scene");
			break;
		case EStage::ConfirmDeleteScene:
			if (activated)
				next(EStage::VerifyDeleted);
			else
				click("Confirm delete scene");
			break;
		case EStage::VerifyDeleted:
		{
			std::filesystem::path preview = test.ScenePath;
			preview.replace_extension(".bmp");
			std::filesystem::path history = test.ScenePath;
			history.replace_extension(".history");
			std::error_code error;
			const bool deleted = !std::filesystem::exists(test.ScenePath, error) && !std::filesystem::exists(history, error) && !std::filesystem::exists(preview, error);
			if (deleted && ActivePreset().SceneFile.empty() && WindowState.Preset.SceneFile.empty())
				next(EStage::SandboxSettings);
			break;
		}
		case EStage::SandboxSettings:
			if (!activated)
				click("Settings");
			else
				next(EStage::ExpandSandboxShortcuts);
			break;
		case EStage::ExpandSandboxShortcuts:
			if (!activated)
				click("Shortcuts expanded");
			else
				next(EStage::RestoreSandboxShortcut);
			break;
		case EStage::RestoreSandboxShortcut:
		{
			const u32 key = WindowState.Shortcuts[u32(EViewerEditorKind::LevelSandbox)].Bindings[u32(EViewerShortcutAction::Simulate)].Key;
			const bool persisted = DefaultSimulateShortcutPersisted();
			if (test.Wait == 1 || Device.dwFrame % 120 == 0)
				Msg("* [viewer-topbar] restore shortcut: memory=%u file=%d expected=%u settings=%d activated=%d capture=%d", key, persisted, SDL_SCANCODE_F5, WindowState.SettingsOpen, activated, WindowState.ShortcutCapture);
			if (key == SDL_SCANCODE_F5 && persisted)
			{
				test.ShortcutRestored = true;
				next(EStage::CloseSandboxSettings);
			}
			else if (WindowState.SettingsOpen && !activated)
				click("Reset Simulate shortcut");
			break;
		}
		case EStage::CloseSandboxSettings:
			if (activated && !WindowState.SettingsOpen)
				next(EStage::NextEditor);
			else if (WindowState.SettingsOpen && !activated)
				click("Close settings");
			break;
		case EStage::NextEditor:
			if (test.EditorIndex >= std::size(EditorOrder))
			{
				next(EStage::CloseFile);
				break;
			}
			{
				const u32 index = test.EditorIndex++;
				string64 command;
				xr_sprintf(command, "viewer_editor %s on", EditorCommands[index]);
				Console->Execute(command);
				Lifecycle.ExpectedEditor = EditorOrder[index];
				test.ModelIndex = 0;
				test.Animated = false;
				test.ModeStarted = false;
				test.ModeStopConfirmed = false;
				test.AiSpawnConfirmed = false;
				test.AnimationTime = -1.f;
				next(EStage::WaitEditor);
			}
			break;
		case EStage::WaitEditor:
			if (WindowState.ShowScenePicker)
				click("New scene");
			else if (IsActive() && test.EditorIndex != 0 && ActivePreset().EditorKind == EditorOrder[test.EditorIndex - 1])
				next(EStage::ModeSimulate);
			break;
		case EStage::ModeSimulate:
			test.ModeStarted |= Mode()->IsSimulating();
			test.ModeStopConfirmed = false;
			if (ActivePreset().EditorKind == EViewerEditorKind::OgfPreview || ActivePreset().EditorKind == EViewerEditorKind::MaterialEditor)
			{
				auto* editor = dynamic_cast<CViewerOgfEditor*>(Mode());
				if (editor == nullptr)
				{
					finish(false, "OGF editor type mismatch");
					break;
				}
				if (!test.Animated)
				{
					while (test.ModelIndex < editor->ModelCountForTest())
					{
						const char* path = editor->ModelPathForTest(test.ModelIndex++);
						if (strstr(path, "actor") == nullptr && strstr(path, "stalker") == nullptr && strstr(path, "monster") == nullptr)
							continue;
						if (editor->LoadPreview(*this, path) && editor->CanSimulate())
						{
							test.Animated = true;
							Msg("* [viewer-topbar] animated stock model: %s", path);
							break;
						}
					}
					if (!test.Animated)
					{
						if (test.ModelIndex < editor->ModelCountForTest())
							break;
						finish(false, "no installed animated OGF model");
						break;
					}
				}
			}
			if (ActivePreset().EditorKind == EViewerEditorKind::AiEditor && !test.AiSpawnConfirmed)
			{
				if (activated)
				{
					test.AiSpawnConfirmed = true;
					next(EStage::ModeSimulate);
				}
				else
					click("Spawn stalker", "Actions");
				break;
			}
			if (ActivePreset().EditorKind == EViewerEditorKind::AiEditor && GetState().LastSpawnedId < 0)
				break;
			if (activated)
			{
				test.ModeStopConfirmed = test.ModeStarted;
				next(EStage::ModeStop);
				break;
			}
			if (ActivePreset().EditorKind == EViewerEditorKind::ParticleEditor && !Mode()->IsSimulating())
				break;
			test.ModeStarted |= Mode()->IsSimulating();
			click("Simulate");
			break;
		case EStage::ModeStop:
			if (Mode() == nullptr)
			{
				finish(false, "mode disappeared during Simulate");
				break;
			}
			if (activated && ActivePreset().EditorKind != EViewerEditorKind::ParticleEditor)
				test.ModeStopConfirmed = true;
			if (Mode()->IsSimulating())
			{
				test.ModeStarted = true;
				if (ActivePreset().EditorKind == EViewerEditorKind::OgfPreview || ActivePreset().EditorKind == EViewerEditorKind::MaterialEditor)
				{
					const auto* editor = dynamic_cast<const CViewerOgfEditor*>(Mode());
					const float time = editor != nullptr ? editor->AnimationTimeForTest() : -1.f;
					if (time < 0.f)
					{
						finish(false, "Simulate did not create an animation blend");
						break;
					}
					if (test.AnimationTime < 0.f)
					{
						test.AnimationTime = time;
						break;
					}
					if (time <= test.AnimationTime)
						break;
					Msg("* [viewer-topbar] stock animation advanced %.3f -> %.3f seconds", test.AnimationTime, time);
				}
				if (!activated && ActivePreset().EditorKind != EViewerEditorKind::ParticleEditor)
					click("Simulate");
			}
			else if (test.ModeStarted && test.ModeStopConfirmed)
				next(ActivePreset().EditorKind == EViewerEditorKind::ParticleEditor ? EStage::ModeResume : EStage::ModeSettings);
			break;
		case EStage::ModeResume:
			if (!activated)
				click("Simulate");
			else
				next(EStage::ModeResumeWait);
			break;
		case EStage::ModeResumeWait:
		{
			const auto* particle = dynamic_cast<const CViewerParticleEditor*>(Mode());
			if (particle != nullptr && particle->PlayingForTest())
				next(EStage::ModeSettings);
			break;
		}
			break;
		case EStage::ModeSettings:
			if (Mode() != nullptr && (ActivePreset().EditorKind == EViewerEditorKind::ParticleEditor || !Mode()->IsSimulating()))
			{
				if (!activated)
					click("Settings");
				else
					next(EStage::ModeClose);
			}
			break;
		case EStage::ModeClose:
			if (test.ShortcutBound && WindowState.Shortcuts[u32(ActivePreset().EditorKind)].Bindings[u32(EViewerShortcutAction::Simulate)].Key != SDL_SCANCODE_F5)
			{
				finish(false, "shortcut leaked into another viewer");
				break;
			}
			if (activated && !WindowState.SettingsOpen)
			{
				Msg("* [viewer-topbar] %s menu and Simulate -> PASS", Mode() != nullptr ? Mode()->Name() : "viewer");
				next(EStage::NextEditor);
			}
			else if (WindowState.SettingsOpen && !activated)
				click("Close settings");
			break;
		case EStage::CloseFile:
			if (!activated)
				click("Close", "File");
			else
				next(EStage::WaitClosed);
			break;
		case EStage::WaitClosed:
			if (GetState().Session == EViewerSessionState::Idle)
				next(EStage::Finish);
			break;
		case EStage::Finish:
			finish(true, "all five viewers, shortcuts, actor input and viewport previews");
			break;
		default:
			finish(false, "invalid test stage");
			break;
		}
	}
}
#endif
