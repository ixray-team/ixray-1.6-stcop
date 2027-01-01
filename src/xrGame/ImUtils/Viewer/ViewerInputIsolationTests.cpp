#include "StdAfx.h"

#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "ViewerModes.h"
#include "../../../xrEngine/Autotest.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../../xrCore/Kernel/appinfo.h"
#include "../../Actor.h"
#include "../../Level.h"
#include "../../MainMenu.h"
#include "../../saved_game_wrapper.h"
#include "../../../xrCore/FS_internal.h"
#include "../../../xrEngine/xr_level_controller.h"
#include <filesystem>

extern int m_iQuickSave;

namespace ViewerLifecycleDetail
{
	bool PrimaryCanContinue();
	bool PrimaryReady();
}

namespace ImUtils::Viewer
{
	namespace ViewerInputIsolationDetail
	{
		enum class EStage : u32
		{
			WaitPrimary,
			OpenSandbox,
			WaitSandbox,
			OpenShortcutSettings,
			ExpandShortcuts,
			ResetSimulateShortcut,
			CloseShortcutSettings,
			ShortcutDown,
			ShortcutUp,
			WaitSimulation,
			Settle,
			Drive,
			InventoryOpen,
			InventoryEscapeDown,
			InventoryEscapeUp,
			StopEscapeDown,
			StopEscapeUp,
			VerifyPauseRestored,
			Finish,
		};

		void Next(SViewerInputIsolationTestState& test, EStage stage)
		{
			test.Stage = u32(stage);
			test.Wait = 0;
			test.StageStartMs = Device.TimerAsync_MMT();
		}
	}

	void CViewerSession::StartViewerInputIsolationTest(const char* args)
	{
		if (InputIsolationTest.Active || TopBarTest.Active || Lifecycle.Active)
		{
			Msg("! viewer_input_isolation_test: another Viewer test is already active");
			return;
		}
		string64 saveName = {};
		if (args != nullptr && args[0] != 0 && 0 != _stricmp(args, "new"))
		{
			const bool parsed = sscanf(args, "%63s", saveName) == 1;
			bool exists = parsed && CSavedGameWrapper::saved_game_exist(saveName);
			string_path path = {};
			CSavedGameWrapper::saved_game_full_name(saveName, path, IXRAY_DEF_SAVE_EXTENSION);
			bool registered = false;
			if (!exists && parsed)
			{
				std::error_code error;
				if (std::filesystem::is_regular_file(path, error) && !error)
				{
					FS.file_update(path);
					exists = CSavedGameWrapper::saved_game_exist(saveName);
					registered = exists;
				}
			}
			const bool valid = exists && CSavedGameWrapper::valid_saved_game(saveName);
			if (!valid)
			{
				const FS_Path* saves = FS.get_path("$game_saves$");
				Msg("! viewer_input_isolation_test [new|<save>]: '%s' resolved '%s', root '%s', exists=%d valid=%d advanced=%d registered=%d",
					saveName, path, saves != nullptr ? saves->m_Path : "<missing>", exists, valid, int(EngineExternal()[EEngineExternalSystem::AdvancedSerialization]), registered);
				if (Autotest::Active())
					Autotest::Complete(false);
				return;
			}
			if (registered)
				Msg("* [input-isolation] registered controlled save '%s'", path);
		}
		Autotest::DeferCompletion();
		InputIsolationTest = {};
		InputIsolationTest.Active = true;
		InputIsolationTest.RestoreCapture = GImGUIManager != nullptr && !GImGUIManager->IsCapturingInputs();
		InputIsolationTest.RestoreHiddenWindow = (SDL_GetWindowFlags(g_AppInfo.Window) & SDL_WINDOW_HIDDEN) != 0;
		SDL_GetGlobalMouseState(&InputIsolationTest.OriginalPointer.x, &InputIsolationTest.OriginalPointer.y);
		SDL_GetWindowPosition(g_AppInfo.Window, &InputIsolationTest.WindowX, &InputIsolationTest.WindowY);
		SDL_GetWindowSizeInPixels(g_AppInfo.Window, &InputIsolationTest.WindowWidth, &InputIsolationTest.WindowHeight);
		SDL_SetWindowSize(g_AppInfo.Window, 1024, 768);
		SDL_SetWindowPosition(g_AppInfo.Window, -3000, -3000);
		SDL_ShowWindow(g_AppInfo.Window);
		SDL_RaiseWindow(g_AppInfo.Window);
		Msg("* [input-isolation] starting ordinary primary gameplay and a Sandbox");
		if (saveName[0] != 0)
		{
			string128 command;
			xr_sprintf(command, "start server(%s/single/alife/load)", saveName);
			Console->Execute(command);
		}
		else
		{
			Console->Execute("start server(all/single/alife/new)");
		}
		ViewerInputIsolationDetail::Next(InputIsolationTest, ViewerInputIsolationDetail::EStage::WaitPrimary);
	}

	void CViewerSession::TickViewerInputIsolationTest()
	{
		using namespace ViewerInputIsolationDetail;
		SViewerInputIsolationTestState& test = InputIsolationTest;
		if (!test.Active)
			return;
		auto finish = [this, &test](bool passed, const char* reason)
		{
			if (Mode() != nullptr)
			{
				CLevelSlotGuard guard(this, GetLevel(), ViewerState.Primary);
				Mode()->SetSimulating(*this, false);
			}
			RestorePrimaryPause();
			Console->Execute("viewer_editor sandbox off");
			SDL_SetWindowRelativeMouseMode(g_AppInfo.Window, false);
			GImGUIManager->SetExclusiveMouseCapture(false);
			GImGUIManager->SetCaptureInputs(!test.RestoreCapture);
			SDL_WarpMouseGlobal(test.OriginalPointer.x, test.OriginalPointer.y);
			SDL_SetWindowPosition(g_AppInfo.Window, test.WindowX, test.WindowY);
			SDL_SetWindowSize(g_AppInfo.Window, test.WindowWidth, test.WindowHeight);
			if (test.RestoreHiddenWindow)
				SDL_HideWindow(g_AppInfo.Window);
			Msg("* [input-isolation] %s: primary %.3f m, viewer %.3f m; %s", passed ? "PASS" : "FAIL", test.PrimaryDelta, test.ViewerDelta, reason);
			test.Active = false;
			Autotest::Complete(passed);
		};
		++test.Wait;
		if (Device.TimerAsync_MMT() - test.StageStartMs > (test.Stage == u32(EStage::WaitPrimary) ? 120000u : 30000u))
		{
			Msg("! [input-isolation] timeout stage=%u picker=%d", test.Stage, WindowState.ShowScenePicker);
			finish(false, "stage timeout");
			return;
		}
		switch (EStage(test.Stage))
		{
		case EStage::WaitPrimary:
		{
			auto* manager = ViewerSessionDetail::Manager;
			if (manager == nullptr || manager->PrimaryLevel == nullptr || !::ViewerLifecycleDetail::PrimaryCanContinue())
				break;
			if (!::ViewerLifecycleDetail::PrimaryReady() || manager->PrimaryLevel->Flow.ActiveInput != nullptr)
			{
				if (test.Wait % 60 == 0)
					Console->Execute("viewer_primary_continue");
				break;
			}
			Next(InputIsolationTest, EStage::OpenSandbox);
			break;
		}
		case EStage::OpenSandbox:
			CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->SwapChainRTV, EngineExternal().CallOfPripyatMode() ? "cop_input_primary.bmp" : "soc_input_primary.bmp");
			CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->RenderRTV, EngineExternal().CallOfPripyatMode() ? "cop_input_scene_rtv.bmp" : "soc_input_scene_rtv.bmp");
			Console->Execute("viewer_editor sandbox on");
			Next(InputIsolationTest, EStage::WaitSandbox);
			break;
		case EStage::WaitSandbox:
			if (WindowState.ShowScenePicker)
			{
				if (!Lifecycle.Ui.Active)
				{
					Lifecycle.ExpectedEditor = EViewerEditorKind::LevelSandbox;
					UiProbeStart("New scene");
				}
			}
			else if (IsActive() && ActivePreset().EditorKind == EViewerEditorKind::LevelSandbox)
			{
				Lifecycle.Ui.Active = false;
				Lifecycle.Ui.Activated = false;
				Next(InputIsolationTest, EStage::OpenShortcutSettings);
			}
			break;
		case EStage::OpenShortcutSettings:
			if (Lifecycle.Ui.Active && Lifecycle.Ui.Activated)
			{
				Lifecycle.Ui.Active = false;
				Next(InputIsolationTest, EStage::ExpandShortcuts);
			}
			else if (!Lifecycle.Ui.Active)
				UiProbeStart("Settings");
			break;
		case EStage::ExpandShortcuts:
			if (Lifecycle.Ui.Active && Lifecycle.Ui.Activated)
			{
				Lifecycle.Ui.Active = false;
				Next(InputIsolationTest, EStage::ResetSimulateShortcut);
			}
			else if (!Lifecycle.Ui.Active)
				UiProbeStart("Shortcuts");
			break;
		case EStage::ResetSimulateShortcut:
			if (Lifecycle.Ui.Active && Lifecycle.Ui.Activated)
			{
				if (WindowState.Shortcuts[u32(EViewerEditorKind::LevelSandbox)].Bindings[u32(EViewerShortcutAction::Simulate)].Key != SDL_SCANCODE_F5)
				{
					finish(false, "Settings did not restore the default Simulate shortcut");
					break;
				}
				Lifecycle.Ui.Active = false;
				Next(InputIsolationTest, EStage::CloseShortcutSettings);
			}
			else if (!Lifecycle.Ui.Active)
				UiProbeStart("Reset Simulate shortcut");
			break;
		case EStage::CloseShortcutSettings:
			if (Lifecycle.Ui.Active && Lifecycle.Ui.Activated && !WindowState.SettingsOpen)
			{
				Lifecycle.Ui.Active = false;
				test.QuickSaveBefore = m_iQuickSave;
				test.QuickSaveAfter = m_iQuickSave;
				string128 title;
				xr_sprintf(title, "%s##LevelViewer%u", Mode() != nullptr ? Mode()->Name() : "Viewer", Index());
				ImGui::SetWindowFocus(title);
				Next(InputIsolationTest, EStage::ShortcutDown);
			}
			else if (!Lifecycle.Ui.Active)
				UiProbeStart("Close settings");
			break;
		case EStage::ShortcutDown:
			if (test.Wait >= 3)
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_F5, true);
				Next(InputIsolationTest, EStage::ShortcutUp);
			}
			break;
		case EStage::ShortcutUp:
			if (test.Wait >= 3)
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_F5, false);
				test.QuickSaveAfter = m_iQuickSave;
				Msg("* [input-isolation] F5 quick-save counter %d -> %d", test.QuickSaveBefore, test.QuickSaveAfter);
				Next(InputIsolationTest, EStage::WaitSimulation);
			}
			break;
		case EStage::WaitSimulation:
			if (test.QuickSaveAfter != test.QuickSaveBefore)
			{
				finish(false, "Viewer F5 also invoked primary quick save");
				break;
			}
			if (GetState().HasActor && Mode() != nullptr && Mode()->IsSimulating() && GetState().InputCapture && SDL_GetWindowRelativeMouseMode(g_AppInfo.Window))
				Next(InputIsolationTest, EStage::Settle);
			break;
		case EStage::Settle:
			if (test.Wait < 60)
				break;
			if (ViewerSessionDetail::Manager == nullptr || ViewerSessionDetail::Manager->PrimaryActor == nullptr || SessionActor == nullptr || ViewerSessionDetail::Manager->PrimaryActor == SessionActor)
			{
				finish(false, "primary and Viewer actors must be distinct live objects");
				break;
			}
			test.PrimaryOrigin = ViewerSessionDetail::Manager->PrimaryActor->Position();
			test.ViewerOrigin = SessionActor->Position();
			Msg("* [input-isolation] baseline primary [%.3f %.3f %.3f], viewer [%.3f %.3f %.3f]", test.PrimaryOrigin.x, test.PrimaryOrigin.y, test.PrimaryOrigin.z, test.ViewerOrigin.x, test.ViewerOrigin.y, test.ViewerOrigin.z);
			{
				SViewerRequest request;
				request.Type = EViewerRequest::SetPrimaryPause;
				request.BoolValue = true;
				PushRequest(request);
			}
			Next(InputIsolationTest, EStage::Drive);
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_W, true);
			break;
		case EStage::Drive:
			if (!ViewerSessionDetail::Manager->PrimaryLevel->IsPausedByViewer())
				break;
			test.PrimaryDelta = ViewerSessionDetail::Manager->PrimaryActor->Position().distance_to(test.PrimaryOrigin);
			test.ViewerDelta = SessionActor->Position().distance_to(test.ViewerOrigin);
			if (test.PrimaryDelta > 0.1f)
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_W, false);
				finish(false, "primary actor repeated Viewer input");
				break;
			}
			if (test.ViewerDelta > 0.25f && test.Wait >= 120)
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_W, false);
				CLevelSlotGuard guard(this, SessionLevel, false);
				const int key = get_action_dik(kINVENTORY);
				SessionLevel->IR_OnKeyboardPress(key);
				SessionLevel->IR_OnKeyboardRelease(key);
				Next(InputIsolationTest, EStage::InventoryOpen);
				break;
			}
			if (Device.TimerAsync_MMT() - test.StageStartMs > 5000)
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_W, false);
				finish(false, "Viewer actor did not move while the primary simulation was paused");
			}
			break;
		case EStage::InventoryOpen:
			if (HasGameModalUI() && !SDL_GetWindowRelativeMouseMode(g_AppInfo.Window))
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_ESCAPE, true);
				Next(InputIsolationTest, EStage::InventoryEscapeDown);
			}
			break;
		case EStage::InventoryEscapeDown:
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_ESCAPE, false);
			Next(InputIsolationTest, EStage::InventoryEscapeUp);
			break;
		case EStage::InventoryEscapeUp:
			if (!HasGameModalUI() && Mode() != nullptr && Mode()->IsSimulating())
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_ESCAPE, true);
				Next(InputIsolationTest, EStage::StopEscapeDown);
			}
			break;
		case EStage::StopEscapeDown:
			ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_ESCAPE, false);
			Next(InputIsolationTest, EStage::StopEscapeUp);
			break;
		case EStage::StopEscapeUp:
			if (Mode() != nullptr && !Mode()->IsSimulating() && !CapturedKeys[SDL_SCANCODE_ESCAPE])
			{
				if (MainMenu()->IsActive())
				{
					finish(false, "Viewer ESC opened the primary main menu");
					break;
				}
				SViewerRequest request;
				request.Type = EViewerRequest::SetPrimaryPause;
				request.BoolValue = false;
				PushRequest(request);
				Next(InputIsolationTest, EStage::VerifyPauseRestored);
			}
			break;
		case EStage::VerifyPauseRestored:
			if (!ViewerSessionDetail::Manager->PrimaryLevel->IsPausedByViewer() && !Device.Paused())
				Next(InputIsolationTest, EStage::Finish);
			break;
		case EStage::Finish:
		{
			if (Mode() != nullptr && Mode()->IsSimulating())
			{
				SViewerRequest request;
				request.Type = EViewerRequest::SetSimulation;
				request.BoolValue = false;
				PushRequest(request);
			}
			test.PrimaryDelta = ViewerSessionDetail::Manager->PrimaryActor->Position().distance_to(test.PrimaryOrigin);
			test.ViewerDelta = SessionActor->Position().distance_to(test.ViewerOrigin);
			if (Mode() == nullptr || !Mode()->IsSimulating())
				finish(test.PrimaryDelta <= 0.1f && test.ViewerDelta > 0.25f, "primary pause, stock UI ESC and isolated Viewer movement");
			break;
		}
		default:
			finish(false, "invalid stage");
			break;
		}
	}
}
#endif
