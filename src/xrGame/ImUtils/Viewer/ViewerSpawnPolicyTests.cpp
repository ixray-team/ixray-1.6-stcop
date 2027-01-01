#include "StdAfx.h"

#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "ViewerModes.h"
#include "../../../xrEngine/Autotest.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../../xrCore/Kernel/appinfo.h"
#include "../../../xrCore/FS_internal.h"
#include "../../Actor.h"
#include "../../Inventory.h"
#include "../../player_hud.h"
#include <filesystem>

namespace ImUtils::Viewer
{
namespace ViewerSpawnPolicyDetail
{
enum class EStage : u32
{
	OpenInitial,
	WaitInitial,
	StopInitial,
	WaitIdle,
	EnableDeferred,
	EnableActor,
	StartDeferred,
	WaitDeferred,
	StartSimulation,
	WaitActor,
	StopSimulation,
	WaitStopped,
	SaveScene,
	ConfirmSaveScene,
	WaitSaved,
	OpenSaved,
	SelectSaved,
	WaitRestoredEmpty,
	SimulateRestored,
	WaitRestoredActor,
	Finish,
};

void Next(SViewerSpawnPolicyTestState& test, EStage stage)
{
	test.Stage = u32(stage);
	test.Wait = 0;
	test.StageStartMs = Device.TimerAsync_MMT();
}

bool LegacyPresetsReadable()
{
	for (u32 version = 1; version <= 2; ++version)
	{
		SViewerPreset saved;
		saved.SpawnActor = true;
		saved.SpawnActorOnlyOnSimulate = true;
		saved.PausePrimaryGame = true;
		CMemoryWriter fields;
		ViewerSceneDetail::WritePreset(fields, saved);
		string_path path;
		FS.update_path(path, _app_data_root_, "level_sandbox\\legacy_preset_test.scene");
		std::error_code error;
		std::filesystem::create_directories(std::filesystem::path(path).parent_path(), error);
		{
			CFileWriter file(path, EFileWriterMode::Truncate);
			if (!file.valid())
			{
				Msg("! [spawn-policy] cannot create legacy preset '%s'", path);
				return false;
			}
			file.w_u32(ViewerSceneDetail::Magic);
			file.w_u32(version);
			file.w_u32(fields.size() - (3 - version));
			file.w(fields.pointer(), fields.size() - (3 - version));
		}
		SViewerPreset restored;
		if (!CViewerSceneStorage::ReadPreset(path, restored, u32(EViewerEditorKind::LevelSandbox)) || restored.SpawnActorOnlyOnSimulate || restored.PausePrimaryGame != (version >= 2))
		{
			Msg("! [spawn-policy] version-%u scene preset compatibility failed", version);
			return false;
		}
	}
	return true;
}
}

void CViewerSession::StartViewerSpawnPolicyTest()
{
	if (SpawnPolicyTest.Active || InputIsolationTest.Active || TopBarTest.Active || Lifecycle.Active || FlowTest.Active)
	{
		Msg("! viewer_spawn_policy_test: another Viewer test is already active");
		return;
	}
	Autotest::DeferCompletion();
	SpawnPolicyTest = {};
	SpawnPolicyTest.Active = true;
	SpawnPolicyTest.RestoreCapture = GImGUIManager != nullptr && !GImGUIManager->IsCapturingInputs();
	SpawnPolicyTest.RestoreHiddenWindow = (SDL_GetWindowFlags(g_AppInfo.Window) & SDL_WINDOW_HIDDEN) != 0;
	SDL_GetGlobalMouseState(&SpawnPolicyTest.OriginalPointer.x, &SpawnPolicyTest.OriginalPointer.y);
	SDL_GetWindowPosition(g_AppInfo.Window, &SpawnPolicyTest.WindowX, &SpawnPolicyTest.WindowY);
	SDL_GetWindowSizeInPixels(g_AppInfo.Window, &SpawnPolicyTest.WindowWidth, &SpawnPolicyTest.WindowHeight);
	SDL_SetWindowSize(g_AppInfo.Window, 1024, 768);
	SDL_SetWindowPosition(g_AppInfo.Window, -3000, -3000);
	SDL_ShowWindow(g_AppInfo.Window);
	SDL_RaiseWindow(g_AppInfo.Window);
	GImGUIManager->SetCaptureInputs(true);
	FS.update_path(SpawnPolicyTest.ScenePath, _app_data_root_, "level_sandbox\\scenes\\viewer_deferred_spawn.scene");
	xr_strcpy(WindowState.SaveSceneName, "viewer_deferred_spawn");
	if (!ViewerSpawnPolicyDetail::LegacyPresetsReadable())
	{
		SpawnPolicyTest.Active = false;
		Autotest::Complete(false);
		return;
	}
	Console->Execute("viewer_editor sandbox on");
	ViewerSpawnPolicyDetail::Next(SpawnPolicyTest, ViewerSpawnPolicyDetail::EStage::WaitInitial);
}

void CViewerSession::TickViewerSpawnPolicyTest()
{
	using namespace ViewerSpawnPolicyDetail;
	SViewerSpawnPolicyTestState& test = SpawnPolicyTest;
	if (!test.Active)
		return;
	auto finish = [this, &test](bool passed, const char* reason)
	{
		Lifecycle.Ui.Active = false;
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
		Msg("* [spawn-policy] %s: %s", passed ? "PASS" : "FAIL", reason);
		test.Active = false;
		Autotest::Complete(passed);
	};
	auto advance = [this, &test](EStage stage)
	{
		Lifecycle.Ui.Active = false;
		Lifecycle.Ui.Activated = false;
		Next(test, stage);
	};
	auto click = [this](const char* control, const char* parent = nullptr)
	{
		if (Lifecycle.Ui.Active && Lifecycle.Ui.Activated)
			return;
		if (!Lifecycle.Ui.Active)
		{
			string64 title;
			xr_sprintf(title, "%s##LevelViewer%u", Mode() != nullptr ? Mode()->Name() : "Level Sandbox", Index());
			const bool modal = WindowState.ShowScenePicker || WindowState.SaveSceneDialogOpen;
			UiProbeStart(control, parent == nullptr && !modal ? title : nullptr, parent);
		}
	};
	++test.Wait;
	if (Device.TimerAsync_MMT() - test.StageStartMs > 60000)
	{
		Msg("! [spawn-policy] timeout stage=%u actor=%d attempted=%d sim=%d picker=%d control='%s'", test.Stage, GetState().HasActor, ActorSpawnAttempted,
			Mode() != nullptr && Mode()->IsSimulating(), WindowState.ShowScenePicker, Lifecycle.Ui.Control);
		finish(false, "stage timeout");
		return;
	}
	switch (EStage(test.Stage))
	{
	case EStage::WaitInitial:
		if (WindowState.ShowScenePicker)
			click("New scene");
		else if (IsActive() && ActivePreset().EditorKind == EViewerEditorKind::LevelSandbox)
			advance(EStage::StopInitial);
		break;
	case EStage::StopInitial:
		click("Stop");
		if (!WindowState.Preset.SpawnActorOnlyOnSimulate && Lifecycle.Ui.Activated)
			advance(EStage::WaitIdle);
		break;
	case EStage::WaitIdle:
		if (State() == EViewerSessionState::Idle)
			advance(EStage::EnableDeferred);
		break;
	case EStage::EnableDeferred:
		click("Spawn actor only on Simulate");
		if (WindowState.Preset.SpawnActorOnlyOnSimulate && Lifecycle.Ui.Activated)
			advance(EStage::EnableActor);
		break;
	case EStage::EnableActor:
		click("Spawn actor on start");
		if (WindowState.Preset.SpawnActor && WindowState.Preset.SpawnActorOnlyOnSimulate && Lifecycle.Ui.Activated)
			advance(EStage::StartDeferred);
		break;
	case EStage::StartDeferred:
		click("Start");
		if (Lifecycle.Ui.Activated)
			advance(EStage::WaitDeferred);
		break;
	case EStage::WaitDeferred:
		if (!IsActive())
			break;
		if (test.Wait < 90)
			break;
		if (!Preset.SpawnActor || !Preset.SpawnActorOnlyOnSimulate || GetState().HasActor || ActorSpawnAttempted)
		{
			finish(false, "deferred scene created its actor before Simulate");
			break;
		}
		advance(EStage::StartSimulation);
		break;
	case EStage::StartSimulation:
		click("Simulate");
		if (Lifecycle.Ui.Activated)
			advance(EStage::WaitActor);
		break;
	case EStage::WaitActor:
		if (GetState().HasActor && Mode() != nullptr && Mode()->IsSimulating() && PendingArmWeaponId == u16(-1) &&
			SessionActor->inventory().ActiveItem() != nullptr && SessionPlayerHud != nullptr && SessionPlayerHud->attached_item(0) != nullptr)
		{
			Msg("* [spawn-policy] ordinary actor, HUD and weapon initialized by Simulate");
			advance(EStage::StopSimulation);
		}
		break;
	case EStage::StopSimulation:
		click("Simulate");
		if (Lifecycle.Ui.Activated)
			advance(EStage::WaitStopped);
		break;
	case EStage::WaitStopped:
		if (Mode() != nullptr && !Mode()->IsSimulating())
			advance(EStage::SaveScene);
		break;
	case EStage::SaveScene:
		click("Save scene", "File");
		if (Lifecycle.Ui.Activated)
			advance(EStage::ConfirmSaveScene);
		break;
	case EStage::ConfirmSaveScene:
		click("Confirm save scene");
		if (Lifecycle.Ui.Activated && !WindowState.SaveSceneDialogOpen)
			advance(EStage::WaitSaved);
		break;
	case EStage::WaitSaved:
	{
		SViewerPreset saved;
		if (!CViewerSceneStorage::ReadPreset(test.ScenePath, saved, u32(EViewerEditorKind::LevelSandbox)))
			break;
		if (!saved.SpawnActor || !saved.SpawnActorOnlyOnSimulate)
		{
			finish(false, "scene did not retain deferred spawn");
			break;
		}
		advance(EStage::OpenSaved);
		break;
	}
	case EStage::OpenSaved:
		click("Open", "File");
		if (Lifecycle.Ui.Activated && WindowState.ShowScenePicker)
			advance(EStage::SelectSaved);
		break;
	case EStage::SelectSaved:
		click("Open selected scene");
		if (Lifecycle.Ui.Activated)
			advance(EStage::WaitRestoredEmpty);
		break;
	case EStage::WaitRestoredEmpty:
		if (test.Wait < 90 || ActivePreset().SceneFile != test.ScenePath || !IsActive())
			break;
		if (!Preset.SpawnActorOnlyOnSimulate || GetState().HasActor || ActorSpawnAttempted)
		{
			finish(false, "scene restoration bypassed deferred spawn");
			break;
		}
		advance(EStage::SimulateRestored);
		break;
	case EStage::SimulateRestored:
		click("Simulate");
		if (Lifecycle.Ui.Activated)
			advance(EStage::WaitRestoredActor);
		break;
	case EStage::WaitRestoredActor:
		if (GetState().HasActor && Mode() != nullptr && Mode()->IsSimulating() && PendingArmWeaponId == u16(-1) &&
			SessionActor->inventory().ActiveItem() != nullptr && SessionPlayerHud != nullptr && SessionPlayerHud->attached_item(0) != nullptr)
			advance(EStage::Finish);
		break;
	case EStage::Finish:
		finish(true, "new and restored scenes defer ordinary actor creation until Simulate");
		break;
	default:
		finish(false, "invalid stage");
		break;
	}
}
}
#endif
