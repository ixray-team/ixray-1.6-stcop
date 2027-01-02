#include "StdAfx.h"

#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "ViewerModes.h"
#include "../../../xrEngine/Autotest.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../../xrCore/Kernel/appinfo.h"
#include "../../Actor.h"
#include "../../ActorEffector.h"
#include "../../HudItem.h"
#include "../../HudAnimatorManager.h"
#include "../../player_hud.h"
#include "../../Level.h"
#include "../../xrServer.h"
#include "../../game_sv_base.h"
#include "../../game_cl_base.h"
#include "../../inventory_item.h"
#include "../../ui/UIGameCustom.h"
#include "../../MainMenu.h"
#include "../../saved_game_wrapper.h"
#include "../../../xrCore/FS_internal.h"
#include "../../../xrEngine/xr_level_controller.h"
#include "../../../xrScripts/script_engine.h"
#include <filesystem>

extern int m_iQuickSave;

namespace ViewerLifecycleDetail
{
	bool PrimaryCanContinue();
	bool PrimaryReady();
	bool PrimaryInsideNoWeaponZone();
	bool MovePrimaryOutsideNoWeaponZone(ImUtils::Viewer::SViewerLifecycleTestState& lifecycle);
	void RestorePrimaryWeaponExit(ImUtils::Viewer::SViewerLifecycleTestState& lifecycle);
}

namespace ImUtils::Viewer
{
	namespace ViewerFlowTestsDetail
	{
		float ChangedPixelFraction(const u8* leftPixels, const u8* rightPixels, u32 width, u32 height, u32 pitch, const char* label, const Frect& bounds, const Frect& excluded);
	}

	namespace ViewerSessionDetail
	{
		bool FindLocalClientID(xrServer* server, ClientID& out);
	}

	namespace ViewerInputIsolationDetail
	{
		enum class EStage : u32
		{
			WaitPrimary,
			OpenSandbox,
			WaitSandbox,
			PreparePrimaryWeapon,
			VerifyIdleRender,
			OpenShortcutSettings,
			ExpandShortcuts,
			ResetSimulateShortcut,
			CloseShortcutSettings,
			ShortcutDown,
			ShortcutUp,
			WaitSimulation,
			Settle,
			Drive,
			WaitWeapons,
			ViewerAimDown,
			ViewerAimHold,
			ViewerAimUp,
			PrimaryAimDown,
			PrimaryAimHold,
			PrimaryAimUp,
			VerifyHudCamera,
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

		bool CapturePrimaryFrame(SViewerInputIsolationTestState& test)
		{
			if (GRHI == nullptr || GRHI->DevicePtr == nullptr || GRHI->DevicePtr->RenderRTV == nullptr)
				return false;
			IRender_interface* renderer = ViewerSessionDetail::Manager->PrimaryLevel->Services.Renderer;
			test.PrimaryMaterialView = renderer != nullptr ? renderer->get_scene_texture("material") : nullptr;
			test.PrimaryView = Device.mView;
			test.PrimaryProjection = Device.mProject;
			test.PrimarySavedView = Device.mView_saved;
			test.PrimarySavedProjection = Device.mProject_saved;
			test.PrimaryHudView = Device.mView_hud;
			test.PrimaryHudProjection = Device.mProject_hud;
			test.PrimaryDirectionBefore = Device.vCameraDirection;
			test.PrimaryCameraPositionBefore = Device.vCameraPosition;
			test.PrimaryPixels.resize(size_t(Device.TargetWidth) * size_t(Device.TargetHeight) * 4);
			return GRHI->DevicePtr->ReadRenderTargetPixels(GRHI->DevicePtr->RenderRTV, test.PrimaryPixels.data(), u32(test.PrimaryPixels.size()),
				test.PrimaryWidth, test.PrimaryHeight, test.PrimaryPitch) && test.PrimaryWidth != 0 && test.PrimaryHeight != 0;
		}

		float PrimaryFrameFraction(const SViewerInputIsolationTestState& test)
		{
			if (test.PrimaryPixels.empty() || GRHI == nullptr || GRHI->DevicePtr == nullptr || GRHI->DevicePtr->RenderRTV == nullptr)
				return -1.f;
			xr_vector<u8> pixels(test.PrimaryPixels.size());
			u32 width = 0, height = 0, pitch = 0;
			if (!GRHI->DevicePtr->ReadRenderTargetPixels(GRHI->DevicePtr->RenderRTV, pixels.data(), u32(pixels.size()), width, height, pitch) ||
				width != test.PrimaryWidth || height != test.PrimaryHeight || pitch != test.PrimaryPitch)
				return -1.f;
			const Frect frame = { 0.f, 32.f, float(width), float(height - 64) };
			return ViewerFlowTestsDetail::ChangedPixelFraction(test.PrimaryPixels.data(), pixels.data(), width, height, pitch, "full primary render-target/baseline", frame, {});
		}

		float PrimaryMeanChannelDelta(const SViewerInputIsolationTestState& test)
		{
			if (test.PrimaryPixels.empty() || GRHI == nullptr || GRHI->DevicePtr == nullptr || GRHI->DevicePtr->RenderRTV == nullptr)
				return -1.f;
			xr_vector<u8> pixels(test.PrimaryPixels.size());
			u32 width = 0, height = 0, pitch = 0;
			if (!GRHI->DevicePtr->ReadRenderTargetPixels(GRHI->DevicePtr->RenderRTV, pixels.data(), u32(pixels.size()), width, height, pitch) ||
				width != test.PrimaryWidth || height != test.PrimaryHeight || pitch != test.PrimaryPitch)
				return -1.f;

			u64 before[3] = {};
			u64 after[3] = {};
			for (u32 y = 32; y + 64 < height; ++y)
			{
				const u8* left = test.PrimaryPixels.data() + size_t(y) * pitch;
				const u8* right = pixels.data() + size_t(y) * pitch;
				for (u32 x = 0; x < width; ++x)
				{
					for (u32 channel = 0; channel < 3; ++channel)
					{
						before[channel] += left[x * 4 + channel];
						after[channel] += right[x * 4 + channel];
					}
				}
			}
			float maximum = 0.f;
			for (u32 channel = 0; channel < 3; ++channel)
			{
				const double difference = std::abs(double(after[channel]) - double(before[channel])) / std::max(1.0, double(before[channel]));
				maximum = std::max(maximum, float(difference));
			}
			return maximum;
		}

		bool PrimaryFullFrameUnchanged(const SViewerInputIsolationTestState& test)
		{
			const float fraction = PrimaryFrameFraction(test);
			if (fraction < 0.f)
				return false;
			IRender_interface* renderer = ViewerSessionDetail::Manager->PrimaryLevel->Services.Renderer;
			IRHIShaderResourceView* material = renderer != nullptr ? renderer->get_scene_texture("material") : nullptr;
			if (LightingModeIsDynamic() && (test.PrimaryMaterialView == nullptr || material != test.PrimaryMaterialView))
			{
				Msg("! [input-isolation] primary material view changed: before=%p after=%p", test.PrimaryMaterialView, material);
				return false;
			}
			if (Device.vCameraPosition.distance_to_sqr(test.PrimaryCameraPositionBefore) > _sqr(0.001f) || Device.vCameraDirection.distance_to_sqr(test.PrimaryDirectionBefore) > _sqr(0.0001f))
			{
				Msg("! [input-isolation] paused primary camera changed: position=[%.5f %.5f %.5f] direction=[%.5f %.5f %.5f], baseline position=[%.5f %.5f %.5f] direction=[%.5f %.5f %.5f]",
					Device.vCameraPosition.x, Device.vCameraPosition.y, Device.vCameraPosition.z, Device.vCameraDirection.x, Device.vCameraDirection.y, Device.vCameraDirection.z,
					test.PrimaryCameraPositionBefore.x, test.PrimaryCameraPositionBefore.y, test.PrimaryCameraPositionBefore.z,
					test.PrimaryDirectionBefore.x, test.PrimaryDirectionBefore.y, test.PrimaryDirectionBefore.z);
				return false;
			}
			if (0 != memcmp(&test.PrimaryView, &Device.mView, sizeof(Fmatrix)) || 0 != memcmp(&test.PrimaryProjection, &Device.mProject, sizeof(Fmatrix)) ||
				0 != memcmp(&test.PrimarySavedView, &Device.mView_saved, sizeof(Fmatrix)) || 0 != memcmp(&test.PrimarySavedProjection, &Device.mProject_saved, sizeof(Fmatrix)) ||
				0 != memcmp(&test.PrimaryHudView, &Device.mView_hud, sizeof(Fmatrix)) || 0 != memcmp(&test.PrimaryHudProjection, &Device.mProject_hud, sizeof(Fmatrix)))
			{
				Msg("! [input-isolation] primary camera matrices changed: saved-view=%d saved-projection=%d hud-view=%d hud-projection=%d",
					0 != memcmp(&test.PrimarySavedView, &Device.mView_saved, sizeof(Fmatrix)), 0 != memcmp(&test.PrimarySavedProjection, &Device.mProject_saved, sizeof(Fmatrix)),
					0 != memcmp(&test.PrimaryHudView, &Device.mView_hud, sizeof(Fmatrix)), 0 != memcmp(&test.PrimaryHudProjection, &Device.mProject_hud, sizeof(Fmatrix)));
				return false;
			}
			const float channelDelta = PrimaryMeanChannelDelta(test);
			Msg("* [input-isolation] primary frame changed=%.4f%%, maximum mean channel delta=%.4f%%", fraction * 100.f, channelDelta * 100.f);
			return channelDelta >= 0.f && channelDelta <= 0.02f;
		}

		ALife::_OBJECT_ID SpawnPrimaryWeapon()
		{
			CLevel* level = ViewerSessionDetail::Manager->PrimaryLevel;
			CActor* actor = ViewerSessionDetail::Manager->PrimaryActor;
			if (level == nullptr || actor == nullptr || level->RemoteServerEndpoint() == nullptr || level->RemoteServerEndpoint()->game == nullptr)
				return ALife::INVALID_OBJECT_ID;
			CPrimaryEditorContextGuard guard;
			Fvector position;
			position.mad(actor->Cameras().Position(), actor->Cameras().Direction(), 1.5f);
			CSE_Abstract* entity = level->spawn_item("wpn_ak74", position, ai().level_graph().vertex_id(position), ALife::INVALID_OBJECT_ID, true);
			if (entity == nullptr)
				return ALife::INVALID_OBJECT_ID;
			ClientID clientId = level->GetClientID();
			if (clientId.value() == 0 && !ViewerSessionDetail::FindLocalClientID(level->RemoteServerEndpoint(), clientId))
			{
				F_entity_Destroy(entity);
				return ALife::INVALID_OBJECT_ID;
			}
			CSE_Abstract* spawned = level->RemoteServerEndpoint()->game->spawn_end(entity, clientId);
			return spawned != nullptr ? spawned->ID : ALife::INVALID_OBJECT_ID;
		}
	}

	void CViewerSession::StartViewerInputIsolationTest(const char* args)
	{
		if (InputIsolationTest.Active || SpawnPolicyTest.Active || TopBarTest.Active || Lifecycle.Active)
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
		InputIsolationTest.OriginalPausePrimaryGame = Preset.PausePrimaryGame;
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

	void CViewerSession::ValidateInputIsolationRender()
	{
		if (!InputIsolationTest.Active || !InputIsolationTest.HudRenderRequested || InputIsolationTest.HudRenderChecked || ViewerSessionDetail::Manager->PrimaryActor == nullptr)
			return;
		bool matricesPreserved = true;
		for (u32 row = 0; row < 4; ++row)
		{
			for (u32 column = 0; column < 4; ++column)
				matricesPreserved &= fsimilar(InputIsolationTest.ViewerCameraBefore.m[row][column], ViewerCamFull.m[row][column]);
		}
		InputIsolationTest.HudRenderPassed = matricesPreserved && Device.vCameraPosition.similar(ViewerSessionDetail::Manager->PrimaryActor->Cameras().Position());
		InputIsolationTest.HudRenderChecked = true;
		CViewerRenderer::DumpRTVToBmp(Renderer.SceneTargetView(), EngineExternal().CallOfPripyatMode() ? "cop_hud_camera_after.bmp" : "soc_hud_camera_after.bmp");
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
			::ViewerLifecycleDetail::RestorePrimaryWeaponExit(Lifecycle);
			Preset.PausePrimaryGame = test.OriginalPausePrimaryGame;
			WindowState.Preset.PausePrimaryGame = test.OriginalPausePrimaryGame;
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
		{
			CInventoryItem* activeItem = ViewerSessionDetail::Manager->PrimaryActor->inventory().ActiveItem();
			const CHudItem* activeHud = activeItem != nullptr ? activeItem->cast_hud_item() : nullptr;
			if (!test.PrimaryRenderChecked && IsActive() && (activeHud == nullptr || activeHud->IsPending()))
			{
				Next(InputIsolationTest, EStage::PreparePrimaryWeapon);
				break;
			}
			if (!test.PrimaryRenderChecked && IsActive() && !ViewerSessionDetail::Manager->PrimaryLevel->IsPausedByViewer())
			{
				SViewerRequest pause;
				pause.Type = EViewerRequest::SetPrimaryPause;
				pause.BoolValue = true;
				PushRequest(pause);
				break;
			}
			if (!test.PrimaryRenderChecked && IsActive() && ViewerSessionDetail::Manager->PrimaryLevel->IsPausedByViewer())
			{
				if (test.PrimaryPixels.empty())
				{
					if (!CapturePrimaryFrame(test))
						finish(false, "could not capture the paused primary scene");
					test.PrimarySampleMs = Device.TimerAsync_MMT();
					break;
				}
				const u32 now = Device.TimerAsync_MMT();
				if (now - test.PrimarySampleMs < 500)
					break;
				const float fraction = PrimaryFrameFraction(test);
				if (fraction < 0.f)
				{
					finish(false, "could not read the primary scene while waiting for stable exposure");
					break;
				}
				const float channelDelta = PrimaryMeanChannelDelta(test);
				if (channelDelta < 0.f)
				{
					finish(false, "could not compare primary mean channels while waiting for stable exposure");
					break;
				}
				test.PrimaryStableSamples = channelDelta <= 0.005f ? test.PrimaryStableSamples + 1 : 0;
				if (!CapturePrimaryFrame(test))
				{
					finish(false, "could not update the paused primary baseline");
					break;
				}
				test.PrimarySampleMs = now;
				if (test.PrimaryStableSamples < 2)
					break;
				if (test.PrimaryIdleMs == 0)
				{
					test.PrimaryIdleMs = now;
					break;
				}
				if (now - test.PrimaryIdleMs < 5000)
					break;
				Msg("* [input-isolation] primary five-second idle control: %.4f%% changed pixels", PrimaryFrameFraction(test) * 100.f);
				if (!CapturePrimaryFrame(test))
				{
					finish(false, "could not update the primary baseline after the idle control");
					break;
				}
				Msg("* [input-isolation] primary exposure stable across one second before simulation");
				test.PrimaryRenderChecked = true;
				test.PrimaryRenderPassed = PrimaryFullFrameUnchanged(test);
				Msg("* [input-isolation] primary scene preservation -> %s", test.PrimaryRenderPassed ? "PASS" : "FAIL");
				CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->SwapChainRTV, EngineExternal().CallOfPripyatMode() ? "cop_input_primary_with_viewer.bmp" : "soc_input_primary_with_viewer.bmp");
				CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->RenderRTV, EngineExternal().CallOfPripyatMode() ? "cop_input_primary_baseline.bmp" : "soc_input_primary_baseline.bmp");
			}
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
				if (!test.SceneLightingPassed && SceneRenderer() != nullptr && SceneRenderer()->ValidateSceneLightingForTest())
				{
					test.SceneLightingPassed = true;
					Msg("* [input-isolation] viewer terrain material and draw -> PASS");
					const float coverage = Renderer.VerifyReadback(EngineExternal().CallOfPripyatMode() ? "cop_input_viewer.bmp" : "soc_input_viewer.bmp");
					if (!test.PrimaryRenderPassed || coverage <= 0.f)
					{
						finish(false, "scene lighting or primary render preservation failed");
						break;
					}
					Lifecycle.Ui.Active = false;
					Lifecycle.Ui.Activated = false;

					Next(InputIsolationTest, EStage::VerifyIdleRender);
				}
			}
			break;
		}
		case EStage::VerifyIdleRender:
			if (test.Wait < 120)
				break;
			test.PrimaryRenderPassed = PrimaryFullFrameUnchanged(test);
			Msg("* [input-isolation] primary scene preservation with Viewer, without simulation -> %s", test.PrimaryRenderPassed ? "PASS" : "FAIL");
			CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->RenderRTV, EngineExternal().CallOfPripyatMode() ? "cop_input_primary_idle.bmp" : "soc_input_primary_idle.bmp");
			if (!test.PrimaryRenderPassed)
			{
				finish(false, "Viewer presentation altered the primary scene before simulation");
				break;
			}
			if (!CapturePrimaryFrame(test))
			{
				finish(false, "could not refresh the primary baseline after the idle control");
				break;
			}
			Next(InputIsolationTest, EStage::OpenShortcutSettings);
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
			if (test.PrimaryPixels.empty())
			{
				finish(false, "could not capture the primary scene before opening the Viewer");
				break;
			}
			test.PrimaryLateRenderChecked = true;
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
			if (test.ViewerDelta > 0.25f && Device.TimerAsync_MMT() - test.StageStartMs >= 1000)
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_W, false);
				Msg("* [input-isolation] movement settled after %u frames / %u ms", test.Wait, Device.TimerAsync_MMT() - test.StageStartMs);
				Next(InputIsolationTest, EStage::WaitWeapons);
				break;
			}
			if (Device.TimerAsync_MMT() - test.StageStartMs > 5000)
			{
				ViewerUiTestsDetail::QueueKey(SDL_SCANCODE_W, false);
				finish(false, "Viewer actor did not move while the primary simulation was paused");
			}
			break;
		case EStage::WaitWeapons:
			if (SessionPlayerHud == nullptr || ViewerSessionDetail::Manager->PrimaryPlayerHud == nullptr)
			{
				finish(false, "both scenes must have their own player HUD");
				break;
			}
			if (PendingArmWeaponId != u16(-1) || SessionActor->inventory().ActiveItem() == nullptr || SessionPlayerHud->attached_item(0) == nullptr)
				break;
			{
				SDL_Event event = {};
				event.type = SDL_EVENT_MOUSE_BUTTON_DOWN;
				event.button.windowID = SDL_GetWindowID(g_AppInfo.Window);
				event.button.button = SDL_BUTTON_RIGHT;
				event.button.down = true;
				event.button.clicks = 1;
				SDL_PushEvent(&event);
			}
			Next(InputIsolationTest, EStage::ViewerAimDown);
			break;
		case EStage::ViewerAimDown:
			if (test.Wait < 12)
				break;
			if (!CapturedMouse[1] || !SessionActor->IsZoomAimingMode() || ViewerSessionDetail::Manager->PrimaryActor->IsZoomAimingMode())
			{
				finish(false, "Viewer RMB must aim only the Viewer weapon");
				break;
			}

			Next(InputIsolationTest, EStage::ViewerAimHold);
			break;
		case EStage::ViewerAimHold:
			if (test.Wait < 48)
				break;
			if (test.PrimaryLateRenderChecked && !test.PrimaryLateRenderPassed)
			{
				test.PrimaryLateRenderPassed = PrimaryFullFrameUnchanged(test);
				CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->SwapChainRTV, EngineExternal().CallOfPripyatMode() ? "cop_input_primary_swapchain_after_simulation.bmp" : "soc_input_primary_swapchain_after_simulation.bmp");
				CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->RenderRTV, EngineExternal().CallOfPripyatMode() ? "cop_input_primary_after_simulation.bmp" : "soc_input_primary_after_simulation.bmp");
				Msg("* [input-isolation] primary scene preservation after Viewer simulation -> %s", test.PrimaryLateRenderPassed ? "PASS" : "FAIL");
				if (!test.PrimaryLateRenderPassed)
				{
					finish(false, "Viewer simulation altered the primary scene lighting");
					break;
				}
			}
			if (!SessionActor->IsZoomAimingMode() || ViewerSessionDetail::Manager->PrimaryActor->IsZoomAimingMode())
			{
				finish(false, "Viewer RMB hold leaked into the primary weapon");
				break;
			}
			{
				SDL_Event event = {};
				event.type = SDL_EVENT_MOUSE_BUTTON_UP;
				event.button.windowID = SDL_GetWindowID(g_AppInfo.Window);
				event.button.button = SDL_BUTTON_RIGHT;
				event.button.down = false;
				SDL_PushEvent(&event);
			}
			Next(InputIsolationTest, EStage::ViewerAimUp);
			break;
		case EStage::ViewerAimUp:
			if (CapturedMouse[1] || SessionActor->IsZoomAimingMode() || ViewerSessionDetail::Manager->PrimaryActor->IsZoomAimingMode())
				break;
			{
				SViewerRequest request;
				request.Type = EViewerRequest::SetSimulation;
				request.BoolValue = false;
				PushRequest(request);
			}
			Next(InputIsolationTest, EStage::PrimaryAimDown);
			break;
		case EStage::PreparePrimaryWeapon:
		case EStage::PrimaryAimDown:
		{
			const bool preparationOnly = test.Stage == u32(EStage::PreparePrimaryWeapon);
			if (Mode() != nullptr && Mode()->IsSimulating())
				break;
			GImGUIManager->SetCaptureInputs(false);
			SDL_SetWindowRelativeMouseMode(g_AppInfo.Window, true);
			CLevel* primary = ViewerSessionDetail::Manager->PrimaryLevel;
			CActor* actor = ViewerSessionDetail::Manager->PrimaryActor;
			if (test.Wait % 60 == 0)
			{
				CInventoryItem* active = actor->inventory().ActiveItem();
				const CHudItem* hud = active != nullptr ? active->cast_hud_item() : nullptr;
				CPrimaryEditorContextGuard guard;
				CObject* object = test.PrimaryWeaponId != ALife::INVALID_OBJECT_ID ? primary->Objects.net_Find(test.PrimaryWeaponId) : nullptr;
				CGameObject* gameObject = object != nullptr ? object->cast_game_object() : nullptr;
				CInventoryItem* fixture = gameObject != nullptr ? gameObject->cast_inventory_item() : nullptr;
				Msg("* [input-isolation] primary-ready wait=%u active=%p hud-state=%d pending=%d slot=%u/%u fixture=%p inventory=%p parent-ok=%d actor-ok=%d entity-ok=%d receiver=%p gui=%d focus-lock=%d",
					test.Wait, active, hud != nullptr ? hud->GetState() : -1, hud != nullptr && hud->IsPending(), actor->inventory().GetActiveSlot(), actor->inventory().GetNextActiveSlot(),
					fixture, fixture != nullptr ? fixture->m_pInventory : nullptr, fixture != nullptr && fixture->object().H_Parent() == actor, g_actor == actor,
					primary->CurrentEntity() == actor, pInput->CurrentIR(), GImGUIManager->IsCapturingInputs(), actor->IsCameraFocusInputLocked());
				Msg("* [input-isolation] primary mode server=%d client=%d animator=%d current=%p active=%d", OnServer(), OnClient(),
					actor->HudAnimator() != nullptr && actor->HudAnimator()->IsAnyAnimatorActive(), actor->HudAnimator() != nullptr ? actor->HudAnimator()->CurrentAnimator() : nullptr,
					actor->HudAnimator() != nullptr && actor->HudAnimator()->CurrentAnimator() != nullptr && actor->HudAnimator()->CurrentAnimator()->IsActive());
				Msg("* [input-isolation] primary owner holder=%p talking=%d external=%d movement=0x%x alive=%d", actor->Holder(), actor->IsTalking(), actor->input_external_handler_installed(), actor->GetMovementState(eReal), actor->g_Alive());
			}
			if (actor->IsTalking())
			{
				actor->StopTalk();
				break;
			}
			if (actor->Holder() != nullptr)
			{
				Msg("* [input-isolation] leaving the primary holder through the ordinary detach path");
				actor->detach_Vehicle();
				break;
			}
			if (primary->IsPausedByViewer())
			{
				SViewerRequest resume;
				resume.Type = EViewerRequest::SetPrimaryPause;
				resume.BoolValue = false;
				PushRequest(resume);
				break;
			}
			test.PrimaryOrigin = actor->Position();
			if (test.PrimaryWeaponId != ALife::INVALID_OBJECT_ID)
			{
				CPrimaryEditorContextGuard guard;
				CObject* object = primary->Objects.net_Find(test.PrimaryWeaponId);
				CGameObject* gameObject = object != nullptr ? object->cast_game_object() : nullptr;
				CInventoryItem* fixture = gameObject != nullptr ? gameObject->cast_inventory_item() : nullptr;
				if (fixture != nullptr && actor->inventory().IsSlotBlocked(fixture))
				{
					bool zoneHidden = false;
					if (ai().get_script_engine() != nullptr)
					{
						luabind::functor<bool> checkZone;
						zoneHidden = ai().script_engine().functor("bind_stalker.check_for_weapon_hide_by_zones", checkZone) && checkZone();
					}
					if (zoneHidden || ::ViewerLifecycleDetail::PrimaryInsideNoWeaponZone())
					{
						if (!::ViewerLifecycleDetail::MovePrimaryOutsideNoWeaponZone(Lifecycle))
						{
							finish(false, "no valid graph vertex exists outside the stock no-weapon zone");
							break;
						}
						if (test.Wait % 120 == 0)
							Msg("* [input-isolation] waiting for ordinary stock no-weapon zone exit");
						break;
					}
					if (test.Wait % 120 == 0)
						Msg("! [input-isolation] fixture slot remains blocked: zone-hide=%d can=%d place=%u slot-item=%p", zoneHidden,
							actor->inventory().m_slots[fixture->BaseSlot()].CanBeActivated(), fixture->CurrPlace(), actor->inventory().ItemFromSlot(fixture->BaseSlot()));
				}
			}
			if (actor->inventory().ActiveItem() == nullptr)
			{
				if (test.PrimaryWeaponId == ALife::INVALID_OBJECT_ID)
				{
					test.PrimaryWeaponId = SpawnPrimaryWeapon();
					Msg("* [input-isolation] primary weapon fixture id=%u", u32(test.PrimaryWeaponId));
					if (test.PrimaryWeaponId == ALife::INVALID_OBJECT_ID)
					{
						finish(false, "cannot create a stock primary weapon through the ordinary server");
						break;
					}
					break;
				}
				{
					CPrimaryEditorContextGuard guard;
					CObject* object = primary->Objects.net_Find(test.PrimaryWeaponId);
					CGameObject* gameObject = object != nullptr ? object->cast_game_object() : nullptr;
					CInventoryItem* item = gameObject != nullptr ? gameObject->cast_inventory_item() : nullptr;
					if (item == nullptr)
						break;
					if (item->m_pInventory == nullptr)
					{
						Game().SendPickUpEvent(actor->ID(), item->object().ID());
						break;
					}
					if (item->m_pInventory != &actor->inventory())
					{
						finish(false, "primary fixture weapon belongs to a different inventory");
						break;
					}
				}
				if (actor->inventory().GetNextActiveSlot() == NO_ACTIVE_SLOT)
				{
					if (test.PrimarySlotRequested == 0)
					{
						ViewerUiTestsDetail::QueueKey(static_cast<SDL_Scancode>(get_action_dik(kWPN_2)), true);
						test.PrimarySlotRequested = 1;
					}
					else if (test.PrimarySlotRequested == 1)
					{
						ViewerUiTestsDetail::QueueKey(static_cast<SDL_Scancode>(get_action_dik(kWPN_2)), false);
						test.PrimarySlotRequested = 2;
					}
				}
				break;
			}
			if (const CHudItem* item = actor->inventory().ActiveItem()->cast_hud_item(); item == nullptr || item->IsPending())
				break;
			if (preparationOnly)
			{
				SViewerRequest pause;
				pause.Type = EViewerRequest::SetPrimaryPause;
				pause.BoolValue = true;
				PushRequest(pause);
				Msg("* [input-isolation] primary weapon is ready before the render baseline");
				Next(InputIsolationTest, EStage::WaitSandbox);
				break;
			}
			{
				SViewerRequest request;
				request.Type = EViewerRequest::SetSimulationPaused;
				request.BoolValue = true;
				PushRequest(request);
				SDL_Event event = {};
				event.type = SDL_EVENT_MOUSE_BUTTON_DOWN;
				event.button.windowID = SDL_GetWindowID(g_AppInfo.Window);
				event.button.button = SDL_BUTTON_RIGHT;
				event.button.down = true;
				event.button.clicks = 1;
				SDL_PushEvent(&event);
			}
			Next(InputIsolationTest, EStage::PrimaryAimHold);
			break;
		}
		case EStage::PrimaryAimHold:
			if (test.Wait < 12)
				break;
			if (!ViewerSessionDetail::Manager->PrimaryActor->IsZoomAimingMode() || SessionActor->IsZoomAimingMode())
			{
				CLevel* primary = ViewerSessionDetail::Manager->PrimaryLevel;
				CActor* actor = ViewerSessionDetail::Manager->PrimaryActor;
				CPrimaryEditorContextGuard guard;
				Msg("! [input-isolation] aim primary=%d viewer=%d primary-item=%p primary-entity=%p control=%p receiver=%p exclusive=%p gui=%d relative=%d input-disabled=%d alive=%d remote=%d",
					actor->IsZoomAimingMode(), SessionActor->IsZoomAimingMode(), actor->inventory().ActiveItem(), primary->CurrentEntity(), primary->CurrentControlEntity(), pInput->CurrentIR(), pInput->ExclusiveInputReceiver(),
					GImGUIManager->IsCapturingInputs(), SDL_GetWindowRelativeMouseMode(g_AppInfo.Window), primary->InputDisabled, actor->g_Alive(), actor->Remote());
				finish(false, "primary RMB must aim only the primary weapon after Viewer capture ends");
				break;
			}
			{
				SDL_Event event = {};
				event.type = SDL_EVENT_MOUSE_BUTTON_UP;
				event.button.windowID = SDL_GetWindowID(g_AppInfo.Window);
				event.button.button = SDL_BUTTON_RIGHT;
				event.button.down = false;
				SDL_PushEvent(&event);
			}
			Next(InputIsolationTest, EStage::PrimaryAimUp);
			break;
		case EStage::PrimaryAimUp:
			if (ViewerSessionDetail::Manager->PrimaryActor->IsZoomAimingMode() || SessionActor->IsZoomAimingMode() || test.Wait < 30)
				break;
			{
				const Fvector primaryOrigin = Device.vCameraPosition;
				const Fvector viewerOrigin = SessionActor->Cameras().Position();
				const float primaryError = ViewerSessionDetail::Manager->PrimaryPlayerHud->ToHud(primaryOrigin).magnitude();
				const float viewerError = SessionPlayerHud->ToHud(viewerOrigin).magnitude();
				Msg("* [input-isolation] HUD camera origin primary=%.6f viewer=%.6f", primaryError, viewerError);
				CViewerRenderer::DumpRTVToBmp(Renderer.SceneTargetView(), EngineExternal().CallOfPripyatMode() ? "cop_hud_camera_before.bmp" : "soc_hud_camera_before.bmp");
				CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->RenderRTV, EngineExternal().CallOfPripyatMode() ? "cop_primary_hud_camera.bmp" : "soc_primary_hud_camera.bmp");
				if (primaryError > 0.001f || viewerError > 0.001f)
				{
					finish(false, "each HUD must use its own camera");
					break;
				}
			}
			Next(InputIsolationTest, EStage::VerifyHudCamera);
			break;
		case EStage::VerifyHudCamera:
		{
			if (test.Wait == 1)
			{
				test.PrimaryDirectionBefore = ViewerSessionDetail::Manager->PrimaryActor->Cameras().Direction();
				test.ViewerHudBefore = SessionPlayerHud->GetTransform();
				test.ViewerCameraBefore = ViewerCamFull;
				test.HudRenderRequested = true;
				SDL_Event event = {};
				event.type = SDL_EVENT_MOUSE_MOTION;
				event.motion.windowID = SDL_GetWindowID(g_AppInfo.Window);
				event.motion.x = 512.f;
				event.motion.y = 384.f;
				event.motion.xrel = 160.f;
				event.motion.yrel = 40.f;
				if (!SDL_PushEvent(&event))
				{
					finish(false, "failed to queue the primary SDL mouse motion");
					break;
				}
			}
			if (test.Wait < 12 || !test.HudRenderChecked)
				break;
			const float viewerDrift = test.ViewerHudBefore.c.distance_to(SessionPlayerHud->GetTransform().c);
			const float primaryTurn = test.PrimaryDirectionBefore.dotproduct(ViewerSessionDetail::Manager->PrimaryActor->Cameras().Direction());
			{
				CPrimaryEditorContextGuard primary;
				CUIGameCustom* gameUI = CurrentGameUI();
				if (gameUI != nullptr && gameUI->TopInputReceiver() != nullptr)
				{
					gameUI->HideShownDialogs();
					test.HudRenderRequested = false;
					test.HudRenderChecked = false;
					test.HudRenderPassed = false;
					Next(InputIsolationTest, EStage::VerifyHudCamera);
					break;
				}
			}
			Msg("* [input-isolation] primary mouse turn dot=%.6f; Viewer HUD drift=%.6f m; render=%d gui=%d exclusive=%p", primaryTurn, viewerDrift, test.HudRenderPassed, GImGUIManager->IsCapturingInputs(), pInput->ExclusiveInputReceiver());
			if (primaryTurn > 0.9999f)
			{
				finish(false, "primary mouse motion did not rotate its camera");
				break;
			}
			if (viewerDrift > 0.001f || !test.HudRenderPassed)
			{
				finish(false, "primary camera input moved the Viewer HUD or device camera");
				break;
			}
			{
				SViewerRequest resume;
				resume.Type = EViewerRequest::SetSimulationPaused;
				resume.BoolValue = false;
				PushRequest(resume);
				SViewerRequest request;
				request.Type = EViewerRequest::SetSimulation;
				request.BoolValue = true;
				PushRequest(request);
				Next(InputIsolationTest, EStage::InventoryOpen);
			}
			break;
		}
		case EStage::InventoryOpen:
			if (!HasGameModalUI() && Mode() != nullptr && Mode()->IsSimulating() && pInput->ExclusiveInputReceiver() == &ExclusiveInput)
			{
				CLevelSlotGuard guard(this, SessionLevel, false);
				const int key = get_action_dik(kINVENTORY);
				SessionLevel->IR_OnKeyboardPress(key);
				SessionLevel->IR_OnKeyboardRelease(key);
			}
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
