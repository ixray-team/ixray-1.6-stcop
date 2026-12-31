#include "StdAfx.h"
#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "ViewerEditors.h"
#include "../../Level.h"
#include "../../Actor.h"
#include "../../HUDManager.h"
#include "../../GameTask.h"
#include "../../GametaskManager.h"
#include "../../AnomalyZone.h"
#include "../../ui/UIGameCustom.h"
#include "../../ui/UITalkWnd.h"
#include "../../saved_game_wrapper.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../../xrEngine/xr_collide_form.h"
#include "imgui_internal.h"

extern CUIGameCustom* CurrentGameUI();
extern void start_tutorial(const char* name);
extern void stop_tutorial();

namespace ViewerLifecycleDetail
{
	const char* EditorName(ImUtils::Viewer::EViewerEditorKind kind);
	bool PrimaryReady();
	bool PreparePrimaryHudItem(u32 Wait, ImUtils::Viewer::SViewerLifecycleTestState& Lifecycle);
	bool AnimationStorageLifetimeProbe();
}

namespace ImUtils::Viewer
{
	namespace ViewerEditorChecksDetail
	{
		const char* Control(EViewerEditorKind kind)
		{
			switch (kind)
			{
			case EViewerEditorKind::LevelSandbox: return "Spawn actor";
			case EViewerEditorKind::OgfPreview: return "Reset rotation";
			case EViewerEditorKind::MaterialEditor: return "Restore original material";
			case EViewerEditorKind::ParticleEditor: return "Play";
			case EViewerEditorKind::AiEditor: return "Spawn stalker";
			}
			return "";
		}
	}

	void CViewerSession::TickEditorChecks()
	{
		CLevelSlotGuard slotGuard(this, GetLevel(), ViewerState.Primary);
		const auto advance = [this]
		{
			++Lifecycle.CheckIndex;
			Lifecycle.CheckWait = 0;
		};
		const auto fail = [this](const char* reason)
		{
			Msg("! [editor-checks] failure stage=%u check=%u wait=%u probe=%d/%d/%d/%d control='%s'", u32(Lifecycle.Stage), Lifecycle.CheckIndex, Lifecycle.CheckWait,
				Lifecycle.Ui.Active, Lifecycle.Ui.RectangleSeen, Lifecycle.Ui.Pressed, Lifecycle.Ui.Activated, Lifecycle.Ui.Control);
			FinishLifecycleTest(false, reason);
		};
		++Lifecycle.CheckWait;
		const bool checkingMovement = Lifecycle.CheckIndex == 3 && Lifecycle.ExpectedEditor == EViewerEditorKind::LevelSandbox && !ViewerState.SimulationPaused;
		if (!checkingMovement && Lifecycle.CheckWait > 1200)
		{
			fail("editor check timed out");
			return;
		}

		switch (Lifecycle.CheckIndex)
		{
		case 0:
			UiProbeStart(ViewerEditorChecksDetail::Control(Lifecycle.ExpectedEditor));
			advance();
			break;
		case 1:
		{
			if (Lifecycle.ExpectedEditor == EViewerEditorKind::LevelSandbox && ViewerState.HasActor)
			{
				if (!Lifecycle.Ui.WindowSeen)
					return;
				Lifecycle.Ui.Activated = true;
				Msg("* [editor-checks] using the already spawned actor instead of spawning a duplicate");
			}
			else if (!Lifecycle.Ui.Activated)
			{
				return;
			}
			bool passed = Lifecycle.Ui.WindowSeen;
			switch (Lifecycle.ExpectedEditor)
			{
			case EViewerEditorKind::LevelSandbox:
				passed &= ViewerState.HasActor;
				break;
			case EViewerEditorKind::OgfPreview:
			case EViewerEditorKind::MaterialEditor:
			{
				const auto* editor = dynamic_cast<const CViewerOgfEditor*>(Mode());
				passed &= editor != nullptr && editor->PreviewObject(*this) != nullptr && fsimilar(editor->RotationYawAngle(), -PI_DIV_2) && fsimilar(editor->RotationPitchAngle(), 0.f);
				break;
			}
			case EViewerEditorKind::ParticleEditor:
			{
				const auto* editor = dynamic_cast<const CViewerParticleEditor*>(Mode());
				passed &= editor != nullptr && editor->PlayingForTest();
				break;
			}
			case EViewerEditorKind::AiEditor:
				passed &= ViewerState.LastSpawnedId >= 0 && GetLevel()->Objects.net_Find(ALife::_OBJECT_ID(ViewerState.LastSpawnedId)) != nullptr;
				break;
			}
			if (passed && (SceneRenderer() == nullptr || !SceneRenderer()->ValidateStaticLightingForTest()))
				return;
			if (!passed)
			{
				if (Lifecycle.CheckWait % 120 == 0)
				{
					const auto* editor = dynamic_cast<const CViewerOgfEditor*>(Mode());
					Msg("! [editor-checks] UI state expected=%u active=%u probe-editor=%u active=%d activated=%d window-seen=%d window='%s' preview=%p yaw=%.5f pitch=%.5f renderer=%d",
						u32(Lifecycle.ExpectedEditor), u32(ActivePreset().EditorKind), u32(Lifecycle.Ui.Editor), Lifecycle.Ui.Active, Lifecycle.Ui.Activated, Lifecycle.Ui.WindowSeen, Lifecycle.Ui.Window,
						editor != nullptr ? editor->PreviewObject(*this) : nullptr, editor != nullptr ? editor->RotationYawAngle() : flt_max, editor != nullptr ? editor->RotationPitchAngle() : flt_max,
						SceneRenderer() != nullptr && SceneRenderer()->ValidateStaticLightingForTest());
				}
				if (Lifecycle.CheckWait > 120 && (Lifecycle.ExpectedEditor == EViewerEditorKind::OgfPreview || Lifecycle.ExpectedEditor == EViewerEditorKind::MaterialEditor))
				{
					const auto* editor = dynamic_cast<const CViewerOgfEditor*>(Mode());
					if (editor == nullptr || editor->PreviewObject(*this) == nullptr)
					{
						fail("the configured preview model is unavailable in the active game's content");
						return;
					}
				}
				return;
			}
			Msg("* [editor-checks] UI click passed for %s", ViewerLifecycleDetail::EditorName(Lifecycle.ExpectedEditor));
			if (WeatherCycleNames().size() > 1)
			{
				Lifecycle.CheckIndex = 23;
				Lifecycle.CheckWait = 0;
			}
			else
			{
				advance();
			}
			break;
		}
		case 2:
		{
			switch (Lifecycle.ExpectedEditor)
			{
			case EViewerEditorKind::LevelSandbox:
				BeginActorMovementTest(Lifecycle.ViewerFirst && Lifecycle.InitialEditorChecksDone);
				break;
			case EViewerEditorKind::OgfPreview:
			case EViewerEditorKind::MaterialEditor:
				if (Lifecycle.ExpectedEditor == EViewerEditorKind::OgfPreview)
				{
					UiProbeStart("Viewport orbit");
					Lifecycle.CheckIndex = 20;
					Lifecycle.CheckWait = 0;
					return;
				}
				else if (!Mode()->HandleRequest(*this, EViewerEditorCommand::SetParameter, "apply", 0.f))
				{
					fail("material apply request failed");
					return;
				}
				advance();
				return;
			case EViewerEditorKind::ParticleEditor:
				if (!Mode()->HandleRequest(*this, EViewerEditorCommand::SetParameter, "rate", 4.f))
				{
					fail("particle source-rate request failed");
					return;
				}
				advance();
				return;
			case EViewerEditorKind::AiEditor:
				if (!Mode()->HandleRequest(*this, EViewerEditorCommand::SetParameter, "destination", 1000.f))
				{
					fail("AI navigation request failed");
					return;
				}
				break;
			}
			advance();
			break;
		}
		case 3:
		{
			if (Lifecycle.ExpectedEditor == EViewerEditorKind::LevelSandbox)
			{
				if (ActorMovementInProgress())
					return;
				if (!ActorMovementPassed())
				{
					fail("stock actor movement failed");
					return;
				}
			}
			if (Lifecycle.ExpectedEditor == EViewerEditorKind::OgfPreview)
			{
				const auto* editor = dynamic_cast<const CViewerOgfEditor*>(Mode());
				if (editor == nullptr || !fsimilar(editor->RotationYawAngle(), -PI_DIV_2 + deg2rad(30.f)))
				{
					fail("OGF rotation did not reach the requested angle");
					return;
				}
			}
			if (Lifecycle.ExpectedEditor == EViewerEditorKind::ParticleEditor)
			{
				const auto* editor = dynamic_cast<const CViewerParticleEditor*>(Mode());
				if (editor == nullptr || !fsimilar(editor->SourceRateForTest(), 4.f) || !editor->PlayingForTest())
				{
					fail("particle effect did not restart with the requested rate");
					return;
				}
			}
			if (Lifecycle.ExpectedEditor == EViewerEditorKind::AiEditor)
			{
				const auto* editor = dynamic_cast<const CViewerAiEditor*>(Mode());
				if (editor == nullptr || !editor->NavigationProbeCompletedForTest())
					return;
				if (!editor->NavigationProbePassedForTest())
				{
					fail("AI navigation probe failed");
					return;
				}
			}
			if (Lifecycle.ExpectedEditor == EViewerEditorKind::ParticleEditor)
			{
				UiProbeStart("Stop");
				Lifecycle.CheckIndex = 26;
				Lifecycle.CheckWait = 0;
				return;
			}
			advance();
			break;
		}
		case 20:
		{
			if (Lifecycle.CheckWait < 20 || Lifecycle.Ui.GestureStage != 4)
				return;
			const auto* editor = dynamic_cast<const CViewerOgfEditor*>(Mode());
			Msg("* [viewport-orbit] final yaw=%.6f pitch=%.6f expected-yaw=%.6f", editor != nullptr ? editor->RotationYawAngle() : flt_max, editor != nullptr ? editor->RotationPitchAngle() : flt_max, -PI_DIV_2 + deg2rad(30.f));
			if (Lifecycle.ExpectedEditor != EViewerEditorKind::OgfPreview || editor == nullptr || !fsimilar(editor->RotationYawAngle(), -PI_DIV_2 + deg2rad(30.f)) || !fsimilar(editor->RotationPitchAngle(), 0.f))
			{
				fail("the real viewport drag did not produce exactly 30 degrees of yaw");
				return;
			}
			Lifecycle.Ui.Active = false;
			Lifecycle.CheckIndex = 3;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 4:
		{
			if (Lifecycle.ExpectedEditor == EViewerEditorKind::OgfPreview || Lifecycle.ExpectedEditor == EViewerEditorKind::MaterialEditor || Lifecycle.ExpectedEditor == EViewerEditorKind::ParticleEditor)
			{
				const auto* editor = dynamic_cast<const CViewerEditor*>(Mode());
				if (editor == nullptr || !editor->History.CanUndo())
				{
					fail("editor history has no committed state for the UI undo check");
					return;
				}
				Lifecycle.HistoryChangedId = editor->History.CurrentId();
				UiProbeStart("Undo");
				Lifecycle.CheckIndex = 11;
				Lifecycle.CheckWait = 0;
				return;
			}
			if (!Mode()->HandleRequest(*this, EViewerEditorCommand::ApplyMemory, "8388608 131072 1", 0.f) || GpuPool.BudgetBytes() != 8388608)
			{
				fail("GPU/CPU pool reconfiguration failed");
				return;
			}
			advance();
			break;
		}
		case 11:
		{
			const auto* editor = dynamic_cast<const CViewerEditor*>(Mode());
			if (!Lifecycle.Ui.Activated)
				return;
			if (editor == nullptr || editor->History.CurrentId() + 1 != Lifecycle.HistoryChangedId)
			{
				fail("the real Undo button did not restore the preceding editor state");
				return;
			}
			if (Lifecycle.ExpectedEditor == EViewerEditorKind::OgfPreview)
			{
				const auto* ogf = dynamic_cast<const CViewerOgfEditor*>(Mode());
				if (ogf == nullptr || !fsimilar(ogf->RotationYawAngle(), -PI_DIV_2))
				{
					Msg("! [editor-checks] undo angle %.8f, expected %.8f, cursor %llu/%llu", ogf != nullptr ? ogf->RotationYawAngle() : flt_max, -PI_DIV_2,
						static_cast<unsigned long long>(editor->History.CurrentId()), static_cast<unsigned long long>(Lifecycle.HistoryChangedId));
					for (u32 index = 0; index < editor->History.EntryCount(); ++index)
					{
						const SViewerHistoryEntry* entry = editor->History.Entry(index);
						Msg("! [editor-checks] history %llu '%s'", static_cast<unsigned long long>(entry->Id), entry->Label);
					}
					fail("the real Undo button did not restore OGF rotation");
					return;
				}
			}
			UiProbeStart("Redo");
			Lifecycle.CheckIndex = 12;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 12:
		{
			const auto* editor = dynamic_cast<const CViewerEditor*>(Mode());
			if (!Lifecycle.Ui.Activated)
				return;
			if (editor == nullptr || editor->History.CurrentId() != Lifecycle.HistoryChangedId || !Mode()->HandleRequest(*this, EViewerEditorCommand::TestHistory, nullptr, 0.f))
			{
				fail("real Redo, bounded editor history, or disk reopen failed");
				return;
			}
			if (!Mode()->HandleRequest(*this, EViewerEditorCommand::ApplyMemory, "8388608 131072 1", 0.f) || GpuPool.BudgetBytes() != 8388608)
			{
				fail("GPU/CPU pool reconfiguration failed");
				return;
			}
			Lifecycle.CheckIndex = 5;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 5:
		{
			auto* editor = dynamic_cast<CViewerEditor*>(Mode());
			if (editor == nullptr || editor->CpuPool.Capacity() != 131072 || !Mode()->HandleRequest(*this, EViewerEditorCommand::ApplyMemory, "4194304 65536 1", 0.f) ||
				GpuPool.BudgetBytes() != 4194304 || editor->CpuPool.Capacity() != 65536 || !Mode()->HandleRequest(*this, EViewerEditorCommand::ApplyMemory, "4194304 65536 0", 0.f))
			{
				fail("GPU/CPU pool restoration failed");
				return;
			}
			Msg("* [editor-checks] history and memory checks passed for %s", ViewerLifecycleDetail::EditorName(Lifecycle.ExpectedEditor));
			if (Lifecycle.ExpectedEditor == EViewerEditorKind::OgfPreview || Lifecycle.ExpectedEditor == EViewerEditorKind::MaterialEditor || Lifecycle.ExpectedEditor == EViewerEditorKind::ParticleEditor)
			{
				Lifecycle.AssetTest.Stage = EViewerAssetTestStage::CheckPreview;
				Lifecycle.AssetTest.Wait = 0;
				Lifecycle.CheckIndex = 19;
				Lifecycle.CheckWait = 0;
				break;
			}
			advance();
			break;
		}
		case 6:
		{
			CCustomHUD* primaryHud = g_hud;
			if (Lifecycle.ExpectedEditor == EViewerEditorKind::LevelSandbox && (!VerifyHudNow() || !ToggleInventoryNow("open") || ToggleInventoryNow("close") || primaryHud != g_hud))
			{
				fail("stock HUD/inventory or primary HUD isolation failed");
				return;
			}
			if (ViewerLifecycleDetail::PrimaryReady())
			{
				player_hud* primaryHud = ViewerSessionDetail::Manager != nullptr ? ViewerSessionDetail::Manager->PrimaryPlayerHud : nullptr;
				if (EngineExternal().ShadowOfChernobylMode() && (primaryHud == nullptr || primaryHud->GetModel() == nullptr))
				{
					if (++Lifecycle.OMFNoModelWait <= 600)
						return;
					Msg("* [editor-checks] this platform has no separate first-person motion model; skipping only the OMF motion selector after the UI prerequisite wait");
					Lifecycle.OtherEditorsPending = true;
					Lifecycle.CheckIndex = 8;
					Lifecycle.CheckWait = 0;
					break;
				}
				if (!ViewerLifecycleDetail::PreparePrimaryHudItem(Lifecycle.CheckWait, Lifecycle))
					return;
				const ImGuiViewport* viewport = ImGui::GetMainViewport();
				const ImVec2 available = ImGui::GetIO().DisplaySize;
				const float editorWidth = std::min(std::max(260.f, available.x * 0.25f - 60.f), std::max(260.f, available.x - 40.f));
				const float editorHeight = std::max(240.f, available.y - 80.f);
				Msg("* [editor-checks] OMF display=[%.1f %.1f] viewport=[%.1f %.1f %.1f %.1f]", available.x, available.y, viewport->Pos.x, viewport->Pos.y, viewport->Size.x, viewport->Size.y);
				ImGui::SetWindowPos("OMF Editor##ToolsInGameImGui", ImVec2(viewport->Pos.x + available.x - editorWidth - 20.f, viewport->Pos.y + 40.f), ImGuiCond_Always);
				ImGui::SetWindowSize("OMF Editor##ToolsInGameImGui", ImVec2(editorWidth, editorHeight), ImGuiCond_Always);
				Engine.External.EditorStates[static_cast<u8>(EditorUI::Tools_OMFEditor)] = true;
				UiProbeStart("Select HUD motion", "OMF Editor##ToolsInGameImGui");
				Lifecycle.CheckIndex = 14;
				Lifecycle.CheckWait = 0;
				return;
			}
			Lifecycle.OtherEditorsPending = true;
			Lifecycle.CheckIndex = 8;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 14:
			if (!Lifecycle.Ui.Activated)
			{
				ViewerLifecycleDetail::PreparePrimaryHudItem(Lifecycle.CheckWait, Lifecycle);
				return;
			}
			UiProbeStart("First available HUD motion");
			Lifecycle.CheckIndex = 15;
			Lifecycle.CheckWait = 0;
			break;
		case 15:
			if (!Lifecycle.Ui.Activated)
			{
				ViewerLifecycleDetail::PreparePrimaryHudItem(Lifecycle.CheckWait, Lifecycle);
				return;
			}
			UiProbeStart("Reset motion", "OMF Editor##ToolsInGameImGui");
			Lifecycle.CheckIndex = 7;
			Lifecycle.CheckWait = 0;
			break;
		case 7:
			if (!Lifecycle.Ui.Activated)
				return;
			if (!Lifecycle.Ui.WindowSeen)
			{
				fail("OMF editor window or reset control was not rendered");
				return;
			}
			Msg("* [editor-checks] OMF reset UI passed with a parallel viewer active");
			UiProbeStart("Idle", "OMF Editor##ToolsInGameImGui");
			Lifecycle.CheckIndex = 13;
			Lifecycle.CheckWait = 0;
			break;
		case 13:
			if (!Lifecycle.Ui.Activated)
				return;
			Engine.External.EditorStates[static_cast<u8>(EditorUI::Tools_OMFEditor)] = false;
			if (!Lifecycle.Ui.WindowSeen)
			{
				fail("HUD motion player did not expose a usable idle control");
				return;
			}
			Msg("* [editor-checks] HUD motion idle UI passed with a parallel viewer active");
			Lifecycle.CheckIndex = 8;
			Lifecycle.CheckWait = 0;
			break;
		case 8:
		{
			CCustomHUD* primaryHud = ViewerSessionDetail::Manager != nullptr ? ViewerSessionDetail::Manager->PrimaryHud : nullptr;
			LevelInspector* primaryInspector = primaryHud != nullptr ? &static_cast<CHUDManager*>(primaryHud)->world_prims : nullptr;
			const Flags32 primaryFlags = primaryInspector != nullptr ? primaryInspector->m_flags : Flags32{};
			if (!SetInspectorNow("ai_map", true) || (primaryInspector != nullptr && primaryFlags.flags != primaryInspector->m_flags.flags) || !ViewerState.InspectorSceneFlags.test(LevelInspector::ESF_DRAW_L_GRID))
			{
				fail("viewer AI-map inspector leaked into the primary inspector");
				return;
			}
			if (!SetInspectorNow("waypoints", true) || (primaryInspector != nullptr && primaryFlags.flags != primaryInspector->m_flags.flags))
			{
				fail("viewer waypoint inspector leaked into the primary inspector");
				return;
			}
			if (!SetInspectorNow("all_off", false) || ViewerState.InspectorSceneFlags.flags != 0 || ViewerState.InspectorZoneFlags.flags != 0)
			{
				fail("session inspector flags did not reset independently");
				return;
			}
			if (!ViewerLifecycleDetail::PrimaryReady())
			{
				Msg("* [editor-checks] HUD and basic inspector isolation passed for %s", ViewerLifecycleDetail::EditorName(Lifecycle.ExpectedEditor));
				advance();
				break;
			}
			if (primaryInspector == nullptr || dynamic_cast<CViewerEditor*>(Mode()) == nullptr)
			{
				fail("primary inspector or common viewer base is unavailable");
				return;
			}
			Lifecycle.PrimaryInspectorHud = primaryHud;
			Lifecycle.PrimaryInspectorSceneFlags = primaryInspector->m_flags;
			Lifecycle.PrimaryInspectorZoneFlags = primaryInspector->m_zone_flags;
			Lifecycle.PrimaryInspectorWindowOpen = Engine.External.EditorStates[static_cast<u8>(EditorUI::LevelInspector)];
			primaryInspector->m_flags.set(LevelInspector::ESF_DRAW_ZONES | LevelInspector::ESF_DRAW_SPATIAL_SPACE, true);
			primaryInspector->m_zone_flags.set(LevelInspector::EZI_RESTR | LevelInspector::EZI_SMART_TERRAIN, true);
			primaryInspector->TestSpatialTreeNodesSubmitted = 0;
			const u32 requiredZones = LevelInspector::EZI_RESTR | LevelInspector::EZI_SMART_TERRAIN;
			const u32 expectedPrimaryScene = Lifecycle.PrimaryInspectorSceneFlags.flags | LevelInspector::ESF_DRAW_ZONES | LevelInspector::ESF_DRAW_SPATIAL_SPACE;
			const u32 expectedPrimaryZones = Lifecycle.PrimaryInspectorZoneFlags.flags | requiredZones;
			if (!SetInspectorNow("space_restrictors", true) || !SetInspectorNow("smart_terrain", true) || !SetInspectorNow("spatial_tree", true) ||
				!ViewerState.InspectorSceneFlags.test(LevelInspector::ESF_DRAW_ZONES) || !ViewerState.InspectorZoneFlags.test(requiredZones) ||
				primaryInspector->m_flags.flags != expectedPrimaryScene || primaryInspector->m_zone_flags.flags != expectedPrimaryZones)
			{
				fail("viewer zone/spatial API changed the primary inspector or did not enable the complete state");
				return;
			}
			Engine.External.EditorStates[static_cast<u8>(EditorUI::LevelInspector)] = true;
			Lifecycle.CheckIndex = 16;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 16:
		{
			LevelInspector* primaryInspector = Lifecycle.PrimaryInspectorHud != nullptr ? &static_cast<CHUDManager*>(Lifecycle.PrimaryInspectorHud)->world_prims : nullptr;
			if (primaryInspector == nullptr || (ViewerSessionDetail::Manager != nullptr && ViewerSessionDetail::Manager->PrimaryHud != Lifecycle.PrimaryInspectorHud))
			{
				fail("primary inspector was lost during simultaneous rendering");
				return;
			}
			const ImGuiWindow* primaryWindow = ImGui::GetCurrentContext() != nullptr ? ImGui::FindWindowByName("Level Inspector") : nullptr;
			if (SessionInspector == nullptr || primaryWindow == nullptr || !primaryWindow->WasActive)
				return;
			if (primaryInspector->TestSpatialTreeNodesSubmitted == 0 || SessionInspector->TestSpatialTreeNodesSubmitted == 0)
				return;
			const u32 requiredZones = LevelInspector::EZI_RESTR | LevelInspector::EZI_SMART_TERRAIN;
			if (!primaryInspector->m_flags.is(LevelInspector::ESF_DRAW_ZONES | LevelInspector::ESF_DRAW_SPATIAL_SPACE) || !primaryInspector->m_zone_flags.is(requiredZones) ||
				!ViewerState.InspectorSceneFlags.is(LevelInspector::ESF_DRAW_ZONES | LevelInspector::ESF_DRAW_SPATIAL_SPACE) || !ViewerState.InspectorZoneFlags.is(requiredZones) ||
				!SessionInspector->m_flags.is(LevelInspector::ESF_DRAW_ZONES | LevelInspector::ESF_DRAW_SPATIAL_SPACE) || !SessionInspector->m_zone_flags.is(requiredZones) ||
				SessionInspector == primaryInspector || SessionInspector->EditorUI)
			{
				fail("simultaneous primary and viewer zone/spatial rendering is not independently owned");
				return;
			}
			Msg("* [inspector-isolation] primary and '%s' rendered zones and spatial trees simultaneously: primary=%u viewer=%u", ViewerLifecycleDetail::EditorName(Lifecycle.ExpectedEditor),
				primaryInspector->TestSpatialTreeNodesSubmitted, SessionInspector->TestSpatialTreeNodesSubmitted);
			primaryInspector->m_zone_flags.set(LevelInspector::EZI_RESTR, false);
			primaryInspector->m_flags.set(LevelInspector::ESF_DRAW_SPATIAL_SPACE, false);
			Lifecycle.CheckIndex = 17;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 17:
		{
			LevelInspector* primaryInspector = Lifecycle.PrimaryInspectorHud != nullptr ? &static_cast<CHUDManager*>(Lifecycle.PrimaryInspectorHud)->world_prims : nullptr;
			const u32 requiredZones = LevelInspector::EZI_RESTR | LevelInspector::EZI_SMART_TERRAIN;
			if (primaryInspector == nullptr || primaryInspector->m_zone_flags.test(LevelInspector::EZI_RESTR) || !primaryInspector->m_zone_flags.test(LevelInspector::EZI_SMART_TERRAIN) ||
				primaryInspector->m_flags.test(LevelInspector::ESF_DRAW_SPATIAL_SPACE) || !ViewerState.InspectorSceneFlags.test(LevelInspector::ESF_DRAW_SPATIAL_SPACE) ||
				SessionInspector == nullptr || !SessionInspector->m_flags.test(LevelInspector::ESF_DRAW_SPATIAL_SPACE) || !ViewerState.InspectorZoneFlags.test(requiredZones))
			{
				fail("disabling a primary inspector zone changed the wrong session");
				return;
			}
			primaryInspector->m_flags = Lifecycle.PrimaryInspectorSceneFlags;
			primaryInspector->m_zone_flags = Lifecycle.PrimaryInspectorZoneFlags;
			Engine.External.EditorStates[static_cast<u8>(EditorUI::LevelInspector)] = Lifecycle.PrimaryInspectorWindowOpen;
			Lifecycle.PrimaryInspectorHud = nullptr;
			const bool inspectorReset = SetInspectorNow("all_off", false);
			const bool viewerReset = ViewerState.InspectorSceneFlags.flags == 0 && ViewerState.InspectorZoneFlags.flags == 0 && ViewerState.InspectorSkeletonFlags.flags == 0 &&
				ViewerState.InspectorSelectionFlags.flags == 0 && ViewerState.InspectorTextFlags.flags == 0 && ViewerState.InspectorSpatialMask == 0;
			const bool sessionReset = SessionInspector == nullptr || (SessionInspector->m_flags.flags == 0 && SessionInspector->m_zone_flags.flags == 0 &&
				SessionInspector->m_skeleton_flags.flags == 0 && SessionInspector->m_selection_flags.flags == 0 && SessionInspector->m_selection_text_flags.flags == 0 &&
				SessionInspector->m_spatials_mask == ESPATIAL_TYPE::NONE);
			if (!inspectorReset || !viewerReset || !sessionReset || primaryInspector->m_flags.flags != Lifecycle.PrimaryInspectorSceneFlags.flags ||
				primaryInspector->m_zone_flags.flags != Lifecycle.PrimaryInspectorZoneFlags.flags)
			{
				fail("inspector reset or primary state restoration failed");
				return;
			}
			Msg("* [inspector-isolation] PASS editor=%s: stock rendering, opposite toggles, primary UI and independent reset", ViewerLifecycleDetail::EditorName(Lifecycle.ExpectedEditor));
			Lifecycle.CheckIndex = 18;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 18:
		{
			if (Lifecycle.ExpectedEditor != EViewerEditorKind::LevelSandbox)
			{
				Lifecycle.CheckIndex = 9;
				Lifecycle.CheckWait = 0;
				break;
			}
			const int result = RunHudIsolationProbeNow();
			if (result == 0)
				return;
			if (result != 1)
			{
				fail("simultaneous primary and viewer HUD/crosshair state is not independently owned");
				return;
			}
			RestoreHudProbeState();
			Lifecycle.CheckIndex = 9;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 23:
		{
			xr_strcpy(Lifecycle.OriginalWeatherCycle, ViewerState.WeatherCycle);
			for (const shared_str& cycle : WeatherCycleNames())
			{
				if (0 != xr_strcmp(cycle.c_str(), ViewerState.WeatherCycle))
				{
					xr_strcpy(Lifecycle.TestWeatherCycle, cycle.c_str());
					break;
				}
			}
			UiProbeStart("Weather cycle");
			Lifecycle.CheckIndex = 24;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 24:
		{
			if (!Lifecycle.Ui.Activated)
				return;
			UiProbeStart(Lifecycle.TestWeatherCycle);
			Lifecycle.CheckIndex = 25;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 25:
		{
			if (!Lifecycle.Ui.Activated)
				return;
			const shared_str selected = CurrentWeatherCycleForTest();
			if (selected.size() == 0 || 0 != xr_strcmp(selected.c_str(), Lifecycle.TestWeatherCycle))
			{
				if (Lifecycle.CheckWait < 120)
					return;
				fail("the selected weather preset was not applied");
				return;
			}
			if (!SetWeatherCycleNow(Lifecycle.OriginalWeatherCycle) || 0 != xr_strcmp(CurrentWeatherCycleForTest().c_str(), Lifecycle.OriginalWeatherCycle))
			{
				fail("the original weather preset could not be restored");
				return;
			}
			Msg("* [editor-checks] weather preset '%s' applied and '%s' restored -> PASS", Lifecycle.TestWeatherCycle, Lifecycle.OriginalWeatherCycle);
#if defined(IXRAY_UNIT_TEST)
			if (!VerifyRainNow())
			{
				fail("the viewer rain pipeline did not create active drops for an installed rainy section");
				return;
			}
#endif
			Lifecycle.CheckIndex = 2;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 26:
		{
			if (!Lifecycle.Ui.Activated)
				return;
			const auto* editor = dynamic_cast<const CViewerParticleEditor*>(Mode());
			if (editor != nullptr && editor->PlayingForTest())
			{
				if (Lifecycle.CheckWait < 120)
					return;
				fail("Particle Stop did not stop playback");
				return;
			}
			UiProbeStart("Play");
			Lifecycle.CheckIndex = 27;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 27:
		{
			if (!Lifecycle.Ui.Activated)
				return;
			const auto* editor = dynamic_cast<const CViewerParticleEditor*>(Mode());
			if (editor == nullptr || !editor->PlayingForTest())
			{
				if (Lifecycle.CheckWait < 120)
					return;
				fail("Particle Play did not restart playback after Stop");
				return;
			}
			Msg("* [editor-checks] Particle Stop and Play have independent IDs and working playback -> PASS");
			Lifecycle.CheckIndex = 4;
			Lifecycle.CheckWait = 0;
			break;
		}
		case 9:
		{
			const int result = RunResourceMatrixNow();
			if (result == 0)
				return;
			if (result != 1)
			{
				fail("resource load/unload matrix failed");
				return;
			}
			advance();
			break;
		}
		case 10:
			Msg("* [editor-checks] PASS editor=%s", ViewerLifecycleDetail::EditorName(Lifecycle.ExpectedEditor));
			Lifecycle.InitialEditorChecksDone = true;
			if (!Lifecycle.MenuOnly && ViewerLifecycleDetail::PrimaryReady())
			{
				const int lifetime = PreparePrimaryLifetimeProbe();
				if (lifetime == 0)
					return;
				if (lifetime < 0 || !ViewerLifecycleDetail::AnimationStorageLifetimeProbe())
				{
					fail("live stalker animation storage did not survive registry cleanup");
					return;
				}
			}
			if (Lifecycle.MenuOnly)
			{
				Lifecycle.OtherEditorsPending = false;
				SetLifecycleStage(SViewerLifecycleTestState::EStage::NextEditor);
			}
			else if (!ViewerLifecycleDetail::PrimaryReady())
			{
				Lifecycle.OtherEditorsPending = true;
				SetLifecycleStage(SViewerLifecycleTestState::EStage::StartPrimary);
			}
			else
			{
				Lifecycle.OtherEditorsPending = false;
				SetLifecycleStage(Lifecycle.GameplayCompleted ? SViewerLifecycleTestState::EStage::NextEditor : SViewerLifecycleTestState::EStage::SaveLoad);
			}
			break;
		}
	}

	void CViewerSession::TickPrimaryGameplayChecks()
	{
		const auto command = [this](const char* operation)
		{
			PrimaryTestNow(operation);
			++Lifecycle.CheckIndex;
			Lifecycle.CheckWait = 0;
		};
		if (++Lifecycle.CheckWait > 2400)
		{
			Msg("! [lifecycle] gameplay stall check=%u wait=%u npc=%u actor=%p ready=%d level=%s", Lifecycle.CheckIndex, Lifecycle.CheckWait, PrimaryNpcId,
				g_actor, ViewerLifecycleDetail::PrimaryReady(), g_pGameLevel != nullptr ? g_pGameLevel->name().c_str() : "<null>");
			FinishLifecycleTest(false, "primary gameplay probe timed out");
			return;
		}
		switch (Lifecycle.CheckIndex)
		{
		case 0:
			command("dialogue_prepare");
			Msg("* [lifecycle] dialogue prepare result npc=%u online=%p", PrimaryNpcId, PrimaryNpcId != ALife::INVALID_OBJECT_ID ? Level().Objects.net_Find(PrimaryNpcId) : nullptr);
			break;
		case 1:
			if (PrimaryNpcId == ALife::INVALID_OBJECT_ID || Level().Objects.net_Find(PrimaryNpcId) == nullptr)
				return;
			command("dialogue_start");
			break;
		case 2:
		{
			CUIGameCustom* ui = CurrentGameUI();
			if (!g_actor->IsTalking() || ui == nullptr || ui->TalkMenu == nullptr || !ui->TalkMenu->IsActiveTalkUi())
			{
				FinishLifecycleTest(false, "real dialogue did not open with the viewer active");
				return;
			}
			command("dialogue_stop");
			break;
		}
		case 3:
			if (g_actor->IsTalking())
				return;
			command("quest_start");
			break;
		case 4:
			if (Level().GameTaskManager()->HasGameTask("zat_b30_compass_to_barmen_task", false) == nullptr)
			{
				FinishLifecycleTest(false, "stock quest assignment failed");
				return;
			}
			command("quest_complete");
			break;
		case 5:
		{
			const CGameTask* task = Level().GameTaskManager()->HasGameTask("zat_b30_compass_to_barmen_task", false);
			if (task == nullptr || task->GetTaskState() != eTaskStateCompleted)
				return;
			if (load_screen_renderer.IsActive())
			{
				Console->Execute("viewer_primary_continue");
				return;
			}
			command("tutorial_start");
			break;
		}
		case 6:
			if (Level().Flow.Tutorial == nullptr)
				return;
			command("tutorial_stop");
			break;
		case 7:
			if (Level().Flow.Tutorial != nullptr)
				return;
			command("anomaly_prepare");
			break;
		case 8:
			if (PrimaryAnomalyId == ALife::INVALID_OBJECT_ID || Level().Objects.net_Find(PrimaryAnomalyId) == nullptr)
				return;
			command("anomaly_enter");
			break;
		case 9:
		{
			CObject* object = Level().Objects.net_Find(PrimaryAnomalyId);
			CGameObject* gameObject = object != nullptr ? object->cast_game_object() : nullptr;
			const CAnomalyZone* zone = gameObject != nullptr ? gameObject->cast_anomaly_zone() : nullptr;
			if (zone == nullptr)
				return;
			if (!SZoneObjectInfo::get(const_cast<CAnomalyZone*>(zone), g_actor))
			{
				if (Lifecycle.CheckWait % 120 == 0)
				{
					const Fvector& actorPosition = g_actor->Position();
					const Fvector& zonePosition = zone->Position();
					Msg("* [lifecycle] anomaly wait actor=[%.3f %.3f %.3f] zone=[%.3f %.3f %.3f] radius=%.3f", VPUSH(actorPosition), VPUSH(zonePosition), zone->CFORM()->getRadius());
				}
				return;
			}
			command("anomaly_leave");
			break;
		}
		case 10:
			if (!g_actor->g_Alive())
			{
				FinishLifecycleTest(false, "primary actor died during the anomaly probe");
				return;
			}
			Msg("* [lifecycle] primary dialogue, quest transition, cutscene and anomaly probes passed (not a campaign playthrough)");
			Lifecycle.GameplayCompleted = true;
			xr_strcpy(Lifecycle.ExpectedLevel, "jupiter");
			Console->Execute("jump_to_level jupiter");
			SetLifecycleStage(SViewerLifecycleTestState::EStage::ChangeLevel);
			break;
		}
	}
}
#endif
