#include "StdAfx.h"
#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "ViewerViewport.h"
#include "../../Level.h"
#include "../../MainMenu.h"
#include "../../GamePersistent.h"
#include "../../Actor.h"
#include "../../Inventory.h"
#include "../../inventory_item.h"
#include "../../ui/UIGameCustom.h"
#include "../../ui/UIGameSP.h"
#include "../../ui/UIActorMenu.h"
#include "../../ui/UICellItem.h"
#include "../../ui/UIDragDropListEx.h"
#include "../../ui/UIPdaWnd.h"
#include "../../../xrUI/Widgets/UIDialogWnd.h"
#include "../../../xrUI/Widgets/UITabControl.h"
#include "../../../xrUI/Widgets/UITabButton.h"
#include "../../../xrUI/Widgets/UIPropertiesBox.h"
#include "../../../xrUI/ui_base.h"
#include "../../../xrEngine/Autotest.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../../xrEngine/xr_level_controller.h"
#include "../../../xrEngine/CameraBase.h"
#include "../../../xrCore/Kernel/appinfo.h"

namespace ImUtils::Viewer
{
	namespace ViewerUiTestsDetail
	{
		void QueuePointer(SViewerUiProbeState& probe, float x, float y, bool pressed);
	}

	namespace ViewerFlowTestsDetail
	{
		void QueueButton(float x, float y, bool pressed, u8 button)
		{
			SDL_Event event = {};
			event.type = pressed ? SDL_EVENT_MOUSE_BUTTON_DOWN : SDL_EVENT_MOUSE_BUTTON_UP;
			event.button.windowID = SDL_GetWindowID(g_AppInfo.Window);
			event.button.button = button;
			event.button.down = pressed;
			event.button.clicks = 1;
			event.button.x = x;
			event.button.y = y;
			SDL_PushEvent(&event);
		}

		CUICellItem* FindItem(CUIWindow& window, bool weaponOnly = false)
		{
			for (CUIWindow* child : window.GetChildWndList())
			{
				if (child == nullptr)
					continue;
				CUICellItem* item = child->ui_cast_cell_item();
				CInventoryItem* inventoryItem = item != nullptr && item->m_pData != nullptr ? static_cast<CInventoryItem*>(item->m_pData) : nullptr;
				if (item != nullptr && item->IsShown() && item->HasValidInventoryBinding() && (!weaponOnly || (inventoryItem != nullptr && inventoryItem->cast_weapon() != nullptr)))
					return item;
				if (CUICellItem* nested = FindItem(*child, weaponOnly); nested != nullptr)
					return nested;
			}
			return nullptr;
		}

		void Advance(SViewerFlowTestState& test, u32 stage)
		{
			test.Stage = stage;
			test.Wait = 0;
		}

		bool MenuCoverage()
		{
			if (GRHI == nullptr || GRHI->DevicePtr == nullptr || GRHI->DevicePtr->SwapChainRTV == nullptr)
				return false;
			xr_vector<u8> pixels;
			pixels.resize(size_t(Device.TargetWidth) * size_t(Device.TargetHeight) * 4);
			u32 width = 0;
			u32 height = 0;
			u32 pitch = 0;
			if (!GRHI->DevicePtr->ReadRenderTargetPixels(GRHI->DevicePtr->SwapChainRTV, pixels.data(), u32(pixels.size()), width, height, pitch) || width == 0 || height == 0)
				return false;
			u64 covered = 0;
			for (u32 y = 0; y < height; ++y)
			{
				const u8* row = pixels.data() + size_t(y) * pitch;
				for (u32 x = 0; x < width; ++x)
				{
					const u8* pixel = row + x * 4;
					covered += u32(pixel[0]) + u32(pixel[1]) + u32(pixel[2]) > 24;
				}
			}
			const float coverage = float(covered) / float(u64(width) * height);
			Msg("* [viewer-flow] primary menu non-black coverage %.2f%%", coverage * 100.f);
			return coverage > 0.10f;
		}

		bool PrimaryMetricsUnchanged(const SViewerFlowTestState& test)
		{
			int pixelWidth = 0;
			int pixelHeight = 0;
			SDL_GetWindowSizeInPixels(g_AppInfo.Window, &pixelWidth, &pixelHeight);
			const float scaleX = UI().ClientToScreenScaledX(1.f);
			const float scaleY = UI().ClientToScreenScaledY(1.f);
			Frect menuRect = {};
			CUIDialogWnd* menuWindow = MainMenu()->GetWindow();
			if (menuWindow != nullptr)
				menuWindow->GetAbsoluteRect(menuRect);
			const bool menuRectUnchanged = menuWindow != nullptr && std::abs(menuRect.x1 - test.PrimaryMenuRect.x1) <= EPS_L && std::abs(menuRect.y1 - test.PrimaryMenuRect.y1) <= EPS_L &&
				std::abs(menuRect.x2 - test.PrimaryMenuRect.x2) <= EPS_L && std::abs(menuRect.y2 - test.PrimaryMenuRect.y2) <= EPS_L;
			const bool unchanged = menuRectUnchanged && Device.Width == test.PrimaryWidth && Device.Height == test.PrimaryHeight && Device.TargetWidth == test.PrimaryTargetWidth && Device.TargetHeight == test.PrimaryTargetHeight &&
				pixelWidth == test.PrimaryPixelWidth && pixelHeight == test.PrimaryPixelHeight && std::abs(scaleX - test.PrimaryScaleX) <= EPS_L && std::abs(scaleY - test.PrimaryScaleY) <= EPS_L;
			if (!unchanged)
			{
				Msg("! [viewer-flow] primary metrics changed: device=%ux%u/%ux%u target=%ux%u/%ux%u pixels=%dx%d/%dx%d scale=%.6f,%.6f/%.6f,%.6f",
					test.PrimaryWidth, test.PrimaryHeight, Device.Width, Device.Height, test.PrimaryTargetWidth, test.PrimaryTargetHeight, Device.TargetWidth, Device.TargetHeight,
					test.PrimaryPixelWidth, test.PrimaryPixelHeight, pixelWidth, pixelHeight, test.PrimaryScaleX, test.PrimaryScaleY, scaleX, scaleY);
				Msg("! [viewer-flow] menu rect=[%.2f %.2f %.2f %.2f] original=[%.2f %.2f %.2f %.2f]", menuRect.x1, menuRect.y1, menuRect.x2, menuRect.y2,
					test.PrimaryMenuRect.x1, test.PrimaryMenuRect.y1, test.PrimaryMenuRect.x2, test.PrimaryMenuRect.y2);
			}
			return unchanged;
		}

		const char* MenuShotName(bool second, bool withViewer = false)
		{
			if (withViewer)
				return EngineExternal().CallOfPripyatMode() ? "cop_flow_menu_with_viewer.bmp" : "soc_flow_menu_with_viewer.bmp";
			if (EngineExternal().CallOfPripyatMode())
				return second ? "cop_flow_menu_b.bmp" : "cop_flow_menu_a.bmp";
			return second ? "soc_flow_menu_b.bmp" : "soc_flow_menu_a.bmp";
		}
	}

	void CViewerSession::StartViewerFlowTest()
	{
		if (FlowTest.Active || Lifecycle.Active || State() != EViewerSessionState::Idle || g_pGameLevel != nullptr || MainMenu() == nullptr || !MainMenu()->IsActive())
		{
			Msg("! viewer_flow_test requires the main menu, no primary level and no running viewer");
			return;
		}
		FlowTest = {};
		FlowTest.Active = true;
		FlowTest.RestoreCapture = !GImGUIManager->IsCapturingInputs();
		FlowTest.RestoreHiddenWindow = (SDL_GetWindowFlags(g_AppInfo.Window) & SDL_WINDOW_HIDDEN) != 0;
		SDL_GetGlobalMouseState(&FlowTest.OriginalPointer.x, &FlowTest.OriginalPointer.y);
		SDL_GetWindowPosition(g_AppInfo.Window, &FlowTest.WindowX, &FlowTest.WindowY);
		SDL_GetWindowSizeInPixels(g_AppInfo.Window, &FlowTest.WindowWidth, &FlowTest.WindowHeight);
		if (Autotest::Active())
		{
			SDL_SetWindowSize(g_AppInfo.Window, 1024, 768);
			SDL_SetWindowPosition(g_AppInfo.Window, -3000, -3000);
			SDL_ShowWindow(g_AppInfo.Window);
			SDL_RaiseWindow(g_AppInfo.Window);
		}
		GImGUIManager->SetCaptureInputs(true);
		Console->Execute("level_viewer on");
		Console->Execute("viewer_window_size 680 700");
	}

	void CViewerSession::TickViewerFlowTest()
	{
		if (!FlowTest.Active)
			return;
		++FlowTest.Wait;
		if (FlowTest.Stage == 0 && FlowTest.Wait % 120 == 0)
		{
			Msg("* [viewer-flow] startup: picker=%d active=%d actor=%p probe=%d/%d control='%s' rect=%d hover=%d window='%s'", WindowState.ShowScenePicker, IsActive(), SessionActor,
				Lifecycle.Ui.Active, Lifecycle.Ui.Activated, Lifecycle.Ui.Control, Lifecycle.Ui.RectangleSeen, Lifecycle.Ui.Hovered, Lifecycle.Ui.Window);
		}
		const auto fail = [this](bool condition, const char* label)
		{
			FlowTest.Passed &= condition;
			Msg("* [viewer-flow] %s -> %s", label, condition ? "PASS" : "FAIL");
		};
		const auto finish = [this, &fail](bool success)
		{
			fail(success, "complete focused flow");
			FlowTest.Active = false;
			Lifecycle.Ui.Active = false;
			if (FlowTest.RestoreCapture)
				GImGUIManager->SetCaptureInputs(false);
			if (Autotest::Active())
			{
				SDL_WarpMouseGlobal(FlowTest.OriginalPointer.x, FlowTest.OriginalPointer.y);
				SDL_SetWindowPosition(g_AppInfo.Window, FlowTest.WindowX, FlowTest.WindowY);
				SDL_SetWindowSize(g_AppInfo.Window, FlowTest.WindowWidth, FlowTest.WindowHeight);
				if (FlowTest.RestoreHiddenWindow)
					SDL_HideWindow(g_AppInfo.Window);
				Autotest::Complete(FlowTest.Passed);
			}
			else
				Console->Execute("quit");
		};
		if (FlowTest.Wait > 1800)
		{
			finish(false);
			return;
		}
		if (!FlowTest.PrimaryMetricsCaptured && IsActive())
		{
			FlowTest.PrimaryMetricsCaptured = true;
			FlowTest.PrimaryWidth = Device.Width;
			FlowTest.PrimaryHeight = Device.Height;
			FlowTest.PrimaryTargetWidth = Device.TargetWidth;
			FlowTest.PrimaryTargetHeight = Device.TargetHeight;
			FlowTest.PrimaryScaleX = UI().ClientToScreenScaledX(1.f);
			FlowTest.PrimaryScaleY = UI().ClientToScreenScaledY(1.f);
			if (CUIDialogWnd* menuWindow = MainMenu()->GetWindow(); menuWindow != nullptr)
				menuWindow->GetAbsoluteRect(FlowTest.PrimaryMenuRect);
			SDL_GetWindowSizeInPixels(g_AppInfo.Window, &FlowTest.PrimaryPixelWidth, &FlowTest.PrimaryPixelHeight);
		}

		switch (FlowTest.Stage)
		{
		case 0:
			if (WindowState.ShowScenePicker)
			{
				if (!Lifecycle.Ui.Active)
				{
					Lifecycle.ExpectedEditor = EViewerEditorKind::LevelSandbox;
					UiProbeStart("New scene");
				}
				return;
			}
			if (!IsActive())
				return;
			if (SessionActor == nullptr)
			{
				if (!FlowTest.ActorRequested)
				{
					FlowTest.ActorRequested = true;
					Console->Execute("viewer_spawn_actor");
				}
				return;
			}
			Lifecycle.Ui.Active = false;
			if (!FlowTest.SimulationRequested)
			{
				FlowTest.SimulationRequested = true;
				SViewerRequest request;
				request.Type = EViewerRequest::SetSimulation;
				request.BoolValue = true;
				PushRequest(request);
				return;
			}
			if (Mode() == nullptr || !Mode()->IsSimulating())
				return;
			if (Preset.ArmActor && (PendingArmWeaponId != u16(-1) || SessionActor->inventory().ActiveItem() == nullptr))
			{
				if (FlowTest.Wait > 600)
				{
					fail(false, "the spawned weapon reaches the actor through stock ownership");
					Console->Execute("level_viewer off");
					ViewerFlowTestsDetail::Advance(FlowTest, 12);
				}
				return;
			}
			{
				CLevelSlotGuard guard(this, SessionLevel, false);
				if (SessionLevel->Flow.ActiveInput != nullptr)
				{
					SessionLevel->Flow.ActiveInput->IR_OnKeyboardPress(SDL_SCANCODE_RETURN);
					SessionLevel->Flow.ActiveInput->IR_OnKeyboardRelease(SDL_SCANCODE_RETURN);
					return;
				}
				if (SessionLevel->Flow.Intro != nullptr || !SessionLevel->Flow.IntroEvent.empty() || SessionLevel->Flow.GameLoadedPending || SessionActor->IsCameraFocusInputLocked())
				{
					if (FlowTest.Wait % 120 == 0)
						Msg("* [viewer-flow] waiting for stock input readiness: intro=%p event=%d pending=%d camera-lock=%d", SessionLevel->Flow.Intro, !SessionLevel->Flow.IntroEvent.empty(), SessionLevel->Flow.GameLoadedPending, SessionActor->IsCameraFocusInputLocked());
					return;
				}
				if (!FlowTest.FixtureItemReady)
				{
					if (!FlowTest.FixtureItemSpawned)
					{
						Fvector position = SessionActor->CamPivot;
						position.mad(SessionActor->cam_Active()->vDirection, 0.75f);
						ALife::_OBJECT_ID id = ALife::INVALID_OBJECT_ID;
						FlowTest.FixtureItemSpawned = true;
						FlowTest.FixtureItemId = SpawnSectionNow("medkit", &id, &position) ? id : ALife::INVALID_OBJECT_ID;
						return;
					}
					CObject* levelObject = SessionLevel->Objects.net_Find(FlowTest.FixtureItemId);
					CGameObject* object = levelObject != nullptr ? levelObject->cast_game_object() : nullptr;
					CInventoryItem* item = object != nullptr ? object->cast_inventory_item() : nullptr;
					if (item != nullptr && item->m_pInventory == &SessionActor->inventory())
					{
						if (!FlowTest.PickupReleaseSent)
						{
							FlowTest.PickupReleaseSent = true;
							ViewerUiTestsDetail::QueueKey(static_cast<SDL_Scancode>(get_action_dik(kUSE)), false);
							return;
						}
						const bool consistent = item->object().H_Parent() == SessionActor;
						fail(consistent, "real kUSE picks up the medkit with matching inventory and parent ownership");
						if (!consistent)
						{
							Console->Execute("level_viewer off");
							ViewerFlowTestsDetail::Advance(FlowTest, 12);
							return;
						}
						FlowTest.FixtureItemReady = true;
					}
					else
					{
						if (item != nullptr && !FlowTest.PickupKeySent)
						{
							FlowTest.PickupKeySent = true;
							ViewerUiTestsDetail::QueueKey(static_cast<SDL_Scancode>(get_action_dik(kUSE)), true);
							return;
						}
						if (FlowTest.PickupKeySent && !FlowTest.PickupReleaseSent)
						{
							FlowTest.PickupReleaseSent = true;
							ViewerUiTestsDetail::QueueKey(static_cast<SDL_Scancode>(get_action_dik(kUSE)), false);
						}
						if (FlowTest.Wait > 600)
						{
							Msg("! [viewer-flow] pickup timeout: item=%p inventory=%p parent=%p actor=%p key=%d", item, item != nullptr ? item->m_pInventory : nullptr,
								object != nullptr ? object->H_Parent() : nullptr, SessionActor, get_action_dik(kUSE));
							fail(false, "real kUSE picks up the medkit through the stock path");
							Console->Execute("level_viewer off");
							ViewerFlowTestsDetail::Advance(FlowTest, 12);
						}
						return;
					}
				}
				const int key = get_action_dik(kINVENTORY);
				SessionLevel->IR_OnKeyboardPress(key);
				Msg("* [viewer-flow] inventory input: top=%p inventory=%p cursor-visible=%d", CurrentGameUI() != nullptr ? CurrentGameUI()->TopInputReceiver() : nullptr, static_cast<CUIGameCustom*>(SessionGameUI)->GetActiveInventoryWindow(), GetUICursor().IsVisible());
				SessionLevel->IR_OnKeyboardRelease(key);
			}
			ViewerFlowTestsDetail::Advance(FlowTest, 1);
			return;
		case 1:
		{
			if (SessionGameUI == nullptr || static_cast<CUIGameCustom*>(SessionGameUI)->GetActiveInventoryWindow() == nullptr)
			{
				if (FlowTest.Wait == 120 || FlowTest.Wait == 240)
				{
					CLevelSlotGuard guard(this, SessionLevel, false);
					Msg("* [viewer-flow] inventory wait: top=%p inventory-disabled=%d pda-disabled=%d backpack-state=%d ui=%p", CurrentGameUI() != nullptr ? CurrentGameUI()->TopInputReceiver() : nullptr,
						SessionActor->inventory_disabled(), SessionActor->pda_disabled(), SessionActor->HudAnimator()->BackpackAnimator() != nullptr ? SessionActor->HudAnimator()->BackpackAnimator()->GetState() : -1, static_cast<CUIGameCustom*>(SessionGameUI));
				}
				if (FlowTest.Wait > 240)
				{
					fail(false, "inventory opens through the stock key path");
					Console->Execute("level_viewer off");
					ViewerFlowTestsDetail::Advance(FlowTest, 12);
				}
				return;
			}
			bool cursorReady = false;
			{
				CLevelSlotGuard guard(this, SessionLevel, false);
				cursorReady = GetUICursor().IsVisible() && !SDL_GetWindowRelativeMouseMode(g_AppInfo.Window);
			}
			if (!cursorReady || Mode() == nullptr || !Mode()->IsSimulating() || !WindowState.SimulationCursorOwned)
			{
				if (FlowTest.Wait > 120)
				{
					fail(false, "inventory shows the game cursor without stopping Simulate");
					Console->Execute("level_viewer off");
					ViewerFlowTestsDetail::Advance(FlowTest, 12);
				}
				return;
			}
			fail(true, "inventory shows the game cursor without stopping Simulate");
			{
				IRHIShaderResourceView* view = SessionRender != nullptr ? SessionRender->get_scene_ui_color() : nullptr;
				IRHISurface* surface = view != nullptr ? view->GetSurface() : nullptr;
				const bool matching = surface != nullptr && surface->GetWidth() == ViewerState.ViewportWidth && surface->GetHeight() == ViewerState.ViewportHeight;
				Msg("* [viewer-flow] scene=%ux%u viewport=%ux%u", surface != nullptr ? surface->GetWidth() : 0, surface != nullptr ? surface->GetHeight() : 0, ViewerState.ViewportWidth, ViewerState.ViewportHeight);
				fail(matching, "scene and HUD target follows the resized viewport");
				fail(ViewerFlowTestsDetail::PrimaryMetricsUnchanged(FlowTest) && CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->SwapChainRTV, ViewerFlowTestsDetail::MenuShotName(false, true)),
					"resizing the viewer preserves the primary menu metrics and frame");
			}
			ViewerFlowTestsDetail::Advance(FlowTest, 2);
			return;
		}
		case 2:
		{
			CUIActorMenuBase* menu = static_cast<CUIGameCustom*>(SessionGameUI)->GetInventoryMenu();
			CUICellItem* item = menu != nullptr ? ViewerFlowTestsDetail::FindItem(*menu) : nullptr;
			if (item == nullptr)
			{
				if (FlowTest.Wait % 60 == 0)
				{
					CUIDragDropListEx* bag = menu != nullptr ? menu->GetActorList() : nullptr;
					Msg("* [viewer-flow] inventory contents: bag=%u children=%u owner=%p actor=%p ruck=%u belt=%u active=%p", bag != nullptr ? bag->ItemsCount() : 0u, menu != nullptr ? u32(menu->GetChildWndList().size()) : 0u,
						menu != nullptr ? menu->GetInventoryOwner() : nullptr, SessionActor, u32(SessionActor->inventory().m_ruck.size()), u32(SessionActor->inventory().m_belt.size()), SessionActor->inventory().ActiveItem());
					Msg("* [viewer-flow] cursor state=[%.1f %.1f] visible=%d mapped=%d bounds=[%.1f %.1f %.1f %.1f]", CursorState.Position.x, CursorState.Position.y, CursorState.Visible, CursorState.ViewportMapped,
						ViewerState.ViewportBounds.x1, ViewerState.ViewportBounds.y1, ViewerState.ViewportBounds.x2, ViewerState.ViewportBounds.y2);
				}
				if (FlowTest.Wait > 120)
				{
					fail(false, "the opened inventory exposes a stock item");
					Console->Execute("level_viewer off");
					ViewerFlowTestsDetail::Advance(FlowTest, 12);
				}
				return;
			}
			FlowTest.Item = item;
			item->GetAbsoluteRect(FlowTest.ClickBounds);
			const Fvector2 client = { (FlowTest.ClickBounds.x1 + FlowTest.ClickBounds.x2) * 0.5f, (FlowTest.ClickBounds.y1 + FlowTest.ClickBounds.y2) * 0.5f };
			FlowTest.ClickPosition = ViewerViewport::ClientToViewport(client, ViewerState.ViewportBounds);
			Msg("* [viewer-flow] item UI=[%.1f %.1f %.1f %.1f] viewport=[%.1f %.1f %.1f %.1f] click=[%.1f %.1f]", FlowTest.ClickBounds.x1, FlowTest.ClickBounds.y1,
				FlowTest.ClickBounds.x2, FlowTest.ClickBounds.y2, ViewerState.ViewportBounds.x1, ViewerState.ViewportBounds.y1, ViewerState.ViewportBounds.x2, ViewerState.ViewportBounds.y2,
				FlowTest.ClickPosition.x, FlowTest.ClickPosition.y);
			ViewerUiTestsDetail::QueuePointer(Lifecycle.Ui, FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, false);
			ViewerFlowTestsDetail::Advance(FlowTest, 3);
			return;
		}
		case 3:
			ViewerFlowTestsDetail::QueueButton(FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, true, SDL_BUTTON_LEFT);
			ViewerFlowTestsDetail::Advance(FlowTest, 4);
			return;
		case 4:
			if (ImGui::GetIO().MouseDown[0] && FlowTest.Wait < 4)
				return;
			ViewerFlowTestsDetail::QueueButton(FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, false, SDL_BUTTON_LEFT);
			ViewerFlowTestsDetail::Advance(FlowTest, 5);
			return;
		case 5:
		{
			CUIActorMenuBase* menu = static_cast<CUIGameCustom*>(SessionGameUI)->GetInventoryMenu();
			Fvector2 pointer = {};
			pInput->iGetMousePosition(pointer);
			{
				CLevelSlotGuard guard(this, SessionLevel, false);
				const SUICursorState cursor = GetUICursor().CaptureState();
				Msg("* [viewer-flow] click state: input=[%.1f %.1f] imgui=[%.1f %.1f] down=%d/%d ui=[%.1f %.1f] mapped=%d bounds=[%.1f %.1f %.1f %.1f] captured=%d top=%p",
					pointer.x, pointer.y, ImGui::GetIO().MousePos.x, ImGui::GetIO().MousePos.y, pInput->iGetAsyncBtnState(0), CapturedMouse[0], cursor.Position.x, cursor.Position.y,
					cursor.ViewportMapped, cursor.ViewportBounds.x1, cursor.ViewportBounds.y1, cursor.ViewportBounds.x2, cursor.ViewportBounds.y2, ViewerState.InputCapture,
					CurrentGameUI() != nullptr ? CurrentGameUI()->TopInputReceiver() : nullptr);
			}
			fail(menu != nullptr && menu->CurrentItem() == FlowTest.Item && menu->CurrentIItem() != nullptr, "real SDL click selects the inventory item");
			ViewerFlowTestsDetail::QueueButton(FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, true, SDL_BUTTON_RIGHT);
			ViewerFlowTestsDetail::Advance(FlowTest, 6);
			return;
		}
		case 6:
			if (ImGui::GetIO().MouseDown[1] && FlowTest.Wait < 4)
				return;
			ViewerFlowTestsDetail::QueueButton(FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, false, SDL_BUTTON_RIGHT);
			ViewerFlowTestsDetail::Advance(FlowTest, 7);
			return;
		case 7:
		{
			CUIActorMenuBase* menu = static_cast<CUIGameCustom*>(SessionGameUI)->GetInventoryMenu();
			fail(menu != nullptr && menu->m_UIPropertiesBox != nullptr && menu->m_UIPropertiesBox->IsShown(), "real SDL right click opens the item context menu");
			if (menu != nullptr && menu->m_UIPropertiesBox != nullptr)
				menu->m_UIPropertiesBox->Hide();
			ViewerFlowTestsDetail::Advance(FlowTest, 14);
			return;
		}
		case 14:
		{
			CUIActorMenuBase* menu = static_cast<CUIGameCustom*>(SessionGameUI)->GetInventoryMenu();
			CUICellItem* cell = menu != nullptr ? ViewerFlowTestsDetail::FindItem(*menu, true) : nullptr;
			if (cell == nullptr)
			{
				fail(false, "the armed actor exposes a weapon cell for double-click");
				Console->Execute("level_viewer off");
				ViewerFlowTestsDetail::Advance(FlowTest, 12);
				return;
			}
			bool ownershipValid = true;
			for (CInventoryItem* item : SessionActor->inventory().m_all)
				ownershipValid &= item != nullptr && item->m_pInventory == &SessionActor->inventory() && item->object().H_Parent() == SessionActor;
			fail(ownershipValid, "all inventory entries have matching inventory and actor parents before double-click");
			if (!ownershipValid)
			{
				Console->Execute("level_viewer off");
				ViewerFlowTestsDetail::Advance(FlowTest, 12);
				return;
			}
			CInventoryItem* weapon = static_cast<CInventoryItem*>(cell->m_pData);
			FlowTest.WeaponId = weapon->object().ID();
			FlowTest.Item = cell;
			cell->GetAbsoluteRect(FlowTest.ClickBounds);
			const Fvector2 client = { (FlowTest.ClickBounds.x1 + FlowTest.ClickBounds.x2) * 0.5f, (FlowTest.ClickBounds.y1 + FlowTest.ClickBounds.y2) * 0.5f };
			FlowTest.ClickPosition = ViewerViewport::ClientToViewport(client, ViewerState.ViewportBounds);
			ViewerUiTestsDetail::QueuePointer(Lifecycle.Ui, FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, false);
			ViewerFlowTestsDetail::Advance(FlowTest, 15);
			return;
		}
		case 15:
			ViewerFlowTestsDetail::QueueButton(FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, true, SDL_BUTTON_LEFT);
			ViewerFlowTestsDetail::Advance(FlowTest, 16);
			return;
		case 16:
			if (ImGui::GetIO().MouseDown[0] && FlowTest.Wait < 4)
				return;
			ViewerFlowTestsDetail::QueueButton(FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, false, SDL_BUTTON_LEFT);
			ViewerFlowTestsDetail::Advance(FlowTest, 17);
			return;
		case 17:
			ViewerFlowTestsDetail::QueueButton(FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, true, SDL_BUTTON_LEFT);
			ViewerFlowTestsDetail::Advance(FlowTest, 18);
			return;
		case 18:
			if (ImGui::GetIO().MouseDown[0] && FlowTest.Wait < 4)
				return;
			ViewerFlowTestsDetail::QueueButton(FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, false, SDL_BUTTON_LEFT);
			ViewerFlowTestsDetail::Advance(FlowTest, 19);
			return;
		case 19:
		{
			CObject* object = SessionLevel->Objects.net_Find(FlowTest.WeaponId);
			CGameObject* gameObject = object != nullptr ? object->cast_game_object() : nullptr;
			CInventoryItem* weapon = gameObject != nullptr ? gameObject->cast_inventory_item() : nullptr;
			if (weapon != nullptr && weapon->CurrPlace() != eItemPlaceRuck && FlowTest.Wait < 120)
				return;
			const bool moved = weapon != nullptr && weapon->m_pInventory == &SessionActor->inventory() && weapon->object().H_Parent() == SessionActor && weapon->CurrPlace() == eItemPlaceRuck;
			fail(moved, "real double-click moves the owned weapon to the ruck without a duplicate take");
			{
				CLevelSlotGuard guard(this, SessionLevel, false);
				static_cast<CUIGameCustom*>(SessionGameUI)->HideShownDialogs();
				const int key = get_action_dik(kACTIVE_JOBS);
				SessionLevel->IR_OnKeyboardPress(key);
				SessionLevel->IR_OnKeyboardRelease(key);
			}
			ViewerFlowTestsDetail::Advance(FlowTest, 8);
			return;
		}
		case 8:
		{
			CUIGameCustom* gameUI = static_cast<CUIGameCustom*>(SessionGameUI);
			if (gameUI->PdaMenu() == nullptr || !gameUI->PdaMenu()->IsShown())
				return;
			bool cursorVisible = false;
			{
				CLevelSlotGuard guard(this, SessionLevel, false);
				cursorVisible = GetUICursor().IsVisible();
			}
			if (!cursorVisible || SDL_GetWindowRelativeMouseMode(g_AppInfo.Window))
			{
				if (FlowTest.Wait > 120)
				{
					fail(false, "PDA shows the game cursor during Simulate");
					Console->Execute("level_viewer off");
					ViewerFlowTestsDetail::Advance(FlowTest, 12);
				}
				return;
			}
			fail(true, "PDA shows the game cursor during Simulate");
			CUITabControl* tabs = gameUI->PdaMenu()->GetTabControl();
			if (tabs == nullptr || tabs->GetTabsCount() < 2)
			{
				fail(false, "the PDA exposes a second tab for the mouse test");
				Console->Execute("level_viewer off");
				ViewerFlowTestsDetail::Advance(FlowTest, 12);
				return;
			}
			FlowTest.PreviousTab = tabs->GetActiveId();
			CUIWindow* tab = tabs->GetButtonByIndex((tabs->GetActiveIndex() + 1) % tabs->GetTabsCount());
			if (tab == nullptr)
			{
				fail(false, "the second PDA tab is available");
				Console->Execute("level_viewer off");
				ViewerFlowTestsDetail::Advance(FlowTest, 12);
				return;
			}
			tab->GetAbsoluteRect(FlowTest.ClickBounds);
			const Fvector2 client = { (FlowTest.ClickBounds.x1 + FlowTest.ClickBounds.x2) * 0.5f, (FlowTest.ClickBounds.y1 + FlowTest.ClickBounds.y2) * 0.5f };
			FlowTest.ClickPosition = ViewerViewport::ClientToViewport(client, ViewerState.ViewportBounds);
			ViewerUiTestsDetail::QueuePointer(Lifecycle.Ui, FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, false);
			ViewerFlowTestsDetail::Advance(FlowTest, 9);
			return;
		}
		case 9:
			ViewerFlowTestsDetail::QueueButton(FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, true, SDL_BUTTON_LEFT);
			ViewerFlowTestsDetail::Advance(FlowTest, 10);
			return;
		case 10:
			if (ImGui::GetIO().MouseDown[0] && FlowTest.Wait < 4)
				return;
			ViewerFlowTestsDetail::QueueButton(FlowTest.ClickPosition.x, FlowTest.ClickPosition.y, false, SDL_BUTTON_LEFT);
			ViewerFlowTestsDetail::Advance(FlowTest, 11);
			return;
		case 11:
			fail(static_cast<CUIGameCustom*>(SessionGameUI)->PdaMenu()->IsShown() && static_cast<CUIGameCustom*>(SessionGameUI)->PdaMenu()->GetTabControl()->GetActiveId() != FlowTest.PreviousTab, "real SDL click changes the PDA tab");
			{
				CLevelSlotGuard guard(this, SessionLevel, false);
				static_cast<CUIGameCustom*>(SessionGameUI)->HideShownDialogs();
			}
			FlowTest.RenderFrame = Device.dwFrame;
			ViewerFlowTestsDetail::Advance(FlowTest, 20);
			return;
		case 20:
		{
			const bool resumed = Mode() != nullptr && Mode()->IsSimulating() && WindowState.SimulationCursorOwned && SDL_GetWindowRelativeMouseMode(g_AppInfo.Window) && pInput->ExclusiveInputReceiver() == &ExclusiveInput;
			if (!resumed && FlowTest.Wait < 120)
				return;
			fail(resumed, "closing game UI restores Simulate input and hides the pointer");
			FlowTest.ReleasedTarget = Renderer.SceneTargetView();
			Console->Execute("level_viewer off");
			FlowTest.RenderFrame = Device.dwFrame;
			ViewerFlowTestsDetail::Advance(FlowTest, 12);
			return;
		}
		case 12:
			if (State() != EViewerSessionState::Idle || Device.dwFrame < FlowTest.RenderFrame + 30)
				return;
			fail(MainMenu()->IsActive() && Render != nullptr && Render->get_scene_color() != nullptr && GRHI->GetRenderTargetView(0) != FlowTest.ReleasedTarget, "closing the viewer restores primary renderer ownership");
			fail(ViewerFlowTestsDetail::PrimaryMetricsUnchanged(FlowTest), "viewer teardown preserves the primary menu dimensions and UI scale");
			fail(ViewerFlowTestsDetail::MenuCoverage() && CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->SwapChainRTV, ViewerFlowTestsDetail::MenuShotName(false)), "primary menu renders after viewer teardown");
			FlowTest.RenderFrame = Device.dwFrame;
			ViewerFlowTestsDetail::Advance(FlowTest, 13);
			return;
		case 13:
			if (Device.dwFrame < FlowTest.RenderFrame + 30)
				return;
			fail(ViewerFlowTestsDetail::MenuCoverage() && CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->SwapChainRTV, ViewerFlowTestsDetail::MenuShotName(true)), "primary menu continues rendering on later frames");
			finish(true);
			return;
		default:
			return;
		}
	}
}
#endif
