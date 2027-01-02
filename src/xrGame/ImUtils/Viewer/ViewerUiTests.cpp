#include "StdAfx.h"
#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "ViewerEditors.h"
#include "../../../xrEngine/ImGuiManager.h"
#include <imgui_internal.h>
#include "../../../xrCore/Kernel/appinfo.h"

namespace ImUtils::Viewer
{
namespace ViewerUiTestsDetail
{
void QueuePointer(SViewerUiProbeState& probe, float x, float y, bool pressed)
{
	const ImVec2 mouse = ImGui::GetIO().MousePos;
	const Fvector2 previous = probe.QueuedPointerValid ? probe.QueuedPointer : Fvector2().set(mouse.x, mouse.y);
	SDL_Event event = {};
	event.type = SDL_EVENT_MOUSE_MOTION;
	event.motion.windowID = SDL_GetWindowID(g_AppInfo.Window);
	event.motion.which = 0;
	event.motion.x = x;
	event.motion.y = y;
	event.motion.xrel = x - previous.x;
	event.motion.yrel = y - previous.y;
	event.motion.state = pressed ? SDL_BUTTON_LMASK : 0;
	if (SDL_PushEvent(&event))
	{
		probe.QueuedPointer.set(x, y);
		probe.QueuedPointerValid = true;
	}
}

void QueueButton(float x, float y, bool pressed)
{
	SDL_Event event = {};
	event.type = pressed ? SDL_EVENT_MOUSE_BUTTON_DOWN : SDL_EVENT_MOUSE_BUTTON_UP;
	event.button.windowID = SDL_GetWindowID(g_AppInfo.Window);
	event.button.button = SDL_BUTTON_LEFT;
	event.button.down = pressed;
	event.button.clicks = 1;
	event.button.x = x;
	event.button.y = y;
	SDL_PushEvent(&event);
}
void QueueKey(SDL_Scancode key, bool down)
{
	SDL_Event event = {};
	event.type = down ? SDL_EVENT_KEY_DOWN : SDL_EVENT_KEY_UP;
	event.key.windowID = SDL_GetWindowID(g_AppInfo.Window);
	event.key.scancode = key;
	event.key.key = SDL_GetKeyFromScancode(key, SDL_KMOD_NONE, false);
	event.key.down = down;
	if (down)
	{
		switch (key)
		{
		case SDL_SCANCODE_LALT: event.key.mod = SDL_KMOD_LALT; break;
		case SDL_SCANCODE_RALT: event.key.mod = SDL_KMOD_RALT; break;
		case SDL_SCANCODE_LCTRL: event.key.mod = SDL_KMOD_LCTRL; break;
		case SDL_SCANCODE_RCTRL: event.key.mod = SDL_KMOD_RCTRL; break;
		case SDL_SCANCODE_LSHIFT: event.key.mod = SDL_KMOD_LSHIFT; break;
		case SDL_SCANCODE_RSHIFT: event.key.mod = SDL_KMOD_RSHIFT; break;
		default: break;
		}
	}
	SDL_PushEvent(&event);
}
} // namespace ViewerUiTestsDetail

void CViewerSession::UiProbeStart(const char* control, const char* windowName, const char* parentControl)
{
	if (Lifecycle.Active && !TopBarTest.Active && parentControl == nullptr && Lifecycle.Ui.FollowUpControl[0] == 0)
	{
		if (xr_strcmp(control, "Spawn actor") == 0 || xr_strcmp(control, "Spawn stalker") == 0 || xr_strcmp(control, "Reset rotation") == 0 ||
			xr_strcmp(control, "Restore original material") == 0 || xr_strcmp(control, "Apply") == 0 || xr_strcmp(control, "Undo") == 0 || xr_strcmp(control, "Redo") == 0 || xr_strcmp(control, "Clear texture") == 0)
			parentControl = "Actions";
		else if (xr_strcmp(control, "Save scene") == 0)
			parentControl = "File";
		else if (xr_strcmp(control, "Stop") == 0 || xr_strcmp(control, "Play") == 0)
			control = "Simulate";
	}
	const bool ExplicitWindow = windowName != nullptr;
	const bool topBarAction = parentControl != nullptr || Lifecycle.Ui.FollowUpControl[0] != 0 || (Lifecycle.Active && !TopBarTest.Active && xr_strcmp(control, "Simulate") == 0);
	if (windowName == nullptr && !topBarAction)
	{
		if (WindowState.SettingsOpen && !ImGui::IsPopupOpen("", ImGuiPopupFlags_AnyPopupId))
			windowName = "Viewer settings";
		else if (WindowState.SaveSceneDialogOpen)
			windowName = "Save scene";
		else if (WindowState.ShowScenePicker)
			windowName = "Saved scenes";
	}
	if (topBarAction)
	{
		WindowState.SettingsRequested = false;
		WindowState.SettingsOpen = false;
	}
	if (ImGui::GetCurrentContext() != nullptr && ImGui::GetIO().MouseDown[0])
		ViewerUiTestsDetail::QueueButton(ImGui::GetIO().MousePos.x, ImGui::GetIO().MousePos.y, false);
	string_path previousWindow = {};
	xr_strcpy(previousWindow, Lifecycle.Ui.Window);
	if (windowName == nullptr && ImGui::GetCurrentContext() != nullptr && ImGui::GetCurrentContext()->NavWindow != nullptr)
		windowName = ImGui::GetCurrentContext()->NavWindow->Name;
	const Fvector2 originalPointer = Lifecycle.Ui.OriginalPointer;
	const bool pointerCaptured = Lifecycle.Ui.PointerCaptured;
	Lifecycle.Ui = {};
	Lifecycle.Ui.OriginalPointer = originalPointer;
	Lifecycle.Ui.PointerCaptured = pointerCaptured;
	if (!Lifecycle.Ui.PointerCaptured)
	{
		SDL_GetGlobalMouseState(&Lifecycle.Ui.OriginalPointer.x, &Lifecycle.Ui.OriginalPointer.y);
		Lifecycle.Ui.PointerCaptured = true;
	}
	Lifecycle.Ui.TopBarAction = topBarAction;
	if (parentControl != nullptr)
	{
		xr_strcpy(Lifecycle.Ui.FollowUpControl, control);
		control = parentControl;
	}
	Lifecycle.Ui.ExplicitWindow = ExplicitWindow;
	Lifecycle.Ui.Active = true;
	Lifecycle.Ui.Editor = Lifecycle.ExpectedEditor;
	Lifecycle.RestoreCapture |= !GImGUIManager->IsCapturingInputs();
	xr_strcpy(Lifecycle.Ui.Control, control);
	xr_strcpy(Lifecycle.Ui.Window, windowName != nullptr ? windowName : previousWindow);
	Lifecycle.Ui.WindowSeen = Lifecycle.Ui.Window[0] != 0 && ImGui::FindWindowByName(Lifecycle.Ui.Window) != nullptr;
}

void CViewerSession::UiProbeHover(const char* control)
{
	if (control == nullptr)
	{
		Lifecycle.Ui.Active = false;
		ViewerUiTestsDetail::QueuePointer(Lifecycle.Ui, 0.f, 0.f, false);
		return;
	}
	UiProbeStart(control);
	Lifecycle.Ui.HoverOnly = true;
}

void CViewerSession::UiProbeObserve(const char* control, bool activated)
{
	SViewerUiProbeState& probe = Lifecycle.Ui;
	const bool ScenePicker = WindowState.ShowScenePicker && (xr_strcmp(probe.Control, "Open selected scene") == 0 || xr_strcmp(probe.Control, "New scene") == 0 || xr_strcmp(probe.Control, "Cancel") == 0);
	if ((!Lifecycle.Active && !TopBarTest.Active && !InputIsolationTest.Active && !SpawnPolicyTest.Active && !FlowTest.Active) || !probe.Active || probe.Activated || (!ScenePicker && probe.Editor != ActivePreset().EditorKind) || xr_strcmp(probe.Control, control) != 0)
	{
		return;
	}
	if (activated)
	{
		probe.Activated = true;
		return;
	}
	const ImVec2 minimum = ImGui::GetItemRectMin();
	const ImVec2 maximum = ImGui::GetItemRectMax();
	const bool visible = ImGui::IsItemVisible();
	const ImGuiWindow* window = ImGui::GetCurrentWindow();
	const bool partiallyVisibleCombo = 0 == xr_strcmp(control, "Weather cycle");
	const ImRect ItemRect(minimum, maximum);
	const bool FullyVisible = window->ClipRect.Contains(ItemRect);
	if (!visible || (!FullyVisible && !window->ClipRect.Overlaps(ItemRect)))
	{
		if (Lifecycle.CheckWait % 120 == 0)
		{
			Msg("! [editor-checks] '%s' clipped: visible=%d rect=[%.1f %.1f %.1f %.1f] clip=[%.1f %.1f %.1f %.1f] window='%s' pos=[%.1f %.1f] size=[%.1f %.1f] item=%u status=0x%x",
				control,
				visible,
				minimum.x,
				minimum.y,
				maximum.x,
				maximum.y,
				window->ClipRect.Min.x,
				window->ClipRect.Min.y,
				window->ClipRect.Max.x,
				window->ClipRect.Max.y,
				window->Name,
				window->Pos.x,
				window->Pos.y,
				window->Size.x,
				window->Size.y,
				ImGui::GetItemID(),
				ImGui::GetCurrentContext()->LastItemData.StatusFlags);
		}
		probe.RectangleSeen = false;
		probe.Pressed = false;
		if (ImGui::GetItemID() != 0)
		{
			ImGui::SetFocusID(ImGui::GetItemID(), ImGui::GetCurrentWindow());
		}
		ImGui::SetScrollHereY(0.5f);
		return;
	}
	if (probe.HoverOnly && !window->ClipRect.Contains(ImRect(minimum, maximum)))
	{
		ImGui::SetScrollHereY(0.5f);
	}
	ImRect VisibleRect = ItemRect;
	VisibleRect.ClipWith(window->ClipRect);
	const ImVec2 VisibleCenter = VisibleRect.GetCenter();
	probe.Center = { VisibleCenter.x, VisibleCenter.y };
	if (probe.HoverOnly || (partiallyVisibleCombo && !FullyVisible))
	{
		probe.Center.x = clampr(probe.Center.x, window->ClipRect.Min.x + 4.f, window->ClipRect.Max.x - 4.f);
		probe.Center.y = clampr(probe.Center.y, window->ClipRect.Min.y + 4.f, window->ClipRect.Max.y - 4.f);
	}
	probe.Hovered = ImGui::IsItemHovered();
	probe.RectangleSeen = true;
	probe.WindowSeen = ImGui::GetCurrentContext()->CurrentWindow != nullptr;
	if (!probe.ExplicitWindow)
	{
		xr_strcpy(probe.Window, ImGui::GetCurrentWindow()->Name);
	}
	ImGui::SetWindowFocus();
	if (!probe.HoverOnly)
	{
		ImGui::BringWindowToDisplayFront(ImGui::GetCurrentWindow());
	}
	if (probe.Pressed && !ImGui::IsItemHovered())
	{
		if (Lifecycle.CheckWait % 60 == 0)
		{
			const ImGuiIO& input = ImGui::GetIO();
			const ImGuiContext& context = *ImGui::GetCurrentContext();
			Msg("! [editor-checks] '%s' not hovered: mouse=[%.1f %.1f] down=%d rect=[%.1f %.1f %.1f %.1f] item=%d current=%s hovered=%s flags=0x%x pos=[%.1f %.1f] dock=%d", probe.Control, input.MousePos.x, input.MousePos.y, input.MouseDown[0], minimum.x, minimum.y, maximum.x, maximum.y, ImGui::IsItemHovered(), context.CurrentWindow != nullptr ? context.CurrentWindow->Name : "<none>", context.HoveredWindow != nullptr ? context.HoveredWindow->Name : "<none>", context.CurrentWindow != nullptr ? context.CurrentWindow->Flags : 0, context.CurrentWindow != nullptr ? context.CurrentWindow->Pos.x : 0.f, context.CurrentWindow != nullptr ? context.CurrentWindow->Pos.y : 0.f, context.CurrentWindow != nullptr && context.CurrentWindow->DockNode != nullptr);
			Msg("! [editor-checks] item-id=%u hovered-id=%u active-id=%u item-flags=0x%x status=0x%x nav=%d/%d relaxed=%d content=%d popup=%d", ImGui::GetItemID(), ImGui::GetHoveredID(), context.ActiveId, context.LastItemData.ItemFlags, context.LastItemData.StatusFlags, context.NavCursorVisible, context.NavHighlightItemUnderNav, ImGui::IsItemHovered(ImGuiHoveredFlags_AllowWhenDisabled | ImGuiHoveredFlags_AllowWhenBlockedByActiveItem | ImGuiHoveredFlags_AllowWhenBlockedByPopup), ImGui::IsWindowContentHoverable(ImGui::GetCurrentWindow(), ImGuiHoveredFlags_None), context.OpenPopupStack.Size);
			Msg("! [editor-checks] mouse-owned=%d config=0x%x moving=%s hidden=%d/%d skip=%d capture=%d hovered-viewport=%u", input.MouseDownOwned[0], input.ConfigFlags, context.MovingWindow != nullptr ? context.MovingWindow->Name : "<none>", context.CurrentWindow->Hidden, context.CurrentWindow->Active, context.CurrentWindow->SkipItems, input.WantCaptureMouse, input.MouseHoveredViewport);
		}
		probe.Pressed = false;
	}
}

void ObserveActiveViewerUiProbe(const char* control, bool activated)
{
	if (ViewerSessionDetail::Manager == nullptr)
	{
		return;
	}
	for (CViewerSession& session : ViewerSessionDetail::Manager->Sessions)
	{
		session.UiProbeObserve(control, activated);
	}
}

void CViewerSession::UiProbeTick()
{
	SViewerUiProbeState& probe = Lifecycle.Ui;
	if (!probe.Active && probe.PointerCaptured)
	{
		SDL_WarpMouseGlobal(probe.OriginalPointer.x, probe.OriginalPointer.y);
		probe.PointerCaptured = false;
	}
	if (probe.Active)
	{
		GImGUIManager->SetCaptureInputs(true);
	}
	else if (Lifecycle.RestoreCapture)
	{
		GImGUIManager->SetCaptureInputs(false);
		Lifecycle.RestoreCapture = false;
	}
	if (probe.Active && probe.Activated && probe.FollowUpControl[0] != 0)
	{
		const xr_string followUp = probe.FollowUpControl;
		UiProbeStart(followUp.c_str());
		return;
	}
	if (probe.Active && probe.HoverOnly && probe.Activated)
	{
		ViewerUiTestsDetail::QueuePointer(probe, probe.Center.x, probe.Center.y, false);
		return;
	}
	if (!probe.Active || probe.Activated || ImGui::GetCurrentContext() == nullptr)
		return;
	if (!probe.FocusIssued)
	{
		if (probe.Window[0] != 0)
		{
			ImGui::SetWindowFocus(probe.Window);
		}
		else
		{
			ImGui::SetNextWindowFocus();
		}
		probe.FocusIssued = true;
	}
	if (!probe.RectangleSeen)
	{
		const u32 wait = TopBarTest.Active ? TopBarTest.Wait : Lifecycle.CheckWait;
		if (wait == 10 || wait % 120 == 0)
		{
			Msg("! [editor-checks] control '%s' has no rectangle: editor=%u active-editor=%u capture=%d gui=%d windows=%d", probe.Control, u32(probe.Editor), u32(ActivePreset().EditorKind), GImGUIManager->IsCapturingInputs(), GImGUIManager->IsGUIRendering(), ImGui::GetCurrentContext()->Windows.Size);
		}
		return;
	}
	if (probe.HoverOnly)
	{
		ViewerUiTestsDetail::QueuePointer(probe, probe.Center.x, probe.Center.y, false);
		const ImVec2 mouse = ImGui::GetIO().MousePos;
		if (std::abs(mouse.x - probe.Center.x) < 1.f && std::abs(mouse.y - probe.Center.y) < 1.f && probe.Hovered)
		{
			probe.Activated = true;
		}
		return;
	}
	if (0 == xr_strcmp(probe.Control, "Viewport orbit"))
	{
		constexpr float DragPixels = 30.f / CViewerOgfEditor::RotationDegreesPerPixel;
		const ImGuiIO& input = ImGui::GetIO();
		switch (probe.GestureStage)
		{
			case 0:
				ViewerUiTestsDetail::QueuePointer(probe, probe.Center.x, probe.Center.y, false);
				if (std::abs(input.MousePos.x - probe.Center.x) < 1.f && std::abs(input.MousePos.y - probe.Center.y) < 1.f)
				{
					probe.GestureStage = 1;
				}
				return;
			case 1:
				ViewerUiTestsDetail::QueuePointer(probe, probe.Center.x, probe.Center.y, false);
				ViewerUiTestsDetail::QueueButton(probe.Center.x, probe.Center.y, true);
				probe.GestureStage = 2;
				probe.GestureFrame = ImGui::GetFrameCount();
				return;
			case 2:
				if (!input.MouseDown[0] || ImGui::GetFrameCount() <= probe.GestureFrame)
				{
					return;
				}
				ViewerUiTestsDetail::QueuePointer(probe, probe.Center.x + DragPixels, probe.Center.y, true);
				probe.GestureStage = 3;
				probe.GestureFrame = ImGui::GetFrameCount();
				return;
			case 3:
				if (ImGui::GetFrameCount() <= probe.GestureFrame || input.MousePos.x < probe.Center.x + DragPixels - 1.f)
				{
					return;
				}
				ViewerUiTestsDetail::QueueButton(probe.Center.x + DragPixels, probe.Center.y, false);
				probe.GestureStage = 4;
				return;
			default:
				return;
		}
	}
	ViewerUiTestsDetail::QueuePointer(probe, probe.Center.x, probe.Center.y, probe.Pressed);
	if (!probe.Pressed && !probe.Hovered)
		return;
	if (!probe.Pressed && ImGui::GetIO().MouseDown[0])
	{
		ViewerUiTestsDetail::QueuePointer(probe, probe.Center.x, probe.Center.y, false);
		ViewerUiTestsDetail::QueueButton(probe.Center.x, probe.Center.y, false);
		return;
	}
	if (!probe.Pressed)
	{
		Msg("* [editor-checks] clicking '%s' at %.1f, %.1f", probe.Control, probe.Center.x, probe.Center.y);
		ViewerUiTestsDetail::QueueButton(probe.Center.x, probe.Center.y, true);
		probe.Pressed = true;
	}
	else
	{
		ViewerUiTestsDetail::QueueButton(probe.Center.x, probe.Center.y, false);
		probe.Pressed = false;
	}
}
} // namespace ImUtils::Viewer
#endif
