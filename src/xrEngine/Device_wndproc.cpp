#include "stdafx.h"
#include "xr_input.h"
#include "GamepadService.h"
#include "imgui_impl_sdl3.h"
#include "XR_IOConsole.h"
#include "IInputReceiver.h"
#include "string_table.h"
#include "IGame_Persistent.h"

Fvector2 fingerInitialPos;
#define DEADZONE_SIZE 0.2f

void CRenderDevice::ReadWindowState()
{
	SDL_GetWindowSizeInPixels(g_AppInfo.Window, &Window.PixelWidth, &Window.PixelHeight);
	Window.DisplayId = SDL_GetDisplayForWindow(g_AppInfo.Window);

	const float Scale = SDL_GetWindowDisplayScale(g_AppInfo.Window);
	Window.DisplayScale = Scale > 0.0f ? Scale : 1.0f;

	const SDL_WindowFlags Flags = SDL_GetWindowFlags(g_AppInfo.Window);
	Window.IsMinimized = (Flags & SDL_WINDOW_MINIMIZED) != 0;
	Window.IsFocused = (Flags & SDL_WINDOW_INPUT_FOCUS) != 0;
	Window.IsOccluded = (Flags & SDL_WINDOW_OCCLUDED) != 0;
	Window.IsFullscreen = (Flags & SDL_WINDOW_FULLSCREEN) != 0;
	Window.IsMaximized = (Flags & SDL_WINDOW_MAXIMIZED) != 0;
}

bool CRenderDevice::on_event	(SDL_Event& Event)
{
	PROF_EVENT("CRenderDevice::on_event");

#ifdef IXR_WINDOWS
	ImGui_ImplSDL3_ProcessEvent(&Event);
#endif

	// this is needed because default event handler that goes after if (SDL_GetWindowID(g_AppInfo.Window) != Event.window.windowID) is not reachable
	switch (Event.type)
	{
		case SDL_EVENT_GAMEPAD_REMOVED:
		{
			GGamepadService->ResetHID();
			SDL_CloseGamepad(GGamepadService->GamePadDevice);
			GGamepadService->GamePadDevice = nullptr;
			
			break;
		}
		case SDL_EVENT_GAMEPAD_ADDED:
		{
			if (SDL_IsGamepad(Event.jdevice.which))
			{
				GGamepadService->GamePadDevice = SDL_OpenGamepad(Event.jdevice.which);
				GGamepadService->FindHIDDevice();
				if (SDL_GamepadHasSensor(GGamepadService->GamePadDevice, SDL_SENSOR_GYRO))
				{
					SDL_SetGamepadSensorEnabled(GGamepadService->GamePadDevice, SDL_SENSOR_GYRO, true);
				}

				pInput->SelectGamepadPrefix();
				if (g_pStringTable)
				{
					g_pStringTable->ReparseKeyBindings();
				}

				if (pInput->receive_gamepad_addedorremoved)
				{
					pInput->receive_gamepad_addedorremoved((Event.jdevice.which), true);
				}
			}
			break;
		}
		case SDL_EVENT_GAMEPAD_BUTTON_DOWN:
		{
			pInput->GamepadButtonUpdate(Event.gbutton.button, true);
			// DualSense microphone LED toggle
			if (GGamepadService->Type == EGamepadType::DualSense && 
				Event.gbutton.button == SDL_GAMEPAD_BUTTON_MISC1)
			{
				GGamepadService->SetMicrophoneLED(!GGamepadService->GetMicrophoneLED());
			}
			pInput->SetControllerMode(true);
			break;
		}
		case SDL_EVENT_GAMEPAD_BUTTON_UP:
		{
			pInput->GamepadButtonUpdate(Event.gbutton.button, false);
			break;
		}
		case SDL_EVENT_GAMEPAD_AXIS_MOTION:
		{
			float Value = std::clamp((float)Event.gaxis.value / 32767.0f, -1.0f, 1.0f);

			if ((Value > 0 && Value < DEADZONE_SIZE) || (Value < 0 && Value > -DEADZONE_SIZE))
				Value = 0;

			float ValueReal = 0.0f;
			if (!fis_zero(Value))
			{
				ValueReal = (Value > 0.f ? Value - 0.2f : Value + 0.2f) / 0.8f;
			}
			bool zeroVal = Value == 0.0f;
			if (Event.gaxis.axis < 2)
			{
				bool isX = Event.gaxis.axis == 0;
				pInput->LeftAxisUpdate(isX, ValueReal);
			}
			else if (Event.gaxis.axis < 4)
			{
				bool isX = Event.gaxis.axis == 2;
				pInput->RightAxisUpdate(isX, ValueReal);
			}
			else
			{
				bool isX = Event.gaxis.axis == 4;
				int dik = DIK_RTRIGGER;
				if (isX)
				{
					dik = DIK_LTRIGGER;
				}
				bool triggerPressed = Value >= 0.75f;
				pInput->GamepadButtonUpdate(dik, triggerPressed);
				// L2 & R2 Triggers
				pInput->AdaptiveTriggerUpdate(isX, ValueReal);
			}
			if (!zeroVal)
			{
				pInput->SetControllerMode(true);
			}
			break;
		}
		case SDL_EVENT_GAMEPAD_SENSOR_UPDATE:
		{
			if (GGamepadService != nullptr)
			{
				GGamepadService->GyroscopeUpdate();
			}
			break;
		}
		case SDL_EVENT_GAMEPAD_TOUCHPAD_DOWN:
		{
			if (Event.gtouchpad.finger == 0)
			{
				fingerInitialPos.set(Event.gtouchpad.x, Event.gtouchpad.y);
			}
			GGamepadService->TouchpadFingersCount++;
			break;
		}
		case SDL_EVENT_GAMEPAD_TOUCHPAD_MOTION:
		{
			if (Event.gtouchpad.finger == 0)
			{
				Fvector2 pos;
				pos.set(Event.gtouchpad.x, Event.gtouchpad.y);
				pos.sub(fingerInitialPos);
				if (pos.magnitude() > 0.1f)
				{
					pInput->SetTouchpadMode(true);
				}
				else
				{
					break;
				}
				pInput->TouchpadUpdate(pos);
			}
			break;
		}
		case SDL_EVENT_GAMEPAD_TOUCHPAD_UP:
		{
			pInput->SetControllerMode(true);
			pInput->SetTouchpadMode(false);
			GGamepadService->TouchpadFingersCount--;
			break;
		}
		case SDL_EVENT_KEYBOARD_ADDED:
		{
			if (pInput->receive_keyboard_addedorremoved)
			{
				pInput->receive_keyboard_addedorremoved((Event.kdevice.which), true);
			}

			break;
		}
		case SDL_EVENT_KEYBOARD_REMOVED:
		{
			if (pInput->receive_keyboard_addedorremoved)
			{
				pInput->receive_keyboard_addedorremoved(0, false);
			}

			break;
		}
		case SDL_EVENT_MOUSE_ADDED:
		{
			if (pInput->receive_mouse_addedorremoved)
			{
				pInput->receive_mouse_addedorremoved((Event.mdevice.which), true);
			}

			break;
		}
		case SDL_EVENT_MOUSE_REMOVED:
		{
			if (pInput->receive_mouse_addedorremoved)
			{
				pInput->receive_mouse_addedorremoved(0, false);
			}

			break;
		}
	}

	// A quit event has no window: its window id is whatever the event queue left there. Window events are the main
	// window's; input also comes from the OS window of the Game window, where the game is played
	const bool IsWindowEvent = Event.type >= SDL_EVENT_WINDOW_FIRST && Event.type <= SDL_EVENT_WINDOW_LAST;
	const bool IsMain = SDL_GetWindowID(g_AppInfo.Window) == Event.window.windowID;
	const bool IsGame = !IsWindowEvent && SDL_GetWindowID(CImGuiManager::Instance().GetGameWindow()) == Event.window.windowID;

	if (Event.type != SDL_EVENT_QUIT && !IsMain && !IsGame)
	{
		return true;
	}

	if (IsWindowEvent)
	{
		ReadWindowState();
	}

	switch (Event.type)
	{
		case SDL_EVENT_WINDOW_MOUSE_ENTER:
		case SDL_EVENT_WINDOW_MOUSE_LEAVE:
		{
#ifdef IXR_WINDOWS
			if (ImGui::GetIO().ConfigFlags & ImGuiConfigFlags_ViewportsEnable)
			{
				break;
			}
#endif
			// Only the system cursor follows the mouse out of the window; the focus decides whether the game is active
			if (Event.type == SDL_EVENT_WINDOW_MOUSE_ENTER && !g_dedicated_server)
			{
				SDL_HideCursor();
			}
			else
			{
				SDL_ShowCursor();
			}
			break;
		}
		case SDL_EVENT_QUIT:
		case SDL_EVENT_WINDOW_CLOSE_REQUESTED:
		{
			g_pEventManager->Event.Signal("KERNEL:disconnect");
			g_pEventManager->Event.Signal("KERNEL:quit");
			return false;
		}
		case SDL_EVENT_KEY_DOWN:
		{
			pInput->KeyboardButtonUpdate(Event.key.scancode, true);

#ifdef DEBUG_DRAW
			if (pInput)
			{
				if (pInput->xrgame_sdk_input_pressed)
				{
					pInput->xrgame_sdk_input_pressed((int)Event.key.scancode);
				}
			}
#endif

			pInput->SetControllerMode(false);
			break;
		}
		case SDL_EVENT_KEY_UP:
		{
			pInput->KeyboardButtonUpdate(Event.key.scancode, false);

#ifdef DEBUG_DRAW
			if (pInput)
			{
				if (pInput->xrgame_sdk_input_released)
				{
					pInput->xrgame_sdk_input_released((int)Event.key.scancode);
				}
			}
#endif

			break;
		}
		case SDL_EVENT_MOUSE_MOTION:
		{
			CImGuiManager::Instance().AddMouseLook(Event.motion.xrel, Event.motion.yrel);
			if (!pInput->GetControllerMode())
			{
				pInput->MouseMotion(Event.motion.xrel, Event.motion.yrel);
			}
			break;
		}
		case SDL_EVENT_MOUSE_WHEEL:
		{
			pInput->MouseScroll(Event.wheel.y);
			pInput->SetControllerMode(false);
			break;
		}
		case SDL_EVENT_MOUSE_BUTTON_DOWN:
		case SDL_EVENT_MOUSE_BUTTON_UP:
		{
			int mouse_button = 0;
			if (Event.button.button == SDL_BUTTON_LEFT) { mouse_button = 0; }
			if (Event.button.button == SDL_BUTTON_RIGHT) { mouse_button = 1; }
			if (Event.button.button == SDL_BUTTON_MIDDLE) { mouse_button = 2; }
			if (Event.button.button == SDL_BUTTON_X1) { mouse_button = 3; }
			if (Event.button.button == SDL_BUTTON_X2) { mouse_button = 4; }

			if (Event.type == SDL_EVENT_MOUSE_BUTTON_DOWN)
			{
				pInput->MousePressed(mouse_button);
				pInput->SetControllerMode(false);
			}
			else
			{
				pInput->MouseReleased(mouse_button);
			}
			break;
		}
	}

	return true;
}
