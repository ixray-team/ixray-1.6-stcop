#pragma once

namespace Platform
{
	inline void SyncWindowFocus(SDL_Window* Window)
	{
		if (SDL_GetKeyboardFocus() == Window)
		{
			return;
		}

		// Windows can grant focus before SDL sees the window in the foreground.
		// Repeat the focus notification only for our own active game window.
		const auto Handle = static_cast<HWND>(SDL_GetPointerProperty(SDL_GetWindowProperties(Window), SDL_PROP_WINDOW_WIN32_HWND_POINTER, nullptr));
		if (Handle && GetForegroundWindow() == Handle && GetFocus() == Handle && !IsIconic(Handle))
		{
			SetFocus(nullptr);
			if (GetForegroundWindow() == Handle)
			{
				SetFocus(Handle);
			}
		}
	}
}
