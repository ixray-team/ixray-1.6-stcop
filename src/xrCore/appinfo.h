#pragma once
#include <atomic>

class XRCORE_API CAppInfo
{
public:
	SDL_Window* Window = nullptr;
#ifdef IXR_WINDOWS
	bool IsLaunchedViaWineOrProton = false;
#endif

	std::atomic_size_t MainThreadId{0};
	ThreadID SecondaryThread = NULL;
 

public:
	bool IsSecondaryThread() const noexcept;
	bool IsPrimaryThread() const noexcept;
};

extern XRCORE_API CAppInfo g_AppInfo;
