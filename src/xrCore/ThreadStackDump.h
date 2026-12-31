#pragma once

XRCORE_API void StartThreadStackListener(const char* Folder);
XRCORE_API void StopThreadStackListener();

#if defined(IXRAY_UNIT_TEST)
XRCORE_API bool ValidateThreadStackListenerForTest();
#endif
