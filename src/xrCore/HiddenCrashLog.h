#pragma once

// Logs engine failures that exception handlers hide from player: access violations and C++ exceptions swallowed
// by catch (...). Enabled by -log_hidden_crashes and by -autotest.
namespace HiddenCrashLog
{
	// Call once the log is ready.
	XRCORE_API void Start();
	// Writes the remaining records and repeat counts.
	XRCORE_API void Stop();
	// From the unhandled exception filter: leaves the log and the symbol engine to the crash report.
	void Abandon();
}

#ifndef IXR_WINDOWS
inline void HiddenCrashLog::Start() {}
inline void HiddenCrashLog::Stop() {}
inline void HiddenCrashLog::Abandon() {}
#endif
