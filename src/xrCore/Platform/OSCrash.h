#pragma once

// Fatal error reporting: stack traces and crash handlers. Implemented per platform in <Platform>/OSCrash.cpp.
namespace Platform
{
	// Receives one formatted frame of a stack trace.
	using StackFrameVisitor = void (*)(const char* Frame, void* Context);

	// Walks the calling thread's stack, innermost frame first. Platforms without a stack walker report nothing.
	void WalkStack(StackFrameVisitor Visitor, void* Context);

	// Process-wide handler that writes the stack of a fatal crash into the log.
	void InstallCrashHandler();
	// The part of the crash handler that every thread installs for itself.
	void InstallThreadCrashHandler();

	// Text of an OS error code; empty where the platform has none.
	void GetSystemErrorText(long Code, char* Out, size_t OutSize);
	// Text of a graphics API (HRESULT) error code; empty where the platform has none.
	void GetGraphicsErrorText(long Code, char* Out, size_t OutSize);
}

#if USE_CXX_STACKTRACE
namespace Platform
{
	// Stack walk through std::stacktrace, for platforms whose standard library provides it.
	inline void WalkCxxStack(StackFrameVisitor Visitor, void* Context)
	{
		char Frame[1024];
		for (const std::stacktrace_entry& Entry : std::stacktrace::current())
		{
			const std::string& SourceFile = Entry.source_file();
			if (SourceFile.empty())
			{
				continue;
			}

			// MSVC runtime startup frames.
			if (SourceFile.contains("vctools\\crt\\vcstartup") || SourceFile.contains("VC\\Tools\\MSVC"))
			{
				continue;
			}

			snprintf(Frame, sizeof(Frame), "%s - %s:%u", Entry.description().c_str(), SourceFile.c_str(), unsigned(Entry.source_line()));
			Visitor(Frame, Context);
		}
	}
}
#endif
