#include "stdafx.h"
#include "../OSCrash.h"

// No crash handler on this platform yet: fatal signals keep the default action.

void Platform::WalkStack([[maybe_unused]] StackFrameVisitor Visitor, [[maybe_unused]] void* Context)
{
#if USE_CXX_STACKTRACE
	WalkCxxStack(Visitor, Context);
#endif
}

void Platform::InstallCrashHandler()
{
}

void Platform::InstallThreadCrashHandler()
{
}

void Platform::GetSystemErrorText(long, char* Out, size_t OutSize)
{
	if (OutSize != 0)
	{
		*Out = 0;
	}
}

void Platform::GetGraphicsErrorText(long, char* Out, size_t OutSize)
{
	if (OutSize != 0)
	{
		*Out = 0;
	}
}
