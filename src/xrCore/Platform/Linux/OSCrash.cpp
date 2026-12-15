#include "stdafx.h"
#include "../OSCrash.h"

#ifdef IXR_ANDROID
#	include <unwind.h>
#else
#	include <execinfo.h>
#endif
#include <dlfcn.h>
#include <cxxabi.h>
#include <signal.h>
#include <unistd.h>

// AddressSanitizer reports crashes itself, so its builds keep its signal handlers.
#if defined(__has_feature)
#	if __has_feature(address_sanitizer)
#		define IXR_ADDRESS_SANITIZER
#	endif
#endif
#if defined(__SANITIZE_ADDRESS__) && !defined(IXR_ADDRESS_SANITIZER)
#	define IXR_ADDRESS_SANITIZER
#endif

namespace
{
constexpr int MaxStackFrames = 128;

#ifdef IXR_ANDROID
// bionic provides backtrace() only from API 33: walk the stack with the unwinder instead.
struct UnwindState
{
	void** Frames;
	int Count;
	int Max;
};

_Unwind_Reason_Code UnwindFrame(_Unwind_Context* Context, void* Arg)
{
	UnwindState* State = static_cast<UnwindState*>(Arg);
	const uintptr_t Address = _Unwind_GetIP(Context);
	if (Address != 0)
	{
		if (State->Count >= State->Max)
		{
			return _URC_END_OF_STACK;
		}
		State->Frames[State->Count++] = reinterpret_cast<void*>(Address);
	}
	return _URC_NO_REASON;
}

int CaptureStack(void** Frames, int Max)
{
	UnwindState State = {Frames, 0, Max};
	_Unwind_Backtrace(UnwindFrame, &State);
	return State.Count;
}
#else
int CaptureStack(void** Frames, int Max)
{
	return backtrace(Frames, Max);
}
#endif

// One line of a stack trace: module+offset and the demangled symbol+offset, if the module exports one.
void FormatStackFrame(void* Address, char* Out, size_t OutSize)
{
	Dl_info Symbol = {};
	if (dladdr(Address, &Symbol) == 0 || Symbol.dli_fname == nullptr)
	{
		snprintf(Out, OutSize, "%p", Address);
		return;
	}

	const char* Module = strrchr(Symbol.dli_fname, '/');
	Module = Module ? Module + 1 : Symbol.dli_fname;
	const size_t ModuleOffset = (const char*)Address - (const char*)Symbol.dli_fbase;

	if (Symbol.dli_sname == nullptr)
	{
		snprintf(Out, OutSize, "%s+0x%zx", Module, ModuleOffset);
		return;
	}

	int Status = -1;
	char* Demangled = abi::__cxa_demangle(Symbol.dli_sname, nullptr, nullptr, &Status);
	const size_t SymbolOffset = (const char*)Address - (const char*)Symbol.dli_saddr;
	snprintf(Out, OutSize, "%s+0x%zx (%s+0x%zx)", Module, ModuleOffset, Status == 0 && Demangled ? Demangled : Symbol.dli_sname, SymbolOffset);
	free(Demangled);
}

#ifndef IXR_ADDRESS_SANITIZER
constexpr int CrashSignals[] = {SIGSEGV, SIGBUS, SIGILL, SIGFPE, SIGABRT};
std::atomic_flag CrashHandlerEntered = ATOMIC_FLAG_INIT;

const char* CrashSignalName(int Signal)
{
	switch (Signal)
	{
		case SIGSEGV:
			return "SIGSEGV (segmentation fault)";
		case SIGBUS:
			return "SIGBUS (bus error)";
		case SIGILL:
			return "SIGILL (illegal instruction)";
		case SIGFPE:
			return "SIGFPE (floating point error)";
		case SIGABRT:
			return "SIGABRT (abort)";
		default:
			return "unknown signal";
	}
}

// The handler runs on its own stack, so a stack overflow is reported too.
void InstallCrashAltStack()
{
	static thread_local bool Installed = false;
	if (Installed)
	{
		return;
	}

	stack_t AltStack = {};
	AltStack.ss_size = std::max<size_t>(size_t(SIGSTKSZ), 128 * 1024);
	AltStack.ss_sp = malloc(AltStack.ss_size); // kept for the life of the thread
	if (AltStack.ss_sp == nullptr)
	{
		return;
	}

	if (sigaltstack(&AltStack, nullptr) == 0)
	{
		Installed = true;
	}
	else
	{
		free(AltStack.ss_sp);
	}
}

// A fatal signal writes the stack into the log, as the unhandled exception filter does on Windows.
void CrashSignalHandler(int Signal, siginfo_t* Info, void*)
{
	if (CrashHandlerEntered.test_and_set())
	{
		// A fault while reporting the first one: end the process with the default action.
		signal(Signal, SIG_DFL);
		raise(Signal);
		return;
	}

	void* Frames[MaxStackFrames];
	const int FrameCount = CaptureStack(Frames, MaxStackFrames);

	// stderr first: it works even when the log is broken.
	char Header[160];
	const int HeaderSize = snprintf(Header, sizeof(Header), "Fatal signal %s, address %p\n", CrashSignalName(Signal), Info ? Info->si_addr : nullptr);
	if (HeaderSize > 0)
	{
		[[maybe_unused]] const ssize_t Written = write(STDERR_FILENO, Header, std::min<size_t>(size_t(HeaderSize), sizeof(Header) - 1));
	}
#ifndef IXR_ANDROID
	backtrace_symbols_fd(Frames, FrameCount, STDERR_FILENO);
#endif

	Msg("\n----------------------------------------------");
	Msg("! Fatal signal %s, address %p", CrashSignalName(Signal), Info ? Info->si_addr : nullptr);
	Msg("stack trace:\n");

	// Frame 0 is this handler.
	for (int i = 1; i < FrameCount; ++i)
	{
		char Frame[1024];
		FormatStackFrame(Frames[i], Frame, sizeof(Frame));
		Msg("%2d: %s", i, Frame);
	}

	Msg("----------------------------------------------\n\n");
	xrLogger::FlushLog();

	signal(Signal, SIG_DFL);
	raise(Signal);
}
#endif // IXR_ADDRESS_SANITIZER
} // namespace

void Platform::WalkStack(StackFrameVisitor Visitor, void* Context)
{
#if USE_CXX_STACKTRACE
	WalkCxxStack(Visitor, Context);
#else
	void* Frames[MaxStackFrames];
	const int FrameCount = CaptureStack(Frames, MaxStackFrames);
	for (int i = 0; i < FrameCount; ++i)
	{
		char Frame[1024];
		FormatStackFrame(Frames[i], Frame, sizeof(Frame));
		Visitor(Frame, Context);
	}
#endif
}

void Platform::InstallCrashHandler()
{
#ifndef IXR_ADDRESS_SANITIZER
	// backtrace() loads libgcc_s on its first call: do it now, not inside the handler.
	void* Frame = nullptr;
	CaptureStack(&Frame, 1);

	InstallCrashAltStack();

	struct sigaction Action = {};
	Action.sa_sigaction = CrashSignalHandler;
	Action.sa_flags = SA_SIGINFO | SA_ONSTACK;
	sigemptyset(&Action.sa_mask);

	for (int Signal : CrashSignals)
	{
		sigaction(Signal, &Action, nullptr);
	}
#endif
}

void Platform::InstallThreadCrashHandler()
{
#ifndef IXR_ADDRESS_SANITIZER
	InstallCrashAltStack();
#endif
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
