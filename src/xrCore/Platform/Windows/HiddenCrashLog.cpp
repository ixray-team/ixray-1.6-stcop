#include "stdafx.h"
#include "../../HiddenCrashLog.h"
#include "../../StackTrace/StackTrace.h"

namespace HiddenCrashLog
{
constexpr u32 MaxRecords = 256;
constexpr u16 MaxFrames = 48;
constexpr u16 HashedFrames = 10;
constexpr u32 RepeatReportMs = 60000;
// A fatal failure reaches the unhandled exception filter within this time, and the crash report covers it.
constexpr u32 FatalCrashDelayMs = 1000;
constexpr u32 AbandonTimeoutMs = 3000;
constexpr DWORD CppExceptionCode = 0xE06D7363;

struct Record
{
	u64 Hash;
	DWORD64 Frames[MaxFrames];
	ULONG_PTR AccessType;
	ULONG_PTR AccessAddress;
	DWORD Code;
	DWORD ThreadId;
	std::atomic<u32> Hits;
	u32 ReportedHits;
	u16 FrameCount;
	bool UIAutomation;
};

static Record Records[MaxRecords];
static std::atomic<u32> RecordCount = 0;
static std::atomic_flag RecordLock = ATOMIC_FLAG_INIT;
static std::atomic_bool Active = false;
static std::atomic_bool Abandoned = false;
static HANDLE RecordEvent = nullptr;
static HANDLE StopEvent = nullptr;
static HANDLE Worker = nullptr;
static DWORD WorkerId = 0;
static void* Handler = nullptr;
static thread_local bool InsideHandler = false;

static const char* DescribeFailure(DWORD Code)
{
	switch (Code)
	{
	case EXCEPTION_ACCESS_VIOLATION: return "access violation";
	case EXCEPTION_IN_PAGE_ERROR: return "page read error";
	case EXCEPTION_DATATYPE_MISALIGNMENT: return "misaligned data access";
	case EXCEPTION_ILLEGAL_INSTRUCTION: return "illegal instruction";
	case EXCEPTION_PRIV_INSTRUCTION: return "privileged instruction";
	case EXCEPTION_INT_DIVIDE_BY_ZERO: return "integer division by zero";
	case EXCEPTION_INT_OVERFLOW: return "integer overflow";
	case CppExceptionCode: return "C++ exception";
	// LuaJIT errors, thread names, and debugger messages are part of normal work.
	default: return nullptr;
	}
}

// The stack may be damaged by the same failure.
static u16 CaptureFramesProtected(const CONTEXT* Context, DWORD64* Frames)
{
	__try
	{
		return StackTrace::CaptureRawFrames(Context, Frames, MaxFrames);
	}
	__except (EXCEPTION_EXECUTE_HANDLER)
	{
		u16 Count = 0;
		while (Count < MaxFrames && Frames[Count] != 0)
		{
			++Count;
		}
		return Count;
	}
}

// The heap or a lock may be broken or held by the failed code: no allocations, logging, or symbols here.
static LONG CALLBACK CaptureFailure(EXCEPTION_POINTERS* Info)
{
	const EXCEPTION_RECORD& Exception = *Info->ExceptionRecord;
	if (InsideHandler || !Active.load(std::memory_order_acquire) || DescribeFailure(Exception.ExceptionCode) == nullptr
		|| ::GetCurrentThreadId() == WorkerId)
	{
		return EXCEPTION_CONTINUE_SEARCH;
	}

	const DWORD LastError = ::GetLastError();
	InsideHandler = true;

	DWORD64 Frames[MaxFrames] = {};
	const u16 FrameCount = CaptureFramesProtected(Info->ContextRecord, Frames);
	u64 Hash = Exception.ExceptionCode;
	// Keep system-only throws separate from calls with matching prefixes and engine callers.
	const u16 HashLimit = Exception.ExceptionCode == CppExceptionCode ? FrameCount : HashedFrames;
	for (u16 Index = 0; Index < FrameCount && Index < HashLimit; ++Index)
	{
		Hash = (Hash ^ Frames[Index]) * 1099511628211ull;
	}

	while (RecordLock.test_and_set(std::memory_order_acquire))
	{
		YieldProcessor();
	}

	const u32 Count = RecordCount.load(std::memory_order_relaxed);
	u32 Index = 0;
	while (Index < Count && Records[Index].Hash != Hash)
	{
		++Index;
	}

	const bool IsNew = Index == Count && Count < MaxRecords;
	if (IsNew)
	{
		Record& Target = Records[Index];
		Target.Hash = Hash;
		std::memcpy(Target.Frames, Frames, FrameCount * sizeof(DWORD64));
		Target.FrameCount = FrameCount;
		Target.Code = Exception.ExceptionCode;
		Target.ThreadId = ::GetCurrentThreadId();
		const bool HasAddress = Exception.ExceptionCode == EXCEPTION_ACCESS_VIOLATION && Exception.NumberParameters >= 2;
		Target.AccessType = HasAddress ? Exception.ExceptionInformation[0] : 0;
		Target.AccessAddress = HasAddress ? Exception.ExceptionInformation[1] : 0;
		Target.Hits = 1;
		Target.ReportedHits = 1;
		RecordCount.store(Count + 1, std::memory_order_release);
	}
	else if (Index < Count)
	{
		++Records[Index].Hits;
	}
	RecordLock.clear(std::memory_order_release);

	if (IsNew)
	{
		::SetEvent(RecordEvent);
	}

	InsideHandler = false;
	::SetLastError(LastError);
	return EXCEPTION_CONTINUE_SEARCH;
}

static void WriteFrame(const char* Line, void*)
{
	if (!Abandoned.load(std::memory_order_acquire))
	{
		Msg("!   %s", Line);
	}
}

// Resolve modules on the logging worker, never inside the exception handler.
static HMODULE FrameModule(DWORD64 Address)
{
	MEMORY_BASIC_INFORMATION Info = {};
	if (::VirtualQuery(reinterpret_cast<LPCVOID>(Address), &Info, sizeof(Info)) == 0 || Info.Type != MEM_IMAGE)
	{
		return nullptr;
	}
	return static_cast<HMODULE>(Info.AllocationBase);
}

static bool IsUIAutomationThrow(const Record& Source)
{
	const u16 Count = Source.FrameCount;
	if (Source.Code != CppExceptionCode || Count < 5 || Count == MaxFrames || Core.ParamsData.test(ECoreParams::log_hidden_crashes))
	{
		return false;
	}

	// Only classify complete UI Automation worker stacks. Keep mixed or unknown stacks in full.
	const HMODULE Automation = ::GetModuleHandleW(L"UIAutomationCore.dll");
	const HMODULE Runtime = ::GetModuleHandleW(L"ucrtbase.dll");
	const HMODULE Native = ::GetModuleHandleW(L"ntdll.dll");
	const HMODULE Kernel = ::GetModuleHandleW(L"kernel32.dll");
	const HMODULE Base = ::GetModuleHandleW(L"KernelBase.dll");
	const auto* Frames = Source.Frames;
	if (!Automation || !Runtime || !Native || !Kernel || !Base
		|| FrameModule(Frames[0]) != Base || FrameModule(Frames[1]) != Runtime
		|| FrameModule(Frames[2]) != Automation || FrameModule(Frames[Count - 3]) != Automation
		|| FrameModule(Frames[Count - 2]) != Kernel || FrameModule(Frames[Count - 1]) != Native)
	{
		return false;
	}

	for (u16 Index = 3; Index < Count - 3; ++Index)
	{
		const HMODULE Module = FrameModule(Frames[Index]);
		if (Module != Automation && Module != Runtime && Module != Native)
		{
			return false;
		}
	}
	return true;
}

static void WriteRecord(u32 Index)
{
	Record& Source = Records[Index];
	Source.UIAutomation = IsUIAutomationThrow(Source);
	if (Source.UIAutomation)
	{
		return;
	}

	if (Source.Code == EXCEPTION_ACCESS_VIOLATION)
	{
		const char* Access = Source.AccessType == 0 ? "reading" : Source.AccessType == 1 ? "writing" : "executing";
		Msg("! Hidden failure #%u: %s, %s 0x%llx, thread %lu", Index, DescribeFailure(Source.Code), Access,
			static_cast<unsigned long long>(Source.AccessAddress), Source.ThreadId);
	}
	else
	{
		Msg("! Hidden failure #%u: %s, thread %lu", Index, DescribeFailure(Source.Code), Source.ThreadId);
	}
	StackTrace::WalkCapturedFrames(Source.Frames, Source.FrameCount, WriteFrame, nullptr);
}

static void WriteRepeats(u32 Count, bool Stopping)
{
	u32 AutomationHits = 0;
	for (u32 Index = 0; Index < Count; ++Index)
	{
		Record& Source = Records[Index];
		const u32 Hits = Source.Hits.load(std::memory_order_relaxed);
		if (Source.UIAutomation)
		{
			AutomationHits += Hits;
			continue;
		}
		if (Hits != Source.ReportedHits)
		{
			Source.ReportedHits = Hits;
			Msg("! Hidden failure #%u: happened %u times", Index, Hits);
		}
	}
	if (Stopping && AutomationHits != 0)
	{
		Msg("* UIAutomationCore worker: %u first-chance C++ exceptions (use -log_hidden_crashes for stacks)", AutomationHits);
	}
}

static DWORD WINAPI WorkerMain(void*)
{
	Platform::SetThreadName("Hidden crash log");
	const HANDLE Events[] = { StopEvent, RecordEvent };
	u32 Written = 0;
	bool Stopping = false;
	while (!Stopping)
	{
		const DWORD Reason = ::WaitForMultipleObjects(2, Events, FALSE, RepeatReportMs);
		Stopping = Reason == WAIT_OBJECT_0;
		if (Reason == WAIT_OBJECT_0 + 1)
		{
			Stopping = ::WaitForSingleObject(StopEvent, FatalCrashDelayMs) == WAIT_OBJECT_0;
		}

		while (!Abandoned.load(std::memory_order_acquire) && Written < RecordCount.load(std::memory_order_acquire))
		{
			WriteRecord(Written++);
		}

		if (!Abandoned.load(std::memory_order_acquire) && (Stopping || Reason == WAIT_TIMEOUT))
		{
			WriteRepeats(Written, Stopping);
		}
	}
	return 0;
}

void Start()
{
	const bool Requested = Core.ParamsData.test(ECoreParams::log_hidden_crashes) || Core.ParamsData.test(ECoreParams::autotest);
	if (!Requested || Worker != nullptr)
	{
		return;
	}

	RecordEvent = ::CreateEventA(nullptr, FALSE, FALSE, nullptr);
	StopEvent = ::CreateEventA(nullptr, TRUE, FALSE, nullptr);
	if (RecordEvent != nullptr && StopEvent != nullptr)
	{
		Worker = ::CreateThread(nullptr, 0, WorkerMain, nullptr, 0, &WorkerId);
	}
	if (Worker == nullptr)
	{
		Msg("! Hidden crash log is unavailable, error %lu", ::GetLastError());
		return;
	}

	Active.store(true, std::memory_order_release);
	// Last in the list: earlier handlers resolve faults they cause on purpose, such as AddressSanitizer shadow memory.
	Handler = ::AddVectoredExceptionHandler(0, CaptureFailure);
	Msg("* Hidden crash log is enabled");
}

void Stop()
{
	if (Worker == nullptr)
	{
		return;
	}

	Active.store(false, std::memory_order_release);
	::RemoveVectoredExceptionHandler(Handler);
	::SetEvent(StopEvent);
	::WaitForSingleObject(Worker, INFINITE);
	::CloseHandle(Worker);
	::CloseHandle(StopEvent);
	::CloseHandle(RecordEvent);
	Worker = nullptr;
}

void Abandon()
{
	if (Worker == nullptr || ::GetCurrentThreadId() == WorkerId)
	{
		return;
	}

	Active.store(false, std::memory_order_release);
	Abandoned.store(true, std::memory_order_release);
	::SetEvent(StopEvent);
	::WaitForSingleObject(Worker, AbandonTimeoutMs);
}
}
