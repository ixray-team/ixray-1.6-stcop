#include "stdafx.h"
#include "../OSStackTrace.h"

#include <psapi.h>
#include <intrin.h>
#include <iterator>

u32 Platform::CaptureStackTrace(u64* Frames, u32 MaxFrames, u32 SkipFrames)
{
	constexpr u32 Limit = 62; // RtlCaptureStackBackTrace limit on older systems
	void* Raw[Limit];
	const u32 Count = RtlCaptureStackBackTrace(SkipFrames + 1, std::min(MaxFrames, Limit), Raw, nullptr);
	for (u32 Index = 0; Index < Count; Index++)
	{
		Frames[Index] = u64(reinterpret_cast<uintptr_t>(Raw[Index]));
	}
	return Count;
}

void Platform::EnumerateModules(void (*Visit)(const ModuleRange& Module, void* User), void* User)
{
	// The K32 functions read the loader list without taking the loader lock, so this is safe even when the
	// allocation being recorded happens inside DllMain. A Toolhelp snapshot could deadlock there.
	const HANDLE Process = GetCurrentProcess();
	HMODULE Modules[1024];
	DWORD Needed = 0;
	if (!K32EnumProcessModules(Process, Modules, DWORD(sizeof(Modules)), &Needed))
	{
		return;
	}

	const u32 Count = std::min<u32>(u32(Needed / sizeof(HMODULE)), u32(std::size(Modules)));
	for (u32 Index = 0; Index < Count; Index++)
	{
		MODULEINFO Info = {};
		if (!K32GetModuleInformation(Process, Modules[Index], &Info, DWORD(sizeof(Info))))
		{
			continue;
		}

		ModuleRange Range;
		Range.Base = u64(reinterpret_cast<uintptr_t>(Info.lpBaseOfDll));
		Range.Size = u64(Info.SizeOfImage);
		wchar_t Path[MAX_PATH] = {};
		if (K32GetModuleFileNameExW(Process, Modules[Index], Path, DWORD(std::size(Path))) == 0 ||
			WideCharToMultiByte(CP_UTF8, 0, Path, -1, Range.Path, int(sizeof(Range.Path)), nullptr, nullptr) == 0)
		{
			Range.Path[0] = '\0';
		}
		Visit(Range, User);
	}
}

namespace
{
	// Thread cycle counts (QueryThreadCycleTime) tick at the TSC rate; measured once against QPC.
	double CyclesPerSecond()
	{
		static const double Rate = []()
		{
			const u64 BeginQpc = CPU::QPC();
			const u64 BeginTsc = __rdtsc();
			Sleep(20);
			const u64 EndQpc = CPU::QPC();
			const u64 EndTsc = __rdtsc();
			const double Seconds = double(EndQpc - BeginQpc) / double(CPU::qpc_freq);
			return Seconds > 0 ? double(EndTsc - BeginTsc) / Seconds : 3.0e9;
		}();
		return Rate;
	}
}

bool Platform::IsThreadSamplingSupported()
{
#if defined(_M_X64) || defined(__x86_64__)
	return true;
#else
	return false;
#endif
}

void Platform::WaitMicroseconds(u32 Microseconds)
{
	// A high-resolution waitable timer sleeps well under the 15.6 ms scheduler tick (Windows 10 1803+).
	thread_local HANDLE Timer = CreateWaitableTimerExW(nullptr, nullptr, CREATE_WAITABLE_TIMER_HIGH_RESOLUTION, TIMER_ALL_ACCESS);
	if (Timer == nullptr)
	{
		Sleep(std::max<DWORD>(1, Microseconds / 1000));
		return;
	}
	LARGE_INTEGER Due = {};
	Due.QuadPart = -LONGLONG(Microseconds) * 10; // relative, 100 ns units
	if (SetWaitableTimer(Timer, &Due, 0, nullptr, nullptr, FALSE))
	{
		::WaitForSingleObject(Timer, INFINITE);
	}
}

Platform::ThreadSampler::~ThreadSampler()
{
	Close();
}

bool Platform::ThreadSampler::Open(u64 ThreadId)
{
	Close();
	Handle = OpenThread(THREAD_SUSPEND_RESUME | THREAD_GET_CONTEXT | THREAD_QUERY_LIMITED_INFORMATION, FALSE, DWORD(ThreadId));
	OsThreadId = ThreadId;
	LastCycles = 0;
	LastTime = 0;
	return Handle != nullptr;
}

void Platform::ThreadSampler::Close()
{
	if (Handle != nullptr)
	{
		CloseHandle(Handle);
		Handle = nullptr;
	}
}

u32 Platform::ThreadSampler::Sample(u64* Frames, u32 MaxFrames, bool& Idle)
{
	Idle = false;
#if defined(_M_X64) || defined(__x86_64__)
	if (Handle == nullptr || MaxFrames == 0)
	{
		return 0;
	}

	// A thread that ran for less than a quarter of the time since its last sample mostly waited: no sample.
	// A fixed cycle threshold let threads that wake up briefly (worker pools, timers) through.
	ULONG64 Cycles = 0;
	const u64 Now = CPU::QPC();
	if (QueryThreadCycleTime(Handle, &Cycles))
	{
		const u64 Delta = Cycles - LastCycles;
		const bool First = LastCycles == 0;
		const double Elapsed = LastTime != 0 ? double(Now - LastTime) / double(CPU::qpc_freq) : 0.0;
		LastCycles = Cycles;
		LastTime = Now;
		if (First || double(Delta) < Elapsed * CyclesPerSecond() * 0.25)
		{
			Idle = true;
			return 0;
		}
	}

	if (SuspendThread(Handle) == DWORD(-1))
	{
		return 0;
	}

	// Between suspend and resume: no allocation and no locks the suspended thread might hold.
	// RtlLookupFunctionEntry only reads the image's unwind tables (and the dynamic function table list).
	u32 Count = 0;
	CONTEXT Context = {};
	Context.ContextFlags = CONTEXT_CONTROL | CONTEXT_INTEGER;
	if (GetThreadContext(Handle, &Context))
	{
		while (Count < MaxFrames && Context.Rip != 0)
		{
			Frames[Count++] = Context.Rip;
			DWORD64 ImageBase = 0;
			PRUNTIME_FUNCTION Function = RtlLookupFunctionEntry(Context.Rip, &ImageBase, nullptr);
			if (Function == nullptr)
			{
				// A leaf function has no unwind data and its return address is on top of the stack.
				// Further down, no unwind data means code we cannot walk (JIT code): stop there.
				if (Count > 1 || Context.Rsp == 0)
				{
					break;
				}
				Context.Rip = *reinterpret_cast<const DWORD64*>(Context.Rsp);
				Context.Rsp += 8;
				continue;
			}

			PVOID HandlerData = nullptr;
			DWORD64 EstablisherFrame = 0;
			RtlVirtualUnwind(UNW_FLAG_NHANDLER, ImageBase, Context.Rip, Function, &Context, &HandlerData, &EstablisherFrame, nullptr);
		}
	}

	ResumeThread(Handle);
	return Count;
#else
	(void)Frames;
	(void)MaxFrames;
	return 0;
#endif
}
