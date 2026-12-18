#include "stdafx.h"

#include "../OSStackTrace.h"

#include <chrono>
#include <thread>

#if __has_include(<execinfo.h>)
#	include <execinfo.h>
#	define IXR_HAS_BACKTRACE 1
#endif

#include <link.h>

// CPU sampling of other threads is not implemented here yet (it needs a signal handler per thread).
bool Platform::IsThreadSamplingSupported()
{
	return false;
}

void Platform::WaitMicroseconds(u32 Microseconds)
{
	std::this_thread::sleep_for(std::chrono::microseconds(Microseconds));
}

Platform::ThreadSampler::~ThreadSampler()
{
	Close();
}

bool Platform::ThreadSampler::Open(u64)
{
	return false;
}

void Platform::ThreadSampler::Close()
{
	Handle = nullptr;
}

u32 Platform::ThreadSampler::Sample(u64*, u32, bool& Idle)
{
	Idle = false;
	return 0;
}

u32 Platform::CaptureStackTrace(u64* Frames, u32 MaxFrames, u32 SkipFrames)
{
#ifdef IXR_HAS_BACKTRACE
	constexpr u32 Limit = 64;
	void* Raw[Limit];
	const int Count = backtrace(Raw, int(std::min(MaxFrames + SkipFrames + 1, Limit)));
	u32 Written = 0;
	for (int Index = int(SkipFrames) + 1; Index < Count && Written < MaxFrames; Index++)
	{
		Frames[Written++] = u64(reinterpret_cast<uintptr_t>(Raw[Index]));
	}
	return Written;
#else
	return 0;
#endif
}

namespace
{
	struct VisitContext
	{
		void (*Visit)(const Platform::ModuleRange&, void*);
		void* User;
	};

	void CopyPath(char* Target, size_t TargetSize, const char* Source)
	{
		size_t Length = 0;
		while (Source != nullptr && Length + 1 < TargetSize && Source[Length] != '\0')
		{
			Target[Length] = Source[Length];
			Length++;
		}
		Target[Length] = '\0';
	}

	int VisitHeader(dl_phdr_info* Info, size_t, void* Data)
	{
		const VisitContext& Context = *static_cast<VisitContext*>(Data);
		u64 Low = ~0ull;
		u64 High = 0;
		for (int Index = 0; Index < Info->dlpi_phnum; Index++)
		{
			const auto& Segment = Info->dlpi_phdr[Index];
			if (Segment.p_type == PT_LOAD)
			{
				Low = std::min<u64>(Low, Info->dlpi_addr + Segment.p_vaddr);
				High = std::max<u64>(High, Info->dlpi_addr + Segment.p_vaddr + Segment.p_memsz);
			}
		}

		if (High > Low)
		{
			Platform::ModuleRange Range;
			// The viewer resolves an address as (address - Base) relative to the file, so Base is the load bias.
			Range.Base = Info->dlpi_addr;
			Range.Size = High - Info->dlpi_addr;
			CopyPath(Range.Path, sizeof(Range.Path), Info->dlpi_name != nullptr && Info->dlpi_name[0] != '\0' ? Info->dlpi_name : "/proc/self/exe");
			Context.Visit(Range, Context.User);
		}
		return 0;
	}
}

void Platform::EnumerateModules(void (*Visit)(const ModuleRange& Module, void* User), void* User)
{
	VisitContext Context = { Visit, User };
	dl_iterate_phdr(VisitHeader, &Context);
}
