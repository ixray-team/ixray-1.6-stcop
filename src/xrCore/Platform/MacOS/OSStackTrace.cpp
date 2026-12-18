#include "stdafx.h"

#include "../OSStackTrace.h"

#include <chrono>
#include <thread>

#if __has_include(<execinfo.h>)
#	include <execinfo.h>
#	define IXR_HAS_BACKTRACE 1
#endif

#include <mach-o/dyld.h>
#include <mach-o/loader.h>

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

}

void Platform::EnumerateModules(void (*Visit)(const ModuleRange& Module, void* User), void* User)
{
	VisitContext Context = { Visit, User };
	const u32 Count = _dyld_image_count();
	for (u32 Image = 0; Image < Count; Image++)
	{
		const mach_header_64* Header = reinterpret_cast<const mach_header_64*>(_dyld_get_image_header(Image));
		if (Header == nullptr)
		{
			continue;
		}

		u64 TextAddress = 0;
		u64 EndAddress = 0;
		const load_command* Command = reinterpret_cast<const load_command*>(Header + 1);
		for (u32 Index = 0; Index < Header->ncmds; Index++)
		{
			if (Command->cmd == LC_SEGMENT_64)
			{
				const segment_command_64* Segment = reinterpret_cast<const segment_command_64*>(Command);
				if (strcmp(Segment->segname, "__TEXT") == 0)
				{
					TextAddress = Segment->vmaddr;
				}
				if (strcmp(Segment->segname, "__PAGEZERO") != 0)
				{
					EndAddress = std::max<u64>(EndAddress, Segment->vmaddr + Segment->vmsize);
				}
			}
			Command = reinterpret_cast<const load_command*>(reinterpret_cast<const u8*>(Command) + Command->cmdsize);
		}

		ModuleRange Range;
		Range.Base = u64(reinterpret_cast<uintptr_t>(Header));
		// The header is mapped at __TEXT; the image spans from there to the end of its last segment.
		Range.Size = EndAddress > TextAddress ? EndAddress - TextAddress : 0;
		CopyPath(Range.Path, sizeof(Range.Path), _dyld_get_image_name(Image));
		Context.Visit(Range, Context.User);
	}
}
