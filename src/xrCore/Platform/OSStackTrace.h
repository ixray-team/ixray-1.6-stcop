#pragma once

// Call stacks of the current thread and the modules they point into, for the memory profiler.
namespace Platform
{
	struct ModuleRange
	{
		u64 Base = 0;
		u64 Size = 0;
		char Path[512] = {};
	};

	// Return addresses of the calling thread, innermost first, after skipping SkipFrames of the caller's own frames.
	XRCORE_API u32 CaptureStackTrace(u64* Frames, u32 MaxFrames, u32 SkipFrames);

	// Calls Visit for every executable module loaded in the process. Does not allocate from the engine heap.
	XRCORE_API void EnumerateModules(void (*Visit)(const ModuleRange& Module, void* User), void* User);

	// CPU sampling: true where ThreadSampler can read the stacks of other threads (Windows x64 for now).
	XRCORE_API bool IsThreadSamplingSupported();

	// Sleeps about Microseconds with sub-millisecond precision where the system allows it.
	XRCORE_API void WaitMicroseconds(u32 Microseconds);

	// Reads the call stack of another thread of this process. Sample suspends the thread only while it copies
	// the stack; nothing between suspend and resume allocates or takes engine locks.
	class XRCORE_API ThreadSampler
	{
	public:
		ThreadSampler() = default;
		~ThreadSampler();
		ThreadSampler(const ThreadSampler&) = delete;
		ThreadSampler& operator=(const ThreadSampler&) = delete;

		bool Open(u64 OsThreadId);
		void Close();
		bool IsOpen() const
		{
			return Handle != nullptr;
		}
		u64 ThreadId() const
		{
			return OsThreadId;
		}

		// Return addresses, innermost first. 0 when the thread ran less than a quarter of the time since the last call (Idle is
		// then true) or when its stack could not be read.
		u32 Sample(u64* Frames, u32 MaxFrames, bool& Idle);

	private:
		void* Handle = nullptr;
		u64 OsThreadId = 0;
		u64 LastCycles = 0;
		u64 LastTime = 0;
	};
}
