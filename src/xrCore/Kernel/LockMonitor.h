#pragma once

#include <atomic>

// Deadlock detection for xrCriticalSection and xrSRWLock. Every lock remembers its exclusive owner; a thread
// that has to wait registers which lock it waits for. A watchdog thread follows "waits for a lock held by"
// links every half second: a chain that returns to its first thread is a deadlock and is logged once with
// the threads and locks involved; a single wait longer than 10 s is logged as a warning. With the CPU trace
// channel on, contended waits of 50 us or more are also recorded as "Lock wait" scopes.
namespace LockMonitor
{
	struct WaitToken
	{
		u32 Slot;
		u64 Begin;
	};

	XRCORE_API u64 CurrentThread();
	// Called only after a failed try-lock. OwnerField is the lock's owner, re-read by the watchdog.
	XRCORE_API WaitToken BeginWait(const void* Lock, const std::atomic<u64>* OwnerField);
	XRCORE_API void EndWait(const WaitToken& Token);
	// The longest contended wait of this thread since the last call (QPC ticks), for the trace.
	bool TakePendingWait(u64& Begin, u64& End);
	// Thread name for reports; the first name of a thread is kept.
	XRCORE_API void NameThread(const char* Name);

	void Start();
	void Stop();
}
