#include "stdafx.h"
#include "LockMonitor.h"

#include <thread>

#ifdef IXRAY_TRACE
#include "Trace/TraceRecorder.h"
#endif

namespace
{
	constexpr u32 MaxWaits = 256;
	constexpr u32 MaxNames = 512;
	constexpr u32 MaxChain = 16;

	struct WaitSlot
	{
		std::atomic<u64> Thread;
		std::atomic<const void*> Lock;
		std::atomic<const std::atomic<u64>*> Owner;
		std::atomic<u64> Since;
		std::atomic<u32> Reported; // 1: long wait logged, 2: deadlock logged
	};

	struct NameSlot
	{
		std::atomic<u64> Thread;
		char Name[48];
	};

	// Zero-initialised static storage: usable before and after the memory manager.
	WaitSlot g_Waits[MaxWaits];
	NameSlot g_Names[MaxNames];

	std::thread g_Watchdog;
	std::atomic<bool> g_Running = false;
	thread_local u64 t_Thread = 0;
	thread_local u64 t_PendingBegin = 0;
	thread_local u64 t_PendingEnd = 0;

	const char* ThreadName(u64 Thread)
	{
		for (NameSlot& Slot : g_Names)
		{
			const u64 Owner = Slot.Thread.load(std::memory_order_acquire);
			if (Owner == Thread)
			{
				return Slot.Name;
			}
			if (Owner == 0)
			{
				break;
			}
		}
		return "unnamed thread";
	}

	WaitSlot* FindWait(u64 Thread)
	{
		for (WaitSlot& Slot : g_Waits)
		{
			if (Slot.Thread.load(std::memory_order_acquire) == Thread)
			{
				return &Slot;
			}
		}
		return nullptr;
	}

	void Report(const char* Text)
	{
		Msg("%s", Text);
#ifdef IXRAY_TRACE
		g_TraceRecorder.Message(Text);
#endif
	}

	void Check()
	{
		const u64 Now = CPU::QPC();
		for (WaitSlot& Start : g_Waits)
		{
			const u64 First = Start.Thread.load(std::memory_order_acquire);
			if (First == 0 || Start.Reported.load(std::memory_order_relaxed) == 2)
			{
				continue;
			}
			const u64 Since = Start.Since.load(std::memory_order_relaxed);
			const double Seconds = double(Now - Since) / double(CPU::qpc_freq);
			if (Since == 0 || Seconds < 1.0)
			{
				continue;
			}

			// Follow: thread waits for a lock, the lock's owner waits for another lock, ...
			u64 Threads[MaxChain];
			const void* Locks[MaxChain];
			u32 Count = 0;
			bool Cycle = false;
			WaitSlot* Slot = &Start;
			while (Slot != nullptr && Count < MaxChain)
			{
				const std::atomic<u64>* OwnerField = Slot->Owner.load(std::memory_order_relaxed);
				Threads[Count] = Slot->Thread.load(std::memory_order_relaxed);
				Locks[Count] = Slot->Lock.load(std::memory_order_relaxed);
				Count++;
				const u64 Owner = OwnerField != nullptr ? OwnerField->load(std::memory_order_relaxed) : 0;
				if (Owner == 0)
				{
					break;
				}
				if (Owner == First)
				{
					Cycle = true;
					break;
				}
				Slot = FindWait(Owner);
			}

			string1024 Text;
			if (Cycle)
			{
				xr_sprintf(Text, "! DEADLOCK: %u threads wait for each other's locks", Count);
				Report(Text);
				for (u32 Index = 0; Index < Count; Index++)
				{
					const u64 Holder = Threads[(Index + 1) % Count];
					xr_sprintf(Text, "!   %s [%llu] waits for lock %p held by %s [%llu]", ThreadName(Threads[Index]), (unsigned long long)Threads[Index], Locks[Index],
						ThreadName(Holder), (unsigned long long)Holder);
					Report(Text);
					if (WaitSlot* Member = FindWait(Threads[Index]))
					{
						Member->Reported.store(2, std::memory_order_relaxed);
					}
				}
			}
			else if (Seconds >= 10.0 && Start.Reported.load(std::memory_order_relaxed) == 0)
			{
				const std::atomic<u64>* OwnerField = Start.Owner.load(std::memory_order_relaxed);
				const u64 Owner = OwnerField != nullptr ? OwnerField->load(std::memory_order_relaxed) : 0;
				xr_sprintf(Text, "! Lock wait %.0f s: %s [%llu] waits for lock %p held by %s", Seconds, ThreadName(First), (unsigned long long)First,
					Start.Lock.load(std::memory_order_relaxed), Owner != 0 ? ThreadName(Owner) : "readers or an unknown thread");
				Report(Text);
				Start.Reported.store(1, std::memory_order_relaxed);
			}
		}
	}
}

bool LockMonitor::TakePendingWait(u64& Begin, u64& End)
{
	if (t_PendingEnd == 0)
	{
		return false;
	}
	Begin = t_PendingBegin;
	End = t_PendingEnd;
	t_PendingBegin = 0;
	t_PendingEnd = 0;
	return true;
}

u64 LockMonitor::CurrentThread()
{
	if (t_Thread == 0)
	{
		t_Thread = u64(SDL_GetCurrentThreadID());
	}
	return t_Thread;
}

LockMonitor::WaitToken LockMonitor::BeginWait(const void* Lock, const std::atomic<u64>* OwnerField)
{
	const u64 Thread = CurrentThread();
	const u64 Begin = CPU::QPC();
	for (u32 Index = 0; Index < MaxWaits; Index++)
	{
		u64 Expected = 0;
		WaitSlot& Slot = g_Waits[Index];
		if (Slot.Thread.load(std::memory_order_relaxed) == 0 && Slot.Thread.compare_exchange_strong(Expected, Thread, std::memory_order_acquire))
		{
			Slot.Lock.store(Lock, std::memory_order_relaxed);
			Slot.Owner.store(OwnerField, std::memory_order_relaxed);
			Slot.Reported.store(0, std::memory_order_relaxed);
			Slot.Since.store(Begin, std::memory_order_release);
			return { Index, Begin };
		}
	}
	return { MaxWaits, Begin }; // table full: this wait is not watched
}

void LockMonitor::EndWait(const WaitToken& Token)
{
	if (Token.Slot < MaxWaits)
	{
		WaitSlot& Slot = g_Waits[Token.Slot];
		Slot.Since.store(0, std::memory_order_relaxed);
		Slot.Thread.store(0, std::memory_order_release);
	}

	// A wait of 50 us or more is kept for the trace and written by the next scope event of this thread:
	// writing it here could re-enter the recorder while it holds one of its own locks.
	const u64 End = CPU::QPC();
	if ((End - Token.Begin) * 20000 >= CPU::qpc_freq && End - Token.Begin > t_PendingEnd - t_PendingBegin)
	{
		t_PendingBegin = Token.Begin;
		t_PendingEnd = End;
	}
}

void LockMonitor::NameThread(const char* Name)
{
	if (Name == nullptr)
	{
		return;
	}
	const u64 Thread = CurrentThread();
	for (NameSlot& Slot : g_Names)
	{
		u64 Expected = 0;
		if (Slot.Thread.load(std::memory_order_acquire) == Thread)
		{
			return;
		}
		if (Slot.Thread.compare_exchange_strong(Expected, ~0ull, std::memory_order_acq_rel))
		{
			xr_strcpy(Slot.Name, Name);
			Slot.Thread.store(Thread, std::memory_order_release);
			return;
		}
	}
}

void LockMonitor::Start()
{
	if (g_Running.exchange(true))
	{
		return;
	}
	g_Watchdog = std::thread([]()
	{
		Platform::SetThreadName("Lock Monitor");
		while (g_Running.load(std::memory_order_relaxed))
		{
			std::this_thread::sleep_for(std::chrono::milliseconds(500));
			Check();
		}
	});
}

void LockMonitor::Stop()
{
	if (g_Running.exchange(false) && g_Watchdog.joinable())
	{
		g_Watchdog.join();
	}
}
