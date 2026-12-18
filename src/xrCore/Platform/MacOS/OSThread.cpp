#include "stdafx.h"
#include "../../Kernel/LockMonitor.h"

u32 Platform::GetCoresCount()
{
	return sysconf(_SC_NPROCESSORS_ONLN);;
}

ThreadID Platform::GetCurrentThread()
{
	return (ThreadID)pthread_self();
}

size_t Platform::GetThreadId(ThreadID ID)
{
    return (size_t)ID;
}

void Platform::SetThreadName(const char* name)
{
	LockMonitor::NameThread(name);
    pthread_setname_np(name);
}

long Platform::AtomicCompareExchange(long* ptr, long expected, long desired)
{
    long old = expected;
    __atomic_compare_exchange_n
    (
        ptr,
        &old,
        desired,
        false,
        __ATOMIC_SEQ_CST,
        __ATOMIC_SEQ_CST
    );

    return old;
}

unsigned int Platform::AtomicCompareExchangeU32(unsigned int* ptr, unsigned int expected, unsigned int desired)
{
    u32 old = expected;
    __atomic_compare_exchange_n
    (
        ptr,
        &old,
        desired,
        false,
        __ATOMIC_SEQ_CST,
        __ATOMIC_SEQ_CST
    );

    return old;
}