#include "stdafx.h"
#include "LockMonitor.h"

xrCriticalSection::xrCriticalSection()
{
#ifdef IXR_WINDOWS
	InitializeCriticalSection(&pmutex);
#elifdef IXR_LINUX
	pthread_mutexattr_t attr;
	pthread_mutexattr_init(&attr);
	pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
	pthread_mutex_init(&pmutex, &attr);
	pthread_mutexattr_destroy(&attr); 
#endif
}

xrCriticalSection::~xrCriticalSection()
{
#ifdef IXR_WINDOWS
	DeleteCriticalSection(&pmutex);
#elifdef IXR_LINUX
	pthread_mutex_destroy(&pmutex);
#endif
}

void xrCriticalSection::Enter()
{
	// Uncontended: one try, no bookkeeping beyond the owner. Contended: the wait is registered so the
	// lock monitor can see who waits for whom.
	if (!TryEnter())
	{
		const LockMonitor::WaitToken Token = LockMonitor::BeginWait(this, &Owner);
#ifdef IXR_WINDOWS
		EnterCriticalSection(&pmutex);
#elifdef IXR_LINUX
		pthread_mutex_lock(&pmutex);
#else
		pmutex.lock();
#endif
		LockMonitor::EndWait(Token);
		Depth++;
		Owner.store(LockMonitor::CurrentThread(), std::memory_order_relaxed);
	}
}

void xrCriticalSection::Leave()
{
	if (--Depth == 0)
	{
		Owner.store(0, std::memory_order_relaxed);
	}
#ifdef IXR_WINDOWS
	LeaveCriticalSection(&pmutex);
#elifdef IXR_LINUX
	pthread_mutex_unlock(&pmutex);
#else
    pmutex.unlock();
#endif
}

bool xrCriticalSection::TryEnter()
{
#ifdef IXR_WINDOWS
	const bool Entered = TryEnterCriticalSection(&pmutex) != 0;
#elifdef IXR_LINUX
	const bool Entered = pthread_mutex_trylock(&pmutex) == 0;
#else
	const bool Entered = pmutex.try_lock();
#endif
	if (Entered)
	{
		Depth++;
		Owner.store(LockMonitor::CurrentThread(), std::memory_order_relaxed);
	}
	return Entered;
}

xrCriticalSectionGuard::xrCriticalSectionGuard(xrCriticalSection* in_critical_section)
	: critical_section(in_critical_section)
{
	if (critical_section != nullptr)
		critical_section->Enter();
}

xrCriticalSectionGuard::xrCriticalSectionGuard(xrCriticalSection& in_critical_section)
	: critical_section(&in_critical_section)
{
	critical_section->Enter();
}

xrCriticalSectionGuard::~xrCriticalSectionGuard()
{
	if (critical_section != nullptr)
		critical_section->Leave();
}

xrSRWLock::xrSRWLock()
{
#ifdef IXR_WINDOWS
    InitializeSRWLock(&smutex);
#elifdef IXR_LINUX
	pthread_rwlock_init(&smutex, nullptr);
#endif
}

#ifdef IXR_LINUX
xrSRWLock::~xrSRWLock()
{
	pthread_rwlock_destroy(&smutex);
}
#else
xrSRWLock::~xrSRWLock() = default;
#endif

void xrSRWLock::AcquireExclusive()
{
	if (TryAcquireExclusive())
	{
		return;
	}
	const LockMonitor::WaitToken Token = LockMonitor::BeginWait(this, &Owner);
#ifdef IXR_WINDOWS
    AcquireSRWLockExclusive(&smutex);
#elifdef IXR_LINUX
	pthread_rwlock_wrlock(&smutex);
#else
    smutex.lock();
#endif
	LockMonitor::EndWait(Token);
	Owner.store(LockMonitor::CurrentThread(), std::memory_order_relaxed);
}

void xrSRWLock::ReleaseExclusive()
{
	Owner.store(0, std::memory_order_relaxed);
#ifdef IXR_WINDOWS
    ReleaseSRWLockExclusive(&smutex);
#elifdef IXR_LINUX
	pthread_rwlock_unlock(&smutex);
#else
    smutex.unlock();
#endif
}

void xrSRWLock::AcquireShared()
{
	if (TryAcquireShared())
	{
		return;
	}
	const LockMonitor::WaitToken Token = LockMonitor::BeginWait(this, &Owner);
#ifdef IXR_WINDOWS
    AcquireSRWLockShared(&smutex);
#elifdef IXR_LINUX
	pthread_rwlock_rdlock(&smutex);
#else
    smutex.lock_shared();
#endif
	LockMonitor::EndWait(Token);
}

void xrSRWLock::ReleaseShared()
{
#ifdef IXR_WINDOWS
    ReleaseSRWLockShared(&smutex);
#elifdef IXR_LINUX
	pthread_rwlock_unlock(&smutex);
#else
    smutex.unlock_shared();
#endif
}

bool xrSRWLock::TryAcquireExclusive()
{
#ifdef IXR_WINDOWS
	const bool Acquired = TryAcquireSRWLockExclusive(&smutex) != 0;
#elifdef IXR_LINUX
	const bool Acquired = pthread_rwlock_trywrlock(&smutex) == 0;
#else
	const bool Acquired = smutex.try_lock();
#endif
	if (Acquired)
	{
		Owner.store(LockMonitor::CurrentThread(), std::memory_order_relaxed);
	}
	return Acquired;
}

bool xrSRWLock::TryAcquireShared()
{
#ifdef IXR_WINDOWS
	return TryAcquireSRWLockShared(&smutex) ? true : false;
#elifdef IXR_LINUX
	return (pthread_rwlock_tryrdlock(&smutex) == 0) ? true : false;
#else
	return smutex.try_lock_shared() ? true : false;
#endif
}


xrSRWLockGuard::xrSRWLockGuard(xrSRWLock* lock, bool shared)
    : lock(lock), shared(shared)
{
    if (shared)
        lock->AcquireShared();
    else
        lock->AcquireExclusive();
}

xrSRWLockGuard::xrSRWLockGuard(xrSRWLock& lock, bool shared)
    : lock(&lock), shared(shared)
{
    if (shared)
        lock.AcquireShared();
    else
        lock.AcquireExclusive();
}

xrSRWLockGuard::~xrSRWLockGuard()
{
    if (shared)
        lock->ReleaseShared();
    else
        lock->ReleaseExclusive();
}