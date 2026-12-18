#pragma once
#include <mutex>
#include <shared_mutex>
#include <atomic>

// Desc: Simple wrapper for critical section
class XRCORE_API xrCriticalSection
{
private:
	xrCriticalSection(const xrCriticalSection&) = delete;
	xrCriticalSection& operator=(const xrCriticalSection&) = delete;
#ifdef IXR_WINDOWS
	CRITICAL_SECTION pmutex;
#elif defined(IXR_LINUX)
	pthread_mutex_t pmutex;
#else
    std::recursive_mutex pmutex;
#endif
	// Deadlock detection (see LockMonitor.h): the owning thread and its recursion depth.
	std::atomic<u64> Owner = 0;
	u32 Depth = 0;
public:
    xrCriticalSection	();
    ~xrCriticalSection	();

    void				Enter	();
    void				Leave	();
	bool				TryEnter();
};


class XRCORE_API xrCriticalSectionGuard
{
public:
	xrCriticalSectionGuard(xrCriticalSection*);
	xrCriticalSectionGuard(xrCriticalSection&);
	~xrCriticalSectionGuard();

private:
	xrCriticalSection* critical_section;
};


class XRCORE_API xrSRWLock
{
private:

#ifdef IXR_WINDOWS
    SRWLOCK smutex;
#elif defined(IXR_LINUX)
	pthread_rwlock_t smutex;
#else
    std::shared_mutex smutex;
#endif
	// Deadlock detection: the thread holding the lock exclusively (readers are not tracked).
	std::atomic<u64> Owner = 0;

public:
    xrSRWLock();
    ~xrSRWLock();

    void AcquireExclusive();
    void ReleaseExclusive();

    void AcquireShared();
    void ReleaseShared();

    bool TryAcquireExclusive();
    bool TryAcquireShared();
};
//Write functions guard: lock.AcquireExclusive(); ... lock.ReleaseExclusive();
//Read functions guard: lock.AcquireShared(); ... lock.ReleaseShared();

class XRCORE_API xrSRWLockGuard
{
public:
    xrSRWLockGuard(xrSRWLock& lock, bool shared = false);
    xrSRWLockGuard(xrSRWLock* lock, bool shared = false);
    ~xrSRWLockGuard();

private:
    xrSRWLock* lock;
    bool shared;
};
//Write functions guard: xrSRWLockGuard guard(lock); ...
//Read functions guard: xrSRWLockGuard guard(lock, true); ...