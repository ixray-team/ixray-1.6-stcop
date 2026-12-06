// Based on trumank/libd3dcompiler, Copyright (c) 2026 Truman Kilen, MIT License (see LICENSE).
#include "ThreadEnvironment.h"

#include <asm/prctl.h>
#include <pthread.h>
#include <sys/syscall.h>
#include <unistd.h>

#include <cstdint>

namespace
{
// Leading part of the x64 TEB (NT_TIB and what follows); the rest stays zero
struct Teb
{
	uintptr_t ExceptionList;		// 0x00
	uintptr_t StackBase;			// 0x08
	uintptr_t StackLimit;			// 0x10
	uintptr_t SubSystemTib;			// 0x18
	uintptr_t FiberData;			// 0x20
	uintptr_t ArbitraryUserPointer; // 0x28
	uintptr_t Self;					// 0x30
	uintptr_t EnvironmentPointer;	// 0x38
	uintptr_t ProcessId;			// 0x40
	uintptr_t ThreadId;				// 0x48
	uintptr_t Reserved[22];
};

thread_local Teb CurrentTeb = {};

void Initialize(Teb& Block)
{
	pthread_attr_t Attributes;
	void* StackAddress = nullptr;
	size_t StackSize = 0;
	if (pthread_getattr_np(pthread_self(), &Attributes) == 0)
	{
		pthread_attr_getstack(&Attributes, &StackAddress, &StackSize);
		pthread_attr_destroy(&Attributes);
	}

	Block.StackLimit = uintptr_t(StackAddress);
	Block.StackBase = uintptr_t(StackAddress) + StackSize;
	Block.Self = uintptr_t(&Block);
	Block.ProcessId = uintptr_t(getpid());
	Block.ThreadId = uintptr_t(syscall(SYS_gettid));
}
} // namespace

void ThreadEnvironment::Enter()
{
	if (CurrentTeb.Self == 0)
	{
		Initialize(CurrentTeb);
	}

	// Set every time: cheap, and nothing else in the process may have moved GS meanwhile
	syscall(SYS_arch_prctl, ARCH_SET_GS, uintptr_t(&CurrentTeb));
}
