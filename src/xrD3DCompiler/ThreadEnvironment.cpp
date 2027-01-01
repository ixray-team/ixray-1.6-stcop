// Based on trumank/libd3dcompiler, Copyright (c) 2026 Truman Kilen, MIT License (see LICENSE).
#include "ThreadEnvironment.h"

#include "Win32Abi.h"

#include <asm/prctl.h>
#include <pthread.h>
#include <sys/syscall.h>
#include <unistd.h>

#include <atomic>
#include <cstdint>
#include <cstring>
#include <memory>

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
	uintptr_t ActiveRpcHandle;		// 0x50
	uintptr_t TlsPointer;			// 0x58: array of static TLS blocks, one per module
	uintptr_t Peb;					// 0x60
	uintptr_t Reserved[19];
};
static_assert(offsetof(Teb, TlsPointer) == 0x58 && offsetof(Teb, Peb) == 0x60);

// A zeroed PEB is enough: the CRT only tests flags in it and in the process parameters
struct Peb
{
	uintptr_t Header[4];
	uintptr_t ProcessParameters; // 0x20
	uintptr_t Reserved[251];
};

uintptr_t ProcessParameters[256] = {};
Peb ProcessPeb = {{}, uintptr_t(ProcessParameters), {}};

const void* TlsTemplate = nullptr;
size_t TlsTemplateSize = 0;
size_t TlsZeroSize = 0;

using TlsCallback = WIN64API void (*)(void* Module, Win32::Dword Reason, void* Reserved);
constexpr Win32::Dword DllProcessAttach = 1;
constexpr Win32::Dword DllThreadAttach = 2;

const uint64_t* TlsCallbacks = nullptr;
void* TlsModule = nullptr;
std::atomic<bool> ProcessAttached = false;

thread_local Teb CurrentTeb = {};
thread_local std::unique_ptr<std::max_align_t[]> TlsBlock;
thread_local uintptr_t TlsBlocks[1] = {};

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
	Block.Peb = uintptr_t(&ProcessPeb);

	const size_t TlsSize = TlsTemplateSize + TlsZeroSize;
	if (TlsSize != 0)
	{
		TlsBlock = std::make_unique<std::max_align_t[]>(TlsSize / sizeof(std::max_align_t) + 1);
		memcpy(TlsBlock.get(), TlsTemplate, TlsTemplateSize);
		TlsBlocks[0] = uintptr_t(TlsBlock.get());
	}
	Block.TlsPointer = uintptr_t(TlsBlocks);
}
} // namespace

void ThreadEnvironment::SetStaticTls(const void* Template, size_t TemplateSize, size_t ZeroSize)
{
	TlsTemplate = Template;
	TlsTemplateSize = TemplateSize;
	TlsZeroSize = ZeroSize;
}

void ThreadEnvironment::SetTlsCallbacks(const uint64_t* Callbacks, void* Module)
{
	TlsCallbacks = Callbacks;
	TlsModule = Module;
}

void ThreadEnvironment::Enter()
{
	const bool NewThread = CurrentTeb.Self == 0;
	if (NewThread)
	{
		Initialize(CurrentTeb);
	}

	// Set every time: cheap, and nothing else in the process may have moved GS meanwhile
	syscall(SYS_arch_prctl, ARCH_SET_GS, uintptr_t(&CurrentTeb));

	if (NewThread && TlsCallbacks != nullptr)
	{
		const Win32::Dword Reason = ProcessAttached.exchange(true) ? DllThreadAttach : DllProcessAttach;
		for (const uint64_t* Callback = TlsCallbacks; *Callback != 0; ++Callback)
		{
			reinterpret_cast<TlsCallback>(*Callback)(TlsModule, Reason, nullptr);
		}
	}
}
