// kernel32.dll functions used by d3dcompiler_47.dll.
// Based on trumank/libd3dcompiler, Copyright (c) 2026 Truman Kilen, MIT License (see LICENSE).
#include "Win32Abi.h"

#include <pthread.h>
#include <sys/mman.h>
#include <sys/syscall.h>
#include <sys/time.h>
#include <unistd.h>

#include <cstdlib>
#include <cstring>
#include <ctime>
#include <mutex>
#include <strings.h>
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace
{
using Win32::Bool;
using Win32::Dword;

constexpr uintptr_t ProcessHeap = 1;
constexpr Dword HeapZeroMemory = 0x08;
constexpr Dword MemCommit = 0x1000;
constexpr Dword MemReserve = 0x2000;
constexpr Dword MemDecommit = 0x4000;
constexpr Dword MemRelease = 0x8000;
constexpr Dword TlsOutOfIndexes = 0xffffffff;

// Heap blocks per heap handle: HeapDestroy frees what is left, as on Windows
std::mutex HeapLock;
std::unordered_map<uintptr_t, std::unordered_set<void*>> HeapBlocks;
uintptr_t NextHeap = ProcessHeap + 1;

// VirtualAlloc regions: base -> size
std::mutex VirtualLock;
std::unordered_map<uintptr_t, size_t> VirtualRegions;

std::mutex TlsLock;
std::vector<pthread_key_t> TlsKeys;

thread_local Dword LastError = 0;

int ToProtection(Dword Protect)
{
	switch (Protect)
	{
		case 0x01:
			return PROT_NONE;
		case 0x02:
			return PROT_READ;
		case 0x10:
			return PROT_EXEC;
		case 0x20:
			return PROT_READ | PROT_EXEC;
		case 0x40:
			return PROT_READ | PROT_WRITE | PROT_EXEC;
		default:
			return PROT_READ | PROT_WRITE;
	}
}

bool FindRegion(uintptr_t Address, uintptr_t& RegionBase, size_t& RegionSize)
{
	for (const auto& [Start, Size] : VirtualRegions)
	{
		if (Address >= Start && Address < Start + Size)
		{
			RegionBase = Start;
			RegionSize = Size;
			return true;
		}
	}
	return false;
}

pthread_key_t* FindTlsKey(Dword Index)
{
	std::lock_guard Guard(TlsLock);
	return Index < TlsKeys.size() ? &TlsKeys[Index] : nullptr;
}
} // namespace

namespace Kernel32
{
// ---- Heap -----------------------------------------------------------------------------

WIN64API void* HeapCreate(Dword, size_t, size_t)
{
	std::lock_guard Guard(HeapLock);
	const uintptr_t Heap = NextHeap++;
	HeapBlocks[Heap];
	return reinterpret_cast<void*>(Heap);
}

WIN64API Bool HeapDestroy(void* Heap)
{
	std::lock_guard Guard(HeapLock);
	const auto It = HeapBlocks.find(uintptr_t(Heap));
	if (It == HeapBlocks.end())
	{
		return 0;
	}
	for (void* Block : It->second)
	{
		free(Block);
	}
	HeapBlocks.erase(It);
	return 1;
}

WIN64API void* GetProcessHeap()
{
	return reinterpret_cast<void*>(ProcessHeap);
}

WIN64API void* HeapAlloc(void* Heap, Dword Flags, size_t Bytes)
{
	void* Block = (Flags & HeapZeroMemory) ? calloc(1, Bytes ? Bytes : 1) : malloc(Bytes ? Bytes : 1);
	if (Block != nullptr)
	{
		std::lock_guard Guard(HeapLock);
		HeapBlocks[uintptr_t(Heap)].insert(Block);
	}
	return Block;
}

WIN64API Bool HeapFree(void* Heap, Dword, void* Block)
{
	if (Block == nullptr)
	{
		return 1;
	}
	{
		std::lock_guard Guard(HeapLock);
		const auto It = HeapBlocks.find(uintptr_t(Heap));
		if (It != HeapBlocks.end())
		{
			It->second.erase(Block);
		}
	}
	free(Block);
	return 1;
}

WIN64API void* LocalAlloc(Dword Flags, size_t Bytes)
{
	return (Flags & 0x40) ? calloc(1, Bytes ? Bytes : 1) : malloc(Bytes ? Bytes : 1);
}

WIN64API void* LocalFree(void* Block)
{
	free(Block);
	return nullptr;
}

// ---- Virtual memory ---------------------------------------------------------------------

WIN64API void* VirtualAlloc(void* Address, size_t Size, Dword Type, Dword Protect)
{
	std::lock_guard Guard(VirtualLock);

	// Commit inside a region reserved earlier: same address, new protection
	uintptr_t RegionBase = 0;
	size_t RegionSize = 0;
	if (Address != nullptr && (Type & MemCommit) && FindRegion(uintptr_t(Address), RegionBase, RegionSize))
	{
		return mprotect(Address, Size, ToProtection(Protect)) == 0 ? Address : nullptr;
	}

	const int Protection = (Type & MemReserve) && !(Type & MemCommit) ? PROT_NONE : ToProtection(Protect);
	void* Memory = mmap(Address, Size, Protection, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
	if (Memory == MAP_FAILED)
	{
		return nullptr;
	}
	VirtualRegions[uintptr_t(Memory)] = Size;
	return Memory;
}

WIN64API Bool VirtualFree(void* Address, size_t Size, Dword Type)
{
	std::lock_guard Guard(VirtualLock);
	if (Type & MemRelease)
	{
		const auto It = VirtualRegions.find(uintptr_t(Address));
		if (It == VirtualRegions.end())
		{
			return 0;
		}
		munmap(Address, It->second);
		VirtualRegions.erase(It);
		return 1;
	}
	if (Type & MemDecommit)
	{
		madvise(Address, Size, MADV_DONTNEED);
		return mprotect(Address, Size, PROT_NONE) == 0;
	}
	return 0;
}

// ---- Thread local storage ----------------------------------------------------------------

WIN64API Dword TlsAlloc()
{
	pthread_key_t Key;
	if (pthread_key_create(&Key, nullptr) != 0)
	{
		return TlsOutOfIndexes;
	}
	std::lock_guard Guard(TlsLock);
	TlsKeys.push_back(Key);
	return Dword(TlsKeys.size() - 1);
}

WIN64API Bool TlsFree(Dword Index)
{
	pthread_key_t* Key = FindTlsKey(Index);
	return Key != nullptr && pthread_key_delete(*Key) == 0;
}

WIN64API void* TlsGetValue(Dword Index)
{
	pthread_key_t* Key = FindTlsKey(Index);
	LastError = 0;
	return Key != nullptr ? pthread_getspecific(*Key) : nullptr;
}

WIN64API Bool TlsSetValue(Dword Index, void* Value)
{
	pthread_key_t* Key = FindTlsKey(Index);
	return Key != nullptr && pthread_setspecific(*Key, Value) == 0;
}

// ---- Critical sections (CRITICAL_SECTION is 40 bytes, as is pthread_mutex_t) -------------

static_assert(sizeof(pthread_mutex_t) <= 40);

WIN64API void InitializeCriticalSection(void* Section)
{
	pthread_mutexattr_t Attributes;
	pthread_mutexattr_init(&Attributes);
	pthread_mutexattr_settype(&Attributes, PTHREAD_MUTEX_RECURSIVE);
	pthread_mutex_init(static_cast<pthread_mutex_t*>(Section), &Attributes);
	pthread_mutexattr_destroy(&Attributes);
}

WIN64API Bool InitializeCriticalSectionAndSpinCount(void* Section, Dword)
{
	InitializeCriticalSection(Section);
	return 1;
}

WIN64API void EnterCriticalSection(void* Section)
{
	pthread_mutex_lock(static_cast<pthread_mutex_t*>(Section));
}

WIN64API void LeaveCriticalSection(void* Section)
{
	pthread_mutex_unlock(static_cast<pthread_mutex_t*>(Section));
}

WIN64API void DeleteCriticalSection(void* Section)
{
	pthread_mutex_destroy(static_cast<pthread_mutex_t*>(Section));
}

// ---- System information and time ---------------------------------------------------------

struct SystemInfo
{
	uint16_t ProcessorArchitecture;
	uint16_t Reserved;
	Dword PageSize;
	void* MinimumApplicationAddress;
	void* MaximumApplicationAddress;
	uintptr_t ActiveProcessorMask;
	Dword NumberOfProcessors;
	Dword ProcessorType;
	Dword AllocationGranularity;
	uint16_t ProcessorLevel;
	uint16_t ProcessorRevision;
};

WIN64API void GetSystemInfo(SystemInfo* Info)
{
	const long Processors = sysconf(_SC_NPROCESSORS_ONLN);
	*Info = {};
	Info->ProcessorArchitecture = 9; // PROCESSOR_ARCHITECTURE_AMD64
	Info->PageSize = Dword(sysconf(_SC_PAGESIZE));
	Info->MinimumApplicationAddress = reinterpret_cast<void*>(0x10000);
	Info->MaximumApplicationAddress = reinterpret_cast<void*>(0x7ffffffeffff);
	Info->NumberOfProcessors = Dword(Processors > 0 ? Processors : 1);
	Info->ActiveProcessorMask = Info->NumberOfProcessors >= 64 ? ~uintptr_t(0) : (uintptr_t(1) << Info->NumberOfProcessors) - 1;
	Info->ProcessorType = 8664; // PROCESSOR_AMD_X8664
	Info->AllocationGranularity = 65536;
	Info->ProcessorLevel = 6;
}

WIN64API Dword GetTickCount()
{
	timespec Time;
	clock_gettime(CLOCK_MONOTONIC, &Time);
	return Dword(Time.tv_sec * 1000 + Time.tv_nsec / 1000000);
}

WIN64API Bool QueryPerformanceCounter(int64_t* Counter)
{
	timespec Time;
	clock_gettime(CLOCK_MONOTONIC, &Time);
	*Counter = int64_t(Time.tv_sec) * 1000000000 + Time.tv_nsec;
	return 1;
}

WIN64API Bool QueryPerformanceFrequency(int64_t* Frequency)
{
	*Frequency = 1000000000;
	return 1;
}

WIN64API void GetSystemTimeAsFileTime(uint64_t* FileTime)
{
	timeval Time;
	gettimeofday(&Time, nullptr);
	*FileTime = uint64_t(Time.tv_sec) * 10000000 + uint64_t(Time.tv_usec) * 10 + 116444736000000000ull;
}

WIN64API void Sleep(Dword Milliseconds)
{
	usleep(useconds_t(Milliseconds) * 1000);
}

// ---- Process, thread, errors -------------------------------------------------------------

WIN64API Dword GetCurrentProcessId()
{
	return Dword(getpid());
}

WIN64API Dword GetCurrentThreadId()
{
	return Dword(syscall(SYS_gettid));
}

WIN64API void* GetCurrentProcess()
{
	return reinterpret_cast<void*>(intptr_t(-1));
}

WIN64API Dword GetLastError()
{
	return LastError;
}

WIN64API void SetLastError(Dword Error)
{
	LastError = Error;
}

WIN64API Bool DisableThreadLibraryCalls(void*)
{
	return 1;
}

WIN64API void OutputDebugStringA(const char*)
{
}

// ---- Strings, environment, paths ---------------------------------------------------------

WIN64API Dword GetModuleFileNameA(void*, char* Buffer, Dword Size)
{
	// No module path: the DLL only uses it for diagnostics
	if (Buffer != nullptr && Size != 0)
	{
		Buffer[0] = 0;
	}
	return 0;
}

WIN64API Dword GetFullPathNameA(const char* Name, Dword BufferLength, char* Buffer, char** FilePart)
{
	if (Name == nullptr)
	{
		return 0;
	}
	const size_t Length = strlen(Name);
	if (Buffer == nullptr || Length >= BufferLength)
	{
		return Dword(Length + 1);
	}
	memcpy(Buffer, Name, Length + 1);
	if (FilePart != nullptr)
	{
		char* Slash = strrchr(Buffer, '\\');
		*FilePart = Slash ? Slash + 1 : Buffer;
	}
	return Dword(Length);
}

WIN64API Dword GetEnvironmentVariableA(const char* Name, char* Buffer, Dword Size)
{
	const char* Value = getenv(Name);
	if (Value == nullptr)
	{
		LastError = 203; // ERROR_ENVVAR_NOT_FOUND
		return 0;
	}
	const size_t Length = strlen(Value);
	if (Buffer == nullptr || Length >= Size)
	{
		return Dword(Length + 1);
	}
	memcpy(Buffer, Value, Length + 1);
	return Dword(Length);
}

WIN64API int lstrcmpiA(const char* Left, const char* Right)
{
	return strcasecmp(Left, Right);
}

// Code pages: the compiler only converts ASCII file names and messages
WIN64API int MultiByteToWideChar(Dword, Dword, const char* Source, int SourceLength, char16_t* Target, int TargetLength)
{
	const int Length = SourceLength < 0 ? int(strlen(Source)) + 1 : SourceLength;
	if (TargetLength == 0)
	{
		return Length;
	}
	const int Count = Length < TargetLength ? Length : TargetLength;
	for (int Index = 0; Index < Count; ++Index)
	{
		Target[Index] = char16_t(static_cast<unsigned char>(Source[Index]));
	}
	return Count;
}

WIN64API int WideCharToMultiByte(Dword, Dword, const char16_t* Source, int SourceLength, char* Target, int TargetLength, const char*, Bool* UsedDefault)
{
	int Length = SourceLength;
	if (Length < 0)
	{
		Length = 0;
		while (Source[Length] != 0)
		{
			++Length;
		}
		++Length;
	}
	if (TargetLength == 0)
	{
		return Length;
	}
	const int Count = Length < TargetLength ? Length : TargetLength;
	bool Replaced = false;
	for (int Index = 0; Index < Count; ++Index)
	{
		const char16_t Char = Source[Index];
		Replaced |= Char >= 128;
		Target[Index] = Char < 128 ? char(Char) : '?';
	}
	if (UsedDefault != nullptr)
	{
		*UsedDefault = Replaced;
	}
	return Count;
}
} // namespace Kernel32

namespace Win32
{
#define KERNEL32_IMPORT(Name) {#Name, reinterpret_cast<void*>(&Kernel32::Name)}
const ImportEntry Kernel32Imports[] =
	{
		KERNEL32_IMPORT(HeapCreate),
		KERNEL32_IMPORT(HeapDestroy),
		KERNEL32_IMPORT(GetProcessHeap),
		KERNEL32_IMPORT(HeapAlloc),
		KERNEL32_IMPORT(HeapFree),
		KERNEL32_IMPORT(LocalAlloc),
		KERNEL32_IMPORT(LocalFree),
		KERNEL32_IMPORT(VirtualAlloc),
		KERNEL32_IMPORT(VirtualFree),
		KERNEL32_IMPORT(TlsAlloc),
		KERNEL32_IMPORT(TlsFree),
		KERNEL32_IMPORT(TlsGetValue),
		KERNEL32_IMPORT(TlsSetValue),
		KERNEL32_IMPORT(InitializeCriticalSection),
		KERNEL32_IMPORT(InitializeCriticalSectionAndSpinCount),
		KERNEL32_IMPORT(EnterCriticalSection),
		KERNEL32_IMPORT(LeaveCriticalSection),
		KERNEL32_IMPORT(DeleteCriticalSection),
		KERNEL32_IMPORT(GetSystemInfo),
		KERNEL32_IMPORT(GetTickCount),
		KERNEL32_IMPORT(QueryPerformanceCounter),
		KERNEL32_IMPORT(QueryPerformanceFrequency),
		KERNEL32_IMPORT(GetSystemTimeAsFileTime),
		KERNEL32_IMPORT(Sleep),
		KERNEL32_IMPORT(GetCurrentProcessId),
		KERNEL32_IMPORT(GetCurrentThreadId),
		KERNEL32_IMPORT(GetCurrentProcess),
		KERNEL32_IMPORT(GetLastError),
		KERNEL32_IMPORT(SetLastError),
		KERNEL32_IMPORT(DisableThreadLibraryCalls),
		KERNEL32_IMPORT(OutputDebugStringA),
		KERNEL32_IMPORT(GetModuleFileNameA),
		KERNEL32_IMPORT(GetFullPathNameA),
		KERNEL32_IMPORT(GetEnvironmentVariableA),
		KERNEL32_IMPORT(lstrcmpiA),
		KERNEL32_IMPORT(MultiByteToWideChar),
		KERNEL32_IMPORT(WideCharToMultiByte),
		{nullptr, nullptr},
};
#undef KERNEL32_IMPORT
} // namespace Win32
