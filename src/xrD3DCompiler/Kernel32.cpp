// kernel32.dll functions used by d3dcompiler_47.dll.
// Based on trumank/libd3dcompiler, Copyright (c) 2026 Truman Kilen, MIT License (see LICENSE).
#include "Win32Abi.h"

#include <pthread.h>
#include <sys/mman.h>
#include <sys/syscall.h>
#include <sys/time.h>
#include <unistd.h>

#include <atomic>
#include <chrono>
#include <condition_variable>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <ctime>
#include <fstream>
#include <mutex>
#include <string>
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
constexpr Dword HeapReAllocInPlaceOnly = 0x10;
constexpr Dword MemCommit = 0x1000;
constexpr Dword MemReserve = 0x2000;
constexpr Dword MemDecommit = 0x4000;
constexpr Dword MemRelease = 0x8000;
constexpr Dword TlsOutOfIndexes = 0xffffffff;

// Heap blocks per heap handle: HeapDestroy frees what is left, as on Windows
std::mutex HeapLock;
std::unordered_map<uintptr_t, std::unordered_set<void*>> HeapBlocks;
uintptr_t NextHeap = ProcessHeap + 1;

// In front of every heap block: HeapSize has to return the requested size, the CRT zeroes the rest in _recalloc
struct alignas(16) HeapHeader
{
	size_t Size;
};

// VirtualAlloc regions: base -> size
std::mutex VirtualLock;
std::unordered_map<uintptr_t, size_t> VirtualRegions;

struct Event
{
	std::mutex Lock;
	std::condition_variable Signal;
	bool ManualReset = false;
	bool Signaled = false;
};

// Handle of every module the DLL asks for; GetProcAddress finds nothing in it
uintptr_t FakeModule = 0;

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

// State of an SRWLOCK: number of readers or ExclusiveLock
constexpr uint32_t ExclusiveLock = 0xffffffff;

static std::atomic<uint32_t>& LockState(void* Lock)
{
	static_assert(sizeof(std::atomic<uint32_t>) == sizeof(uint32_t) && std::atomic<uint32_t>::is_always_lock_free);
	return *static_cast<std::atomic<uint32_t>*>(Lock);
}

void Win32::AcquireExclusive(void* Lock)
{
	std::atomic<uint32_t>& State = LockState(Lock);
	for (uint32_t Current = 0; !State.compare_exchange_weak(Current, ExclusiveLock, std::memory_order_acquire); Current = 0)
	{
		if (Current != 0)
		{
			State.wait(Current);
		}
	}
}

void Win32::ReleaseExclusive(void* Lock)
{
	std::atomic<uint32_t>& State = LockState(Lock);
	State.store(0, std::memory_order_release);
	State.notify_all();
}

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
		free(static_cast<HeapHeader*>(Block) - 1);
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
	const size_t Total = Bytes + sizeof(HeapHeader);
	if (Total < Bytes)
	{
		return nullptr;
	}
	HeapHeader* Header = static_cast<HeapHeader*>((Flags & HeapZeroMemory) ? calloc(1, Total) : malloc(Total));
	if (Header == nullptr)
	{
		return nullptr;
	}
	Header->Size = Bytes;

	// The process heap is never destroyed, so its blocks need no tracking
	if (uintptr_t(Heap) != ProcessHeap)
	{
		std::lock_guard Guard(HeapLock);
		HeapBlocks[uintptr_t(Heap)].insert(Header + 1);
	}
	return Header + 1;
}

WIN64API size_t HeapSize(void*, Dword, const void* Block)
{
	return (static_cast<const HeapHeader*>(Block) - 1)->Size;
}

WIN64API Bool HeapFree(void* Heap, Dword, void* Block)
{
	if (Block == nullptr)
	{
		return 1;
	}
	if (uintptr_t(Heap) != ProcessHeap)
	{
		std::lock_guard Guard(HeapLock);
		const auto It = HeapBlocks.find(uintptr_t(Heap));
		if (It != HeapBlocks.end())
		{
			It->second.erase(Block);
		}
	}
	free(static_cast<HeapHeader*>(Block) - 1);
	return 1;
}

WIN64API void* HeapReAlloc(void* Heap, Dword Flags, void* Block, size_t Bytes)
{
	const size_t OldSize = HeapSize(Heap, 0, Block);
	if (Flags & HeapReAllocInPlaceOnly)
	{
		return Bytes <= OldSize ? Block : nullptr;
	}
	void* NewBlock = HeapAlloc(Heap, Flags, Bytes);
	if (NewBlock != nullptr)
	{
		memcpy(NewBlock, Block, OldSize < Bytes ? OldSize : Bytes);
		HeapFree(Heap, 0, Block);
	}
	return NewBlock;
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

// Protection of the page at Address, as a PAGE_* constant
Dword QueryProtection(uintptr_t Address)
{
	std::ifstream Maps("/proc/self/maps");
	for (std::string Line; std::getline(Maps, Line);)
	{
		unsigned long long Begin = 0, End = 0;
		char Access[5] = {};
		if (sscanf(Line.c_str(), "%llx-%llx %4s", &Begin, &End, Access) != 3 || Address < Begin || Address >= End)
		{
			continue;
		}
		const bool Write = Access[1] == 'w';
		if (Access[2] == 'x')
		{
			return Write ? 0x40 : 0x20;
		}
		return Write ? 0x04 : Access[0] == 'r' ? 0x02
											   : 0x01;
	}
	return 0x01;
}

// The CRT makes its read-only data writable for a moment and then restores what OldProtect returned
WIN64API Bool VirtualProtect(void* Address, size_t Size, Dword Protect, Dword* OldProtect)
{
	const uintptr_t PageMask = uintptr_t(sysconf(_SC_PAGESIZE)) - 1;
	const uintptr_t Begin = uintptr_t(Address) & ~PageMask;
	const uintptr_t End = (uintptr_t(Address) + Size + PageMask) & ~PageMask;
	*OldProtect = QueryProtection(uintptr_t(Address));
	return mprotect(reinterpret_cast<void*>(Begin), End - Begin, ToProtection(Protect)) == 0;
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

// Fiber local storage of the CRT. Callbacks are not run: the CRT block of a finished thread leaks (about 1 KB)
WIN64API Dword FlsAlloc(void*)
{
	return TlsAlloc();
}

WIN64API Bool FlsFree(Dword Index)
{
	return TlsFree(Index);
}

WIN64API void* FlsGetValue(Dword Index)
{
	return TlsGetValue(Index);
}

WIN64API Bool FlsSetValue(Dword Index, void* Value)
{
	return TlsSetValue(Index, Value);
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

WIN64API Bool InitializeCriticalSectionEx(void* Section, Dword, Dword)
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

// ---- Slim reader/writer locks ------------------------------------------------------------

WIN64API void InitializeSRWLock(void* Lock)
{
	memset(Lock, 0, 8);
}

WIN64API void AcquireSRWLockExclusive(void* Lock)
{
	Win32::AcquireExclusive(Lock);
}

WIN64API void ReleaseSRWLockExclusive(void* Lock)
{
	Win32::ReleaseExclusive(Lock);
}

WIN64API void AcquireSRWLockShared(void* Lock)
{
	std::atomic<uint32_t>& State = LockState(Lock);
	uint32_t Current = State.load(std::memory_order_relaxed);
	for (;;)
	{
		if (Current == ExclusiveLock)
		{
			State.wait(Current);
			Current = State.load(std::memory_order_relaxed);
		}
		else if (State.compare_exchange_weak(Current, Current + 1, std::memory_order_acquire))
		{
			return;
		}
	}
}

WIN64API void ReleaseSRWLockShared(void* Lock)
{
	std::atomic<uint32_t>& State = LockState(Lock);
	if (State.fetch_sub(1, std::memory_order_release) == 1)
	{
		State.notify_all();
	}
}

// ---- Events: the CRT waits on one while another thread initializes a function-local static ----

WIN64API void* CreateEventW(void*, Bool ManualReset, Bool InitialState, const char16_t*)
{
	Event* Created = new Event;
	Created->ManualReset = ManualReset != 0;
	Created->Signaled = InitialState != 0;
	return Created;
}

WIN64API Bool SetEvent(void* Handle)
{
	Event* Target = static_cast<Event*>(Handle);
	std::lock_guard Guard(Target->Lock);
	Target->Signaled = true;
	Target->Signal.notify_all();
	return 1;
}

WIN64API Bool ResetEvent(void* Handle)
{
	Event* Target = static_cast<Event*>(Handle);
	std::lock_guard Guard(Target->Lock);
	Target->Signaled = false;
	return 1;
}

WIN64API Dword WaitForSingleObjectEx(void* Handle, Dword Milliseconds, Bool)
{
	constexpr Dword Infinite = 0xffffffff;
	constexpr Dword WaitTimeout = 0x102;
	Event* Target = static_cast<Event*>(Handle);
	std::unique_lock Guard(Target->Lock);
	const auto IsSignaled = [Target]()
	{ return Target->Signaled; };
	if (Milliseconds == Infinite)
	{
		Target->Signal.wait(Guard, IsSignaled);
	}
	else if (!Target->Signal.wait_for(Guard, std::chrono::milliseconds(Milliseconds), IsSignaled))
	{
		return WaitTimeout;
	}
	if (!Target->ManualReset)
	{
		Target->Signaled = false;
	}
	return 0;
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

[[noreturn]] void Stop(const char* Reason)
{
	fprintf(stderr, "FATAL: d3dcompiler_47.dll: %s\n", Reason);
	fflush(stderr);
	abort();
}

WIN64API Bool TerminateProcess(void*, Dword)
{
	Stop("TerminateProcess called");
}

WIN64API void ExitProcess(Dword)
{
	Stop("ExitProcess called");
}

WIN64API Bool IsDebuggerPresent()
{
	return 0;
}

WIN64API Bool IsProcessorFeaturePresent(Dword Feature)
{
	// Part of every x86-64 processor: CMPXCHG8B, MMX, SSE, RDTSC, SSE2. The CRT detects the rest with CPUID
	return Feature == 2 || Feature == 3 || Feature == 6 || Feature == 8 || Feature == 10;
}

WIN64API Dword GetVersion()
{
	return (19041u << 16) | 10; // Windows 10.0.19041
}

WIN64API void* EncodePointer(void* Pointer)
{
	return Pointer;
}

WIN64API void InitializeSListHead(void* Head)
{
	memset(Head, 0, 16);
}

// Modules: the CRT looks for optional newer functions and has a fallback for each of them
WIN64API void* GetModuleHandleW(const char16_t*)
{
	return &FakeModule;
}

WIN64API Bool GetModuleHandleExW(Dword, const char16_t*, void** Module)
{
	*Module = nullptr;
	return 0;
}

WIN64API void* LoadLibraryExW(const char16_t*, void*, Dword)
{
	LastError = 126; // ERROR_MOD_NOT_FOUND
	return nullptr;
}

WIN64API Bool FreeLibrary(void*)
{
	return 1;
}

WIN64API void* GetProcAddress(void*, const char*)
{
	LastError = 127; // ERROR_PROC_NOT_FOUND
	return nullptr;
}

// Start-up of the CRT: no standard handles, arguments or environment
WIN64API void GetStartupInfoW(void* Info)
{
	constexpr Dword StartupInfoSize = 104;
	memset(Info, 0, StartupInfoSize);
	memcpy(Info, &StartupInfoSize, sizeof(StartupInfoSize));
}

WIN64API void* GetStdHandle(Dword)
{
	return nullptr;
}

WIN64API Dword GetFileType(void*)
{
	return 0; // FILE_TYPE_UNKNOWN
}

WIN64API const char* GetCommandLineA()
{
	return "xrEngine";
}

WIN64API const char16_t* GetCommandLineW()
{
	return u"xrEngine";
}

WIN64API char16_t* GetEnvironmentStringsW()
{
	static char16_t Empty[2] = {};
	return Empty;
}

WIN64API Bool FreeEnvironmentStringsW(char16_t*)
{
	return 1;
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

WIN64API Dword GetModuleFileNameW(void*, char16_t* Buffer, Dword Size)
{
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

WIN64API Dword GetACP()
{
	return 1252;
}

WIN64API Dword GetOEMCP()
{
	return 437;
}

WIN64API Bool IsValidCodePage(Dword)
{
	return 1;
}

struct CodePageInfo
{
	Dword MaxCharSize;
	unsigned char DefaultChar[2];
	unsigned char LeadByte[12];
};

WIN64API Bool GetCPInfo(Dword, CodePageInfo* Info)
{
	*Info = {1, {'?', 0}, {}};
	return 1;
}

// CT_CTYPE1 classes of ASCII; the other types and characters have none
WIN64API Bool GetStringTypeW(Dword Type, const char16_t* Source, int Length, uint16_t* Types)
{
	for (int Index = 0; Length < 0 ? (Index == 0 || Source[Index - 1] != 0) : Index < Length; ++Index)
	{
		const char16_t Char = Source[Index];
		uint16_t Class = 0;
		if (Type == 1 && Char < 128)
		{
			const bool Upper = Char >= 'A' && Char <= 'Z';
			const bool Lower = Char >= 'a' && Char <= 'z';
			const bool Digit = Char >= '0' && Char <= '9';
			const bool Hex = Digit || (Char >= 'A' && Char <= 'F') || (Char >= 'a' && Char <= 'f');
			const bool Control = Char < 32 || Char == 127;
			Class |= Upper ? 0x0001 : 0;
			Class |= Lower ? 0x0002 : 0;
			Class |= Digit ? 0x0004 : 0;
			Class |= Char == ' ' || (Char >= 9 && Char <= 13) ? 0x0008 : 0;
			Class |= !Upper && !Lower && !Digit && !Control && Char != ' ' ? 0x0010 : 0;
			Class |= Control ? 0x0020 : 0;
			Class |= Char == ' ' || Char == 9 ? 0x0040 : 0;
			Class |= Hex ? 0x0080 : 0;
			Class |= Upper || Lower ? 0x0100 : 0;
			Class |= 0x0200; // C1_DEFINED
		}
		Types[Index] = Class;
	}
	return 1;
}

// Case conversion of ASCII; a sort key is never requested
WIN64API int LCMapStringW(Dword, Dword Flags, const char16_t* Source, int SourceLength, char16_t* Target, int TargetLength)
{
	int Length = SourceLength;
	if (Length < 0)
	{
		Length = 0;
		while (Source[Length++] != 0)
		{
		}
	}
	if (TargetLength == 0)
	{
		return Length;
	}
	if (TargetLength < Length)
	{
		LastError = 122; // ERROR_INSUFFICIENT_BUFFER
		return 0;
	}
	for (int Index = 0; Index < Length; ++Index)
	{
		char16_t Char = Source[Index];
		if ((Flags & 0x100) && Char >= 'A' && Char <= 'Z')
		{
			Char += 'a' - 'A';
		}
		else if ((Flags & 0x200) && Char >= 'a' && Char <= 'z')
		{
			Char -= 'a' - 'A';
		}
		Target[Index] = Char;
	}
	return Length;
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
		KERNEL32_IMPORT(GetModuleFileNameW),
		KERNEL32_IMPORT(GetFullPathNameA),
		KERNEL32_IMPORT(GetEnvironmentVariableA),
		KERNEL32_IMPORT(lstrcmpiA),
		KERNEL32_IMPORT(MultiByteToWideChar),
		KERNEL32_IMPORT(WideCharToMultiByte),
		KERNEL32_IMPORT(HeapSize),
		KERNEL32_IMPORT(VirtualProtect),
		KERNEL32_IMPORT(GetVersion),
		KERNEL32_IMPORT(HeapReAlloc),
		KERNEL32_IMPORT(FlsAlloc),
		KERNEL32_IMPORT(FlsFree),
		KERNEL32_IMPORT(FlsGetValue),
		KERNEL32_IMPORT(FlsSetValue),
		KERNEL32_IMPORT(InitializeCriticalSectionEx),
		KERNEL32_IMPORT(InitializeSRWLock),
		KERNEL32_IMPORT(AcquireSRWLockExclusive),
		KERNEL32_IMPORT(ReleaseSRWLockExclusive),
		KERNEL32_IMPORT(AcquireSRWLockShared),
		KERNEL32_IMPORT(ReleaseSRWLockShared),
		KERNEL32_IMPORT(CreateEventW),
		KERNEL32_IMPORT(SetEvent),
		KERNEL32_IMPORT(ResetEvent),
		KERNEL32_IMPORT(WaitForSingleObjectEx),
		KERNEL32_IMPORT(TerminateProcess),
		KERNEL32_IMPORT(ExitProcess),
		KERNEL32_IMPORT(IsDebuggerPresent),
		KERNEL32_IMPORT(IsProcessorFeaturePresent),
		KERNEL32_IMPORT(EncodePointer),
		KERNEL32_IMPORT(InitializeSListHead),
		KERNEL32_IMPORT(GetModuleHandleW),
		KERNEL32_IMPORT(GetModuleHandleExW),
		KERNEL32_IMPORT(LoadLibraryExW),
		KERNEL32_IMPORT(FreeLibrary),
		KERNEL32_IMPORT(GetProcAddress),
		KERNEL32_IMPORT(GetStartupInfoW),
		KERNEL32_IMPORT(GetStdHandle),
		KERNEL32_IMPORT(GetFileType),
		KERNEL32_IMPORT(GetCommandLineA),
		KERNEL32_IMPORT(GetCommandLineW),
		KERNEL32_IMPORT(GetEnvironmentStringsW),
		KERNEL32_IMPORT(FreeEnvironmentStringsW),
		KERNEL32_IMPORT(GetACP),
		KERNEL32_IMPORT(GetOEMCP),
		KERNEL32_IMPORT(IsValidCodePage),
		KERNEL32_IMPORT(GetCPInfo),
		KERNEL32_IMPORT(GetStringTypeW),
		KERNEL32_IMPORT(LCMapStringW),
		{nullptr, nullptr},
};
#undef KERNEL32_IMPORT
} // namespace Win32
