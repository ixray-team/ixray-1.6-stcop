#include "stdafx.h"

#ifdef IXRAY_TRACE
#include "TraceRecorder.h"
#include "../LockMonitor.h"
#include "TraceServer.h"
#include "../../Platform/OSStackTrace.h"

#include <chrono>
#include <cstdio>
#include <ctime>
#include <filesystem>
#include <thread>

XRCORE_API CTraceRecorder g_TraceRecorder;

// The recorder runs inside the engine allocator hooks, so its own storage comes from the C heap:
// allocating through xrMemory here would record the recorder itself.
namespace
{
	constexpr u32 BlockSize = 64 * 1024;
	constexpr u32 MaxThreads = 4096;
	constexpr u32 MaxScopeDepth = 128;
	constexpr u32 MaxTagDepth = 32;
	constexpr u32 MaxThreadName = 64;
	constexpr u32 MaxPooledBlocks = 256;

	template <typename T>
	class PodArray
	{
	public:
		T* Data = nullptr;
		u32 Count = 0;
		u32 Capacity = 0;

		bool Push(const T& Value)
		{
			if (Count == Capacity)
			{
				const u32 NewCapacity = Capacity != 0 ? Capacity * 2 : 64;
				T* NewData = static_cast<T*>(std::realloc(Data, NewCapacity * sizeof(T)));
				if (NewData == nullptr)
				{
					return false;
				}

				Data = NewData;
				Capacity = NewCapacity;
			}

			Data[Count++] = Value;
			return true;
		}

		void Swap(PodArray& Other)
		{
			std::swap(Data, Other.Data);
			std::swap(Count, Other.Count);
			std::swap(Capacity, Other.Capacity);
		}
	};

	// Open-addressing set of name keys already defined in the current capture on one thread.
	class NameCache
	{
		u64* Keys = nullptr;
		u32 Capacity = 0;
		u32 Count = 0;

		static u32 Hash(u64 Key)
		{
			Key ^= Key >> 33;
			Key *= 0xff51afd7ed558ccdull;
			Key ^= Key >> 33;
			return u32(Key);
		}

		bool Grow()
		{
			const u32 NewCapacity = Capacity != 0 ? Capacity * 2 : 1024;
			u64* NewKeys = static_cast<u64*>(std::calloc(NewCapacity, sizeof(u64)));
			if (NewKeys == nullptr)
			{
				return false;
			}

			for (u32 Index = 0; Index < Capacity; Index++)
			{
				if (Keys[Index] != 0)
				{
					u32 Slot = Hash(Keys[Index]) & (NewCapacity - 1);
					while (NewKeys[Slot] != 0)
					{
						Slot = (Slot + 1) & (NewCapacity - 1);
					}
					NewKeys[Slot] = Keys[Index];
				}
			}

			std::free(Keys);
			Keys = NewKeys;
			Capacity = NewCapacity;
			return true;
		}

	public:
		void Clear()
		{
			if (Keys != nullptr)
			{
				memset(Keys, 0, Capacity * sizeof(u64));
			}
			Count = 0;
		}

		// True when the key was not known yet. A failed allocation reports every key as new,
		// which only repeats a definition.
		bool Insert(u64 Key)
		{
			if ((Count + 1) * 2 > Capacity && !Grow())
			{
				return true;
			}

			u32 Slot = Hash(Key) & (Capacity - 1);
			while (Keys[Slot] != 0)
			{
				if (Keys[Slot] == Key)
				{
					return false;
				}
				Slot = (Slot + 1) & (Capacity - 1);
			}

			Keys[Slot] = Key;
			Count++;
			return true;
		}
	};

	struct ThreadBuffer
	{
		// Set by the owning thread around every event; Stop waits for it before taking the block.
		xr_atomic_bool Writing = false;
		bool Dead = false;
		u32 Slot = 0;
		u32 Generation = 0;
		u8* Block = nullptr;
		u32 Used = 0;
		u64 BlockStart = 0;
		u64 OsThreadId = 0;
		char Name[MaxThreadName] = {};
		NameCache Names;
		NameCache Stacks;
		u64 Scopes[MaxScopeDepth] = {};
		u32 ScopeDepth = 0;
		u32 ScopeOverflow = 0;
	};

	struct FilledBlock
	{
		u32 Slot;
		u32 Size;
		u8* Data;
	};

	struct RecorderState
	{
		xrCriticalSection ControlLock;
		xrCriticalSection QueueLock;
		ThreadBuffer* Threads[MaxThreads] = {};
		xr_atomic_u32 ThreadCount = 0;
		PodArray<FilledBlock> Filled;
		PodArray<u8*> FreeBlocks;
		std::thread Writer;
		xr_atomic_bool WriterRunning = false;
		std::thread Sampler;
		xr_atomic_bool SamplerRunning = false;
		xr_atomic_u32 SamplePeriodUs = 1000;
		xr_atomic_u32 Generation = 0;
		xr_atomic_u64 BytesWritten = 0;
		FILE* File = nullptr;
		char FileName[1024] = {};
		bool Alive = false;

		RecorderState()
		{
			Alive = true;
		}

		~RecorderState()
		{
			Alive = false;
		}
	};

	RecorderState g_State;

	// Truncating copy: thread and application names are not length-checked by their callers.
	void CopyText(char* Target, size_t TargetSize, const char* Source)
	{
		size_t Length = 0;
		while (Source != nullptr && Length + 1 < TargetSize && Source[Length] != '\0')
		{
			Target[Length] = Source[Length];
			Length++;
		}
		Target[Length] = '\0';
	}

	void RetireBuffer(ThreadBuffer* Buffer);

	struct ThreadLocalData
	{
		ThreadBuffer* Buffer = nullptr;
		const char* Tags[MaxTagDepth] = {};
		u32 TagDepth = 0;
		u32 TagOverflow = 0;
		bool Suppress = false;
		u32 StackCounter = 0;
		// The first name a thread gets is its name for life.
		bool Named = false;

		~ThreadLocalData()
		{
			Suppress = true;
			if (Buffer != nullptr && g_State.Alive)
			{
				RetireBuffer(Buffer);
			}
			Buffer = nullptr;
		}
	};

	thread_local ThreadLocalData t_Local;

	u8* TakeBlock()
	{
		{
			xrCriticalSectionGuard Guard(g_State.QueueLock);
			if (g_State.FreeBlocks.Count != 0)
			{
				return g_State.FreeBlocks.Data[--g_State.FreeBlocks.Count];
			}
		}
		return static_cast<u8*>(std::malloc(BlockSize));
	}

	void ReleaseBlockLocked(u8* Block)
	{
		if (g_State.FreeBlocks.Count >= MaxPooledBlocks || !g_State.FreeBlocks.Push(Block))
		{
			std::free(Block);
		}
	}

	void SubmitBlock(ThreadBuffer& Buffer)
	{
		xrCriticalSectionGuard Guard(g_State.QueueLock);
		if (Buffer.Used == 0 || !g_State.Filled.Push({ Buffer.Slot, Buffer.Used, Buffer.Block }))
		{
			ReleaseBlockLocked(Buffer.Block);
		}
		Buffer.Block = nullptr;
		Buffer.Used = 0;
	}

	ThreadBuffer* AcquireBuffer()
	{
		ThreadLocalData& Local = t_Local;
		if (Local.Buffer != nullptr || Local.Suppress)
		{
			return Local.Buffer;
		}

		ThreadBuffer* Buffer = nullptr;
		{
			xrCriticalSectionGuard Guard(g_State.QueueLock);
			const u32 Count = g_State.ThreadCount.load(std::memory_order_relaxed);
			for (u32 Index = 0; Index < Count; Index++)
			{
				if (g_State.Threads[Index]->Dead)
				{
					Buffer = g_State.Threads[Index];
					Buffer->Dead = false;
					Buffer->Generation = 0;
					Buffer->Name[0] = '\0';
					break;
				}
			}

			if (Buffer == nullptr && Count < MaxThreads)
			{
				void* Memory = std::calloc(1, sizeof(ThreadBuffer));
				if (Memory != nullptr)
				{
					Buffer = new (Memory) ThreadBuffer();
					Buffer->Slot = Count;
					g_State.Threads[Count] = Buffer;
					g_State.ThreadCount.store(Count + 1, std::memory_order_release);
				}
			}
		}

		if (Buffer != nullptr)
		{
			Buffer->OsThreadId = u64(SDL_GetCurrentThreadID());
		}

		Local.Buffer = Buffer;
		return Buffer;
	}

	class EventWriter
	{
		u8* Cursor = nullptr;

	public:
		explicit EventWriter(u8* Target) : Cursor(Target)
		{
		}

		template <typename T>
		void Put(T Value)
		{
			memcpy(Cursor, &Value, sizeof(T));
			Cursor += sizeof(T);
		}

		void PutType(Trace::EventType Type)
		{
			Put(u8(Type));
		}

		void PutText(const char* Text, u16 Length)
		{
			Put(Length);
			memcpy(Cursor, Text, Length);
			Cursor += Length;
		}
	};

	u16 TextLength(const char* Text)
	{
		if (Text == nullptr)
		{
			return 0;
		}

		size_t Length = 0;
		while (Length < Trace::MaxTextLength && Text[Length] != '\0')
		{
			Length++;
		}
		return u16(Length);
	}

	u8* Reserve(ThreadBuffer& Buffer, u32 Bytes);
	u64 DefineName(ThreadBuffer& Buffer, const char* Name);

	// The recorder's own slow work (a new block, a module scan) is written as a "Trace: ..." scope on the thread
	// that paid for it, so a stall caused by profiling is labelled in the timeline. Only stalls of 20 us or more.
	thread_local bool t_WritingNote = false;

	void WriteRecorderNote(ThreadBuffer& Buffer, const char* Name, u64 Begin, u64 End)
	{
		if (t_WritingNote || !g_TraceRecorder.HasChannel(Trace::ChannelCpu) || (End - Begin) * 50000 < CPU::qpc_freq)
		{
			return;
		}

		t_WritingNote = true;
		const u64 Key = DefineName(Buffer, Name);
		if (u8* Target = Reserve(Buffer, 1 + 8 + 8 + 1 + 8))
		{
			EventWriter Writer(Target);
			Writer.PutType(Trace::EventType::ScopeBegin);
			Writer.Put(Begin);
			Writer.Put(Key);
			Writer.PutType(Trace::EventType::ScopeEnd);
			Writer.Put(End);
		}
		t_WritingNote = false;
	}

	// Space for Bytes more bytes in the thread's block, or null when no block could be allocated.
	u8* Reserve(ThreadBuffer& Buffer, u32 Bytes)
	{
		// QPC is read only on the slow path; most calls just append to the current block.
		u64 SwitchBegin = 0;
		if (Buffer.Block != nullptr && Buffer.Used + Bytes > BlockSize)
		{
			SwitchBegin = CPU::QPC();
			SubmitBlock(Buffer);
		}
		// A live viewer gets each thread's events within ~50 ms instead of once per full block.
		else if (Buffer.Block != nullptr && Buffer.Used != 0 && g_TraceServer.IsStreaming())
		{
			const u64 Now = CPU::QPC();
			if (Now - Buffer.BlockStart > CPU::qpc_freq / 20)
			{
				SwitchBegin = Now;
				SubmitBlock(Buffer);
			}
		}

		if (Buffer.Block == nullptr)
		{
			SwitchBegin = SwitchBegin != 0 ? SwitchBegin : CPU::QPC();
			Buffer.Block = TakeBlock();
			Buffer.Used = 0;
			Buffer.BlockStart = CPU::QPC();
			if (Buffer.Block == nullptr)
			{
				return nullptr;
			}
			// Handing the full block over and taking a new one may wait for the writer's queue or the heap.
			WriteRecorderNote(Buffer, "Trace: new buffer block", SwitchBegin, Buffer.BlockStart);
		}

		u8* Target = Buffer.Block + Buffer.Used;
		Buffer.Used += Bytes;
		return Target;
	}

	void WriteThreadInfo(ThreadBuffer& Buffer)
	{
		const u16 Length = TextLength(Buffer.Name);
		if (u8* Target = Reserve(Buffer, 1 + 8 + 2 + Length))
		{
			EventWriter Writer(Target);
			Writer.PutType(Trace::EventType::ThreadInfo);
			Writer.Put(Buffer.OsThreadId);
			Writer.PutText(Buffer.Name, Length);
		}
	}

	u64 DefineName(ThreadBuffer& Buffer, const char* Name)
	{
		const u64 Key = u64(reinterpret_cast<uintptr_t>(Name));
		if (Key == 0 || !Buffer.Names.Insert(Key))
		{
			return Key;
		}

		const u16 Length = TextLength(Name);
		if (u8* Target = Reserve(Buffer, 1 + 8 + 2 + Length))
		{
			EventWriter Writer(Target);
			Writer.PutType(Trace::EventType::NameDef);
			Writer.Put(Key);
			Writer.PutText(Name, Length);
		}
		return Key;
	}

	// Loaded modules that recorded stacks point into. Each is written once per capture, before the first stack
	// that uses it, so the viewer can map addresses to symbols.
	struct ModuleEntry
	{
		Platform::ModuleRange Range;
		u32 Generation = 0;
	};

	struct ModuleRegistry
	{
		xrCriticalSection Lock;
		PodArray<ModuleEntry> Modules;
		u64 LastRefresh = 0;
		xr_atomic_u32 SampleEvery = 1;
	};

	ModuleRegistry g_Modules;

	void AddModule(const Platform::ModuleRange& Range, void*)
	{
		for (u32 Index = 0; Index < g_Modules.Modules.Count; Index++)
		{
			if (g_Modules.Modules.Data[Index].Range.Base == Range.Base)
			{
				return;
			}
		}
		g_Modules.Modules.Push({ Range, 0 });
	}

	ModuleEntry* FindModule(u64 Address)
	{
		for (u32 Index = 0; Index < g_Modules.Modules.Count; Index++)
		{
			ModuleEntry& Entry = g_Modules.Modules.Data[Index];
			if (Address >= Entry.Range.Base && Address < Entry.Range.Base + Entry.Range.Size)
			{
				return &Entry;
			}
		}
		return nullptr;
	}

	// Writes ModuleInfo for every module of Frames not yet written in this capture.
	// Unknown addresses re-scan the module list at most four times a second (a DLL loaded after the last scan).
	void DefineModulesLocked(ThreadBuffer& Buffer, const u64* Frames, u32 Count, bool& Rescanned);

	void DefineModules(ThreadBuffer& Buffer, const u64* Frames, u32 Count)
	{
		const u64 Begin = CPU::QPC();
		bool Rescanned = false;
		{
			xrCriticalSectionGuard Guard(g_Modules.Lock);
			DefineModulesLocked(Buffer, Frames, Count, Rescanned);
		}
		// Waiting for another thread's scan counts as well: every thread that needs a stack waits on this lock.
		WriteRecorderNote(Buffer, Rescanned ? "Trace: module scan" : "Trace: module lock wait", Begin, CPU::QPC());
	}

	void DefineModulesLocked(ThreadBuffer& Buffer, const u64* Frames, u32 Count, bool& Rescanned)
	{
		for (u32 Frame = 0; Frame < Count; Frame++)
		{
			ModuleEntry* Entry = FindModule(Frames[Frame]);
			if (Entry == nullptr && !Rescanned && CPU::QPC() - g_Modules.LastRefresh > CPU::qpc_freq / 4)
			{
				Rescanned = true;
				g_Modules.LastRefresh = CPU::QPC();
				Platform::EnumerateModules(AddModule, nullptr);
				Entry = FindModule(Frames[Frame]);
			}

			if (Entry == nullptr || Entry->Generation == Buffer.Generation)
			{
				continue;
			}

			Entry->Generation = Buffer.Generation;
			const u16 Length = TextLength(Entry->Range.Path);
			if (u8* Target = Reserve(Buffer, 1 + 8 + 8 + 2 + Length))
			{
				EventWriter Writer(Target);
				Writer.PutType(Trace::EventType::ModuleInfo);
				Writer.Put(Entry->Range.Base);
				Writer.Put(Entry->Range.Size);
				Writer.PutText(Entry->Range.Path, Length);
			}
		}
	}

	// Returns the key of a stack, defining it on this buffer's thread when it is new.
	u64 DefineFrames(ThreadBuffer& Buffer, const u64* Frames, u32 Count)
	{
		u64 Key = 0xcbf29ce484222325ull;
		for (u32 Frame = 0; Frame < Count; Frame++)
		{
			Key = (Key ^ Frames[Frame]) * 0x100000001b3ull;
			Key ^= Key >> 29;
		}
		Key = Key != 0 ? Key : 1;

		if (Buffer.Stacks.Insert(Key))
		{
			DefineModules(Buffer, Frames, Count);
			if (u8* Target = Reserve(Buffer, 1 + 8 + 1 + 8 * Count))
			{
				EventWriter Writer(Target);
				Writer.PutType(Trace::EventType::StackDef);
				Writer.Put(Key);
				Writer.Put(u8(Count));
				for (u32 Frame = 0; Frame < Count; Frame++)
				{
					Writer.Put(Frames[Frame]);
				}
			}
		}
		return Key;
	}

	// Captures the caller's stack and returns its key. 0: no stack.
	u64 DefineStack(ThreadBuffer& Buffer)
	{
		u64 Frames[Trace::MaxStackFrames];
		// Skips DefineStack and CTraceRecorder::Alloc; the allocator frames above them are hidden by the viewer.
		const u32 Count = Platform::CaptureStackTrace(Frames, Trace::MaxStackFrames, 2);
		return Count != 0 ? DefineFrames(Buffer, Frames, Count) : 0;
	}

	// Brackets one event of the calling thread. Writing is raised before ActiveChannels is checked and
	// Stop clears ActiveChannels before it waits for Writing, so a stopping capture never loses a block in use.
	class WriteScope
	{
	public:
		ThreadBuffer* Buffer = nullptr;

		explicit WriteScope(u32 Channels)
		{
			if (t_Local.Suppress)
			{
				return;
			}

			ThreadBuffer* Candidate = AcquireBuffer();
			if (Candidate == nullptr)
			{
				return;
			}

			Candidate->Writing.store(true, std::memory_order_seq_cst);
			if ((g_TraceRecorder.ActiveChannels.load(std::memory_order_seq_cst) & Channels) == 0)
			{
				Candidate->Writing.store(false, std::memory_order_release);
				return;
			}

			const u32 Generation = g_State.Generation.load(std::memory_order_relaxed);
			if (Candidate->Generation != Generation)
			{
				Candidate->Generation = Generation;
				Candidate->Names.Clear();
				Candidate->Stacks.Clear();
				Candidate->ScopeDepth = 0;
				Candidate->ScopeOverflow = 0;
				Candidate->Used = 0;
				WriteThreadInfo(*Candidate);
			}

			Buffer = Candidate;
		}

		~WriteScope()
		{
			if (Buffer != nullptr)
			{
				Buffer->Writing.store(false, std::memory_order_release);
			}
		}

		WriteScope(const WriteScope&) = delete;
		WriteScope& operator=(const WriteScope&) = delete;
	};

	// CPU sampling: every period, the stack of each recorded thread that used CPU since the last sample.
	// The sampler writes the samples into its own buffer; each names the thread it belongs to.
	void SamplerLoop()
	{
		g_TraceRecorder.SetThreadName("Trace Sampler");
		const u64 Self = u64(SDL_GetCurrentThreadID());
		xr_vector<Platform::ThreadSampler> Samplers(MaxThreads);
		u64 Frames[Trace::MaxSampleFrames];
		while (g_State.SamplerRunning.load(std::memory_order_acquire))
		{
			const u32 Period = std::max(g_State.SamplePeriodUs.load(std::memory_order_relaxed), 100u);
			Platform::WaitMicroseconds(Period);

			const u32 Count = g_State.ThreadCount.load(std::memory_order_acquire);
			for (u32 Index = 0; Index < Count && g_State.SamplerRunning.load(std::memory_order_relaxed); Index++)
			{
				const ThreadBuffer& Target = *g_State.Threads[Index];
				const u64 ThreadId = Target.OsThreadId;
				Platform::ThreadSampler& Sampler = Samplers[Index];
				if (Target.Dead || ThreadId == 0 || ThreadId == Self)
				{
					Sampler.Close();
					continue;
				}
				if ((!Sampler.IsOpen() || Sampler.ThreadId() != ThreadId) && !Sampler.Open(ThreadId))
				{
					continue;
				}

				const u64 Ticks = CPU::QPC();
				bool Idle = false;
				const u32 Depth = Sampler.Sample(Frames, Trace::MaxSampleFrames, Idle);
				if (Depth == 0)
				{
					continue;
				}

				// Every thread is running again here: allocating and locking are safe.
				WriteScope Scope(Trace::ChannelSamples);
				if (Scope.Buffer == nullptr)
				{
					continue;
				}
				const u64 Key = DefineFrames(*Scope.Buffer, Frames, Depth);
				if (u8* Target = Reserve(*Scope.Buffer, 1 + 8 + 8 + 8 + 4))
				{
					EventWriter Writer(Target);
					Writer.PutType(Trace::EventType::Sample);
					Writer.Put(Ticks);
					Writer.Put(ThreadId);
					Writer.Put(Key);
					Writer.Put(Period);
				}
			}
		}
	}

	void RetireBuffer(ThreadBuffer* Buffer)
	{
		Buffer->Writing.store(true, std::memory_order_seq_cst);
		if (g_TraceRecorder.ActiveChannels.load(std::memory_order_seq_cst) != 0 &&
			Buffer->Generation == g_State.Generation.load(std::memory_order_relaxed) && Buffer->Block != nullptr)
		{
			SubmitBlock(*Buffer);
		}
		Buffer->Writing.store(false, std::memory_order_release);

		xrCriticalSectionGuard Guard(g_State.QueueLock);
		Buffer->Dead = true;
	}

	void WriteFilledBlocks()
	{
		PodArray<FilledBlock> Pending;
		{
			xrCriticalSectionGuard Guard(g_State.QueueLock);
			Pending.Swap(g_State.Filled);
		}

		for (u32 Index = 0; Index < Pending.Count; Index++)
		{
			const FilledBlock& Block = Pending.Data[Index];
			const Trace::ChunkHeader Chunk = { Block.Slot, Block.Size };
			std::fwrite(&Chunk, sizeof(Chunk), 1, g_State.File);
			std::fwrite(Block.Data, 1, Block.Size, g_State.File);
			g_TraceServer.OnChunk(Chunk, Block.Data);
			g_State.BytesWritten.fetch_add(sizeof(Chunk) + Block.Size, std::memory_order_relaxed);
		}

		xrCriticalSectionGuard Guard(g_State.QueueLock);
		for (u32 Index = 0; Index < Pending.Count; Index++)
		{
			ReleaseBlockLocked(Pending.Data[Index].Data);
		}

		// Hand the storage back so the queue does not reallocate on every swap.
		if (g_State.Filled.Count == 0 && g_State.Filled.Capacity < Pending.Capacity)
		{
			Pending.Count = 0;
			Pending.Swap(g_State.Filled);
		}
		std::free(Pending.Data);
	}

	void WriterLoop()
	{
		t_Local.Suppress = true;
		while (true)
		{
			const bool Running = g_State.WriterRunning.load(std::memory_order_acquire);
			WriteFilledBlocks();
			if (!Running)
			{
				break;
			}
			std::this_thread::sleep_for(std::chrono::milliseconds(5));
		}
		std::fflush(g_State.File);
	}

	void MakeDefaultFileName(char* Target, size_t TargetSize)
	{
		char Stamp[64] = {};
		const std::time_t Now = std::time(nullptr);
		if (const std::tm* Local = std::localtime(&Now))
		{
			std::strftime(Stamp, sizeof(Stamp), "%Y.%m.%d-%H.%M.%S", Local);
		}

		string_path Name = {};
		xr_sprintf(Name, "traces/ixray-%s.ixtrace", Stamp);
		if (xr_FS != nullptr)
		{
			string_path Path = {};
			FS.update_path(Path, "$logs$", Name);
			CopyText(Target, TargetSize, Path);
		}
		else
		{
			CopyText(Target, TargetSize, Name);
		}
	}
}

bool CTraceRecorder::Start(u32 Channels, const char* FileName)
{
	Channels &= Trace::ChannelAll | Trace::ChannelStacks | Trace::ChannelSamples;
	// Stacks annotate allocations, so they need the memory channel.
	if ((Channels & Trace::ChannelStacks) != 0)
	{
		Channels |= Trace::ChannelMemory;
	}
	// Samples are shown against frames and scopes.
	if ((Channels & Trace::ChannelSamples) != 0)
	{
		if (Platform::IsThreadSamplingSupported())
		{
			Channels |= Trace::ChannelCpu;
		}
		else
		{
			Msg("! Trace: CPU sampling is not supported on this platform; recording without samples");
			Channels &= ~u32(Trace::ChannelSamples);
		}
	}
	xrCriticalSectionGuard Guard(g_State.ControlLock);
	if (Channels == 0 || ActiveChannels.load(std::memory_order_relaxed) != 0)
	{
		return false;
	}

	char Path[1024] = {};
	if (FileName != nullptr && FileName[0] != '\0')
	{
		CopyText(Path, sizeof(Path), FileName);
	}
	else
	{
		MakeDefaultFileName(Path, sizeof(Path));
	}

	std::error_code Error;
	const std::filesystem::path Parent = std::filesystem::path(Path).parent_path();
	if (!Parent.empty())
	{
		std::filesystem::create_directories(Parent, Error);
	}

	FILE* File = std::fopen(Path, "wb");
	if (File == nullptr)
	{
		Msg("! Trace: cannot create [%s]", Path);
		return false;
	}

	Trace::Header Header = {};
	memcpy(Header.FileMagic, Trace::Magic, sizeof(Trace::Magic));
	Header.FileVersion = Trace::Version;
	Header.Channels = Channels;
	Header.TickFrequency = CPU::qpc_freq != 0 ? CPU::qpc_freq : SDL_GetPerformanceFrequency();
	Header.StartTicks = CPU::QPC();
	Header.StartUnixTime = u64(std::time(nullptr));
	CopyText(Header.AppName, sizeof(Header.AppName), Core.ApplicationName);
	std::fwrite(&Header, sizeof(Header), 1, File);
	// The viewer gets the header before the writer thread can send any chunk.
	g_TraceServer.OnCaptureStarted(Header);

	g_State.File = File;
	CopyText(g_State.FileName, sizeof(g_State.FileName), Path);
	g_State.BytesWritten.store(sizeof(Header), std::memory_order_relaxed);

	u32 Generation = g_State.Generation.load(std::memory_order_relaxed) + 1;
	if (Generation == 0)
	{
		Generation = 1;
	}
	g_State.Generation.store(Generation, std::memory_order_relaxed);

	g_State.WriterRunning.store(true, std::memory_order_release);
	g_State.Writer = std::thread(WriterLoop);

	ActiveChannels.store(Channels, std::memory_order_seq_cst);
	if ((Channels & Trace::ChannelSamples) != 0)
	{
		g_State.SamplerRunning.store(true, std::memory_order_release);
		g_State.Sampler = std::thread(SamplerLoop);
	}
	Msg("* Trace: capture started [%s]%s%s%s%s", Path, (Channels & Trace::ChannelCpu) ? " cpu" : "", (Channels & Trace::ChannelMemory) ? " memory" : "",
		(Channels & Trace::ChannelStacks) ? " stacks" : "", (Channels & Trace::ChannelSamples) ? " samples" : "");
	return true;
}

void CTraceRecorder::Stop()
{
	xrCriticalSectionGuard Guard(g_State.ControlLock);
	if (ActiveChannels.load(std::memory_order_relaxed) == 0)
	{
		return;
	}

	ActiveChannels.store(0, std::memory_order_seq_cst);
	g_State.SamplerRunning.store(false, std::memory_order_release);
	if (g_State.Sampler.joinable())
	{
		g_State.Sampler.join();
	}

	// Buffers are never freed, so the slots below stay valid without the queue lock.
	const u32 Count = g_State.ThreadCount.load(std::memory_order_acquire);
	for (u32 Index = 0; Index < Count; Index++)
	{
		while (g_State.Threads[Index]->Writing.load(std::memory_order_acquire))
		{
			std::this_thread::yield();
		}
	}

	{
		xrCriticalSectionGuard QueueGuard(g_State.QueueLock);
		const u32 Total = g_State.ThreadCount.load(std::memory_order_relaxed);
		for (u32 Index = 0; Index < Total; Index++)
		{
			ThreadBuffer& Buffer = *g_State.Threads[Index];
			if (Buffer.Block == nullptr)
			{
				continue;
			}

			if (Buffer.Used == 0 || !g_State.Filled.Push({ Buffer.Slot, Buffer.Used, Buffer.Block }))
			{
				ReleaseBlockLocked(Buffer.Block);
			}
			Buffer.Block = nullptr;
			Buffer.Used = 0;
		}
	}

	g_State.WriterRunning.store(false, std::memory_order_release);
	if (g_State.Writer.joinable())
	{
		g_State.Writer.join();
	}

	std::fclose(g_State.File);
	g_State.File = nullptr;
	g_TraceServer.OnCaptureStopped(g_State.FileName);

	{
		xrCriticalSectionGuard QueueGuard(g_State.QueueLock);
		for (u32 Index = 0; Index < g_State.FreeBlocks.Count; Index++)
		{
			std::free(g_State.FreeBlocks.Data[Index]);
		}
		g_State.FreeBlocks.Count = 0;
	}

	Msg("* Trace: capture saved [%s], %llu bytes", g_State.FileName, (unsigned long long)g_State.BytesWritten.load(std::memory_order_relaxed));
}

bool CTraceRecorder::IsCapturing() const
{
	return ActiveChannels.load(std::memory_order_relaxed) != 0;
}

const char* CTraceRecorder::GetFileName() const
{
	return g_State.FileName;
}

u64 CTraceRecorder::GetBytesWritten() const
{
	return g_State.BytesWritten.load(std::memory_order_relaxed);
}

u32 CTraceRecorder::BeginScope(const char* Name)
{
	FlushLockWait();
	WriteScope Scope(Trace::ChannelCpu);
	if (Scope.Buffer == nullptr)
	{
		return 0;
	}

	ThreadBuffer& Buffer = *Scope.Buffer;
	const u64 Key = DefineName(Buffer, Name);
	if (u8* Target = Reserve(Buffer, 1 + 8 + 8))
	{
		EventWriter Writer(Target);
		Writer.PutType(Trace::EventType::ScopeBegin);
		Writer.Put(CPU::QPC());
		Writer.Put(Key);
	}

	if (Buffer.ScopeDepth < MaxScopeDepth)
	{
		Buffer.Scopes[Buffer.ScopeDepth++] = Key;
	}
	else
	{
		Buffer.ScopeOverflow++;
	}
	return Buffer.Generation;
}

void CTraceRecorder::EndScope(u32 Generation)
{
	FlushLockWait();
	WriteScope Scope(Trace::ChannelCpu);
	if (Scope.Buffer == nullptr || Scope.Buffer->Generation != Generation)
	{
		return;
	}

	ThreadBuffer& Buffer = *Scope.Buffer;
	if (u8* Target = Reserve(Buffer, 1 + 8))
	{
		EventWriter Writer(Target);
		Writer.PutType(Trace::EventType::ScopeEnd);
		Writer.Put(CPU::QPC());
	}

	if (Buffer.ScopeOverflow != 0)
	{
		Buffer.ScopeOverflow--;
	}
	else if (Buffer.ScopeDepth != 0)
	{
		Buffer.ScopeDepth--;
	}
}

void CTraceRecorder::ScopeText(const char* Text)
{
	WriteScope Scope(Trace::ChannelCpu);
	if (Scope.Buffer == nullptr || Text == nullptr)
	{
		return;
	}

	const u16 Length = TextLength(Text);
	if (u8* Target = Reserve(*Scope.Buffer, 1 + 2 + Length))
	{
		EventWriter Writer(Target);
		Writer.PutType(Trace::EventType::ScopeText);
		Writer.PutText(Text, Length);
	}
}

void CTraceRecorder::Span(const char* Name, u64 BeginTicks, u64 EndTicks)
{
	WriteScope Scope(Trace::ChannelCpu);
	if (Scope.Buffer == nullptr)
	{
		return;
	}

	const u64 Key = DefineName(*Scope.Buffer, Name);
	if (u8* Target = Reserve(*Scope.Buffer, 1 + 8 + 8 + 8))
	{
		EventWriter Writer(Target);
		Writer.PutType(Trace::EventType::Span);
		Writer.Put(BeginTicks);
		Writer.Put(EndTicks);
		Writer.Put(Key);
	}
}

// A contended lock wait of this thread, written at its next scope event, outside any recorder lock.
void CTraceRecorder::FlushLockWait()
{
	u64 Begin = 0;
	u64 End = 0;
	if (LockMonitor::TakePendingWait(Begin, End) && HasChannel(Trace::ChannelCpu))
	{
		PastScope("Lock wait", Begin, End);
	}
}

void CTraceRecorder::PastScope(const char* Name, u64 BeginTicks, u64 EndTicks)
{
	WriteScope Scope(Trace::ChannelCpu);
	if (Scope.Buffer == nullptr)
	{
		return;
	}

	const u64 Key = DefineName(*Scope.Buffer, Name);
	if (u8* Target = Reserve(*Scope.Buffer, 1 + 8 + 8 + 1 + 8))
	{
		EventWriter Writer(Target);
		Writer.PutType(Trace::EventType::ScopeBegin);
		Writer.Put(BeginTicks);
		Writer.Put(Key);
		Writer.PutType(Trace::EventType::ScopeEnd);
		Writer.Put(EndTicks);
	}
}

void CTraceRecorder::Frame()
{
	WriteScope Scope(Trace::ChannelAll);
	if (Scope.Buffer == nullptr)
	{
		return;
	}

	if (u8* Target = Reserve(*Scope.Buffer, 1 + 8))
	{
		EventWriter Writer(Target);
		Writer.PutType(Trace::EventType::Frame);
		Writer.Put(CPU::QPC());
	}
}

void CTraceRecorder::Message(const char* Text)
{
	WriteScope Scope(Trace::ChannelCpu);
	if (Scope.Buffer == nullptr || Text == nullptr)
	{
		return;
	}

	const u16 Length = TextLength(Text);
	if (u8* Target = Reserve(*Scope.Buffer, 1 + 8 + 2 + Length))
	{
		EventWriter Writer(Target);
		Writer.PutType(Trace::EventType::Message);
		Writer.Put(CPU::QPC());
		Writer.PutText(Text, Length);
	}
}

void CTraceRecorder::SetThreadName(const char* Name)
{
	// Pool workers are named when the pool starts them. Tasks that "register" the worker they
	// happen to run on (a leftover of the Optick API) must not rename it for everything it runs later.
	if (Name == nullptr || t_Local.Suppress || t_Local.Named)
	{
		return;
	}

	ThreadBuffer* Buffer = AcquireBuffer();
	if (Buffer == nullptr)
	{
		return;
	}

	t_Local.Named = true;
	CopyText(Buffer->Name, sizeof(Buffer->Name), Name);
	LockMonitor::NameThread(Name);
	WriteScope Scope(Trace::ChannelAll);
	if (Scope.Buffer != nullptr)
	{
		WriteThreadInfo(*Scope.Buffer);
	}
}

void CTraceRecorder::Alloc(const void* Address, size_t Size, const char* Category)
{
	if (Address == nullptr)
	{
		return;
	}

	WriteScope Scope(Trace::ChannelMemory);
	if (Scope.Buffer == nullptr)
	{
		return;
	}

	ThreadBuffer& Buffer = *Scope.Buffer;
	const ThreadLocalData& Local = t_Local;
	const char* Tag = Local.TagDepth != 0 && Local.TagOverflow == 0 ? Local.Tags[Local.TagDepth - 1] : Category;
	const u64 TagKey = DefineName(Buffer, Tag);
	const u64 ScopeKey = Buffer.ScopeDepth != 0 ? Buffer.Scopes[Buffer.ScopeDepth - 1] : 0;

	u64 StackKey = 0;
	if (HasChannel(Trace::ChannelStacks))
	{
		ThreadLocalData& Mutable = t_Local;
		const u32 Every = g_Modules.SampleEvery.load(std::memory_order_relaxed);
		if (++Mutable.StackCounter >= Every)
		{
			Mutable.StackCounter = 0;
			StackKey = DefineStack(Buffer);
		}
	}

	if (u8* Target = Reserve(Buffer, 1 + 8 * 5 + (StackKey != 0 ? 8 : 0)))
	{
		EventWriter Writer(Target);
		Writer.PutType(StackKey != 0 ? Trace::EventType::AllocStack : Trace::EventType::Alloc);
		Writer.Put(CPU::QPC());
		Writer.Put(u64(reinterpret_cast<uintptr_t>(Address)));
		Writer.Put(u64(Size));
		Writer.Put(TagKey);
		Writer.Put(ScopeKey);
		if (StackKey != 0)
		{
			Writer.Put(StackKey);
		}
	}
}

void CTraceRecorder::SetStackSampling(u32 Every)
{
	g_Modules.SampleEvery.store(std::max(Every, 1u), std::memory_order_relaxed);
}

u32 CTraceRecorder::GetStackSampling() const
{
	return g_Modules.SampleEvery.load(std::memory_order_relaxed);
}

void CTraceRecorder::SetSamplePeriod(u32 Microseconds)
{
	g_State.SamplePeriodUs.store(std::clamp(Microseconds, 100u, 100000u), std::memory_order_relaxed);
}

u32 CTraceRecorder::GetSamplePeriod() const
{
	return g_State.SamplePeriodUs.load(std::memory_order_relaxed);
}

void CTraceRecorder::Free(const void* Address)
{
	if (Address == nullptr)
	{
		return;
	}

	WriteScope Scope(Trace::ChannelMemory);
	if (Scope.Buffer == nullptr)
	{
		return;
	}

	if (u8* Target = Reserve(*Scope.Buffer, 1 + 8 + 8))
	{
		EventWriter Writer(Target);
		Writer.PutType(Trace::EventType::Free);
		Writer.Put(CPU::QPC());
		Writer.Put(u64(reinterpret_cast<uintptr_t>(Address)));
	}
}

void CTraceRecorder::SuppressCurrentThread()
{
	t_Local.Suppress = true;
}

void CTraceRecorder::PushMemoryTag(const char* Tag)
{
	ThreadLocalData& Local = t_Local;
	if (Local.TagDepth < MaxTagDepth && Local.TagOverflow == 0)
	{
		Local.Tags[Local.TagDepth++] = Tag;
	}
	else
	{
		Local.TagOverflow++;
	}
}

void CTraceRecorder::PopMemoryTag()
{
	ThreadLocalData& Local = t_Local;
	if (Local.TagOverflow != 0)
	{
		Local.TagOverflow--;
	}
	else if (Local.TagDepth != 0)
	{
		Local.TagDepth--;
	}
}

u32 Trace::ParseChannels(const char* Text)
{
	if (Text == nullptr || Text[0] == '\0')
	{
		return ChannelAll;
	}

	u32 Channels = 0;
	const char* Cursor = Text;
	while (*Cursor != '\0' && *Cursor != ' ')
	{
		const char* End = Cursor;
		while (*End != '\0' && *End != ',' && *End != ' ')
		{
			End++;
		}

		const size_t Length = size_t(End - Cursor);
		auto Is = [&](const char* Name) { return Length == strlen(Name) && strncmp(Cursor, Name, Length) == 0; };
		if (Is("cpu"))
		{
			Channels |= ChannelCpu;
		}
		else if (Is("memory") || Is("mem"))
		{
			Channels |= ChannelMemory;
		}
		else if (Is("all"))
		{
			Channels |= ChannelAll;
		}
		else if (Is("stacks") || Is("callstacks"))
		{
			Channels |= ChannelMemory | ChannelStacks;
		}
		else if (Is("samples") || Is("sampling"))
		{
			Channels |= ChannelCpu | ChannelSamples;
		}

		Cursor = *End == ',' ? End + 1 : End;
	}
	return Channels;
}
#endif
