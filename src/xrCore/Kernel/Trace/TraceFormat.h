#pragma once

// Binary layout of an .ixtrace capture. The recorder in xrCore writes it and xrInsights reads it.
//
// File: Header, then a sequence of chunks until the end of the file.
// Chunk: ChunkHeader, then ChunkHeader::Size bytes of events produced by one thread.
// Event: one EventType byte, then the payload listed next to the type. Fields are little-endian and unaligned.
// Name keys are the addresses of stable strings in the recording process; a NameDef event maps a key to its text
// before the first event that uses it on the same thread. Key 0 means "no name".
namespace Trace
{
	constexpr char Magic[8] = { 'I', 'X', 'T', 'R', 'A', 'C', 'E', '\0' };
	// 2: allocation call stacks (StackDef, ModuleInfo, AllocStack). 3: CPU samples (Sample).
	// Readers accept every version up to this one.
	constexpr u32 Version = 3;
	constexpr u32 MaxStackFrames = 32;
	constexpr u32 MaxSampleFrames = 64;
	constexpr u32 MaxTextLength = 1024;
	constexpr u32 AppNameLength = 64;

	enum EChannel : u32
	{
		ChannelCpu = 1u << 0,
		ChannelMemory = 1u << 1,
		// Call stack of every (or every Nth) allocation; requires ChannelMemory and costs ~1-3 us per allocation.
		ChannelStacks = 1u << 2,
		// Periodic call stacks of every recorded thread (CPU sampling); implies ChannelCpu. Windows x64 only for now.
		ChannelSamples = 1u << 3,
		ChannelAll = ChannelCpu | ChannelMemory
	};

	struct Header
	{
		char FileMagic[8];
		u32 FileVersion;
		u32 Channels;
		u64 TickFrequency;
		u64 StartTicks;
		u64 StartUnixTime;
		char AppName[AppNameLength];
	};

	struct ChunkHeader
	{
		u32 ThreadSlot;
		u32 Size;
	};

	enum class EventType : u8
	{
		ThreadInfo = 1, // u64 OsThreadId, u16 Length, char[Length] Name
		NameDef,		// u64 Key, u16 Length, char[Length] Text
		ScopeBegin,		// u64 Ticks, u64 NameKey
		ScopeEnd,		// u64 Ticks
		ScopeText,		// u16 Length, char[Length] Text; annotates the innermost open scope
		Span,			// u64 BeginTicks, u64 EndTicks, u64 NameKey; a finished script marker
		Frame,			// u64 Ticks
		Message,		// u64 Ticks, u16 Length, char[Length] Text
		Alloc,			// u64 Ticks, u64 Address, u64 Size, u64 TagKey, u64 ScopeKey
		Free,			// u64 Ticks, u64 Address
		StackDef,		// u64 Key, u8 Count, u64[Count] return addresses, innermost first
		ModuleInfo,		// u64 Base, u64 Size, u16 Length, char[Length] Path; a module that a defined stack points into
		AllocStack,		// Alloc fields, then u64 StackKey
		Sample,			// u64 Ticks, u64 OsThreadId, u64 StackKey, u32 PeriodUs; written by the sampler thread for the thread it sampled
	};

	// Live streaming over TCP. Every message is a MessageHeader followed by Size bytes.
	// Engine to viewer: Status, then for each capture Header, Chunk... and End.
	// Viewer to engine: Start and Stop.
	namespace Net
	{
		constexpr u16 DefaultPort = 1950;
		constexpr u32 MaxCommandSize = 4096;

		enum class EMessage : u32
		{
			Status = 1, // u32 ActiveChannels, then the capture file name (no terminator)
			Header,		// Trace::Header
			Chunk,		// ChunkHeader, then ChunkHeader::Size bytes of events
			End,		// the saved capture file name
			Start = 100, // u32 Channels
			Stop,
		};

		struct MessageHeader
		{
			u32 Type;
			u32 Size;
		};
	}

	static_assert(sizeof(Header) == 104);
	static_assert(sizeof(ChunkHeader) == 8);
}
