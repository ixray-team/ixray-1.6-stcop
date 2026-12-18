#pragma once

#include "Kernel/Trace/TraceFormat.h"

#include <memory>

namespace Insights
{
	constexpr u32 None = u32(-1);

	struct Scope
	{
		double Begin;
		double End;
		double Exclusive;
		u32 Timer;
		u32 Parent;
		u32 Depth;
		u32 Text;
	};

	struct Track
	{
		xr_string Name;
		u64 OsThreadId = 0;
		bool Script = false;
		// For a thread track: its script track, if any. For a script track: the thread it runs on.
		u32 Partner = None;
		xr_vector<Scope> Scopes;
		// Scope indices per depth. Scopes of one depth do not overlap, so Begin and End are both ascending.
		xr_vector<xr_vector<u32>> Levels;
	};

	struct Message
	{
		double Time;
		u32 Track;
		xr_string Text;
	};

	struct Allocation
	{
		u64 Address;
		u64 Size;
		double AllocTime;
		double FreeTime; // infinity while the block is still live at the end of the capture
		u32 Tag;
		u32 Track;
		u32 Scope; // index into Tracks[Track].Scopes of the innermost open scope, or None
		u32 Timer; // innermost scope recorded by the engine, or None
		u32 Stack; // index into TraceData::Stacks, or None when the stack was not sampled
	};

	// A recorded call stack: Count return addresses in TraceData::StackFrames from First, innermost first.
	struct CallStack
	{
		u32 First;
		u32 Count;
	};

	// A CPU sample: the stack of a thread at Time, standing for Period seconds of its CPU time.
	struct CpuSample
	{
		double Time;
		u64 OsThreadId;
		u32 Stack;
		float Period;
	};

	struct ModuleInfo
	{
		u64 Base;
		u64 Size;
		xr_string Path;
	};

	struct TagInfo
	{
		xr_string Name;
		u64 AllocCount = 0;
		u64 AllocBytes = 0;
		double PeakBytes = 0;
		double FinalBytes = 0;
	};

	struct ThreadMemory
	{
		u64 AllocCount = 0;
		u64 FreeCount = 0;
		u64 AllocBytes = 0;
		u64 FreedBytes = 0;
	};

	// Live bytes of the allocations made during the capture, sampled every BucketDuration.
	// Grows while a live capture streams in.
	struct MemorySeries
	{
		static constexpr double BucketDuration = 0.01;
		xr_vector<float> Total;
		xr_vector<float> TotalPeak;
		xr_vector<xr_vector<float>> PerTag;
	};

	class TraceBuilder;

	class TraceData
	{
	public:
		TraceData();
		~TraceData();
		TraceData(const TraceData&) = delete;
		TraceData& operator=(const TraceData&) = delete;

		xr_string Path;
		Trace::Header Header = {};
		u64 FileSize = 0;
		double Duration = 0;
		u64 EventCount = 0;
		// True while a live capture is still streaming in.
		bool Live = false;
		// Bumped whenever derived data changes; views refresh their caches on a new value.
		u64 Revision = 0;

		xr_vector<xr_string> Timers;
		xr_vector<xr_string> Texts;
		xr_vector<Track> Tracks;
		// Thread tracks followed by their script tracks.
		xr_vector<u32> DisplayOrder;
		xr_vector<double> Frames;
		xr_vector<Message> Messages;

		xr_vector<Allocation> Allocations; // ordered by AllocTime
		xr_vector<TagInfo> Tags;		   // 0 is "Untagged"
		xr_vector<ThreadMemory> ThreadStats; // per track
		MemorySeries Memory;
		u64 UntrackedFrees = 0;

		xr_vector<CallStack> Stacks;
		xr_vector<u64> StackFrames;
		xr_vector<ModuleInfo> Modules;

		xr_vector<CpuSample> Samples; // in time order
		bool HasSamples() const
		{
			return !Samples.empty();
		}

		bool HasStacks() const
		{
			return (Header.Channels & Trace::ChannelStacks) != 0;
		}

		// Module that contains Address, or None.
		u32 FindModule(u64 Address) const;

		bool Load(const char* FileName, xr_atomic_float& Progress, xr_string& Error);

		// Incremental building, used by Load and by live streaming.
		void Begin(const Trace::Header& Source, bool IsLive);
		void Feed(u32 Slot, const u8* Data, u32 Size);
		// Live only: publishes what has arrived. Memory older than a short lag window is matched.
		void Refresh();
		// Closes open scopes and matches every remaining allocation.
		void Finish();

		bool HasCpu() const
		{
			return (Header.Channels & Trace::ChannelCpu) != 0;
		}

		bool HasMemory() const
		{
			return (Header.Channels & Trace::ChannelMemory) != 0;
		}

		// Index of the frame that contains Time, or None before the first frame.
		u32 FindFrame(double Time) const;
		double FrameEnd(u32 Frame) const;
		u32 MemoryBucket(double Time) const;
		// End of a scope for display: an open scope of a live capture ends now.
		double ScopeEnd(const Scope& Item) const;

	private:
		// std::unique_ptr: the xr deleter needs the complete type where the member is declared.
		std::unique_ptr<TraceBuilder> Builder;
	};

	xr_string FormatTime(double Seconds);
	xr_string FormatBytes(double Bytes);
	u32 NameColor(const char* Name, float Alpha = 1.0f);
}
