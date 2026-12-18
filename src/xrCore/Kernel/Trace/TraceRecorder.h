#pragma once

#ifdef IXRAY_TRACE
#include "TraceFormat.h"

// Records CPU scopes, frames, messages and heap allocations into an .ixtrace file for xrInsights.
// Every thread writes into its own block; full blocks are handed to a writer thread, so the hot path takes
// no lock. Nothing is recorded while no capture is running: each entry point first reads ActiveChannels.
class XRCORE_API CTraceRecorder
{
public:
	xr_atomic_u32 ActiveChannels = 0;

	// FileName is an absolute path; null picks $logs$/traces/<app>-<date>-<time>.ixtrace.
	bool Start(u32 Channels, const char* FileName = nullptr);
	void Stop();
	bool IsCapturing() const;
	// Path of the running capture, or of the last finished one.
	const char* GetFileName() const;
	u64 GetBytesWritten() const;

	// Returns a non-zero capture generation when the scope was recorded; pass it back to EndScope.
	u32 BeginScope(const char* Name);
	void EndScope(u32 Generation);
	void ScopeText(const char* Text);
	void Span(const char* Name, u64 BeginTicks, u64 EndTicks);
	// A finished scope of the calling thread, nested in its open scopes (lock waits).
	void PastScope(const char* Name, u64 BeginTicks, u64 EndTicks);

private:
	void FlushLockWait();

public:
	void Frame();
	void Message(const char* Text);
	// Only the first call on a thread takes effect.
	void SetThreadName(const char* Name);

	// Category is used as the tag when no PROF_MEM_TAG is active on the thread.
	void Alloc(const void* Address, size_t Size, const char* Category = nullptr);
	void Free(const void* Address);
	void PushMemoryTag(const char* Tag);
	void PopMemoryTag();
	// The calling thread (a profiler service thread) is never recorded.
	void SuppressCurrentThread();
	// With the stacks channel, record the call stack of every Nth allocation (1 = all).
	void SetStackSampling(u32 Every);
	u32 GetStackSampling() const;
	// CPU sampling period of the samples channel, in microseconds (default 1000, i.e. 1 kHz). Applies immediately.
	void SetSamplePeriod(u32 Microseconds);
	u32 GetSamplePeriod() const;

	bool HasChannel(u32 Channel) const
	{
		return (ActiveChannels.load(std::memory_order_relaxed) & Channel) != 0;
	}
};

extern XRCORE_API CTraceRecorder g_TraceRecorder;

namespace Trace
{
	// Parses "cpu,memory,stacks" (also "all" = cpu and memory); an empty or null string selects cpu and memory.
	// "stacks" implies "memory".
	XRCORE_API u32 ParseChannels(const char* Text);

	inline xr_string TagValue(const char* Value)
	{
		return Value != nullptr ? Value : "";
	}

	inline xr_string TagValue(const xr_string& Value)
	{
		return Value;
	}

	template <typename T>
	xr_string TagValue(T Value) requires std::is_arithmetic_v<T>
	{
		return xr_string(std::to_string(Value).c_str());
	}
}

class CTraceScope
{
	u32 Generation;

public:
	CTraceScope(const char* Name) : Generation(g_TraceRecorder.HasChannel(Trace::ChannelCpu) ? g_TraceRecorder.BeginScope(Name) : 0)
	{
	}

	~CTraceScope()
	{
		if (Generation != 0)
		{
			g_TraceRecorder.EndScope(Generation);
		}
	}

	CTraceScope(const CTraceScope&) = delete;
	CTraceScope& operator=(const CTraceScope&) = delete;
};

// Allocations made inside the scope are reported under Tag in Memory Insights. Tag must be a string literal.
class CTraceMemoryTag
{
public:
	CTraceMemoryTag(const char* Tag)
	{
		g_TraceRecorder.PushMemoryTag(Tag);
	}

	~CTraceMemoryTag()
	{
		g_TraceRecorder.PopMemoryTag();
	}

	CTraceMemoryTag(const CTraceMemoryTag&) = delete;
	CTraceMemoryTag& operator=(const CTraceMemoryTag&) = delete;
};
#endif
