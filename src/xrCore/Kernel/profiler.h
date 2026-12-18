#pragma once

// Instrumentation macros. Scopes feed the in-game overlay (Debug -> Profiler) whenever DEBUG_DRAW is on;
// with IXRAY_PROFILER they also feed the trace recorder, whose .ixtrace captures are opened in xrInsights.
// The recorder lives in Kernel/Trace and is declared after the core types in xrCore.h.
#if defined(DEBUG_DRAW) && defined(IXRAY_PROFILER)
#	define IXRAY_TRACE
#else
#	undef IXRAY_PROFILER
#endif

#define PROF_CONCAT_INNER(A, B) A##B
#define PROF_CONCAT(A, B) PROF_CONCAT_INNER(A, B)

#ifdef DEBUG_DRAW
#	define PROF_SCOPE(Name) CProfileScope PROF_CONCAT(ProfileScope, __LINE__)(Name);
#	define PROF_NAME_THREAD(Name) g_FrameProfiler.SetThreadName(Name);
#else
#	define PROF_SCOPE(Name)
#	define PROF_NAME_THREAD(Name)
#endif

#ifdef IXRAY_TRACE
#	define PROF_THREAD(Name) g_TraceRecorder.SetThreadName(Name); PROF_NAME_THREAD(Name)
#	define PROF_FRAME(Name) if (g_TraceRecorder.IsCapturing()) { g_TraceRecorder.Frame(); }
#	define PROF_EVENT(Name) CTraceScope PROF_CONCAT(TraceScope, __LINE__)(Name); PROF_SCOPE(Name)
#	define PROF_EVENT_DYNAMIC(Text) if (g_TraceRecorder.HasChannel(Trace::ChannelCpu)) { g_TraceRecorder.ScopeText(Text); }
#	define PROF_TAG(Name, Value) if (g_TraceRecorder.HasChannel(Trace::ChannelCpu)) { g_TraceRecorder.ScopeText(xr_string(Name).append(": ").append(Trace::TagValue(Value)).c_str()); }
#	define PROF_MESSAGE(Text) if (g_TraceRecorder.HasChannel(Trace::ChannelCpu)) { g_TraceRecorder.Message(Text); }
#	define PROF_MEM_TAG(Tag) CTraceMemoryTag PROF_CONCAT(TraceMemoryTag, __LINE__)(Tag);
#	define PROF_MEM_ALLOC_CAPTURE(Ptr, Size, Category) if (g_TraceRecorder.HasChannel(Trace::ChannelMemory)) { g_TraceRecorder.Alloc(Ptr, Size, Category); }
#	define PROF_MEM_FREE_CAPTURE(Ptr) if (g_TraceRecorder.HasChannel(Trace::ChannelMemory)) { g_TraceRecorder.Free(Ptr); }
#else
#	define PROF_THREAD(Name) PROF_NAME_THREAD(Name)
#	define PROF_FRAME(Name)
#	define PROF_EVENT(Name) PROF_SCOPE(Name)
#	define PROF_EVENT_DYNAMIC(Text)
#	define PROF_TAG(Name, Value)
#	define PROF_MESSAGE(Text)
#	define PROF_MEM_TAG(Tag)
#	define PROF_MEM_ALLOC_CAPTURE(Ptr, Size, Category)
#	define PROF_MEM_FREE_CAPTURE(Ptr)
#endif

// Thread naming aliases kept for existing call sites.
#define PROF_REGISTER_THREAD(Name) PROF_THREAD(Name)
#define PROF_START_THREAD(Name) PROF_THREAD(Name)
#define PROF_STOP_THREAD()
