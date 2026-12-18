#pragma once
#include "../xrCore/xrCore.h"

extern RHI_API void* g_pAnnotation;

class RHI_API CRHIGPUMark
{
public:
	CRHIGPUMark(const char* name, const wchar_t* wname);
	virtual ~CRHIGPUMark();

private:
	void* Annotation = nullptr;
};

#define QUERY_MAX_COUNT 1024

struct RHI_GPU_EVENT_STATS
{
	u64 freq;
	u64 begin;
	u64 end;
	u64 stack;
	shared_str name;
};

struct RHI_GPU_EVENT
{
	u64 count;
	xr_array<RHI_GPU_EVENT_STATS, QUERY_MAX_COUNT> events;
};

// GPU_EVENT annotates the command stream for RenderDoc/PIX; the trace records the CPU side of the pass.
#ifdef IXR_WINDOWS
#	ifdef IXRAY_TRACE
#		define GPU_EVENT(Name) CRHIGPUMark pixEvent##Name(#Name, L#Name); PROF_EVENT(#Name)
#	else
#		define GPU_EVENT(Name) CRHIGPUMark pixEvent##Name(#Name, L#Name);
#	endif
#else
#	define GPU_EVENT(name)
#endif