/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#pragma once

// A pass of the frame, named for whoever reads the frame: an annotation, and its time while the times are asked for
class RHI_API CRHIGPUMark
{
public:
	explicit CRHIGPUMark(const char* Name, const void* Location = nullptr);
	~CRHIGPUMark();

	CRHIGPUMark(const CRHIGPUMark&) = delete;
	CRHIGPUMark& operator=(const CRHIGPUMark&) = delete;

private:
	s32 Index;
	void* OptickEvent = nullptr;
	void* TracyZone = nullptr;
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

namespace NriEvents
{
	extern RHI_API bool IsTimed;

	// The frame's marks are timed between the two, from the thread that records the frame
	RHI_API void BeginFrame();
	RHI_API void EndFrame();
	// The last frame whose times are all there
	RHI_API const RHI_GPU_EVENT& Results();
	RHI_API void Collect();
	void Create();
	void OnFrame();
	void Destroy();
	// Writes the GPU crash dump with the passes last submitted. D3D11 keeps no record of its own
	void ReportTrail(bool IsExact = false);
} // namespace NriEvents

#ifdef IXR_WINDOWS
#	ifdef DEBUG_DRAW
#		ifdef IXRAY_PROFILER
#			define GPU_EVENT(Name)	CRHIGPUMark	pixEvent##Name(#Name); PROF_EVENT(#Name)
#		elifdef IXRAY_PROFILER_TRACY
#			include <tracy/Tracy.hpp>
#			define GPU_EVENT(Name) static constexpr tracy::SourceLocationData pixSource##Name { #Name, TracyFunction, TracyFile, (u32)TracyLine, 0 }; CRHIGPUMark pixEvent##Name(#Name, &pixSource##Name);
#		else
#			define GPU_EVENT(Name)	CRHIGPUMark pixEvent##Name(#Name);
#		endif
#	else
#		define GPU_EVENT(Name)	CRHIGPUMark pixEvent##Name(#Name);
#	endif
#else
#	define GPU_EVENT(name)
#endif
