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
#include "../RHI.h"
#include "NriEvents.h"
#include "NriDevice.h"
#include "NriNative.h"

#ifdef IXR_WINDOWS
#include <d3d11_4.h>
#endif

#if defined(IXRAY_PROFILER_TRACY) && defined(IXR_WINDOWS)
#include <optional>
#include <tracy/TracyD3D11.hpp>
#include <tracy/TracyD3D12.hpp>

namespace
{
TracyD3D11Ctx g_tracyD3D11GPUContext = nullptr;
TracyD3D12Ctx g_tracyD3D12GPUContext = nullptr;
}

struct TracyScope
{
	std::optional<tracy::D3D11ZoneScope> Zone11;
	std::optional<tracy::D3D12ZoneScope> Zone12;
};
#endif

#include <NRI.h>

bool NriEvents::IsTimed = false;

namespace
{
constexpr u32 SlotCount = 4; // frames between the queries of a frame and the same ones again
constexpr s32 NotMarked = -2;
constexpr s32 NotTimed = -1;
constexpr u32 TrailDepth = 32;
constexpr u32 TrailLength = 64;

struct TimedFrame
{
	nri::QueryPool* Queries;
	nri::Buffer* Readback;
	u64 Fence;
	u64 Serial;
	RHI_GPU_EVENT Events;
};

TimedFrame Slots[SlotCount] = {};
RHI_GPU_EVENT Last = {};
u64 LastSerial = 0;
u64 Serial = 0;
u32 Depth = 0;
s32 FrameIndex = NotTimed;
bool IsFrameTimed = false;

const char* TrailStack[TrailDepth];
u32 TrailOpen = 0;
const char* Trail[TrailLength];
u32 TrailWritten = 0;

// On D3D11 a mark is a command buffer of its own, run at once: only where somebody reads it
bool IsRead()
{
#ifdef IXR_WINDOWS
	static const bool HasTool = GetModuleHandleA("renderdoc.dll") || GetModuleHandleA("Nvda.Graphics.Interception.dll");
	return NriEvents::IsTimed || HasTool;
#else
	return NriEvents::IsTimed;
#endif
}

void WaitForPass()
{
#ifdef IXR_WINDOWS
	NriDevice& Owner = *GRHI->Nri;
	Owner.CoreApi().QueueWaitIdle(Owner.Queue);
	const HRESULT Result = static_cast<ID3D11Device*>(Owner.NativeDevice())->GetDeviceRemovedReason();

	if (FAILED(Result))
	{
		NriEvents::ReportTrail(true);
		R_CHK(Result);
	}
#endif
}

s32 Begin(const char* Name)
{
	NriDevice& Owner = *GRHI->Nri;

	if (GRHI->APILevel == ERHI_API_LAYER::D3D11)
	{
		if (TrailOpen < TrailDepth)
		{
			TrailStack[TrailOpen] = Name;
		}

		++TrailOpen;
		Trail[TrailWritten++ % TrailLength] = Name;

		if (!IsRead())
		{
			return NotMarked;
		}
	}

	nri::CommandBuffer& Commands = Owner.BeginEvent(Name);
	s32 Index = NotTimed;
	const u32 Slot = u32(Serial % SlotCount);
	TimedFrame& Frame = Slots[Slot];

	if (IsFrameTimed && Frame.Events.count < QUERY_MAX_COUNT)
	{
		const u32 Event = u32(Frame.Events.count++);
		Frame.Events.events[Event] = { Owner.CoreApi().GetDeviceDesc(*Owner.Device).other.timestampFrequencyHz, 0, 0, Depth++, Name };
		Owner.CoreApi().CmdEndQuery(Commands, *Frame.Queries, Event * 2);
		Index = s32(Slot * QUERY_MAX_COUNT + Event);
	}

	Owner.Give(Commands);
	return Index;
}

void End(s32 Index)
{
	NriDevice& Owner = *GRHI->Nri;

	if (Index != NotMarked)
	{
		nri::CommandBuffer& Commands = Owner.Record();

		if (Index >= 0)
		{
			Owner.CoreApi().CmdEndQuery(Commands, *Slots[u32(Index) / QUERY_MAX_COUNT].Queries, u32(Index) % QUERY_MAX_COUNT * 2 + 1);
			Depth -= Depth != 0;
		}

		Owner.EndEvent(Commands);
	}

	if (GRHI->APILevel == ERHI_API_LAYER::D3D11)
	{
		if (Core.ParamsData.test(ECoreParams::gpu_dump))
		{
			WaitForPass();
		}

		--TrailOpen;
	}
}
} // namespace

void NriEvents::ReportTrail(bool IsExact)
{
	xr_string Text = IsExact ? "Lost while the GPU ran: " : "Passes open when the loss was noticed: ";

	for (u32 Level = 0; Level < std::min(TrailOpen, TrailDepth); ++Level)
	{
		Text += Level ? "/" : "";
		Text += TrailStack[Level];
	}

	Text += "\r\nLast passes submitted, newest first:";

	for (u32 Age = 1; Age <= std::min(TrailWritten, TrailLength); ++Age)
	{
		Text += " ";
		Text += Trail[(TrailWritten - Age) % TrailLength];
	}

#ifdef IXR_WINDOWS
	GRHI->Nri->ReportLoss(u32(static_cast<ID3D11Device*>(GRHI->Nri->NativeDevice())->GetDeviceRemovedReason()), Text.c_str());
#endif
}

void NriEvents::BeginFrame()
{
	if (!IsTimed || !GRHI->Nri)
	{
		return;
	}

	NriDevice& Owner = *GRHI->Nri;
	const nri::CoreInterface& Api = Owner.CoreApi();
	TimedFrame& Frame = Slots[(Serial + 1) % SlotCount];

	// A frame whose queries the GPU still has to write is not timed
	if (Frame.Fence > Owner.CompletedFence())
	{
		return;
	}

	if (!Frame.Queries)
	{
		nri::BufferDesc Desc = {};
		Desc.size = QUERY_MAX_COUNT * 2 * sizeof(u64);

		if (Api.CreateQueryPool(*Owner.Device, { nri::QueryType::TIMESTAMP, QUERY_MAX_COUNT * 2 }, Frame.Queries) != nri::Result::SUCCESS || Api.CreateCommittedBuffer(*Owner.Device, nri::MemoryLocation::HOST_READBACK, 0.0f, Desc, Frame.Readback) != nri::Result::SUCCESS)
		{
			Msg("! The graphics device has no timestamp queries");
			IsTimed = false;
			return;
		}
	}

	Frame.Events.count = 0;
	Frame.Fence = 0;
	Frame.Serial = ++Serial;
	Depth = 0;
	IsFrameTimed = true;

	nri::CommandBuffer& Commands = Owner.Record();
	Api.CmdResetQueries(Commands, *Frame.Queries, 0, QUERY_MAX_COUNT * 2);
	Owner.Give(Commands);
	FrameIndex = Begin("Frame");
}

void NriEvents::EndFrame()
{
	if (!IsFrameTimed)
	{
		return;
	}

	End(FrameIndex);
	IsFrameTimed = false;
	FrameIndex = NotTimed;
	NriDevice& Owner = *GRHI->Nri;
	TimedFrame& Frame = Slots[Serial % SlotCount];
	nri::CommandBuffer& Commands = Owner.Record();
	Owner.CoreApi().CmdCopyQueries(Commands, *Frame.Queries, 0, u32(Frame.Events.count) * 2, *Frame.Readback, 0);
	Owner.Give(Commands);
	Frame.Fence = Owner.FrameFence();
}

const RHI_GPU_EVENT& NriEvents::Results()
{
	NriDevice* Owner = GRHI->Nri;

	for (TimedFrame& Frame : Slots)
	{
		if (!Owner || !Frame.Fence || Frame.Serial <= LastSerial || Frame.Fence > Owner->CompletedFence())
		{
			continue;
		}

		if (const u64* Times = static_cast<const u64*>(Owner->CoreApi().MapBuffer(*Frame.Readback, 0, Frame.Events.count * 2 * sizeof(u64))))
		{
			Last = Frame.Events;

			for (u64 Event = 0; Event < Last.count; ++Event)
			{
				Last.events[Event].begin = Times[Event * 2];
				Last.events[Event].end = Times[Event * 2 + 1];
			}

			Owner->CoreApi().UnmapBuffer(*Frame.Readback);
			LastSerial = Frame.Serial;
		}
	}

	return Last;
}

void NriEvents::Create()
{
#if defined(IXRAY_PROFILER_TRACY) && defined(IXR_WINDOWS)
	if (GRHI->APILevel == ERHI_API_LAYER::D3D12)
	{
		g_tracyD3D12GPUContext = TracyD3D12Context(static_cast<ID3D12Device*>(GRHI->Nri->NativeDevice()), static_cast<ID3D12CommandQueue*>(GRHI->Nri->NativeQueue()));
		TracyD3D12ContextName(g_tracyD3D12GPUContext, "D3D12 graphics", sizeof("D3D12 graphics") - 1);
		return;
	}

	g_tracyD3D11GPUContext = TracyD3D11Context(static_cast<ID3D11Device*>(GRHI->Nri->NativeDevice()), static_cast<ID3D11DeviceContext*>(NriNative::Context()));
#endif
}

void NriEvents::OnFrame()
{
#if defined(IXRAY_PROFILER_TRACY) && defined(IXR_WINDOWS)
	if (g_tracyD3D12GPUContext)
	{
		// Its signal goes to the queue: after the frame on the submit thread
		GRHI->Nri->Idle();
		TracyD3D12NewFrame(g_tracyD3D12GPUContext);
	}
#endif
}

void NriEvents::Collect()
{
#if defined(IXRAY_PROFILER_TRACY) && defined(IXR_WINDOWS)
	if (g_tracyD3D12GPUContext)
	{
		TracyD3D12Collect(g_tracyD3D12GPUContext);
	}

	if (g_tracyD3D11GPUContext)
	{
		TracyD3D11Collect(g_tracyD3D11GPUContext);
	}
#endif
}

void NriEvents::Destroy()
{
#if defined(IXRAY_PROFILER_TRACY) && defined(IXR_WINDOWS)
	if (g_tracyD3D12GPUContext)
	{
		TracyD3D12Collect(g_tracyD3D12GPUContext);
		TracyD3D12Destroy(g_tracyD3D12GPUContext);
		g_tracyD3D12GPUContext = nullptr;
	}

	if (g_tracyD3D11GPUContext)
	{
		TracyD3D11Destroy(g_tracyD3D11GPUContext);
		g_tracyD3D11GPUContext = nullptr;
	}
#endif
	const nri::CoreInterface& Api = GRHI->Nri->CoreApi();

	for (TimedFrame& Frame : Slots)
	{
		if (Frame.Queries)
		{
			Api.DestroyQueryPool(Frame.Queries);
		}

		if (Frame.Readback)
		{
			Api.DestroyBuffer(Frame.Readback);
		}

		Frame = {};
	}

	IsFrameTimed = false;
}

CRHIGPUMark::CRHIGPUMark(const char* Name, const void* Location) :
	Index(GRHI->Nri ? Begin(Name) : NotMarked)
{
#if defined(IXRAY_PROFILER) && defined(IXR_WINDOWS)
	if (Core.ParamsData.test(ECoreParams::prof_gpu) && GRHI->APILevel == ERHI_API_LAYER::D3D12)
	{
		OptickEvent = Optick::GPUEvent::Start(*Optick::EventDescription::CreateShared(Name));
	}
#endif
#if defined(IXRAY_PROFILER_TRACY) && defined(IXR_WINDOWS)
	const auto* Source = static_cast<const tracy::SourceLocationData*>(Location);

	if (Source && (g_tracyD3D12GPUContext || g_tracyD3D11GPUContext))
	{
		TracyScope* Scope = xr_new<TracyScope>();
		TracyZone = Scope;

		if (g_tracyD3D12GPUContext)
		{
			Scope->Zone12.emplace(g_tracyD3D12GPUContext, reinterpret_cast<ID3D12GraphicsCommandList*>(GRHI->Nri->CoreApi().GetCommandBufferNativeObject(&GRHI->Nri->FrameCommands())), Source, true);
		}
		else
		{
			Scope->Zone11.emplace(g_tracyD3D11GPUContext, Source, true);
		}
	}
#endif
}

CRHIGPUMark::~CRHIGPUMark()
{
#if defined(IXRAY_PROFILER_TRACY) && defined(IXR_WINDOWS)
	if (TracyScope* Scope = static_cast<TracyScope*>(TracyZone))
	{
		xr_delete(Scope);
	}
#endif

	if (GRHI->Nri)
	{
		End(Index);
	}

#if defined(IXRAY_PROFILER) && defined(IXR_WINDOWS)
	if (OptickEvent)
	{
		Optick::GPUEvent::Stop(*static_cast<Optick::EventData*>(OptickEvent));
	}
#endif
}
