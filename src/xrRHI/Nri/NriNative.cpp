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
#include "NriDevice.h"
#include "NriNative.h"
#include "NriEvents.h"

#ifdef IXR_WINDOWS
#include <d3d11_4.h>
#include <d3d12.h>

namespace
{
ID3D11DeviceContext* Immediate = nullptr;

ID3D11Device* Device11()
{
	return static_cast<ID3D11Device*>(GRHI->Nri->NativeDevice());
}

bool IsD3D12()
{
	return GRHI->APILevel == ERHI_API_LAYER::D3D12;
}

#if defined(IXRAY_PROFILER)
Optick::GPUContext Previous;
bool HasPrevious = false;

bool IsOptick()
{
	return IsD3D12() && Core.ParamsData.test(ECoreParams::prof_gpu);
}
#endif
} // namespace

void NriNative::Create()
{
	if (!IsD3D12())
	{
		Device11()->GetImmediateContext(&Immediate);

		ID3D11InfoQueue* Messages = nullptr;

		if (Core.ParamsData.test(ECoreParams::dxdebug) && SUCCEEDED(Device11()->QueryInterface(IID_PPV_ARGS(&Messages))))
		{
			Messages->SetBreakOnSeverity(D3D11_MESSAGE_SEVERITY_CORRUPTION, TRUE);
			Messages->SetBreakOnSeverity(D3D11_MESSAGE_SEVERITY_ERROR, TRUE);
			Messages->Release();
		}
	}

#if defined(IXRAY_PROFILER)
	if (IsOptick())
	{
		ID3D12CommandQueue* Queue = static_cast<ID3D12CommandQueue*>(GRHI->Nri->NativeQueue());
		Optick::InitGpuD3D12(static_cast<ID3D12Device*>(GRHI->Nri->NativeDevice()), &Queue, 1);
	}
#endif
	NriEvents::Create();
}

void NriNative::Destroy()
{
	if (Immediate)
	{
		Immediate->Release();
		Immediate = nullptr;
	}
}

void* NriNative::Context()
{
	return Immediate;
}

void NriNative::BeginPass()
{
	if (!Immediate)
	{
		return;
	}

	// A texture left as a render target or written from a compute shader would be dropped from the pass's inputs
	ID3D11UnorderedAccessView* const Unbound[D3D11_PS_CS_UAV_REGISTER_COUNT] = {};
	Immediate->OMSetRenderTargets(0, nullptr, nullptr);
	Immediate->CSSetUnorderedAccessViews(0, D3D11_PS_CS_UAV_REGISTER_COUNT, Unbound, nullptr);
	Immediate->IASetInputLayout(nullptr);
	Immediate->HSSetShader(nullptr, nullptr, 0);
	Immediate->DSSetShader(nullptr, nullptr, 0);
	Immediate->GSSetShader(nullptr, nullptr, 0);
	Immediate->PSSetShader(nullptr, nullptr, 0);
}

void NriNative::Drain()
{
	if (Immediate)
	{
		Immediate->ClearState();
		Immediate->Flush();
	}
}

bool NriNative::HasNoOverwriteViews()
{
	D3D11_FEATURE_DATA_D3D11_OPTIONS Options = {};
	return IsD3D12() || (SUCCEEDED(Device11()->CheckFeatureSupport(D3D11_FEATURE_D3D11_OPTIONS, &Options, sizeof(Options))) && Options.MapNoOverwriteOnDynamicBufferSRV);
}

u32 NriNative::LossReason()
{
	return u32(IsD3D12() ? static_cast<ID3D12Device*>(GRHI->Nri->NativeDevice())->GetDeviceRemovedReason() : Device11()->GetDeviceRemovedReason());
}

void NriNative::Open(void* CommandList)
{
#if defined(IXRAY_PROFILER)
	if (IsOptick())
	{
		const Optick::GPUContext Before = Optick::SetGpuContext(Optick::GPUContext(static_cast<ID3D12GraphicsCommandList*>(CommandList)));
		Previous = HasPrevious ? Previous : Before;
		HasPrevious = true;
	}
#else
	(void)CommandList;
#endif
}

void NriNative::Close()
{
#if defined(IXRAY_PROFILER)
	if (HasPrevious)
	{
		Optick::SetGpuContext(Previous);
		HasPrevious = false;
	}
#endif
}
#else
void NriNative::Create()
{
	NriEvents::Create();
}

void NriNative::Destroy()
{
}

void* NriNative::Context()
{
	return nullptr;
}

void NriNative::BeginPass()
{
}

void NriNative::Drain()
{
}

bool NriNative::HasNoOverwriteViews()
{
	return true;
}

u32 NriNative::LossReason()
{
	return 0;
}

void NriNative::Open(void*)
{
}

void NriNative::Close()
{
}
#endif
