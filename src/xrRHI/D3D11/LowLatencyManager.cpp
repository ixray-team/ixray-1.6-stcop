#include "LowLatencyManager.h"

#ifdef IXR_WINDOWS

#include <d3d11_4.h>
#include <d3d12.h>
#include <AMD/AntiLag/ffx_antilag2_dx11.h>
#include <AMD/AntiLag/ffx_antilag2_dx12.h>
#include <xell/xell.h>
#include <xell/xell_d3d12.h>

namespace
{
	constexpr u32 kVendorNVIDIA = 0x10DE;
	constexpr u32 kVendorAMD = 0x1002;
	constexpr u32 kVendorIntel = 0x8086;

	constexpr u32 kNvapiIdInitialize = 0x0150e828u;
	constexpr u32 kNvapiIdUnload = 0xd22bdd7eu;
	constexpr u32 kNvapiIdD3DSetSleepMode = 0xac1ca9e0u;
	constexpr u32 kNvapiIdD3DSleep = 0x852cd1d2u;
	constexpr u32 kNvapiIdD3DSetLatencyMarker = 0xd9984c05u;

	struct NV_SET_SLEEP_MODE_PARAMS_V1
	{
		u32 version;
		u8 bLowLatencyMode;
		u8 bLowLatencyBoost;
		u32 minimumIntervalUs;
		u8 bUseMarkersToOptimize;
		u8 rsvd[28];
	};

	enum NV_LATENCY_MARKER_TYPE : u32
	{
		NV_MARKER_SIMULATION_START = 0,
		NV_MARKER_SIMULATION_END = 1,
		NV_MARKER_RENDERSUBMIT_START = 2,
		NV_MARKER_RENDERSUBMIT_END = 3,
		NV_MARKER_PRESENT_START = 4,
		NV_MARKER_PRESENT_END = 5,
		NV_MARKER_INPUT_SAMPLE = 6
	};

	struct NV_LATENCY_MARKER_PARAMS_V1
	{
		u32 version;
		u64 frameID;
		NV_LATENCY_MARKER_TYPE markerType;
		u8 rsvd[56];
	};

	using PFN_NvapiQueryInterface = void* (__cdecl*)(u32);
	using PFN_NvapiInitialize = int (__cdecl*)();
	using PFN_NvapiUnload = int (__cdecl*)();
	using PFN_NvapiD3DSetSleepMode = int (__cdecl*)(IUnknown*, NV_SET_SLEEP_MODE_PARAMS_V1*);
	using PFN_NvapiD3DSleep = int (__cdecl*)(IUnknown*);
	using PFN_NvapiD3DSetLatencyMarker = int (__cdecl*)(IUnknown*, NV_LATENCY_MARKER_PARAMS_V1*);

	using PFN_xellD3D12CreateContext = xell_result_t (*)(ID3D12Device*, xell_context_handle_t*);
	using PFN_xellSetSleepMode = xell_result_t (*)(xell_context_handle_t, const xell_sleep_params_t*);
	using PFN_xellSleep = xell_result_t (*)(xell_context_handle_t, uint32_t);
	using PFN_xellAddMarkerData = xell_result_t (*)(xell_context_handle_t, uint32_t, xell_latency_marker_type_t);
	using PFN_xellDestroyContext = xell_result_t (*)(xell_context_handle_t);
}

LowLatencyManager::~LowLatencyManager()
{
	Shutdown();
}

const char* LowLatencyManager::GetBackendName() const
{
	switch (Backend)
	{
		case ERHILowLatencyBackend::Reflex: return "Reflex";
		case ERHILowLatencyBackend::AntiLag2: return "Anti-Lag 2";
		case ERHILowLatencyBackend::XeLL: return "XeLL";
		default: return "None";
	}
}

void LowLatencyManager::InitDX11(ID3D11Device* Device11, u32 VendorId)
{
	Shutdown();
	IsDX12 = false;

	if (VendorId == kVendorNVIDIA && Device11)
	{
		InitNvapi(Device11);
	}
	else if (VendorId == kVendorAMD)
	{
		InitAntiLag2DX11();
	}

	Msg("* [LowLatency] Active backend: %s", GetBackendName());
}

void LowLatencyManager::InitDX12(ID3D12Device* Device12, ID3D11Device* Device11Fallback, u32 VendorId)
{
	Shutdown();
	IsDX12 = true;

	if (VendorId == kVendorAMD && Device12)
	{
		InitAntiLag2DX12(Device12);
	}
	else if (VendorId == kVendorIntel && Device12)
	{
		InitXeLLDX12(Device12);
	}
	else if (VendorId == kVendorNVIDIA && Device11Fallback)
	{
		InitNvapi(Device11Fallback);
	}

	Msg("* [LowLatency] Active backend: %s", GetBackendName());
}

bool LowLatencyManager::InitNvapi(ID3D11Device* Device11)
{
	NvapiModule = LoadLibraryW(L"nvapi64.dll");
	if (!NvapiModule)
	{
		return false;
	}

	auto QueryInterface = reinterpret_cast<PFN_NvapiQueryInterface>(GetProcAddress(NvapiModule, "nvapi_QueryInterface"));
	if (!QueryInterface)
	{
		FreeLibrary(NvapiModule);
		NvapiModule = nullptr;
		return false;
	}

	auto Initialize = reinterpret_cast<PFN_NvapiInitialize>(QueryInterface(kNvapiIdInitialize));
	FnNvapiUnload = QueryInterface(kNvapiIdUnload);
	FnNvapiSetSleepMode = QueryInterface(kNvapiIdD3DSetSleepMode);
	FnNvapiSleep = QueryInterface(kNvapiIdD3DSleep);
	FnNvapiSetLatencyMarker = QueryInterface(kNvapiIdD3DSetLatencyMarker);

	if (!Initialize || !FnNvapiSetSleepMode || !FnNvapiSleep || Initialize() != 0)
	{
		FreeLibrary(NvapiModule);
		NvapiModule = nullptr;
		FnNvapiUnload = nullptr;
		FnNvapiSetSleepMode = nullptr;
		FnNvapiSleep = nullptr;
		FnNvapiSetLatencyMarker = nullptr;
		return false;
	}

	NvapiDevice11 = Device11;
	Backend = ERHILowLatencyBackend::Reflex;
	return true;
}

bool LowLatencyManager::InitAntiLag2DX11()
{
	auto* Ctx = new AMD::AntiLag2DX11::Context();
	if (SUCCEEDED(AMD::AntiLag2DX11::Initialize(Ctx)))
	{
		Al2Dx11Ctx = Ctx;
		Backend = ERHILowLatencyBackend::AntiLag2;
		return true;
	}
	delete Ctx;
	return false;
}

bool LowLatencyManager::InitAntiLag2DX12(ID3D12Device* Device12)
{
	auto* Ctx = new AMD::AntiLag2DX12::Context();
	if (SUCCEEDED(AMD::AntiLag2DX12::Initialize(Ctx, Device12)))
	{
		Al2Dx12Ctx = Ctx;
		Backend = ERHILowLatencyBackend::AntiLag2;
		return true;
	}
	delete Ctx;
	return false;
}

bool LowLatencyManager::InitXeLLDX12(ID3D12Device* Device12)
{
	XeLLModule = LoadLibraryW(L"libxell.dll");
	if (!XeLLModule)
	{
		return false;
	}

	auto CreateCtx = reinterpret_cast<PFN_xellD3D12CreateContext>(GetProcAddress(XeLLModule, "xellD3D12CreateContext"));
	FnXeLLSetSleepMode = reinterpret_cast<void*>(GetProcAddress(XeLLModule, "xellSetSleepMode"));
	FnXeLLSleep = reinterpret_cast<void*>(GetProcAddress(XeLLModule, "xellSleep"));
	FnXeLLAddMarkerData = reinterpret_cast<void*>(GetProcAddress(XeLLModule, "xellAddMarkerData"));
	FnXeLLDestroyContext = reinterpret_cast<void*>(GetProcAddress(XeLLModule, "xellDestroyContext"));

	if (!CreateCtx || !FnXeLLSetSleepMode || !FnXeLLSleep || !FnXeLLDestroyContext)
	{
		FreeLibrary(XeLLModule);
		XeLLModule = nullptr;
		FnXeLLSetSleepMode = nullptr;
		FnXeLLSleep = nullptr;
		FnXeLLAddMarkerData = nullptr;
		FnXeLLDestroyContext = nullptr;
		return false;
	}

	xell_context_handle_t Ctx = nullptr;
	if (CreateCtx(Device12, &Ctx) != XELL_RESULT_SUCCESS || !Ctx)
	{
		FreeLibrary(XeLLModule);
		XeLLModule = nullptr;
		FnXeLLSetSleepMode = nullptr;
		FnXeLLSleep = nullptr;
		FnXeLLAddMarkerData = nullptr;
		FnXeLLDestroyContext = nullptr;
		return false;
	}

	XeLLCtx = Ctx;
	Backend = ERHILowLatencyBackend::XeLL;
	return true;
}

void LowLatencyManager::Shutdown()
{
	if (Backend == ERHILowLatencyBackend::Reflex)
	{
		if (NvapiDevice11 && FnNvapiSetSleepMode)
		{
			NV_SET_SLEEP_MODE_PARAMS_V1 Params = {};
			Params.version = static_cast<u32>(sizeof(NV_SET_SLEEP_MODE_PARAMS_V1) | (1u << 16));
			reinterpret_cast<PFN_NvapiD3DSetSleepMode>(FnNvapiSetSleepMode)(NvapiDevice11, &Params);
		}
		if (FnNvapiUnload)
		{
			reinterpret_cast<PFN_NvapiUnload>(FnNvapiUnload)();
		}
	}
	if (NvapiModule)
	{
		FreeLibrary(NvapiModule);
		NvapiModule = nullptr;
	}
	NvapiDevice11 = nullptr;
	FnNvapiUnload = nullptr;
	FnNvapiSetSleepMode = nullptr;
	FnNvapiSleep = nullptr;
	FnNvapiSetLatencyMarker = nullptr;

	if (Al2Dx11Ctx)
	{
		auto* Ctx = static_cast<AMD::AntiLag2DX11::Context*>(Al2Dx11Ctx);
		AMD::AntiLag2DX11::DeInitialize(Ctx);
		delete Ctx;
		Al2Dx11Ctx = nullptr;
	}
	if (Al2Dx12Ctx)
	{
		auto* Ctx = static_cast<AMD::AntiLag2DX12::Context*>(Al2Dx12Ctx);
		AMD::AntiLag2DX12::DeInitialize(Ctx);
		delete Ctx;
		Al2Dx12Ctx = nullptr;
	}

	if (XeLLCtx && FnXeLLDestroyContext)
	{
		reinterpret_cast<PFN_xellDestroyContext>(FnXeLLDestroyContext)(static_cast<xell_context_handle_t>(XeLLCtx));
	}
	XeLLCtx = nullptr;
	if (XeLLModule)
	{
		FreeLibrary(XeLLModule);
		XeLLModule = nullptr;
	}
	FnXeLLSetSleepMode = nullptr;
	FnXeLLSleep = nullptr;
	FnXeLLAddMarkerData = nullptr;
	FnXeLLDestroyContext = nullptr;

	Backend = ERHILowLatencyBackend::None;
	IsDX12 = false;
	LastMode = u32(-1);
	FrameId = 0;
}

void LowLatencyManager::EmitNvapiMarker(u32 MarkerType)
{
	if (!NvapiDevice11 || !FnNvapiSetLatencyMarker)
	{
		return;
	}

	NV_LATENCY_MARKER_PARAMS_V1 Marker = {};
	Marker.version = static_cast<u32>(sizeof(NV_LATENCY_MARKER_PARAMS_V1) | (1u << 16));
	Marker.frameID = FrameId;
	Marker.markerType = static_cast<NV_LATENCY_MARKER_TYPE>(MarkerType);
	reinterpret_cast<PFN_NvapiD3DSetLatencyMarker>(FnNvapiSetLatencyMarker)(NvapiDevice11, &Marker);
}

void LowLatencyManager::EmitXeLLMarker(u32 MarkerType)
{
	if (!XeLLCtx || !FnXeLLAddMarkerData)
	{
		return;
	}

	reinterpret_cast<PFN_xellAddMarkerData>(FnXeLLAddMarkerData)(
		static_cast<xell_context_handle_t>(XeLLCtx),
		static_cast<uint32_t>(FrameId),
		static_cast<xell_latency_marker_type_t>(MarkerType));
}

void LowLatencyManager::OnFrameBegin(u32 Mode)
{
	if (Backend == ERHILowLatencyBackend::None)
	{
		return;
	}

	++FrameId;

	if (Backend == ERHILowLatencyBackend::Reflex && NvapiDevice11)
	{
		if (Mode != LastMode && FnNvapiSetSleepMode)
		{
			LastMode = Mode;
			NV_SET_SLEEP_MODE_PARAMS_V1 Params = {};
			Params.version = static_cast<u32>(sizeof(NV_SET_SLEEP_MODE_PARAMS_V1) | (1u << 16));
			Params.bLowLatencyMode = (Mode > 0) ? 1 : 0;
			Params.bLowLatencyBoost = (Mode >= 2) ? 1 : 0;
			Params.bUseMarkersToOptimize = (Mode > 0) ? 1 : 0;
			reinterpret_cast<PFN_NvapiD3DSetSleepMode>(FnNvapiSetSleepMode)(NvapiDevice11, &Params);
		}
		if (Mode > 0)
		{
			if (FnNvapiSleep)
			{
				reinterpret_cast<PFN_NvapiD3DSleep>(FnNvapiSleep)(NvapiDevice11);
			}
			EmitNvapiMarker(NV_MARKER_SIMULATION_START);
		}
	}
	else if (Backend == ERHILowLatencyBackend::AntiLag2)
	{
		LastMode = Mode;
		if (IsDX12 && Al2Dx12Ctx)
		{
			AMD::AntiLag2DX12::Update(static_cast<AMD::AntiLag2DX12::Context*>(Al2Dx12Ctx), Mode > 0, 0);
		}
		else if (Al2Dx11Ctx)
		{
			AMD::AntiLag2DX11::Update(static_cast<AMD::AntiLag2DX11::Context*>(Al2Dx11Ctx), Mode > 0, 0);
		}
	}
	else if (Backend == ERHILowLatencyBackend::XeLL && XeLLCtx)
	{
		auto Ctx = static_cast<xell_context_handle_t>(XeLLCtx);
		if (Mode != LastMode && FnXeLLSetSleepMode)
		{
			LastMode = Mode;
			xell_sleep_params_t Params = {};
			Params.minimumIntervalUs = 0;
			Params.bLowLatencyMode = (Mode > 0) ? 1 : 0;
			Params.bLowLatencyBoost = (Mode >= 2) ? 1 : 0;
			reinterpret_cast<PFN_xellSetSleepMode>(FnXeLLSetSleepMode)(Ctx, &Params);
		}
		if (Mode > 0)
		{
			if (FnXeLLSleep)
			{
				reinterpret_cast<PFN_xellSleep>(FnXeLLSleep)(Ctx, static_cast<uint32_t>(FrameId));
			}
			EmitXeLLMarker(XELL_SIMULATION_START);
		}
	}
}

void LowLatencyManager::OnSimulationEnd()
{
	if (Backend == ERHILowLatencyBackend::None || LastMode == 0 || LastMode == u32(-1))
	{
		return;
	}

	if (Backend == ERHILowLatencyBackend::Reflex)
	{
		EmitNvapiMarker(NV_MARKER_SIMULATION_END);
	}
	else if (Backend == ERHILowLatencyBackend::XeLL)
	{
		EmitXeLLMarker(XELL_SIMULATION_END);
	}
}

void LowLatencyManager::OnRenderSubmitStart()
{
	if (Backend == ERHILowLatencyBackend::None || LastMode == 0 || LastMode == u32(-1))
	{
		return;
	}

	if (Backend == ERHILowLatencyBackend::Reflex)
	{
		EmitNvapiMarker(NV_MARKER_RENDERSUBMIT_START);
	}
	else if (Backend == ERHILowLatencyBackend::XeLL)
	{
		EmitXeLLMarker(XELL_RENDERSUBMIT_START);
	}
}

void LowLatencyManager::OnRenderSubmitEnd()
{
	if (Backend == ERHILowLatencyBackend::None || LastMode == 0 || LastMode == u32(-1))
	{
		return;
	}

	if (Backend == ERHILowLatencyBackend::Reflex)
	{
		EmitNvapiMarker(NV_MARKER_RENDERSUBMIT_END);
	}
	else if (Backend == ERHILowLatencyBackend::XeLL)
	{
		EmitXeLLMarker(XELL_RENDERSUBMIT_END);
	}
}

void LowLatencyManager::OnPresentStart()
{
	if (Backend == ERHILowLatencyBackend::None || LastMode == 0 || LastMode == u32(-1))
	{
		return;
	}

	if (Backend == ERHILowLatencyBackend::Reflex)
	{
		EmitNvapiMarker(NV_MARKER_PRESENT_START);
	}
	else if (Backend == ERHILowLatencyBackend::AntiLag2 && IsDX12 && Al2Dx12Ctx)
	{
		AMD::AntiLag2DX12::MarkEndOfFrameRendering(static_cast<AMD::AntiLag2DX12::Context*>(Al2Dx12Ctx));
	}
	else if (Backend == ERHILowLatencyBackend::XeLL)
	{
		EmitXeLLMarker(XELL_PRESENT_START);
	}
}

void LowLatencyManager::OnPresentEnd()
{
	if (Backend == ERHILowLatencyBackend::None || LastMode == 0 || LastMode == u32(-1))
	{
		return;
	}

	if (Backend == ERHILowLatencyBackend::Reflex)
	{
		EmitNvapiMarker(NV_MARKER_PRESENT_END);
	}
	else if (Backend == ERHILowLatencyBackend::XeLL)
	{
		EmitXeLLMarker(XELL_PRESENT_END);
	}
}

#endif // IXR_WINDOWS
