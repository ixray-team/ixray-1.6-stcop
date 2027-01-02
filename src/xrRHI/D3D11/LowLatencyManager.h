#pragma once

#include "../RHI.h"

#ifdef IXR_WINDOWS

struct ID3D11Device;
struct ID3D12Device;

class LowLatencyManager final
{
public:
	LowLatencyManager() = default;
	~LowLatencyManager();

	LowLatencyManager(const LowLatencyManager&) = delete;
	LowLatencyManager& operator=(const LowLatencyManager&) = delete;

	void InitDX11(ID3D11Device* Device11, u32 VendorId);
	void InitDX12(ID3D12Device* Device12, ID3D11Device* Device11Fallback, u32 VendorId);
	void Shutdown();

	void OnFrameBegin(u32 Mode);
	void OnSimulationEnd();
	void OnRenderSubmitStart();
	void OnRenderSubmitEnd();
	void OnPresentStart();
	void OnPresentEnd();

	ERHILowLatencyBackend GetBackend() const { return Backend; }

private:
	bool InitNvapi(ID3D11Device* Device11);
	bool InitAntiLag2DX11();
	bool InitAntiLag2DX12(ID3D12Device* Device12);
	bool InitXeLLDX12(ID3D12Device* Device12);

	void EmitNvapiMarker(u32 MarkerType);
	void EmitXeLLMarker(u32 MarkerType);
	const char* GetBackendName() const;

	ERHILowLatencyBackend Backend = ERHILowLatencyBackend::None;
	bool IsDX12 = false;
	u32 LastMode = u32(-1);
	u64 FrameId = 0;

	// NVIDIA NVAPI
	HMODULE NvapiModule = nullptr;
	ID3D11Device* NvapiDevice11 = nullptr;
	void* FnNvapiUnload = nullptr;
	void* FnNvapiSetSleepMode = nullptr;
	void* FnNvapiSleep = nullptr;
	void* FnNvapiSetLatencyMarker = nullptr;

	// AMD Anti-Lag 2 (opaque pointers to keep SDK headers out of public RHI headers)
	void* Al2Dx11Ctx = nullptr;
	void* Al2Dx12Ctx = nullptr;

	// Intel XeLL
	HMODULE XeLLModule = nullptr;
	void* XeLLCtx = nullptr;
	void* FnXeLLSetSleepMode = nullptr;
	void* FnXeLLSleep = nullptr;
	void* FnXeLLAddMarkerData = nullptr;
	void* FnXeLLDestroyContext = nullptr;
};

#endif // IXR_WINDOWS
