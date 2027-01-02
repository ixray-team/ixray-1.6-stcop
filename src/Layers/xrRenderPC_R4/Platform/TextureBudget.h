#pragma once

#ifdef IXR_WINDOWS
#include <dxgi1_4.h>
#include <wrl/client.h>
#endif

namespace TextureBudget
{
struct LocalMemory
{
	u64 Usage = 0;
	u64 Budget = 0;
	u64 NonLocal = 0;
};

inline LocalMemory Query(ID3D11Device& GraphicsDevice, bool IncludeNonLocal = false)
{
#ifdef IXR_WINDOWS
	using Microsoft::WRL::ComPtr;
	ComPtr<IDXGIDevice> DeviceInterface;
	ComPtr<IDXGIAdapter> Adapter;
	ComPtr<IDXGIAdapter3> MemoryAdapter;
	DXGI_QUERY_VIDEO_MEMORY_INFO Memory{};
	if (SUCCEEDED(GraphicsDevice.QueryInterface(IID_PPV_ARGS(&DeviceInterface))) &&
		SUCCEEDED(DeviceInterface->GetAdapter(&Adapter)) && SUCCEEDED(Adapter.As(&MemoryAdapter)) &&
		SUCCEEDED(MemoryAdapter->QueryVideoMemoryInfo(0, DXGI_MEMORY_SEGMENT_GROUP_LOCAL, &Memory)))
	{
		DXGI_QUERY_VIDEO_MEMORY_INFO NonLocal{};
		if (IncludeNonLocal)
		{
			MemoryAdapter->QueryVideoMemoryInfo(0, DXGI_MEMORY_SEGMENT_GROUP_NON_LOCAL, &NonLocal);
		}
		return {Memory.CurrentUsage, Memory.Budget, NonLocal.CurrentUsage};
	}
#endif
	return {};
}

inline u64 Available(ID3D11Device& GraphicsDevice, u64 Resident, u64 Limit)
{
	const auto Memory = Query(GraphicsDevice);
	if (Memory.Budget)
	{
		// Leave room for transient uploads, render targets and driver allocations.
		const u64 Target = Memory.Budget - Memory.Budget / 8;
		const u64 Other = Memory.Usage > Resident ? Memory.Usage - Resident : 0;
		const u64 AvailableBytes = Target > Other ? Target - Other : 0;
		return Limit ? std::min(Limit, AvailableBytes) : AvailableBytes;
	}
	return Limit ? Limit : 512ull * 1024 * 1024;
}
} // namespace TextureBudget
