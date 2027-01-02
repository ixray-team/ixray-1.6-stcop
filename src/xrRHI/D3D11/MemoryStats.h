#pragma once

#include "../RHI.h"
#include <d3d11.h>

namespace D3D11Memory
{
enum class Kind : u32
{
	Vertex,
	Index,
	DynamicVertex,
	DynamicIndex,
	Constant,
	Structured,
	Other,
	RetiredTexture,
	Count
};

struct Totals
{
	u64 Bytes;
	u32 Count;
};

RHI_API Totals Query(Kind Group);
RHI_API IRHIBuffer* CreateModelBuffer(ERHI_BUFFER_TYPE Type, const void* Data, u32 Bytes);
RHI_API u64 DeferredModelBytes();
RHI_API void TrackBuffer(ID3D11Buffer& Buffer, const D3D11_BUFFER_DESC& Desc);
RHI_API void TrackRetiredTexture(ID3D11DeviceChild& Texture, u32 Bytes);
RHI_API u32 SwapChainBuffers();
}
