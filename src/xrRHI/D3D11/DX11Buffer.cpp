#include "DX11Buffer.h"
#include "Device.h"
#include "MemoryStats.h"

namespace D3D11Memory
{
namespace
{
struct Counter
{
	std::atomic<u64> Bytes{0};
	std::atomic<u32> Count{0};
};
Counter Counters[u32(Kind::Count)]{};
std::atomic<u64> DeferredBytes{0};

// Native command lists can outlive RHI wrappers. Follow actual resource
// lifetime without holding an extra reference to the resource itself.
class Lifetime final : public IUnknown
{
public:
	Lifetime(Kind Group, u32 Size) : Data(Counters[u32(Group)]), Bytes(Size)
	{
		Data.Bytes.fetch_add(Bytes, std::memory_order_relaxed);
		Data.Count.fetch_add(1, std::memory_order_relaxed);
	}
	~Lifetime()
	{
		Data.Bytes.fetch_sub(Bytes, std::memory_order_relaxed);
		Data.Count.fetch_sub(1, std::memory_order_relaxed);
	}

	HRESULT STDMETHODCALLTYPE QueryInterface(REFIID Id, void** Out) override
	{
		if (!Out)
		{
			return E_POINTER;
		}
		*Out = nullptr;
		if (Id != IID_IUnknown)
		{
			return E_NOINTERFACE;
		}
		*Out = static_cast<IUnknown*>(this);
		AddRef();
		return S_OK;
	}

	ULONG STDMETHODCALLTYPE AddRef() override
	{
		return References.fetch_add(1, std::memory_order_relaxed) + 1;
	}

	ULONG STDMETHODCALLTYPE Release() override
	{
		const auto Left = References.fetch_sub(1, std::memory_order_acq_rel) - 1;
		if (!Left)
		{
			delete this;
		}
		return Left;
	}

private:
	Counter& Data;
	u32 Bytes;
	std::atomic<ULONG> References{1};
};

void Track(ID3D11DeviceChild& Resource, Kind Group, u32 Bytes)
{
	static constexpr GUID Key{0x3ac7df12, 0xed36, 0x44ad, {0x98, 0xe2, 0x47, 0x9f, 0xfd, 0x18, 0x57, 0x28}};
	auto* Token = new Lifetime(Group, Bytes);
	Resource.SetPrivateDataInterface(Key, Token);
	Token->Release();
}
}

IRHIBuffer* CreateModelBuffer(ERHI_BUFFER_TYPE Type, const void* Data, u32 Bytes)
{
	return new CD3D11Buffer(Type, Data, Bytes);
}

u64 DeferredModelBytes()
{
	return DeferredBytes.load(std::memory_order_relaxed);
}

Totals Query(Kind Group)
{
	const auto& Data = Counters[u32(Group)];
	return {Data.Bytes.load(std::memory_order_relaxed), Data.Count.load(std::memory_order_relaxed)};
}

void TrackBuffer(ID3D11Buffer& Buffer, const D3D11_BUFFER_DESC& Desc)
{
	const bool Dynamic = Desc.Usage == D3D11_USAGE_DYNAMIC;
	Kind Group = Kind::Other;
	if (Desc.BindFlags & D3D11_BIND_VERTEX_BUFFER)
	{
		Group = Dynamic ? Kind::DynamicVertex : Kind::Vertex;
	}
	else if (Desc.BindFlags & D3D11_BIND_INDEX_BUFFER)
	{
		Group = Dynamic ? Kind::DynamicIndex : Kind::Index;
	}
	else if (Desc.BindFlags & D3D11_BIND_CONSTANT_BUFFER)
	{
		Group = Kind::Constant;
	}
	else if (Desc.MiscFlags & D3D11_RESOURCE_MISC_BUFFER_STRUCTURED)
	{
		Group = Kind::Structured;
	}
	Track(Buffer, Group, Desc.ByteWidth);
}

void TrackRetiredTexture(ID3D11DeviceChild& Texture, u32 Bytes)
{
	Track(Texture, Kind::RetiredTexture, Bytes);
}

u32 SwapChainBuffers()
{
#ifdef IXR_WINDOWS
	auto* Chain = static_cast<InternalDevice11*>(GRHI->DevicePtr)->HWSwapchain;
	DXGI_SWAP_CHAIN_DESC Description{};
	if (Chain && SUCCEEDED(Chain->GetDesc(&Description)))
	{
		return Description.BufferCount;
	}
#endif
	return 1;
}
} // namespace D3D11Memory

D3D11_MAP GetD3D11Map(ERHI_BUFFER_MAP Mapping)
{
	switch (Mapping)
	{
	case ERHI_BUFFER_MAP::READ:
		return D3D11_MAP_READ;
	case ERHI_BUFFER_MAP::WRITE:
		return D3D11_MAP_WRITE;
	case ERHI_BUFFER_MAP::WRITE_NO_OVERWRITE:
		return D3D11_MAP_WRITE_NO_OVERWRITE;
	case ERHI_BUFFER_MAP::WRITE_DISCARD:
		return D3D11_MAP_WRITE_DISCARD;
	case ERHI_BUFFER_MAP::READ_AND_WRITE:
		return D3D11_MAP_READ_WRITE;
	}

	return (D3D11_MAP)0;
}

u32 GetD3D11BindFlags(ERHI_BUFFER_TYPE bufferType)
{
	switch (bufferType)
	{
	case ERHI_BUFFER_TYPE::VERTEX:
		return D3D11_BIND_VERTEX_BUFFER;
	case ERHI_BUFFER_TYPE::INDEX:
		return D3D11_BIND_INDEX_BUFFER;
	case ERHI_BUFFER_TYPE::CONSTANT:
		return D3D11_BIND_CONSTANT_BUFFER;
	case ERHI_BUFFER_TYPE::STRUCTURED:
	case ERHI_BUFFER_TYPE::TYPED_SHADER_RESOURCE:
		return D3D11_BIND_SHADER_RESOURCE;
	}

	return 0;
}

D3D11_USAGE GetD3D11Usage(ERHI_USAGE usage)
{
	switch (usage)
	{
	case ERHI_USAGE::USAGE_DEFAULT:
		return D3D11_USAGE_DEFAULT;
	case ERHI_USAGE::USAGE_IMMUTABLE:
		return D3D11_USAGE_IMMUTABLE;
	case ERHI_USAGE::USAGE_DYNAMIC:
		return D3D11_USAGE_DYNAMIC;
	case ERHI_USAGE::USAGE_STAGING:
		return D3D11_USAGE_STAGING;

	}

	R_ASSERT(0);

	return D3D11_USAGE_DEFAULT;
}

u32 GetD3D11CPUAccess(ERHI_CPU_ACCESS_FLAG flag)
{
	switch (flag)
	{
	case ERHI_CPU_ACCESS_FLAG_WRITE:
		return D3D11_CPU_ACCESS_WRITE;
	case ERHI_CPU_ACCESS_FLAG_READ:
		return D3D11_CPU_ACCESS_READ;
	}

	return 0;
}

CD3D11Buffer::CD3D11Buffer() :
	m_pBuffer(nullptr)
{
	memset(&m_bufferDesc, 0, sizeof(m_bufferDesc));
}

CD3D11Buffer::CD3D11Buffer(ERHI_BUFFER_TYPE Type, const void* Data, u32 Bytes) : CD3D11Buffer()
{
	m_bufferDesc.Type = Type;
	m_bufferDesc.Usage = ERHI_USAGE::USAGE_DEFAULT;
	m_bufferDesc.Size = Bytes;
	Initial.resize(Bytes);
	memcpy(Initial.data(), Data, Bytes);
	D3D11Memory::DeferredBytes.fetch_add(Bytes, std::memory_order_relaxed);
	Deferred = true;
}

CD3D11Buffer::~CD3D11Buffer()
{
	if (!Initial.empty())
	{
		D3D11Memory::DeferredBytes.fetch_sub(Initial.size(), std::memory_order_relaxed);
	}
	if (m_pBuffer)
	{
		m_pBuffer->Release();
		m_pBuffer = nullptr;
	}
}

void CD3D11Buffer::Create(const RHIBufferDesc& desc /*= {}*/, const RHIBufferSubresource* pSubresource /*= nullptr*/)
{
	ID3D11Device* pDevice = static_cast<ID3D11Device*>(GRHI->DevicePtr->RawDevice);
	R_ASSERT(pDevice);

	m_bufferDesc = desc;

	D3D11_BUFFER_DESC d3d11desc{};
	d3d11desc.ByteWidth = m_bufferDesc.Size;
	d3d11desc.Usage = GetD3D11Usage(m_bufferDesc.Usage);
	d3d11desc.BindFlags = GetD3D11BindFlags(m_bufferDesc.Type);
	d3d11desc.CPUAccessFlags = GetD3D11CPUAccess(static_cast<ERHI_CPU_ACCESS_FLAG>(m_bufferDesc.CPUAccessFlags));
	if (m_bufferDesc.Type == ERHI_BUFFER_TYPE::STRUCTURED)
	{
		d3d11desc.MiscFlags = D3D11_RESOURCE_MISC_BUFFER_STRUCTURED;
		d3d11desc.StructureByteStride = m_bufferDesc.StructureByteStride;
	}

	D3D11_SUBRESOURCE_DATA subData{};
	subData.pSysMem = pSubresource ? pSubresource->pSysMem : nullptr;

	HRESULT res = pDevice->CreateBuffer(&d3d11desc, pSubresource ? &subData : nullptr, &m_pBuffer);
	R_CHK(res);
	if (m_pBuffer)
	{
		D3D11Memory::TrackBuffer(*m_pBuffer, d3d11desc);
	}
}

bool CD3D11Buffer::Map(ERHI_BUFFER_MAP MapType, u32 MapFlags, RHIMappedSubresource* pData)
{
	ID3D11DeviceContext* pImmediateContext = static_cast<ID3D11DeviceContext*>(GRHI->GetContext());
	R_ASSERT(pImmediateContext);

	D3D11_MAPPED_SUBRESOURCE mappedSubresource = {};
	HRESULT hr = pImmediateContext->Map(GetD3DObject(), 0, GetD3D11Map(MapType), 0, &mappedSubresource);
	if (FAILED(hr))
	{
		Msg("! CD3D11Buffer::Map: Failed to map buffer. DirectX Error: %s", Debug.error2string(hr));
		return false;
	}

	pData->pData = mappedSubresource.pData;
	pData->DepthPitch = mappedSubresource.DepthPitch;
	pData->RowPitch = mappedSubresource.RowPitch;

	return true;
}

void CD3D11Buffer::Unmap()
{
	ID3D11DeviceContext* pImmediateContext = static_cast<ID3D11DeviceContext*>(GRHI->GetContext());
	R_ASSERT(pImmediateContext);

	pImmediateContext->Unmap(m_pBuffer, 0);
}

void CD3D11Buffer::UpdateSubresource(void* pData, u32 Size)
{
	ID3D11DeviceContext* pImmediateContext = static_cast<ID3D11DeviceContext*>(GRHI->GetContext());
	R_ASSERT(pImmediateContext);

	D3D11_MAPPED_SUBRESOURCE mapped;
	HRESULT hr = pImmediateContext->Map(GetD3DObject(), 0, D3D11_MAP_WRITE_DISCARD, 0, &mapped);
	R_ASSERT(SUCCEEDED(hr));

	memcpy(mapped.pData, pData, Size);

	pImmediateContext->Unmap(m_pBuffer, 0);
}

ID3D11Buffer* CD3D11Buffer::GetD3DObject()
{
	// A mesh can first be visited by a shadow recording worker.
	if (Deferred)
	{
		std::call_once(Upload, [this]
		{
			RHIBufferSubresource Source{};
			Source.pSysMem = Initial.data();
			Create(m_bufferDesc, &Source);
			D3D11Memory::DeferredBytes.fetch_sub(Initial.size(), std::memory_order_relaxed);
			xr_vector<u8>().swap(Initial);
		});
	}
	return m_pBuffer;
}

void CD3D11Buffer::SetVertexBuffer(u32 StartSlot, const u32 Stride, const u32 Offset)
{
	ID3D11DeviceContext* pImmediateContext = static_cast<ID3D11DeviceContext*>(GRHI->GetContext());
	R_ASSERT(pImmediateContext);

	ID3D11Buffer* pD3DBuffer = GetD3DObject();

	const UINT uStrides = Stride;
	const UINT uOffsets = Offset;
	pImmediateContext->IASetVertexBuffers(StartSlot, 1, &pD3DBuffer, &uStrides, &uOffsets);
}

void CD3D11Buffer::SetIndexBuffer(bool Is32BitBuffer, u32 Offset)
{
	ID3D11DeviceContext* pImmediateContext = static_cast<ID3D11DeviceContext*>(GRHI->GetContext());
	R_ASSERT(pImmediateContext);

	ID3D11Buffer* pD3DBuffer = GetD3DObject();
	DXGI_FORMAT indicesFormat = Is32BitBuffer ? DXGI_FORMAT_R32_UINT : DXGI_FORMAT_R16_UINT;
	pImmediateContext->IASetIndexBuffer(pD3DBuffer, indicesFormat, Offset);
}

void CD3D11Buffer::AddRef()
{
	References.fetch_add(1, std::memory_order_relaxed);
}

u32 CD3D11Buffer::Release()
{
	const u32 Remaining = References.fetch_sub(1, std::memory_order_acq_rel) - 1;
	if (!Remaining)
	{
		xr_delete(this);
	}
	return Remaining;
}
