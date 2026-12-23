#include "stdafx.h"
#include "dx10SamplerStateCache.h"

#include "../dx10StateUtils.h"

using dx10StateUtils::operator==;

dx10SamplerStateCache	SSManager;

dx10SamplerStateCache::dx10SamplerStateCache():
	m_uiMaxAnisotropy(1), m_mipLodBias(0.0f)
{
	static const int iMaxRSStates = 10;
	m_StateArray.reserve(iMaxRSStates);
}

dx10SamplerStateCache::~dx10SamplerStateCache()
{
	ClearStateArray();
}

dx10SamplerStateCache::SHandle dx10SamplerStateCache::GetState(RHISampleDesc& desc )
{
	SHandle	hResult;

	//	MaxAnisitropy is reset by ValidateState if not aplicable
	//	to the filter mode used.
	desc.MaxAnisotropy = m_uiMaxAnisotropy;
	desc.MipLODBias = m_mipLodBias;

	dx10StateUtils::ValidateState(desc);

	u32 crc = dx10StateUtils::GetHash(desc);

	hResult = FindState( desc, crc);

	if ( hResult == hInvalidHandle )
	{
		StateRecord rec{};
		rec.m_crc = crc;
		CreateState(desc, &rec.m_pState);
		hResult = (u32)m_StateArray.size();
		m_StateArray.push_back(rec);
	}

	return hResult;
}

void dx10SamplerStateCache::CreateState(RHISampleDesc desc, IDeviceState** ppIState )
{
	CHK_DX(RDevice->CreateSamplerState((D3D11_SAMPLER_DESC*)&desc, ppIState));
}

dx10SamplerStateCache::SHandle dx10SamplerStateCache::FindState( const RHISampleDesc& desc, u32 StateCRC )
{
    u32 res = 0xffffffff;
	u32 i=0;

	for (; i<m_StateArray.size(); ++i)
	{
		if (m_StateArray[i].m_crc==StateCRC)
		{
			RHISampleDesc descCandidate;
			m_StateArray[i].m_pState->GetDesc((D3D11_SAMPLER_DESC*)&descCandidate);
			if (descCandidate==desc)
			{
                res = i;
                break;
			}
		}
	}

    return res != 0xffffffff ? i : (u32)hInvalidHandle;
}

void dx10SamplerStateCache::ClearStateArray()
{
	ResetDeviceState();
	for (u32 i=0; i<m_StateArray.size(); ++i)
	{
		_RELEASE(m_StateArray[i].m_pState);
	}

	m_StateArray.resize(0);
}

template <typename Setter>
void dx10SamplerStateCache::ApplySamplers(const HArray& Samplers, Bindings& Current, Setter SetSamplers) const
{
	VERIFY(Samplers.size() <= SamplerSlots);
	const u32 Count = u32(Samplers.size());
	if (Current.Count == Count && std::equal(Samplers.begin(), Samplers.end(), Current.Handles.begin()))
	{
		return;
	}

	const bool Unknown = Current.Count == UnknownCount;
	const u32 Extent = Unknown ? SamplerSlots : std::max(Current.Count, Count);
	u32 First = Extent;
	u32 End = 0;
	for (u32 Slot = 0; Slot < Extent; ++Slot)
	{
		const SHandle Handle = Slot < Count ? Samplers[Slot] : hInvalidHandle;
		if (Unknown || Current.Handles[Slot] != Handle)
		{
			First = std::min(First, Slot);
			End = Slot + 1;
			Current.Handles[Slot] = Handle;
		}
	}
	Current.Count = Count;

	if (First < End)
	{
		xr_array<ID3DSamplerState*, SamplerSlots> Native;
		for (u32 Slot = First; Slot < End; ++Slot)
		{
			Native[Slot - First] = GetNativeSampler(Current.Handles[Slot]);
		}
		(RContext->*SetSamplers)(First, End - First, Native.data());
	}
}

void dx10SamplerStateCache::VSApplySamplers(const HArray& Samplers)
{
	ApplySamplers(Samplers, VertexBindings, &ID3D11DeviceContext::VSSetSamplers);
}

void dx10SamplerStateCache::PSApplySamplers(const HArray& Samplers)
{
	ApplySamplers(Samplers, PixelBindings, &ID3D11DeviceContext::PSSetSamplers);
}

void dx10SamplerStateCache::GSApplySamplers(const HArray& Samplers)
{
	ApplySamplers(Samplers, GeometryBindings, &ID3D11DeviceContext::GSSetSamplers);
}

void dx10SamplerStateCache::HSApplySamplers(const HArray& Samplers)
{
	ApplySamplers(Samplers, HullBindings, &ID3D11DeviceContext::HSSetSamplers);
}

void dx10SamplerStateCache::DSApplySamplers(const HArray& Samplers)
{
	ApplySamplers(Samplers, DomainBindings, &ID3D11DeviceContext::DSSetSamplers);
}

void dx10SamplerStateCache::CSApplySamplers(const HArray& Samplers)
{
	ApplySamplers(Samplers, ComputeBindings, &ID3D11DeviceContext::CSSetSamplers);
}

void dx10SamplerStateCache::InvalidateComputeBindings()
{
	ComputeBindings.Count = UnknownCount;
}

void dx10SamplerStateCache::SetMaxAnisotropy(UINT uiMaxAniso)
{
	clamp(uiMaxAniso, (u32)1, (u32)16);

	if (m_uiMaxAnisotropy == uiMaxAniso)
	{
		return;
	}

	m_uiMaxAnisotropy = uiMaxAniso;
	ResetDeviceState();
	for (u32 i = 0; i < m_StateArray.size(); ++i)
	{
		StateRecord& rec = m_StateArray[i];
		RHISampleDesc desc;

		if (rec.m_pState != nullptr)
		{
			rec.m_pState->GetDesc((D3D11_SAMPLER_DESC*)&desc);
			desc.MaxAnisotropy = m_uiMaxAnisotropy;
			dx10StateUtils::ValidateState(desc);
			rec.m_pState->Release();
			CreateState(desc, &rec.m_pState);
		}
	}
}

void dx10SamplerStateCache::SetMipLodBias(float mipMapLodBias) 
{
	if (ps_r_scale_mode > 1) {
		mipMapLodBias += std::min(0.0f, log2(RCache.get_width() / RCache.get_target_width()) - 1.0f + EPS);
	}

	clamp(mipMapLodBias, -3.0f, 3.0f);

	if (m_mipLodBias == mipMapLodBias) {
		return;
	}

	m_mipLodBias = mipMapLodBias;
	ResetDeviceState();

	for (u32 i = 0; i < m_StateArray.size(); ++i)
	{
		StateRecord& rec = m_StateArray[i];
		RHISampleDesc desc{};

		if (rec.m_pState != nullptr)
		{
			rec.m_pState->GetDesc((D3D11_SAMPLER_DESC*)&desc);

			if(desc.Filter == ERHI_FILTER::ANISOTROPIC)
			{
				desc.MipLODBias = m_mipLodBias;
			}
			else {
				desc.MipLODBias = 0.0f;
			}

			dx10StateUtils::ValidateState(desc);
			rec.m_pState->Release();

			CreateState(desc, &rec.m_pState);
		}
	}
}

void dx10SamplerStateCache::ResetDeviceState()
{
	PixelBindings.Count = UnknownCount;
	VertexBindings.Count = UnknownCount;
	GeometryBindings.Count = UnknownCount;
	HullBindings.Count = UnknownCount;
	DomainBindings.Count = UnknownCount;
	InvalidateComputeBindings();
}
