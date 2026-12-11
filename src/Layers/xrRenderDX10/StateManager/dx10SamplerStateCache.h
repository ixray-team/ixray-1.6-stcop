#ifndef	dx10SamplerStateCache_included
#define	dx10SamplerStateCache_included
#pragma once


class dx10SamplerStateCache
{
public:
	enum
	{
		hInvalidHandle = 0xFFFFFFFF
	};

	//	State handle
	typedef	u32	SHandle;
	typedef	xr_vector<SHandle>	HArray;
public:
	dx10SamplerStateCache();
	~dx10SamplerStateCache();

	ID3DSamplerState* GetNativeSampler(SHandle Handle) const
	{
		return Handle < m_StateArray.size() ? m_StateArray[Handle].m_pState : nullptr;
	}

	void	ClearStateArray();

	SHandle	GetState(RHISampleDesc& desc );

	void	VSApplySamplers(const HArray& Samplers);
	void	PSApplySamplers(const HArray& Samplers);
	void	GSApplySamplers(const HArray& Samplers);
	void	HSApplySamplers(const HArray& Samplers);
	void	DSApplySamplers(const HArray& Samplers);
	void	CSApplySamplers(const HArray& Samplers);
	void	InvalidateComputeBindings();

	void	SetMaxAnisotropy( UINT uiMaxAniso);
	void SetMipLodBias(float mipMapLODBias);
	//	Marks all device sample as unused
	void	ResetDeviceState();

	//	Private declarations
private:
	typedef	ID3DSamplerState	IDeviceState;

	struct StateRecord 
	{
		u32					m_crc;
		IDeviceState*		m_pState;
	};

private:
	void	CreateState(RHISampleDesc desc, IDeviceState** ppIState );
	SHandle	FindState( const RHISampleDesc& desc, u32 StateCRC );

	static constexpr u32 SamplerSlots = D3D_COMMONSHADER_SAMPLER_SLOT_COUNT;
	static constexpr u32 UnknownCount = SamplerSlots + 1;

	struct Bindings
	{
		xr_array<SHandle, SamplerSlots> Handles{};
		u32 Count = UnknownCount;
	};

	template <typename Setter>
	void ApplySamplers(const HArray& Samplers, Bindings& Current, Setter SetSamplers) const;

	//	Private data
private:
	//	This must be cleared on device destroy
	xr_vector<StateRecord>	m_StateArray;

	Bindings PixelBindings;
	Bindings VertexBindings;
	Bindings GeometryBindings;
	Bindings HullBindings;
	Bindings DomainBindings;
	Bindings ComputeBindings;

	u32						m_uiMaxAnisotropy;
	float m_mipLodBias;
};

extern	dx10SamplerStateCache	SSManager;

#endif	//	dx10SamplerStateCache_included
