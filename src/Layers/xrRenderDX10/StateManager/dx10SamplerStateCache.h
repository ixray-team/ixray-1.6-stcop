#ifndef	dx10SamplerStateCache_included
#define	dx10SamplerStateCache_included
#pragma once


class dx10SamplerStateCache
{
public:
	float GetMipLodBias() const { return m_mipLodBias; }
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

	void	VSApplySamplers(HArray &samplers);
	void	PSApplySamplers(HArray &samplers);
	void	GSApplySamplers(HArray &samplers);
	void	HSApplySamplers(HArray &samplers);
	void	DSApplySamplers(HArray &samplers);
	void	CSApplySamplers(HArray &samplers);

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

	void	PrepareSamplerStates(
		HArray &samplers, 
		ID3DSamplerState	*pSS[D3D_COMMONSHADER_SAMPLER_SLOT_COUNT],
		SHandle pCurrentState[D3D_COMMONSHADER_SAMPLER_SLOT_COUNT],
		u32	&uiMin,
		u32	&uiMax
	) const;

	//	Private data
private:
	//	This must be cleared on device destroy
	xr_vector<StateRecord>	m_StateArray;

	SHandle					m_aPSSamplers[D3D_COMMONSHADER_SAMPLER_SLOT_COUNT];
	SHandle					m_aVSSamplers[D3D_COMMONSHADER_SAMPLER_SLOT_COUNT];
	SHandle					m_aGSSamplers[D3D_COMMONSHADER_SAMPLER_SLOT_COUNT];
	SHandle					m_aHSSamplers[D3D_COMMONSHADER_SAMPLER_SLOT_COUNT];
	SHandle					m_aDSSamplers[D3D_COMMONSHADER_SAMPLER_SLOT_COUNT];
	SHandle					m_aCSSamplers[D3D_COMMONSHADER_SAMPLER_SLOT_COUNT];

	u32						m_uiMaxAnisotropy;
	float m_mipLodBias;
};

extern	dx10SamplerStateCache	SSManager;

#endif	//	dx10SamplerStateCache_included
