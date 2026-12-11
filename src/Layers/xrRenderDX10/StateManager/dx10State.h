#ifndef	dx10State_included
#define	dx10State_included
#pragma once

class SimulatorStates;

#include "dx10SamplerStateCache.h"

class dx10State
{
//	Public interface
public:
	dx10State();	//	These have to be private bu xr_new/xr_delete don't support this
	~dx10State();

	static dx10State* Create( SimulatorStates& state_code );

	//	DX9 unified interface
	HRESULT Apply();
	enum class DepthOnlyState
	{
		Compatible,
		Missing,
		Scissor,
		Stencil,
		Blend
	};

	DepthOnlyState GetDepthOnlyStates(ID3DRasterizerState*& Rasterizer, ID3DDepthStencilState*& Depth, ID3DBlendState*& Blend) const;
	bool GetNativePassStates(ID3DRasterizerState*& Rasterizer, ID3DDepthStencilState*& Depth, ID3DBlendState*& Blend) const
	{
		Rasterizer = m_pRasterizerState;
		Depth = m_pDepthStencilState;
		Blend = m_pBlendState;
		return Rasterizer && Depth && Blend;
	}
	ID3DSamplerState* GetPixelSampler(u32 Slot) const;
	u32 GetStencilRef() const { return m_uiStencilRef; }
	void	Release();

	//	DX10 specific
	void	UpdateStencilRef( UINT Ref ) { m_uiStencilRef = Ref; }
	void	UpdateAlphaRef( UINT Ref ) { m_uiAlphaRef = Ref; }

//	User restricted interface
private:
	typedef	dx10SamplerStateCache::HArray tSamplerHArray;

private:
	static void InitSamplers( tSamplerHArray& SamplerArray, SimulatorStates& state_code, int iBaseSamplerIndex);

private:
	//	All states are supposed to live along all application lifetime
	ID3DRasterizerState*		m_pRasterizerState;		//	Weak link
	ID3DDepthStencilState*	m_pDepthStencilState;	//	Weak link
	ID3DBlendState*			m_pBlendState;			//	Weak link

	tSamplerHArray				m_VSSamplers;
	tSamplerHArray				m_PSSamplers;
	tSamplerHArray				m_GSSamplers;
	tSamplerHArray				m_CSSamplers;
	tSamplerHArray				m_HSSamplers;
	tSamplerHArray				m_DSSamplers;

	UINT						m_uiStencilRef;
	UINT						m_uiAlphaRef;

//	Private data
private:
};

#endif	//	dx10State_included
