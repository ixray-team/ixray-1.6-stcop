#include "stdafx.h"
#include "SH_Atomic.h"
#include "ResourceManager.h"
#include "dxRenderDeviceRender.h"

///////////////////////////////////////////////////////////////////////
//	SVS
SVS::SVS() : vs(nullptr)
{
}

SVS::~SVS()
{
	DEV->_DeleteVS(this);
	_RELEASE(vs);
}

///////////////////////////////////////////////////////////////////////
//	SPS
SPS::~SPS								()			{	_RELEASE(ps);		DEV->_DeletePS			(this);	}

#ifdef USE_DX11
///////////////////////////////////////////////////////////////////////
//	SGS
SGS::~SGS								()			{	_RELEASE(gs);		DEV->_DeleteGS			(this);	}
SHS::~SHS								()			{	_RELEASE(sh);		DEV->_DeleteHS			(this);	}
SDS::~SDS								()			{	_RELEASE(sh);		DEV->_DeleteDS			(this);	}
SCS::~SCS								()			{	_RELEASE(sh);		DEV->_DeleteCS			(this);	}

///////////////////////////////////////////////////////////////////////
//	SInputSignature
SInputSignature::SInputSignature(ID3DBlob* pBlob)	{ VERIFY(pBlob); signature=pBlob; signature->AddRef();};
SInputSignature::~SInputSignature		()			{	_RELEASE(signature); DEV->_DeleteInputSignature(this); }
#endif //USE_DX11

///////////////////////////////////////////////////////////////////////
//	SState
SState::~SState							()			{	_RELEASE(state);	DEV->_DeleteState		(this);	}

///////////////////////////////////////////////////////////////////////
//	SDeclaration
#ifdef USE_DX11
HRESULT SDeclaration::GetOrCreateInputLayout(ID3DBlob* Signature, ID3DInputLayout*& Layout)
{
	const auto Existing = vs_to_layout.find(Signature);
	if (Existing != vs_to_layout.end())
	{
		Layout = Existing->second;
		return S_OK;
	}

	const HRESULT Result = RDevice->CreateInputLayout(reinterpret_cast<const D3D11_INPUT_ELEMENT_DESC*>(dx10_dcl_code.data()),
		u32(dx10_dcl_code.size()), Signature->GetBufferPointer(), Signature->GetBufferSize(), &Layout);
	if (SUCCEEDED(Result))
	{
		vs_to_layout.emplace(Signature, Layout);
	}
	return Result;
}
#endif

SDeclaration::~SDeclaration()
{	
	DEV->_DeleteDecl(this);	
#ifdef USE_DX11
	xr_map<ID3DBlob*, ID3DInputLayout*>::iterator iLayout;
	iLayout = vs_to_layout.begin();
	for( ; iLayout != vs_to_layout.end(); ++iLayout)
	{
		//	Release vertex layout
		_RELEASE(iLayout->second);
	}
#else //USE_DX11
	//	Release vertex layout
	_RELEASE(dcl);
#endif
}
