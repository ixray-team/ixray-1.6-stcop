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
SInputSignature::~SInputSignature		()			{	DEV->_DeleteInputSignature(this); _RELEASE(signature); }
#endif //USE_DX11

///////////////////////////////////////////////////////////////////////
//	SState
SState::~SState							()			{	_RELEASE(state);	DEV->_DeleteState		(this);	}

///////////////////////////////////////////////////////////////////////
//	SDeclaration
#ifdef USE_DX11
HRESULT SDeclaration::GetOrCreateInputLayout(const SVS& Shader, u32 Stride, ID3DInputLayout*& Layout)
{
	const auto* Signature = Shader.signature._get();
	const auto FindLayout = [&]
	{
		const auto Entry = InputLayouts.find(Signature);
		if (Entry == InputLayouts.end())
		{
			return false;
		}
		Layout = Entry->second;
		return true;
	};

	{
		const xrSRWLockGuard Guard(InputLayoutLock, true);
		if (FindLayout())
		{
			return Layout ? S_OK : E_INVALIDARG;
		}
	}

	HRESULT Result;
	{
		const xrSRWLockGuard Guard(InputLayoutLock);
		if (FindLayout())
		{
			return Layout ? S_OK : E_INVALIDARG;
		}

		PROF_EVENT("Render.InputLayout.Create");
		auto* Bytecode = Signature->signature;
		Layout = nullptr;
		Result = RDevice->CreateInputLayout(reinterpret_cast<const D3D11_INPUT_ELEMENT_DESC*>(dx10_dcl_code.data()),
			u32(dx10_dcl_code.size()), Bytecode->GetBufferPointer(), Bytecode->GetBufferSize(), &Layout);
		if (SUCCEEDED(Result) && Layout)
		{
			InputLayouts.emplace(Signature, Layout);
		}
		else if (Result == E_INVALIDARG)
		{
			InputLayouts.emplace(Signature, nullptr);
		}
	}

	if (Result == E_INVALIDARG)
	{
		LogInputLayoutFailure(Shader, Stride, Result);
	}
	return Result;
}

void SDeclaration::RemoveInputLayout(const SInputSignature* Signature)
{
	const xrSRWLockGuard Guard(InputLayoutLock);
	const auto Entry = InputLayouts.find(Signature);
	if (Entry != InputLayouts.end())
	{
		_RELEASE(Entry->second);
		InputLayouts.erase(Entry);
	}
}

void SDeclaration::LogInputLayoutFailure(const SVS& Shader, u32 Stride, HRESULT Result) const
{
	Msg("! [input layout] HRESULT=0x%08X VS='%s' declaration=%p stride=%u elements=%u",
		u32(Result), Shader.cName.c_str(), static_cast<const void*>(this), Stride, u32(dx10_dcl_code.size()));

	for (const auto& Element : dx10_dcl_code)
	{
		Msg("! [input layout]   %s%u format=%u slot=%u offset=%u class=%u step=%u",
			Element.SemanticName, Element.SemanticIndex, u32(Element.Format), Element.InputSlot,
			Element.AlignedByteOffset, u32(Element.InputSlotClass), Element.InstanceDataStepRate);
	}
}

bool SDeclaration::MarkInputLayoutReported(const SVS& Shader, bool HasDraw)
{
	const xrSRWLockGuard Guard(InputLayoutLock);
	const auto [Entry, First] = ReportedInputLayouts.try_emplace(&Shader, HasDraw);
	const bool ShouldReport = First || (HasDraw && !Entry->second);
	Entry->second |= HasDraw;
	return ShouldReport;
}

void SDeclaration::RemoveInputLayoutReport(const SVS* Shader)
{
	const xrSRWLockGuard Guard(InputLayoutLock);
	ReportedInputLayouts.erase(Shader);
}
#endif

SDeclaration::~SDeclaration()
{	
	DEV->_DeleteDecl(this);	
#ifdef USE_DX11
	for (auto& Entry : InputLayouts)
	{
		_RELEASE(Entry.second);
	}
#else //USE_DX11
	//	Release vertex layout
	_RELEASE(dcl);
#endif
}
