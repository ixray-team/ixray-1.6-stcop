#ifndef sh_atomicH
#define sh_atomicH
#pragma once
#include "../../xrCore/xr_resource.h"
#include "tss_def.h"

#ifdef USE_DX11
#	include "../../xrCore/xrSyncronize.h"
#	include "../xrRenderDX10/StateManager/dx10State.h"
#else
#	include "../xrRenderDX9/xrD3DDefs.h"
#endif

#pragma pack(push,4)


//////////////////////////////////////////////////////////////////////////
// Atomic resources
//////////////////////////////////////////////////////////////////////////
#ifdef USE_DX11
struct ECORE_API SInputSignature : public xr_resource_flagged
{
	ID3DBlob*							signature;
	SInputSignature(ID3DBlob* pBlob);
	~SInputSignature();
};
typedef	resptr_core<SInputSignature,resptr_base<SInputSignature> >	ref_input_sign;
#endif //USE_DX11

#ifdef USE_DX11
struct SpotShadowTreeBindings
{
	struct Constant
	{
		u16 Offset = 0;
		u8 Buffer = u8(-1);
	};

	struct Buffer
	{
		u32 Size = 0;
		u32 Slot = 0;
	};

	xr_array<Buffer, 2> Buffers{};
	Constant ViewProjection;
	Constant Transform;
	Constant Quantization;
	Constant Wind;
	Constant Wave;

	bool IsValid() const { return ViewProjection.Buffer != u8(-1); }
};
#endif

struct ECORE_API SVS : public xr_resource_uniq
{
	ID3DVertexShader*					vs;
	R_constant_table					constants;
#ifdef USE_DX11
	ref_input_sign						signature;
	u16 SpotShadowMatrixOffset = u16(-1);
	bool PositionOnly = false;
	bool UsesTreeWind = false;
	u32 SpotShadowBufferSize = 0;
	u16 SpotShadowBoneOffset = 0;
	u16 SpotShadowBoneCapacity = 0;
	u32 SpotShadowBoneBufferSize = 0;
	SpotShadowTreeBindings SpotShadowTree;
#endif //USE_DX11
	SVS				();
	~SVS			();
};
typedef	resptr_core<SVS,resptr_base<SVS> >	ref_vs;

//////////////////////////////////////////////////////////////////////////
struct ECORE_API SPS : public xr_resource_uniq
{
	ID3DPixelShader*					ps;
	R_constant_table					constants;
	~SPS			();
};
typedef	resptr_core<SPS,resptr_base<SPS> > ref_ps;

#ifdef USE_DX11
//////////////////////////////////////////////////////////////////////////
struct ECORE_API SGS : public xr_resource_uniq
{
	ID3DGeometryShader*					gs;
	R_constant_table					constants;
	~SGS			();
};
typedef	resptr_core<SGS,resptr_base<SGS> > ref_gs;

struct ECORE_API SHS : public xr_resource_uniq
{
	ID3D11HullShader*					sh;
	R_constant_table					constants;
	~SHS			();
};
typedef	resptr_core< SHS, resptr_base<SHS> >	ref_hs;

struct ECORE_API SDS : public xr_resource_uniq
{
	ID3D11DomainShader*					sh;
	R_constant_table					constants;
	~SDS			();
};
typedef	resptr_core< SDS, resptr_base<SDS> >	ref_ds;

struct ECORE_API SCS : public xr_resource_uniq
{
	ID3D11ComputeShader*					sh;
	R_constant_table					constants;
	~SCS			();
};
typedef	resptr_core< SCS, resptr_base<SCS> >	ref_cs;

#endif

//////////////////////////////////////////////////////////////////////////
struct ECORE_API SState : public xr_resource_flagged
{
	ID3DState*							state;
	SimulatorStates						state_code;
	~SState			();
};
typedef	resptr_core<SState,resptr_base<SState> >	ref_state;

//////////////////////////////////////////////////////////////////////////
#ifdef USE_DX11
#pragma pack(pop)
#endif

struct ECORE_API SDeclaration : public xr_resource_flagged
{
#ifdef USE_DX11
	xr_vector<RHIInputElementDesc> dx10_dcl_code;
	HRESULT GetOrCreateInputLayout(const SVS& Shader, u32 Stride, ID3DInputLayout*& Layout);
	void RemoveInputLayout(const SInputSignature* Signature);
	void LogInputLayoutFailure(const SVS& Shader, u32 Stride, HRESULT Result) const;
	bool MarkInputLayoutReported(const SVS& Shader, bool HasDraw);
	void RemoveInputLayoutReport(const SVS* Shader);

private:
	xrSRWLock InputLayoutLock;
	// A null layout represents E_INVALIDARG for this signature.
	xr_map<const SInputSignature*, ID3DInputLayout*> InputLayouts;
	xr_map<const SVS*, bool> ReportedInputLayouts;

public:
#else //USE_DX11	//	Don't need it: use ID3DInputLayout instead
					//	which is per ( declaration, VS input layout) pair
	IDirect3DVertexDeclaration9*		dcl;
#endif

	//	Use this for DirectX10 to cache DX9 declaration for comparison purpose only
	xr_vector<D3DVERTEXELEMENT9>		dcl_code;
	~SDeclaration	();
};
typedef	resptr_core<SDeclaration,resptr_base<SDeclaration> >	ref_declaration;

#ifndef USE_DX11
#pragma pack(pop)
#endif
#endif //sh_atomicH
