#pragma once
#include "RenderAPI.h"

#include "R_DStreams.h"
#include "r_constants.h"
#include "ShaderConstants.h"
#include "GeometryHeap.h"
#include "../../Include/xrRender/RHI/RHITopologyUtils.h"

#include "FVF.h"

struct GfxView
{
	Fmatrix View = Fidentity;
	Fmatrix Project = Fidentity;
	Fmatrix ViewOld = Fidentity;
	Fmatrix ProjectOld = Fidentity;
};

RENDER_API bool FlushNriRun();

namespace nri
{
struct Descriptor;
} // namespace nri

#pragma warning(push)
#pragma warning(disable:4324)
class RENDER_API GfxCmdList
{
	friend class NriPass;

public:
	enum MaxTextures
	{
		mtMaxPixelShaderTextures = 64,
		mtMaxComputeShaderTextures = 64,
	};

public:
	static constexpr u32 IotaSize = 65536;
	GeometryHeap* Heap = nullptr;

	CShaderConstants				Constants;

	ERHI_PRIMITIVE_TOPOLOGY			m_PrimitiveTopology;
private:
	EGeomSource GeomSource = EGeomSource::Static;
	u32 GeomPage = 0;
	u32 SourceBase = 0;

	// Pixel/Vertex constants
	R_constant_table*				ctable;

	// Pipeline state: the pass state plus the overrides recorded since SetStates
	GfxPipelineState*				state;
	RHIRasterizerDesc				Raster = {};
	RHIDepthStencilDesc				Depth = {};
	RHIBlendDesc					Blend = {};
	u32								StencilRef = 0;
	bool							ScissorOverride = false;
	bool							FillOverride = false;
	ERHI_FILL_MODE					FillOverrideMode = RHI_FILL_SOLID;

	// Lists
	STextureList*					T;
	SMatrixList*					M;

	// Lists-expanded
	CTexture*						Textures[6][mtMaxPixelShaderTextures] = {};
	u64								TextureMask[6] = {};
	u64								PendingTextureMask[6] = {};
	bool							HasPendingTextures = false;
	CMatrix*						matrices	[8	];	// matrices are supported only for FFP

	// Cached Device.IsEditorMode(): the editors alone draw visuals one by one, and they have per-pass texture matrices
	bool							EditorMode = false;

public:
	void Invalidate();
	struct
	{
		u32							Calls = 0;
		u32							Polys = 0;
	}								Stats;
public:
	IC	CTexture*					GetTexture			(u32 stage)
	{
		VERIFY(stage < CTexture::rstInvalid);
		return Textures[stage / CTexture::rstVertex][stage % CTexture::rstVertex];
	}

	IC static float						GetWidth();
	IC static float						GetHeight();
	IC static float						GetTargetWidth();
	IC static float						GetTargetHeight();

	// API
		void						SetView				(const GfxView& View);
	ICF	void						SetView				(const Fmatrix& View, const Fmatrix& Project)	{ SetView({ View, Project, ViewState.ViewOld, ViewState.ProjectOld }); }
	ICF	const GfxView&				GetView				() const								{ return ViewState; }
		void						SetObjectTransform	(const Fmatrix& World, const Fmatrix& WorldOld = Fidentity);
	ICF	const Fmatrix&				GetObjectTransform	() const								{ return World; }
	ICF	const Fmatrix&				GetWorldViewProject	() const								{ return WorldViewProject; }

		void						SetRenderTargets	(std::initializer_list<IRHIRenderTargetView*> Targets, IRHIDepthStencilView* Depth);
	ICF	void						SetRenderTarget		(IRHIRenderTargetView* View, u32 Index = 0)	{ TargetViews[Index] = View; }
	ICF	IRHIRenderTargetView*		GetRenderTarget		(u32 Index = 0) const					{ return TargetViews[Index]; }
	ICF	void						SetDepthStencil		(IRHIDepthStencilView* View)			{ DepthView = View; }
	ICF	IRHIDepthStencilView*		GetDepthStencil		() const								{ return DepthView; }
	ICF	void						SetViewport			(RHIViewport& Viewport)					{ LastViewport = Viewport; }
		void						ClearTarget			(IRHIRenderTargetView* Target, ERTColor Color = ERTColor::Transparent);
		void						ClearTarget			(IRHIRenderTargetView* Target, const float* Color);
		void						ClearDepthStencil	(IRHIDepthStencilView* View, ERHI_CLEAR_TARGET Flags, float Depth, u8 Stencil);
		void						CopySurface			(IRHISurface* Dest, IRHISurface* Source);
	ICF	void						CopySurface			(IRHIRenderTargetView* Dest, IRHIRenderTargetView* Source)	{ CopySurface(Dest->GetSurface(), Source->GetSurface()); }

		void						SetConstantTable		(R_constant_table* C);
	IC	void						SetConstantTable		(ref_ctable& C_)						{ SetConstantTable(C_ ? &*C_ : nullptr);			}

		void						SetTextures		(STextureList* T);
	IC	void						SetTextures		(ref_texture_list& T_)				{ SetTextures(T_ ? &*T_ : nullptr);			}

	IC	void						SetMatrices		(SMatrixList* M);
	IC	void						SetMatrices		(ref_matrix_list& M)				{ SetMatrices(M ? &*M : nullptr);			}

	IC	void						SetPipeline		(SPass& P);
	IC	void						SetPass			(SPass& P);
	IC	void						SetPass			(ShaderElement* S, u32	pass=0);
	IC	void						SetPass			(ref_selement& S, u32	pass=0)		{ SetPass(S ? &*S : nullptr,pass);		}

	IC	void						SetPass			(Shader* S, u32 pass=0);
	IC	void						SetPass			(ref_shader& S, u32 pass=0)			{ SetPass(S ? &*S : nullptr,pass);			}

	ICF	void						SetStates			(GfxPipelineState* _state);
	ICF	void						SetStates			(ref_state& _state)					{ SetStates(_state->state);	}

	// Vertex shader of the current pass (resources a visual binds itself, e.g. instance buffers)
	ICF SVS*						GetVS				() const								{ return CurrentVS; }
		// Bound by hand past SetTextures: the surface of a target, or a view NRI made. With neither the slot is let go
		void						SetResource			(ERHI_SHADER_TYPE Stage, u32 Slot);
		void						SetResource			(ERHI_SHADER_TYPE Stage, u32 Slot, IRHISurface* Surface);
		void						SetResource			(ERHI_SHADER_TYPE Stage, u32 Slot, nri::Descriptor* View);
		// A texture's view: the one NRI made of it, else its surface
		void						SetTexture			(ERHI_SHADER_TYPE Stage, u32 Slot, CTexture* Texture);
	ICF void						SetGeometry		(SGeometry* _geom);
	ICF void						SetGeometry		(ref_geom& _geom)					{	SetGeometry(_geom ? &*_geom : nullptr);		}
	ICF void						SetSourceBase		(u32 Base)								{ SourceBase = Base; }
	ICF	RHIRasterizerDesc&			EditRaster			()										{ return Raster; }
	ICF	RHIDepthStencilDesc&		EditDepth			()										{ return Depth; }
	ICF	RHIBlendDesc&				EditBlend			()										{ return Blend; }
		void						SetStencil			(u32 Enable, u32 Func = D3DCMP_ALWAYS, u32 Ref = 0x00, u32 Mask = 0x00, u32 WriteMask = 0x00, u32 Fail = D3DSTENCILOP_KEEP, u32 Pass = D3DSTENCILOP_KEEP, u32 ZFail = D3DSTENCILOP_KEEP);
	ICF	void						SetStencilRef		(u32 Ref)								{ StencilRef = Ref; }
	ICF	void						SetDepthEnable		(u32 Enable)							{ if (Depth.DepthEnable != !!Enable) EditDepth().DepthEnable = !!Enable; }
	ICF	void						SetDepthFunc		(u32 Func)								{ if (Depth.DepthFunc != ERHI_COMPARISON(Func)) EditDepth().DepthFunc = ERHI_COMPARISON(Func); }
	ICF	void						SetDepthWrite		(bool Write)							{ EditDepth().DepthWriteMask = Write ? RHI_DEPTH_WRITE_MASK_ALL : RHI_DEPTH_WRITE_MASK_ZERO; }
		void						SetBlend			(bool Enable, u32 Src, u32 Dst);
		void						SetColorWriteEnable	(u32 Mask = D3DCOLORWRITEENABLE_RED | D3DCOLORWRITEENABLE_GREEN | D3DCOLORWRITEENABLE_BLUE | D3DCOLORWRITEENABLE_ALPHA);
	ICF	void						SetCullMode			(ERHI_CULLMODE Mode)					{ if (Raster.CullMode != ERHI_CULL_MODE(Mode)) EditRaster().CullMode = ERHI_CULL_MODE(Mode); }
	ICF	ERHI_CULLMODE				GetCullMode			() const								{ return ERHI_CULLMODE(Raster.CullMode); }
	ICF	void						SetAlphaRef			(u32 Ref)								{ Constants.Write<CBMaterial>().m_AlphaRef = Ref / 255.0f; }
		void						SetScissor			(Irect* Rect = nullptr);
		void						SetScissorOverride	(bool Override);
	ICF	const Irect*				GetScissor			() const								{ return Raster.ScissorEnable ? &LastScissor : nullptr; }
		void						SetFillModeOverride	(bool Override, u32 Mode);

	ICF	CTexture*					GetPassTexture		(u32 Stage) const
	{
		if (T)
		{
			for (const auto& [Slot, Texture] : *T)
			{
				if (Slot == Stage)
				{
					return Texture._get();
				}
			}
		}
		return nullptr;
	}

	ICF	void						Draw				(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 VertexCount, u32 StartVertex);
	ICF	void						DrawIndexed			(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 IndexCount, u32 StartIndex, u32 BaseVertex);
	ICF	void						DrawInstanced		(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 VertexCount, u32 InstanceCount, u32 StartVertex);
	ICF	void						DrawIndexedInstanced(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 IndexCount, u32 InstanceCount, u32 StartIndex, u32 BaseVertex);

	// Device create / destroy / frame signaling
	void							OnFrameBegin		();
	void							OnFrameEnd			();
	void							OnDeviceCreate		();
	void							OnDeviceDestroy		();

	GfxCmdList()						{	Invalidate(); };

private:
	bool	PrepareDraw(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 Count, u32 Instances);
	void	DrawPages(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 Count, u32 InstanceCount, bool IsIndexed, u32 First);
	ICF void SetDrawBase(u32 VertexBase, u32 Flags);
	ICF void SetPulledBase(u32 VertexBase);
	void	TellDropped();
	void	UpdateObject();
	// What a compute pass bound is let go after its dispatch
	void	UnbindComputeTextures();

	GfxView					ViewState;
	Fmatrix					World = Fidentity;
	Fmatrix					WorldOld = Fidentity;
	Fmatrix					WorldViewProject = Fidentity;

private:
	SVS*					CurrentVS = nullptr;

	struct HandView
	{
		IRHISurface* Surface;
		nri::Descriptor* View;
	};

	void BindByHand(ERHI_SHADER_TYPE Stage, u32 Slot, HandView Nri);

	// What a pass recorded through NRI needs to know about the state set here
	SPass*					Pass = nullptr;
	// Of the pixel and the vertex stage: what NRI reads there, and the registers views are bound to by hand
	HandView				HandViews[2][64] = {};
	u64						RawViews[2] = {};
	RHIViewport				LastViewport;
	Irect					LastScissor = {};
	IRHIRenderTargetView*	TargetViews[8] = {};
	IRHIDepthStencilView*	DepthView = nullptr;
};
#pragma warning(pop)

#include "D3DUtils.h"
