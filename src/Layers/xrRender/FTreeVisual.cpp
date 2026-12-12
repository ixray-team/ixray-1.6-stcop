#include "stdafx.h"


#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/IGame_Level.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/Fmesh.h"

#include "FTreeVisual.h"
#include <tuple>

#include "ResourceManager.h"
#include "dxRenderDeviceRender.h"

shared_str					m_xform		;
shared_str					m_xform_v	;
shared_str					c_consts	;
shared_str					c_wave		;
shared_str					c_wind		;
shared_str					c_c_bias	;
shared_str					c_c_scale	;
shared_str					c_c_sun		;

FTreeVisual::FTreeVisual	(void)
{
}

FTreeVisual::~FTreeVisual	(void)
{
}

void FTreeVisual::Release	()
{
	dxRender_Visual::Release	();
}

void FTreeVisual::Load(const char* N, IReader* data, u32 dwFlags)
{
	dxRender_Visual::Load(N, data, dwFlags);

	RHIInputElementDesc* vFormat	= nullptr;
	size_t FormatSize = 0;

	// read vertices
	bool FoundedChunk = !!data->find_chunk(OGF_GCONTAINER);
	R_ASSERT2(FoundedChunk, "Not found chunk OGF_GCONTAINER");

	{
		// verts
		u32 ID				= data->r_u32				();
		vBase				= data->r_u32				();
		vCount				= data->r_u32				();
		vFormat				= RImplementation.getVB_Format	(ID, &FormatSize);
		
		VERIFY				(nullptr==p_rm_Vertices);

		p_rm_Vertices		= RImplementation.getVB			(ID);
		p_rm_Vertices->AddRef();

		// indices
		dwPrimitives		= 0;
		ID					= data->r_u32				();
		iBase				= data->r_u32				();
		iCount				= data->r_u32				();
		dwPrimitives		= iCount/3;
		
		VERIFY				(nullptr==p_rm_Indices);
		p_rm_Indices			= RImplementation.getIB		(ID);
		p_rm_Indices->AddRef	();
	}

	// load tree-def
	FoundedChunk = !!data->find_chunk(OGF_TREEDEF2);
	R_ASSERT2(FoundedChunk, "Not found chunk OGF_TREEDEF2");

	{
		data->r			(&xform,	sizeof(xform));
		data->r			(&c_scale,	sizeof(c_scale));	c_scale.rgb.mul	(.5f);	c_scale.hemi*=.5f;	c_scale.sun	*=.5f;
		data->r			(&c_bias,	sizeof(c_bias));	c_bias.rgb.mul	(.5f);	c_bias.hemi	*=.5f;	c_bias.sun	*=.5f;
		//Msg				("hemi[%f / %f], sun[%f / %f]",c_scale.hemi,c_bias.hemi,c_scale.sun,c_bias.sun);
	}

	// Geom
	rm_geom.create			(vFormat, FormatSize, p_rm_Vertices,p_rm_Indices);

#if defined(USE_DX11) && RENDER == R_R4
	xr_vector<RHIInputElementDesc> Declaration(vFormat, vFormat + FormatSize);
	Declaration.push_back({"TREE_INSTANCE", 0, ERHI_FORMAT::R32_UINT, 1, 0, ERHI_INPUT_CLASSIFICATION::INSTANCE_DATA, 1});
	InstanceDeclaration = DEV->_CreateDecl(Declaration.data(), Declaration.size());
	if (!(dwFlags & DeferInstanceUpload))
	{
		FTreeVisual* Tree = this;
		UploadInstances(&Tree, 1);
	}
#endif

	// Get constants
	m_xform				= "m_xform";
	m_xform_v			= "m_xform_v";
	c_consts			= "consts";
	c_wave				= "wave";
	c_wind				= "wind";
	c_c_bias			= "c_bias";
	c_c_scale			= "c_scale";
	c_c_sun				= "c_sun";
}

struct	FTreeVisual_setup
{
	u32			dwFrame;
	float		scale;
	Fvector4	wave;
	Fvector4	wind;

	FTreeVisual_setup() 
	{
		dwFrame	= 0;
	}

	void		calculate	()
	{
		dwFrame					= Device.dwFrame;

		auto& currentEnv = g_pGamePersistent->Environment().CurrentEnv;

		// Calc wind-vector3, scale
		float	tm_rot			= PI_MUL_2 * Device.fTimeGlobal / currentEnv->trees_rotation;
		wind.set				(std::sin(tm_rot),0, std::cos(tm_rot),0);	wind.normalize	();	wind.mul(currentEnv->trees_amplitude);	// dir1*amplitude
		scale					= 1.f/float(FTreeVisual_quant);

		// setup constants
		wave.set				(currentEnv->trees_wave.x, currentEnv->trees_wave.y, currentEnv->trees_wave.z, Device.fTimeGlobal * currentEnv->trees_speed);			// wave
		wave.div				(PI_MUL_2);
	}
};

static FTreeVisual_setup g_TreeWindCurrent, g_TreeWindPrevious;

static FTreeVisual_setup& UpdateTreeWind()
{
	if (g_TreeWindCurrent.dwFrame != Device.dwFrame)
	{
		g_TreeWindPrevious = g_TreeWindCurrent;
		g_TreeWindCurrent.calculate();
	}
	return g_TreeWindCurrent;
}

#if defined(USE_DX11) && RENDER == R_R4
FTreeVisual::ShadowWind FTreeVisual::CaptureShadowWind()
{
	const auto& Setup = UpdateTreeWind();
	return {{Setup.scale, Setup.scale, 0.f, 0.f}, Setup.wind, Setup.wave};
}

#endif

FTreeVisual::DrawRange FTreeVisual::GetDrawRangeForLod(float) const
{
	return {iBase, dwPrimitives, vCount};
}

FTreeVisual::DrawRange FTreeVisual_PM::GetDrawRangeForLod(float Lod) const
{
	if (!(Lod >= 0.f) || !pSWI || !pSWI->count)
	{
		return {};
	}
	const auto Index = u32(iFloor((1.f - Lod) * float(pSWI->count - 1) + 0.5f));
	const auto& Window = pSWI->sw[Index];
	return {iBase + Window.offset, Window.num_tris, Window.num_verts, Index};
}

void FTreeVisual::SetTreeConstants()
{
	//PROF_EVENT("FTreeVisual::Render");
	auto& tvs = UpdateTreeWind();
	auto& tvs_old = g_TreeWindPrevious;

	// setup constants
#if RENDER!=R_R1
	Fmatrix xform_v;
	xform_v.mul_43(RCache.get_xform_view(), xform);
	RCache.tree.set_m_xform_v (xform_v);
#endif

	float s = ps_r__Tree_SBC;
	RCache.tree.set_m_xform	(xform);

	RCache.tree.set_consts	(tvs.scale, tvs.scale, 0, 0);
	RCache.tree.set_wave	(tvs.wave);
	RCache.tree.set_wind	(tvs.wind);

	RCache.tree.set_consts_old(tvs_old.scale, tvs_old.scale, 0, 0);
	RCache.tree.set_wave_old(tvs_old.wave);
	RCache.tree.set_wind_old(tvs_old.wind);

#if RENDER!=R_R1
	s *= 1.3333f;
	RCache.tree.set_c_scale(s * c_scale.rgb.x, s * c_scale.rgb.y, s * c_scale.rgb.z, s * c_scale.hemi);
	RCache.tree.set_c_bias(s * c_bias.rgb.x, s * c_bias.rgb.y, s * c_bias.rgb.z, s * c_bias.hemi);
#else
	CEnvDescriptor&	desc	= *g_pGamePersistent->Environment().CurrentEnv;
	RCache.tree.set_c_scale	(s*c_scale.rgb.x,					s*c_scale.rgb.y,					s*c_scale.rgb.z,				s*c_scale.hemi);
	RCache.tree.set_c_bias	(s*c_bias.rgb.x + desc.ambient.x,	s*c_bias.rgb.y + desc.ambient.y,	s*c_bias.rgb.z+desc.ambient.z,	s*c_bias.hemi);
#endif

	RCache.tree.set_c_sun(s * c_scale.sun, s * c_bias.sun, 0, 0);
}

#define PCOPY(a)	a = pFrom->a
void	FTreeVisual::Copy	(dxRender_Visual *pSrc)
{
	dxRender_Visual::Copy	(pSrc);

	FTreeVisual	*pFrom		= dynamic_cast<FTreeVisual*> (pSrc);

	PCOPY(rm_geom);

	PCOPY(p_rm_Vertices);	if (p_rm_Vertices) p_rm_Vertices->AddRef();

	PCOPY(vBase);
	PCOPY(vCount);

	PCOPY(p_rm_Indices);	if (p_rm_Indices) p_rm_Indices->AddRef();

	PCOPY(iBase);
	PCOPY(iCount);
	PCOPY(dwPrimitives);

	PCOPY(InstanceDeclaration);
#if defined(USE_DX11) && RENDER == R_R4
	PCOPY(InstanceData);
	PCOPY(InstanceIndex);
#endif
	PCOPY(xform);
	PCOPY(c_scale);
	PCOPY(c_bias);
}

//-----------------------------------------------------------------------------------
// Stripified Tree
//-----------------------------------------------------------------------------------
FTreeVisual_ST::FTreeVisual_ST	(void)
{
}
FTreeVisual_ST::~FTreeVisual_ST	(void)
{
}
void FTreeVisual_ST::Release	()
{
	inherited::Release			();
}
void FTreeVisual_ST::Load		(const char* N, IReader *data, u32 dwFlags)
{
	inherited::Load				(N,data,dwFlags);
}
void FTreeVisual_ST::Copy		(dxRender_Visual *pSrc)
{
	inherited::Copy				(pSrc);
}

//-----------------------------------------------------------------------------------
// Progressive Tree
//-----------------------------------------------------------------------------------
FTreeVisual_PM::FTreeVisual_PM(void)
{
	pSWI						= 0;
	last_lod					= 0;
}
FTreeVisual_PM::~FTreeVisual_PM(void)
{
}
void FTreeVisual_PM::Release	()
{
	inherited::Release			();
}
void FTreeVisual_PM::Load		(const char* N, IReader *data, u32 dwFlags)
{
	inherited::Load				(N,data,dwFlags);

	bool FoundedChunk = !!data->find_chunk(OGF_SWICONTAINER);
	R_ASSERT2(FoundedChunk, "Not found chunk OGF_SWICONTAINER");

	{
		u32 ID					= data->r_u32				();
		pSWI					= RImplementation.getSWI	(ID);
	}
}
void FTreeVisual_PM::Copy		(dxRender_Visual *pSrc)
{
	inherited::Copy				(pSrc);
	FTreeVisual_PM	*pFrom		= dynamic_cast<FTreeVisual_PM*> (pSrc);
	PCOPY						(pSWI);
}

FTreeVisual::DrawRange FTreeVisual::GetDrawRange(float)
{
	return {iBase, dwPrimitives, vCount};
}

FTreeVisual::DrawRange FTreeVisual_PM::GetDrawRange(float Lod)
{
	if (Lod >= 0.f)
	{
		last_lod = iFloor((1.f - Lod) * float(pSWI->count - 1) + 0.5f);
	}
	VERIFY(last_lod < pSWI->count);
	const auto& Window = pSWI->sw[last_lod];
	return {iBase + Window.offset, Window.num_tris, Window.num_verts, last_lod};
}

void FTreeVisual::Render(float Lod)
{
#if defined(USE_DX11) && RENDER == R_R4
	RenderWithInstanceSlot(Lod, GetInstanceSlot());
#else
#if RENDER == R_R1 || RENDER == R_R2
	if (RCache.get_c(MuConstant))
	{
		MuItem Item{this, GetDrawRange(Lod)};
		RenderMu(&Item, 1);
		return;
	}
#endif
	RenderSingle(GetDrawRange(Lod));
#endif
}

#if defined(USE_DX11) && RENDER == R_R4
void FTreeVisual::RenderWithInstanceSlot(float Lod, int Slot)
{
	const auto Range = GetDrawRange(Lod);
	if (Slot >= 0)
	{
		FTreeVisual* Tree = this;
		RenderInstances(&Tree, 1, Range, Slot);
		return;
	}
	RenderSingle(Range);
}
#endif

#if RENDER == R_R1 || RENDER == R_R2
void CBackend::RenderMu(u32 Base, u32 Vertices, u32 First, u32 Primitives, u32 Count)
{
	stat.calls++;
	stat.verts += Vertices * Count;
	stat.polys += Primitives * Count;
	stat.r.s_flora.add(Vertices * Count);
	constants.flush();
	GRHI->ApplyRenderTargetChange();
	GRHI->SetPrimitiveTopology(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST);
	GRHI->DrawIndexedInstanced(Base, 0, Vertices, First, Primitives, Count, 0);
}

void FTreeVisual::PrepareMuDeclaration()
{
	auto Declaration = rm_geom->dcl->dcl_code;
	Declaration.pop_back();
	for (u8 Row = 0; Row < MuRows; ++Row)
	{
		Declaration.push_back({1, u16(Row * 16), D3DDECLTYPE_FLOAT4, D3DDECLMETHOD_DEFAULT, D3DDECLUSAGE_TEXCOORD, u8(2 + Row)});
	}
	Declaration.push_back(D3DDECL_END());
	InstanceDeclaration = DEV->_CreateDecl(Declaration.data());
}

void FTreeVisual::SortMu(MuItem* Items, u32 Count)
{
	PROF_EVENT("Render.MU.Sort");
	const auto Key = [](const MuItem& Item)
	{
		return std::tuple{Item.Tree->rm_geom._get(), Item.Tree->vBase, Item.Range.FirstIndex,
			Item.Range.PrimitiveCount, Item.Range.VertexCount};
	};
	std::sort(Items, Items + Count, [&](const MuItem& A, const MuItem& B)
	{
		const auto Left = Key(A);
		const auto Right = Key(B);
		return Left == Right ? std::less<FTreeVisual*>{}(A.Tree, B.Tree) : Left < Right;
	});
	for (u32 First = 0; First < Count;)
	{
		u32 End = First + 1;
		while (End < Count && Key(Items[First]) == Key(Items[End]))
		{
			++End;
		}
		Items[First].Run = End - First;
		First = End;
	}
}

void FTreeVisual::RenderMu(MuItem* Items, u32 Count)
{
	auto& Wind = UpdateTreeWind();
	RCache.tree.set_wave(Wind.wave);
	RCache.tree.set_wind(Wind.wind);
	RCache.set_c(MuConstant, Wind.scale, Wind.scale, 0.f, 0.f);

#if RENDER == R_R1
	const float Scale = ps_r__Tree_SBC;
	const auto& Ambient = g_pGamePersistent->Environment().CurrentEnv->ambient;
#endif
	const u32 Stride = MuRows * sizeof(Fvector4);
	auto& Stream = RCache.Vertex;
	const u32 Capacity = Stream.GetSize() / Stride;
	CHECK_OR_EXIT(Capacity > 0, "MU vertex stream is too small");
	for (u32 Start = 0; Start < Count;)
	{
		const u32 Batch = std::min(Count - Start, Capacity);
		auto* Draws = Items + Start;
#if RENDER == R_R2
		const auto Discard = Stream.DiscardID();
#endif
		u32 Needed = 0;
		for (u32 First = 0; First < Batch;)
		{
			auto& Item = Draws[First];
			const u32 Run = std::min(Item.Run, Batch - First);
			if (Item.Run > Run)
			{
				Draws[Batch].Run = Item.Run - Run;
				Item.Run = Run;
			}
			bool Reuse = false;
#if RENDER == R_R2
			const u32 Base = Item.Tree->Upload.Offset;
			Reuse = true;
#endif
			for (u32 I = 0; I < Run; ++I)
			{
				auto& Entry = Draws[First + I];
				if (Entry.Tree->Type == MT_TREE_PM)
				{
					static_cast<FTreeVisual_PM*>(Entry.Tree)->SetLastLod(Entry.Range.LodIndex);
				}
#if RENDER == R_R2
				const auto& Cached = Entry.Tree->Upload;
				Reuse = Reuse && Cached.Frame == Device.dwFrame && Cached.Buffer == Stream.Buffer() &&
					Cached.Discard == Discard && Cached.Offset == Base + I;
#endif
			}
#if RENDER == R_R2
			Item.Offset = Reuse ? Base : u32(-1);
#endif
			Needed += Reuse ? 0 : Run;
			First += Run;
		}

		if (Needed < Batch)
		{
			PROF_EVENT("Render.MU.Reuse");
		}
		if (Needed)
		{
			u32 Offset;
			Fvector4* Rows;
			{
				PROF_EVENT("Render.MU.Lock");
				// Reserve enough for every run. DISCARD may invalidate all cached offsets.
				Rows = static_cast<Fvector4*>(Stream.Lock(Batch, Stride, Offset));
			}
			u32 Written = 0;
			{
				PROF_EVENT("Render.MU.Fill");
				for (u32 First = 0; First < Batch; First += Draws[First].Run)
				{
					auto& Item = Draws[First];
#if RENDER == R_R2
					if (Item.Offset != u32(-1) && Stream.DiscardID() == Discard)
					{
						continue;
					}
#endif
					Item.Offset = Offset + Written;
					for (u32 I = 0; I < Item.Run; ++I, ++Written)
					{
						auto& Tree = *Draws[First + I].Tree;
						const auto& M = Tree.xform;
						Rows[0].set(M._11, M._21, M._31, M._41);
						Rows[1].set(M._12, M._22, M._32, M._42);
						Rows[2].set(M._13, M._23, M._33, M._43);
#if RENDER == R_R2
						Tree.Upload = {Device.dwFrame, Stream.DiscardID(), Offset + Written, Stream.Buffer()};
#else
						const auto& A = Tree.c_scale;
						const auto& B = Tree.c_bias;
						Rows[3].set(A.rgb.x * Scale, A.rgb.y * Scale, A.rgb.z * Scale, A.hemi * Scale);
						Rows[4].set(B.rgb.x * Scale + Ambient.x, B.rgb.y * Scale + Ambient.y, B.rgb.z * Scale + Ambient.z, B.hemi * Scale);
						Rows[5].set(A.sun * Scale, B.sun * Scale, 0.f, 0.f);
#endif
						Rows += MuRows;
					}
				}
			}
			{
				PROF_EVENT("Render.MU.Unlock");
				Stream.Unlock(Written, Stride);
			}
		}
		{
			PROF_EVENT("Render.MU.Draw");
			for (u32 First = 0; First < Batch; First += Draws[First].Run)
			{
				const auto& Item = Draws[First];
				auto& Tree = *Item.Tree;
				auto& Declaration = Tree.InstanceDeclaration;
				if (!Declaration)
				{
					Tree.PrepareMuDeclaration();
				}
				RCache.set_Format(Declaration->dcl);
				RCache.set_Vertices(Tree.rm_geom->vb, Tree.rm_geom->vb_stride);
				RCache.set_Indices(Tree.rm_geom->ib);
				Stream.Buffer()->SetVertexBuffer(1, Stride, Item.Offset * Stride);
				RCache.RenderMu(Tree.vBase, Item.Range.VertexCount, Item.Range.FirstIndex, Item.Range.PrimitiveCount, Item.Run);
			}
		}
		Start += Batch;
	}
}
#endif

void FTreeVisual::RenderSingle(const DrawRange& Range)
{
	SetTreeConstants();
	RCache.set_Geometry(rm_geom);
	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, vBase, 0, Range.VertexCount,
		Range.FirstIndex, Range.PrimitiveCount);
	RCache.stat.r.s_flora.add(Range.VertexCount);
}

#if defined(USE_DX11) && RENDER == R_R4
void FTreeVisual::UploadInstances(FTreeVisual* const* Trees, u32 Count)
{
	if (Count == 0)
	{
		return;
	}

	constexpr u32 RowsPerTree = 6;
	struct Instance
	{
		Fvector4 Rows[RowsPerTree];
	};
	static_assert(sizeof(Instance) == 96);
	CHECK_OR_EXIT(Count <= u32(-1) / sizeof(Instance), "Tree instance buffer size exceeds the RHI limit");
	xr_vector<Instance> Data(Count);
	for (u32 Index = 0; Index < Count; ++Index)
	{
		const auto& Tree = *Trees[Index];
		const auto& Matrix = Tree.xform;
		auto& Rows = Data[Index].Rows;
		Rows[0].set(Matrix._11, Matrix._21, Matrix._31, Matrix._41);
		Rows[1].set(Matrix._12, Matrix._22, Matrix._32, Matrix._42);
		Rows[2].set(Matrix._13, Matrix._23, Matrix._33, Matrix._43);
		Rows[3].set(Tree.c_scale.rgb.x, Tree.c_scale.rgb.y, Tree.c_scale.rgb.z, Tree.c_scale.hemi);
		Rows[4].set(Tree.c_bias.rgb.x, Tree.c_bias.rgb.y, Tree.c_bias.rgb.z, Tree.c_bias.hemi);
		Rows[5].set(Tree.c_scale.sun, Tree.c_bias.sun, 0.f, 0.f);
	}

	const RHIBufferDesc Description{u32(Count * sizeof(Instance)), ERHI_USAGE::USAGE_IMMUTABLE, ERHI_BUFFER_TYPE::TYPED_SHADER_RESOURCE};
	const RHIBufferSubresource Initial{Data.data()};
	xr_unique_ptr<IRHIBuffer> Buffer(GRHI->CreateBuffer(Description, &Initial));

	RHIShaderResourceViewDesc ViewDescription;
	ViewDescription.Format = ERHI_FORMAT::R32G32B32A32_FLOAT;
	ViewDescription.ElementWidth = Count * RowsPerTree;
	// Own the wrapper independently of native references held by the device context.
	xr_shared_ptr<IRHIShaderResourceView> View(GRHI->CreateShaderResourceView(Buffer.get(), &ViewDescription),
		[](IRHIShaderResourceView* Resource) { xr_delete(Resource); });
	CHECK_OR_EXIT(View && View->GetRawSRV(), "Could not create the tree instance buffer");
	for (u32 Index = 0; Index < Count; ++Index)
	{
		Trees[Index]->InstanceData = View;
		Trees[Index]->InstanceIndex = Index;
	}
}

int FTreeVisual::GetInstanceSlot(R_constant_table* Constants)
{
	const char* Name = "TreeInstances";
	const auto Binding = Constants ? Constants->get(Name) : RCache.get_c(Name);
	if (Binding && Binding->type == RC_dx10texture && Binding->samp.index >= CTexture::rstVertex &&
		Binding->samp.index < CTexture::rstVertex + CBackend::mtMaxVertexShaderTextures)
	{
		return Binding->samp.index - CTexture::rstVertex;
	}
	return -1;
}

void FTreeVisual::BindInstances(u32 Slot)
{
	VERIFY(InstanceData && InstanceDeclaration);
	SetTreeConstants();
	RCache.set_c("TreeInstanceScale", ps_r__Tree_SBC * 1.3333f);

	GRHI->ShaderResourceCache->SetVSResource(Slot, InstanceData.get());
	RCache.set_Geometry(rm_geom);
	RCache.set_Format(InstanceDeclaration._get());
}

void FTreeVisual::DrawInstances(const DrawRange& Range, u32 Count, u32 Offset)
{
	constexpr u32 Stride = sizeof(u32);
	RCache.Vertex.Buffer()->SetVertexBuffer(1, Stride, Offset * Stride);
	RCache.RenderInstancedIndexed(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, vBase, 0, Range.VertexCount,
		Range.FirstIndex, Range.PrimitiveCount, Count, 0);
	RCache.stat.verts += Range.VertexCount * (Count - 1);
	RCache.stat.polys += Range.PrimitiveCount * (Count - 1);
	RCache.stat.r.s_flora.add(Range.VertexCount * Count);
}

void FTreeVisual::RenderPreparedInstances(const DrawRange& Range, u32 Slot, u32 Count, u32 Offset)
{
	if (Range.PrimitiveCount == 0)
	{
		return;
	}
	BindInstances(Slot);
	DrawInstances(Range, Count, Offset);
	GRHI->ShaderResourceCache->SetVSResource(Slot, nullptr);
}

void FTreeVisual::RenderInstances(FTreeVisual* const* Trees, u32 Count, const DrawRange& Range, u32 Slot)
{
	if (Range.PrimitiveCount == 0)
	{
		return;
	}
	BindInstances(Slot);

	constexpr u32 Stride = sizeof(u32);
	const u32 Capacity = RCache.Vertex.GetSize() / Stride;
	VERIFY(Capacity > 0);
	for (u32 Start = 0; Start < Count;)
	{
		const u32 Batch = std::min(Count - Start, Capacity);
		u32 Offset;
		auto* Data = static_cast<u32*>(RCache.Vertex.Lock(Batch, Stride, Offset));
		for (u32 Index = 0; Index < Batch; ++Index)
		{
			const auto& Tree = *Trees[Start + Index];
			VERIFY(Tree.InstanceData == InstanceData && Tree.rm_geom._get() == rm_geom._get() && Tree.vBase == vBase);
			Data[Index] = Tree.InstanceIndex;
		}
		RCache.Vertex.Unlock(Batch, Stride);
		DrawInstances(Range, Batch, Offset);
		Start += Batch;
	}
	GRHI->ShaderResourceCache->SetVSResource(Slot, nullptr);
}
#endif

