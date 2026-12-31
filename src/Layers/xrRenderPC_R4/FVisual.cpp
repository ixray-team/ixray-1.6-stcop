#include "stdafx.h"
#include "WindowLighting.h"
#include "../../xrEngine/Fmesh.h"
#include "FVisual.h"
#include "../../xrEngine/EngineAPI.h"

Fvisual::Fvisual() :
	dxRender_Visual()
{
	m_fast = nullptr;
}

Fvisual::~Fvisual()
{
	xr_delete(m_fast);
}

void Fvisual::Release()
{
	dxRender_Visual::Release();
}

void Fvisual::Load		(const char* N, IReader *data, u32 dwFlags)
{
	PROF_EVENT(__FUNCTION__);
	dxRender_Visual::Load		(N,data,dwFlags);

	xr_vector<RHIInputElementDesc> dcl;
	RHIInputElementDesc*	vFormat	= nullptr;
	size_t FormatSize = 0;
	dwPrimitives				= 0;
	bool				loaded_v=false;

	if (data->find_chunk(OGF_GCONTAINER))
	{
		// verts
		u32 ID				= data->r_u32					();
		const u32 VertexBufferID = ID;
		vBase				= data->r_u32					();
		vCount				= data->r_u32					();

		VERIFY				(nullptr==p_rm_Vertices);

		p_rm_Vertices		= RImplementation.getVB			(ID);
		if (p_rm_Vertices == nullptr)
		{
			dwPrimitives = 0;
			return;
		}
		p_rm_Vertices->AddRef	();

		vFormat				= RImplementation.getVB_Format	(ID, &FormatSize);
		loaded_v			= true;

		// indices
		ID					= data->r_u32				();
		iBase				= data->r_u32				();
		iCount				= data->r_u32				();
		dwPrimitives		= iCount/3;

		VERIFY				(nullptr==p_rm_Indices);
		p_rm_Indices		= RImplementation.getIB		(ID);
		if (p_rm_Vertices == nullptr || p_rm_Indices == nullptr)
		{
			dwPrimitives = 0;
			return;
		}
		p_rm_Indices->AddRef();
		RImplementation.ResolveMeshBufferBases(VertexBufferID, ID, vBase, iBase);
		// check for fast-vertices
		if (LightingModeIsDynamicRender() && data->find_chunk(OGF_FASTPATH))
		{
			destructor<IReader>	geomdef(data->open_chunk(OGF_FASTPATH));
			destructor<IReader>	def(geomdef().open_chunk(OGF_GCONTAINER));

			// we have fast-mesh
			m_fast = new IRender_Mesh();

			// verts
			RHIInputElementDesc* fmt = 0;
			size_t fmtSize = 0;
			ID = def().r_u32();
			const u32 FastVertexBufferID = ID;
			m_fast->vBase = def().r_u32();
			m_fast->vCount = def().r_u32();

			VERIFY(nullptr == m_fast->p_rm_Vertices);
			m_fast->p_rm_Vertices = RImplementation.getVB(ID, true);
			fmt = RImplementation.getVB_Format(ID, &fmtSize, true);

			// indices
			ID = def().r_u32();
			m_fast->iBase = def().r_u32();
			m_fast->iCount = def().r_u32();
			m_fast->dwPrimitives = m_fast->iCount / 3;

			VERIFY(nullptr == m_fast->p_rm_Indices);
			m_fast->p_rm_Indices = RImplementation.getIB(ID, true);
			if (m_fast->p_rm_Vertices == nullptr || m_fast->p_rm_Indices == nullptr || fmt == nullptr)
			{
				xr_delete(m_fast);
			}
			else
			{
				m_fast->p_rm_Vertices->AddRef();
				m_fast->p_rm_Indices->AddRef();
				RImplementation.ResolveMeshBufferBases(FastVertexBufferID, ID, m_fast->vBase, m_fast->iBase, true);
				m_fast->rm_geom.create(fmt, fmtSize, m_fast->p_rm_Vertices, m_fast->p_rm_Indices);
			}
		}
	}

	// read vertices
	if (!loaded_v && (dwFlags & VLOAD_NOVERTICES) == 0)
	{
		if (data->find_chunk(OGF_VCONTAINER)) 
		{
			R_ASSERT2			(0,"pls notify andy about this.");
			u32 ID				= data->r_u32				();
			vBase				= data->r_u32				();
			vCount				= data->r_u32				();
			VERIFY				(nullptr==p_rm_Vertices);
			p_rm_Vertices		= RImplementation.getVB			(ID);
			p_rm_Vertices->AddRef();
			vFormat				= RImplementation.getVB_Format	(ID, &FormatSize);
		} 
		else
		{
			bool FoundedChunk = data->find_chunk(OGF_VERTICES);
			R_ASSERT2(FoundedChunk, "Not found chunk OGF_VERTICES");

			vBase = 0;
			u32 fvf = data->r_u32();
			R_ASSERT(RHIUtils::Shader::CreateInputLayoutFromFVF(fvf, dcl));
			vFormat = dcl.data();
			FormatSize = dcl.size();

			vCount = data->r_u32();
			u32 vStride = (u32)RHIUtils::Shader::ComputeVertexStride(dcl);

			VERIFY(nullptr == p_rm_Vertices);
			R_ASSERT(RHIUtils::CreateVertexBuffer(&p_rm_Vertices, data->pointer(), vCount * vStride));
		}
	}

	// indices
	if (!loaded_v)
	{
		dwPrimitives = 0;
		if (data->find_chunk(OGF_ICONTAINER)) 
		{
			R_ASSERT2			(0,"pls notify andy about this.");
			u32 ID				= data->r_u32			();
			iBase				= data->r_u32			();
			iCount				= data->r_u32			();
			dwPrimitives		= iCount/3;
			VERIFY				(nullptr==p_rm_Indices);
			p_rm_Indices		= RImplementation.getIB	(ID);
			p_rm_Indices->AddRef	();
		} 
		else
		{
			bool FoundedChunk = data->find_chunk(OGF_INDICES);
			R_ASSERT2(FoundedChunk, "Not found chunk OGF_INDICES");

			iBase				= 0;
			iCount				= data->r_u32();
			dwPrimitives		= iCount/3;

			VERIFY(nullptr == p_rm_Indices);
			R_ASSERT(RHIUtils::CreateIndexBuffer(&p_rm_Indices, data->pointer(), iCount * 2, false, false));
		}
	}

	if (dwFlags&VLOAD_NOVERTICES)	
		return;
	if (vFormat == nullptr || p_rm_Vertices == nullptr || p_rm_Indices == nullptr)
	{
		dwPrimitives = 0;
		return;
	}

	rm_geom.create(vFormat, FormatSize, p_rm_Vertices,p_rm_Indices);
}

static SVS* incompatible_vertex_shader(const ref_shader& sh, u32 element, const ref_geom& geom)
{
	ShaderElement* E = sh ? &*sh->E[element] : nullptr;
	if (!E || !geom || !geom->dcl)
		return nullptr;

	for (const ref_pass& passRef : E->passes)
	{
		const SPass* pass = passRef._get();
		if (pass == nullptr || !pass->vs || !pass->vs->signature)
			continue;
		SVS* vs = pass->vs._get();
		ID3DBlob* signature = vs->signature->signature;
		const xr_vector<RHIInputElementDesc>& dcl = geom->dcl->dx10_dcl_code;
		ID3DInputLayout* layout = nullptr;
		if (FAILED(RDevice->CreateInputLayout((D3D11_INPUT_ELEMENT_DESC*)dcl.data(), (UINT)dcl.size(), signature->GetBufferPointer(), signature->GetBufferSize(), &layout)))
			return vs;
		_RELEASE(layout);
	}
	return nullptr;
}

bool Fvisual::IsShaderCompatible(const ref_shader& candidate) const
{
	for (u32 element : {u32(SE_R2_NORMAL_HQ), u32(SE_R2_NORMAL_LQ), u32(SE_R2_SHADOW)})
	{
		if (incompatible_vertex_shader(candidate, element, rm_geom) != nullptr)
			return false;
	}
	return true;
}

bool Fvisual::fast_usable()
{
	if (m_fast_usable < 0)
		m_fast_usable = incompatible_vertex_shader(shader, SE_R2_SHADOW, m_fast->rm_geom) ? 0 : 1;

	return m_fast_usable != 0;
}

void Fvisual::check_layout()
{
	if (m_layout_checked)
		return;

	m_layout_checked = true;
	for (u32 element : { u32(SE_R2_NORMAL_HQ), u32(SE_R2_NORMAL_LQ), u32(SE_R2_SHADOW) })
	{
		if (SVS* vs = incompatible_vertex_shader(shader, element, rm_geom))
		{
			Msg("! visual [%s] shader [%s] textures [%s] element [%u]: geometry is incompatible with VS [%s]", dbg_name.c_str(), shader->src_shader.c_str(), shader->src_textures.c_str(), element, vs->cName.c_str());
			for (const RHIInputElementDesc& e : rm_geom->dcl->dx10_dcl_code)
				Msg("!   decl %s%u fmt=%u off=%u", e.SemanticName, e.SemanticIndex, (u32)e.Format, e.AlignedByteOffset);
		}
	}
}

void Fvisual::Render(float)
{
	if (dwPrimitives == 0)
		return;
	WindowLighting::ApplyRigid(vis.box, RCache.xforms.m_w);
	if (m_fast && RImplementation.phase == CRender::PHASE_SMAP && fast_usable())
	{
		RCache.set_Geometry(m_fast->rm_geom);
		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, m_fast->vBase, 0, m_fast->vCount, m_fast->iBase, m_fast->dwPrimitives);
		RCache.stat.r.s_static.add(m_fast->vCount);
		return;
	}
	RCache.set_Geometry(rm_geom);
	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, vBase, 0, vCount, iBase, dwPrimitives);
	RCache.stat.r.s_static.add(vCount);
}

#define PCOPY(a)	a = pFrom->a
void Fvisual::Copy(dxRender_Visual* pSrc)
{
	dxRender_Visual::Copy(pSrc);

	Fvisual* pFrom = dynamic_cast<Fvisual*> (pSrc);

	PCOPY(rm_geom);

	PCOPY(p_rm_Vertices); if (p_rm_Vertices) p_rm_Vertices->AddRef();
	PCOPY(vBase);
	PCOPY(vCount);

	PCOPY(p_rm_Indices); if (p_rm_Indices) p_rm_Indices->AddRef();
	PCOPY(iBase);
	PCOPY(iCount);
	PCOPY(dwPrimitives);

	PCOPY(m_fast);
}
