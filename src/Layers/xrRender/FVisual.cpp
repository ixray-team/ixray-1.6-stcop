#include "stdafx.h"
#ifdef XRRENDER_R4_EXPORTS
#include "../../xrRHI/D3D11/MemoryStats.h"
#endif
#include "../../xrEngine/Fmesh.h"
#include "FVisual.h"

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
	dxRender_Visual::Load		(N,data,dwFlags);

	xr_vector<RHIInputElementDesc> dcl;
	RHIInputElementDesc*	vFormat	= nullptr;
	size_t FormatSize = 0;
	dwPrimitives				= 0;
	bool				loaded_v=false;

	if (data->find_chunk(OGF_GCONTAINER))
	{
#ifndef _EDITOR
		// verts
		u32 ID				= data->r_u32					();
		vBase				= data->r_u32					();
		vCount				= data->r_u32					();

		VERIFY				(nullptr==p_rm_Vertices);

		p_rm_Vertices		= RImplementation.getVB			(ID);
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
		p_rm_Indices->AddRef();
#endif
#if (RENDER==R_R2) || (RENDER==R_R4)
#if RENDER == R_R4
		// OGF_FASTPATH stores only positions. Alpha-tested shadows need the original mesh and its UVs.
		const auto* Shadow = shader ? shader->E[SE_R2_SHADOW]._get() : nullptr;
		const bool UseFastMesh = Shadow && !Shadow->passes.empty() && std::ranges::all_of(Shadow->passes, [](const ref_pass& Pass)
		{
			return Pass && Pass->vs && Pass->vs->PositionOnly;
		});
#else
		constexpr bool UseFastMesh = true;
#endif
		if (UseFastMesh && data->find_chunk(OGF_FASTPATH))
		{
			destructor<IReader>	geomdef(data->open_chunk(OGF_FASTPATH));
			destructor<IReader>	def(geomdef().open_chunk(OGF_GCONTAINER));

			// we have fast-mesh
			m_fast = new IRender_Mesh();

			// verts
			RHIInputElementDesc* fmt = 0;
			size_t fmtSize = 0;
			ID = def().r_u32();
			m_fast->vBase = def().r_u32();
			m_fast->vCount = def().r_u32();

			VERIFY(nullptr == m_fast->p_rm_Vertices);
			m_fast->p_rm_Vertices = RImplementation.getVB(ID, true);
			m_fast->p_rm_Vertices->AddRef();
			fmt = RImplementation.getVB_Format(ID, &fmtSize, true);

			// indices
			ID = def().r_u32();
			m_fast->iBase = def().r_u32();
			m_fast->iCount = def().r_u32();
			m_fast->dwPrimitives = m_fast->iCount / 3;

			VERIFY(nullptr == m_fast->p_rm_Indices);
			m_fast->p_rm_Indices = RImplementation.getIB(ID, true);
			m_fast->p_rm_Indices->AddRef();

			// geom
			m_fast->rm_geom.create(fmt, fmtSize, m_fast->p_rm_Vertices, m_fast->p_rm_Indices);
		}
#endif // (RENDER==R_R2) || (RENDER==R_R4)
	}

	// read vertices
	if (!loaded_v && (dwFlags & VLOAD_NOVERTICES) == 0)
	{
		if (data->find_chunk(OGF_VCONTAINER)) 
		{
			R_ASSERT2			(0,"pls notify andy about this.");
#ifndef _EDITOR
			u32 ID				= data->r_u32				();
			vBase				= data->r_u32				();
			vCount				= data->r_u32				();
			VERIFY				(nullptr==p_rm_Vertices);
			p_rm_Vertices		= RImplementation.getVB			(ID);
			p_rm_Vertices->AddRef();
			vFormat				= RImplementation.getVB_Format	(ID, &FormatSize);
#endif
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
#ifdef XRRENDER_R4_EXPORTS
			if ((RImplementation.Streamer || g_TextureStreaming) && !(RDevice->GetCreationFlags() & D3D11_CREATE_DEVICE_SINGLETHREADED))
			{
				p_rm_Vertices = D3D11Memory::CreateModelBuffer(ERHI_BUFFER_TYPE::VERTEX, data->pointer(), vCount * vStride);
			}
			else
#endif
			{
				R_ASSERT(RHIUtils::CreateVertexBuffer(&p_rm_Vertices, data->pointer(), vCount * vStride));
			}
		}
	}

	// indices
	if (!loaded_v)
	{
		dwPrimitives = 0;
		if (data->find_chunk(OGF_ICONTAINER)) 
		{
			R_ASSERT2			(0,"pls notify andy about this.");
#ifndef _EDITOR
			u32 ID				= data->r_u32			();
			iBase				= data->r_u32			();
			iCount				= data->r_u32			();
			dwPrimitives		= iCount/3;
			VERIFY				(nullptr==p_rm_Indices);
			p_rm_Indices		= RImplementation.getIB	(ID);
			p_rm_Indices->AddRef	();
#endif
		} 
		else
		{
			bool FoundedChunk = data->find_chunk(OGF_INDICES);
			R_ASSERT2(FoundedChunk, "Not found chunk OGF_INDICES");

			iBase				= 0;
			iCount				= data->r_u32();
			dwPrimitives		= iCount/3;

			VERIFY(nullptr == p_rm_Indices);
#ifdef XRRENDER_R4_EXPORTS
			if ((RImplementation.Streamer || g_TextureStreaming) && !(RDevice->GetCreationFlags() & D3D11_CREATE_DEVICE_SINGLETHREADED))
			{
				p_rm_Indices = D3D11Memory::CreateModelBuffer(ERHI_BUFFER_TYPE::INDEX, data->pointer(), iCount * 2);
			}
			else
#endif
			{
				R_ASSERT(RHIUtils::CreateIndexBuffer(&p_rm_Indices, data->pointer(), iCount * 2, false, false));
			}
		}
	}

	if (dwFlags&VLOAD_NOVERTICES)	
		return;

	rm_geom.create(vFormat, FormatSize, p_rm_Vertices,p_rm_Indices);
}

void Fvisual::Render(float)
{
#if (RENDER==R_R2) || (RENDER==R_R4)
	if (m_fast && RImplementation.phase == CRender::PHASE_SMAP)
	{
		RCache.set_Geometry(m_fast->rm_geom);
		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, m_fast->vBase, 0, m_fast->vCount, m_fast->iBase, m_fast->dwPrimitives);
		RCache.stat.r.s_static.add(m_fast->vCount);
		return;
	}
#endif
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
