#include "stdafx.h"
#include "R_Backend.h"

CBackend RCache;

// Create Quad-IB
void CBackend::CreateQuadIB()
{
	const u32 dwTriCount = 4 * (4096 * 8);
	const u32 dwIdxCount = dwTriCount * 2 * 3;
	static u16 IndexBufferStatic[dwIdxCount];
	u16* Indices = IndexBufferStatic;

	int Cnt = 0;
	int ICnt = 0;
	for (int i = 0; i < dwTriCount; ++i)
	{
		Indices[ICnt++] = u16(Cnt + 0);
		Indices[ICnt++] = u16(Cnt + 1);
		Indices[ICnt++] = u16(Cnt + 2);

		Indices[ICnt++] = u16(Cnt + 3);
		Indices[ICnt++] = u16(Cnt + 2);
		Indices[ICnt++] = u16(Cnt + 1);

		Cnt += 4;
	}

	// Create immutable index buffer with initial data
	R_ASSERT(RHIUtils::CreateIndexBuffer(&QuadIB, IndexBufferStatic, dwIdxCount * 2));
}

// Device dependance
void CBackend::OnDeviceCreate	()
{
	CreateQuadIB		();

	// streams
	Vertex.Create		();
	Index.Create		();

	// invalidate caching
	Invalidate			();
}

void CBackend::ReportNullShader(const std::source_location& Caller, u32 Pass)
{
	const auto Site = std::make_tuple(xr_string_view(Caller.file_name()), Caller.line(), Pass);
	if (std::find(NullShaderSites.begin(), NullShaderSites.end(), Site) != NullShaderSites.end())
	{
		return;
	}

	NullShaderSites.push_back(Site);
	Msg("! [Render] Cannot bind null shader. Caller=%s (%s:%u), pass=%u. Further repeats suppressed for this call site and pass.",
		Caller.function_name(), Caller.file_name(), Caller.line(), Pass);
}

void CBackend::OnDeviceDestroy()
{
	NullShaderSites.clear();
#ifdef USE_DX11
	InputLayoutCache.fill({});
#endif
	// streams
	Index.Destroy		();
	Vertex.Destroy		();

	// Quad
	_RELEASE							(QuadIB);
}

void CBackend::set_Vertices(IRHIBuffer* _vb, u32 _vb_stride)
{
	if ((vb != _vb) || (vb_stride != _vb_stride))
	{
		vb = _vb;
		vb_stride = _vb_stride;

		if (vb)
		{
			vb->SetVertexBuffer(0, _vb_stride, 0);
		}
		else
		{
			GRHI->ClearVertexBuffer(_vb_stride);
		}
	}
}

void CBackend::set_Indices(IRHIBuffer* _ib)
{
	if (ib != _ib)
	{
		ib = _ib;

		if (ib)
		{
			ib->SetIndexBuffer(false, 0);
		}
		else
		{
			GRHI->ClearIndexBuffer();
		}
	}
}