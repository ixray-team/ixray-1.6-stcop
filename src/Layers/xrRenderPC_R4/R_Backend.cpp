#include "stdafx.h"
#include "R_Backend.h"
#include "dx10FixedConstants.h"
#if defined(IXR_WINDOWS)
#include "../../xrCore/StackTrace/StackTrace.h"
#endif

CBackend RCache;

void CBackend::ReportNullShader()
{
	if (NullShaderLogged)
		return;
	NullShaderLogged = true;
#if defined(IXR_WINDOWS)
	CONTEXT context = {};
	RtlCaptureContext(&context);
	for (const std::string& frame : StackTrace::BuildStackTrace(&context, 24))
		Msg("! Null shader call: %s", frame.c_str());
#else
	Msg("! Null shader call: stack capture is unavailable on this platform");
#endif
}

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
	EditorMode			= Device.IsEditorMode();
	CreateQuadIB		();

	// streams
	Vertex.Create		();
	Index.Create		();
	FixedConstants::Create();
	// invalidate caching
	Invalidate			();
}

void CBackend::OnDeviceDestroy()
{
	FixedConstants::Destroy();
	// streams
	Index.Destroy		();
	Vertex.Destroy		();

	// Quad
	_RELEASE							(QuadIB);
}

void CBackend::set_Vertices(IRHIBuffer* _vb, u32 _vb_stride, u32 _vb_offset)
{
	if ((vb != _vb) || (vb_stride != _vb_stride) || (vb_offset != _vb_offset))
	{
		vb = _vb;
		vb_stride = _vb_stride;
		vb_offset = _vb_offset;

		if (vb)
		{
			vb->SetVertexBuffer(0, _vb_stride, _vb_offset);
		}
		else
		{
			GRHI->ClearVertexBuffer(_vb_stride);
		}
	}
}

void CBackend::set_Indices(IRHIBuffer* _ib, u32 _ib_offset)
{
	if ((ib != _ib) || (ib_offset != _ib_offset))
	{
		ib = _ib;
		ib_offset = _ib_offset;

		if (ib)
		{
			ib->SetIndexBuffer(false, _ib_offset);
		}
		else
		{
			GRHI->ClearIndexBuffer();
		}
	}
}