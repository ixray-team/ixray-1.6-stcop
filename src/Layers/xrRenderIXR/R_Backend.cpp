#include "stdafx.h"
#include "R_Backend.h"
#include "dxRenderDeviceRender.h"
#include "NriPass.h"

// Device dependance
void GfxCmdList::OnDeviceCreate	()
{
	EditorMode			= Device.IsEditorMode();

	Heap = &RImplementation.Geometry;
	Constants.Create();
	SetView(ViewState);
	// invalidate caching
	Invalidate			();
}

void GfxCmdList::OnDeviceDestroy()
{
	RImplementation.Skinning.Destroy();

	Heap->Destroy();
	Heap = nullptr;
}

bool GfxCmdList::PrepareDraw(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 Count, u32 Instances)
{
	if (Count == 0 || Instances == 0 || Topology == ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_FAN)
	{
		return false;
	}

	Stats.Calls++;
	Stats.Polys += RHITopologyUtils::GetPrimitiveCount(Count, Topology) * Instances;

	if (!EditorMode || (CurrentVS && CurrentVS->Input == EVertexInput::Legacy))
	{
		TellDropped();
		return false;
	}

	if (Heap && Heap->HasPending())
	{
		FlushNriRun();
		Heap->Flush();
		Heap->Bind(*this);
	}

	return true;
}

// What the scene's clusters and the dynamic stream do not draw is not drawn by the game
void GfxCmdList::TellDropped()
{
	if (CurrentVS && !CurrentVS->MismatchLogged)
	{
		CurrentVS->MismatchLogged = true;
		Msg("! A draw of vertex shader '%s' is left out: %s", *CurrentVS->cName, EditorMode ? "it expects input-assembler vertices" : "the scene holds no clusters of it");
	}
}

void GfxCmdList::ClearTarget(IRHIRenderTargetView* Target, ERTColor Color)
{
	static const float Colors[][4] = { { 0.0f, 0.0f, 0.0f, 0.0f }, { 0.5f, 0.5f, 0.5f, 0.5f }, { 1.0f, 1.0f, 1.0f, 1.0f } };
	ClearTarget(Target, Colors[u32(Color)]);
}

void GfxCmdList::ClearTarget(IRHIRenderTargetView* Target, const float* Color)
{
	if (Target)
	{
		ClearNri(Target, Color);
	}
}

void GfxCmdList::ClearDepthStencil(IRHIDepthStencilView* View, ERHI_CLEAR_TARGET Flags, float Depth, u8 Stencil)
{
	if (View)
	{
		ClearNri(View, Flags, Depth, Stencil);
	}
}

void GfxCmdList::CopySurface(IRHISurface* Dest, IRHISurface* Source)
{
	CopyNri(Dest, Source);
}

void GfxCmdList::DrawPages(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 Count, u32 InstanceCount, bool IsIndexed, u32 First)
{
	if (PrepareDraw(Topology, Count, InstanceCount))
	{
		RImplementation.NriPasses.DrawDynamic(*this, { nullptr, Topology, Count, InstanceCount, IsIndexed ? Heap->Indices(GeomPage) : nullptr, First });
	}
}
