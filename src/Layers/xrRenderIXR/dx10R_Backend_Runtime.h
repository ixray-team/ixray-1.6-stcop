#pragma once

ICF void GfxCmdList::SetDrawBase(u32 VertexBase, u32 Flags)
{
	const CBDraw& Current = Constants.Read<CBDraw>();
	if (Current.draw_vertex_base != VertexBase || Current.draw_source_base != SourceBase || Current.draw_flags != Flags)
	{
		CBDraw& Draw = Constants.Write<CBDraw>();
		Draw.draw_vertex_base = VertexBase;
		Draw.draw_source_base = SourceBase;
		Draw.draw_flags = Flags;
	}
}

static_assert(u32(EGeomSource::Static) == DRAW_SOURCE_STATIC && u32(EGeomSource::Skinned) == DRAW_SOURCE_SKINNED && u32(EGeomSource::Ring) == DRAW_SOURCE_RING);

ICF void GfxCmdList::SetPulledBase(u32 VertexBase)
{
	SetDrawBase(VertexBase, u32(GeomSource) | (GeomPage << DRAW_PAGE_SHIFT));
}

IC void GfxCmdList::Draw(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 VertexCount, u32 StartVertex)
{
	DrawInstanced(Topology, VertexCount, 1, StartVertex);
}

IC void GfxCmdList::DrawIndexed(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 IndexCount, u32 StartIndex, u32 BaseVertex)
{
	DrawIndexedInstanced(Topology, IndexCount, 1, StartIndex, BaseVertex);
}

IC void GfxCmdList::DrawInstanced(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 VertexCount, u32 InstanceCount, u32 StartVertex)
{
	SetPulledBase(StartVertex);
	DrawPages(Topology, VertexCount, InstanceCount, false, 0);
}

IC void GfxCmdList::DrawIndexedInstanced(ERHI_PRIMITIVE_TOPOLOGY Topology, u32 IndexCount, u32 InstanceCount, u32 StartIndex, u32 BaseVertex)
{
	SetPulledBase(BaseVertex);
	DrawPages(Topology, IndexCount, InstanceCount, true, StartIndex);
}

IC void GfxCmdList::SetGeometry(SGeometry* _geom)
{
	GeomSource = _geom->Source;
	GeomPage = _geom->Page;
	SourceBase = 0;
}

IC float GfxCmdList::GetWidth()
{
	return HalfTarget.x;
}

IC float GfxCmdList::GetHeight()
{
	return HalfTarget.y;
}

IC float GfxCmdList::GetTargetWidth()
{
	return float(RDEVICE.TargetWidth);
}

IC float GfxCmdList::GetTargetHeight()
{
	return float(RDEVICE.TargetHeight);
}

