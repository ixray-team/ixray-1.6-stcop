#include "stdafx.h"
#include "HeightMap.h"

using XRay::Editor::HeightmapUtils::SHeightMap;
using XRay::Editor::HeightmapUtils::SHeightMapRenderData;

bool SHeightMap::LoadRAW(const char* filename)
{
	if (!FS.TryLoad(filename))
	{
		return false;
	}

	IReader* F = FS.r_open(filename);
	LoadSteam(F);
	FS.r_close(F);
	return true;
}

bool SHeightMap::SaveSteam(IWriter* Writer)
{
	if (!Writer || !Data || Width == 0 || Height == 0)
		return false;

	u16* raw_data = (u16*)xr_malloc(Width * Height * sizeof(u16));

	for (u32 i = 0; i < Width * Height; ++i)
	{
		raw_data[i] = (u16)(Data[i] * 65535.f);
	}

	Writer->w(raw_data, Width * Height * sizeof(u16));
	xr_free(raw_data);

	return true;
}

bool SHeightMap::LoadSteam(IReader* Reader)
{
	if (!Reader)
		return false;

	Width = Height = (u32)sqrt(Reader->length() / sizeof(u16));
	const size_t Offset = Width * Height * sizeof(u16);
	if (Width < 2 || Offset != Reader->length())
	{
		return false;
	}

	Data = (float*)xr_malloc(Width * Height * sizeof(float));

	u16* raw_data = (u16*)Reader->pointer();
	for (u32 i = 0; i < Width * Height; ++i)
	{
		Data[i] = float(raw_data[i]) / 65535.f;
	}

	MinH = 1.f;
	MaxH = 0.f;
	for (u32 Index = 0; Index < Width * Height; ++Index)
	{
		if (Data[Index] > 0.f)
		{
			MinH = std::min(MinH, Data[Index]);
			MaxH = std::max(MaxH, Data[Index]);
		}
	}

	return true;
}

void SHeightMap::PrecacheRenderData(CEditableObject& Object)
{
	// Keep faces in mesh space. Moving terrain only changes its world matrix.
	constexpr u32 ChunkSize = SHeightMapRenderData::ChunkSize;
	const u32 Columns = (Width + ChunkSize - 1) / ChunkSize;
	const u32 Rows = (Height + ChunkSize - 1) / ChunkSize;
	RenderData.Chunks.clear();
	RenderData.Chunks.resize(Columns * Rows);
	for (auto& Chunk : RenderData.Chunks)
	{
		Chunk.BBox.invalidate();
	}

	auto* Mesh = Object.Meshes().front();
	const auto* Vertices = Mesh->GetVertices();
	const auto* Faces = Mesh->GetFaces();
	const float Range = std::max(MaxH - MinH, EPS_S);
	for (u32 Index = 0; Index < Mesh->GetFCount(); ++Index)
	{
		const auto& Face = Faces[Index];
		const u32 First = Face.pv[0].pindex;
		auto& Chunk = RenderData.Chunks[(First / Width / ChunkSize) * Columns + (First % Width / ChunkSize)];
		float HeightSum = 0.f;
		for (const auto& Corner : Face.pv)
		{
			Chunk.BBox.modify(Vertices[Corner.pindex]);
			HeightSum += Data[Corner.pindex];
		}

		const float Fraction = std::clamp((HeightSum / 3.f - MinH) / Range, 0.f, 0.9f);
		const u8 Shade = u8(255.f * (0.2f + 0.8f * powf(Fraction, 0.7f)));
		Chunk.Faces.push_back({Index, color_rgba(Shade, Shade, Shade, 255)});
	}
}

void SHeightMap::Draw(CEditableObject& Object, const Fmatrix& Transform) const
{
	if (RenderData.Chunks.empty())
	{
		return;
	}

	auto* Mesh = Object.Meshes().front();
	const auto* Faces = Mesh->GetFaces();
	const auto* Vertices = Mesh->GetVertices();
	RCache.set_xform_world(Transform);
	DU_impl.DD_DrawFace_begin(false);
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
	EDevice->SetShader(EDevice->m_WireShader);

	for (const auto& Chunk : RenderData.Chunks)
	{
		if (Chunk.Faces.empty())
		{
			continue;
		}

		Fbox WorldBox;
		WorldBox.xform(Chunk.BBox, Transform);
		u32 Mask = 0xff;
		if (::Render->ViewBase.testAABB(WorldBox.data(), Mask) == fcvNone)
		{
			continue;
		}

		for (const auto& Face : Chunk.Faces)
		{
			const auto& Corners = Faces[Face.Index].pv;
			DU_impl.DD_DrawFace_push(Vertices[Corners[0].pindex], Vertices[Corners[1].pindex], Vertices[Corners[2].pindex], Face.Color);
		}
	}
	DU_impl.DD_DrawFace_end();
	RCache.set_xform_world(Fidentity);
}
