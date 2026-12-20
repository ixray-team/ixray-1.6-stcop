#pragma once
// Read textured bind-pose triangles for a transient world preview, without spawning a game object.
#include "../xrEngine/Fmesh.h"

namespace ScriptOgfPreview
{
struct Point
{
	float x, y, z, u, v;
};
struct Group
{
	xr_string Texture;
	xr_vector<Point> Points;
};
struct Mesh
{
	xr_vector<Group> Groups;
	size_t Vertices = 0, RepairedUVs = 0;
};

// Add-on meshes are untrusted. IReader only asserts on overruns, so every read is checked against its length first.
inline bool Fits(const IReader& Reader, size_t Offset, size_t Size)
{
	const size_t Length = size_t(Reader.length());
	return Offset <= Length && Size <= Length - Offset;
}

template <class T>
inline bool ReadAt(IReader& Reader, size_t Offset, T& Value)
{
	if (!Fits(Reader, Offset, sizeof(T)))
	{
		return false;
	}
	Reader.seek(intptr_t(Offset));
	Reader.r(&Value, sizeof(T));
	return true;
}

// A view of one uncompressed chunk. find_chunk rejects sizes past the parent; compressed data is not decoded here.
struct Chunk
{
	void* Data = nullptr;
	size_t Size = 0;
	explicit operator bool() const
	{
		return Data != nullptr;
	}
};
inline Chunk FindChunk(IReader& Parent, u32 Id)
{
	bool Compressed = false;
	const intptr_t Size = Parent.find_chunk(Id, &Compressed);
	if (Size <= 0 || Compressed)
	{
		return {};
	}
	return {Parent.pointer(), size_t(Size)};
}

inline bool Read(IReader& Input, Mesh& Output, unsigned Depth = 0)
{
	if (Depth > 16)
	{
		return false;
	}
	ogf_header Header{};
	const Chunk HeaderChunk = FindChunk(Input, OGF_HEADER);
	if (!HeaderChunk || HeaderChunk.Size < sizeof(ogf_header))
	{
		return false;
	}
	IReader HeaderData(HeaderChunk.Data, HeaderChunk.Size);
	if (!ReadAt(HeaderData, 0, Header) || Header.format_version != xrOGF_FormatVersion)
	{
		return false;
	}

	if (const Chunk Children = FindChunk(Input, OGF_CHILDREN))
	{
		IReader List(Children.Data, Children.Size);
		u32 Count = 0;
		while (!List.eof())
		{
			if (List.elapsed() < 8 || ++Count > 1024)
			{
				return false;
			}
			const u32 Id = List.r_u32();
			const u32 Size = List.r_u32();
			if ((Id & CFS_CompressMark) || intptr_t(Size) > List.elapsed())
			{
				return false;
			}
			IReader Child(List.pointer(), Size);
			if (!Read(Child, Output, Depth + 1))
			{
				return false;
			}
			List.advance(Size);
		}
		return Count != 0;
	}

	const Chunk Texture = FindChunk(Input, OGF_TEXTURE);
	const Chunk Vertices = FindChunk(Input, OGF_VERTICES);
	const Chunk Indices = FindChunk(Input, OGF_INDICES);
	const Chunk Swi = FindChunk(Input, OGF_SWIDATA);
	if (!Vertices && !Indices)
	{
		return true;
	}
	if (!Texture || !Vertices || !Indices)
	{
		return false;
	}
	const void* End = std::memchr(Texture.Data, 0, Texture.Size);
	if (!End)
	{
		return false;
	}
	const size_t Length = static_cast<const char*>(End) - static_cast<const char*>(Texture.Data);
	// One stock scope child has an empty Texture. It has no textured surface.
	if (!Length)
	{
		return true;
	}
	if (Length >= 240 || Output.Groups.size() >= 128)
	{
		return false;
	}
	Group Batch;
	Batch.Texture.assign(static_cast<const char*>(Texture.Data), Length);

	IReader VertexData(Vertices.Data, Vertices.Size);
	IReader IndexData(Indices.Data, Indices.Size);
	u32 Kind = 0, VertexCount = 0, IndexCount = 0;
	if (!ReadAt(VertexData, 0, Kind) || !ReadAt(VertexData, 4, VertexCount) || !ReadAt(IndexData, 0, IndexCount))
	{
		return false;
	}
	size_t Stride = 0, Position = 0, Uv = 0;
	// xrEngine/bone.h, pack(2): both current IDs and original FVF aliases.
	switch (Kind)
	{
		case 1:
		case OGF_VERTEXFORMAT_FVF_1L:
			Stride = 60;
			Position = 0;
			Uv = 48;
			break;
		case 2:
		case OGF_VERTEXFORMAT_FVF_2L:
			Stride = 64;
			Position = 4;
			Uv = 56;
			break;
		case 3:
		case OGF_VERTEXFORMAT_FVF_3L:
			Stride = 70;
			Position = 6;
			Uv = 62;
			break;
		case 4:
		case OGF_VERTEXFORMAT_FVF_4L:
			Stride = 76;
			Position = 8;
			Uv = 68;
			break;
		default: return false;
	}
	if (!VertexCount || VertexCount > 1000000 || Vertices.Size != 8 + size_t(VertexCount) * Stride ||
		IndexCount % 3 || Indices.Size != 4 + size_t(IndexCount) * sizeof(u16))
	{
		return false;
	}
	u32 First = 0, Count = IndexCount;
	if (Swi)
	{
		IReader SwiData(Swi.Data, Swi.Size);
		u32 Windows = 0;
		FSlideWindow Window{};
		if (!ReadAt(SwiData, 16, Windows) || !Windows || Swi.Size != 20 + size_t(Windows) * sizeof(FSlideWindow) ||
			!ReadAt(SwiData, 20, Window))
		{
			return false;
		}
		First = Window.offset;
		Count = u32(Window.num_tris) * 3; // Highest-detail sliding window, as in FProgressive.
	}
	if (!Count || Count > 300000 || First > IndexCount || Count > IndexCount - First ||
		Output.Vertices + Count > 1000000)
	{
		return false;
	}
	Batch.Points.reserve(Count);
	for (u32 N = 0; N < Count; ++N)
	{
		u16 Index = 0;
		if (!ReadAt(IndexData, 4 + size_t(First + N) * sizeof(u16), Index) || Index >= VertexCount)
		{
			return false;
		}
		const size_t Offset = 8 + size_t(Index) * Stride;
		Fvector P{};
		Fvector2 UV{};
		if (!ReadAt(VertexData, Offset + Position, P) || !ReadAt(VertexData, Offset + Uv, UV) || !_valid(P) ||
			std::fabs(P.x) >= 10000 || std::fabs(P.y) >= 10000 || std::fabs(P.z) >= 10000)
		{
			return false;
		}
		// A few stock world models contain NaN UVs. Keep their geometry finite
		// in this transient preview without modifying the original OGF.
		if (!std::isfinite(UV.x))
		{
			UV.x = 0;
			++Output.RepairedUVs;
		}
		if (!std::isfinite(UV.y))
		{
			UV.y = 0;
			++Output.RepairedUVs;
		}
		Batch.Points.push_back({P.x, P.y, P.z, UV.x, UV.y});
	}
	Output.Vertices += Count;
	Output.Groups.push_back(std::move(Batch));
	return true;
}
inline bool Load(IReader& File, Mesh& Result)
{
	Result = Mesh{};
	const size_t Size = size_t(File.length());
	if (!Size || Size > 64u * 1024u * 1024u)
	{
		return false;
	}
	File.rewind();
	// Chunk lookups move the cursor, so parse a private view and leave the caller's reader alone.
	IReader Root(File.pointer(), Size);
	Mesh Value;
	if (!Read(Root, Value) || Value.Groups.empty())
	{
		return false;
	}
	Result = std::move(Value);
	return true;
}
} // namespace ScriptOgfPreview
