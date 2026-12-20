#pragma once
// Read textured bind-pose Triangles for a transient world preview, without spawning a game object.
#include <algorithm>

#include <cmath>
#include <cstdint>
#include <cstring>
#include <limits>
#include <string>
#include <utility>
#include <vector>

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
struct Bytes
{
	const u8* Data = nullptr;
	size_t Size = 0;
	template <class T>
	bool At(size_t Offset, T& Value) const
	{
		if (Offset > Size || sizeof(T) > Size - Offset)
		{
			return false;
		}
		std::memcpy(&Value, Data + Offset, sizeof(T));
		return true;
	}
};
inline bool Chunks(Bytes Input, xr_vector<std::pair<u32, Bytes>>& Result)
{
	size_t Offset = 0;
	while (Offset < Input.Size)
	{
		u32 id = 0, Count = 0;
		if (!Input.At(Offset, id) || !Input.At(Offset + 4, Count) ||
			(id & 0x80000000) || Count > Input.Size - Offset - 8)
		{
			return false;
		}
		Result.emplace_back(id, Bytes{Input.Data + Offset + 8, Count});
		if (Result.size() > 1024)
		{
			return false;
		}
		Offset += 8 + Count;
	}
	return true;
}
inline bool Read(Bytes Input, Mesh& Output, unsigned Depth = 0)
{
	if (Depth > 16)
	{
		return false;
	}
	xr_vector<std::pair<u32, Bytes>> Parts;
	if (!Chunks(Input, Parts))
	{
		return false;
	}
	auto Find = [&](u32 id)
	{
		Bytes Value;
		for (const auto& p : Parts)
		{
			if (p.first == id)
			{
				Value = p.second;
			}
		}
		return Value;
	};
	const Bytes Header = Find(1), Children = Find(9);
	if (Header.Size < 44 || Header.Data[0] != 4)
	{
		return false;
	}
	if (Children.Data)
	{
		xr_vector<std::pair<u32, Bytes>> Entries;
		if (!Chunks(Children, Entries) || Entries.empty())
		{
			return false;
		}
		for (const auto& p : Entries)
		{
			if (!Read(p.second, Output, Depth + 1))
			{
				return false;
			}
		}
		return true;
	}
	const Bytes Texture = Find(2), Vertices = Find(3), Indices = Find(4), Swi = Find(6);
	if (!Vertices.Data && !Indices.Data)
	{
		return true;
	}
	if (!Texture.Data || !Vertices.Data || !Indices.Data)
	{
		return false;
	}
	const void* End = std::memchr(Texture.Data, 0, Texture.Size);
	if (!End)
	{
		return false;
	}
	const size_t Length = static_cast<const u8*>(End) - Texture.Data;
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
	Batch.Texture.assign(reinterpret_cast<const char*>(Texture.Data), Length);
	u32 Kind = 0, VertexCount = 0, IndexCount = 0;
	if (!Vertices.At(0, Kind) || !Vertices.At(4, VertexCount) || !Indices.At(0, IndexCount))
	{
		return false;
	}
	size_t Stride = 0, Position = 0, Uv = 0;
	// xrEngine/bone.h, pack(2): both current IDs and original FVF aliases.
	switch (Kind)
	{
		case 1:
		case 0x12071980:
			Stride = 60;
			Position = 0;
			Uv = 48;
			break;
		case 2:
		case 2 * 0x12071980:
			Stride = 64;
			Position = 4;
			Uv = 56;
			break;
		case 3:
		case 4 * 0x12071980:
			Stride = 70;
			Position = 6;
			Uv = 62;
			break;
		case 4:
		case 5 * 0x12071980:
			Stride = 76;
			Position = 8;
			Uv = 68;
			break;
		default: return false;
	}
	if (!VertexCount || VertexCount > 1000000 || Vertices.Size != 8 + size_t(VertexCount) * Stride ||
		IndexCount % 3 || Indices.Size != 4 + size_t(IndexCount) * 2)
	{
		return false;
	}
	u32 First = 0, Count = IndexCount;
	if (Swi.Data)
	{
		u32 Windows = 0;
		u16 Triangles = 0;
		if (!Swi.At(16, Windows) || !Windows || Swi.Size != 20 + size_t(Windows) * 8 ||
			!Swi.At(20, First) || !Swi.At(24, Triangles))
		{
			return false;
		}
		Count = u32(Triangles) * 3; // Highest-detail sliding window, as in FProgressive.
	}
	if (!Count || Count > 300000 || First > IndexCount || Count > IndexCount - First ||
		Output.Vertices + Count > 1000000)
	{
		return false;
	}
	Batch.Points.reserve(Count);
	for (u32 n = 0; n < Count; ++n)
	{
		u16 Index = 0;
		if (!Indices.At(4 + size_t(First + n) * 2, Index) || Index >= VertexCount)
		{
			return false;
		}
		const size_t Offset = 8 + size_t(Index) * Stride;
		Point p{};
		if (!Vertices.At(Offset + Position, p.x) || !Vertices.At(Offset + Position + 4, p.y) ||
			!Vertices.At(Offset + Position + 8, p.z) || !Vertices.At(Offset + Uv, p.u) ||
			!Vertices.At(Offset + Uv + 4, p.v) || !std::isfinite(p.x) || !std::isfinite(p.y) ||
			!std::isfinite(p.z) || std::fabs(p.x) >= 10000 || std::fabs(p.y) >= 10000 || std::fabs(p.z) >= 10000)
		{
			return false;
		}
		// A few stock world models contain NaN UVs. Keep their geometry finite
		// in this transient preview without modifying the original OGF.
		if (!std::isfinite(p.u))
		{
			p.u = 0;
			++Output.RepairedUVs;
		}
		if (!std::isfinite(p.v))
		{
			p.v = 0;
			++Output.RepairedUVs;
		}
		Batch.Points.push_back(p);
	}
	Output.Vertices += Count;
	Output.Groups.push_back(std::move(Batch));
	return true;
}
inline bool Load(const void* Data, size_t Size, Mesh& Result)
{
	Result = Mesh{};
	if (!Data || !Size || Size > 64u * 1024u * 1024u)
	{
		return false;
	}
	Mesh Value;
	if (!Read(Bytes{static_cast<const u8*>(Data), Size}, Value) || Value.Groups.empty())
	{
		return false;
	}
	Result = std::move(Value);
	return true;
}
} // namespace ScriptOgfPreview
