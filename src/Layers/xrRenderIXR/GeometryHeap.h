/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#pragma once
#include "RenderAPI.h"
#include "../../Include/xrRender/RHI/RHIEnums.h"
#include <atomic>

struct PackedVertex;
class GfxCmdList;

namespace nri
{
struct Buffer;
struct Descriptor;
} // namespace nri

struct GeometryAlloc
{
	u32 Page;
	u32 VertexBase;
	u32 VertexCount;
	u32 IndexBase;
	u32 IndexCount;
	u32 Ref;
};

class RENDER_API GeometryHeap
{
public:
	static constexpr u32 MaxPages = 5;

	void Destroy();
	void Trim();
	void Reserve(u32 Vertices, u32 Indices);
	GeometryAlloc Alloc(u32 Vertices, u32 Indices);
	GeometryAlloc AllocPositions(const Fvector* Positions, u32 Count, const u16* Indices, u32 IndexCount);
	void Retain(const GeometryAlloc& Block);
	void Free(GeometryAlloc& Block);
	void Upload(const GeometryAlloc& Block, u32 FirstVertex, const PackedVertex* Vertices, u32 Count);
	void UploadIndices(const GeometryAlloc& Block, u32 FirstIndex, const u16* Indices, u32 Count);
	void Flush();
	void Bind(GfxCmdList& Cmd, ERHI_SHADER_TYPE Stage = ERHI_SHADER_TYPE::VS);

	bool HasPending() const { return Pending; }
	u32 PageCount() const { return Opened; }
	// Between flushes both are read by shaders, the indices as such too
	nri::Buffer* Vertices(u32 Page) const { return Pages[Page].Vertices; }
	nri::Buffer* Indices(u32 Page) const { return Pages[Page].Indices; }
	nri::Descriptor* VertexRead(u32 Page) const { return Pages[Page].VertexRead; }

private:
	struct Range
	{
		u32 Offset;
		u32 Size;
	};

	struct HeapPage
	{
		nri::Buffer* Vertices = nullptr;
		nri::Buffer* Indices = nullptr;
		nri::Descriptor* VertexRead = nullptr;
		bool IsWritten[2] = {}; // the vertices, the indices: copied to before, so read since
		u32 VertexCapacity = 0;
		u32 IndexCapacity = 0;
		xr_vector<Range> FreeVertices;
		xr_vector<Range> FreeIndices;
	};

	struct PendingCopy
	{
		nri::Buffer* Buffer;
		u32 Offset;
		u32 Size;
		u32 Data;
	};

	// What the copies of a flush are made from, taken again once the GPU has run the frame that read it
	struct Stage
	{
		nri::Buffer* Buffer;
		u32 Size;
		u64 Fence;
	};

	static bool Take(xr_vector<Range>& Free, u32 Size, u32& Offset);
	static void Give(xr_vector<Range>& Free, u32 Offset, u32 Size);
	u32 OpenPage(u32 Vertices, u32 Indices);
	static void Close(HeapPage& Item);
	nri::Buffer* TakeStage(u32 Size);
	void Queue(nri::Buffer* Buffer, u32 Offset, const void* Data, u32 Size);

	xrCriticalSection Lock;
	HeapPage Pages[MaxPages];
	std::atomic<u32> Opened{ 0 };
	std::atomic<bool> Pending{ false };
	u32 ReservedVertices = 0;
	u32 ReservedIndices = 0;
	xr_vector<u32> Refs;
	xr_vector<u32> FreeRefs;
	xr_vector<PendingCopy> Copies;
	xr_vector<u8> Arena;
	xr_vector<Stage> Stages;
};
