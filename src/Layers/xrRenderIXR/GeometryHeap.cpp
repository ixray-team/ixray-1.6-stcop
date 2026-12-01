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
#include "stdafx.h"
#include "GeometryHeap.h"
#include "PackedVertex.h"

// The engine defines Device as a macro; NRI and NriDevice use it as a name
#undef Device
#include "../../xrRHI/Nri/NriDevice.h"

#include <NRI.h>

namespace
{
	constexpr u32 Stride = sizeof(PackedVertex);
	constexpr u32 IndexStride = sizeof(u16);
	constexpr u32 MaxBytes = 512u << 20;
	constexpr u32 MaxVertices = MaxBytes / Stride;
	constexpr u32 MaxIndices = MaxBytes / IndexStride;
	constexpr u32 DefaultVertices = (32u << 20) / Stride;
	constexpr u32 DefaultIndices = 6 * DefaultVertices;
	constexpr u32 ArenaKeep = 4u << 20;
	constexpr u32 StageStep = 1u << 20;
	constexpr u32 VertexSlot = ShaderBindings::Texture("g_Vertices0");
	static_assert(ShaderBindings::Texture("g_Vertices4") + GeometryHeap::MaxPages - 1 == VertexSlot);
}

bool GeometryHeap::Take(xr_vector<Range>& Free, u32 Size, u32& Offset)
{
	const auto It = std::find_if(Free.begin(), Free.end(), [Size](const Range& Item) { return Item.Size >= Size; });
	if (It == Free.end())
	{
		Offset = 0;
		return !Size;
	}
	Offset = It->Offset;
	It->Offset += Size;
	It->Size -= Size;
	if (!It->Size)
	{
		Free.erase(It);
	}
	return true;
}

void GeometryHeap::Give(xr_vector<Range>& Free, u32 Offset, u32 Size)
{
	if (!Size)
	{
		return;
	}
	auto It = std::lower_bound(Free.begin(), Free.end(), Offset, [](const Range& Item, u32 Value) { return Item.Offset < Value; });
	if (It != Free.begin() && std::prev(It)->Offset + std::prev(It)->Size == Offset)
	{
		--It;
		It->Size += Size;
	}
	else
	{
		It = Free.insert(It, { Offset, Size });
	}
	const auto Next = std::next(It);
	if (Next != Free.end() && It->Offset + It->Size == Next->Offset)
	{
		It->Size += Next->Size;
		Free.erase(Next);
	}
}

void GeometryHeap::Destroy()
{
	xrCriticalSectionGuard Guard(Lock);
	for (u32 Page = 0; Page < Opened; ++Page)
	{
		Close(Pages[Page]);
	}
	for (const Stage& Item : Stages)
	{
		if (GRHI->Nri)
		{
			GRHI->Nri->Retire(Item.Buffer);
		}
	}
	Stages = {};
	Opened = 0;
	Pending = false;
	ReservedVertices = ReservedIndices = 0;
	Copies = {};
	Arena = {};
}

void GeometryHeap::Close(HeapPage& Item)
{

	if (GRHI->Nri)
	{
		GRHI->Nri->Retire(Item.VertexRead);
		GRHI->Nri->Retire(Item.Vertices);
		GRHI->Nri->Retire(Item.Indices);
	}

	Item = {};
}

void GeometryHeap::Trim()
{
	xrCriticalSectionGuard Guard(Lock);
	for (u32 Page = 0; Page < Opened; ++Page)
	{
		HeapPage& Item = Pages[Page];
		const bool Empty = Item.FreeVertices.size() == 1 && Item.FreeVertices[0].Size == Item.VertexCapacity && Item.FreeIndices.size() == 1 && Item.FreeIndices[0].Size == Item.IndexCapacity;
		if (!Item.Vertices || !Empty)
		{
			continue;
		}
		std::erase_if(Copies, [&Item](const PendingCopy& Copy) { return Copy.Buffer == Item.Vertices || Copy.Buffer == Item.Indices; });
		Close(Item);
	}
	u32 Count = Opened;
	while (Count && !Pages[Count - 1].Vertices)
	{
		--Count;
	}
	Opened = Count;
	Pending = !Copies.empty();
}

void GeometryHeap::Reserve(u32 Vertices, u32 Indices)
{
	xrCriticalSectionGuard Guard(Lock);
	ReservedVertices = Vertices;
	ReservedIndices = Indices;
}

u32 GeometryHeap::OpenPage(u32 Vertices, u32 Indices)
{
	u32 Page = 0;
	while (Page < Opened && Pages[Page].Vertices)
	{
		++Page;
	}
	if (Page == MaxPages)
	{
		FATAL(make_string<const char*>("GeometryHeap: all %u pages are full, %u vertices and %u indices do not fit", MaxPages, Vertices, Indices));
	}
	HeapPage& Item = Pages[Page];
	const u32 Scale = 1u << Page;
	Item.VertexCapacity = std::min(std::max(Vertices, ReservedVertices ? ReservedVertices : DefaultVertices * Scale), MaxVertices);
	Item.IndexCapacity = std::min(std::max(Indices, ReservedIndices ? ReservedIndices : DefaultIndices * Scale), MaxIndices);
	ReservedVertices = ReservedIndices = 0;

	const nri::CoreInterface& Api = GRHI->Nri->CoreApi();
	nri::BufferDesc Desc = {};
	Desc.size = u64(Item.VertexCapacity) * Stride;
	Desc.structureStride = Stride;
	Desc.usage = nri::BufferUsageBits::SHADER_RESOURCE;
	const bool HasVertices = Api.CreateCommittedBuffer(*GRHI->Nri->Device, nri::MemoryLocation::DEVICE, 0.0f, Desc, Item.Vertices) == nri::Result::SUCCESS;
	Desc.size = u64(Item.IndexCapacity) * IndexStride;
	Desc.structureStride = 0;
	Desc.usage = nri::BufferUsageBits::SHADER_RESOURCE | nri::BufferUsageBits::INDEX;
	if (!HasVertices || Api.CreateCommittedBuffer(*GRHI->Nri->Device, nri::MemoryLocation::DEVICE, 0.0f, Desc, Item.Indices) != nri::Result::SUCCESS)
	{
		FATAL(make_string<const char*>("GeometryHeap: cannot create a page of %u vertices and %u indices", Item.VertexCapacity, Item.IndexCapacity));
	}
	Api.SetDebugName(Item.Vertices, "Geometry page vertices");
	Api.SetDebugName(Item.Indices, "Geometry page indices");
	nri::BufferViewDesc Read = {};
	Read.buffer = Item.Vertices;
	Read.type = nri::BufferView::STRUCTURED_BUFFER;
	Read.structureStride = Stride;
	Api.CreateBufferView(Read, Item.VertexRead);

	Item.FreeVertices = { { 0, Item.VertexCapacity } };
	Item.FreeIndices = { { 0, Item.IndexCapacity } };
	Msg("* Geometry page %u: %u vertices, %u indices", Page, Item.VertexCapacity, Item.IndexCapacity);
	if (Page == Opened)
	{
		++Opened;
	}
	return Page;
}

GeometryAlloc GeometryHeap::Alloc(u32 Vertices, u32 Indices)
{
	if (Vertices > MaxVertices || Indices > MaxIndices)
	{
		FATAL(make_string<const char*>("GeometryHeap: %u vertices and %u indices exceed a page (%u vertices, %u indices)", Vertices, Indices, MaxVertices, MaxIndices));
	}
	const u32 IndexSpan = (Indices + 1) & ~1u;
	GeometryAlloc Result = { 0, 0, Vertices, 0, Indices };
	xrCriticalSectionGuard Guard(Lock);
	for (; Result.Page < Opened; ++Result.Page)
	{
		HeapPage& Item = Pages[Result.Page];
		if (Item.Vertices && Take(Item.FreeVertices, Vertices, Result.VertexBase))
		{
			if (Take(Item.FreeIndices, IndexSpan, Result.IndexBase))
			{
				break;
			}
			Give(Item.FreeVertices, Result.VertexBase, Vertices);
		}
	}
	if (Result.Page == Opened)
	{
		Result.Page = OpenPage(Vertices, IndexSpan);
		Take(Pages[Result.Page].FreeVertices, Vertices, Result.VertexBase);
		Take(Pages[Result.Page].FreeIndices, IndexSpan, Result.IndexBase);
	}
	ReservedVertices -= std::min(ReservedVertices, Vertices);
	ReservedIndices -= std::min(ReservedIndices, IndexSpan);
	if (FreeRefs.empty())
	{
		Refs.resize(std::max<size_t>(Refs.size(), 1));
		FreeRefs.push_back(u32(Refs.size()));
		Refs.push_back(0);
	}
	Result.Ref = FreeRefs.back();
	FreeRefs.pop_back();
	Refs[Result.Ref] = 1;
	return Result;
}

GeometryAlloc GeometryHeap::AllocPositions(const Fvector* Positions, u32 Count, const u16* Indices, u32 IndexCount)
{
	xr_vector<PackedVertex> Vertices(Count, PackedVertex{});
	for (u32 Index = 0; Index < Count; ++Index)
	{
		Vertices[Index].P = Positions[Index];
	}
	const GeometryAlloc Block = Alloc(Count, IndexCount);
	Upload(Block, 0, Vertices.data(), Count);
	UploadIndices(Block, 0, Indices, IndexCount);
	return Block;
}

void GeometryHeap::Retain(const GeometryAlloc& Block)
{
	if (Block.Ref)
	{
		xrCriticalSectionGuard Guard(Lock);
		VERIFY(Block.Ref < Refs.size() && Refs[Block.Ref]);
		++Refs[Block.Ref];
	}
}

void GeometryHeap::Free(GeometryAlloc& Block)
{
	if (!Block.Ref)
	{
		return;
	}
	xrCriticalSectionGuard Guard(Lock);
	VERIFY(Block.Ref < Refs.size() && Refs[Block.Ref]);
	if (--Refs[Block.Ref] == 0)
	{
		FreeRefs.push_back(Block.Ref);
		HeapPage& Item = Pages[Block.Page];
		const u32 IndexSpan = (Block.IndexCount + 1) & ~1u;
		const auto Overlaps = [](const PendingCopy& Copy, nri::Buffer* Buffer, u32 Offset, u32 Size)
		{
			return Size && Copy.Buffer == Buffer && Copy.Offset < Offset + Size && Offset < Copy.Offset + Copy.Size;
		};
		std::erase_if(Copies, [&](const PendingCopy& Copy)
		{
			return Overlaps(Copy, Item.Vertices, Block.VertexBase * Stride, Block.VertexCount * Stride) || Overlaps(Copy, Item.Indices, Block.IndexBase * IndexStride, IndexSpan * IndexStride);
		});
		Give(Item.FreeVertices, Block.VertexBase, Block.VertexCount);
		Give(Item.FreeIndices, Block.IndexBase, IndexSpan);
		Pending = !Copies.empty();
	}
	Block = {};
}

void GeometryHeap::Queue(nri::Buffer* Buffer, u32 Offset, const void* Data, u32 Size)
{
	if (!Size)
	{
		return;
	}
	const u8* Bytes = static_cast<const u8*>(Data);
	xrCriticalSectionGuard Guard(Lock);
	Copies.push_back({ Buffer, Offset, Size, u32(Arena.size()) });
	Arena.insert(Arena.end(), Bytes, Bytes + Size);
	Pending = true;
}

void GeometryHeap::Upload(const GeometryAlloc& Block, u32 FirstVertex, const PackedVertex* Vertices, u32 Count)
{
	VERIFY(FirstVertex + Count <= Block.VertexCount);
	Queue(Pages[Block.Page].Vertices, (Block.VertexBase + FirstVertex) * Stride, Vertices, Count * Stride);
}

void GeometryHeap::UploadIndices(const GeometryAlloc& Block, u32 FirstIndex, const u16* Indices, u32 Count)
{
	VERIFY(FirstIndex + Count <= Block.IndexCount);
	Queue(Pages[Block.Page].Indices, (Block.IndexBase + FirstIndex) * IndexStride, Indices, Count * IndexStride);
}

nri::Buffer* GeometryHeap::TakeStage(u32 Size)
{
	NriDevice& Owner = *GRHI->Nri;
	const u64 Completed = Owner.CompletedFence();
	auto Found = std::find_if(Stages.begin(), Stages.end(), [=](const Stage& Item) { return Item.Fence <= Completed && Item.Size >= Size; });
	if (Found == Stages.end())
	{
		// One that is done and too small makes room
		Found = std::find_if(Stages.begin(), Stages.end(), [=](const Stage& Item) { return Item.Fence <= Completed; });
		if (Found == Stages.end())
		{
			Found = Stages.insert(Stages.end(), Stage{});
		}
		Owner.Retire(Found->Buffer);
		nri::BufferDesc Desc = {};
		Desc.size = Found->Size = (Size + StageStep - 1) / StageStep * StageStep;
		if (Owner.CoreApi().CreateCommittedBuffer(*Owner.Device, nri::MemoryLocation::HOST_UPLOAD, 0.0f, Desc, Found->Buffer) != nri::Result::SUCCESS)
		{
			FATAL(make_string<const char*>("GeometryHeap: cannot create a staging buffer of %u bytes", Size));
		}
	}
	Found->Fence = Owner.FrameFence();
	nri::Buffer* Buffer = Found->Buffer;
	// A load's is not kept
	if (Found->Size > ArenaKeep)
	{
		Owner.Retire(Buffer);
		Stages.erase(Found);
	}
	return Buffer;
}

void GeometryHeap::Flush()
{
	xrCriticalSectionGuard Guard(Lock);
	Pending = false;
	if (Copies.empty())
	{
		return;
	}
	NriDevice& Owner = *GRHI->Nri;
	const nri::CoreInterface& Api = Owner.CoreApi();
	std::stable_sort(Copies.begin(), Copies.end(), [](const PendingCopy& A, const PendingCopy& B) { return A.Buffer != B.Buffer ? A.Buffer < B.Buffer : A.Offset < B.Offset; });
	u32 Total = 0;
	for (const PendingCopy& Copy : Copies)
	{
		Total += Copy.Size;
	}
	nri::Buffer* Staging = TakeStage(Total);
	u8* Bytes = static_cast<u8*>(Api.MapBuffer(*Staging, 0, Total));
	R_ASSERT(Bytes);
	u32 Written = 0;
	for (const PendingCopy& Copy : Copies)
	{
		memcpy(Bytes + Written, Arena.data() + Copy.Data, Copy.Size);
		Written += Copy.Size;
	}
	Api.UnmapBuffer(*Staging);

	nri::BufferBarrierDesc Barriers[MaxPages * 2] = {};
	u32 BarrierCount = 0;
	for (u32 Page = 0; Page < Opened; ++Page)
	{
		HeapPage& Item = Pages[Page];
		nri::Buffer* const Buffers[2] = { Item.Vertices, Item.Indices };
		for (u32 Kind = 0; Kind < 2; ++Kind)
		{
			if (std::none_of(Copies.begin(), Copies.end(), [&](const PendingCopy& Copy) { return Copy.Buffer == Buffers[Kind]; }))
			{
				continue;
			}
			const nri::AccessStage Read = { Kind ? nri::AccessBits::SHADER_RESOURCE | nri::AccessBits::INDEX_BUFFER : nri::AccessBits::SHADER_RESOURCE, nri::StageBits::ALL };
			nri::BufferBarrierDesc& Barrier = Barriers[BarrierCount++];
			Barrier.buffer = Buffers[Kind];
			Barrier.before = Read;
			Barrier.after = { nri::AccessBits::COPY_DESTINATION, nri::StageBits::COPY };
			if (!std::exchange(Item.IsWritten[Kind], true))
			{
				Barrier.before = {};
			}
		}
	}

	nri::CommandBuffer& Commands = Owner.Record();
	nri::BarrierDesc Desc = {};
	Desc.buffers = Barriers;
	Desc.bufferNum = BarrierCount;
	Api.CmdBarrier(Commands, Desc);
	u32 Source = 0;
	for (size_t First = 0, Last = 0; First < Copies.size(); First = Last)
	{
		const PendingCopy& Head = Copies[First];
		u32 End = Head.Offset + Head.Size;
		for (Last = First + 1; Last < Copies.size() && Copies[Last].Buffer == Head.Buffer && Copies[Last].Offset == End; ++Last)
		{
			End += Copies[Last].Size;
		}
		Api.CmdCopyBuffer(Commands, *Head.Buffer, Head.Offset, *Staging, Source, End - Head.Offset);
		Source += End - Head.Offset;
	}
	for (u32 Index = 0; Index < BarrierCount; ++Index)
	{
		const bool IsIndices = std::any_of(Pages, Pages + Opened, [&](const HeapPage& Item) { return Item.Indices == Barriers[Index].buffer; });
		Barriers[Index].before = Barriers[Index].after;
		Barriers[Index].after = { IsIndices ? nri::AccessBits::SHADER_RESOURCE | nri::AccessBits::INDEX_BUFFER : nri::AccessBits::SHADER_RESOURCE, nri::StageBits::ALL };
	}
	Api.CmdBarrier(Commands, Desc);
	Owner.Give(Commands);

	Copies.clear();
	Arena.clear();
	if (Arena.capacity() > ArenaKeep)
	{
		Arena.shrink_to_fit();
	}
}

void GeometryHeap::Bind(GfxCmdList& Cmd, ERHI_SHADER_TYPE Stage)
{
	for (u32 Page = 0, Count = Opened; Page < Count; ++Page)
	{
		if (Pages[Page].VertexRead)
		{
			Cmd.SetResource(Stage, VertexSlot - Page, Pages[Page].VertexRead);
		}
	}
}
