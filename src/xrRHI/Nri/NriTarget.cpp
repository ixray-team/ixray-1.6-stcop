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
#include "NriTarget.h"
#include "../RHI.h"
#include "NriDevice.h"

#include <NRI.h>
#include <Extensions/NRIHelper.h>

namespace
{
constexpr u32 BarrierBatch = 64;

const nri::CoreInterface& Api()
{
	return GRHI->Nri->CoreApi();
}

constexpr nri::AccessLayoutStage States[u32(ENriUse::Count)] = {
	{},
	{ nri::AccessBits::SHADER_RESOURCE, nri::Layout::SHADER_RESOURCE, nri::StageBits::ALL },
	{ nri::AccessBits::COLOR_ATTACHMENT, nri::Layout::COLOR_ATTACHMENT, nri::StageBits::COLOR_ATTACHMENT },
	{ nri::AccessBits::DEPTH_STENCIL_ATTACHMENT_WRITE, nri::Layout::DEPTH_STENCIL_ATTACHMENT, nri::StageBits::DEPTH_STENCIL_ATTACHMENT },
	{ nri::AccessBits::DEPTH_STENCIL_ATTACHMENT_READ | nri::AccessBits::SHADER_RESOURCE, nri::Layout::DEPTH_STENCIL_READONLY, nri::StageBits::ALL },
	{ nri::AccessBits::SHADER_RESOURCE_STORAGE, nri::Layout::SHADER_RESOURCE_STORAGE, nri::StageBits::COMPUTE_SHADER },
	{ nri::AccessBits::COPY_SOURCE, nri::Layout::COPY_SOURCE, nri::StageBits::COPY },
	{ nri::AccessBits::COPY_DESTINATION, nri::Layout::COPY_DESTINATION, nri::StageBits::COPY },
	{ nri::AccessBits::RESOLVE_SOURCE, nri::Layout::RESOLVE_SOURCE, nri::StageBits::RESOLVE },
	{ nri::AccessBits::RESOLVE_DESTINATION, nri::Layout::RESOLVE_DESTINATION, nri::StageBits::RESOLVE },
	{ nri::AccessBits::NONE, nri::Layout::PRESENT, nri::StageBits::NONE } };

// The typed format of a depth target, whichever of its formats it was asked for by; NRI has no B8G8R8X8
u32 TypedFormat(ERHI_FORMAT Format)
{
	const u32 Dxgi = u32(Format);
	return Dxgi >= 19 && Dxgi <= 22 ? 20u : Dxgi >= 39 && Dxgi <= 40 ? 40u : Dxgi >= 44 && Dxgi <= 47 ? 45u : Dxgi == 53 || Dxgi == 55 ? 55u : Dxgi == 88 ? 87u : Dxgi;
}

struct Batch
{
	nri::CommandBuffer& Commands;
	nri::TextureBarrierDesc Items[BarrierBatch];
	u32 Count = 0;

	void Add(nri::Texture& Texture, ENriUse Before, ENriUse After, u32 Mip, u32 MipCount, u32 Layer, u32 LayerCount)
	{
		// Read after read needs nothing; a write to storage waits for the one before it
		if (Before == After && After != ENriUse::Storage)
		{
			return;
		}

		if (Count == BarrierBatch)
		{
			Flush();
		}

		nri::TextureBarrierDesc& Item = Items[Count++];
		Item = {};
		Item.texture = &Texture;
		Item.before = States[u32(Before)];
		Item.after = States[u32(After)];
		Item.mipOffset = nri::Dim_t(Mip);
		Item.mipNum = nri::Dim_t(MipCount);
		Item.layerOffset = nri::Dim_t(Layer);
		Item.layerNum = nri::Dim_t(LayerCount);
	}

	void Flush()
	{
		if (Count)
		{
			nri::BarrierDesc Desc = {};
			Desc.textures = Items;
			Desc.textureNum = Count;
			Api().CmdBarrier(Commands, Desc);
			Count = 0;
		}
	}
};
} // namespace

NriTarget* NriTarget::Create(const RHITextureDesc& Source, const char* Name)
{
	const u32 Bind = u32(Source.BindFlags);
	const bool IsTarget = (Bind & u32(ERHI_BIND_FLAG::RENDER_TARGET)) != 0;
	const bool IsDepth = (Bind & u32(ERHI_BIND_FLAG::DEPTH_STENCIL)) != 0;
	nri::TextureDesc Desc = {};
	Desc.type = nri::TextureType::TEXTURE_2D;
	Desc.usage = nri::TextureUsageBits::SHADER_RESOURCE;
	Desc.usage |= IsTarget ? nri::TextureUsageBits::COLOR_ATTACHMENT : nri::TextureUsageBits::NONE;
	Desc.usage |= IsDepth ? nri::TextureUsageBits::DEPTH_STENCIL_ATTACHMENT : nri::TextureUsageBits::NONE;
	Desc.usage |= Bind & u32(ERHI_BIND_FLAG::UNORDERED_ACCESS) ? nri::TextureUsageBits::SHADER_RESOURCE_STORAGE : nri::TextureUsageBits::NONE;
	Desc.format = nri::nriConvertDXGIFormatToNRI(TypedFormat(Source.Format));
	Desc.width = nri::Dim_t(Source.Width);
	Desc.height = nri::Dim_t(Source.Height);
	Desc.depth = 1;
	Desc.mipNum = nri::Dim_t(Source.MipLevels);
	Desc.layerNum = nri::Dim_t(Source.ArraySize);
	Desc.sampleNum = nri::Sample_t(Source.SampleDescCount);

	if (IsDepth)
	{
		Desc.optimizedClearValue.depthStencil.depth = 1.0f;
	}
	else if (IsTarget)
	{
		Desc.optimizedClearValue.color.f = { Source.ClearColor[0], Source.ClearColor[1], Source.ClearColor[2], Source.ClearColor[3] };
	}

	nri::Texture* Texture = nullptr;

	if (Desc.format == nri::Format::UNKNOWN || Api().CreateCommittedTexture(*GRHI->Nri->Device, nri::MemoryLocation::DEVICE, IsTarget || IsDepth ? 0.5f : 0.0f, Desc, Texture) != nri::Result::SUCCESS)
	{
		Msg("! target '%s' could not be made: %ux%u, %u layers, %u mips, %u samples, format %u", Name ? Name : "", Source.Width, Source.Height, Source.ArraySize, Source.MipLevels, Source.SampleDescCount, u32(Source.Format));
		return nullptr;
	}

	if (Name)
	{
		Api().SetDebugName(Texture, Name);
	}

	return new NriTarget(*Texture, Source, true, ENriUse::None);
}

NriTarget::NriTarget(nri::Texture& Given, const RHITextureDesc& Desc, bool Owned, ENriUse Use)
	: Texture(Given), Mips(Api().GetTextureDesc(Given).mipNum), Layers(Api().GetTextureDesc(Given).layerNum), IsCube((Desc.MiscFlags & u32(ERHI_RESOURCE_MISC_FLAG::TEXTURECUBE)) != 0),
	IsDepth(nri::nriGetFormatProps(Api().GetTextureDesc(Given).format)->isDepth), IsOwned(Owned), Whole(Use)
{
}

NriTarget::~NriTarget()
{
	if (!GRHI || !GRHI->Nri)
	{
		return;
	}

	for (const Made& Item : Views)
	{
		GRHI->Nri->Retire(Item.View);
	}

	if (IsOwned)
	{
		GRHI->Nri->Retire(&Texture);
	}
}

u32 NriTarget::RowBytes() const
{
	const nri::TextureDesc& Desc = Api().GetTextureDesc(Texture);
	return u32(Desc.width) * nri::nriGetFormatProps(Desc.format)->stride;
}

bool NriTarget::Fill(const void* Pixels, u32 RowPitch)
{
	const nri::TextureDesc& Desc = Api().GetTextureDesc(Texture);
	VERIFY(Mips == 1 && Layers == 1);
	const nri::TextureSubresourceUploadDesc Level = { Pixels, 1, RowPitch ? RowPitch : RowBytes(), (RowPitch ? RowPitch : RowBytes()) * Desc.height };
	const nri::TextureUploadDesc Upload = { &Level, &Texture, States[u32(ENriUse::Read)], nri::PlaneBits::ALL };

	if (!GRHI->Nri->UploadData(&Upload, 1, nullptr, 0))
	{
		return false;
	}

	Parts.clear();
	Whole = ENriUse::Read;
	return true;
}

nri::Descriptor* NriTarget::View(EView Kind, u32 Mip, u32 Layer)
{
	for (const Made& Item : Views)
	{
		if (Item.Kind == Kind && Item.Mip == Mip && Item.Layer == Layer)
		{
			return Item.View;
		}
	}

	nri::TextureViewDesc Desc = {};
	Desc.texture = &Texture;
	Desc.mipOffset = nri::Dim_t(Mip);
	Desc.mipNum = 1;
	Desc.layerOffset = nri::Dim_t(Layer);
	Desc.layerNum = 1;

	switch (Kind)
	{
	case EView::Read:
		Desc.type = IsCube ? (Layers > 6 ? nri::TextureView::TEXTURE_CUBE_ARRAY : nri::TextureView::TEXTURE_CUBE) : Layers > 1 ? nri::TextureView::TEXTURE_ARRAY : nri::TextureView::TEXTURE;
		Desc.mipNum = nri::REMAINING;
		Desc.layerNum = nri::REMAINING;
		Desc.planes = IsDepth ? nri::PlaneBits::DEPTH : nri::PlaneBits::ALL;
		break;
	case EView::Colour:
		Desc.type = nri::TextureView::COLOR_ATTACHMENT;
		break;
	case EView::Depth:
		Desc.type = nri::TextureView::DEPTH_STENCIL_ATTACHMENT;
		break;
	case EView::Storage:
		Desc.type = nri::TextureView::STORAGE_TEXTURE;
		break;
	}

	nri::Descriptor* View = nullptr;
	View = Api().CreateTextureView(Desc, View) == nri::Result::SUCCESS ? View : nullptr;
	Views.push_back({ Kind, Mip, Layer, View });
	return View;
}

void NriTarget::Move(nri::CommandBuffer& Commands, const NriUse* Uses, u32 Count)
{
	Batch Barriers{ Commands };

	for (u32 Index = 0; Index < Count; ++Index)
	{
		NriTarget* Target = Uses[Index].Target;
		const ENriUse Use = Uses[Index].Use;

		if (!Target)
		{
			continue;
		}

		if (Target->Parts.empty())
		{
			Barriers.Add(Target->Texture, Target->Whole, Use, 0, Target->Mips, 0, Target->Layers);
		}

		for (u32 Part = 0; Part < Target->Parts.size(); ++Part)
		{
			Barriers.Add(Target->Texture, Target->Parts[Part], Use, Part % Target->Mips, 1, Part / Target->Mips, 1);
		}

		Target->Parts.clear();
		Target->Whole = Use;
	}

	Barriers.Flush();
}

void NriTarget::Move(nri::CommandBuffer& Commands, ENriUse Use, u32 Mip, u32 MipCount, u32 Layer, u32 LayerCount)
{
	MipCount = std::min(MipCount, Mips - Mip);
	LayerCount = std::min(LayerCount, Layers - Layer);

	if (MipCount == Mips && LayerCount == Layers)
	{
		const NriUse Item = { this, Use };
		Move(Commands, &Item, 1);
		return;
	}

	if (Parts.empty())
	{
		Parts.assign(size_t(Mips) * Layers, Whole);
	}

	Batch Barriers{ Commands };

	for (u32 InLayer = Layer; InLayer < Layer + LayerCount; ++InLayer)
	{
		for (u32 InMip = Mip; InMip < Mip + MipCount; ++InMip)
		{
			ENriUse& Part = Parts[size_t(InLayer) * Mips + InMip];
			Barriers.Add(Texture, Part, Use, InMip, 1, InLayer, 1);
			Part = Use;
		}
	}

	Barriers.Flush();
}
