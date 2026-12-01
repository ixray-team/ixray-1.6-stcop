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
#include "ShaderSources.h"

// The engine defines Device as a macro; NRI uses it as a name
#undef Device
#include <NRI.h>
#include "PipelineStore.h"

nri::Pipeline* PipelineStore::Find(const nri::CoreInterface& Api, nri::Device& Device, const nri::GraphicsPipelineDesc& Desc, const void* Vertex, const void* Pixel)
{
	const auto Add = [](u64 Hash, const auto& Value) { return ShaderSources::HashBytes(&Value, sizeof(Value), Hash); };
	u64 Key = ShaderSources::HashBytes(&Vertex, sizeof(Vertex));
	Key = Add(Key, Pixel);
	Key = Add(Key, Desc.pipelineLayout);
	Key = Add(Key, Desc.inputAssembly.topology);
	Key = Add(Key, Desc.rasterization.cullMode);
	Key = Add(Key, Desc.rasterization.frontCounterClockwise);
	Key = Add(Key, Desc.rasterization.shadingRate);
	Key = Add(Key, Desc.outputMerger.depthStencilFormat);
	Key = Add(Key, Desc.outputMerger.depth.compareOp);
	Key = Add(Key, Desc.outputMerger.depth.write);

	for (u32 Index = 0; Index < Desc.outputMerger.colorNum; ++Index)
	{
		const nri::ColorAttachmentDesc& Colour = Desc.outputMerger.colors[Index];
		Key = Add(Key, Colour.format);
		Key = Add(Key, Colour.colorWriteMask);
		Key = Add(Key, Colour.blendEnabled);
		Key = Add(Add(Add(Key, Colour.colorBlend.srcFactor), Colour.colorBlend.dstFactor), Colour.colorBlend.op);
		Key = Add(Add(Add(Key, Colour.alphaBlend.srcFactor), Colour.alphaBlend.dstFactor), Colour.alphaBlend.op);
	}

	if (Desc.multisample)
	{
		Key = Add(Key, Desc.multisample->sampleNum);
		Key = Add(Key, Desc.multisample->alphaToCoverage);
	}

	{
		xrCriticalSectionGuard Lock(Guard);

		if (const auto Found = Pipelines.find(Key); Found != Pipelines.end())
		{
			return Found->second;
		}
	}

	nri::Pipeline* Made = nullptr;

	if (Api.CreateGraphicsPipeline(Device, Desc, Made) != nri::Result::SUCCESS)
	{
		return nullptr;
	}

	xrCriticalSectionGuard Lock(Guard);
	const auto [Item, IsAdded] = Pipelines.emplace(Key, Made);

	if (!IsAdded)
	{
		Spare.push_back(Made);
	}

	return Item->second;
}

void PipelineStore::Release(const nri::CoreInterface& Api)
{
	xrCriticalSectionGuard Lock(Guard);

	for (const auto& [Key, Pipeline] : Pipelines)
	{
		Api.DestroyPipeline(Pipeline);
	}

	for (nri::Pipeline* Pipeline : Spare)
	{
		Api.DestroyPipeline(Pipeline);
	}

	Pipelines.clear();
	Spare.clear();
}
