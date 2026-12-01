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

// The graphics pipelines made of one layout, found by the code of their shaders and their states, and held until the
// layout goes: a setting that comes back finds them. Any thread may ask
class PipelineStore
{
public:
	// Vertex, Pixel: the device's shaders, one a code. Null: the device did not make it
	nri::Pipeline* Find(const nri::CoreInterface& Api, nri::Device& Device, const nri::GraphicsPipelineDesc& Desc, const void* Vertex, const void* Pixel);
	// No frame in flight may draw with them
	void Release(const nri::CoreInterface& Api);

private:
	xrCriticalSection Guard;
	xr_hash_map<u64, nri::Pipeline*> Pipelines;
	// Two threads made one pipeline: the second is held beside it
	xr_vector<nri::Pipeline*> Spare;
};
