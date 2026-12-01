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

// What NRI does not wrap of D3D11 and D3D12, and the GPU side of the external profilers
namespace NriNative
{
	void Create();
	void Destroy();

	// D3D11's immediate context, null elsewhere
	RHI_API void* Context();
	// D3D11: NRI sets a graphics pipeline's stage or input layout where it differs from the pipeline before, and after a
	// dispatch from the compute pipeline's nothing, so what an earlier pass left of those is unbound before one
	void BeginPass();
	// D3D11 gives a swap chain up once its context has run dry
	void Drain();
	RHI_API bool HasNoOverwriteViews();
	// The device's removal code; 0 while it is there
	u32 LossReason();
	// The frame's command buffer was opened, or is handed over
	void Open(void* CommandList);
	void Close();
}
