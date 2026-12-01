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

namespace nri
{
struct SwapChain;
struct Fence;
} // namespace nri

class IRHIRenderTargetView;

// A window's own swap chain beside the frame's. The frame's commands draw into its target; Show submits what is recorded
// and presents it
class RHI_API NriWindow
{
public:
	NriWindow(void* Window, u32 Width, u32 Height);
	~NriWindow();

	NriWindow(const NriWindow&) = delete;
	NriWindow& operator=(const NriWindow&) = delete;

	void Resize(u32 Width, u32 Height);
	// Null where the swap chain could not be made
	IRHIRenderTargetView* Target() const;
	void Show();

private:
	void Make(u32 Width, u32 Height);
	void Release();

	void* Window;
	nri::SwapChain* Chain = nullptr;
	nri::Fence* Fence = nullptr;
	xr_vector<IRHIRenderTargetView*> Targets;
	u32 Back = 0;
	u64 Presented = 0;
};
