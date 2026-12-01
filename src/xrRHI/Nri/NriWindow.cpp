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
#include "../RHI.h"
#include "NriDevice.h"
#include "NriNative.h"
#include "NriWindow.h"

#include <NRI.h>
#include <Extensions/NRISwapChain.h>

namespace
{
const nri::SwapChainInterface& Api()
{
	static nri::SwapChainInterface Swap = {};

	if (!Swap.CreateSwapChain)
	{
		nri::nriGetInterface(*GRHI->Nri->Device, NRI_INTERFACE(nri::SwapChainInterface), &Swap);
	}

	return Swap;
}
} // namespace

NriWindow::NriWindow(void* Window, u32 Width, u32 Height) : Window(Window)
{
	GRHI->Nri->CoreApi().CreateFence(*GRHI->Nri->Device, { nri::SWAPCHAIN_SEMAPHORE }, Fence);
	Make(Width, Height);
}

NriWindow::~NriWindow()
{
	Release();
	GRHI->Nri->CoreApi().DestroyFence(Fence);
}

void NriWindow::Make(u32 Width, u32 Height)
{
	nri::SwapChainDesc Desc = {};
	Desc.window.windows.hwnd = Window;
	Desc.queue = GRHI->Nri->Queue;
	Desc.width = nri::Dim_t(std::max(Width, 1u));
	Desc.height = nri::Dim_t(std::max(Height, 1u));
	Desc.textureNum = 3;
	Desc.format = nri::SwapChainFormat::BT709_G22_8BIT;
	Desc.flags = nri::SwapChainBits::ALLOW_TEARING;
	Desc.queuedFrameNum = 2;

	if (Api().CreateSwapChain(*GRHI->Nri->Device, Desc, Chain) != nri::Result::SUCCESS)
	{
		Chain = nullptr;
		Msg("! The swap chain of a window could not be made: %ux%u", Width, Height);
		return;
	}

	u32 Count = 0;
	nri::Texture* const* Textures = Api().GetSwapChainTextures(*Chain, Count);
	const RHITextureDesc Back8(Desc.width, Desc.height, ERHI_FORMAT::R8G8B8A8_UNORM);

	for (u32 Index = 0; Index < Count; ++Index)
	{
		IRHISurface* Surface = new IRHISurface(Back8, new NriTarget(*Textures[Index], Back8, false, ENriUse::Present));
		Targets.push_back(new IRHIRenderTargetView(*Surface, 0, 0));
		Surface->Release();
	}

	Api().AcquireNextTexture(*Chain, *Fence, Back);
}

void NriWindow::Release()
{
	GRHI->Flush();

	for (IRHIRenderTargetView* Target : Targets)
	{
		Target->Release();
	}

	Targets.clear();
	// The views retired just now
	GRHI->Flush();

	if (Chain)
	{
		NriNative::Drain();
		Api().DestroySwapChain(Chain);
		NriNative::Drain();
		Chain = nullptr;
	}
}

void NriWindow::Resize(u32 Width, u32 Height)
{
	Release();
	Make(Width, Height);
}

IRHIRenderTargetView* NriWindow::Target() const
{
	return Chain ? Targets[Back] : nullptr;
}

void NriWindow::Show()
{
	if (!Chain)
	{
		return;
	}

	NriDevice& Owner = *GRHI->Nri;
	nri::CommandBuffer& Commands = Owner.Record();
	Targets[Back]->GetSurface()->Owner->Move(Commands, ENriUse::Present);
	Owner.Give(Commands);
	GRHI->Submit();

	if (Api().QueuePresent(*Chain, *Fence, ++Presented) == nri::Result::SUCCESS)
	{
		Api().AcquireNextTexture(*Chain, *Fence, Back);
	}
}
