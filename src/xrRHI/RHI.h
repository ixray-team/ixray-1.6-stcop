// SPDX-License-Identifier: LicenseRef-IXRAY-NonCommercial
// IX-Ray Engine - Render Hardware Interface (RHI)
// (c) 2019-2025 ForserX, ugo_zapad. All rights reserved.
//
// This file is part of the IX-Ray RHI subsystem.
// Redistribution, modification, or commercial use of this code,
// in whole or in part, is prohibited without explicit written
// permission from the authors.
//
// Developed exclusively for the IX-Ray Engine project.

#pragma once
#include "../xrCore/xrCore.h"

#ifdef XR_RHI_EXPORTS
#	define RHI_API __declspec(dllexport)
#else
#	define RHI_API __declspec(dllimport)
#endif

#include "../Include/xrRender/RHI/RHIConstants.h"
#include "../Include/xrRender/RHI/RHIEnums.h"
#include "../Include/xrRender/RHI/RHITypes.h"
#include "../Include/xrRender/RHI/RHIStateTypes.h"
#include "../Include/xrRender/RHI/RHIDeviceFlags.h"
#include "../Include/xrRender/RHI/RHIShaderReflection.h"
#include "RHITextureInterfaces.h"
#include "Nri/NriEvents.h"
#include "Nri/NriImage.h"
#include "Nri/NriPixels.h"
#include "Nri/NriTarget.h"

class NriDevice;

extern RHI_API u32 psCurrentVidMode[2];
extern RHI_API int psFrameQueue;
// r_submit_thread: on D3D12 the frame's submit and present run on the submit thread; read once a frame while it is idle
extern RHI_API int psSubmitThread;
extern RHI_API u32 g_graphicsAPI;
extern RHI_API Flags32 psDeviceFlags;
extern RHI_API Ivector2 HalfTarget;
// The size the scene's depth and the render-size targets were made with. HalfTarget is the part of them the frame
// draws into: the same, or less under r_view_scale
extern RHI_API Ivector2 AllocHalfTarget;
extern RHI_API float psViewScale;

// The graphics device as the engine sees it: its NRI device, the window's back buffers and the frame's output and depth
class RHI_API CRHI final
{
public:
	CRHI() = default;
	~CRHI();

	// D3D11 is taken where the card lacks what D3D12 asks
	void CreateDevice(ERHI_API_LAYER Api);
	bool IsCreated() const { return Nri != nullptr; }

	void BeginFrame();
	void Present();
	// The swap chain as Desc says and the output and the depth at the video mode
	void ResizeBuffers(const RHISwapChainDesc& Desc);
	// Between frames: the swap chain alone, for the window's size, v-sync or queue; no target is made again
	void ResizeSwapChain(const RHISwapChainDesc& Desc);
	// What is recorded goes to the queue; Flush waits until the GPU has run it and destroys what was retired
	void Submit();
	void Flush();

	// The frame's command buffer on D3D12, held for a pass: no other thread takes or submits it until EndPass. Null on
	// D3D11, whose passes replay on its context
	nri::CommandBuffer* BeginPass();
	void EndPass();

	// Null, logged, when the device cannot make it. With Data the one mip of the one layer it has
	[[nodiscard]] IRHISurface* CreateTexture2D(const RHITextureDesc& Desc, const RHISubResource& Data);
	[[nodiscard]] IRHISurface* CreateRenderTarget(const RHITextureDesc& Desc, const char* Name = nullptr);
	[[nodiscard]] IRHIRenderTargetView* CreateRenderTargetView(IRHISurface* Surface, const RHIRenderTargetViewDesc& Desc = {});
	[[nodiscard]] IRHIDepthStencilView* CreateDepthStencilView(IRHISurface* Surface, const RHIDepthStencilViewDesc& Desc = {});

	xr_vector<shared_str> DisplaySizeArray();

	NriDevice* Nri = nullptr;
	ERHI_API_LAYER APILevel = ERHI_API_LAYER::NOT_CREATED;
	// The swap chain as it was made; set before CreateDevice for the first one
	RHISwapChainDesc SwapChain;
	float RenderScale = 1.0f;

	IRHIRenderTargetView* RenderRTV = nullptr;
	IRHIDepthStencilView* RenderDSV = nullptr;
	// The back buffer the frame draws into
	IRHIRenderTargetView* SwapChainRTV = nullptr;

private:
	void MakeSwapChain(void* Window);
	void ReleaseBackBuffers();
	// The output and the depth, made at the video mode whatever size the window's swap chain has
	void CreateOutputs();
	void ReleaseOutputs();
	void CheckLoss(bool IsLost);

	xrCriticalSection PassLock;
	xr_vector<IRHIRenderTargetView*> BackBuffers;
	IRHISurface* Outputs[2] = {};
};

extern RHI_API CRHI* GRHI;
