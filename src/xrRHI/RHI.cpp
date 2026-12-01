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
#include "RHI.h"

#include "RHI.h"
#include "Nri/NriDevice.h"
#include "Nri/NriNative.h"

#include <NRI.h>

RHI_API u32 g_graphicsAPI = ERHI_API_LAYER::D3D11;
RHI_API u32 psCurrentVidMode[2] = { 1024,768 };
RHI_API int psFrameQueue = 2;
RHI_API int psSubmitThread = 0;
RHI_API Flags32 psDeviceFlags = { rsDetails | mtPhysics | mtSound | mtNetwork | rsDrawStatic | rsDrawDynamic | rsDeviceActive | mtParticles
#if defined(IXR_APPLE_SERIES)
    // The first launch has no user.ltx yet, and the interface only behaves in fullscreen
    // on macOS, so start there instead of a window.
    | rsFullscreen
#endif
};
RHI_API Ivector2 HalfTarget = { 0, 0 };
RHI_API Ivector2 AllocHalfTarget = { 0, 0 };
RHI_API float psViewScale = 1.0f;
RHI_API CRHI* GRHI = nullptr;

namespace
{
constexpr u32 BackBufferCount = 3;

template <class T>
void ReleaseRef(T*& Item)
{
	if (Item)
	{
		Item->Release();
		Item = nullptr;
	}
}
} // namespace

CRHI::~CRHI()
{
	if (Nri)
	{
		ReleaseOutputs();
		Flush();
		ReleaseBackBuffers();
		Nri->DestroySwapChain();
		NriNative::Drain();
		NriNative::Destroy();
		xr_delete(Nri);
	}
}

void CRHI::CreateDevice(ERHI_API_LAYER Api)
{
	APILevel = Api;
	Nri = new NriDevice(Api);

	if (!Nri->HasBaseFeatures())
	{
		Msg("! The video card lacks what the D3D12 renderer requires (bindless resources): using D3D11");
		xr_delete(Nri);
		g_graphicsAPI = APILevel = ERHI_API_LAYER::D3D11;
		Nri = new NriDevice(APILevel);
	}

	NriNative::Create();
#ifdef IXR_WINDOWS
	MakeSwapChain(SDL_GetPointerProperty(SDL_GetWindowProperties(g_AppInfo.Window), SDL_PROP_WINDOW_WIN32_HWND_POINTER, nullptr));
#endif
	CreateOutputs();
}

void CRHI::MakeSwapChain(void* Window)
{
	Nri->CreateSwapChain(Window, SwapChain, BackBufferCount);
	const RHITextureDesc Desc(SwapChain.Width, SwapChain.Height, ERHI_FORMAT::R8G8B8A8_UNORM);

	for (u32 Index = 0; Index < Nri->SwapChainTextures(); ++Index)
	{
		IRHISurface* Surface = new IRHISurface(Desc, new NriTarget(Nri->SwapChainTexture(Index), Desc, false, ENriUse::Present));
		BackBuffers.push_back(new IRHIRenderTargetView(*Surface, 0, 0));
		Surface->Release();
	}

	SwapChainRTV = BackBuffers[Nri->AcquireTexture()];
}

void CRHI::ReleaseBackBuffers()
{
	for (IRHIRenderTargetView* Target : BackBuffers)
	{
		Target->Release();
	}

	BackBuffers.clear();
	SwapChainRTV = nullptr;
	// Their views were retired
	Flush();
}

void CRHI::CreateOutputs()
{
	// Not B8G8R8X8: NRI has no such format, and the gamma pass writes this target through it
	RHITextureDesc Desc(psCurrentVidMode[0], psCurrentVidMode[1], ERHI_FORMAT::B8G8R8A8_UNORM);
	Desc.BindFlags = ERHI_BIND_FLAG(ERHI_BIND_FLAG::RENDER_TARGET | ERHI_BIND_FLAG::SHADER_RESOURCE);
	Outputs[0] = CreateRenderTarget(Desc, "Output");
	CHECK_OR_EXIT(Outputs[0], "The graphics device could not create the output.");
	RenderRTV = CreateRenderTargetView(Outputs[0]);

	Desc.Width = u32(Desc.Width * RenderScale);
	Desc.Height = u32(Desc.Height * RenderScale);
	Desc.Width += Desc.Width % 2;
	Desc.Height += Desc.Height % 2;
	HalfTarget.set(int(Desc.Width), int(Desc.Height));
	AllocHalfTarget = HalfTarget;

	Desc.Format = ERHI_FORMAT::R24G8_TYPELESS;
	Desc.BindFlags = ERHI_BIND_FLAG(ERHI_BIND_FLAG::DEPTH_STENCIL | ERHI_BIND_FLAG::SHADER_RESOURCE);
	Outputs[1] = CreateRenderTarget(Desc, "Depth");
	CHECK_OR_EXIT(Outputs[1], "The graphics device could not create the depth.");
	RenderDSV = CreateDepthStencilView(Outputs[1]);
}

void CRHI::ReleaseOutputs()
{
	ReleaseRef(RenderRTV);
	ReleaseRef(RenderDSV);
	ReleaseRef(Outputs[0]);
	ReleaseRef(Outputs[1]);
}

void CRHI::ResizeBuffers(const RHISwapChainDesc& Desc)
{
	ReleaseOutputs();
	ResizeSwapChain(Desc);
	CreateOutputs();
}

void CRHI::ResizeSwapChain(const RHISwapChainDesc& Desc)
{
	if (!Desc.Width || !Desc.Height)
	{
		return;
	}

	SwapChain = Desc;
	Flush();
	ReleaseBackBuffers();
	// The swap chain is made again, and a flip-model one must be gone before its window takes another
	NriNative::Drain();
	MakeSwapChain(nullptr);
}

// A submit or present that failed is told of before the frame records
void CRHI::CheckLoss(bool IsLost)
{
	if (IsLost)
	{
		NriEvents::ReportTrail();
		Nri->ReportLoss(NriNative::LossReason());
		FATAL("The graphics device was lost; the log and gpu_crash_*.txt tell what it was doing");
	}
}

void CRHI::BeginFrame()
{
	// Before the frame samples its input: what the swap chain cannot take yet is not started early
	PROF_EVENT("WaitForPresent");
	Nri->BeginFrame();
	CheckLoss(Nri->IsLost());
	NriEvents::OnFrame();
}

void CRHI::Present()
{
	PROF_EVENT("RHI: Present");
	nri::CommandBuffer& Commands = Nri->Record();
	SwapChainRTV->GetSurface()->Owner->Move(Commands, ENriUse::Present);
	Nri->Give(Commands);
	// The submit thread submits and presents: nothing waits here, and the next frame draws into the back buffer that follows
	CheckLoss(!Nri->EndFrame());
	SwapChainRTV = BackBuffers[Nri->AcquireTexture()];
}

void CRHI::Submit()
{
	xrCriticalSectionGuard Guard(PassLock);
	Nri->Flush();
}

void CRHI::Flush()
{
	PROF_EVENT("RHI: Flush");
	xrCriticalSectionGuard Guard(PassLock);
	Nri->DrainAll();
}

nri::CommandBuffer* CRHI::BeginPass()
{
	PassLock.Enter();

	if (APILevel == ERHI_API_LAYER::D3D12)
	{
		return &Nri->FrameCommands();
	}

	NriNative::BeginPass();
	return nullptr;
}

void CRHI::EndPass()
{
	PassLock.Leave();
}

IRHISurface* CRHI::CreateTexture2D(const RHITextureDesc& Desc, const RHISubResource& Data)
{
	IRHISurface* Surface = CreateRenderTarget(Desc);

	if (Surface && Data.Data && !Surface->Write(Data.Data, Data.RowPitch ? Data.RowPitch : Data.DataSize))
	{
		ReleaseRef(Surface);
	}

	return Surface;
}

IRHISurface* CRHI::CreateRenderTarget(const RHITextureDesc& Desc, const char* Name)
{
	NriTarget* Target = NriTarget::Create(Desc, Name);
	return Target ? new IRHISurface(Desc, Target) : nullptr;
}

IRHIRenderTargetView* CRHI::CreateRenderTargetView(IRHISurface* Surface, const RHIRenderTargetViewDesc& Desc)
{
	return Surface ? new IRHIRenderTargetView(*Surface, Desc.MipSlice, Desc.FirstArraySlice) : nullptr;
}

IRHIDepthStencilView* CRHI::CreateDepthStencilView(IRHISurface* Surface, const RHIDepthStencilViewDesc& Desc)
{
	return Surface ? new IRHIDepthStencilView(*Surface, Desc.FirstArraySlice) : nullptr;
}

xr_vector<shared_str> CRHI::DisplaySizeArray()
{
	auto IsValidAspectLambda = [](int W, int H, bool Check21x9)
	{
		float Aspect = float(W) / float(H);

		// 4:3
		if (fabs(Aspect - 4.0f / 3.0f) < 0.02f) return true;

		// 5:4
		if (fabs(Aspect - 5.0f / 4.0f) < 0.02f) return true;

		// 16:9
		if (fabs(Aspect - 16.0f / 9.0f) < 0.02f) return true;

		// 16:10
		if (fabs(Aspect - 16.0f / 10.0f) < 0.02f) return true;

		if (Check21x9 && fabs(Aspect - 21.0f / 9.0f) < 0.02f) return true;

		return false;
	};

    xr_vector<shared_str> Result = xr_vector<shared_str>();

    int NumDisplays = 0;
    SDL_DisplayID* Displays = SDL_GetDisplays(&NumDisplays);
    if (!Displays || NumDisplays == 0)
    {
        return Result;
    }

    xr_vector<Ivector2> Modes;

    for (int D = 0; D < NumDisplays; ++D)
    {
        SDL_DisplayID DisplayID = Displays[D];
		const SDL_DisplayMode* DesktopMode = SDL_GetDesktopDisplayMode(DisplayID);

        if (DesktopMode == nullptr)
        {
            continue;
        }

		const float Aspect = float(DesktopMode->w) / float(DesktopMode->h);
		bool bSupports21by9 = fabs(Aspect - 21.0f / 9.0f) < 0.02f;

        if (DesktopMode->w < 1024)
        {
            continue;
        }

        int NumModes = 0;
        SDL_DisplayMode** SdlModes = SDL_GetFullscreenDisplayModes(DisplayID, &NumModes);
        if (SdlModes && NumModes > 0)
        {
            for (int I = 0; I < NumModes; ++I)
            {
                const SDL_DisplayMode* ModePtr = SdlModes[I];

                if (ModePtr->w >= 1024 && ModePtr->w <= DesktopMode->w && ModePtr->h <= DesktopMode->h)
                {
					if (!IsValidAspectLambda(ModePtr->w, ModePtr->h, bSupports21by9))
					{
						continue;
					}

                    Modes.push_back({ ModePtr->w, ModePtr->h });
                }
            }
            SDL_free(SdlModes);
        }

        Modes.push_back({ DesktopMode->w, DesktopMode->h });
    }

    SDL_free(Displays);

    std::sort(Modes.begin(), Modes.end(), [](const Ivector2& A, const Ivector2& B)
    {
        if (A.x == B.x)
        {
            return A.y < B.y;
        }
        return A.x < B.x;
    });

    Modes.erase(std::unique(Modes.begin(), Modes.end(), [](const Ivector2& A, const Ivector2& B)
    {
        return A.x == B.x && A.y == B.y;
    }), Modes.end());

    for (const Ivector2& M : Modes)
    {
        string32 Str;
        xr_sprintf(Str, sizeof(Str), "%dx%d", M.x, M.y);
        Result.push_back(Str);
    }

	std::reverse(Result.begin(), Result.end());

    return Result;
}
