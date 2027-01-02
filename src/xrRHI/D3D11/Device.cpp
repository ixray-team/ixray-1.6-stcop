#include "Device.h"
#include "../RHITopologyUtils.h"

#ifdef IXR_WINDOWS
#	include "../Drivers/AMDGPUTransferee.h"
#	include "DX12PresentBridge.h"
#	include <atomic>
#	include <dxgidebug.h>
#endif

#ifndef _countof
#	define _countof(array) (sizeof(array) / sizeof(array[0]))
#endif

#define DX11Device ((ID3D11Device*)RawDevice)

#ifdef IXR_WINDOWS
namespace
{
	std::atomic<u32> g_RequestedFrameLatency{0};
}

void SetD3D11FrameLatency(u32 Limit)
{
	g_RequestedFrameLatency.store(Limit, std::memory_order_relaxed);
}

bool SetD3D11Fullscreen(bool Enabled)
{
	return static_cast<InternalDevice11*>(GRHI->DevicePtr)->SetFullscreen(Enabled);
}

bool InternalDevice11::SetFullscreen(bool Enabled, IDXGIOutput* Output)
{
	if (!HWSwapchain)
	{
		return false;
	}
	BOOL Fullscreen = FALSE;
	HRESULT Result = HWSwapchain->GetFullscreenState(&Fullscreen, nullptr);
	if (SUCCEEDED(Result) && bool(Fullscreen) != Enabled)
	{
		Result = HWSwapchain->SetFullscreenState(Enabled, Output);
		if (Result == S_OK)
		{
			return Enabled;
		}
	}
	if (Result != S_OK)
	{
		Msg("! Could not %s DXGI fullscreen (0x%08X)", Enabled ? "enter" : "leave", u32(Result));
	}
	return Fullscreen != FALSE;
}

void InternalDevice11::UpdateFrameLatency()
{
	if (!HWSwapchain)
	{
		return;
	}
	const u32 Limit = g_RequestedFrameLatency.load(std::memory_order_relaxed);
	if (Limit == LastFrameLatencyRequest)
	{
		return;
	}
	LastFrameLatencyRequest = Limit;

	Microsoft::WRL::ComPtr<IDXGIDevice1> DxgiDevice;
	HRESULT Result = HWSwapchain->GetDevice(IID_PPV_ARGS(DxgiDevice.GetAddressOf()));
	if (SUCCEEDED(Result) && !DefaultFrameLatency)
	{
		UINT InitialLimit = 0;
		Result = DxgiDevice->GetMaximumFrameLatency(&InitialLimit);
		if (SUCCEEDED(Result))
		{
			DefaultFrameLatency = InitialLimit;
		}
	}
	if (SUCCEEDED(Result))
	{
		// Restore the device's initial limit explicitly when the override is disabled.
		Result = DxgiDevice->SetMaximumFrameLatency(Limit == 0 ? *DefaultFrameLatency : Limit);
	}
	if (FAILED(Result))
	{
		Msg("! Could not set DXGI frame latency to %u (0x%08X)", Limit, u32(Result));
	}
}
#endif

namespace SwapChainSetup
{
	bool QueryTearingSupport()
	{
#ifdef IXR_WINDOWS
		IDXGIFactory1* Factory = nullptr;
		if (FAILED(CreateDXGIFactory1(IID_PPV_ARGS(&Factory))))
		{
			return false;
		}

		BOOL Supported = FALSE;
		IDXGIFactory5* Factory5 = nullptr;
		if (SUCCEEDED(Factory->QueryInterface(IID_PPV_ARGS(&Factory5))))
		{
			if (FAILED(Factory5->CheckFeatureSupport(DXGI_FEATURE_PRESENT_ALLOW_TEARING, &Supported, sizeof(Supported))))
			{
				Supported = FALSE;
			}
			Factory5->Release();
		}

		Factory->Release();
		return Supported == TRUE;
#else
		return false;
#endif
	}

	DXGI_SWAP_CHAIN_DESC MakeDesc(HWND Window, bool FlipModel, UINT Flags)
	{
		DXGI_SWAP_CHAIN_DESC Desc = {};
		Desc.BufferDesc.Width = psCurrentVidMode[0];
		Desc.BufferDesc.Height = psCurrentVidMode[1];
		Desc.BufferDesc.Format = DXGI_FORMAT_B8G8R8A8_UNORM;
		Desc.BufferDesc.RefreshRate.Numerator = 0;
		Desc.BufferDesc.RefreshRate.Denominator = 0;
		Desc.SampleDesc.Count = 1;
		Desc.SampleDesc.Quality = 0;
		Desc.BufferUsage = DXGI_USAGE_RENDER_TARGET_OUTPUT;
		Desc.OutputWindow = Window;
#ifdef IXR_WINDOWS
		// The game window is still hidden. Apply exclusive mode on the first vid_restart.
		Desc.Windowed = TRUE;
#else
		Desc.Windowed = !psDeviceFlags.is(rsFullscreen);
#endif
		Desc.Flags = Flags;

		Desc.BufferCount = FlipModel ? 2 : 1;
		Desc.SwapEffect = FlipModel ? DXGI_SWAP_EFFECT_FLIP_DISCARD : DXGI_SWAP_EFFECT_DISCARD;
		return Desc;
	}
}

class DX11Readback final : public IRHIReadback
{
public:
	ID3D11Texture2D* Staging = nullptr;
	ID3D11DeviceContext* Context = nullptr;

	~DX11Readback() override
	{
		if (Staging)
		{
			Staging->Release();
		}
		if (Context)
		{
			Context->Release();
		}
	}

	ERHIReadbackStatus ReadPixels(xr_vector<u8>& Pixels, bool Wait) override
	{
		D3D11_MAPPED_SUBRESOURCE Mapped = {};
		const HRESULT Result = Context->Map(Staging, 0, D3D11_MAP_READ, Wait ? 0 : D3D11_MAP_FLAG_DO_NOT_WAIT, &Mapped);
		if (Result == DXGI_ERROR_WAS_STILL_DRAWING)
		{
			return ERHIReadbackStatus::Pending;
		}
		if (FAILED(Result))
		{
			return ERHIReadbackStatus::Failed;
		}
		Pixels.resize(size_t(Width) * Height * 4);
		for (u32 Y = 0; Y < Height; ++Y)
		{
			memcpy(Pixels.data() + size_t(Y) * Width * 4, static_cast<const u8*>(Mapped.pData) + size_t(Y) * Mapped.RowPitch, size_t(Width) * 4);
		}
		Context->Unmap(Staging, 0);
		return ERHIReadbackStatus::Ready;
	}
};

xr_unique_ptr<IRHIReadback> InternalDevice11::BeginRenderTargetReadback(IRHIRenderTargetView* Target)
{
	if (!Target)
	{
		return nullptr;
	}
	auto Readback = xr_make_unique<DX11Readback>();
	auto* Source = static_cast<ID3D11Resource*>(Target->GetSurface()->GetRawTexture());
	ID3D11Texture2D* Texture = nullptr;
	if (FAILED(Source->QueryInterface(__uuidof(ID3D11Texture2D), reinterpret_cast<void**>(&Texture))))
	{
		return nullptr;
	}
	D3D11_TEXTURE2D_DESC Description = {};
	Texture->GetDesc(&Description);
	Texture->Release();
	if (Description.SampleDesc.Count != 1 || (Description.Format != DXGI_FORMAT_B8G8R8A8_UNORM && Description.Format != DXGI_FORMAT_B8G8R8X8_UNORM && Description.Format != DXGI_FORMAT_R8G8B8A8_UNORM))
	{
		return nullptr;
	}
	Readback->Width = Description.Width;
	Readback->Height = Description.Height;
	Readback->Format = static_cast<ERHI_FORMAT>(Description.Format);
	Description.Usage = D3D11_USAGE_STAGING;
	Description.BindFlags = 0;
	Description.CPUAccessFlags = D3D11_CPU_ACCESS_READ;
	Description.MiscFlags = 0;
	if (FAILED(DX11Device->CreateTexture2D(&Description, nullptr, &Readback->Staging)))
	{
		return nullptr;
	}
	Readback->Context = HWRenderContext;
	Readback->Context->AddRef();
	HWRenderContext->CopyResource(Readback->Staging, Source);
	return xr_unique_ptr<IRHIReadback>(Readback.release());
}

InternalDevice11::InternalDevice11()
{
	CreateD3D11();

#ifdef IXR_WINDOWS
	if (GRHI->DriverExt->GetAMD())
	{
		CAMDReader* AMDDriver = (CAMDReader*)GRHI->DriverExt;
		VertexCache = AMDDriver->bGPUCoreDetected ? 24 : 32;
	}
	else if (GRHI->DriverExt->GetNV())
	{
		VertexCache = 32; // Дискретка
	}
	else
#endif
	{
		VertexCache = 24; // Intel HD Graphics???
	}
}

InternalDevice11::~InternalDevice11()
{
	DestroyD3D11();
}

IRHITextureFactory* InternalDevice11::GetTextureFactory()
{
	return TextureFactory;
}

void InternalDevice11::SetTextureFactory(IRHITextureFactory* factory)
{
	if (TextureFactory)
	{
		delete TextureFactory;
	}
	TextureFactory = static_cast<DX11TextureFactory*>(factory);
}

bool InternalDevice11::CreateSwapChainTarget()
{
	ID3D11Texture2D* Buffer = nullptr;
#ifdef IXR_WINDOWS
	if (FrameGenBridge && FrameGenBridge->IsActive())
	{
		Buffer = FrameGenBridge->GetDX11Backbuffer();
		if (!Buffer)
		{
			Msg("! Could not get DX12 bridge back buffer");
			return false;
		}
		Buffer->AddRef();
	}
	else
#endif
	{
		const HRESULT BufferResult = HWSwapchain->GetBuffer(0, IID_PPV_ARGS(&Buffer));
		if (FAILED(BufferResult))
		{
			Msg("! Could not get DXGI back buffer (0x%08X)", u32(BufferResult));
			return false;
		}
	}

	auto Surface = xr_make_unique<DX11Surface>(Buffer);
	ID3D11RenderTargetView* View = nullptr;
	const HRESULT ViewResult = DX11Device->CreateRenderTargetView(Buffer, nullptr, &View);
	if (FAILED(ViewResult))
	{
		Msg("! Could not create DXGI back buffer view (0x%08X)", u32(ViewResult));
		return false;
	}

	SwapChainSurface = std::move(Surface);
	SwapChainRTV = new DX11RenderTargetView(View, SwapChainSurface.get());
	return true;
}

void InternalDevice11::ReleaseSwapChainTarget()
{
	if (SwapChainRTV)
	{
		if (GRHI->GetRenderTargetView(0) == SwapChainRTV)
		{
			GRHI->SetRenderTargetView(nullptr, 0);
		}
		HWRenderContext->OMSetRenderTargets(0, nullptr, nullptr);
		SwapChainRTV->Release();
		SwapChainRTV = nullptr;
		SwapChainSurface.reset();
	}
}

bool InternalDevice11::UpdateBuffersD3D11()
{
	HWND hwnd = (HWND)SDL_GetPointerProperty(SDL_GetWindowProperties(g_AppInfo.Window), SDL_PROP_WINDOW_WIN32_HWND_POINTER, nullptr);
	if (!CreateSwapChainTarget())
	{
		return false;
	}

	DXGI_SWAP_CHAIN_DESC sd = {};
	sd.BufferDesc.Width = psCurrentVidMode[0];
	sd.BufferDesc.Height = psCurrentVidMode[1];
	sd.BufferDesc.Format = DXGI_FORMAT_B8G8R8A8_UNORM;
	sd.BufferCount = 1;
	sd.SampleDesc.Count = 1;
	sd.SampleDesc.Quality = 0;
	sd.SwapEffect = DXGI_SWAP_EFFECT_DISCARD;
	sd.OutputWindow = hwnd;
	sd.Windowed = !psDeviceFlags.is(rsFullscreen);

	sd.BufferDesc.RefreshRate.Numerator = 0;
	sd.BufferDesc.RefreshRate.Denominator = 0;

	//	Additional set up
	sd.BufferUsage = DXGI_USAGE_RENDER_TARGET_OUTPUT;

	//	Create Depth/stencil buffer
	ID3D11Texture2D* pDepthStencil = nullptr;
	D3D11_TEXTURE2D_DESC descDepth = {};
	descDepth.Width = sd.BufferDesc.Width;			// TODO: render scale
	descDepth.Height = sd.BufferDesc.Height;		// TODO: render scale
	descDepth.MipLevels = 1;
	descDepth.ArraySize = 1;
	descDepth.SampleDesc.Count = 1;
	descDepth.SampleDesc.Quality = 0;
	descDepth.Usage = D3D11_USAGE_DEFAULT;
	descDepth.CPUAccessFlags = 0;
	descDepth.MiscFlags = 0;

	descDepth.Format = DXGI_FORMAT_B8G8R8X8_UNORM;
	descDepth.BindFlags = D3D11_BIND_SHADER_RESOURCE | D3D11_BIND_RENDER_TARGET;
	HRESULT R = (DX11Device)->CreateTexture2D(&descDepth, nullptr, (ID3D11Texture2D**)&RenderTexture);
	R_CHK(R);

	if (RenderTexture == nullptr)
	{
		return false;
	}

	ID3D11RenderTargetView* RawSRV = nullptr;
	R = DX11Device->CreateRenderTargetView((ID3D11Resource*)RenderTexture, nullptr, &RawSRV);
	R_CHK(R);

	R = DX11Device->CreateShaderResourceView((ID3D11Resource*)RenderTexture, nullptr, (ID3D11ShaderResourceView**)&RenderSRV);
	R_CHK(R);

	descDepth.Width = UINT(sd.BufferDesc.Width * RenderScale);
	descDepth.Height = UINT(sd.BufferDesc.Height * RenderScale);

	descDepth.Width += descDepth.Width % 2;
	descDepth.Height += descDepth.Height % 2;

	HalfTarget.x = descDepth.Width;
	HalfTarget.y = descDepth.Height;

	descDepth.Format = DXGI_FORMAT_D24_UNORM_S8_UINT;
	descDepth.BindFlags = D3D11_BIND_DEPTH_STENCIL;
	R = DX11Device->CreateTexture2D(&descDepth, nullptr, &pDepthStencil);
	R_CHK(R);

	if (pDepthStencil == nullptr)
	{
		return false;
	}

	//	Create Depth/stencil view
	ID3D11DepthStencilView* Dsv = nullptr;
	D3D11_DEPTH_STENCIL_VIEW_DESC depthStencilViewDesc = {};
	depthStencilViewDesc.Format = descDepth.Format;
	depthStencilViewDesc.ViewDimension = D3D11_DSV_DIMENSION_TEXTURE2D;
	depthStencilViewDesc.Texture2D.MipSlice = 0;
	R = DX11Device->CreateDepthStencilView(pDepthStencil, &depthStencilViewDesc, (ID3D11DepthStencilView**)&Dsv);
	R_CHK(R);

	RenderDSV = new DX11DepthStencilView(Dsv, new DX11Surface(pDepthStencil));
	RenderRTV = new DX11RenderTargetView(RawSRV, new DX11Surface(((ID3D11Texture2D*)RenderTexture)));

	pDepthStencil->Release();
	return true;
}

IRHIBuffer* InternalDevice11::CreateBuffer(const RHIBufferDesc& desc, const RHIBufferSubresource* pSubresource)
{
	CD3D11Buffer* pBuffer = new CD3D11Buffer();
	pBuffer->Create(desc, pSubresource);
	return pBuffer;
}

void InternalDevice11::SetDSV(IRHIDepthStencilView* pDepthStencilView)
{
	DepthStencilView = pDepthStencilView;
}

void InternalDevice11::SetRenderTargets(u32 NumViews, IRHIRenderTargetView* const* ppRenderTargetViews, IRHIUnorderedAccessView* const* ppRenderUAViews)
{
	static ID3D11RenderTargetView* s_RTV[RHI_MAX_RENDER_TARGETS];
	static ID3D11UnorderedAccessView* s_UAV[RHI_MAX_RENDER_TARGETS];

	R_ASSERT(NumViews <= RHI_MAX_RENDER_TARGETS);

	for (u32 i = 0; i < NumViews; i++)
	{
		s_RTV[i] = ppRenderTargetViews[i] ? (ID3D11RenderTargetView*)ppRenderTargetViews[i]->GetRawRTV() : nullptr;
		s_UAV[i] = ppRenderUAViews[i] ? (ID3D11UnorderedAccessView*)ppRenderUAViews[i]->GetRaw() : nullptr;
	}

	ID3D11DepthStencilView* dsv = DepthStencilView ? (ID3D11DepthStencilView*)DepthStencilView->GetRawDSV() : nullptr;

	bool hasUAVs = false;
	for (u32 i = 0; i < NumViews; i++)
	{
		if (s_UAV[i] != nullptr)
		{
			hasUAVs = true;
			break;
		}
	}

	UINT numRTVs = 0;

	for (UINT i = 0; i < NumViews; i++)
	{
		if (s_RTV[i] != nullptr)
		{
			numRTVs++;
		}
	}

	if (hasUAVs)
	{
		HWRenderContext->OMSetRenderTargetsAndUnorderedAccessViews
		(
			NumViews, s_RTV, dsv,
			numRTVs, NumViews, s_UAV,

			nullptr
		);
	}
	else
	{
		HWRenderContext->OMSetRenderTargets(NumViews, s_RTV, dsv);
	}
}

#if 0
void CreateRDoc()
{
	if (Core.ParamsData.test(ECoreParams::renderdoc))
	{
		if (HMODULE mod = LoadLibraryA("renderdoc.dll"))
		{
			pRENDERDOC_GetAPI RENDERDOC_GetAPI = (pRENDERDOC_GetAPI)GetProcAddress(mod, "RENDERDOC_GetAPI");

			int ret = RENDERDOC_GetAPI(eRENDERDOC_API_Version_1_5_0, (void**)&Device.pRDocAPI);
			assert(ret == 1);

			int Major, Minor, Path;
			Device.pRDocAPI->GetAPIVersion(&Major, &Minor, &Path);
			Msg("RenderDoc API: %d.%d.%d", Major, Minor, Path);
		}
	}
}
#endif

bool InternalDevice11::CreateD3D11()
{
#if 0
	CreateRDoc();
#endif

	// Set up the presentation parameters
	HWND hwnd = (HWND)SDL_GetPointerProperty(SDL_GetWindowProperties(g_AppInfo.Window), SDL_PROP_WINDOW_WIN32_HWND_POINTER, nullptr);

	TearingSupported = SwapChainSetup::QueryTearingSupport();
	SwapChainFlags = DXGI_SWAP_CHAIN_FLAG_ALLOW_MODE_SWITCH | (TearingSupported ? DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING : 0);
	DXGI_SWAP_CHAIN_DESC sd = SwapChainSetup::MakeDesc(hwnd, true, SwapChainFlags);

	UINT createDeviceFlags = 0;
	bool bHasDebugRender = Core.ParamsData.test(ECoreParams::dxdebug);

#ifdef IXR_WINDOWS
	const bool WantFrameGen = (ps_r4_framegen > 0) || (strstr(Core.Params, "-framegen") != nullptr);
	if (WantFrameGen && !bHasDebugRender)
	{
		const D3D_FEATURE_LEVEL pFeatureLevels[] =
		{
			D3D_FEATURE_LEVEL_11_1,
			D3D_FEATURE_LEVEL_11_0,
			D3D_FEATURE_LEVEL_10_1
		};
		D3D_FEATURE_LEVEL CurLevel = D3D_FEATURE_LEVEL_11_0;
		HRESULT R = D3D11CreateDevice(
			nullptr, D3D_DRIVER_TYPE_HARDWARE, nullptr, createDeviceFlags, pFeatureLevels,
			std::size(pFeatureLevels), D3D11_SDK_VERSION,
			(ID3D11Device**)&RawDevice, &CurLevel, &HWRenderContext);
		if (SUCCEEDED(R))
		{
			FrameGenBridge = new DX12PresentBridge();
			if (FrameGenBridge->Initialize(DX11Device, HWRenderContext, hwnd, psCurrentVidMode[0], psCurrentVidMode[1], TearingSupported))
			{
				FeatureLevel = CurLevel;
				if (FeatureLevel == D3D_FEATURE_LEVEL_11_1)
				{
					R_CHK(HWRenderContext->QueryInterface(__uuidof(ID3DUserDefinedAnnotation), (void**)&g_pAnnotation));
				}
			}
			else
			{
				xr_delete(FrameGenBridge);
				HWRenderContext->Release();
				HWRenderContext = nullptr;
				DX11Device->Release();
				RawDevice = nullptr;
			}
		}
	}

	if (RawDevice == nullptr)
	{
		if (CAMDReader* AMDReader = GRHI->DriverExt->GetAMD(); AMDReader != nullptr && !bHasDebugRender)
		{
			u32 NewFeatureLevel = AMDReader->GetDX11Device((void**)&RawDevice, (void**)&HWRenderContext, (void**)&HWSwapchain, sd);
			if (RawDevice != nullptr)
			{
				FeatureLevel = NewFeatureLevel;
			}
		}
	}
#endif

	if (RawDevice == nullptr)
	{
		if (bHasDebugRender)
		{
			createDeviceFlags |= D3D11_CREATE_DEVICE_DEBUG;
		}

		const D3D_FEATURE_LEVEL pFeatureLevels[] =
		{
			D3D_FEATURE_LEVEL_11_1,
			D3D_FEATURE_LEVEL_11_0,
			D3D_FEATURE_LEVEL_10_1
		};

		D3D_FEATURE_LEVEL CurLevel;

		HRESULT R = D3D11CreateDeviceAndSwapChain
		(
			0, D3D_DRIVER_TYPE_HARDWARE, nullptr, createDeviceFlags, pFeatureLevels,
			std::size(pFeatureLevels), D3D11_SDK_VERSION, &sd, &HWSwapchain,
			(ID3D11Device**)&RawDevice, &CurLevel, &HWRenderContext
		);

		if (FAILED(R))
		{
			// Flip discard needs Windows 10. Fall back to the legacy blt model.
			Msg("! Flip model swap chain failed (hr = 0x%08X), using the legacy swap chain", u32(R));

			TearingSupported = false;
			SwapChainFlags = DXGI_SWAP_CHAIN_FLAG_ALLOW_MODE_SWITCH;
			sd = SwapChainSetup::MakeDesc(hwnd, false, SwapChainFlags);

			R = D3D11CreateDeviceAndSwapChain
			(
				0, D3D_DRIVER_TYPE_HARDWARE, nullptr, createDeviceFlags, pFeatureLevels,
				std::size(pFeatureLevels), D3D11_SDK_VERSION, &sd, &HWSwapchain,
				(ID3D11Device**)&RawDevice, &CurLevel, &HWRenderContext
			);
		}
		if (FAILED(R))
		{
			Msg
			(
				"Failed to initialize graphics hardware.\n"
				"Please try to restart the game.\n"
				"CreateDevice returned 0x%08x", R
			);

			xrLogger::FlushLog();
			return false;
		}

		FeatureLevel = CurLevel;
		if (FeatureLevel == D3D_FEATURE_LEVEL_11_1)
		{
			R_CHK(HWRenderContext->QueryInterface(__uuidof(ID3DUserDefinedAnnotation), (void**)&g_pAnnotation));
		}

		if (bHasDebugRender)
		{
			ID3D11InfoQueue* infoQueue = nullptr;
			if (SUCCEEDED(DX11Device->QueryInterface(__uuidof(ID3D11InfoQueue), (void**)&infoQueue)))
			{
				infoQueue->SetBreakOnSeverity(D3D11_MESSAGE_SEVERITY_ERROR, true);

				D3D11_MESSAGE_SEVERITY Severities[] =
				{
					D3D11_MESSAGE_SEVERITY_INFO
				};

				// Suppress individual messages by their ID
				D3D11_MESSAGE_ID DenyIds[] = {
					D3D11_MESSAGE_ID_DEVICE_DRAW_RENDERTARGETVIEW_NOT_SET,
				};

				D3D11_INFO_QUEUE_FILTER NewFilter = {};
				NewFilter.DenyList.NumSeverities = _countof(Severities);
				NewFilter.DenyList.pSeverityList = Severities;
				NewFilter.DenyList.NumIDs = _countof(DenyIds);
				NewFilter.DenyList.pIDList = DenyIds;


				infoQueue->PushStorageFilter(&NewFilter);
				infoQueue->SetBreakOnSeverity(D3D11_MESSAGE_SEVERITY_WARNING, true);
				infoQueue->SetBreakOnID(D3D11_MESSAGE_ID_DEVICE_DRAW_RENDERTARGETVIEW_NOT_SET, false);
				infoQueue->Release();
			}
		}
	}

	if (!UpdateBuffersD3D11())
	{
		return false;
	}

#ifdef IXR_WINDOWS
	UpdateFrameLatency();
	if (!FrameGenBridge || !FrameGenBridge->IsActive())
	{
		Microsoft::WRL::ComPtr<IDXGIDevice> DxgiDevice;
		Microsoft::WRL::ComPtr<IDXGIAdapter> Adapter;
		DXGI_ADAPTER_DESC AdapterDesc = {};
		if (SUCCEEDED(DX11Device->QueryInterface(IID_PPV_ARGS(DxgiDevice.GetAddressOf()))) &&
			SUCCEEDED(DxgiDevice->GetAdapter(Adapter.GetAddressOf())) &&
			SUCCEEDED(Adapter->GetDesc(&AdapterDesc)))
		{
			LowLatency.InitDX11(DX11Device, AdapterDesc.VendorId);
		}
	}
#endif

	// Initialize texture factory
	if (!TextureFactory)
	{
		TextureFactory = new DX11TextureFactory(DX11Device, HWRenderContext);
	}

	return true;
}

u32 InternalDevice11::ReleaseBuffersD3D11()
{
	u32 DepthReferences = 0;
	DepthStencilView = nullptr;
	if (RenderDSV != nullptr)
	{
		DepthReferences = RenderDSV->Release();
		RenderDSV = nullptr;
	}

	if (RenderSRV != nullptr)
	{
		((ID3D11ShaderResourceView*)RenderSRV)->Release();
		RenderSRV = nullptr;
	}

	if (RenderRTV != nullptr)
	{
		RenderRTV->Release();
		RenderRTV = nullptr;
	}

	ReleaseSwapChainTarget();

	if (RenderTexture != nullptr)
	{
		((ID3D11Texture2D*)RenderTexture)->Release();
		RenderTexture = nullptr;
	}

	return DepthReferences;
}

void InternalDevice11::ResizeBuffers(u32 Width, u32 Height)
{
	currentTopology = static_cast<ERHI_PRIMITIVE_TOPOLOGY>(-1);
	d3dTopology = D3D_PRIMITIVE_TOPOLOGY_UNDEFINED;

	ReleaseBuffersD3D11();

#ifdef IXR_WINDOWS
	if (FrameGenBridge && FrameGenBridge->IsActive())
	{
		State = DisplayState::Windowed;
		FullscreenOutput.Reset();
		NextFullscreenAttempt = 0;
		FrameGenBridge->Resize(Width, Height);
		CHECK_OR_EXIT(UpdateBuffersD3D11(), "Failed to create DX12 bridge buffers after resize.");
		return;
	}

	State = psDeviceFlags.is(rsFullscreen) ? DisplayState::Exclusive : DisplayState::Windowed;
	FullscreenOutput.Reset();
	if (State == DisplayState::Exclusive)
	{
		// The restored window may temporarily overlap another monitor.
		HWSwapchain->GetContainingOutput(FullscreenOutput.GetAddressOf());
	}
	NextFullscreenAttempt = 0;
#endif
	const HRESULT Result = ResizeSwapChain(Width, Height);
	R_CHK(Result);
	CHECK_OR_EXIT(UpdateBuffersD3D11(), "Failed to create DXGI buffers after resize.");
}

HRESULT InternalDevice11::ResizeSwapChain(u32 Width, u32 Height)
{
	SDL_Window* Window = g_AppInfo.Window;
	const bool BorderlessFullscreen = !psDeviceFlags.is(rsFullscreen) && (SDL_GetWindowFlags(Window) & SDL_WINDOW_FULLSCREEN) &&
		!SDL_GetWindowFullscreenMode(Window);
	if (!BorderlessFullscreen)
	{
		DXGI_MODE_DESC Desc = {};
		Desc.Width = Width;
		Desc.Height = Height;
		Desc.Format = DXGI_FORMAT_B8G8R8A8_UNORM;
		const HRESULT Result = HWSwapchain->ResizeTarget(&Desc);
		if (Result != S_OK)
		{
			return Result;
		}
	}

	return HWSwapchain->ResizeBuffers(0, Width, Height, DXGI_FORMAT_UNKNOWN, SwapChainFlags);
}

#ifdef IXR_WINDOWS
void InternalDevice11::UpdateFullscreen()
{
	if (State == DisplayState::Windowed)
	{
		return;
	}

	SDL_Window* Window = g_AppInfo.Window;
	const SDL_WindowFlags Flags = SDL_GetWindowFlags(Window);
	const bool Focused = (Flags & SDL_WINDOW_INPUT_FOCUS) && !(Flags & (SDL_WINDOW_MINIMIZED | SDL_WINDOW_HIDDEN));
	const DisplayState Desired = Focused ? DisplayState::Exclusive : DisplayState::Suspended;
	if (State == Desired || SDL_GetTicks() < NextFullscreenAttempt)
	{
		return;
	}

	// Losing focus must not change the user's fullscreen preference.
	if (SetFullscreen(Focused, Focused ? FullscreenOutput.Get() : nullptr) != Focused)
	{
		if (Focused && FullscreenOutput)
		{
			DXGI_OUTPUT_DESC Desc = {};
			if (FAILED(FullscreenOutput->GetDesc(&Desc)) || !Desc.AttachedToDesktop)
			{
				FullscreenOutput.Reset();
			}
		}
		NextFullscreenAttempt = SDL_GetTicks() + 500;
		return;
	}
	NextFullscreenAttempt = 0;
	if (!Focused)
	{
		State = DisplayState::Suspended;
		if (!(Flags & SDL_WINDOW_MINIMIZED))
		{
			SDL_MinimizeWindow(Window);
		}
		return;
	}

	// Flip-model DXGI needs fresh back buffers after restoring exclusive mode.
	// Keep the render targets and depth buffer for the current level intact.
	const u32 Width = SwapChainSurface->GetWidth();
	const u32 Height = SwapChainSurface->GetHeight();
	ReleaseSwapChainTarget();
	const HRESULT Result = ResizeSwapChain(Width, Height);
	CHECK_OR_EXIT(CreateSwapChainTarget(), "Failed to restore DXGI back buffer after focus change.");
	if (Result != S_OK)
	{
		Msg("! Could not restore DXGI back buffer size (0x%08X)", u32(Result));
		State = DisplayState::ResizePending;
		NextFullscreenAttempt = SDL_GetTicks() + 500;
		return;
	}
	State = DisplayState::Exclusive;
}
#endif

void InternalDevice11::ClearTarget(void* Target, ERTColor InputColor)
{
	constexpr float ColorTransparent[4] = { 0.0f, 0.0f, 0.0f, 0.0f };
	constexpr float ColorRGBA[4] = { 0.5f, 0.5f, 0.5f, 0.5f };
	constexpr float ColorBlack[4] = { 1.f, 1.f, 1.f, 1.f };

	float* ColorPtr = nullptr;

	switch (InputColor)
	{
		case ERTColor::Gray:		ColorPtr = (float*)ColorRGBA; break;
		case ERTColor::Black:		ColorPtr = (float*)ColorBlack; break;
		case ERTColor::Transparent: ColorPtr = (float*)ColorTransparent; break;
	}

	HWRenderContext->ClearRenderTargetView((ID3D11RenderTargetView*)Target, ColorPtr);
}

void InternalDevice11::ClearTarget(void* Target, const float* Color)
{
	HWRenderContext->ClearRenderTargetView((ID3D11RenderTargetView*)Target, Color);
}

void InternalDevice11::ClearDepthStencil(IRHIDepthStencilView* View, ERHI_CLEAR_TARGET TargetFlags, float Depth, u8 Stencil)
{
	HWRenderContext->ClearDepthStencilView((ID3D11DepthStencilView*)View->GetRawDSV(), (u32)TargetFlags, Depth, Stencil);
}

void InternalDevice11::GenerateMips(IRHIShaderResourceView* SRV)
{
	HWRenderContext->GenerateMips((ID3D11ShaderResourceView*)SRV->GetRawSRV());
}

void InternalDevice11::DestroyD3D11()
{
#ifdef IXRAY_PROFILER_TRACY
	PROF_GPU_CTX_DESTROY();
#endif

	if (HWRenderContext)
	{
		HWRenderContext->ClearState();
	}

	xr_delete(TextureFactory);
	[[maybe_unused]] const u32 DepthReferences = ReleaseBuffersD3D11();
	R_ASSERT(!DepthReferences);

	if (g_pAnnotation)
	{
		static_cast<ID3DUserDefinedAnnotation*>(g_pAnnotation)->Release();
		g_pAnnotation = nullptr;
	}

#ifdef IXR_WINDOWS
	LowLatency.Shutdown();
	xr_delete(FrameGenBridge);
#endif

	if (HWSwapchain)
	{
#ifdef IXR_WINDOWS
		FullscreenOutput.Reset();
		// DXGI requires windowed mode before the last swap chain reference is released.
		const HRESULT Result = HWSwapchain->SetFullscreenState(FALSE, nullptr);
		if (FAILED(Result))
		{
			Msg("! Failed to leave fullscreen before releasing DXGI swap chain (0x%08lX)", static_cast<unsigned long>(Result));
		}
#endif
		HWSwapchain->Release();
		HWSwapchain = nullptr;
	}

	if (HWRenderContext)
	{
		HWRenderContext->Flush();
		HWRenderContext->Release();
		HWRenderContext = nullptr;
	}

	if (DX11Device)
	{
#ifdef IXR_WINDOWS
		if (Core.ParamsData.test(ECoreParams::dxdebug))
		{
			// ReportLiveObjects emits warnings. Release the queue before reporting live references.
			Microsoft::WRL::ComPtr<ID3D11InfoQueue> InfoQueue;
			if (SUCCEEDED(DX11Device->QueryInterface(IID_PPV_ARGS(InfoQueue.GetAddressOf()))))
			{
				InfoQueue->SetBreakOnSeverity(D3D11_MESSAGE_SEVERITY_WARNING, false);
			}
		}
#endif
		DX11Device->Release();
		RawDevice = nullptr;
	}

#ifdef IXR_WINDOWS
	if (Core.ParamsData.test(ECoreParams::dxdebug))
	{
		// Resolve dynamically to keep compatibility with older DXGI runtimes.
		if (HMODULE Dxgi = Platform::LoadLibrary("dxgi"))
		{
			xr_scope_exit ReleaseDxgi([Dxgi] { Platform::FreeLibrary(Dxgi); });
			auto GetDebugInterface = reinterpret_cast<decltype(&DXGIGetDebugInterface1)>(Platform::GetAddress(Dxgi, "DXGIGetDebugInterface1"));
			Microsoft::WRL::ComPtr<IDXGIDebug> Debug;
			if (GetDebugInterface && SUCCEEDED(GetDebugInterface(0, IID_PPV_ARGS(Debug.GetAddressOf()))))
			{
				Debug->ReportLiveObjects(DXGI_DEBUG_ALL, static_cast<DXGI_DEBUG_RLO_FLAGS>(DXGI_DEBUG_RLO_DETAIL | DXGI_DEBUG_RLO_IGNORE_INTERNAL));
			}
		}
	}
#endif
}

void InternalDevice11::MarkSimulationStart()
{
#ifdef IXR_WINDOWS
	if (FrameGenBridge && FrameGenBridge->IsActive())
	{
		const SDL_WindowFlags Flags = SDL_GetWindowFlags(g_AppInfo.Window);
		if (!(Flags & (SDL_WINDOW_MINIMIZED | SDL_WINDOW_HIDDEN)))
		{
			FrameGenBridge->BeginFrame();
		}
		return;
	}
	LowLatency.OnFrameBegin(ps_r4_low_latency);
#endif
}

void InternalDevice11::MarkSimulationEnd()
{
#ifdef IXR_WINDOWS
	if (FrameGenBridge && FrameGenBridge->IsActive())
	{
		FrameGenBridge->MarkSimulationEnd();
		return;
	}
	LowLatency.OnSimulationEnd();
#endif
}

void InternalDevice11::MarkRenderSubmitStart()
{
#ifdef IXR_WINDOWS
	if (FrameGenBridge && FrameGenBridge->IsActive())
	{
		FrameGenBridge->MarkRenderSubmitStart();
		return;
	}
	LowLatency.OnRenderSubmitStart();
#endif
}

void InternalDevice11::MarkRenderSubmitEnd()
{
#ifdef IXR_WINDOWS
	if (FrameGenBridge && FrameGenBridge->IsActive())
	{
		FrameGenBridge->MarkRenderSubmitEnd();
		return;
	}
	LowLatency.OnRenderSubmitEnd();
#endif
}

void InternalDevice11::Present()
{
#ifdef IXR_WINDOWS
	if (FrameGenBridge && FrameGenBridge->IsActive())
	{
		FrameGenBridge->Present(psDeviceFlags.test(rsVSync), TearingSupported);
		return;
	}
	// If DXGI is busy, keep presenting in the focused window until the retry.
	if (State == DisplayState::Suspended && !(SDL_GetWindowFlags(g_AppInfo.Window) & SDL_WINDOW_INPUT_FOCUS))
	{
		return;
	}
	UpdateFrameLatency();
#endif

	const bool VSync = psDeviceFlags.test(rsVSync);

	UINT PresentFlags = 0;
	if (!VSync && TearingSupported)
	{
		BOOL Fullscreen = FALSE;
		if (SUCCEEDED(HWSwapchain->GetFullscreenState(&Fullscreen, nullptr)) && !Fullscreen)
		{
			PresentFlags |= DXGI_PRESENT_ALLOW_TEARING;
		}
	}

#ifdef IXR_WINDOWS
	LowLatency.OnPresentStart();
#endif
	[[maybe_unused]] const HRESULT Result = HWSwapchain->Present(VSync ? 1 : 0, PresentFlags);
#ifdef IXR_WINDOWS
	LowLatency.OnPresentEnd();
	// DXGI can switch modes between event pumps, even on a quick Alt+Tab.
	if (State == DisplayState::Exclusive && (Result == DXGI_STATUS_MODE_CHANGED || Result == DXGI_ERROR_INVALID_CALL))
	{
		State = DisplayState::ResizePending;
	}
#endif
}

void InternalDevice11::SubmitFrameGenInputs(const RHIFrameGenFrame& Frame)
{
#ifdef IXR_WINDOWS
	if (FrameGenBridge && FrameGenBridge->IsActive())
	{
		FrameGenBridge->SubmitFrameInputs(Frame);
	}
#endif
}

RHIFrameGenStatus InternalDevice11::GetFrameGenStatus() const
{
#ifdef IXR_WINDOWS
	if (FrameGenBridge)
	{
		return FrameGenBridge->GetStatus();
	}
	RHIFrameGenStatus Status = {};
	Status.LowLatencyBackend = (ps_r4_low_latency > 0) ? LowLatency.GetBackend() : ERHILowLatencyBackend::None;
	return Status;
#else
	return {};
#endif
}

void InternalDevice11::CopySurface(IRHISurface* Dest, IRHISurface* Source)
{
	HWRenderContext->CopyResource(((DX11Surface*)Dest)->GetDX11Resource(), ((DX11Surface*)Source)->GetDX11Resource());
}

void InternalDevice11::CopySurface(IRHIRenderTargetView* Dest, IRHIRenderTargetView* Source)
{
	DX11Surface* DestSurf = static_cast<DX11Surface*>(((DX11RenderTargetView*)Dest)->GetSurface());
	DX11Surface* SourceSurf = static_cast<DX11Surface*>(((DX11RenderTargetView*)Source)->GetSurface());

	HWRenderContext->CopyResource(DestSurf->GetDX11Resource(), SourceSurf->GetDX11Resource());
}

bool InternalDevice11::ReadRenderTargetPixels(IRHIRenderTargetView* Rtv, void* Dst, u32 DstSize, u32& OutWidth, u32& OutHeight, u32& OutRowPitch)
{
	if (!Rtv || !Dst)
	{
		return false;
	}

	ID3D11Resource* Resource = nullptr;
	ID3D11RenderTargetView* RTV11 = reinterpret_cast<ID3D11RenderTargetView*>(Rtv->GetRawRTV());
	RTV11->GetResource(&Resource);
	if (!Resource)
	{
		return false;
	}

	ID3D11Texture2D* SrcTex = nullptr;
	HRESULT Hr = Resource->QueryInterface(__uuidof(ID3D11Texture2D), (void**)&SrcTex);
	Resource->Release();
	if (FAILED(Hr) || !SrcTex)
	{
		return false;
	}

	D3D11_TEXTURE2D_DESC Desc = {};
	SrcTex->GetDesc(&Desc);

	D3D11_TEXTURE2D_DESC DescStaging = Desc;
	DescStaging.Usage = D3D11_USAGE_STAGING;
	DescStaging.BindFlags = 0;
	DescStaging.CPUAccessFlags = D3D11_CPU_ACCESS_READ;
	DescStaging.MiscFlags = 0;
	DescStaging.SampleDesc.Count = 1;

	ID3D11Texture2D* Staging = nullptr;
	Hr = DX11Device->CreateTexture2D(&DescStaging, nullptr, &Staging);
	if (FAILED(Hr) || !Staging)
	{
		SrcTex->Release();
		return false;
	}

	HWRenderContext->CopyResource(Staging, SrcTex);

	D3D11_MAPPED_SUBRESOURCE Mapped = {};
	Hr = HWRenderContext->Map(Staging, 0, D3D11_MAP_READ, 0, &Mapped);
	if (FAILED(Hr))
	{
		Staging->Release();
		SrcTex->Release();
		return false;
	}

	OutWidth = Desc.Width;
	OutHeight = Desc.Height;
	OutRowPitch = Mapped.RowPitch;

	unsigned long long Required = (unsigned long long)OutRowPitch * (unsigned long long)OutHeight;
	if (Required > DstSize)
	{
		HWRenderContext->Unmap(Staging, 0);
		Staging->Release();
		SrcTex->Release();
		return false;
	}

	for (u32 Y = 0; Y < OutHeight; ++Y)
	{
		memcpy((u8*)Dst + (size_t)Y * OutRowPitch, (u8*)Mapped.pData + (size_t)Y * Mapped.RowPitch, OutRowPitch);
	}

	HWRenderContext->Unmap(Staging, 0);
	Staging->Release();
	SrcTex->Release();
	return true;
}

void InternalDevice11::SetViewport(RHIViewport& VP)
{
	HWRenderContext->RSSetViewports(1, (D3D11_VIEWPORT*)&VP);
}

void InternalDevice11::SetPrimitiveTopology(ERHI_PRIMITIVE_TOPOLOGY topology)
{
	if (currentTopology == topology)
		return;

	currentTopology = topology;
	d3dTopology = (D3D_PRIMITIVE_TOPOLOGY)(topology);
	HWRenderContext->IASetPrimitiveTopology(d3dTopology);
}

void InternalDevice11::DrawIndexed(u32 baseVertex, u32 startVertex, u32 vertexCount, u32 startIndex, u32 primitiveCount)
{
	if (primitiveCount == 0)
	{
		return;
	}

	u32 indexCount = RHITopologyUtils::GetIndexCount(primitiveCount, currentTopology);
	HWRenderContext->DrawIndexed(indexCount, startIndex, baseVertex);
}

void InternalDevice11::Draw(u32 startVertex, u32 primitiveCount)
{
	if (primitiveCount == 0)
	{
		return;
	}

	u32 vertexCount = RHITopologyUtils::GetVertexCount(primitiveCount, currentTopology);
	HWRenderContext->Draw(vertexCount, startVertex);
}

void InternalDevice11::DrawIndexedInstanced(u32 baseVertex, u32 startVertex, u32 vertexCount, u32 startIndex, u32 primitiveCount, u32 instanceCount, u32 startInstanceLocation)
{
	if (primitiveCount == 0)
	{
		return;
	}

	u32 indexCount = RHITopologyUtils::GetIndexCount(primitiveCount, currentTopology);
	HWRenderContext->DrawIndexedInstanced(indexCount, instanceCount, startIndex, baseVertex, startInstanceLocation);
}

void InternalDevice11::DrawNoInputAssembly(u32 vertexCount)
{
	HWRenderContext->IASetPrimitiveTopology(D3D11_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
	HWRenderContext->IASetInputLayout(nullptr);
	HWRenderContext->Draw(vertexCount, 0);
}

void InternalDevice11::SetScissorRect(Irect* R)
{
	if (R)
	{
		D3D11_RECT* clip = (D3D11_RECT*)R;
		HWRenderContext->RSSetScissorRects(1, clip);
	}
	else
	{
		HWRenderContext->RSSetScissorRects(0, nullptr);
	}
}

ID3D11DeviceContext* InternalDevice11::GetImmediateContext() const
{
	return HWRenderContext;
}

ID3D11DeviceContext* InternalDevice11::CreateDeferredContext()
{
	ID3D11DeviceContext* deferredContext = nullptr;
	HRESULT hr = DX11Device->CreateDeferredContext(0, &deferredContext);
	R_CHK(hr);
	return deferredContext;
}

void InternalDevice11::ReleaseDeferredContext(ID3D11DeviceContext* context)
{
	if (context)
	{
		context->Release();
	}
}
