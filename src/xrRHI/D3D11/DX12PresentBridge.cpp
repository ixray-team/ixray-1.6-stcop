#include "DX12PresentBridge.h"

#ifdef IXR_WINDOWS

#include <d3dcompiler.h>
#include <ffx_api.h>
#include <ffx_api_types.h>
#include <ffx_api_loader.h>
#include <dx12/ffx_api_dx12.h>
#include <ffx_framegeneration.h>
#include <dx12/ffx_api_framegeneration_dx12.h>
#include <sl.h>
#include <sl_core_api.h>
#include <sl_dlss_g.h>
#include <sl_reflex.h>
#include <sl_pcl.h>
#include <sl_consts.h>
#include <algorithm>
#include <atomic>
#include <cmath>
#include <cstring>
#include <cwchar>

namespace
{
	using PFN_D3D12CreateDevice_t = HRESULT(WINAPI*)(IUnknown*, D3D_FEATURE_LEVEL, REFIID, void**);
	ffxFunctions g_FfxFns = {};

	struct StreamlineFunctions
	{
		PFun_slInit* Init = nullptr;
		PFun_slShutdown* Shutdown = nullptr;
		PFun_slIsFeatureSupported* IsFeatureSupported = nullptr;
		PFun_slGetFeatureFunction* GetFeatureFunction = nullptr;
		PFun_slSetConstants* SetConstants = nullptr;
		PFun_slSetTagForFrame* SetTagForFrame = nullptr;
		PFun_slGetNewFrameToken* GetNewFrameToken = nullptr;
		PFun_slUpgradeInterface* UpgradeInterface = nullptr;
		PFun_slGetNativeInterface* GetNativeInterface = nullptr;
		PFun_slSetD3DDevice* SetD3DDevice = nullptr;
		PFun_slFreeResources* FreeResources = nullptr;
		PFun_slDLSSGSetOptions* DLSSGSetOptions = nullptr;
		PFun_slDLSSGGetState* DLSSGGetState = nullptr;
		PFun_slReflexSetOptions* ReflexSetOptions = nullptr;
		PFun_slReflexSleep* ReflexSleep = nullptr;
		PFun_slPCLSetMarker* PCLSetMarker = nullptr;
	};
	StreamlineFunctions g_SlFns = {};

	std::atomic<u32> g_SlWarnCount{0};

	struct ConvertHudlessCBData
	{
		float ColorParams[4];
		float ColorGrading[4];
	};

	constexpr const char kConvertVsHlsl[] = R"(
struct VSOut
{
	float4 pos : SV_Position;
	float2 uv : TEXCOORD0;
};
VSOut main(uint id : SV_VertexID)
{
	VSOut o;
	o.uv = float2((id << 1) & 2, id & 2);
	o.pos = float4(o.uv * float2(2.0f, -2.0f) + float2(-1.0f, 1.0f), 0.0f, 1.0f);
	return o;
}
)";

	constexpr const char kConvertHudlessPsHlsl[] = R"(
Texture2D<float4> SrcTex : register(t0);
cbuffer ConvertParams : register(b0)
{
	float4 color_params;
	float4 color_grading;
};
float4 main(float4 pos : SV_Position) : SV_Target
{
	float3 color = SrcTex.Load(int3(int2(pos.xy), 0)).rgb;
	color = color_params.x * pow(abs(color), color_params.y) + color_params.z;
	color = saturate(color * color_grading.xyz);
	return float4(color, 1.0f);
}
)";

	constexpr const char kConvertDepthPsHlsl[] = R"(
Texture2D<float> SrcTex : register(t0);
float main(float4 pos : SV_Position) : SV_Target
{
	return SrcTex.Load(int3(int2(pos.xy), 0));
}
)";

	constexpr const char kConvertMotionPsHlsl[] = R"(
Texture2D<float2> SrcTex : register(t0);
float2 main(float4 pos : SV_Position) : SV_Target
{
	return SrcTex.Load(int3(int2(pos.xy), 0));
}
)";

	DXGI_FORMAT ResolveDepthSrvFormat(DXGI_FORMAT ResourceFormat)
	{
		switch (ResourceFormat)
		{
			case DXGI_FORMAT_D24_UNORM_S8_UINT:
			case DXGI_FORMAT_R24G8_TYPELESS:
			case DXGI_FORMAT_R24_UNORM_X8_TYPELESS:
				return DXGI_FORMAT_R24_UNORM_X8_TYPELESS;
			case DXGI_FORMAT_D32_FLOAT:
			case DXGI_FORMAT_R32_TYPELESS:
			case DXGI_FORMAT_R32_FLOAT:
				return DXGI_FORMAT_R32_FLOAT;
			case DXGI_FORMAT_D32_FLOAT_S8X24_UINT:
			case DXGI_FORMAT_R32G8X24_TYPELESS:
			case DXGI_FORMAT_R32_FLOAT_X8X24_TYPELESS:
				return DXGI_FORMAT_R32_FLOAT_X8X24_TYPELESS;
			case DXGI_FORMAT_D16_UNORM:
			case DXGI_FORMAT_R16_TYPELESS:
			case DXGI_FORMAT_R16_UNORM:
				return DXGI_FORMAT_R16_UNORM;
			default:
				return DXGI_FORMAT_UNKNOWN;
		}
	}

	void SlLogCallback(sl::LogType Type, const char* RawMsg)
	{
		if (!RawMsg || (Type != sl::LogType::eError && Type != sl::LogType::eWarn))
		{
			return;
		}
		if (Type == sl::LogType::eWarn)
		{
			const u32 Prev = g_SlWarnCount.fetch_add(1, std::memory_order_relaxed);
			if (Prev >= 3)
			{
				return;
			}
		}
		char Buf[512];
		std::strncpy(Buf, RawMsg, sizeof(Buf) - 1);
		Buf[sizeof(Buf) - 1] = '\0';
		size_t Len = std::strlen(Buf);
		while (Len > 0 && (Buf[Len - 1] == '\n' || Buf[Len - 1] == '\r'))
		{
			Buf[--Len] = '\0';
		}
		Msg("[SL] %s", Buf);
	}

	void RecordBarrier(ID3D12GraphicsCommandList* CmdList, ID3D12Resource* Resource, D3D12_RESOURCE_STATES Before, D3D12_RESOURCE_STATES After)
	{
		if (Before == After)
		{
			return;
		}
		D3D12_RESOURCE_BARRIER Barrier = {};
		Barrier.Type = D3D12_RESOURCE_BARRIER_TYPE_TRANSITION;
		Barrier.Flags = D3D12_RESOURCE_BARRIER_FLAG_NONE;
		Barrier.Transition.pResource = Resource;
		Barrier.Transition.Subresource = D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES;
		Barrier.Transition.StateBefore = Before;
		Barrier.Transition.StateAfter = After;
		CmdList->ResourceBarrier(1, &Barrier);
	}

	bool InvertMatrix4x4(const float m[16], float out[16])
	{
		float inv[16];

		inv[0] = m[5] * m[10] * m[15] -
			m[5] * m[11] * m[14] -
			m[9] * m[6] * m[15] +
			m[9] * m[7] * m[14] +
			m[13] * m[6] * m[11] -
			m[13] * m[7] * m[10];

		inv[4] = -m[4] * m[10] * m[15] +
			m[4] * m[11] * m[14] +
			m[8] * m[6] * m[15] -
			m[8] * m[7] * m[14] -
			m[12] * m[6] * m[11] +
			m[12] * m[7] * m[10];

		inv[8] = m[4] * m[9] * m[15] -
			m[4] * m[11] * m[13] -
			m[8] * m[5] * m[15] +
			m[8] * m[7] * m[13] +
			m[12] * m[5] * m[11] -
			m[12] * m[7] * m[9];

		inv[12] = -m[4] * m[9] * m[14] +
			m[4] * m[10] * m[13] +
			m[8] * m[5] * m[14] -
			m[8] * m[6] * m[13] -
			m[12] * m[5] * m[10] +
			m[12] * m[6] * m[9];

		inv[1] = -m[1] * m[10] * m[15] +
			m[1] * m[11] * m[14] +
			m[9] * m[2] * m[15] -
			m[9] * m[3] * m[14] -
			m[13] * m[2] * m[11] +
			m[13] * m[3] * m[10];

		inv[5] = m[0] * m[10] * m[15] -
			m[0] * m[11] * m[14] -
			m[8] * m[2] * m[15] +
			m[8] * m[3] * m[14] +
			m[12] * m[2] * m[11] -
			m[12] * m[3] * m[10];

		inv[9] = -m[0] * m[9] * m[15] +
			m[0] * m[11] * m[13] +
			m[8] * m[1] * m[15] -
			m[8] * m[3] * m[13] -
			m[12] * m[1] * m[11] +
			m[12] * m[3] * m[9];

		inv[13] = m[0] * m[9] * m[14] -
			m[0] * m[10] * m[13] -
			m[8] * m[1] * m[14] +
			m[8] * m[2] * m[13] +
			m[12] * m[1] * m[10] -
			m[12] * m[2] * m[9];

		inv[2] = m[1] * m[6] * m[15] -
			m[1] * m[7] * m[14] -
			m[5] * m[2] * m[15] +
			m[5] * m[3] * m[14] +
			m[13] * m[2] * m[7] -
			m[13] * m[3] * m[6];

		inv[6] = -m[0] * m[6] * m[15] +
			m[0] * m[7] * m[14] +
			m[4] * m[2] * m[15] -
			m[4] * m[3] * m[14] -
			m[12] * m[2] * m[7] +
			m[12] * m[3] * m[6];

		inv[10] = m[0] * m[5] * m[15] -
			m[0] * m[7] * m[13] -
			m[4] * m[1] * m[15] +
			m[4] * m[3] * m[13] +
			m[12] * m[1] * m[7] -
			m[12] * m[3] * m[5];

		inv[14] = -m[0] * m[5] * m[14] +
			m[0] * m[6] * m[13] +
			m[4] * m[1] * m[14] -
			m[4] * m[2] * m[13] -
			m[12] * m[1] * m[6] +
			m[12] * m[2] * m[5];

		inv[3] = -m[1] * m[6] * m[11] +
			m[1] * m[7] * m[10] +
			m[5] * m[2] * m[11] -
			m[5] * m[3] * m[10] -
			m[9] * m[2] * m[7] +
			m[9] * m[3] * m[6];

		inv[7] = m[0] * m[6] * m[11] -
			m[0] * m[7] * m[10] -
			m[4] * m[2] * m[11] +
			m[4] * m[3] * m[10] +
			m[8] * m[2] * m[7] -
			m[8] * m[3] * m[6];

		inv[11] = -m[0] * m[5] * m[11] +
			m[0] * m[7] * m[9] +
			m[4] * m[1] * m[11] -
			m[4] * m[3] * m[9] -
			m[8] * m[1] * m[7] +
			m[8] * m[3] * m[5];

		inv[15] = m[0] * m[5] * m[10] -
			m[0] * m[6] * m[9] -
			m[4] * m[1] * m[10] +
			m[4] * m[2] * m[9] +
			m[8] * m[1] * m[6] -
			m[8] * m[2] * m[5];

		const float det = m[0] * inv[0] + m[1] * inv[4] + m[2] * inv[8] + m[3] * inv[12];
		if (std::fabs(det) <= 1e-8f)
		{
			return false;
		}

		const float invDet = 1.0f / det;
		for (int i = 0; i < 16; ++i)
		{
			out[i] = inv[i] * invDet;
		}
		return true;
	}
}

void DX12PresentBridge::SharedTexturePair::Reset()
{
	Tex11.Reset();
	Tex12.Reset();
	if (SharedHandle)
	{
		CloseHandle(SharedHandle);
		SharedHandle = nullptr;
	}
}

DX12PresentBridge::~DX12PresentBridge()
{
	Shutdown();
}

bool DX12PresentBridge::Initialize(ID3D11Device* InD3D11Device, ID3D11DeviceContext* InD3D11Context, HWND Window, u32 Width, u32 Height, bool TearingSupported)
{
	Shutdown();

	if (!InD3D11Device || !InD3D11Context || !Window || Width == 0 || Height == 0)
	{
		return false;
	}

	TargetWindow = Window;
	SurfaceWidth = Width;
	SurfaceHeight = Height;
	TearingEnabled = TearingSupported;

	HRESULT Hr = InD3D11Device->QueryInterface(IID_PPV_ARGS(Device11.GetAddressOf()));
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] ID3D11Device5 unavailable (0x%08X)", u32(Hr));
		Shutdown();
		return false;
	}

	Hr = InD3D11Context->QueryInterface(IID_PPV_ARGS(Context11.GetAddressOf()));
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] ID3D11DeviceContext4 unavailable (0x%08X)", u32(Hr));
		Shutdown();
		return false;
	}

	Microsoft::WRL::ComPtr<IDXGIDevice> DxgiDevice;
	Hr = InD3D11Device->QueryInterface(IID_PPV_ARGS(DxgiDevice.GetAddressOf()));
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] IDXGIDevice query failed (0x%08X)", u32(Hr));
		Shutdown();
		return false;
	}

	Microsoft::WRL::ComPtr<IDXGIAdapter> Adapter;
	Hr = DxgiDevice->GetAdapter(Adapter.GetAddressOf());
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] GetAdapter failed (0x%08X)", u32(Hr));
		Shutdown();
		return false;
	}

	D3D12Module = LoadLibraryExW(L"d3d12.dll", nullptr, LOAD_LIBRARY_SEARCH_SYSTEM32);
	if (!D3D12Module)
	{
		Msg("! [DX12Bridge] Failed to load d3d12.dll (err=%lu)", GetLastError());
		Shutdown();
		return false;
	}

	auto CreateDevice12 = reinterpret_cast<PFN_D3D12CreateDevice_t>(GetProcAddress(D3D12Module, "D3D12CreateDevice"));
	if (!CreateDevice12)
	{
		Msg("! [DX12Bridge] D3D12CreateDevice export not found");
		Shutdown();
		return false;
	}

	Hr = CreateDevice12(Adapter.Get(), D3D_FEATURE_LEVEL_12_0, IID_PPV_ARGS(Device12.GetAddressOf()));
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] D3D12CreateDevice failed (0x%08X)", u32(Hr));
		Shutdown();
		return false;
	}

	Microsoft::WRL::ComPtr<IDXGIFactory4> Factory4;
	Hr = Adapter->GetParent(IID_PPV_ARGS(Factory4.GetAddressOf()));
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] IDXGIFactory4 query failed (0x%08X)", u32(Hr));
		Shutdown();
		return false;
	}

	D3D12_COMMAND_QUEUE_DESC QueueDesc = {};
	QueueDesc.Type = D3D12_COMMAND_LIST_TYPE_DIRECT;
	QueueDesc.Priority = D3D12_COMMAND_QUEUE_PRIORITY_NORMAL;
	QueueDesc.Flags = D3D12_COMMAND_QUEUE_FLAG_NONE;

	const bool WantSl = (ps_r4_framegen == 2 || ps_r4_framegen == 3);
	if (WantSl)
	{
		if (!InitStreamline(Adapter.Get(), Factory4, QueueDesc))
		{
			ShutdownStreamline();
			SwapChain4.Reset();
			CommandQueue12.Reset();
			SlProxyDevice12.Reset();
			Factory4.Reset();
			UnloadStreamline();
			Hr = CreateDXGIFactory1(IID_PPV_ARGS(Factory4.GetAddressOf()));
			if (FAILED(Hr))
			{
				Msg("! [DX12Bridge] CreateDXGIFactory1 failed after Streamline fallback (0x%08X)", u32(Hr));
				Shutdown();
				return false;
			}
		}
	}

	if (!CommandQueue12)
	{
		Hr = Device12->CreateCommandQueue(&QueueDesc, IID_PPV_ARGS(CommandQueue12.GetAddressOf()));
		if (FAILED(Hr))
		{
			Msg("! [DX12Bridge] CreateCommandQueue failed (0x%08X)", u32(Hr));
			Shutdown();
			return false;
		}
	}

	DXGI_SWAP_CHAIN_DESC1 SwapDesc = {};
	SwapDesc.Width = Width;
	SwapDesc.Height = Height;
	SwapDesc.Format = DXGI_FORMAT_B8G8R8A8_UNORM;
	SwapDesc.Stereo = FALSE;
	SwapDesc.SampleDesc.Count = 1;
	SwapDesc.SampleDesc.Quality = 0;
	SwapDesc.BufferUsage = DXGI_USAGE_RENDER_TARGET_OUTPUT;
	SwapDesc.BufferCount = BufferCount;
	SwapDesc.Scaling = DXGI_SCALING_STRETCH;
	SwapDesc.SwapEffect = DXGI_SWAP_EFFECT_FLIP_DISCARD;
	SwapDesc.AlphaMode = DXGI_ALPHA_MODE_IGNORE;
	SwapDesc.Flags = TearingEnabled ? DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING : 0;

	const bool WantFfx = !SlActive && (ps_r4_framegen == 1 || ps_r4_framegen == 3);
	if (WantFfx && LoadFidelityFX())
	{
		ffxCreateContextDescFrameGenerationSwapChainForHwndDX12 ScDesc = {};
		ScDesc.header.type = FFX_API_CREATE_CONTEXT_DESC_TYPE_FRAMEGENERATIONSWAPCHAIN_FOR_HWND_DX12;
		ScDesc.swapchain = SwapChain4.GetAddressOf();
		ScDesc.hwnd = Window;
		ScDesc.desc = &SwapDesc;
		ScDesc.fullscreenDesc = nullptr;
		ScDesc.dxgiFactory = Factory4.Get();
		ScDesc.gameQueue = CommandQueue12.Get();

		const ffxReturnCode_t ScRet = g_FfxFns.CreateContext(&FfxSwapChainContext, &ScDesc.header, nullptr);
		if (ScRet == FFX_API_RETURN_OK && SwapChain4)
		{
			if (CreateFfxFrameGenContext())
			{
				Msg("* [DX12Bridge] AMD FidelityFX FG context active (%ux%u)", Width, Height);
			}
			else
			{
				Msg("! [DX12Bridge] AMD FidelityFX FG context creation failed, falling back to DX12 passthrough");
				g_FfxFns.DestroyContext(&FfxSwapChainContext, nullptr);
				FfxSwapChainContext = nullptr;
				SwapChain4.Reset();
				UnloadFidelityFX();
			}
		}
		else
		{
			Msg("! [DX12Bridge] AMD FidelityFX FG init failed (ret=%u), falling back to DX12 passthrough", ScRet);
			FfxSwapChainContext = nullptr;
			SwapChain4.Reset();
			UnloadFidelityFX();
		}
	}

	if (!SwapChain4)
	{
		Microsoft::WRL::ComPtr<IDXGISwapChain1> SwapChain1;
		Hr = Factory4->CreateSwapChainForHwnd(CommandQueue12.Get(), Window, &SwapDesc, nullptr, nullptr, SwapChain1.GetAddressOf());
		if (FAILED(Hr))
		{
			Msg("! [DX12Bridge] CreateSwapChainForHwnd failed (0x%08X)", u32(Hr));
			Shutdown();
			return false;
		}

		Hr = SwapChain1.As(&SwapChain4);
		if (FAILED(Hr))
		{
			Msg("! [DX12Bridge] IDXGISwapChain4 query failed (0x%08X)", u32(Hr));
			Shutdown();
			return false;
		}
	}

	Factory4->MakeWindowAssociation(Window, DXGI_MWA_NO_ALT_ENTER);

	Hr = Device12->CreateFence(0, D3D12_FENCE_FLAG_SHARED, IID_PPV_ARGS(Fence12.GetAddressOf()));
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] CreateFence failed (0x%08X)", u32(Hr));
		Shutdown();
		return false;
	}

	Hr = Device12->CreateSharedHandle(Fence12.Get(), nullptr, GENERIC_ALL, nullptr, &FenceSharedHandle);
	if (FAILED(Hr) || !FenceSharedHandle)
	{
		Msg("! [DX12Bridge] CreateSharedHandle(Fence) failed (0x%08X)", u32(Hr));
		Shutdown();
		return false;
	}

	Hr = Device11->OpenSharedFence(FenceSharedHandle, IID_PPV_ARGS(Fence11.GetAddressOf()));
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] OpenSharedFence failed (0x%08X)", u32(Hr));
		Shutdown();
		return false;
	}

	FenceEvent = CreateEventW(nullptr, FALSE, FALSE, nullptr);
	if (!FenceEvent)
	{
		Msg("! [DX12Bridge] CreateEventW failed (err=%lu)", GetLastError());
		Shutdown();
		return false;
	}

	for (u32 i = 0; i < BufferCount; ++i)
	{
		Hr = Device12->CreateCommandAllocator(D3D12_COMMAND_LIST_TYPE_DIRECT, IID_PPV_ARGS(CommandAllocators[i].GetAddressOf()));
		if (FAILED(Hr))
		{
			Msg("! [DX12Bridge] CreateCommandAllocator[%u] failed (0x%08X)", i, u32(Hr));
			Shutdown();
			return false;
		}
		FrameFenceValues[i] = 0;
	}

	Hr = Device12->CreateCommandList(0, D3D12_COMMAND_LIST_TYPE_DIRECT, CommandAllocators[0].Get(), nullptr, IID_PPV_ARGS(CommandList.GetAddressOf()));
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] CreateCommandList failed (0x%08X)", u32(Hr));
		Shutdown();
		return false;
	}
	CommandList->Close();

	if (!AcquireSwapChainBackbuffers() || !CreateDisplaySharedTextures(Width, Height) || !EnsureRenderSharedTextures(Width, Height) || !InitConvertResources())
	{
		Shutdown();
		return false;
	}

	Active = true;
	if (!SlActive)
	{
		DXGI_ADAPTER_DESC AdapterDesc = {};
		Adapter->GetDesc(&AdapterDesc);
		LowLatency.InitDX12(Device12.Get(), Device11.Get(), AdapterDesc.VendorId);
	}
	Msg("* [DX12Bridge] Initialized %ux%u (mode=%u)", Width, Height, ps_r4_framegen);
	return true;
}

bool DX12PresentBridge::CreateSharedTexture(DXGI_FORMAT Format, u32 Width, u32 Height, D3D12_RESOURCE_FLAGS Flags, SharedTexturePair& OutPair)
{
	OutPair.Reset();

	D3D12_HEAP_PROPERTIES HeapProps = {};
	HeapProps.Type = D3D12_HEAP_TYPE_DEFAULT;
	HeapProps.CPUPageProperty = D3D12_CPU_PAGE_PROPERTY_UNKNOWN;
	HeapProps.MemoryPoolPreference = D3D12_MEMORY_POOL_UNKNOWN;
	HeapProps.CreationNodeMask = 1;
	HeapProps.VisibleNodeMask = 1;

	D3D12_RESOURCE_DESC Desc = {};
	Desc.Dimension = D3D12_RESOURCE_DIMENSION_TEXTURE2D;
	Desc.Alignment = 0;
	Desc.Width = Width;
	Desc.Height = Height;
	Desc.DepthOrArraySize = 1;
	Desc.MipLevels = 1;
	Desc.Format = Format;
	Desc.SampleDesc.Count = 1;
	Desc.SampleDesc.Quality = 0;
	Desc.Layout = D3D12_TEXTURE_LAYOUT_UNKNOWN;
	Desc.Flags = Flags | D3D12_RESOURCE_FLAG_ALLOW_SIMULTANEOUS_ACCESS;

	HRESULT Hr = Device12->CreateCommittedResource(
		&HeapProps,
		D3D12_HEAP_FLAG_SHARED,
		&Desc,
		D3D12_RESOURCE_STATE_COMMON,
		nullptr,
		IID_PPV_ARGS(OutPair.Tex12.GetAddressOf()));
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] CreateCommittedResource(fmt=%u, %ux%u) failed (0x%08X)", u32(Format), Width, Height, u32(Hr));
		return false;
	}

	Hr = Device12->CreateSharedHandle(OutPair.Tex12.Get(), nullptr, GENERIC_ALL, nullptr, &OutPair.SharedHandle);
	if (FAILED(Hr) || !OutPair.SharedHandle)
	{
		Msg("! [DX12Bridge] CreateSharedHandle(tex fmt=%u) failed (0x%08X)", u32(Format), u32(Hr));
		OutPair.Reset();
		return false;
	}

	Hr = Device11->OpenSharedResource1(OutPair.SharedHandle, IID_PPV_ARGS(OutPair.Tex11.GetAddressOf()));
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] OpenSharedResource1(tex fmt=%u) failed (0x%08X)", u32(Format), u32(Hr));
		OutPair.Reset();
		return false;
	}

	return true;
}

bool DX12PresentBridge::CreateDisplaySharedTextures(u32 Width, u32 Height)
{
	ReleaseDisplaySharedTextures();

	SharedTexturePair BackbufferPair;
	if (!CreateSharedTexture(DXGI_FORMAT_B8G8R8A8_UNORM, Width, Height, D3D12_RESOURCE_FLAG_ALLOW_RENDER_TARGET, BackbufferPair))
	{
		return false;
	}
	SharedBackbuffer12 = BackbufferPair.Tex12;
	SharedBackbuffer11 = BackbufferPair.Tex11;
	SharedBackbufferHandle = BackbufferPair.SharedHandle;
	BackbufferPair.SharedHandle = nullptr;

	if (!CreateSharedTexture(DXGI_FORMAT_B8G8R8A8_UNORM, Width, Height, D3D12_RESOURCE_FLAG_ALLOW_RENDER_TARGET, HudlessPair))
	{
		ReleaseDisplaySharedTextures();
		return false;
	}
	SharedHudless12 = HudlessPair.Tex12;

	const HRESULT RtvHr = Device11->CreateRenderTargetView(HudlessPair.Tex11.Get(), nullptr, HudlessRTV.GetAddressOf());
	if (FAILED(RtvHr))
	{
		Msg("! [DX12Bridge] CreateRenderTargetView(Hudless) failed (0x%08X)", u32(RtvHr));
		ReleaseDisplaySharedTextures();
		return false;
	}

	return true;
}

void DX12PresentBridge::ReleaseDisplaySharedTextures()
{
	HudlessRTV.Reset();
	SharedHudless12.Reset();
	HudlessPair.Reset();

	SharedBackbuffer11.Reset();
	SharedBackbuffer12.Reset();
	if (SharedBackbufferHandle)
	{
		CloseHandle(SharedBackbufferHandle);
		SharedBackbufferHandle = nullptr;
	}
}

bool DX12PresentBridge::EnsureRenderSharedTextures(u32 RenderWidth, u32 RenderHeight)
{
	if (RenderWidth == 0 || RenderHeight == 0)
	{
		return false;
	}
	if (RenderWidth == SharedRenderWidth && RenderHeight == SharedRenderHeight &&
		DepthPair.Tex11 && MotionPair.Tex11 && DepthRTV && MotionRTV)
	{
		return true;
	}

	if (Active)
	{
		WaitForGpuIdle();
	}
	ReleaseRenderSharedTextures();

	if (!CreateSharedTexture(DXGI_FORMAT_R32_FLOAT, RenderWidth, RenderHeight, D3D12_RESOURCE_FLAG_ALLOW_RENDER_TARGET, DepthPair))
	{
		ReleaseRenderSharedTextures();
		return false;
	}
	SharedDepth12 = DepthPair.Tex12;

	HRESULT RtvHr = Device11->CreateRenderTargetView(DepthPair.Tex11.Get(), nullptr, DepthRTV.GetAddressOf());
	if (FAILED(RtvHr))
	{
		Msg("! [DX12Bridge] CreateRenderTargetView(Depth) failed (0x%08X)", u32(RtvHr));
		ReleaseRenderSharedTextures();
		return false;
	}

	if (!CreateSharedTexture(DXGI_FORMAT_R16G16_FLOAT, RenderWidth, RenderHeight, D3D12_RESOURCE_FLAG_ALLOW_RENDER_TARGET, MotionPair))
	{
		ReleaseRenderSharedTextures();
		return false;
	}
	SharedMotion12 = MotionPair.Tex12;

	RtvHr = Device11->CreateRenderTargetView(MotionPair.Tex11.Get(), nullptr, MotionRTV.GetAddressOf());
	if (FAILED(RtvHr))
	{
		Msg("! [DX12Bridge] CreateRenderTargetView(Motion) failed (0x%08X)", u32(RtvHr));
		ReleaseRenderSharedTextures();
		return false;
	}

	SharedRenderWidth = RenderWidth;
	SharedRenderHeight = RenderHeight;
	return true;
}

void DX12PresentBridge::ReleaseRenderSharedTextures()
{
	MotionRTV.Reset();
	SharedMotion12.Reset();
	MotionPair.Reset();

	DepthRTV.Reset();
	SharedDepth12.Reset();
	DepthPair.Reset();

	SharedRenderWidth = 0;
	SharedRenderHeight = 0;
}

bool DX12PresentBridge::InitConvertResources()
{
	ReleaseConvertResources();

	auto CompileShader = [](const char* Source, const char* Target, Microsoft::WRL::ComPtr<ID3DBlob>& OutBlob) -> bool
	{
		Microsoft::WRL::ComPtr<ID3DBlob> ErrBlob;
		const HRESULT Hr = D3DCompile(Source, std::strlen(Source), nullptr, nullptr, nullptr, "main", Target, D3DCOMPILE_OPTIMIZATION_LEVEL3, 0, OutBlob.GetAddressOf(), ErrBlob.GetAddressOf());
		if (FAILED(Hr) || !OutBlob)
		{
			Msg("! [DX12Bridge] Convert shader compile (%s) failed (0x%08X): %s", Target, u32(Hr), ErrBlob ? static_cast<const char*>(ErrBlob->GetBufferPointer()) : "");
			return false;
		}
		return true;
	};

	Microsoft::WRL::ComPtr<ID3DBlob> VsBlob;
	Microsoft::WRL::ComPtr<ID3DBlob> HudlessBlob;
	Microsoft::WRL::ComPtr<ID3DBlob> DepthBlob;
	Microsoft::WRL::ComPtr<ID3DBlob> MotionBlob;
	if (!CompileShader(kConvertVsHlsl, "vs_5_0", VsBlob) ||
		!CompileShader(kConvertHudlessPsHlsl, "ps_5_0", HudlessBlob) ||
		!CompileShader(kConvertDepthPsHlsl, "ps_5_0", DepthBlob) ||
		!CompileShader(kConvertMotionPsHlsl, "ps_5_0", MotionBlob))
	{
		ReleaseConvertResources();
		return false;
	}

	if (FAILED(Device11->CreateVertexShader(VsBlob->GetBufferPointer(), VsBlob->GetBufferSize(), nullptr, ConvertVS.GetAddressOf())) ||
		FAILED(Device11->CreatePixelShader(HudlessBlob->GetBufferPointer(), HudlessBlob->GetBufferSize(), nullptr, ConvertHudlessPS.GetAddressOf())) ||
		FAILED(Device11->CreatePixelShader(DepthBlob->GetBufferPointer(), DepthBlob->GetBufferSize(), nullptr, ConvertDepthPS.GetAddressOf())) ||
		FAILED(Device11->CreatePixelShader(MotionBlob->GetBufferPointer(), MotionBlob->GetBufferSize(), nullptr, ConvertMotionPS.GetAddressOf())))
	{
		Msg("! [DX12Bridge] Failed to create D3D11 convert shaders");
		ReleaseConvertResources();
		return false;
	}

	D3D11_BUFFER_DESC CbDesc = {};
	CbDesc.ByteWidth = sizeof(ConvertHudlessCBData);
	CbDesc.Usage = D3D11_USAGE_DYNAMIC;
	CbDesc.BindFlags = D3D11_BIND_CONSTANT_BUFFER;
	CbDesc.CPUAccessFlags = D3D11_CPU_ACCESS_WRITE;
	if (FAILED(Device11->CreateBuffer(&CbDesc, nullptr, ConvertCB.GetAddressOf())))
	{
		ReleaseConvertResources();
		return false;
	}

	D3D11_RASTERIZER_DESC RsDesc = {};
	RsDesc.FillMode = D3D11_FILL_SOLID;
	RsDesc.CullMode = D3D11_CULL_NONE;
	RsDesc.DepthClipEnable = FALSE;
	RsDesc.ScissorEnable = FALSE;
	if (FAILED(Device11->CreateRasterizerState(&RsDesc, ConvertRS.GetAddressOf())))
	{
		ReleaseConvertResources();
		return false;
	}

	D3D11_BLEND_DESC BsDesc = {};
	BsDesc.RenderTarget[0].BlendEnable = FALSE;
	BsDesc.RenderTarget[0].RenderTargetWriteMask = D3D11_COLOR_WRITE_ENABLE_ALL;
	if (FAILED(Device11->CreateBlendState(&BsDesc, ConvertBS.GetAddressOf())))
	{
		ReleaseConvertResources();
		return false;
	}

	D3D11_DEPTH_STENCIL_DESC DssDesc = {};
	DssDesc.DepthEnable = FALSE;
	DssDesc.StencilEnable = FALSE;
	if (FAILED(Device11->CreateDepthStencilState(&DssDesc, ConvertDSS.GetAddressOf())))
	{
		ReleaseConvertResources();
		return false;
	}

	return true;
}

void DX12PresentBridge::ReleaseConvertResources()
{
	ConvertDSS.Reset();
	ConvertBS.Reset();
	ConvertRS.Reset();
	ConvertCB.Reset();
	ConvertMotionPS.Reset();
	ConvertDepthPS.Reset();
	ConvertHudlessPS.Reset();
	ConvertVS.Reset();
}

bool DX12PresentBridge::RunFullscreenConvert(ID3D11ShaderResourceView* SrcSrv, ID3D11RenderTargetView* DstRtv, ID3D11PixelShader* Ps, u32 Width, u32 Height, const float* CbData, u32 CbSize)
{
	if (!Context11 || !SrcSrv || !DstRtv || !ConvertVS || !Ps || Width == 0 || Height == 0)
	{
		return false;
	}

	ID3D11VertexShader* SavedVS = nullptr;
	ID3D11ClassInstance* SavedVsInst[256]{};
	UINT SavedVsInstCount = 256;
	Context11->VSGetShader(&SavedVS, SavedVsInst, &SavedVsInstCount);

	ID3D11PixelShader* SavedPS = nullptr;
	ID3D11ClassInstance* SavedPsInst[256]{};
	UINT SavedPsInstCount = 256;
	Context11->PSGetShader(&SavedPS, SavedPsInst, &SavedPsInstCount);

	ID3D11GeometryShader* SavedGS = nullptr;
	ID3D11ClassInstance* SavedGsInst[256]{};
	UINT SavedGsInstCount = 256;
	Context11->GSGetShader(&SavedGS, SavedGsInst, &SavedGsInstCount);

	ID3D11HullShader* SavedHS = nullptr;
	ID3D11ClassInstance* SavedHsInst[256]{};
	UINT SavedHsInstCount = 256;
	Context11->HSGetShader(&SavedHS, SavedHsInst, &SavedHsInstCount);

	ID3D11DomainShader* SavedDS = nullptr;
	ID3D11ClassInstance* SavedDsInst[256]{};
	UINT SavedDsInstCount = 256;
	Context11->DSGetShader(&SavedDS, SavedDsInst, &SavedDsInstCount);

	D3D11_PRIMITIVE_TOPOLOGY SavedTopology = D3D11_PRIMITIVE_TOPOLOGY_UNDEFINED;
	Context11->IAGetPrimitiveTopology(&SavedTopology);
	ID3D11InputLayout* SavedIL = nullptr;
	Context11->IAGetInputLayout(&SavedIL);

	ID3D11RasterizerState* SavedRS = nullptr;
	Context11->RSGetState(&SavedRS);
	D3D11_VIEWPORT SavedVps[D3D11_VIEWPORT_AND_SCISSORRECT_OBJECT_COUNT_PER_PIPELINE]{};
	UINT SavedVpCount = D3D11_VIEWPORT_AND_SCISSORRECT_OBJECT_COUNT_PER_PIPELINE;
	Context11->RSGetViewports(&SavedVpCount, SavedVps);

	ID3D11RenderTargetView* SavedRtvs[D3D11_SIMULTANEOUS_RENDER_TARGET_COUNT]{};
	ID3D11DepthStencilView* SavedDsv = nullptr;
	Context11->OMGetRenderTargets(D3D11_SIMULTANEOUS_RENDER_TARGET_COUNT, SavedRtvs, &SavedDsv);

	ID3D11BlendState* SavedBS = nullptr;
	float SavedBlendFactor[4]{};
	UINT SavedSampleMask = 0xFFFFFFFFu;
	Context11->OMGetBlendState(&SavedBS, SavedBlendFactor, &SavedSampleMask);

	ID3D11DepthStencilState* SavedDSS = nullptr;
	UINT SavedStencilRef = 0;
	Context11->OMGetDepthStencilState(&SavedDSS, &SavedStencilRef);

	ID3D11ShaderResourceView* SavedPsSrv = nullptr;
	Context11->PSGetShaderResources(0, 1, &SavedPsSrv);

	ID3D11Buffer* SavedPsCb = nullptr;
	Context11->PSGetConstantBuffers(0, 1, &SavedPsCb);

	if (CbData && CbSize > 0 && ConvertCB)
	{
		D3D11_MAPPED_SUBRESOURCE Mapped = {};
		if (SUCCEEDED(Context11->Map(ConvertCB.Get(), 0, D3D11_MAP_WRITE_DISCARD, 0, &Mapped)))
		{
			std::memcpy(Mapped.pData, CbData, CbSize);
			Context11->Unmap(ConvertCB.Get(), 0);
		}
		ID3D11Buffer* Cb = ConvertCB.Get();
		Context11->PSSetConstantBuffers(0, 1, &Cb);
	}

	D3D11_VIEWPORT Vp = {};
	Vp.TopLeftX = 0.0f;
	Vp.TopLeftY = 0.0f;
	Vp.Width = static_cast<float>(Width);
	Vp.Height = static_cast<float>(Height);
	Vp.MinDepth = 0.0f;
	Vp.MaxDepth = 1.0f;

	Context11->IASetInputLayout(nullptr);
	Context11->IASetPrimitiveTopology(D3D11_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
	Context11->VSSetShader(ConvertVS.Get(), nullptr, 0);
	Context11->PSSetShader(Ps, nullptr, 0);
	Context11->GSSetShader(nullptr, nullptr, 0);
	Context11->HSSetShader(nullptr, nullptr, 0);
	Context11->DSSetShader(nullptr, nullptr, 0);
	Context11->RSSetState(ConvertRS.Get());
	Context11->RSSetViewports(1, &Vp);
	const float BlendFactor[4] = { 0.0f, 0.0f, 0.0f, 0.0f };
	Context11->OMSetBlendState(ConvertBS.Get(), BlendFactor, 0xFFFFFFFFu);
	Context11->OMSetDepthStencilState(ConvertDSS.Get(), 0);
	Context11->OMSetRenderTargets(1, &DstRtv, nullptr);
	Context11->PSSetShaderResources(0, 1, &SrcSrv);

	Context11->Draw(3, 0);

	ID3D11ShaderResourceView* NullSrv = nullptr;
	Context11->PSSetShaderResources(0, 1, &NullSrv);
	ID3D11RenderTargetView* NullRtv = nullptr;
	Context11->OMSetRenderTargets(1, &NullRtv, nullptr);

	Context11->PSSetConstantBuffers(0, 1, &SavedPsCb);
	Context11->PSSetShaderResources(0, 1, &SavedPsSrv);
	Context11->OMSetRenderTargets(D3D11_SIMULTANEOUS_RENDER_TARGET_COUNT, SavedRtvs, SavedDsv);
	Context11->OMSetBlendState(SavedBS, SavedBlendFactor, SavedSampleMask);
	Context11->OMSetDepthStencilState(SavedDSS, SavedStencilRef);
	Context11->RSSetState(SavedRS);
	Context11->RSSetViewports(SavedVpCount, SavedVps);
	Context11->IASetInputLayout(SavedIL);
	Context11->IASetPrimitiveTopology(SavedTopology);
	Context11->VSSetShader(SavedVS, SavedVsInst, SavedVsInstCount);
	Context11->PSSetShader(SavedPS, SavedPsInst, SavedPsInstCount);
	Context11->GSSetShader(SavedGS, SavedGsInst, SavedGsInstCount);
	Context11->HSSetShader(SavedHS, SavedHsInst, SavedHsInstCount);
	Context11->DSSetShader(SavedDS, SavedDsInst, SavedDsInstCount);

	if (SavedPsCb) SavedPsCb->Release();
	if (SavedPsSrv) SavedPsSrv->Release();
	if (SavedDSS) SavedDSS->Release();
	if (SavedBS) SavedBS->Release();
	if (SavedDsv) SavedDsv->Release();
	for (ID3D11RenderTargetView* Rtv : SavedRtvs)
	{
		if (Rtv) Rtv->Release();
	}
	if (SavedRS) SavedRS->Release();
	if (SavedIL) SavedIL->Release();
	if (SavedDS) SavedDS->Release();
	for (UINT i = 0; i < SavedDsInstCount; ++i)
	{
		if (SavedDsInst[i]) SavedDsInst[i]->Release();
	}
	if (SavedHS) SavedHS->Release();
	for (UINT i = 0; i < SavedHsInstCount; ++i)
	{
		if (SavedHsInst[i]) SavedHsInst[i]->Release();
	}
	if (SavedGS) SavedGS->Release();
	for (UINT i = 0; i < SavedGsInstCount; ++i)
	{
		if (SavedGsInst[i]) SavedGsInst[i]->Release();
	}
	if (SavedPS) SavedPS->Release();
	for (UINT i = 0; i < SavedPsInstCount; ++i)
	{
		if (SavedPsInst[i]) SavedPsInst[i]->Release();
	}
	if (SavedVS) SavedVS->Release();
	for (UINT i = 0; i < SavedVsInstCount; ++i)
	{
		if (SavedVsInst[i]) SavedVsInst[i]->Release();
	}

	return true;
}

bool DX12PresentBridge::ConvertHudless(ID3D11Texture2D* Src, const float GammaParams[4], const float ColorGrading[4])
{
	if (!Src || !HudlessRTV || !Device11)
	{
		return false;
	}

	D3D11_TEXTURE2D_DESC SrcDesc = {};
	Src->GetDesc(&SrcDesc);
	if (SrcDesc.Width != SurfaceWidth || SrcDesc.Height != SurfaceHeight)
	{
		return false;
	}

	D3D11_SHADER_RESOURCE_VIEW_DESC SrvDesc = {};
	SrvDesc.Format = SrcDesc.Format;
	SrvDesc.ViewDimension = D3D11_SRV_DIMENSION_TEXTURE2D;
	SrvDesc.Texture2D.MipLevels = 1;
	Microsoft::WRL::ComPtr<ID3D11ShaderResourceView> SrcSrv;
	if (FAILED(Device11->CreateShaderResourceView(Src, &SrvDesc, SrcSrv.GetAddressOf())))
	{
		return false;
	}

	ConvertHudlessCBData Cb = {};
	std::memcpy(Cb.ColorParams, GammaParams, sizeof(Cb.ColorParams));
	std::memcpy(Cb.ColorGrading, ColorGrading, sizeof(Cb.ColorGrading));
	return RunFullscreenConvert(SrcSrv.Get(), HudlessRTV.Get(), ConvertHudlessPS.Get(), SurfaceWidth, SurfaceHeight, Cb.ColorParams, sizeof(Cb));
}

bool DX12PresentBridge::ConvertDepth(ID3D11Texture2D* Src, u32 RenderWidth, u32 RenderHeight)
{
	if (!Src || !DepthPair.Tex11 || !DepthRTV || !Device11 || !Context11)
	{
		return false;
	}

	D3D11_TEXTURE2D_DESC SrcDesc = {};
	Src->GetDesc(&SrcDesc);
	if (SrcDesc.Width != RenderWidth || SrcDesc.Height != RenderHeight)
	{
		return false;
	}

	if (SrcDesc.Format == DXGI_FORMAT_R32_FLOAT)
	{
		Context11->CopyResource(DepthPair.Tex11.Get(), Src);
		return true;
	}

	const DXGI_FORMAT SrvFormat = ResolveDepthSrvFormat(SrcDesc.Format);
	if (SrvFormat == DXGI_FORMAT_UNKNOWN)
	{
		return false;
	}

	D3D11_SHADER_RESOURCE_VIEW_DESC SrvDesc = {};
	SrvDesc.Format = SrvFormat;
	SrvDesc.ViewDimension = D3D11_SRV_DIMENSION_TEXTURE2D;
	SrvDesc.Texture2D.MipLevels = 1;
	Microsoft::WRL::ComPtr<ID3D11ShaderResourceView> SrcSrv;
	if (FAILED(Device11->CreateShaderResourceView(Src, &SrvDesc, SrcSrv.GetAddressOf())))
	{
		return false;
	}

	return RunFullscreenConvert(SrcSrv.Get(), DepthRTV.Get(), ConvertDepthPS.Get(), RenderWidth, RenderHeight, nullptr, 0);
}

bool DX12PresentBridge::ConvertMotion(ID3D11Texture2D* Src, u32 RenderWidth, u32 RenderHeight)
{
	if (!Src || !MotionPair.Tex11 || !MotionRTV || !Device11 || !Context11)
	{
		return false;
	}

	D3D11_TEXTURE2D_DESC SrcDesc = {};
	Src->GetDesc(&SrcDesc);
	if (SrcDesc.Width != RenderWidth || SrcDesc.Height != RenderHeight)
	{
		return false;
	}

	if (SrcDesc.Format == DXGI_FORMAT_R16G16_FLOAT)
	{
		Context11->CopyResource(MotionPair.Tex11.Get(), Src);
		return true;
	}

	D3D11_SHADER_RESOURCE_VIEW_DESC SrvDesc = {};
	SrvDesc.Format = SrcDesc.Format;
	SrvDesc.ViewDimension = D3D11_SRV_DIMENSION_TEXTURE2D;
	SrvDesc.Texture2D.MipLevels = 1;
	Microsoft::WRL::ComPtr<ID3D11ShaderResourceView> SrcSrv;
	if (FAILED(Device11->CreateShaderResourceView(Src, &SrvDesc, SrcSrv.GetAddressOf())))
	{
		return false;
	}

	return RunFullscreenConvert(SrcSrv.Get(), MotionRTV.Get(), ConvertMotionPS.Get(), RenderWidth, RenderHeight, nullptr, 0);
}

bool DX12PresentBridge::AcquireSwapChainBackbuffers()
{
	ReleaseSwapChainBackbuffers();
	for (u32 i = 0; i < BufferCount; ++i)
	{
		const HRESULT Hr = SwapChain4->GetBuffer(i, IID_PPV_ARGS(SwapChainBuffers[i].GetAddressOf()));
		if (FAILED(Hr))
		{
			Msg("! [DX12Bridge] SwapChain4->GetBuffer(%u) failed (0x%08X)", i, u32(Hr));
			ReleaseSwapChainBackbuffers();
			return false;
		}
	}
	return true;
}

void DX12PresentBridge::ReleaseSwapChainBackbuffers()
{
	for (u32 i = 0; i < BufferCount; ++i)
	{
		SwapChainBuffers[i].Reset();
	}
}

void DX12PresentBridge::WaitForGpuIdle()
{
	if (!CommandQueue12 || !Fence12 || !FenceEvent)
	{
		return;
	}

	const UINT64 TargetValue = ++FenceValue;
	if (SUCCEEDED(CommandQueue12->Signal(Fence12.Get(), TargetValue)))
	{
		if (Fence12->GetCompletedValue() < TargetValue)
		{
			if (SUCCEEDED(Fence12->SetEventOnCompletion(TargetValue, FenceEvent)))
			{
				WaitForSingleObject(FenceEvent, 2000);
			}
		}
	}
}

void DX12PresentBridge::SubmitFrameInputs(const RHIFrameGenFrame& Frame)
{
	if (!Active)
	{
		return;
	}

	LatestFrame = Frame;
	const u32 RenderW = Frame.RenderWidth ? Frame.RenderWidth : SurfaceWidth;
	const u32 RenderH = Frame.RenderHeight ? Frame.RenderHeight : SurfaceHeight;
	if (!EnsureRenderSharedTextures(RenderW, RenderH))
	{
		HasFrameInputs = false;
		return;
	}

	const bool HudlessOk = ConvertHudless(static_cast<ID3D11Texture2D*>(Frame.HudlessColorTex), Frame.GammaParams, Frame.ColorGrading);
	const bool DepthOk = ConvertDepth(static_cast<ID3D11Texture2D*>(Frame.DepthTex), RenderW, RenderH);
	const bool MotionOk = ConvertMotion(static_cast<ID3D11Texture2D*>(Frame.MotionVectorsTex), RenderW, RenderH);
	HasFrameInputs = HudlessOk && DepthOk && MotionOk;
}

void DX12PresentBridge::BeginFrame()
{
	if (!Active)
	{
		return;
	}

	if (!SlActive)
	{
		LowLatency.OnFrameBegin(ps_r4_low_latency);
		return;
	}

	if (!g_SlFns.GetNewFrameToken || ActiveSlToken != nullptr)
	{
		return;
	}

	sl::FrameToken* Token = nullptr;
	const u32 FrameIdx = ++SlFrameIndex;
	if (g_SlFns.GetNewFrameToken(Token, &FrameIdx) == sl::Result::eOk && Token)
	{
		ActiveSlToken = Token;
		if (g_SlFns.ReflexSetOptions && ps_r4_low_latency != LastSlReflexMode)
		{
			LastSlReflexMode = ps_r4_low_latency;
			sl::ReflexOptions ReflexOpts = {};
			ReflexOpts.mode = (ps_r4_low_latency >= 2) ? sl::ReflexMode::eLowLatencyWithBoost : sl::ReflexMode::eLowLatency;
			g_SlFns.ReflexSetOptions(ReflexOpts);
		}
		if (g_SlFns.ReflexSleep)
		{
			g_SlFns.ReflexSleep(*Token);
		}
		if (g_SlFns.PCLSetMarker)
		{
			g_SlFns.PCLSetMarker(sl::PCLMarker::eSimulationStart, *Token);
		}
	}
}

void DX12PresentBridge::MarkSimulationEnd()
{
	if (!Active)
	{
		return;
	}

	if (SlActive)
	{
		if (ActiveSlToken && g_SlFns.PCLSetMarker)
		{
			g_SlFns.PCLSetMarker(sl::PCLMarker::eSimulationEnd, *static_cast<sl::FrameToken*>(ActiveSlToken));
		}
		return;
	}

	LowLatency.OnSimulationEnd();
}

void DX12PresentBridge::MarkRenderSubmitStart()
{
	if (!Active)
	{
		return;
	}

	if (SlActive)
	{
		if (ActiveSlToken && g_SlFns.PCLSetMarker)
		{
			g_SlFns.PCLSetMarker(sl::PCLMarker::eRenderSubmitStart, *static_cast<sl::FrameToken*>(ActiveSlToken));
		}
		return;
	}

	LowLatency.OnRenderSubmitStart();
}

void DX12PresentBridge::MarkRenderSubmitEnd()
{
	if (!Active)
	{
		return;
	}

	if (SlActive)
	{
		if (ActiveSlToken && g_SlFns.PCLSetMarker)
		{
			g_SlFns.PCLSetMarker(sl::PCLMarker::eRenderSubmitEnd, *static_cast<sl::FrameToken*>(ActiveSlToken));
		}
		return;
	}

	LowLatency.OnRenderSubmitEnd();
}

void DX12PresentBridge::Present(bool VSync, bool TearingSupported)
{
	if (!Active)
	{
		return;
	}

	// Signal DX11 work completion before DX12 reads the shared backbuffer.
	const UINT64 D3D11DoneValue = ++FenceValue;
	Context11->Signal(Fence11.Get(), D3D11DoneValue);
	Context11->Flush();
	CommandQueue12->Wait(Fence12.Get(), D3D11DoneValue);

	const UINT BackbufferIndex = SwapChain4->GetCurrentBackBufferIndex();
	if (FrameFenceValues[BackbufferIndex] != 0 && Fence12->GetCompletedValue() < FrameFenceValues[BackbufferIndex])
	{
		if (SUCCEEDED(Fence12->SetEventOnCompletion(FrameFenceValues[BackbufferIndex], FenceEvent)))
		{
			WaitForSingleObject(FenceEvent, 2000);
		}
	}

	CommandAllocators[BackbufferIndex]->Reset();
	CommandList->Reset(CommandAllocators[BackbufferIndex].Get(), nullptr);

	ID3D12Resource* DstBuffer = SwapChainBuffers[BackbufferIndex].Get();
	RecordBarrier(CommandList.Get(), SharedBackbuffer12.Get(), D3D12_RESOURCE_STATE_COMMON, D3D12_RESOURCE_STATE_COPY_SOURCE);
	RecordBarrier(CommandList.Get(), DstBuffer, D3D12_RESOURCE_STATE_PRESENT, D3D12_RESOURCE_STATE_COPY_DEST);

	CommandList->CopyResource(DstBuffer, SharedBackbuffer12.Get());

	RecordBarrier(CommandList.Get(), SharedBackbuffer12.Get(), D3D12_RESOURCE_STATE_COPY_SOURCE, D3D12_RESOURCE_STATE_COMMON);
	RecordBarrier(CommandList.Get(), DstBuffer, D3D12_RESOURCE_STATE_COPY_DEST, D3D12_RESOURCE_STATE_PRESENT);

	sl::FrameToken* SlToken = nullptr;
	LastGenerating = false;
	EffectiveMultiplier = 1;

	if (SlActive && g_SlFns.GetNewFrameToken && g_SlFns.SetConstants && g_SlFns.DLSSGSetOptions && g_SlFns.SetTagForFrame)
	{
		sl::FrameToken* Token = static_cast<sl::FrameToken*>(ActiveSlToken);
		ActiveSlToken = nullptr;
		if (!Token)
		{
			const u32 FrameIdx = ++SlFrameIndex;
			if (g_SlFns.GetNewFrameToken(Token, &FrameIdx) != sl::Result::eOk)
			{
				Token = nullptr;
			}
		}
		if (Token)
		{
			SlToken = Token;

			const sl::ViewportHandle Viewport(0);
			const bool EnableFg = HasFrameInputs && !LatestFrame.InMenuOrLoading;
			const u32 RenderW = LatestFrame.RenderWidth ? LatestFrame.RenderWidth : SurfaceWidth;
			const u32 RenderH = LatestFrame.RenderHeight ? LatestFrame.RenderHeight : SurfaceHeight;

			sl::Constants Consts = {};
			std::memcpy(&Consts.cameraViewToClip, LatestFrame.Proj, sizeof(Consts.cameraViewToClip));
			std::memcpy(&Consts.clipToCameraView, LatestFrame.InvProj, sizeof(Consts.clipToCameraView));
			std::memcpy(&Consts.clipToPrevClip, LatestFrame.ClipToPrevClip, sizeof(Consts.clipToPrevClip));
			float PrevToClip[16] = {};
			if (InvertMatrix4x4(LatestFrame.ClipToPrevClip, PrevToClip))
			{
				std::memcpy(&Consts.prevClipToClip, PrevToClip, sizeof(Consts.prevClipToClip));
			}
			else
			{
				const float Identity[16] = {
					1.0f, 0.0f, 0.0f, 0.0f,
					0.0f, 1.0f, 0.0f, 0.0f,
					0.0f, 0.0f, 1.0f, 0.0f,
					0.0f, 0.0f, 0.0f, 1.0f
				};
				std::memcpy(&Consts.prevClipToClip, Identity, sizeof(Consts.prevClipToClip));
			}
			Consts.cameraPinholeOffset = { 0.0f, 0.0f };
			Consts.jitterOffset = { LatestFrame.JitterX, LatestFrame.JitterY };
			Consts.mvecScale = { -0.5f, 0.5f };
			Consts.cameraPos = { LatestFrame.CameraPosition[0], LatestFrame.CameraPosition[1], LatestFrame.CameraPosition[2] };
			Consts.cameraUp = { LatestFrame.CameraUp[0], LatestFrame.CameraUp[1], LatestFrame.CameraUp[2] };
			Consts.cameraRight = { LatestFrame.CameraRight[0], LatestFrame.CameraRight[1], LatestFrame.CameraRight[2] };
			Consts.cameraFwd = { LatestFrame.CameraForward[0], LatestFrame.CameraForward[1], LatestFrame.CameraForward[2] };
			Consts.cameraNear = LatestFrame.NearPlane;
			Consts.cameraFar = LatestFrame.FarPlane;
			Consts.cameraFOV = LatestFrame.FovY;
			Consts.cameraAspectRatio = RenderH ? (static_cast<float>(RenderW) / static_cast<float>(RenderH)) : 1.0f;
			Consts.depthInverted = sl::Boolean::eFalse;
			Consts.cameraMotionIncluded = sl::Boolean::eTrue;
			Consts.motionVectors3D = sl::Boolean::eFalse;
			Consts.reset = LatestFrame.CameraReset ? sl::Boolean::eTrue : sl::Boolean::eFalse;
			Consts.motionVectorsJittered = LatestFrame.MotionVectorsJittered ? sl::Boolean::eTrue : sl::Boolean::eFalse;
			Consts.motionVectorsDilated = sl::Boolean::eFalse;
			g_SlFns.SetConstants(Consts, *Token, Viewport);

			sl::DLSSGOptions DlssgOpts = {};
			DlssgOpts.mode = EnableFg ? sl::DLSSGMode::eOn : sl::DLSSGMode::eOff;
			DlssgOpts.flags = sl::DLSSGFlags::eRetainResourcesWhenOff;
			if (!SlMaxFramesQueried && g_SlFns.DLSSGGetState)
			{
				sl::DLSSGState DlssgState = {};
				if (g_SlFns.DLSSGGetState(Viewport, DlssgState, &DlssgOpts) == sl::Result::eOk && DlssgState.numFramesToGenerateMax > 0)
				{
					SlMaxFramesToGenerate = DlssgState.numFramesToGenerateMax;
				}
				SlMaxFramesQueried = true;
			}
			const u32 DesiredGen = u32(std::max<int>(int(ps_r4_framegen_mult) - 1, 1));
			DlssgOpts.numFramesToGenerate = std::clamp<u32>(DesiredGen, 1u, std::max<u32>(1u, SlMaxFramesToGenerate));
			g_SlFns.DLSSGSetOptions(Viewport, DlssgOpts);

			if (EnableFg)
			{
				sl::Resource DepthRes(sl::ResourceType::eTex2d, SharedDepth12.Get(), D3D12_RESOURCE_STATE_COMMON);
				sl::Resource MvecRes(sl::ResourceType::eTex2d, SharedMotion12.Get(), D3D12_RESOURCE_STATE_COMMON);
				sl::Resource HudlessRes(sl::ResourceType::eTex2d, SharedHudless12.Get(), D3D12_RESOURCE_STATE_COMMON);
				DepthRes.width = RenderW;
				DepthRes.height = RenderH;
				DepthRes.nativeFormat = DXGI_FORMAT_R32_FLOAT;
				MvecRes.width = RenderW;
				MvecRes.height = RenderH;
				MvecRes.nativeFormat = DXGI_FORMAT_R16G16_FLOAT;
				HudlessRes.width = SurfaceWidth;
				HudlessRes.height = SurfaceHeight;
				HudlessRes.nativeFormat = DXGI_FORMAT_B8G8R8A8_UNORM;

				const sl::Extent RenderExtent{ 0, 0, RenderW, RenderH };
				const sl::Extent DisplayExtent{ 0, 0, SurfaceWidth, SurfaceHeight };
				sl::ResourceTag Tags[4] = {
					{ &DepthRes, sl::kBufferTypeDepth, sl::ResourceLifecycle::eValidUntilPresent, &RenderExtent },
					{ &MvecRes, sl::kBufferTypeMotionVectors, sl::ResourceLifecycle::eValidUntilPresent, &RenderExtent },
					{ &HudlessRes, sl::kBufferTypeHUDLessColor, sl::ResourceLifecycle::eValidUntilPresent, &DisplayExtent },
					{ nullptr, sl::kBufferTypeBackbuffer, sl::ResourceLifecycle{}, &DisplayExtent },
				};
				g_SlFns.SetTagForFrame(*Token, Viewport, Tags, 4, CommandList.Get());
				LastGenerating = true;
				EffectiveMultiplier = 1u + DlssgOpts.numFramesToGenerate;
			}
		}
	}
	else if (FfxFgContext && g_FfxFns.Configure && g_FfxFns.Dispatch)
	{
		ffxConfigureDescFrameGeneration Cfg = {};
		Cfg.header.type = FFX_API_CONFIGURE_DESC_TYPE_FRAMEGENERATION;
		Cfg.swapChain = SwapChain4.Get();
		Cfg.frameGenerationEnabled = HasFrameInputs && !LatestFrame.InMenuOrLoading;
		Cfg.allowAsyncWorkloads = false;
		Cfg.HUDLessColor = ffxApiGetResourceDX12(SharedHudless12.Get(), FFX_API_RESOURCE_STATE_COMMON);
		Cfg.flags = 0;
		Cfg.generationRect = { 0, 0, static_cast<int32_t>(SurfaceWidth), static_cast<int32_t>(SurfaceHeight) };
		Cfg.frameID = ++FfxFrameId;
		g_FfxFns.Configure(&FfxFgContext, &Cfg.header);

		if (Cfg.frameGenerationEnabled)
		{
			const u32 RenderW = LatestFrame.RenderWidth ? LatestFrame.RenderWidth : SurfaceWidth;
			const u32 RenderH = LatestFrame.RenderHeight ? LatestFrame.RenderHeight : SurfaceHeight;

			ffxDispatchDescFrameGenerationPrepareV2 Prep = {};
			Prep.header.type = FFX_API_DISPATCH_DESC_TYPE_FRAMEGENERATION_PREPARE_V2;
			Prep.frameID = Cfg.frameID;
			Prep.flags = 0;
			Prep.commandList = CommandList.Get();
			Prep.renderSize = { RenderW, RenderH };
			Prep.jitterOffset = { LatestFrame.JitterX, LatestFrame.JitterY };
			Prep.motionVectorScale = { -0.5f * static_cast<float>(RenderW), 0.5f * static_cast<float>(RenderH) };
			Prep.frameTimeDelta = LatestFrame.DeltaTimeMs;
			Prep.reset = LatestFrame.CameraReset;
			Prep.cameraNear = LatestFrame.NearPlane;
			Prep.cameraFar = LatestFrame.FarPlane;
			Prep.cameraFovAngleVertical = LatestFrame.FovY;
			Prep.viewSpaceToMetersFactor = 1.0f;
			Prep.depth = ffxApiGetResourceDX12(SharedDepth12.Get(), FFX_API_RESOURCE_STATE_COMMON);
			Prep.motionVectors = ffxApiGetResourceDX12(SharedMotion12.Get(), FFX_API_RESOURCE_STATE_COMMON);
			for (u32 i = 0; i < 3; ++i)
			{
				Prep.cameraPosition[i] = LatestFrame.CameraPosition[i];
				Prep.cameraUp[i] = LatestFrame.CameraUp[i];
				Prep.cameraRight[i] = LatestFrame.CameraRight[i];
				Prep.cameraForward[i] = LatestFrame.CameraForward[i];
			}
			g_FfxFns.Dispatch(&FfxFgContext, &Prep.header);
			LastGenerating = true;
			EffectiveMultiplier = 2u;
		}
	}

	CommandList->Close();
	ID3D12CommandList* Lists[] = { CommandList.Get() };
	CommandQueue12->ExecuteCommandLists(1, Lists);

	UINT PresentFlags = 0;
	if (!VSync && TearingSupported && TearingEnabled)
	{
		PresentFlags |= DXGI_PRESENT_ALLOW_TEARING;
	}
	if (SlToken && g_SlFns.PCLSetMarker)
	{
		g_SlFns.PCLSetMarker(sl::PCLMarker::ePresentStart, *SlToken);
	}
	else if (!SlActive)
	{
		LowLatency.OnPresentStart();
	}
	SwapChain4->Present(VSync ? 1 : 0, PresentFlags);
	if (SlToken && g_SlFns.PCLSetMarker)
	{
		g_SlFns.PCLSetMarker(sl::PCLMarker::ePresentEnd, *SlToken);
	}
	else if (!SlActive)
	{
		LowLatency.OnPresentEnd();
	}

	const UINT64 D3D12DoneValue = ++FenceValue;
	CommandQueue12->Signal(Fence12.Get(), D3D12DoneValue);
	FrameFenceValues[BackbufferIndex] = D3D12DoneValue;
	Context11->Wait(Fence11.Get(), D3D12DoneValue);
}

bool DX12PresentBridge::Resize(u32 Width, u32 Height)
{
	if (!Active || Width == 0 || Height == 0)
	{
		return false;
	}

	WaitForGpuIdle();
	if (SlActive && g_SlFns.DLSSGSetOptions)
	{
		sl::DLSSGOptions OffOpts = {};
		OffOpts.mode = sl::DLSSGMode::eOff;
		g_SlFns.DLSSGSetOptions(sl::ViewportHandle(0), OffOpts);
	}
	if (SlActive && g_SlFns.FreeResources)
	{
		g_SlFns.FreeResources(sl::kFeatureDLSS_G, sl::ViewportHandle(0));
	}
	DestroyFfxFrameGenContext();
	ReleaseRenderSharedTextures();
	ReleaseDisplaySharedTextures();
	ReleaseSwapChainBackbuffers();

	const UINT Flags = TearingEnabled ? DXGI_SWAP_CHAIN_FLAG_ALLOW_TEARING : 0;
	const HRESULT Hr = SwapChain4->ResizeBuffers(BufferCount, Width, Height, DXGI_FORMAT_B8G8R8A8_UNORM, Flags);
	if (FAILED(Hr))
	{
		Msg("! [DX12Bridge] ResizeBuffers(%ux%u) failed (0x%08X)", Width, Height, u32(Hr));
		Active = false;
		return false;
	}

	if (!AcquireSwapChainBackbuffers() || !CreateDisplaySharedTextures(Width, Height) || !EnsureRenderSharedTextures(Width, Height))
	{
		Active = false;
		return false;
	}

	SurfaceWidth = Width;
	SurfaceHeight = Height;
	SlMaxFramesQueried = false;
	SlMaxFramesToGenerate = 1u;
	if (FfxSwapChainContext && !CreateFfxFrameGenContext())
	{
		Msg("! [DX12Bridge] AMD FidelityFX FG recreate failed after resize (%ux%u)", Width, Height);
	}
	for (u32 i = 0; i < BufferCount; ++i)
	{
		FrameFenceValues[i] = 0;
	}
	return true;
}

bool DX12PresentBridge::LoadFidelityFX()
{
	if (FfxLoaderModule)
	{
		return true;
	}

	FfxLoaderModule = LoadLibraryW(L"amd_fidelityfx_loader_dx12.dll");
	if (!FfxLoaderModule)
	{
		Msg("! [DX12Bridge] amd_fidelityfx_loader_dx12.dll not found (err=%lu), falling back to DX12 passthrough", GetLastError());
		return false;
	}

	ffxLoadFunctions(&g_FfxFns, FfxLoaderModule);
	if (!g_FfxFns.CreateContext || !g_FfxFns.DestroyContext || !g_FfxFns.Configure || !g_FfxFns.Query || !g_FfxFns.Dispatch)
	{
		Msg("! [DX12Bridge] amd_fidelityfx_loader_dx12.dll missing required exports");
		UnloadFidelityFX();
		return false;
	}

	return true;
}

void DX12PresentBridge::UnloadFidelityFX()
{
	g_FfxFns = {};
	if (FfxLoaderModule)
	{
		FreeLibrary(FfxLoaderModule);
		FfxLoaderModule = nullptr;
	}
}

bool DX12PresentBridge::CreateFfxFrameGenContext()
{
	if (!g_FfxFns.CreateContext || !Device12 || SurfaceWidth == 0 || SurfaceHeight == 0)
	{
		return false;
	}

	DestroyFfxFrameGenContext();

	ffxCreateBackendDX12Desc BackendDesc = {};
	BackendDesc.header.type = FFX_API_CREATE_CONTEXT_DESC_TYPE_BACKEND_DX12;
	BackendDesc.device = Device12.Get();

	ffxCreateContextDescFrameGenerationVersion VersionDesc = {};
	VersionDesc.header.type = FFX_API_CREATE_CONTEXT_DESC_TYPE_FRAMEGENERATION_VERSION;
	VersionDesc.header.pNext = &BackendDesc.header;
	VersionDesc.version = FFX_FRAMEGENERATION_VERSION;

	ffxCreateContextDescFrameGeneration FgDesc = {};
	FgDesc.header.type = FFX_API_CREATE_CONTEXT_DESC_TYPE_FRAMEGENERATION;
	FgDesc.header.pNext = &VersionDesc.header;
	FgDesc.flags = 0;
	FgDesc.displaySize = { SurfaceWidth, SurfaceHeight };
	FgDesc.maxRenderSize = { SurfaceWidth, SurfaceHeight };
	FgDesc.backBufferFormat = FFX_API_SURFACE_FORMAT_B8G8R8A8_UNORM;

	const ffxReturnCode_t Ret = g_FfxFns.CreateContext(&FfxFgContext, &FgDesc.header, nullptr);
	if (Ret != FFX_API_RETURN_OK || !FfxFgContext)
	{
		Msg("! [DX12Bridge] AMD FidelityFX FG init failed (ret=%u)", Ret);
		FfxFgContext = nullptr;
		return false;
	}

	return true;
}

void DX12PresentBridge::DestroyFfxFrameGenContext()
{
	if (FfxFgContext && g_FfxFns.DestroyContext)
	{
		g_FfxFns.DestroyContext(&FfxFgContext, nullptr);
	}
	FfxFgContext = nullptr;
}

bool DX12PresentBridge::LoadStreamline()
{
	if (SlInterposerModule)
	{
		return true;
	}

	SlInterposerModule = LoadLibraryW(L"sl.interposer.dll");
	if (!SlInterposerModule)
	{
		Msg("! [DX12Bridge] sl.interposer.dll not found (err=%lu)", GetLastError());
		return false;
	}

	g_SlFns.Init = reinterpret_cast<PFun_slInit*>(GetProcAddress(SlInterposerModule, "slInit"));
	g_SlFns.Shutdown = reinterpret_cast<PFun_slShutdown*>(GetProcAddress(SlInterposerModule, "slShutdown"));
	g_SlFns.IsFeatureSupported = reinterpret_cast<PFun_slIsFeatureSupported*>(GetProcAddress(SlInterposerModule, "slIsFeatureSupported"));
	g_SlFns.GetFeatureFunction = reinterpret_cast<PFun_slGetFeatureFunction*>(GetProcAddress(SlInterposerModule, "slGetFeatureFunction"));
	g_SlFns.SetConstants = reinterpret_cast<PFun_slSetConstants*>(GetProcAddress(SlInterposerModule, "slSetConstants"));
	g_SlFns.SetTagForFrame = reinterpret_cast<PFun_slSetTagForFrame*>(GetProcAddress(SlInterposerModule, "slSetTagForFrame"));
	g_SlFns.GetNewFrameToken = reinterpret_cast<PFun_slGetNewFrameToken*>(GetProcAddress(SlInterposerModule, "slGetNewFrameToken"));
	g_SlFns.UpgradeInterface = reinterpret_cast<PFun_slUpgradeInterface*>(GetProcAddress(SlInterposerModule, "slUpgradeInterface"));
	g_SlFns.GetNativeInterface = reinterpret_cast<PFun_slGetNativeInterface*>(GetProcAddress(SlInterposerModule, "slGetNativeInterface"));
	g_SlFns.SetD3DDevice = reinterpret_cast<PFun_slSetD3DDevice*>(GetProcAddress(SlInterposerModule, "slSetD3DDevice"));
	g_SlFns.FreeResources = reinterpret_cast<PFun_slFreeResources*>(GetProcAddress(SlInterposerModule, "slFreeResources"));

	if (!g_SlFns.Init || !g_SlFns.Shutdown || !g_SlFns.IsFeatureSupported || !g_SlFns.GetFeatureFunction ||
		!g_SlFns.SetConstants || !g_SlFns.SetTagForFrame || !g_SlFns.GetNewFrameToken ||
		!g_SlFns.UpgradeInterface || !g_SlFns.SetD3DDevice || !g_SlFns.FreeResources)
	{
		Msg("! [DX12Bridge] sl.interposer.dll missing required exports");
		UnloadStreamline();
		return false;
	}

	return true;
}

void DX12PresentBridge::UnloadStreamline()
{
	g_SlFns = {};
	if (SlInterposerModule)
	{
		FreeLibrary(SlInterposerModule);
		SlInterposerModule = nullptr;
	}
}

bool DX12PresentBridge::InitStreamline(IDXGIAdapter* Adapter, Microsoft::WRL::ComPtr<IDXGIFactory4>& InOutFactory4, const D3D12_COMMAND_QUEUE_DESC& QueueDesc)
{
	if (!LoadStreamline())
	{
		return false;
	}

	wchar_t PluginDirBuf[MAX_PATH] = {};
	const wchar_t* PluginDirPtr = nullptr;
	const DWORD PathLen = GetModuleFileNameW(SlInterposerModule, PluginDirBuf, MAX_PATH);
	if (PathLen > 0 && PathLen < MAX_PATH)
	{
		wchar_t* LastSlash = std::wcsrchr(PluginDirBuf, L'\\');
		if (!LastSlash)
		{
			LastSlash = std::wcsrchr(PluginDirBuf, L'/');
		}
		if (LastSlash)
		{
			*LastSlash = L'\0';
			PluginDirPtr = PluginDirBuf;
		}
	}

	const sl::Feature Features[] = { sl::kFeaturePCL, sl::kFeatureReflex, sl::kFeatureDLSS_G };
	sl::Preferences Pref = {};
	Pref.applicationId = 231313132;
	Pref.showConsole = false;
	Pref.logLevel = sl::LogLevel::eDefault;
	Pref.logMessageCallback = &SlLogCallback;
	if (PluginDirPtr)
	{
		Pref.pathsToPlugins = &PluginDirPtr;
		Pref.numPathsToPlugins = 1;
	}
	Pref.flags = sl::PreferenceFlags::eDisableCLStateTracking |
		sl::PreferenceFlags::eUseManualHooking |
		sl::PreferenceFlags::eUseFrameBasedResourceTagging;
	Pref.featuresToLoad = Features;
	Pref.numFeaturesToLoad = static_cast<uint32_t>(std::size(Features));
	Pref.renderAPI = sl::RenderAPI::eD3D12;

	const sl::Result InitRes = g_SlFns.Init(Pref, sl::kSDKVersion);
	if (InitRes != sl::Result::eOk)
	{
		Msg("! [DX12Bridge] slInit failed (res=%d)", static_cast<int>(InitRes));
		return false;
	}
	SlInitialized = true;

	DXGI_ADAPTER_DESC AdapterDesc = {};
	Adapter->GetDesc(&AdapterDesc);
	sl::AdapterInfo AdapterInfo = {};
	AdapterInfo.deviceLUID = reinterpret_cast<uint8_t*>(&AdapterDesc.AdapterLuid);
	AdapterInfo.deviceLUIDSizeInBytes = sizeof(AdapterDesc.AdapterLuid);

	const sl::Result SupportRes = g_SlFns.IsFeatureSupported(sl::kFeatureDLSS_G, AdapterInfo);
	if (SupportRes != sl::Result::eOk)
	{
		Msg("* [DX12Bridge] NVIDIA DLSS-G not supported on this adapter (res=%d)", static_cast<int>(SupportRes));
		return false;
	}

	const sl::Result SetDevRes = g_SlFns.SetD3DDevice(Device12.Get());
	if (SetDevRes != sl::Result::eOk)
	{
		Msg("! [DX12Bridge] slSetD3DDevice failed (res=%d)", static_cast<int>(SetDevRes));
		return false;
	}

	sl::Result FnRes = g_SlFns.GetFeatureFunction(sl::kFeatureDLSS_G, "slDLSSGSetOptions", reinterpret_cast<void*&>(g_SlFns.DLSSGSetOptions));
	if (FnRes != sl::Result::eOk || !g_SlFns.DLSSGSetOptions)
	{
		Msg("! [DX12Bridge] Failed to resolve slDLSSGSetOptions (res=%d)", static_cast<int>(FnRes));
		return false;
	}
	FnRes = g_SlFns.GetFeatureFunction(sl::kFeatureDLSS_G, "slDLSSGGetState", reinterpret_cast<void*&>(g_SlFns.DLSSGGetState));
	if (FnRes != sl::Result::eOk)
	{
		Msg("! [DX12Bridge] Failed to resolve slDLSSGGetState (res=%d)", static_cast<int>(FnRes));
	}
	FnRes = g_SlFns.GetFeatureFunction(sl::kFeatureReflex, "slReflexSetOptions", reinterpret_cast<void*&>(g_SlFns.ReflexSetOptions));
	if (FnRes != sl::Result::eOk)
	{
		Msg("! [DX12Bridge] Failed to resolve slReflexSetOptions (res=%d)", static_cast<int>(FnRes));
	}
	FnRes = g_SlFns.GetFeatureFunction(sl::kFeatureReflex, "slReflexSleep", reinterpret_cast<void*&>(g_SlFns.ReflexSleep));
	if (FnRes != sl::Result::eOk)
	{
		Msg("! [DX12Bridge] Failed to resolve slReflexSleep (res=%d)", static_cast<int>(FnRes));
	}
	FnRes = g_SlFns.GetFeatureFunction(sl::kFeaturePCL, "slPCLSetMarker", reinterpret_cast<void*&>(g_SlFns.PCLSetMarker));
	if (FnRes != sl::Result::eOk)
	{
		Msg("! [DX12Bridge] Failed to resolve slPCLSetMarker (res=%d)", static_cast<int>(FnRes));
	}

	// slUpgradeInterface transfers ownership without AddRef.
	ID3D12Device* RawDev = Device12.Get();
	RawDev->AddRef();
	void* DevVoid = RawDev;
	const sl::Result UpgDevRes = g_SlFns.UpgradeInterface(&DevVoid);
	SlProxyDevice12.Attach(static_cast<ID3D12Device*>(DevVoid));
	if (UpgDevRes != sl::Result::eOk || !SlProxyDevice12)
	{
		Msg("! [DX12Bridge] slUpgradeInterface(ID3D12Device) failed (res=%d)", static_cast<int>(UpgDevRes));
		return false;
	}

	const HRESULT QueueHr = SlProxyDevice12->CreateCommandQueue(&QueueDesc, IID_PPV_ARGS(CommandQueue12.GetAddressOf()));
	if (FAILED(QueueHr))
	{
		Msg("! [DX12Bridge] SlProxyDevice12->CreateCommandQueue failed (0x%08X)", u32(QueueHr));
		return false;
	}

	IDXGIFactory4* RawFac = InOutFactory4.Detach();
	void* FacVoid = RawFac;
	const sl::Result UpgFacRes = g_SlFns.UpgradeInterface(&FacVoid);
	InOutFactory4.Attach(static_cast<IDXGIFactory4*>(FacVoid));
	if (UpgFacRes != sl::Result::eOk || !InOutFactory4)
	{
		Msg("! [DX12Bridge] slUpgradeInterface(IDXGIFactory4) failed (res=%d)", static_cast<int>(UpgFacRes));
		CommandQueue12.Reset();
		return false;
	}

	if (g_SlFns.ReflexSetOptions)
	{
		LastSlReflexMode = ps_r4_low_latency;
		sl::ReflexOptions ReflexOpts = {};
		ReflexOpts.mode = (ps_r4_low_latency >= 2) ? sl::ReflexMode::eLowLatencyWithBoost : sl::ReflexMode::eLowLatency;
		g_SlFns.ReflexSetOptions(ReflexOpts);
	}

	SlActive = true;
	Msg("* [DX12Bridge] NVIDIA Streamline DLSS-G + Reflex active (mult=%ux)", std::clamp<u32>(ps_r4_framegen_mult, 2, 4));
	return true;
}

RHIFrameGenStatus DX12PresentBridge::GetStatus() const
{
	ERHIFrameGenBackend Backend = ERHIFrameGenBackend::None;
	ERHILowLatencyBackend LlBackend = (ps_r4_low_latency > 0) ? LowLatency.GetBackend() : ERHILowLatencyBackend::None;
	if (SlActive)
	{
		Backend = ERHIFrameGenBackend::DLSS;
		LlBackend = ERHILowLatencyBackend::Reflex;
	}
	else if (FfxFgContext)
	{
		Backend = ERHIFrameGenBackend::FSR;
	}

	RHIFrameGenStatus Status = {};
	Status.BridgeActive = Active;
	Status.Generating = LastGenerating;
	Status.Backend = Backend;
	Status.LowLatencyBackend = LlBackend;
	Status.Multiplier = LastGenerating ? EffectiveMultiplier : 1u;
	return Status;
}

void DX12PresentBridge::ShutdownStreamline()
{
	SlActive = false;
	SlFrameIndex = 0;
	ActiveSlToken = nullptr;
	SlMaxFramesToGenerate = 1u;
	SlMaxFramesQueried = false;
	if (SlInitialized && g_SlFns.Shutdown)
	{
		g_SlFns.Shutdown();
	}
	SlInitialized = false;
}

void DX12PresentBridge::Shutdown()
{
	Active = false;
	HasFrameInputs = false;

	if (Device12 && CommandQueue12 && Fence12 && FenceEvent)
	{
		WaitForGpuIdle();
	}

	if (SlActive && g_SlFns.DLSSGSetOptions)
	{
		sl::DLSSGOptions OffOpts = {};
		OffOpts.mode = sl::DLSSGMode::eOff;
		g_SlFns.DLSSGSetOptions(sl::ViewportHandle(0), OffOpts);
	}
	if (SlActive && g_SlFns.FreeResources)
	{
		g_SlFns.FreeResources(sl::kFeatureDLSS_G, sl::ViewportHandle(0));
	}

	DestroyFfxFrameGenContext();
	if (FfxSwapChainContext && g_FfxFns.DestroyContext)
	{
		g_FfxFns.DestroyContext(&FfxSwapChainContext, nullptr);
		FfxSwapChainContext = nullptr;
	}
	UnloadFidelityFX();

	ReleaseConvertResources();
	ReleaseRenderSharedTextures();
	ReleaseDisplaySharedTextures();
	ReleaseSwapChainBackbuffers();

	CommandList.Reset();
	for (u32 i = 0; i < BufferCount; ++i)
	{
		CommandAllocators[i].Reset();
		FrameFenceValues[i] = 0;
	}

	if (FenceEvent)
	{
		CloseHandle(FenceEvent);
		FenceEvent = nullptr;
	}

	Fence11.Reset();
	if (FenceSharedHandle)
	{
		CloseHandle(FenceSharedHandle);
		FenceSharedHandle = nullptr;
	}
	Fence12.Reset();
	LowLatency.Shutdown();
	ShutdownStreamline();
	LastSlReflexMode = u32(-1);
	SwapChain4.Reset();
	CommandQueue12.Reset();
	SlProxyDevice12.Reset();
	Device12.Reset();
	Context11.Reset();
	Device11.Reset();
	UnloadStreamline();
	LastGenerating = false;
	EffectiveMultiplier = 1;

	if (D3D12Module)
	{
		FreeLibrary(D3D12Module);
		D3D12Module = nullptr;
	}

	TargetWindow = nullptr;
	SurfaceWidth = 0;
	SurfaceHeight = 0;
	TearingEnabled = false;
}

#endif // IXR_WINDOWS
