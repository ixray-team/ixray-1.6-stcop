#pragma once

#include "../RHI.h"

#ifdef IXR_WINDOWS

#include <d3d11_4.h>
#include <d3d12.h>
#include <dxgi1_6.h>
#include <wrl/client.h>
#include "LowLatencyManager.h"

class DX12PresentBridge final
{
public:
	static constexpr u32 BufferCount = 3;

	DX12PresentBridge() = default;
	~DX12PresentBridge();

	DX12PresentBridge(const DX12PresentBridge&) = delete;
	DX12PresentBridge& operator=(const DX12PresentBridge&) = delete;

	bool Initialize(ID3D11Device* D3D11Device, ID3D11DeviceContext* D3D11Context, HWND Window, u32 Width, u32 Height, bool TearingSupported);
	void Shutdown();
	bool Resize(u32 Width, u32 Height);

	void BeginFrame();
	void MarkSimulationEnd();
	void MarkRenderSubmitStart();
	void MarkRenderSubmitEnd();
	void SubmitFrameInputs(const RHIFrameGenFrame& Frame);
	void Present(bool VSync, bool TearingSupported);

	bool IsActive() const { return Active; }
	RHIFrameGenStatus GetStatus() const;
	ID3D11Texture2D* GetDX11Backbuffer() const { return SharedBackbuffer11.Get(); }

	ID3D12Device* GetDevice12() const { return Device12.Get(); }
	ID3D12CommandQueue* GetCommandQueue12() const { return CommandQueue12.Get(); }
	IDXGISwapChain4* GetSwapChain4() const { return SwapChain4.Get(); }
	ID3D12Resource* GetSharedBackbuffer12() const { return SharedBackbuffer12.Get(); }
	ID3D12Resource* GetSharedHudless12() const { return SharedHudless12.Get(); }
	ID3D12Resource* GetSharedDepth12() const { return SharedDepth12.Get(); }
	ID3D12Resource* GetSharedMotion12() const { return SharedMotion12.Get(); }
	const RHIFrameGenFrame& GetLatestFrame() const { return LatestFrame; }
	u32 GetWidth() const { return SurfaceWidth; }
	u32 GetHeight() const { return SurfaceHeight; }

private:
	struct SharedTexturePair
	{
		Microsoft::WRL::ComPtr<ID3D12Resource> Tex12;
		Microsoft::WRL::ComPtr<ID3D11Texture2D> Tex11;
		HANDLE SharedHandle = nullptr;

		void Reset();
	};

	bool CreateSharedTexture(DXGI_FORMAT Format, u32 Width, u32 Height, D3D12_RESOURCE_FLAGS Flags, SharedTexturePair& OutPair);
	bool CreateDisplaySharedTextures(u32 Width, u32 Height);
	void ReleaseDisplaySharedTextures();
	bool EnsureRenderSharedTextures(u32 RenderWidth, u32 RenderHeight);
	void ReleaseRenderSharedTextures();
	bool InitConvertResources();
	void ReleaseConvertResources();
	bool RunFullscreenConvert(ID3D11ShaderResourceView* SrcSrv, ID3D11RenderTargetView* DstRtv, ID3D11PixelShader* Ps, u32 Width, u32 Height, const float* CbData, u32 CbSize);
	bool ConvertHudless(ID3D11Texture2D* Src, const float GammaParams[4], const float ColorGrading[4]);
	bool ConvertDepth(ID3D11Texture2D* Src, u32 RenderWidth, u32 RenderHeight);
	bool ConvertMotion(ID3D11Texture2D* Src, u32 RenderWidth, u32 RenderHeight);
	bool AcquireSwapChainBackbuffers();
	void ReleaseSwapChainBackbuffers();
	void WaitForGpuIdle();
	bool LoadFidelityFX();
	void UnloadFidelityFX();
	bool CreateFfxFrameGenContext();
	void DestroyFfxFrameGenContext();
	bool LoadStreamline();
	void UnloadStreamline();
	bool InitStreamline(IDXGIAdapter* Adapter, Microsoft::WRL::ComPtr<IDXGIFactory4>& InOutFactory4, const D3D12_COMMAND_QUEUE_DESC& QueueDesc);
	void ShutdownStreamline();

	HMODULE D3D12Module = nullptr;
	HMODULE FfxLoaderModule = nullptr;
	HMODULE SlInterposerModule = nullptr;
	bool SlInitialized = false;
	bool SlActive = false;
	u32 SlFrameIndex = 0;
	u32 LastSlReflexMode = u32(-1);
	void* ActiveSlToken = nullptr;
	u32 SlMaxFramesToGenerate = 1u;
	bool SlMaxFramesQueried = false;
	LowLatencyManager LowLatency;
	bool LastGenerating = false;
	u32 EffectiveMultiplier = 1;
	void* FfxSwapChainContext = nullptr;
	void* FfxFgContext = nullptr;
	u64 FfxFrameId = 0;
	bool HasFrameInputs = false;
	HWND TargetWindow = nullptr;

	Microsoft::WRL::ComPtr<ID3D11Device5> Device11;
	Microsoft::WRL::ComPtr<ID3D11DeviceContext4> Context11;
	Microsoft::WRL::ComPtr<ID3D11Fence> Fence11;

	Microsoft::WRL::ComPtr<ID3D11VertexShader> ConvertVS;
	Microsoft::WRL::ComPtr<ID3D11PixelShader> ConvertHudlessPS;
	Microsoft::WRL::ComPtr<ID3D11PixelShader> ConvertDepthPS;
	Microsoft::WRL::ComPtr<ID3D11PixelShader> ConvertMotionPS;
	Microsoft::WRL::ComPtr<ID3D11Buffer> ConvertCB;
	Microsoft::WRL::ComPtr<ID3D11RasterizerState> ConvertRS;
	Microsoft::WRL::ComPtr<ID3D11BlendState> ConvertBS;
	Microsoft::WRL::ComPtr<ID3D11DepthStencilState> ConvertDSS;
	Microsoft::WRL::ComPtr<ID3D11RenderTargetView> HudlessRTV;
	Microsoft::WRL::ComPtr<ID3D11RenderTargetView> DepthRTV;
	Microsoft::WRL::ComPtr<ID3D11RenderTargetView> MotionRTV;

	Microsoft::WRL::ComPtr<ID3D12Device> Device12;
	Microsoft::WRL::ComPtr<ID3D12Device> SlProxyDevice12;
	Microsoft::WRL::ComPtr<ID3D12CommandQueue> CommandQueue12;
	Microsoft::WRL::ComPtr<IDXGISwapChain4> SwapChain4;
	Microsoft::WRL::ComPtr<ID3D12Fence> Fence12;
	HANDLE FenceSharedHandle = nullptr;
	HANDLE FenceEvent = nullptr;
	UINT64 FenceValue = 0;

	Microsoft::WRL::ComPtr<ID3D12CommandAllocator> CommandAllocators[BufferCount];
	Microsoft::WRL::ComPtr<ID3D12GraphicsCommandList> CommandList;
	Microsoft::WRL::ComPtr<ID3D12Resource> SwapChainBuffers[BufferCount];
	UINT64 FrameFenceValues[BufferCount]{};

	Microsoft::WRL::ComPtr<ID3D12Resource> SharedBackbuffer12;
	Microsoft::WRL::ComPtr<ID3D11Texture2D> SharedBackbuffer11;
	HANDLE SharedBackbufferHandle = nullptr;

	SharedTexturePair HudlessPair;
	SharedTexturePair DepthPair;
	SharedTexturePair MotionPair;

	Microsoft::WRL::ComPtr<ID3D12Resource> SharedHudless12;
	Microsoft::WRL::ComPtr<ID3D12Resource> SharedDepth12;
	Microsoft::WRL::ComPtr<ID3D12Resource> SharedMotion12;

	RHIFrameGenFrame LatestFrame{};
	u32 SurfaceWidth = 0;
	u32 SurfaceHeight = 0;
	u32 SharedRenderWidth = 0;
	u32 SharedRenderHeight = 0;
	bool TearingEnabled = false;
	bool Active = false;
};

#endif // IXR_WINDOWS
