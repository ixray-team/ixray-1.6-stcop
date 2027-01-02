#include "RHIRenderViewManager.h"
#include "../RHI.h"

CRHIRenderViewManager GRHIRenderViewManager;

void CRHIRenderViewManager::Clear()
{
	static IRHIRenderTargetView* NullRTV[RHI_MAX_RENDER_TARGETS] = { nullptr };
	static IRHIUnorderedAccessView* NullUAV[RHI_MAX_RENDER_TARGETS] = { nullptr };

	GRHI->DevicePtr->SetDSV(nullptr);
	GRHI->DevicePtr->SetRenderTargets(RHI_MAX_RENDER_TARGETS, NullRTV, NullUAV);
}

void CRHIRenderViewManager::SetUnorderedAccessViews(IRHIUnorderedAccessView* pRenderTargetView, u32 ID, bool bForce)
{
	if (RenderUnorderedAccessView[ID] != pRenderTargetView)
	{
		if (!ChangedRTorZB && GRHI->APILevel == ERHI_API_LAYER::D3D11)
		{
			Clear();
		}

		RenderUnorderedAccessView[ID] = pRenderTargetView;
		ChangedRTorZB = true;
	}

	if (bForce)
	{
		ApplyRenderTargetChange();
	}
}

void CRHIRenderViewManager::SetRenderTargetView(IRHIRenderTargetView* pRenderTargetView, u32 ID, bool bForce)
{
	if (RenderTargetViews[ID] != pRenderTargetView)
	{
		if (!ChangedRTorZB && GRHI->APILevel == ERHI_API_LAYER::D3D11)
		{
			Clear();
		}

		RenderTargetViews[ID] = pRenderTargetView;
		ChangedRTorZB = true;
	}

	if (bForce)
	{
		ApplyRenderTargetChange();
	}
}

void CRHIRenderViewManager::SetDepthStencilView(IRHIDepthStencilView* pDepthStencilView, bool bForce)
{
	if (DepthStencilView != pDepthStencilView)
	{
		if (!ChangedRTorZB && GRHI->APILevel == ERHI_API_LAYER::D3D11)
		{
			Clear();
		}

		DepthStencilView = pDepthStencilView;
		ChangedRTorZB = true;
	}

	if (bForce)
	{
		ApplyRenderTargetChange();
	}
}

void CRHIRenderViewManager::ApplyRenderTargetChange()
{
	if (!ChangedRTorZB)
		return;

	GRHI->DevicePtr->SetDSV(DepthStencilView);
	GRHI->DevicePtr->SetRenderTargets(RHI_MAX_RENDER_TARGETS, RenderTargetViews, RenderUnorderedAccessView);

	ChangedRTorZB = false;
}

CRHIOutputState::~CRHIOutputState()
{
	Reset();
}

void CRHIOutputState::Capture()
{
	Reset();
	if (GRHI == nullptr || GRHI->DevicePtr == nullptr)
	{
		return;
	}
	for (u32 Index = 0; Index < RHI_MAX_RENDER_TARGETS; ++Index)
	{
		Targets[Index] = GRHI->GetRenderTargetView(Index);
		if (Targets[Index] != nullptr)
		{
			Targets[Index]->AddRef();
		}
	}
	Depth = GRHI->GetDepthStencilView();
	if (Depth != nullptr)
	{
		Depth->AddRef();
	}
	DeviceDepth = GRHI->DevicePtr->RenderDSV;
	if (DeviceDepth != nullptr)
	{
		DeviceDepth->AddRef();
	}
	Captured = true;
}

void CRHIOutputState::Restore()
{
	if (!Captured || GRHI == nullptr || GRHI->DevicePtr == nullptr)
	{
		return;
	}
	for (u32 Index = 0; Index < RHI_MAX_RENDER_TARGETS; ++Index)
	{
		GRHI->SetRenderTargetView(Targets[Index], Index);
	}
	GRHI->SetDepthStencilView(Depth);
	GRHI->ApplyRenderTargetChange();
	GRHI->DevicePtr->RenderDSV = DeviceDepth;
}

void CRHIOutputState::Reset()
{
	for (IRHIRenderTargetView*& TargetView : Targets)
	{
		if (TargetView != nullptr)
		{
			TargetView->Release();
			TargetView = nullptr;
		}
	}
	if (Depth != nullptr)
	{
		Depth->Release();
		Depth = nullptr;
	}
	if (DeviceDepth != nullptr)
	{
		DeviceDepth->Release();
		DeviceDepth = nullptr;
	}
	Captured = false;
}

void CRHIOutputState::Unbind()
{
	if (GRHI == nullptr || GRHI->DevicePtr == nullptr)
	{
		return;
	}
	for (u32 Index = 0; Index < RHI_MAX_RENDER_TARGETS; ++Index)
	{
		GRHI->SetRenderTargetView(nullptr, Index);
	}
	GRHI->SetDepthStencilView(nullptr);
	GRHI->ApplyRenderTargetChange();
}
