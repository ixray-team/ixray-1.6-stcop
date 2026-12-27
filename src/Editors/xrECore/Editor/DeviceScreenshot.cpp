#include "stdafx.h"

#include "UI_ToolsCustom.h"
#include "ui_main.h"

bool CEditorRenderDevice::MakeScreenshot(U32Vec& Pixels, u32 Width, u32 Height)
{
	if (!b_is_Ready || !Width || !Height)
	{
		return false;
	}

	// A pending resize must release the old surfaces before we take references to them.
	UI->PrepareRedraw();
	IDirect3DSurface9* OldTarget = nullptr;
	IDirect3DSurface9* OldDepth = nullptr;
	IDirect3DSurface9* Target = nullptr;
	IDirect3DSurface9* Depth = nullptr;
	IDirect3DSurface9* Readback = nullptr;
	D3DVIEWPORT9 Viewport{};
	D3DSURFACE_DESC DepthDesc{};
	DWORD WriteMask = 0;
	xr_scope_exit Release([&]()
	{
		_RELEASE(Readback);
		_RELEASE(Depth);
		_RELEASE(Target);
		_RELEASE(OldDepth);
		_RELEASE(OldTarget);
	});

	DepthDesc.Format = D3DFMT_D24S8;
	if (SUCCEEDED(REDevice->GetDepthStencilSurface(&OldDepth)) && OldDepth)
	{
		OldDepth->GetDesc(&DepthDesc);
	}
	if (FAILED(REDevice->GetRenderTarget(0, &OldTarget)) ||
		FAILED(REDevice->GetViewport(&Viewport)) ||
		FAILED(REDevice->GetRenderState(D3DRS_COLORWRITEENABLE, &WriteMask)) ||
		FAILED(REDevice->CreateRenderTarget(Width, Height, D3DFMT_A8R8G8B8, D3DMULTISAMPLE_NONE, 0, false, &Target, nullptr)) ||
		FAILED(REDevice->CreateDepthStencilSurface(Width, Height, DepthDesc.Format, D3DMULTISAMPLE_NONE, 0, true, &Depth, nullptr)) ||
		FAILED(REDevice->CreateOffscreenPlainSurface(Width, Height, D3DFMT_A8R8G8B8, D3DPOOL_SYSTEMMEM, &Readback, nullptr)))
	{
		return false;
	}

	xr_scope_exit Restore([&]()
	{
		CHK_DX(REDevice->SetRenderTarget(0, OldTarget));
		CHK_DX(REDevice->SetDepthStencilSurface(OldDepth));
		CHK_DX(REDevice->SetViewport(&Viewport));
		SetRS(D3DRS_COLORWRITEENABLE, WriteMask);
	});

	if (!Begin())
	{
		return false;
	}
	{
		xr_scope_exit Finish([&]() { End(); });
		// Begin clears the RHI viewport. Bind and clear the private D3D9 surfaces afterwards.
		SetRS(D3DRS_COLORWRITEENABLE, D3DCOLORWRITEENABLE_ALPHA | D3DCOLORWRITEENABLE_BLUE | D3DCOLORWRITEENABLE_GREEN | D3DCOLORWRITEENABLE_RED);
		if (FAILED(REDevice->SetRenderTarget(0, Target)) ||
			FAILED(REDevice->SetDepthStencilSurface(Depth)) ||
			FAILED(REDevice->Clear(0, nullptr, D3DCLEAR_TARGET | D3DCLEAR_ZBUFFER, EPrefs->scene_clear_color, 1.f, 0)))
		{
			return false;
		}
		Tools->Render();
	}

	D3DLOCKED_RECT Rect{};
	if (FAILED(REDevice->GetRenderTargetData(Target, Readback)) ||
		FAILED(Readback->LockRect(&Rect, nullptr, D3DLOCK_READONLY)))
	{
		return false;
	}
	xr_scope_exit Unlock([&]() { CHK_DX(Readback->UnlockRect()); });
	Pixels.resize(Width * Height);
	for (u32 Y = 0; Y < Height; ++Y)
	{
		const u8* Row = static_cast<const u8*>(Rect.pBits) + size_t(Rect.Pitch) * (Height - 1 - Y);
		std::memcpy(Pixels.data() + Y * Width, Row, Width * sizeof(u32));
	}
	return true;
}
