#include "stdafx.h"

#include "EditorDrawContext.h"

#include "OverlayAPI/DLSSWrapper.h"

void CRenderTarget::init_dlss()
{
	DLSSWrapper::ContextParameters initParams;
	initParams.device = RDevice;

	initParams.displaySize = { 
		(int)RCache.get_target_width(),
		(int)RCache.get_target_height() 
	};

	initParams.renderSize = { 
		(int)RCache.get_width(),
		(int)RCache.get_height() 
	};

	g_DLSSWrapper.Resize(initParams);
}

bool CRenderTarget::phase_dlss()
{
	GPU_EVENT(DLSS);

	DLSSWrapper::DrawParameters dlssParams = {};
	dlssParams.deviceContext = RContext;

	dlssParams.unresolvedColorResource = (ID3D11Texture2D*)rt_Generic_0->pSurface->GetRawTexture();
	dlssParams.motionvectorResource = (ID3D11Texture2D*)rt_Velocity->pSurface->GetRawTexture();
	dlssParams.depthbufferResource = (ID3D11Texture2D*)rt_Position->pSurface->GetRawTexture();

	dlssParams.exposureResource = nullptr;
	dlssParams.reactiveMapResource = (ID3D11Texture2D*)ScopePasses.GetReactiveMask()->pSurface->GetRawTexture();
	dlssParams.transparencyAndCompositionResource = nullptr;

	dlssParams.resolvedColorResource = (ID3D11Texture2D*)rt_Generic->pSurface->GetRawTexture();

	dlssParams.renderWidth = (int)RCache.get_width();
	dlssParams.renderHeight = (int)RCache.get_height();

	static Fvector PrevCameraPos = {};
	static Fvector PrevCameraDir = {};
	static u32 PrevFrame = 0;

	bool CameraCut = (Device.dwFrame != PrevFrame + 1)
		|| (PrevCameraPos.distance_to_sqr(Device.vCameraPosition) > 5.f * 5.f)
		|| (PrevCameraDir.dotproduct(Device.vCameraDirection) < 0.5f);

	PrevCameraPos.set(Device.vCameraPosition);
	PrevCameraDir.set(Device.vCameraDirection);
	PrevFrame = Device.dwFrame;

	dlssParams.cameraReset = Device.IsEditorMode() ? GEditorDraw.UpscalerReset : CameraCut;

	dlssParams.cameraJitterX = ps_r_taa_jitter_full.x;
	dlssParams.cameraJitterY = ps_r_taa_jitter_full.y;

	dlssParams.frameTimeDelta = std::max(1.0f + EPS_L, float(Device.dwTimeDelta));

	dlssParams.nearPlane = Device.fViewportNear;
	dlssParams.farPlane = g_pGamePersistent->Environment().CurrentEnv->far_plane;
	dlssParams.fovH = deg2rad(Device.fFOV);

	return g_DLSSWrapper.Draw(dlssParams);
}
