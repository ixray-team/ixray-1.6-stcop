#include "stdafx.h"

#include "OverlayAPI/DLSSWrapper.h"

void CRenderTarget::init_dlss()
{
	DLSSWrapper::ContextParameters initParams = {};
	initParams.device = RDevice;
	if (SceneDepth::Reversed())
	{
		initParams.flags |= NVSDK_NGX_DLSS_Feature_Flags_DepthInverted;
	}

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
	dlssParams.depthbufferResource = GetUpscalerDepth();
	if (!dlssParams.depthbufferResource)
	{
		return false;
	}

	dlssParams.exposureResource = nullptr;
	dlssParams.reactiveMapResource = nullptr;
	dlssParams.transparencyAndCompositionResource = nullptr;

	dlssParams.resolvedColorResource = (ID3D11Texture2D*)rt_Generic->pSurface->GetRawTexture();

	dlssParams.renderWidth = (int)RCache.get_width();
	dlssParams.renderHeight = (int)RCache.get_height();

	dlssParams.cameraReset = false;

	dlssParams.cameraJitterX = ps_r_taa_jitter_full.x;
	dlssParams.cameraJitterY = ps_r_taa_jitter_full.y;

	dlssParams.sharpness = 0.0f;

	dlssParams.frameTimeDelta = std::max(1.0f + EPS_L, float(Device.dwTimeDelta));

	dlssParams.nearPlane = Device.fViewportNear;
	dlssParams.farPlane = g_pGamePersistent->Environment().CurrentEnv->far_plane;
	dlssParams.fovH = deg2rad(Device.fFOV);

	return g_DLSSWrapper.Draw(dlssParams);
}
