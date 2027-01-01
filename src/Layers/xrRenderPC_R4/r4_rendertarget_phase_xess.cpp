#include "stdafx.h"

#include "OverlayAPI/XESSWrapper.h"

void CRenderTarget::init_xess()
{
#if 0
    g_XESSWrapper.Destroy();

    XeSSWrapper::ContextParameters initParams = {};

    // Устанавливаем выходное разрешение (целевое разрешение экрана)
    initParams.outputWidth = (u32)RCache.get_target_width();
    initParams.outputHeight = (u32)RCache.get_target_height();

    // Устанавливаем качество (можно изменить на XESS_QUALITY_SETTING_BALANCED и т.д.)
    initParams.qualitySetting = XESS_QUALITY_SETTING_QUALITY;

    // Флаги инициализации (можно добавить XESS_INIT_FLAG_HIGH_RES_MV и другие при необходимости)
	initParams.initFlags = SceneDepth::Reversed() ? XESS_INIT_FLAG_INVERTED_DEPTH : XESS_INIT_FLAG_NONE;

    initParams.device = RDevice;

    g_XESSWrapper.Create(initParams);
#endif
}

bool CRenderTarget::phase_xess()
{
    GPU_EVENT(XESS);
#if 0

    XeSSWrapper::DrawParameters xessParams = {};
    xessParams.deviceContext = RContext;

    // Устанавливаем входные ресурсы
    xessParams.pColorTexture = (ID3D11Resource*)rt_Generic_0->pSurface->GetRawTexture();
    xessParams.pVelocityTexture = (ID3D11Resource*)rt_Velocity->pSurface->GetRawTexture();
	xessParams.pDepthTexture = GetUpscalerDepth();
	if (!xessParams.pDepthTexture)
	{
		return false;
	}

    // Опциональные ресурсы (можно оставить nullptr)
    xessParams.pExposureScaleTexture = nullptr;
    xessParams.pResponsivePixelMaskTexture = nullptr;

    // Выходной ресурс
    xessParams.pOutputTexture = (ID3D11Resource*)rt_Generic->pSurface->GetRawTexture();

    // Разрешение исходного рендера
    xessParams.inputWidth = (u32)RCache.get_width();
    xessParams.inputHeight = (u32)RCache.get_height();

    // Jitter камеры
    xessParams.jitterOffsetX = ps_r_taa_jitter_full.x;
    xessParams.jitterOffsetY = ps_r_taa_jitter_full.y;

    // Параметры камеры
    xessParams.nearPlane = Device.fViewportNear;
    xessParams.farPlane = g_pGamePersistent->Environment().CurrentEnv->far_plane;
    xessParams.fovH = deg2rad(Device.fFOV); // XeSS использует горизонтальный FOV в радианах

    // Сброс истории (при необходимости)
    xessParams.resetHistory = 0;

    // Масштаб экспозиции (по умолчанию 1.0)
    xessParams.exposureScale = 1.0f;

    return g_XESSWrapper.Draw(xessParams);
#else
    return false;
#endif
}

