#pragma once

#include "../xrCore/xr_delegate.h"

namespace XRay::Engine
{
	void PreRenderThread();
	void GameThread(xr_delegate<void()> RenderPreparation);
}
