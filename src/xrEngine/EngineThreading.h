#pragma once

#include "../xrCore/xr_delegate.h"

namespace XRay::Engine
{
	void PreRenderThread();
	ENGINE_API void StartParallelRenderPreparation(xr_delegate<void()> Prepare);
	void GameThread(xr_delegate<void()> RenderPreparation);
}
