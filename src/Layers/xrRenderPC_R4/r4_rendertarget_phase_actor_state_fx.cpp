#include "stdafx.h"
#include "../../xrEngine/IGame_Persistent.h"

void CRenderTarget::PhaseActorStateFx()
{
	const ScreenEffectParams& Effects = g_ScreenEffects;
	const u32 PassCount = std::min(Effects.PassCount, ScreenEffectParams::MaxPasses);

	for (u32 PassIndex = 0; PassIndex < PassCount; ++PassIndex)
	{
		const ScreenEffectPass& Pass = Effects.Passes[PassIndex];
		if (Pass.Intensity < EPS_L)
		{
			continue;
		}

		const ref_shader* Shader = ActorStateFxShaders.Get(Pass);
		if (!Shader)
		{
			continue;
		}

		u_setrt(rt_Back_Buffer_AA, nullptr, nullptr, nullptr);

		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
		RCache.set_Stencil(false);

		RCache.set_Element((*Shader)->E[0]);
		CActorStateFxShaders::SetConstants(Pass, PassIndex);

		RCache.set_Geometry(FSTriangleGeom);
		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, 3, 0, 1);

		GRHI->CopySurface(rt_Back_Buffer->pSurface, rt_Back_Buffer_AA->pSurface);
	}
}
