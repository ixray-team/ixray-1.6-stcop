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

		u_setrt(rt_Generic_0, nullptr, nullptr, nullptr);

		u32 Offset = 0;
		const float DepthZ = EPS_S;
		const float DepthW = 1.0f;
		constexpr u32 Color = color_rgba(0, 0, 0, 255);

		const float Width = float(Device.TargetWidth);
		const float Height = float(Device.TargetHeight);

		Fvector2 TexMin;
		Fvector2 TexMax;
		TexMin.set(.5f / Width, .5f / Height);
		TexMax.set((Width + .5f) / Width, (Height + .5f) / Height);

		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
		RCache.set_Stencil(false);

		FVF::TL* Vertex = (FVF::TL*)RCache.Vertex.Lock(4, g_combine->vb_stride, Offset);
		Vertex->set(0, Device.TargetHeight, DepthZ, DepthW, Color, TexMin.x, TexMax.y); Vertex++;
		Vertex->set(0, 0, DepthZ, DepthW, Color, TexMin.x, TexMin.y); Vertex++;
		Vertex->set(Device.TargetWidth, Device.TargetHeight, DepthZ, DepthW, Color, TexMax.x, TexMax.y); Vertex++;
		Vertex->set(Device.TargetWidth, 0, DepthZ, DepthW, Color, TexMax.x, TexMin.y); Vertex++;
		RCache.Vertex.Unlock(4, g_combine->vb_stride);

		RCache.set_Element((*Shader)->E[0]);
		CActorStateFxShaders::SetConstants(Pass, PassIndex);

		RCache.set_Geometry(g_combine);
		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, Offset, 0, 4, 0, 2);

		GRHI->CopySurface(rt_Color->pRT, rt_Generic_0->pRT);
	}
}
