#include "stdafx.h"
#include "EngineThreading.h"
#include "CustomHUD.h"
#include "IGame_Persistent.h"
#include "IGame_Level.h"
#include "Rain.h"
#include "../Include/xrRender/RenderVisual.h"
#include "../Include/xrRender/ParticleCustom.h"
#include "../xrCore/Platform/FloatingPointMode.h"
#include "../xrCore/discord/discord.h"

void XRay::Engine::PreRenderThread()
{
	const Platform::ScopedEngineFloatingPointMode FloatingPointMode;
	Platform::SetThreadName("X-Ray Pre-Render");
	PROF_START_THREAD("X-Ray Pre-Render");
	{
		PROF_EVENT("Discord Sync");
		g_Discord.Update();
	}

	{
		PROF_EVENT("seqParallelRender");
		for (auto& it : Device.seqParallelRender)
			it();
	}

	if (g_pGamePersistent && (g_pGamePersistent->m_pMainMenu == nullptr || !g_pGamePersistent->m_pMainMenu->IsActive()))
	{
		if (g_pGamePersistent->pEnvironment && g_pGamePersistent->pEnvironment->eff_Rain)
			g_pGamePersistent->pEnvironment->eff_Rain->UpdateItems();

		g_pGamePersistent->UpdateParticles();
	}
	PROF_STOP_THREAD();
	Platform::SetThreadName("X-Ray Empty Task");
}

namespace
{
	// Only one frame is in flight. The last producer continues the game
	// update after leaving its profiler scope, without parking either worker.
	xr_atomic_u32 PendingGameInputs{0};
}

static void UpdateGame()
{
	const Platform::ScopedEngineFloatingPointMode FloatingPointMode;
	Platform::SetThreadName("X-Ray Game Thread");
	PROF_START_THREAD("X-Ray Game Thread");
	{
		PROF_EVENT("SoundEvent_Dispatch");
		if (g_pGameLevel && g_pGameLevel->bReady)
			g_pGameLevel->SoundEvent_Dispatch();
	}

	{
		PROF_EVENT("Sheduler");
		if (!Device.Paused())
			::Engine.Sheduler.Update();
	}

	{
		PROF_EVENT("seqParallel");
		for (u32 pit = 0; pit < Device.seqParallel.size(); pit++)
			Device.seqParallel[pit]();
		Device.seqParallel.clear();
	}

	{
		PROF_EVENT("seqFrameMT");
		Device.seqFrameMT.Process<&pureFrame::OnFrame>();
	}
	PROF_STOP_THREAD();
	Platform::SetThreadName("X-Ray Empty Task");

	if (g_pGamePersistent != nullptr)
	{
		g_pGamePersistent->OnFrameMT();
	}
}

void XRay::Engine::StartParallelRenderPreparation(xr_delegate<void()> Prepare)
{
	VERIFY(PendingGameInputs.load(std::memory_order_relaxed) == 0);
	PendingGameInputs.store(2, std::memory_order_relaxed);
	Device.secondary_tasks.run([Prepare]
	{
		{
			const Platform::ScopedEngineFloatingPointMode FloatingPointMode;
			Platform::SetThreadName("X-Ray World Dynamics");
			PROF_START_THREAD("X-Ray World Dynamics");
			Prepare();
			PROF_STOP_THREAD();
			Platform::SetThreadName("X-Ray Empty Task");
		}
		if (PendingGameInputs.fetch_sub(1, std::memory_order_acq_rel) == 1)
		{
			UpdateGame();
		}
	});
}

void XRay::Engine::GameThread(xr_delegate<void()> RenderPreparation)
{
	{
		const Platform::ScopedEngineFloatingPointMode FloatingPointMode;
		Platform::SetThreadName("X-Ray Game HUD");
		PROF_START_THREAD("X-Ray Game HUD");
		if (RenderPreparation)
		{
			RenderPreparation();
		}
		{
			PROF_EVENT("g_hud OnFrameMT");
			if (g_hud != nullptr)
			{
				g_hud->OnFrameMT();
			}
		}
		PROF_STOP_THREAD();
		Platform::SetThreadName("X-Ray Empty Task");
	}
	if (PendingGameInputs.load(std::memory_order_relaxed) == 0 ||
		PendingGameInputs.fetch_sub(1, std::memory_order_acq_rel) == 1)
	{
		UpdateGame();
	}
}
