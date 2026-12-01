/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#include "stdafx.h"
#include "ixr.h"
#include "ShaderWarmup.h"
#include "dxRenderDeviceRender.h"
#include "../../xrCore/Platform/Platform.h"

ShaderWarmup::~ShaderWarmup()
{
	Stop();
}

void ShaderWarmup::Start(xr_vector<ShaderSettings>&& NewSettings, xr_vector<ShaderManifest::Record>&& NewStages, u32 ThreadCount, bool Kept)
{
	Stop();
	Settings = std::move(NewSettings);
	Stages = std::move(NewStages);
	IsKept = Kept;
	Next.store(0, std::memory_order_relaxed);
	Finished.store(0, std::memory_order_relaxed);
	NextMaterial.store(0, std::memory_order_relaxed);
	Materials = std::move(Pending);
	Bins = std::move(PendingBins);
	Pending.clear();
	PendingBins.clear();
	Made.assign(Materials.size(), {});
	StagesMade = std::make_unique<std::barrier<>>(ThreadCount);
	Threads.reserve(ThreadCount);

	for (u32 Index = 0; Index < ThreadCount; ++Index)
	{
		Threads.emplace_back([this](std::stop_token Token) { Run(Token); });
	}
}

void ShaderWarmup::Stop()
{
	for (std::jthread& Thread : Threads)
	{
		Thread.request_stop();
	}

	Threads.clear();
	Materials.clear();
	Made.clear();
	Bins.clear();
}

xr_vector<std::pair<ref_shader, ref_shader>> ShaderWarmup::TakeMaterials()
{
	xr_vector<std::pair<ref_shader, ref_shader>> Result;

	for (size_t Index = 0; Index < Made.size(); ++Index)
	{
		Result.emplace_back(Materials[Index], Made[Index]);
	}

	return Result;
}

void ShaderWarmup::Wait()
{
	for (size_t Count = Finished.load(std::memory_order_acquire); Count < Threads.size(); Count = Finished.load(std::memory_order_acquire))
	{
		Finished.wait(Count, std::memory_order_acquire);
	}
}

void ShaderWarmup::Run(std::stop_token Token)
{
	Platform::SetThreadName("Shader warmup");
#ifdef IXR_WINDOWS
	SetThreadPriority(GetCurrentThread(), THREAD_PRIORITY_BELOW_NORMAL);
#endif
	CResourceManager& Resources = *dxRenderDeviceRender::Instance().Resources;
	const size_t Count = Settings.size() * Stages.size();

	for (size_t Index = Next.fetch_add(1); Index < Count && !Token.stop_requested(); Index = Next.fetch_add(1))
	{
		const ShaderManifest::Record& Stage = Stages[Index % Stages.size()];
		const ShaderSettingsScope Scope(Settings[Index / Stages.size()]);

		if (IsKept)
		{
			Resources.KeepStage(Stage.Stage, Stage.Name.c_str(), Stage.Defines);
		}
		else
		{
			RImplementation.WarmStage(Stage.Stage, Stage.Name.c_str(), Stage.Defines);
		}
	}

	// A material takes its stages made
	StagesMade->arrive_and_wait();

	for (size_t Index = NextMaterial.fetch_add(1); Index < Materials.size() && !Token.stop_requested(); Index = NextMaterial.fetch_add(1))
	{
		const ShaderSettingsScope Scope(Settings.front());
		Made[Index] = Resources.Remake(*Materials[Index]);

		if (!Made[Index])
		{
			continue;
		}

		for (const GpuScene::WarmBin& Bin : Bins)
		{
			if (Bin.Source._get() == Materials[Index]._get())
			{
				GpuScene::WarmBinPipelines(*Made[Index], Bin.Variant, Settings.front());
			}
		}
	}

	Finished.fetch_add(1, std::memory_order_release);
	Finished.notify_all();
}
