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
#pragma once

#include "ShaderSettings.h"
#include "ShaderManifest.h"
#include "GpuScene.h"
#include <barrier>
#include <thread>

// Shader stages made on threads of its own while the frame goes on. The threads leave the processor to the frame's
class ShaderWarmup
{
public:
	~ShaderWarmup();

	// The stages of other settings. IsKept: the device's shaders are made and held, else their code alone is made ready
	void Start(xr_vector<ShaderSettings>&& Settings, xr_vector<ShaderManifest::Record>&& Stages, u32 ThreadCount, bool IsKept);
	// For the next Start: after the stages, every one of these materials, and the pipelines of these bins
	void SetMaterials(xr_vector<ref_shader>&& Materials, xr_vector<GpuScene::WarmBin>&& Bins)
	{
		Pending = std::move(Materials);
		PendingBins = std::move(Bins);
	}

	// The materials, as the settings make them
	xr_vector<std::pair<ref_shader, ref_shader>> TakeMaterials();
	void Stop();
	// Blocks until everything is made
	void Wait();

	bool IsDone() const { return Finished.load(std::memory_order_acquire) == Threads.size(); }
	bool IsStarted() const { return !Threads.empty(); }

private:
	void Run(std::stop_token Token);

	xr_vector<ShaderSettings> Settings;
	xr_vector<ShaderManifest::Record> Stages;
	xr_vector<ref_shader> Pending;
	xr_vector<GpuScene::WarmBin> PendingBins;
	xr_vector<GpuScene::WarmBin> Bins;
	xr_vector<ref_shader> Materials;
	xr_vector<ref_shader> Made;
	std::atomic<size_t> NextMaterial{ 0 };
	std::unique_ptr<std::barrier<>> StagesMade;
	xr_vector<std::jthread> Threads;
	std::atomic<size_t> Next{ 0 };
	std::atomic<size_t> Finished{ 0 };
	bool IsKept = false;
};
