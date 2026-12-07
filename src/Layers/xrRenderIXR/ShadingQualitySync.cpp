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
#include "dxRenderDeviceRender.h"
#include "xrRender_console.h"
#include "ShaderSources.h"
#include "RenderThread.h"

namespace
{
	// Threads left to the frame and the game while the stages of new settings are made
	constexpr u32 FrameThreads = 4;

	u32 WarmupThreads(u32 Left)
	{
		const u32 Count = std::thread::hardware_concurrency();
		return Count > Left ? Count - Left : 1;
	}
}

// What a blender takes of the settings when it compiles a material, beyond the defines of its stages
u64 CRender::MaterialKey() const
{
	const u32 Key[] = { ps_r_shading_quality, ps_r_msaa != 0, u32(ForwardOcclusion()), u32(ForwardOcclusionNormals()), u32(ForwardReflections()), u32(HasReflectionCube()), u32(ForwardVelocityPass()), u32(ForwardWboit()),
		ps_r2_ls_flags.get() & R2FLAG_DETAIL_BUMP, ps_r__common_flags.get() & R2FLAG_USE_BUMP, ps_r1_flags.get() & R1FLAG_TERRAIN_MASK, ps_r2_ls_flags_ext.get() & R2FLAGEXT_WIREFRAME };
	return ShaderSources::HashBytes(Key, sizeof(Key));
}

// The frame goes on with the settings it has while the stages of the new ones are made: true when they are, or when
// nothing has to be made
bool CRender::IsSettingsReady()
{
	const ShaderSettings Wanted = WantedShaderSettings();

	if (IsSettingsForced || Device.IsEditorMode() || !GraphMain.b_loaded || Wanted == ShadersApplied)
	{
		IsSettingsForced = false;
		SettingsWarmup.Stop();
		return true;
	}

	if (SettingsWarmed == VideoSettings::Version() && SettingsWarming == Wanted)
	{
		return true;
	}

	if (!SettingsWarmup.IsStarted() || !(SettingsWarming == Wanted))
	{
		SettingsWarming = Wanted;
		SettingsTimer.Start();
		// Where the blenders compile the materials otherwise, stages there are none of yet may be asked for
		const bool HasLearned = Wanted.ShadingQuality != ShadersApplied.ShadingQuality || Wanted.IsMsaa != ShadersApplied.IsMsaa || Wanted.HasOcclusion() != ShadersApplied.HasOcclusion() || Wanted.HasNormals() != ShadersApplied.HasNormals() ||
			Wanted.Reflections != ShadersApplied.Reflections || (Wanted.OffscreenQuality != 0) != (ShadersApplied.OffscreenQuality != 0) || Wanted.Velocity != ShadersApplied.Velocity;
		CResourceManager& Resources = *dxRenderDeviceRender::Instance().Resources;

		if (Scene.IsForwardBinned() || HasLearned)
		{
			SettingsWarmup.SetMaterials(Resources.GetMaterials(), Scene.GetWarmBins());
		}

		SettingsWarmup.Start({ Wanted }, Resources.GetStages(HasLearned), WarmupThreads(FrameThreads), true);
	}

	// A scripted run takes a setting on the frame that follows it
	if (Core.ParamsData.test(ECoreParams::autotest))
	{
		SettingsWarmup.Wait();
	}

	if (!SettingsWarmup.IsDone())
	{
		return false;
	}

	MaterialsAhead = SettingsWarmup.TakeMaterials();
	SettingsWarmup.Stop();
	SettingsWarmed = VideoSettings::Version();
	Msg("* settings: their shaders were made in %u ms", SettingsTimer.GetElapsed_ms());
	LogShaderTimes("new settings");
	return true;
}

// The options the frame's targets and tables are made by. True: the targets are made again for them
bool CRender::ApplyTargetOptions()
{
	const bool IsCube = ps_r2_ls_flags_ext.test(R4FLAG_OFFSCREEN_REFLECTIONS);
	const bool IsGtaoHq = ps_r2_ls_flags_ext.test(R4FLAG_GTAO_HQ);
	const bool IsSslrHq = ps_r2_ls_flags_ext.test(R4FLAG_SSLR_HQ);
	const u32 CubeQuality = IsCube ? ps_r_offscreen_reflection_quality : 0;
	const bool IsChanged = bool(o.offscreen_reflecitons) != IsCube || CubeQualityApplied != CubeQuality || bool(o.GtaoHq) != IsGtaoHq || bool(o.SslrHq) != IsSslrHq || o.smapsize != ps_r2_smapsize;
	o.offscreen_reflecitons = IsCube;
	o.GtaoHq = IsGtaoHq;
	o.SslrHq = IsSslrHq;
	o.smapsize = ps_r2_smapsize;
	CubeQualityApplied = CubeQuality;
	const bool WasPuddles = o.ProceduralRainPuddles;
	o.RainPuddles = ps_r2_ls_flags_ext.test(R4FLAG_RAIN_PUDDLES);
	UpdateRainPuddleMode();

	if (Target && WasPuddles != bool(o.ProceduralRainPuddles))
	{
		RenderThread::WaitIdle();

		if (WasPuddles)
		{
			GRHI->Flush();
			RainPuddleWater.Destroy();
		}
		else
		{
			RainPuddleWater.Build(GraphMain.b_loaded && g_pGameLevel ? &g_pGameLevel->ObjectSpace : nullptr);
		}
	}

	return IsChanged;
}

// The targets alone, as a restart makes them: no window, no textures, no interface
void CRender::RemakeTargets()
{
	RenderThread::WaitIdle();
	Device.PreRenderThread.Wait();
	Device.GameThread.Wait();
	GRHI->Flush();
	ReleaseTargets();
	MakeTargets();
}

// In the forward level frame the shading quality is the whole choice: low is plain baked shading; medium adds bump,
// highlights and the sun cascade; high adds the sky mirrored in bumped surfaces and gives the occlusion pass the
// mapped normals of the surfaces. All but the cascade is taken when a material is compiled, so a change compiles
// the materials again. The level's compute shading reads the value every frame
void CRender::SyncShadingQuality()
{
	const bool IsReload = IsShaderReload;
	IsShaderReload = false;

	if (IsReload)
	{
		ShaderSources::Forget();
	}

	if (!IsReload && !IsSettingsReady())
	{
		return;
	}

	ApplyVideoSettings();
	g_RenderFeatures.SunShadows = ps_r_shading_quality >= 1 && ps_r_lighting_quality >= 1;
	g_ShadingQualityFrame = ps_r_shading_quality;
	g_OcclusionModeFrame = ps_r_ssao_mode;
	g_ForwardFlagsFrame = ps_r2_ls_flags_ext.get();
	g_MotionVectorsFrame = WantObjectVelocity();

	if (MaterialKeyApplied && ApplyTargetOptions() && !Device.IsEditorMode())
	{
		RemakeTargets();
	}

	SyncForwardMsaa();

	const ShaderSettings Shaders = GetShaderSettings();
	const u64 Materials = MaterialKey();
	const bool IsFirst = MaterialKeyApplied == 0;
	const bool IsMaterialChange = Materials != MaterialKeyApplied;
	const bool IsChanged = IsReload || IsMaterialChange || !(Shaders == ShadersApplied);
	ShadersApplied = Shaders;
	MaterialKeyApplied = Materials;

	if (IsFirst || !IsChanged)
	{
		MaterialsAhead.clear();
		return;
	}

	dxRenderDeviceRender::Instance().Resources->RecompileShaders(IsMaterialChange, MaterialsAhead);
	MaterialsAhead.clear();
	// The passes the targets made by their blenders, which the recompile does not reach
	Target->RemakeBlenderPasses();
	Target->ResetExposure(Imm());
}

// While nothing is played the code of the other settings is made ready: with the shipped archive there is none to make
void CRender::WarmOtherSettings()
{
	const bool IsIdle = !GraphMain.b_loaded && g_loading_events.empty() && MaterialKeyApplied && !Device.IsEditorMode() && !Core.ParamsData.test(ECoreParams::autotest);

	if (!IsIdle)
	{
		IsIdleWarmed &= IdleWarmup.IsDone();
		IdleWarmup.Stop();
		return;
	}

	if (!IsIdleWarmed)
	{
		IsIdleWarmed = true;
		IdleWarmup.Start(ShaderSettings::All(GetShaderSettings()), dxRenderDeviceRender::Instance().Resources->Manifest.GetStages(), std::max(1u, std::thread::hardware_concurrency() / 4), false);
	}
}
