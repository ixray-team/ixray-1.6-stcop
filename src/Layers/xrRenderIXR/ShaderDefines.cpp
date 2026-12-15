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
#include "ShaderSettings.h"
#include "../../xrEngine/EngineAPI.h"

namespace
{
	thread_local const ShaderSettings* ThreadSettings = nullptr;
}

ShaderSettingsScope::ShaderSettingsScope(const ShaderSettings& Settings) : Outer(ThreadSettings)
{
	ThreadSettings = &Settings;
}

ShaderSettingsScope::~ShaderSettingsScope()
{
	ThreadSettings = Outer;
}

const ShaderSettings* ShaderSettingsScope::Current()
{
	return ThreadSettings;
}

ShaderExternalMap ShaderSettings::Defines(const ShaderExternalMap& Own) const
{
	string16 Smap, Shafts, Filter;
	xr_sprintf(Filter, "%u", ShadowFilter);
	xr_sprintf(Smap, "%04u", SmapSize);
	xr_sprintf(Shafts, "%u", SunShafts);

	const struct
	{
		bool Enabled;
		const char* Name;
		const char* Value;
	} Flags[] =
	{
		{ true, "SMAP_size", Smap },
		{ SoftWater, "USE_SOFT_WATER", "1" },
		{ OffscreenQuality >= 1, "USE_OFFSCREEN_REFLECTIONS", "1" },
		// r_offscreen_reflection_quality medium and up: the mirrors march the cube; low looks it up along the ray
		{ OffscreenQuality >= 2, "USE_OFFSCREEN_MARCH", "1" },
		{ Puddles, "USE_RAIN_PUDDLES", "1" },
		{ Snow, "USE_DYNAMIC_SNOW", "1" },
		{ Snow && SnowPbr, "SNOW_PBR", "1" },
		{ GtaoHq, "USE_GTAO_HQ", "1" },
		{ SslrHq, "USE_SSLR_HQ", "1" },
		{ Dof, "USE_DOF", "1" },
		{ WaterReflections, "USE_SSLR_ON_WATER", "1" },
		{ SunShafts > 0, "SUN_SHAFTS_QUALITY", Shafts },
		{ true, "Volumetric_Alternative", ShaftsAlternative ? "1" : "0" },
		{ VolumetricFog && ShadingQuality >= 1, "USE_VFOG", "1" },
		{ Parallax, "ALLOW_STEEPPARALLAX", "1" },
		{ IsMotionVectorless, "DISABLE_MOTION_VECTORS", "1" },
		{ IsEditor, "EDITOR_MODE", "1" },
		{ IsInstanced, "USE_EDITOR_INSTANCING", "1" },
		{ HasSunShadows, "USE_SURFACE_SUN_SHADOWS", "1" },
		{ true, "USE_SURFACE_LIGHTS", "1" },
		{ Clouds, "USE_SURFACE_SUNMASK", "1" },
		{ true, "SURFACE_SHADOW_QUALITY", Filter },
		{ ShadingQuality >= 1, "USE_SURFACE_DYNAMIC", "1" },
		{ LightingQuality < 2, "SURFACE_SINGLE_CASCADE", "1" },
		{ true, "USE_SURFACE_LAMP_SHADOWS", "1" },
		{ true, "USE_SURFACE_DECALS", "1" },
		{ ShadingQuality == 0, "USE_SURFACE_CLASSIC", "1" },
		{ ShadingQuality >= 1, "USE_LINEAR_SCENE", "1" },
		{ SoftParticles, "USE_SURFACE_SOFT_PARTICLES", "1" },
		{ ShadingQuality >= 2, "USE_SURFACE_HIGH", "1" },
		{ CoarseAlpha, "USE_COARSE_ALPHA", "1" },
		{ HasOcclusion(), "USE_SURFACE_OCCLUSION", "1" },
		{ HasNormals(), "USE_SURFACE_OCCLUSION_NORMALS", "1" },
		{ HasNormals() && OcclusionMode >= 2, "USE_GTAO_SURFACE_NORMALS", "1" },
		{ OcclusionMode >= 2, "USE_GTAO_HISTORY", "1" },
		{ HasReflections(), "USE_SURFACE_REFLECTIONS", "1" },
		{ HasNormals() && (Reflections || Velocity), "USE_SURFACE_VELOCITY", "1" },
#if defined(IXR_APPLE_SERIES)
		// vkd3d HLSL lacks some intrinsics (e.g. RWTexture2D::GetDimensions); shaders branch on this.
		{ true, "IXR_VKD3D_COMPILER", "1" },
#endif
	};

	ShaderExternalMap Result = EngineExternal().ShadersOptions;
	Result.erase(xr_string("ALLOW_WBOIT_TRANSPARENCY"));
	Result.erase(xr_string("USE_WBOIT_TRANSPARENCY"));

	for (const auto& [Name, Value] : Own)
	{
		Result[Name] = Value;
	}

	for (const auto& Flag : Flags)
	{
		if (Flag.Enabled)
		{
			Result[Flag.Name] = Flag.Value;
		}
	}

	return Result;
}

xr_vector<ShaderSettings> ShaderSettings::All(const ShaderSettings& Base)
{
	xr_vector<ShaderSettings> Result;

	const auto Add = [&Result](const ShaderSettings& Settings)
	{
		static constexpr std::pair<u32, bool> Shafts[] = { { 0, false }, { 1, false }, { 2, true }, { 3, true } };
		Result.push_back(Settings);

		const auto Vary = [&](auto Change)
		{
			ShaderSettings Varied = Settings;
			Change(Varied);

			if (!(Varied == Settings))
			{
				Result.push_back(Varied);
			}
		};

		for (const bool Is : { false, true })
		{
			Vary([Is](ShaderSettings& S) { S.Puddles = Is; });
			Vary([Is](ShaderSettings& S) { S.GtaoHq = Is; });
			Vary([Is](ShaderSettings& S) { S.SslrHq = Is; });
			Vary([Is](ShaderSettings& S) { S.SoftWater = Is; });
			Vary([Is](ShaderSettings& S) { S.WaterReflections = Is; });
			Vary([Is](ShaderSettings& S) { S.SoftParticles = Is; });
			Vary([Is](ShaderSettings& S) { S.Parallax = Is; });
			Vary([Is](ShaderSettings& S) { S.CoarseAlpha = Is; });
			Vary([Is](ShaderSettings& S) { S.Snow = true; S.SnowPbr = Is; });
			Vary([Is](ShaderSettings& S) { S.VolumetricFog = Is && S.ShadingQuality >= 1; });
		}

		for (const auto& Shaft : Shafts)
		{
			Vary([&Shaft](ShaderSettings& S) { S.SunShafts = Shaft.first; S.ShaftsAlternative = Shaft.second; });
		}

		for (u32 Quality = 0; Quality < 3; ++Quality)
		{
			Vary([Quality](ShaderSettings& S) { S.OffscreenQuality = Quality; });
		}
	};

	ShaderSettings Low = Base;
	Low.ShadingQuality = Low.LightingQuality = Low.ShadowFilter = Low.OcclusionMode = Low.OffscreenQuality = Low.SunShafts = 0;
	Low.Reflections = Low.Velocity = Low.Clouds = Low.GtaoHq = Low.SslrHq = Low.ShaftsAlternative = Low.VolumetricFog = false;
	Low.Puddles = Low.SoftWater = Low.WaterReflections = Low.SoftParticles = Low.Parallax = false;
	Add(Low);

	for (u32 Shading = 1; Shading <= 2; ++Shading)
	{
		for (u32 Lighting = 0; Lighting <= 2; ++Lighting)
		{
			for (const u32 Filter : { 0u, 2u })
			{
				for (u32 Occlusion = 0; Occlusion <= 2; ++Occlusion)
				{
					ShaderSettings Settings = Base;
					Settings.ShadingQuality = Shading;
					Settings.LightingQuality = Lighting;
					Settings.ShadowFilter = Lighting ? Filter : 0;
					Settings.OcclusionMode = Occlusion;
					Settings.Clouds = false;
					// The rest as the presets of the shading quality have it
					Settings.SoftWater = Settings.SoftParticles = true;
					Settings.Puddles = Settings.WaterReflections = Settings.Parallax = Shading == 2;
					Settings.OffscreenQuality = Settings.HasNormals() ? 2 : 0;

					// With reflections the depth pass writes its velocity whether motion asks for it or not
					for (u32 Passes = 0; Passes < (Settings.HasNormals() ? 3u : 1u); ++Passes)
					{
						Settings.Velocity = Passes >= 1;
						Settings.Reflections = Passes == 2;
						Add(Settings);
					}
				}
			}
		}
	}

	return Result;
}

// From the variables of the frame: what they are is what the frame is drawn with
ShaderSettings CRender::GetShaderSettings() const
{
	ShaderSettings Result;
	Result.ShadingQuality = ps_r_shading_quality;
	Result.LightingQuality = ps_r_lighting_quality;
	Result.ShadowFilter = ps_r_shadow_quality;
	Result.OcclusionMode = ForwardOcclusion() ? ForwardOcclusionHistory() ? 2 : 1 : 0;
	Result.SunShafts = g_RenderFeatures.Volumetrics ? ps_r_sun_shafts : 0;
	Result.SmapSize = u32(o.smapsize);
	Result.OffscreenQuality = o.offscreen_reflecitons ? ps_r_offscreen_reflection_quality : 0;
	Result.IsMsaa = ps_r_msaa != 0;
	Result.Clouds = ps_r2_ls_flags_ext.test(RFLAG_CLOUD_SHADOWS);
	Result.Reflections = ForwardReflections();
	Result.Velocity = ForwardVelocityPass();
	Result.ShaftsAlternative = g_SunShaftsAlternative;
	Result.VolumetricFog = g_VolumetricFog != 0;
	Result.Puddles = o.ProceduralRainPuddles;
	Result.GtaoHq = o.GtaoHq;
	Result.SslrHq = o.SslrHq;
	Result.SoftWater = ps_r2_ls_flags.test(R2FLAG_SOFT_WATER);
	Result.WaterReflections = ps_r2_ls_flags_ext.test(R4FLAG_SSLR_ON_WATER);
	Result.SoftParticles = ps_r2_ls_flags.test(R2FLAG_SOFT_PARTICLES);
	Result.Parallax = ps_r2_ls_flags.test(R2FLAG_STEEP_PARALLAX);
	Result.CoarseAlpha = GpuScene::IsCoarseAlpha();
	Result.Dof = g_RenderFeatures.DepthOfField;
	Result.Snow = Target && Target->SnowInMaterial;
	Result.SnowPbr = Target && Target->SnowIsPbr;
	Result.IsEditor = Device.IsEditorMode();
	Result.IsInstanced = IsEditorInstancing();
	Result.IsMotionVectorless = o.dx11_disable_motion_vectors;
	Result.HasSunShadows = !o.sunstatic;
	return Result;
}

ShaderExternalMap CRender::GetShaderDefines(const ShaderExternalMap& Defines) const
{
	return (ThreadSettings ? *ThreadSettings : GetShaderSettings()).Defines(Defines);
}
