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

// What of the settings the shaders are compiled for. The surfaces read the rest from a constant as they run
// (shaders\common\surface_options.hlsli)
struct ShaderSettings
{
	u32 ShadingQuality = 0;
	u32 LightingQuality = 0;
	u32 ShadowFilter = 0;
	u32 OcclusionMode = 0;
	u32 SunShafts = 0;
	u32 SmapSize = 0;
	u32 OffscreenQuality = 0;
	bool IsMsaa = false;
	bool Clouds = false;
	bool Reflections = false;
	bool Velocity = false;
	bool ShaftsAlternative = false;
	bool VolumetricFog = false;
	bool Puddles = false;
	bool GtaoHq = false;
	bool SslrHq = false;
	bool SoftWater = false;
	bool WaterReflections = false;
	bool SoftParticles = false;
	bool Parallax = false;
	bool CoarseAlpha = false;
	bool Dof = false;
	bool Snow = false;
	bool SnowPbr = false;
	bool IsEditor = false;
	bool IsInstanced = false;
	bool IsMotionVectorless = true;
	bool HasSunShadows = true;

	bool operator==(const ShaderSettings& Other) const = default;

	bool HasOcclusion() const { return ShadingQuality >= 1 && OcclusionMode != 0; }
	bool HasNormals() const { return ShadingQuality >= 2 && OcclusionMode != 0; }
	bool HasReflections() const { return HasNormals() && Reflections; }

	// Own is what the pass itself defines; the settings win over it, as they do over what the game's config defines
	ShaderExternalMap Defines(const ShaderExternalMap& Own) const;

	// What the game's settings can make of Base: every combination of those the surfaces are compiled for, and each of
	// the rest on top of every one
	static xr_vector<ShaderSettings> All(const ShaderSettings& Base);
};

// The thread makes its shaders and materials for these settings in place of those there are
class ShaderSettingsScope
{
public:
	static const ShaderSettings* Current();
	explicit ShaderSettingsScope(const ShaderSettings& Settings);
	~ShaderSettingsScope();

	ShaderSettingsScope(const ShaderSettingsScope&) = delete;
	ShaderSettingsScope& operator=(const ShaderSettingsScope&) = delete;

private:
	const ShaderSettings* Outer;
};
