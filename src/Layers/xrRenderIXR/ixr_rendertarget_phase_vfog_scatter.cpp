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
#include "ixr_rendertarget.h"
#include "ixr_fullscreen_pass.h"
#include "blender_vfog_scatter.h"
#include "xrRender_console.h"
#include "ShaderBindings.h"

// What the froxel fog smears of the scene behind it (docs/engine/volumetric-fog.md, "Scattered image"): the picture,
// after the anti-aliasing and the scaling, weighed by how much of each pixel the fog hides, blurred down and up a few
// levels from a quarter of its size; combine_2 lays it over the pixels the fog hides, by as much. No history: nothing
// of a frame before is in it. False: not drawn this frame (r_vfog_scatter 0, no froxel fog, clear air)
bool CRenderTarget::phase_vfog_scatter(GfxCmdList& Cmd)
{
	const u32 Levels = u32(std::clamp(g_VFogScatterRadius, 2, int(CBlender_vfog_scatter::Levels)));

	if (g_VFogScatter <= 0.0f || !RImplementation.VFog.IsLaid() || !s_vfog_scatter || !s_vfog_scatter_up || !rt_Scatter[Levels - 1])
	{
		return false;
	}

	GPU_EVENT(phase_vfog_scatter);
	const auto Bind = [&]
	{
		RImplementation.rmNormal();
		Cmd.SetCullMode(ERHI_CULLMODE::NONE);
		Cmd.SetStencil(false);
		CBPost& Post = Cmd.Constants.Write<CBPost>();
		Post.downsample_params.set(float(dwWidth), float(dwHeight), 1.0f / float(dwWidth), 1.0f / float(dwHeight));
		Post.upsample_params = Post.downsample_params;
		Post.scatter_params.set(g_VFogScatter, g_VFogScatterSky, 0.0f, 0.0f);
		Cmd.SetTexture(ERHI_SHADER_TYPE::PS, ShaderBindings::Texture("s_vfog"), RImplementation.VFog.Integrated());
	};

	for (u32 Level = 0; Level < Levels; ++Level)
	{
		DrawSQ(Cmd, s_vfog_scatter, rt_Scatter[Level], Level, Bind);
	}

	for (u32 Level = Levels - 1; Level-- > 0;)
	{
		DrawSQ(Cmd, s_vfog_scatter_up, rt_Scatter[Level], Level, Bind);
	}

	return true;
}
