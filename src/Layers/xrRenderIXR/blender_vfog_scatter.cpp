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
#include "blender_vfog_scatter.h"
#include "r__types.h"

namespace
{
const char* const Names[CBlender_vfog_scatter::Levels] = { r2_RT_vfog_scatter0, r2_RT_vfog_scatter1, r2_RT_vfog_scatter2, r2_RT_vfog_scatter3, r2_RT_vfog_scatter4 };
}

void CBlender_vfog_scatter::Compile(CBlender_Compile& C)
{
	IBlender::Compile(C);
	const u32 Element = u32(C.iElement);

	if (Element == 0)
	{
		C.r_Pass("stub_fullscreen_triangle", "vfog_scatter_prefilter", false, false, false);
		C.r_dx10Texture("s_position", r2_RT_P);
		C.r_dx10Texture("s_image", r2_RT_bloomA);
		C.r_End();
	}
	else if (Element < Levels)
	{
		C.r_Pass("stub_fullscreen_triangle", "vfog_scatter_down", false, false, false);
		C.r_dx10Texture("s_image", Names[Element - 1]);
		C.r_End();
	}
}

void CBlender_vfog_scatter_up::Compile(CBlender_Compile& C)
{
	IBlender::Compile(C);
	const u32 Element = u32(C.iElement);

	if (Element + 1 < CBlender_vfog_scatter::Levels)
	{
		C.r_Pass("stub_fullscreen_triangle", "vfog_scatter_up", false, false, false, true, D3DBLEND_ONE, D3DBLEND_ONE);
		C.r_dx10Texture("s_image", Names[Element + 1]);
		C.r_End();
	}
}
