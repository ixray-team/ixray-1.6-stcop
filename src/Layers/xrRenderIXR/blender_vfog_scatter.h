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

// The passes of the froxel fog's scattered image (CRenderTarget::phase_vfog_scatter): element 0 the first level from the
// picture, 1 to 4 a level from the one before. An internal blender has seven elements to give (the ones past
// ShaderVariant::UI are the scene's clusters' and are not made for it), so the way back up is a blender of its own
class CBlender_vfog_scatter : public IBlender
{
public:
	static constexpr u32 Levels = 5;

	const char* getComment() override { return "INTERNAL: froxel fog scatter"; }
	bool canBeDetailed() override { return false; }
	bool canBeLMAPped() override { return false; }
	void Compile(CBlender_Compile& C) override;
};

// Element i: level i + 1 added to level i, which the pass is drawn into
class CBlender_vfog_scatter_up : public IBlender
{
public:
	const char* getComment() override { return "INTERNAL: froxel fog scatter, up"; }
	bool canBeDetailed() override { return false; }
	bool canBeLMAPped() override { return false; }
	void Compile(CBlender_Compile& C) override;
};
