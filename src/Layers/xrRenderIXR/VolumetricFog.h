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
#include "SH_Texture.h"
#include "SH_RT.h"
#include "SH_Atomic.h"
#include "Shader.h"

class GfxCmdList;
class IRHISurface;

// The froxel fog of the main view (Wronski, Volumetric Fog, SIGGRAPH 2014): docs/engine/volumetric-fog.md. Every frame
// the air of the view's frustum is written into a grid of froxels and marched along the view into the light it
// scatters to the eye and what it lets through. Apply lays that over everything opaque by the frame's depth, the marks
// on it included; what blends is drawn after it and fogged at its own depth. The grid is r_volumetric_quality's high
// or ultra one; below high there is none
class VolumetricFog final
{
public:
	VolumetricFog() = default;
	VolumetricFog(const VolumetricFog&) = delete;
	VolumetricFog& operator=(const VolumetricFog&) = delete;
	~VolumetricFog();

	// Lets go of the volumes, the debug target and the shaders; the next frame that draws the fog makes them again
	void Destroy();
	// The fog's constants (CBVolumetricFog), and its passes unless it is off this frame
	void Render(GfxCmdList& Cmd);
	// Lays the fog over the frame's colour by its depth, once everything opaque and the marks on it are drawn and
	// before anything that blends; the surfaces drawn after it fog themselves (vfog_grid.w = 2). Where a pass of the
	// froxels was turned down, or the air has no extinction, the fog is the weather's air alone, with no grid
	// (vfog_grid.w = 3). Nothing when the fog is off this frame
	void Apply(GfxCmdList& Cmd);
	// The passes ran this frame: the surfaces read the integrated volume
	bool IsDrawn() const;
	// Drawn this frame with air that hides something: there is a fog to smear the picture by (phase_vfog_scatter)
	bool IsLaid() const { return IsDrawn() && !IsClear; }
	// The light scattered in front of each layer's far end and what is let through it, null without a grid
	CTexture* Integrated() const;
	// The slice r_vfog_debug_slice shows ($user$vfog_debug), drawn this frame, null otherwise
	ref_texture DebugSlice() const;

private:
	bool Make(u32 GridWidth, u32 GridHeight, u32 GridDepth);
	// The froxels' passes, by the frame's depth; false when NRI turned one down
	bool Light(GfxCmdList& Cmd);

	ref_texture Media;
	ref_texture Integral;
	// The volumes as the passes write them, made and let go with them
	nri::Descriptor* MediaWrite = nullptr;
	nri::Descriptor* IntegralWrite = nullptr;
	ref_rt Debug;
	// What of the sun reached each froxel, settled over frames (r_vfog_temporal), and how deep
	// the columns around each column of the grid are seen ($user$vfog_depth0, 1: of the nine and of the twenty-five):
	// the frame before's and this one's in turn, spread from how deep each column itself is seen ($user$vfog_column).
	// Then the passes that fill the two, and the frame before's view and layers, by which a froxel finds itself in
	// its history
	ref_texture History[2];
	nri::Descriptor* HistoryWrite[2] = {};
	ref_rt Seen[2];
	ref_rt Column;
	u32 HistoryIndex = 0;
	u32 HistoryFrame = u32(-1);
	// How far the global wind has carried the air's billows, m, within a repeat of their noise
	Fvector3 NoiseDrift = { 0.0f, 0.0f, 0.0f };
	// The air takes the sun this frame; and which of the sun's shadows the frame before looked up (r_vfog_debug_sun)
	// and the way to its sun, by which a history of another shadow is told
	bool HasSun = false;
	u32 PrevSunSource = 0;
	Fvector3 PrevSunWay = { 0.0f, 1.0f, 0.0f };
	Fmatrix PrevViewProject;
	Fvector4 PrevDepth;
	ref_cs DepthPass;
	ref_cs SpreadPass;
	ref_cs Inject;
	ref_cs Integrate;
	ref_cs DebugPass;
	ref_shader ApplyPass;
	// The cube the reflections keep around the eye, as its octahedral map and its distances, and what the air takes of
	// it: six lobes, the frame before's and this one's in turn
	ref_texture Capture[2];
	ref_rt Lobes[2];
	ref_cs LobesPass;
	u32 LobesFrame = u32(-1);
	u32 LobesIndex = 0;
	bool HasLobes = false;
	u32 Width = 0;
	u32 Height = 0;
	u32 Depth = 0;
	u32 Frame = u32(-1);
	u32 DebugFrame = u32(-1);
	// The grid that could not be made, not asked for again until another is wanted or the fog is turned off
	u64 FailedGrid = 0;
	// The frame's air has no extinction: nothing to light and nothing to lay
	bool IsClear = false;
};
