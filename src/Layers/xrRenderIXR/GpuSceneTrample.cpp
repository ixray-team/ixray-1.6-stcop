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
#include "../../xrEngine/Nature/NatureTrample.h"
#include "GpuSceneInternal.h"

namespace GpuSceneInternal
{
namespace
{
constexpr float TrampleReach = 32.0f; // from the main eye
u32 TrampleFrame = u32(-1);
Hlsl::SceneGrassTrample Gathered = {};

void GatherTrample()
{
	Gathered = {};

	if (!ps_r_shading_quality || DevicePtr->IsEditorMode())
	{
		return;
	}

	const Fvector& Eye = RFrame.vCameraPosition;
	const float Step = std::max(RFrame.fTimeDelta, 0.0f);
	Nature::TrampleMark Marks[SCENE_GRASS_TRAMPLE];
	u32 Count = Nature::LevelTrample().Marks({ Eye.x, Eye.z }, TrampleReach, Marks, SCENE_GRASS_TRAMPLE);
	Fbox Box;
	Box.invalidate();

	for (u32 Index = 0; Index < Count; ++Index)
	{
		const Nature::TrampleMark& Mark = Marks[Index];

		// Nearest first: the rest are farther
		if (_sqr(Mark.Position.x - Eye.x) + _sqr(Mark.Position.z - Eye.z) > TrampleReach * TrampleReach)
		{
			Count = Index;
			break;
		}

		const s32 Lane = s32(Index % 4);
		Gathered.marks[Index].set(Mark.Position.x, Mark.Position.y, Mark.Position.z, 1.0f / Mark.Radius);
		Gathered.left[Index / 4][Lane] = Mark.Strength * (1.0f - Mark.Age);
		Gathered.left_old[Index / 4][Lane] = Mark.Lived < Step ? 0.0f : Mark.Strength * (1.0f - std::max(Mark.Age - Step / Nature::Trample::Life, 0.0f));
		Box.modify(Mark.Position);
	}

	if (!Count)
	{
		return;
	}

	Fvector Middle;
	Box.getcenter(Middle);
	float Radius = 0.0f;

	for (u32 Index = 0; Index < Count; ++Index)
	{
		Radius = std::max(Radius, Middle.distance_to(Marks[Index].Position) + Marks[Index].Radius);
	}

	Gathered.bound.set(Middle.x, Middle.y, Middle.z, Radius);
}
} // namespace

void TrampleFields(Hlsl::SceneGrassTrample& Trample)
{
	if (TrampleFrame != RFrame.dwFrame)
	{
		TrampleFrame = RFrame.dwFrame;
		GatherTrample();
	}

	Trample = Gathered;
}
} // namespace GpuSceneInternal
