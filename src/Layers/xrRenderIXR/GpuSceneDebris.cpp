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
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/Nature/NatureWind.h"
#include "GpuSceneInternal.h"
#include "DetailManager.h"

namespace GpuSceneInternal
{
namespace
{
// wind_debris.hlsli: the pieces, a record's bytes, the half side of the box around the eye
constexpr u32 DebrisPieces = 4096;
constexpr u32 DebrisStride = 32;
constexpr float DebrisHalf = 48.0f;
constexpr u32 DebrisTreeCount = 64;
constexpr u32 DebrisSegments = 4, DebrisCorners = DebrisSegments * 6;
// g_rows of scene_wind_debris before its trees
constexpr u32 DebrisRows = 5;
// g_debris_pieces of effects_wind_debris, a register of its vertex stage
constexpr u32 DebrisSlot = 0;

struct DebrisTree
{
	Fvector Root;
	float Height;
	float Radius;
};

xr_vector<DebrisTree> DebrisTrees;
xr_vector<std::pair<float, u32>> DebrisNear;
nri::Buffer* DebrisPool = nullptr;
nri::Descriptor* DebrisRead = nullptr;
nri::Descriptor* DebrisWrite = nullptr;
bool IsDebrisNew = false;
ref_cs DebrisMove;
ref_shader DebrisShader;
ref_geom DebrisGeometry;
u32 DebrisFrame = u32(-1);
u32 DebrisBuilt = 0;
Fvector DebrisEye = {};
} // namespace

void ForgetDebrisTrees()
{
	DebrisTrees.clear();
}

void AddDebrisTree(const Fmatrix& World, const Fbox& Box)
{
	const Fvector& Root = World.c;
	const float Height = std::max(Box.max.y - Root.y, 0.0f), Radius = 0.45f * std::max(Box.max.x - Box.min.x, Box.max.z - Box.min.z);

	if (!DebrisTrees.empty() && DebrisTrees.back().Root.similar(Root, EPS_L))
	{
		DebrisTree& Last = DebrisTrees.back();
		Last.Height = std::max(Last.Height, Height);
		Last.Radius = std::max(Last.Radius, Radius);
		return;
	}

	DebrisTrees.push_back({ Root, Height, Radius });
}

void ReleaseDebris()
{
	if (DebrisPool)
	{
		Api.DestroyDescriptor(DebrisRead);
		Api.DestroyDescriptor(DebrisWrite);
		Api.DestroyBuffer(DebrisPool);
	}

	DebrisPool = nullptr;
	DebrisRead = nullptr;
	DebrisWrite = nullptr;
	DebrisMove = nullptr;
	DebrisShader = nullptr;
	DebrisGeometry = nullptr;
	DebrisFrame = u32(-1);
}
} // namespace GpuSceneInternal

void GpuScene::DrawDebris(GfxCmdList& Cmd)
{
	CDetailManager* Details = RImplementation.GetDetails();
	const GrassWind* Wind = Details ? &Details->Wind : nullptr;
	const Nature::WindLevel& Level = Nature::LevelWind().Level;
	const CEnvDescriptorMixer* Weather = RFrame.HasEnv() ? &RFrame.Env() : nullptr;
	const float Debris = Weather ? std::clamp(Weather->wind_debris, 0.0f, 4.0f) : 1.0f;
	const float Leaves = std::clamp(Level.Leaves * (Weather ? Weather->WindLeaves : 1.0f), 0.0f, 2.0f) * Debris;
	const float Dust = std::clamp(Level.Dust * (Weather ? Weather->WindDust : 1.0f), 0.0f, 2.0f) * Debris;
	Hlsl::float4 Origins, Field, Grid;
	WindFields(Origins, Field, Grid);

	// Where the compose writes the wind's textures: not at the minimal preset, nor on a level without a flow
	if (!Wind || !Wind->Heights || Field.w == 0.0f || ps_r_shading_quality == 0 || Leaves + Dust <= 0.0f)
	{
		return;
	}

	GPU_EVENT(WindDebris);

	if (!DebrisPool)
	{
		DebrisPool = CreateBuffer(u64(DebrisPieces) * DebrisStride, DebrisStride, nri::BufferUsageBits::SHADER_RESOURCE | nri::BufferUsageBits::SHADER_RESOURCE_STORAGE, "Wind debris");
		nri::BufferViewDesc View = {};
		View.buffer = DebrisPool;
		View.type = nri::BufferView::STRUCTURED_BUFFER;
		View.structureStride = DebrisStride;
		Api.CreateBufferView(View, DebrisRead);
		View.type = nri::BufferView::STORAGE_STRUCTURED_BUFFER;
		Api.CreateBufferView(View, DebrisWrite);
		DebrisMove = DEV->_CreateCS("common\\scene_wind_debris");
		DebrisShader.create("effects\\wind_debris");
		DebrisGeometry.create(EGeomSource::Ring);
		IsDebrisNew = true;
	}

	// Never moved, the pool holds no pieces to draw
	if (!DebrisMove || !DebrisMove->sh)
	{
		return;
	}

	NriPass& Passes = RImplementation.NriPasses;
	const u32 Frame = RFrame.dwFrame;

	if (DebrisFrame != Frame)
	{
		// Every piece dies on the first frame, a frame after frames not moved, a new level and a jump of the eye past the box
		const Fvector& Eye = RFrame.vCameraPosition;
		const bool IsNew = std::exchange(IsDebrisNew, false);
		const bool IsReset = IsNew || DebrisFrame + 1 != Frame || DebrisBuilt != Wind->Built || Eye.distance_to(DebrisEye) > DebrisHalf;
		DebrisFrame = Frame;
		DebrisBuilt = Wind->Built;
		DebrisEye = Eye;

		// The trees nearest the eye whose crowns reach the box
		DebrisNear.clear();

		for (u32 Index = 0; Index < DebrisTrees.size(); ++Index)
		{
			const DebrisTree& Tree = DebrisTrees[Index];
			const float Across = std::abs(Tree.Root.x - Eye.x), Down = std::abs(Tree.Root.z - Eye.z);

			if (Across < DebrisHalf + Tree.Radius && Down < DebrisHalf + Tree.Radius)
			{
				DebrisNear.emplace_back(Across * Across + Down * Down, Index);
			}
		}

		const u32 Trees = std::min(u32(DebrisNear.size()), DebrisTreeCount);
		std::partial_sort(DebrisNear.begin(), DebrisNear.begin() + Trees, DebrisNear.end());

		// g_rows of scene_wind_debris
		const bool IsSecond = Field.z != 0.0f;
		Fvector4 Rows[DebrisRows + DebrisTreeCount * 2];
		Rows[0].set(Eye.x, Eye.y, Eye.z, std::clamp(RFrame.fTimeDelta, 0.0f, 0.1f));
		Rows[1].set(IsSecond ? Origins.z : Origins.x, IsSecond ? Origins.w : Origins.y, Grid.x, Grid.y);
		Rows[2].set(Grid.z, Grid.w, RFrame.fTimeGlobal, float(Frame & 0xFFFFFF));
		Rows[3].set(Field.x, Field.y, Leaves, Dust);
		Rows[4].set(IsReset ? 1.0f : 0.0f, float(Trees), 0.0f, 0.0f);

		for (u32 Item = 0; Item < Trees; ++Item)
		{
			const DebrisTree& Tree = DebrisTrees[DebrisNear[Item].second];
			Rows[DebrisRows + Item * 2].set(Tree.Root.x, Tree.Root.y, Tree.Root.z, Tree.Height);
			Rows[DebrisRows + Item * 2 + 1].set(Tree.Radius, 0.0f, 0.0f, 0.0f);
		}

		const NriBinding Reads[5] = { { 0, nullptr, 0, Passes.StreamRecords(Rows, u32((DebrisRows + Trees * 2) * sizeof(Fvector4)), sizeof(Fvector4)) }, { 1, nullptr, 0, WindReads[IsSecond ? 1 : 0] },
			{ 2, nullptr, 0, Wind->View }, { 3, nullptr, 0, Wind->PaintedView }, { 4, nullptr, 0, Wind->HeightsView } };
		const NriBinding Written = { 0, nullptr, 0, DebrisWrite, DebrisPool, IsNew };
		Cmd.SetResource(ERHI_SHADER_TYPE::VS, DebrisSlot);
		Passes.Dispatch(Cmd, DebrisMove._get(), Reads, 5, &Written, 1, DebrisPieces / 64, 1, 1);
	}

	CRenderTarget& Target = *RImplementation.Target;
	Target.u_setrt(Cmd, Target.rt_Generic_0, nullptr, RDepth);
	u32 VertexOffset = 0;
	DynamicGeometry& Dynamic = RImplementation.Dynamic;
	// A strip of quads along x, which the vertex stage bends: a leaf along its length, a mote along its flight
	// Every corner's colour carries half the effective dust opacity.
	const float DustOpacity = std::clamp(Level.DustOpacity * (Weather ? Weather->WindDustOpacity : 1.0f), 0.0f, 2.0f);
	const u32 Opacity = u32(DustOpacity * 127.5f + 0.5f) * 0x01010101u;
	FVF::LIT* Corners = static_cast<FVF::LIT*>(Dynamic.Lock(DebrisCorners, EVertexFormat::LIT, VertexOffset));

	for (u32 Segment = 0; Segment < DebrisSegments; ++Segment)
	{
		const float Near = -1.0f + 2.0f * float(Segment) / float(DebrisSegments), Far = -1.0f + 2.0f * float(Segment + 1) / float(DebrisSegments);
		FVF::LIT* Quad = Corners + Segment * 6;
		Quad[0].set(Near, -1.0f, 0.0f, Opacity, 0.0f, 0.0f);
		Quad[1].set(Near, 1.0f, 0.0f, Opacity, 0.0f, 0.0f);
		Quad[2].set(Far, -1.0f, 0.0f, Opacity, 0.0f, 0.0f);
		Quad[3].set(Far, 1.0f, 0.0f, Opacity, 0.0f, 0.0f);
		Quad[4] = Quad[2];
		Quad[5] = Quad[1];
	}

	Dynamic.Unlock(DebrisCorners);

	Cmd.SetPass(DebrisShader);
	Cmd.SetStencil(false);
	Cmd.SetColorWriteEnable();
	Cmd.SetCullMode(ERHI_CULLMODE::NONE);
	Cmd.SetGeometry(DebrisGeometry);
	Cmd.SetResource(ERHI_SHADER_TYPE::VS, DebrisSlot, DebrisRead);
	Dynamic.DrawInstanced(Cmd, ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, DebrisCorners, DebrisPieces, VertexOffset);
	Cmd.SetResource(ERHI_SHADER_TYPE::VS, DebrisSlot);
	Cmd.SetCullMode(ERHI_CULLMODE::BACK);
}
