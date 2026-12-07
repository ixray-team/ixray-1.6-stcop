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
#include "GrassWind.h"
#include "GrassTables.h"
#include "../../xrEngine/IGame_Level.h"
#include "../../xrEngine/GameMtlLib.h"
#include "../../xrEngine/Nature/NatureWind.h"
#include "GpuSceneInternal.h"

namespace
{
constexpr u32 CellsPerGrassCell = u32(float(GRASS_CELL_SIDE) / GrassWind::FlowSide);
constexpr s32 GroundRadius = 4; // in cells, of the square the regional ground is opened with
constexpr float ObstacleRise = 2.0f;
// Bits of a cell: its free neighbours along +x, -x, +z, -z, and whether the solve moves it
constexpr u8 Solved = 16;
constexpr float Shares[16] = { 0.0f, 1.0f, 1.0f, 0.5f, 1.0f, 0.5f, 0.5f, 1.0f / 3.0f, 1.0f, 0.5f, 0.5f, 1.0f / 3.0f, 0.5f, 1.0f / 3.0f, 1.0f / 3.0f, 0.25f };

u32 FlowStamp = 0;

// One pass of a square filter along an axis: the lowest (IsMax false) or the highest of the cells within GroundRadius
void Spread(const xr_vector<float>& From, xr_vector<float>& To, u32 Wide, u32 Deep, bool IsAlongX, bool IsMax)
{
	for (u32 Z = 0; Z < Deep; ++Z)
	{
		for (u32 X = 0; X < Wide; ++X)
		{
			float Value = IsMax ? -flt_max : flt_max;

			for (s32 Step = -GroundRadius; Step <= GroundRadius; ++Step)
			{
				const s32 AtX = s32(X) + (IsAlongX ? Step : 0), AtZ = s32(Z) + (IsAlongX ? 0 : Step);

				if (AtX >= 0 && AtZ >= 0 && AtX < s32(Wide) && AtZ < s32(Deep))
				{
					const float Cell = From[size_t(AtZ) * Wide + size_t(AtX)];
					Value = IsMax ? std::max(Value, Cell) : std::min(Value, Cell);
				}
			}

			To[size_t(Z) * Wide + X] = Value;
		}
	}
}

// laplace(Phi) = 0 over the solved cells by red-black over-relaxation, from the border's own linear function, Phi fixed
// on the grid's border to the cells' x (Axis 0) or z (Axis 1) in metres
void Solve(const xr_vector<u8>& Sides, u32 Wide, u32 Deep, u32 Axis, xr_vector<float>& Phi)
{
	Phi.resize(size_t(Wide) * Deep);

	for (u32 Z = 0; Z < Deep; ++Z)
	{
		for (u32 X = 0; X < Wide; ++X)
		{
			Phi[size_t(Z) * Wide + X] = float(Axis ? Z : X) * GrassWind::FlowSide;
		}
	}

	// The factor that converges fastest for the larger side, about 1.98 for 360 cells
	const u32 Side = std::max(Wide, Deep);
	const float Relax = 2.0f / (1.0f + std::sin(PI / float(Side)));

	for (u32 Sweep = 0; Sweep < 2 * Side; ++Sweep)
	{
		for (u32 Colour = 0; Colour < 2; ++Colour)
		{
			for (u32 Z = 1; Z + 1 < Deep; ++Z)
			{
				for (u32 X = 1 + ((Z + Colour) & 1); X + 1 < Wide; X += 2)
				{
					const size_t Index = size_t(Z) * Wide + X;
					const u8 Cell = Sides[Index];

					if (!(Cell & Solved))
					{
						continue;
					}

					const float Sum = (Cell & 1 ? Phi[Index + 1] : 0.0f) + (Cell & 2 ? Phi[Index - 1] : 0.0f) + (Cell & 4 ? Phi[Index + Wide] : 0.0f) + (Cell & 8 ? Phi[Index - Wide] : 0.0f);
					Phi[Index] += Relax * (Sum * Shares[Cell & 15] - Phi[Index]);
				}
			}
		}
	}
}

// The gradient of a solve at a cell: central between two free neighbours, one-sided beside an obstacle or the border
Fvector2 Slope(const xr_vector<float>& Phi, const xr_vector<u8>& Sides, size_t Index, u32 Wide)
{
	const u8 Cell = Sides[Index];
	const auto Along = [&](u8 Next, u8 Prev, size_t Step)
	{
		const float Ahead = Cell & Next ? Phi[Index + Step] : Phi[Index], Behind = Cell & Prev ? Phi[Index - Step] : Phi[Index];
		return (Cell & (Next | Prev)) == (Next | Prev) ? (Ahead - Behind) / (2.0f * GrassWind::FlowSide) : (Ahead - Behind) / GrassWind::FlowSide;
	};

	return { Along(1, 2, 1), Along(4, 8, Wide) };
}

u16 Half(float Value)
{
	const u32 Bits = std::bit_cast<u32>(Value);
	const s32 Exponent = s32((Bits >> 23) & 0xFF) - 127 + 15;
	const u32 Sign = (Bits >> 16) & 0x8000;
	return u16(Exponent <= 0 ? Sign : Sign | u32(std::min(Exponent, 30)) << 10 | ((Bits >> 13) & 0x3FF));
}
} // namespace

float GrassWind::Single(u16 Value)
{
	const u32 Exponent = (Value >> 10) & 0x1F;
	return std::bit_cast<float>(u32(Value & 0x8000) << 16 | (Exponent ? (Exponent + 112) << 23 | u32(Value & 0x3FF) << 13 : 0));
}

void GrassWind::Build(const GrassTables& Tables)
{
	Release();
	const u32 Wide = Tables.CellsWide * CellsPerGrassCell, Deep = Tables.CellsDeep * CellsPerGrassCell;

	if (Wide < 3 || Deep < 3)
	{
		return;
	}

	const size_t Count = size_t(Wide) * Deep;
	CDB::MODEL* Model = g_pGameLevel->ObjectSpace.GetStaticModel();
	const Fbox& Bounds = g_pGameLevel->ObjectSpace.GetBoundingVolume();
	const Fvector Down = { 0.0f, -1.0f, 0.0f };
	const float Drop = Bounds.max.y - Bounds.min.y + 2.0f;
	xr_vector<float> Top(Count), Ground(Count);
	CTimer Timer;
	Timer.Start();

	// The top surface: the highest solid triangle under each cell's middle, the box's bottom where there is none
	xr_parallel_for(size_t(0), size_t(Deep), [&](size_t Z)
	{
		CDB::COLLIDER Collider;

		for (u32 X = 0; X < Wide; ++X)
		{
			const Fvector Start = { Tables.Corner.x + (float(X) + 0.5f) * FlowSide, Bounds.max.y + 1.0f, Tables.Corner.y + (float(Z) + 0.5f) * FlowSide };
			float Nearest = Drop;
			Collider.ray_query(Model, Start, Down, Drop);

			for (const CDB::RESULT& Hit : Collider.r_vec())
			{
				Nearest = Hit.range < Nearest && !GMLib.GetMaterialByIdx(Hit.material)->Flags.test(SGameMtl::flPassable) ? Hit.range : Nearest;
			}

			Top[Z * Wide + X] = Nearest < Drop ? Start.y - Nearest : Bounds.min.y;
		}
	});

	const u32 RayTime = Timer.GetElapsed_ms();
	Timer.Start();

	// The regional ground: the tops opened by a square, so that what is narrower than it goes
	xr_vector<float> Scratch(Count);
	Spread(Top, Scratch, Wide, Deep, true, false);
	Spread(Scratch, Ground, Wide, Deep, false, false);
	Spread(Ground, Scratch, Wide, Deep, true, true);
	Spread(Scratch, Ground, Wide, Deep, false, true);

	xr_vector<u8> Sides(Count, 0);
	u32 Obstacles = 0;
	const auto IsFree = [&](s32 X, s32 Z) { return X >= 0 && Z >= 0 && X < s32(Wide) && Z < s32(Deep) && Top[size_t(Z) * Wide + size_t(X)] - Ground[size_t(Z) * Wide + size_t(X)] <= ObstacleRise; };

	for (u32 Z = 0; Z < Deep; ++Z)
	{
		for (u32 X = 0; X < Wide; ++X)
		{
			const s32 AtX = s32(X), AtZ = s32(Z);
			u8& Cell = Sides[size_t(Z) * Wide + X];
			Cell = u8(IsFree(AtX + 1, AtZ) | IsFree(AtX - 1, AtZ) << 1 | IsFree(AtX, AtZ + 1) << 2 | IsFree(AtX, AtZ - 1) << 3);
			const bool IsOpen = IsFree(AtX, AtZ);
			Obstacles += !IsOpen;
			Cell |= IsOpen && (Cell & 15) && X && Z && X + 1 < Wide && Z + 1 < Deep ? Solved : 0;
		}
	}

	xr_vector<float> Phi[2];
	xr_parallel_for(size_t(0), size_t(2), [&](size_t Axis) { Solve(Sides, Wide, Deep, u32(Axis), Phi[Axis]); });
	const u32 SolveTime = Timer.GetElapsed_ms();

	xr_vector<u16>& Texels = Velocity;
	Texels.assign(Count * 4, 0);
	float Fastest = 0.0f;

	for (size_t Index = 0; Index < Count; ++Index)
	{
		if (!IsFree(s32(Index % Wide), s32(Index / Wide)))
		{
			continue;
		}

		// A gap one cell wide and a corner are singular in the solve: the wind is taken as no faster than MaxGain there
		constexpr float MaxGain = 2.5f;
		Fvector2 AlongX = Slope(Phi[0], Sides, Index, Wide), AlongZ = Slope(Phi[1], Sides, Index, Wide);
		Fastest = std::max(Fastest, AlongX.magnitude());
		AlongX.mul(std::min(MaxGain / std::max(AlongX.magnitude(), MaxGain), 1.0f));
		AlongZ.mul(std::min(MaxGain / std::max(AlongZ.magnitude(), MaxGain), 1.0f));
		const float Velocity[4] = { AlongX.x, AlongX.y, AlongZ.x, AlongZ.y };

		for (u32 Channel = 0; Channel < 4; ++Channel)
		{
			Texels[Index * 4 + Channel] = Half(Velocity[Channel]);
		}
	}

	nri::TextureDesc Desc = {};
	Desc.type = nri::TextureType::TEXTURE_2D;
	Desc.usage = nri::TextureUsageBits::SHADER_RESOURCE;
	Desc.format = nri::Format::RGBA16_SFLOAT;
	Desc.width = nri::Dim_t(Wide);
	Desc.height = nri::Dim_t(Deep);
	Desc.depth = 1;
	Desc.mipNum = 1;
	Desc.layerNum = 1;
	Desc.sampleNum = 1;
	const nri::TextureSubresourceUploadDesc Level = { Texels.data(), 1, Wide * 8, Wide * Deep * 8 };

	if (Wide > UINT16_MAX || Deep > UINT16_MAX || Api.CreateCommittedTexture(*GRHI->Nri->Device, nri::MemoryLocation::DEVICE, 0.0f, Desc, Flow) != nri::Result::SUCCESS)
	{
		Flow = nullptr;
		return;
	}

	Api.SetDebugName(Flow, "Grass wind flow");
	nri::TextureUploadDesc Upload = {};
	Upload.subresources = &Level;
	Upload.texture = Flow;
	Upload.after = { nri::AccessBits::SHADER_RESOURCE, nri::Layout::SHADER_RESOURCE, nri::StageBits::ALL };
	Upload.planes = nri::PlaneBits::ALL;
	GRHI->Nri->UploadData(&Upload, 1, nullptr, 0);

	nri::TextureViewDesc Read = {};
	Read.texture = Flow;
	Read.type = nri::TextureView::TEXTURE;
	Read.mipNum = 1;
	Read.layerNum = 1;
	Api.CreateTextureView(Read, View);

	// The painted flow on the same cells: its grid is the nature field's, which the tables' covers from the same corner
	xr_vector<u32> Paint(Count);
	PaintTexels(0, 0, Wide, Deep, Paint.data());
	Irect Taken;
	Nature::LevelWind().TakeDirtyFlow(Taken);
	Desc.format = nri::Format::RGBA8_SNORM;

	if (Api.CreateCommittedTexture(*GRHI->Nri->Device, nri::MemoryLocation::DEVICE, 0.0f, Desc, Painted) != nri::Result::SUCCESS)
	{
		Painted = nullptr;
		Release();
		return;
	}

	Api.SetDebugName(Painted, "Grass wind painted flow");
	const nri::TextureSubresourceUploadDesc PaintLevel = { Paint.data(), 1, Wide * 4, Wide * Deep * 4 };
	Upload.subresources = &PaintLevel;
	Upload.texture = Painted;
	GRHI->Nri->UploadData(&Upload, 1, nullptr, 0);
	Read.texture = Painted;
	Api.CreateTextureView(Read, PaintedView);

	// The tops on the same cells, for what the wind carries along the ground (GpuSceneDebris.cpp)
	Desc.format = nri::Format::R32_SFLOAT;

	if (Api.CreateCommittedTexture(*GRHI->Nri->Device, nri::MemoryLocation::DEVICE, 0.0f, Desc, Heights) != nri::Result::SUCCESS)
	{
		Heights = nullptr;
		Release();
		return;
	}

	Api.SetDebugName(Heights, "Grass wind heights");
	const nri::TextureSubresourceUploadDesc HeightLevel = { Top.data(), 1, Wide * 4, Wide * Deep * 4 };
	Upload.subresources = &HeightLevel;
	Upload.texture = Heights;
	GRHI->Nri->UploadData(&Upload, 1, nullptr, 0);
	Read.texture = Heights;
	Api.CreateTextureView(Read, HeightsView);
	Corner = Tables.Corner;
	CellsWide = Wide;
	CellsDeep = Deep;
	Built = ++FlowStamp;
	Msg("* [grass] wind flow: %u x %u cells of %.0f m, %u obstacles, the wind sped up %.2f times at most; tops %u ms, flow %u ms", Wide, Deep, FlowSide, Obstacles, Fastest, RayTime, SolveTime);
}

void GrassWind::Release()
{
	if (Flow)
	{
		Api.DestroyDescriptor(View);
		Api.DestroyTexture(Flow);
	}

	if (Painted)
	{
		Api.DestroyDescriptor(PaintedView);
		Api.DestroyTexture(Painted);
	}

	if (Heights)
	{
		Api.DestroyDescriptor(HeightsView);
		Api.DestroyTexture(Heights);
	}

	*this = GrassWind();
}

void GrassWind::PaintTexels(u32 FirstX, u32 FirstZ, u32 Wide, u32 Deep, u32* Texels)
{
	const Nature::Wind& Air = Nature::LevelWind();
	const auto Byte = [](float Value) { return u32(u8(s8(std::clamp(iFloor(Value + 0.5f), -127, 127)))); };

	for (u32 Index = 0; Index < Wide * Deep; ++Index)
	{
		Fvector2 Velocity;
		u8 Weight = 0;
		Air.Flow(s32(FirstX + Index % Wide), s32(FirstZ + Index / Wide), Velocity, Weight);
		const float Scale = 127.0f / std::sqrt(std::max(Velocity.magnitude(), EPS_S) * Nature::Wind::MaxGain);
		Texels[Index] = Byte(Velocity.x * Scale) | Byte(Velocity.y * Scale) << 8 | u32(Weight >> 1) << 16;
	}
}

Fvector2 GrassWind::At(float X, float Z) const
{
	const Nature::Wind& Air = Nature::LevelWind();
	const float CellX = (X - Corner.x) / FlowSide, CellZ = (Z - Corner.y) / FlowSide;
	Fvector2 Base = Weather;

	// Both maps as the sampler filters them, between the middles of the cells and clamped to the grid
	if (CellsWide && CellX >= 0.0f && CellZ >= 0.0f && CellX <= float(CellsWide) && CellZ <= float(CellsDeep))
	{
		const float U = std::clamp(CellX, 0.5f, float(CellsWide) - 0.5f) - 0.5f, V = std::clamp(CellZ, 0.5f, float(CellsDeep) - 0.5f) - 0.5f;
		const u32 Left = u32(U), Back = u32(V);
		const float ShareX = U - float(Left), ShareZ = V - float(Back);
		float Turn[4] = {}, Paint[3] = {};

		for (u32 Tap = 0; Tap < 4; ++Tap)
		{
			const u32 AtX = std::min(Left + (Tap & 1), CellsWide - 1), AtZ = std::min(Back + (Tap >> 1), CellsDeep - 1);
			const float Share = (Tap & 1 ? ShareX : 1.0f - ShareX) * (Tap >> 1 ? ShareZ : 1.0f - ShareZ);
			const size_t Index = (size_t(AtZ) * CellsWide + AtX) * 4;
			Fvector2 Painted;
			u8 Weight = 0;
			Air.Flow(s32(AtX), s32(AtZ), Painted, Weight);

			for (u32 Channel = 0; Channel < 4; ++Channel)
			{
				Turn[Channel] += Share * Single(Velocity[Index + Channel]);
			}

			const float Packed = Share / std::sqrt(std::max(Painted.magnitude(), EPS_S) * Nature::Wind::MaxGain);
			Paint[0] += Packed * Painted.x;
			Paint[1] += Packed * Painted.y;
			Paint[2] += Share * float(Weight >> 1) / 127.0f;
		}

		// wind_painted of wind_field.hlsli
		const Fvector2 Turned = { Weather.x * Turn[0] + Weather.y * Turn[2], Weather.x * Turn[1] + Weather.y * Turn[3] };
		const float Speed = Weather.magnitude() * std::hypot(Paint[0], Paint[1]) * Nature::Wind::MaxGain;
		Base.set(Turned.x + (Paint[0] * Speed - Turned.x) * Paint[2], Turned.y + (Paint[1] * Speed - Turned.y) * Paint[2]);
	}

	// The boxes as scene_grass_wind.cs.hlsl blends them
	const float BaseSpeed = Base.magnitude();
	const Fvector2 BaseAlong = { Base.x / std::max(BaseSpeed, 1e-4f), Base.y / std::max(BaseSpeed, 1e-4f) };
	Fvector2 Wanted = { 0.0f, 0.0f };
	float Shares = 0.0f, Untouched = 1.0f;

	for (const Nature::WindBox& Box : Air.Boxes)
	{
		Fmatrix Turn;
		Turn.setHPB(Box.Rotation.x, Box.Rotation.y, Box.Rotation.z);
		const Fvector& Side = Turn.i;
		const Fvector& Ahead = Turn.k;
		const float AwayX = X - Box.Position.x, AwayZ = Z - Box.Position.z;
		const float HalfX = std::max(Box.Size.x * 0.5f, 0.05f), HalfZ = std::max(Box.Size.z * 0.5f, 0.05f), Flat = std::max(std::hypot(Ahead.x, Ahead.z), 1e-4f);
		const float Inside = 1.0f - std::max(std::abs(Side.x * AwayX + Side.z * AwayZ) / HalfX, std::abs(Ahead.x * AwayX + Ahead.z * AwayZ) / HalfZ);
		const float Share = std::clamp(Inside / std::max(Box.EdgeFade, 1e-3f), 0.0f, 1.0f) * Box.Weight;
		const Fvector2 Along = { BaseAlong.x + (Ahead.x / Flat - BaseAlong.x) * Box.Turn, BaseAlong.y + (Ahead.z / Flat - BaseAlong.y) * Box.Turn };
		const float Speed = Share * (Box.IsMetres ? Box.Speed : BaseSpeed * Box.Speed) / std::max(Along.magnitude(), 1e-3f);
		Wanted.set(Wanted.x + Along.x * Speed, Wanted.y + Along.y * Speed);
		Shares += Share;
		Untouched *= 1.0f - Share;
	}

	if (Shares > 0.0f)
	{
		Base.set(Base.x + (Wanted.x / Shares - Base.x) * (1.0f - Untouched), Base.y + (Wanted.y / Shares - Base.y) * (1.0f - Untouched));
	}

	return Base;
}
