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
#include "Atmosphere.h"
#include "../../xrCore/TaskPool.h"

namespace
{
constexpr float Ground = 6360.0f;
constexpr float Top = 100.0f;
// The eye stands here whatever the level's height: a level is a point to the sky
constexpr float EyeHeight = 0.1f;
constexpr float RayleighScattering[3] = { 0.005802f, 0.013558f, 0.0331f };
constexpr float MieScattering = 0.003996f;
constexpr float MieExtinction = 0.00444f;
constexpr float OzoneAbsorption[3] = { 0.00065f, 0.001881f, 0.000085f };
constexpr float MieForward = 0.8f;
constexpr float GroundAlbedo = 0.29f;
// The sun's disc across, radians: how fast the planet's shadow takes it
constexpr float SunDisc = 0.0093f;

float Root(float Value)
{
	return std::sqrt(std::max(Value, 0.0f));
}

// The square of the way from a height to the horizon. By the height and never by the distance to the planet's middle:
// a float holds that one to half a metre
float HorizonSquare(float Height)
{
	return Height * (2.0f * Ground + Height);
}

float ToTop(float Height, float Up)
{
	const float Radius = Ground + Height;
	return std::max(-Radius * Up + Root(Radius * Radius * Up * Up + HorizonSquare(Top) - HorizonSquare(Height)), 0.0f);
}

float HeightAlong(float Height, float Up, float Way)
{
	const float Square = HorizonSquare(Height) + Way * Way + 2.0f * (Ground + Height) * Way * Up;
	return std::max(Square / (Root(Square + Ground * Ground) + Ground), 0.0f);
}

Fvector3 Bilinear(const xr_vector<Fvector4>& Table, u32 Width, u32 Height, float U, float V)
{
	const float X = std::clamp(U, 0.0f, 1.0f) * float(Width - 1);
	const float Y = std::clamp(V, 0.0f, 1.0f) * float(Height - 1);
	const u32 Column = std::min(u32(X), Width - 2);
	const u32 Row = std::min(u32(Y), Height - 2);
	const float Right = X - float(Column);
	const float Down = Y - float(Row);
	const Fvector4* const Texel = &Table[Row * Width + Column];
	Fvector3 Result;

	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		const float Upper = Texel[0][Channel] + (Texel[1][Channel] - Texel[0][Channel]) * Right;
		const float Lower = Texel[Width][Channel] + (Texel[Width + 1][Channel] - Texel[Width][Channel]) * Right;
		Result[Channel] = Upper + (Lower - Upper) * Down;
	}

	return Result;
}
} // namespace

Atmosphere::Medium Atmosphere::MediumAt(float Height) const
{
	const float Rayleigh = std::exp(-Height / 8.0f);
	const float Mie = std::exp(-Height / 1.2f) * BuiltHaze;
	const float Ozone = std::max(1.0f - std::abs(Height - 25.0f) / 15.0f, 0.0f);
	Medium Result;
	Result.Mie = MieScattering * Mie;

	for (u32 Channel = 0; Channel < 3; ++Channel)
	{
		Result.Rayleigh[Channel] = RayleighScattering[Channel] * Rayleigh;
		Result.Extinction[Channel] = Result.Rayleigh[Channel] + MieExtinction * Mie + OzoneAbsorption[Channel] * Ozone;
	}

	return Result;
}

// The table by Bruneton's parameters: across, the way to the top of the air between the shortest and the longest there
// is from the height; down, the way to the horizon
Fvector3 Atmosphere::SunLight(float Height, float SunUp) const
{
	const float At = std::clamp(Height, 0.0f, Top);
	const float Horizon = Root(HorizonSquare(At));
	const float Seen = std::clamp((SunUp + Horizon / (Ground + At)) / SunDisc + 0.5f, 0.0f, 1.0f);

	if (Seen <= 0.0f)
	{
		return { 0.0f, 0.0f, 0.0f };
	}

	const float Longest = Root(HorizonSquare(Top));
	const float Shortest = Top - At;
	const float Across = (ToTop(At, SunUp) - Shortest) / (Horizon + Longest - Shortest);
	Fvector3 Result = Bilinear(Transmittance, TransmittanceWidth, TransmittanceHeight, Across, Horizon / Longest);
	return Result.mul(Seen);
}

Fvector3 Atmosphere::SunAtGround(float SunUp) const
{
	return SunLight(EyeHeight, SunUp);
}

Fvector3 Atmosphere::SunAbove(float Over, float SunUp) const
{
	return SunLight(EyeHeight + Over, SunUp);
}

Fvector3 Atmosphere::MultipleLight(float Height, float SunUp) const
{
	return Bilinear(Multiple, MultipleSize, MultipleSize, SunUp * 0.5f + 0.5f, Height / Top);
}

Atmosphere::March Atmosphere::Integrate(float Height, float RayUp, float SunUp, float SunAlong, u32 Steps, const float* Phases) const
{
	const float Radius = Ground + Height;
	const float Hit = Radius * Radius * RayUp * RayUp - HorizonSquare(Height);
	const bool HitsGround = RayUp < 0.0f && Hit >= 0.0f;
	const float Length = HitsGround ? -Radius * RayUp - Root(Hit) : ToTop(Height, RayUp);
	Fvector3 Left = { 1.0f, 1.0f, 1.0f };
	March Result = { { 0.0f, 0.0f, 0.0f }, { 0.0f, 0.0f, 0.0f } };

	for (u32 Step = 0; Step < Steps; ++Step)
	{
		// The steps grow with the square of the way: the thick air is by the eye
		const float From = _sqr(float(Step) / float(Steps));
		const float To = _sqr(float(Step + 1) / float(Steps));
		const float Way = Length * (From + (To - From) * 0.3f);
		const float Stretch = Length * (To - From);
		const float At = HeightAlong(Height, RayUp, Way);
		const float Up = std::clamp((Radius * SunUp + Way * SunAlong) / (Ground + At), -1.0f, 1.0f);
		const Medium Air = MediumAt(At);
		const Fvector3 Sun = SunLight(At, Up);
		const Fvector3 Around = Phases ? MultipleLight(At, Up) : Fvector3{ 0.0f, 0.0f, 0.0f };

		for (u32 Channel = 0; Channel < 3; ++Channel)
		{
			const float Scattering = Air.Rayleigh[Channel] + Air.Mie;
			const float Through = std::exp(-Air.Extinction[Channel] * Stretch);
			const float Held = Left[Channel] * (1.0f - Through) / std::max(Air.Extinction[Channel], 1e-9f);
			const float Once = Phases ? Air.Rayleigh[Channel] * Phases[0] + Air.Mie * Phases[1] : Scattering / (4.0f * PI);
			Result.Light[Channel] += Held * (Sun[Channel] * Once + Around[Channel] * Scattering);
			Result.Again[Channel] += Held * Scattering;
			Left[Channel] *= Through;
		}
	}

	if (!Phases && HitsGround)
	{
		const float Up = std::clamp((Radius * SunUp + Length * SunAlong) / Ground, -1.0f, 1.0f);
		const Fvector3 Sun = SunLight(0.0f, Up);

		for (u32 Channel = 0; Channel < 3; ++Channel)
		{
			Result.Light[Channel] += Left[Channel] * Sun[Channel] * std::max(Up, 0.0f) * GroundAlbedo / PI;
		}
	}

	return Result;
}

void Atmosphere::Build(float Haze)
{
	PROF_EVENT("Atmosphere::Build");
	constexpr u32 DepthSteps = 40;
	constexpr u32 Directions = 32;
	constexpr u32 LightSteps = 16;
	BuiltHaze = Haze;
	Transmittance.resize(TransmittanceWidth * TransmittanceHeight);
	Multiple.resize(MultipleSize * MultipleSize);
	const float Longest = Root(HorizonSquare(Top));

	xr_parallel_for(0u, TransmittanceHeight, [&](u32 Row)
	{
		const float Horizon = Longest * float(Row) / float(TransmittanceHeight - 1);
		const float Height = Horizon * Horizon / (Root(Horizon * Horizon + Ground * Ground) + Ground);
		const float Shortest = Top - Height;

		for (u32 Column = 0; Column < TransmittanceWidth; ++Column)
		{
			const float Way = Shortest + (Horizon + Longest - Shortest) * float(Column) / float(TransmittanceWidth - 1);
			const float Up = Way < 1e-3f ? 1.0f : std::clamp((Longest * Longest - Horizon * Horizon - Way * Way) / (2.0f * (Ground + Height) * Way), -1.0f, 1.0f);
			Fvector3 Depth = { 0.0f, 0.0f, 0.0f };

			for (u32 Step = 0; Step < DepthSteps; ++Step)
			{
				const Medium Air = MediumAt(HeightAlong(Height, Up, Way * (float(Step) + 0.5f) / float(DepthSteps)));
				Depth.mad(Air.Extinction, Way / float(DepthSteps));
			}

			Transmittance[Row * TransmittanceWidth + Column].set(std::exp(-Depth.x), std::exp(-Depth.y), std::exp(-Depth.z), 1.0f);
		}
	});

	xr_parallel_for(0u, MultipleSize, [&](u32 Row)
	{
		const float Height = std::clamp(Top * float(Row) / float(MultipleSize - 1), 0.01f, Top - 0.01f);

		for (u32 Column = 0; Column < MultipleSize; ++Column)
		{
			const float SunUp = float(Column) / float(MultipleSize - 1) * 2.0f - 1.0f;
			Fvector3 Light = { 0.0f, 0.0f, 0.0f };
			Fvector3 Again = { 0.0f, 0.0f, 0.0f };

			for (u32 Index = 0; Index < Directions; ++Index)
			{
				const float Up = 1.0f - 2.0f * (float(Index) + 0.5f) / float(Directions);
				const float Turn = PI_MUL_2 * (float(Index) + 0.5f) * 0.61803399f;
				const float Along = Up * SunUp + Root(1.0f - Up * Up) * Root(1.0f - SunUp * SunUp) * std::cos(Turn);
				const March Ray = Integrate(Height, Up, SunUp, Along, LightSteps, nullptr);
				Light.mad(Ray.Light, 1.0f / float(Directions));
				Again.mad(Ray.Again, 1.0f / float(Directions));
			}

			// Every further scattering is the one before it dimmed by the same share: the sum of the series
			Fvector4& Texel = Multiple[Row * MultipleSize + Column];

			for (u32 Channel = 0; Channel < 3; ++Channel)
			{
				Texel[Channel] = Light[Channel] / (1.0f - std::min(Again[Channel], 0.999f));
			}

			Texel.w = 1.0f;
		}
	});
}

Fvector3 Atmosphere::SkyLight(float Up, float SunUp, float TurnCosine) const
{
	constexpr u32 Steps = 16;
	const float Along = Up * SunUp + Root(1.0f - Up * Up) * Root(1.0f - SunUp * SunUp) * TurnCosine;
	const float Square = MieForward * MieForward;
	const float Phases[2] = {
		3.0f * (1.0f + Along * Along) / (16.0f * PI),
		3.0f * (1.0f - Square) * (1.0f + Along * Along) / (8.0f * PI * (2.0f + Square) * std::pow(1.0f + Square - 2.0f * MieForward * Along, 1.5f))
	};
	return Integrate(EyeHeight, Up, SunUp, Along, Steps, Phases).Light;
}

Fvector3 Atmosphere::SkyMean(float SunUp, Fvector3* Diffuse) const
{
	constexpr u32 Turns = 8;
	constexpr u32 Rows = 8;
	Fvector3 Mean = { 0.0f, 0.0f, 0.0f };
	Fvector3 Horizontal = {};

	for (u32 Row = 0; Row < Rows; ++Row)
	{
		const float Up = (float(Row) + 0.5f) / float(Rows);

		for (u32 Turn = 0; Turn < Turns; ++Turn)
		{
			const Fvector3 Light = SkyLight(Up, SunUp, std::cos(PI * (float(Turn) + 0.5f) / float(Turns)));
			Mean.mad(Light, 1.0f / float(Turns * Rows));
			Horizontal.mad(Light, 2.0f * Up / float(Turns * Rows));
		}
	}

	// Equal solid angles over the upper hemisphere, E / pi for a horizontal white plane.
	if (Diffuse)
	{
		*Diffuse = Horizontal;
	}
	return Mean;
}

void Atmosphere::Horizon(float SunUp, Fvector3 (&Terms)[3]) const
{
	constexpr u32 Turns = 8;
	// The sines of one, three and a half and seven degrees
	constexpr float Heights[] = { 0.02f, 0.06f, 0.12f };
	constexpr float Weight = 1.0f / float(Turns * std::size(Heights));

	for (Fvector3& Term : Terms)
	{
		Term.set(0.0f, 0.0f, 0.0f);
	}

	for (u32 Turn = 0; Turn < Turns; ++Turn)
	{
		const float Angle = PI * (float(Turn) + 0.5f) / float(Turns);

		for (const float Up : Heights)
		{
			const Fvector3 Light = SkyLight(Up, SunUp, std::cos(Angle));
			Terms[0].mad(Light, Weight);
			Terms[1].mad(Light, 2.0f * Weight * std::cos(Angle));
			Terms[2].mad(Light, 2.0f * Weight * std::cos(2.0f * Angle));
		}
	}
}
