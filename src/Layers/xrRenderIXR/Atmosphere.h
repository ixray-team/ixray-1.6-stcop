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

// A clear sky's air round a planet (Hillaire, A Scalable and Production Ready Sky and Atmosphere Rendering Technique,
// 2020): what it lets through of the sun and what is scattered in it more than once, as tables that hold for any sun.
// Kilometres, heights over the sea. The same air is in shaders\common\sky_common.hlsli: change both.
// docs/engine/procedural-sky.md
class Atmosphere final
{
public:
	static constexpr u32 TransmittanceWidth = 256;
	static constexpr u32 TransmittanceHeight = 64;
	static constexpr u32 MultipleSize = 32;

	// Haze: the aerosol as a share of a clear day's
	void Build(float Haze);
	bool IsBuilt(float Haze) const { return !Transmittance.empty() && BuiltHaze == Haze; }

	// The mean light of the sky over the horizon for a sun that lights the air by 1; SunUp: the sine of the sun's height
	Fvector3 SkyMean(float SunUp, Fvector3* Diffuse = nullptr) const;

	// The light of the sky a little over the horizon, all round, as three terms: its mean, what grows with the cosine of
	// the turn from the sun's side, and with the cosine of twice that turn. So smooth that nothing of the sky shows in it
	void Horizon(float SunUp, Fvector3 (&Terms)[3]) const;

	// What is left of the sun's light on the ground, and this many kilometres over it: up there the sun sets later
	Fvector3 SunAtGround(float SunUp) const;
	Fvector3 SunAbove(float Over, float SunUp) const;

	const xr_vector<Fvector4>& TransmittanceTable() const { return Transmittance; }
	const xr_vector<Fvector4>& MultipleTable() const { return Multiple; }

private:
	struct Medium
	{
		Fvector3 Rayleigh;
		Fvector3 Extinction;
		float Mie;
	};

	struct March
	{
		Fvector3 Light;
		// What a light of 1 from every side would add, scattered once on the way
		Fvector3 Again;
	};

	Medium MediumAt(float Height) const;
	Fvector3 SunLight(float Height, float SunUp) const;
	Fvector3 MultipleLight(float Height, float SunUp) const;
	// Along a ray from a height. SunAlong: the cosine between the ray and the way to the sun. With no phases the light is
	// scattered evenly, once, and the ground sends some back: what the table of the further scattering is made from
	March Integrate(float Height, float RayUp, float SunUp, float SunAlong, u32 Steps, const float* Phases) const;
	// The sky's light from the ground. TurnCosine: of the turn from the sun's side
	Fvector3 SkyLight(float Up, float SunUp, float TurnCosine) const;

	xr_vector<Fvector4> Transmittance;
	xr_vector<Fvector4> Multiple;
	float BuiltHaze = -1.0f;
};
