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

class CEnvDescriptorMixer;

// The one unit of light the outdoors is lit by with r_sky_model procedural: 1 is a white surface that faces the noon sun of
// clear weather. The weather's colours are gamma and are decoded here, whatever multiplies a light does so after that.
// What the air holds around the eye, and what the sky sends on a level surface, is the mean of the sky that is drawn,
// its clouds included. docs/engine/light-units.md
class LightUnits final
{
public:
	static float Decode(float Value);
	static float Encode(float Light);
	static Fvector3 Decode(const Fvector3& Colour);
	static float Luminance(const Fvector3& Light);

	// The weather's sun in the frame's own copy of the weather, before anything of the renderer reads it
	void LightSun(CEnvDescriptorMixer& Env);
	// The weather's sun without a flash of lightning, as it lights a white surface that faces it: the one that reaches the
	// ground, and the one over clouds that cover this much of the sky, where the air lets this much through
	// (ProceduralSky::SunThroughAt)
	Fvector3 GroundSun() const;
	Fvector3 SunOver(float Cloudiness, const Fvector3& Through) const;
	// The mean light of the weather's own sky by its colour, through its two ambient cubes
	static Fvector3 WeatherSky(const Fvector3& Colour);
	// Once the sky and the clouds of the frame are known. Hemi and Ambient: the weather's, as the level's shaders take them
	void Settle(const Fvector3& Hemi, const Fvector3& Ambient);

	// How much of the light is by this unit, the rest as the weather has it: none with its own sky (sky_cubemap 1)
	float Share = 0.0f;
	float DiffuseScale = 0.0f;
	// What the level's shaders take for the light of an open sky, and the colour of the far fog; gamma
	Fvector3 Hemi = { 0.0f, 0.0f, 0.0f };
	Fvector3 FogColour = { 0.0f, 0.0f, 0.0f };
	// The mean light of the sky with its clouds and with a flash of lightning, linear, and what the weather's fog colour
	// does to its hue
	Fvector3 Sky = { 0.0f, 0.0f, 0.0f };
	Fvector3 FogTint = { 1.0f, 1.0f, 1.0f };

private:
	// Times the weather's gamma sun, for r2_sun_lumscale to multiply its light
	float SunScale = 1.0f;
};
