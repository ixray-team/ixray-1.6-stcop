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
#include "Atmosphere.h"
#include "SH_Texture.h"
#include "Shader.h"

class GfxCmdList;
class CEnvDescriptorMixer;
class CloudLayer;

// The sky of r_sky_model procedural: a clear sky by the sun's height, in place of the weather's two sky cubes. Every
// frame the sky seen from the ground is marched into a small table (sky_view) the sky is drawn from, and a cube of it
// (sky_cube) stands under the names of the weather's cubes, for everything that mirrors the sky or is lit by it. As the
// sun sinks under the horizon the weather's own sky, with its stars, comes in. docs/engine/procedural-sky.md
class ProceduralSky final
{
public:
	ProceduralSky() = default;
	ProceduralSky(const ProceduralSky&) = delete;
	ProceduralSky& operator=(const ProceduralSky&) = delete;
	~ProceduralSky();

	void Destroy();
	// The weather's sun as the air leaves it on the ground (r_sky_sun), in the frame's own copy of the weather, before
	// anything of the renderer reads it. A flash of lightning keeps its colour
	void LightWeather(CEnvDescriptorMixer& Env);
	// A colour of the weather's sun through the same air
	Fvector3 SunColour(const Fvector3& Weather) const;
	// By the frame's weather, before its constants: whether the sky is drawn this frame and how bright
	void Prepare();
	// The table, and the cube if the sky has changed; before anything of the frame reads the sky
	void Render(GfxCmdList& Cmd);
	bool IsActive() const { return IsOn; }
	// What stands for the weather's sky cubes, null while they stand themselves
	CTexture* StandIn() const { return IsStanding ? Cube._get() : nullptr; }
	CTexture* DiffuseMap() const { return IsStanding ? Diffuse._get() : nullptr; }
	CTexture* View() const { return ViewTable._get(); }
	// The mean light of the weather's sky turned into this sky's, as far as it shows; linear. Over: the clouds it is seen
	// through, none for the light that falls on them. IsFlashed: with a flash of lightning on those
	void MixLight(Fvector3& Light, const CloudLayer* Over = nullptr, bool IsFlashed = true, bool IsHorizontal = false) const;
	// How much of the weather's light is this sky's to set, by day and by night: all but the share of the weather's own cubes
	// (sky_cubemap), 0 with r_sky_model textures
	float OwnShare(const CEnvDescriptorMixer& Env) const;
	// What the air lets through of a sun this high (the sine) to a place this many kilometres over the ground; all of it
	// where the sun's colour is not this sky's
	Fvector3 SunThroughAt(float Over, float SunUp) const;
	// By that, linear: the weather's sun on what is not in the level's shadows, with no fade by the horizon, and the sun of a
	// clear day, 1 with it halfway up; the latter is black for the moon
	Fvector3 HighSun(const CEnvDescriptorMixer& Env, const Fvector3& Through) const;
	Fvector3 ClearSun(const Fvector3& Through) const;
	// The aerosol, 1 a clear day's, whatever sky is drawn
	float AirHaze() const;
	// The tables of the air (common\sky_air.hlsli): what it lets through, what it scatters more than once; null before they are made
	CTexture* ThroughTable() const { return Transmittance._get(); }
	CTexture* MultipleTable() const { return Multiple._get(); }
	// The disc of the sun (effects\sun_disc.hlsl) for the frame, once its clouds are known: over them the sun is as bright as
	// it lights them
	void LightDisc(const CloudLayer& Clouds);
	bool HasDisc() const { return IsOn && DiscHigh.w > 0.0f; }
	// How much of the sun's sprite the disc stands for: none of the moon's
	float DiscShare() const { return OwnDisc; }
	// The light over this sky's horizon, linear, by the terms of Atmosphere::Horizon; how much of the sky is this one is
	// returned, 0 while it is not drawn
	float Horizon(Fvector3 (&Terms)[3]);
	// How many times brighter a stroke of lightning makes the weather's sky this frame
	static float Flash(const CEnvDescriptorMixer& Env);

	// xyz: the way to the sun, w: how much of the sky is this one, the rest the weather's
	Fvector4 Sun = { 0.0f, 1.0f, 0.0f, 0.0f };
	// x: the light a texel of the table stands for, y: the table's unit, z: the aerosol (r_sky_haze and the weather's), w: the weather's
	// blend between its two cubes
	Fvector4 Air = { 0.0f, 0.0f, 0.0f, 0.0f };
	// sky_disc_high and sky_disc_low of fixed_cb.hlsli
	Fvector4 DiscHigh = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 DiscLow = { 0.0f, 0.0f, 0.0f, 0.0f };

private:
	bool IsWanted() const;
	void BuildAir(float Haze);
	void TakeMean(float SunUp);
	// The weather's light, linear, in the air's colour and tinted by its own hue
	Fvector3 Tint(const Fvector3& Light, const Fvector3& Through) const;
	bool Make();
	bool MakeTables();

	Atmosphere Tables;
	// The unit of the sky table is the horizontal white response at 45 degrees.
	float Unit = 1.0f;
	Fvector3 Horizontal = {};
	Fvector3 Mean = { 0.0f, 0.0f, 0.0f };
	float MeanSunUp = 2.0f;
	Fvector3 Rim[3] = {};
	float RimSunUp = 2.0f;
	// The tables are newer than their textures
	bool IsAirNew = false;

	// What the air lets through of the sun, and that light's brightness with the sun halfway up
	Fvector3 SunThrough = { 1.0f, 1.0f, 1.0f };
	float SunUnit = 1.0f;
	// How much of the sun's colour is this one, the rest the weather's
	float SunShare = 0.0f;
	float OwnDisc = 0.0f;

	ref_texture Transmittance;
	ref_texture Multiple;
	ref_texture ViewTable;
	ref_texture Cube;
	ref_texture Diffuse;
	nri::Descriptor* DiffuseWrite = nullptr;
	ref_cs DiffusePass;
	// The weather's two cubes, whatever stands under their own names
	ref_texture Weather[2];
	nri::Descriptor* ViewWrite = nullptr;
	xr_vector<nri::Descriptor*> CubeWrites;
	ref_cs ViewPass;
	ref_cs CubePass;

	bool IsOn = false;
	bool IsStanding = false;
	// Not made again until the sky is turned off
	bool HasFailed = false;
	// What the table and the cube were last drawn by
	float ViewSunUp = 2.0f;
	Fvector4 CubeSun = { 0.0f, 0.0f, 0.0f, -1.0f };
	float CubeScale = -1.0f;
	// The weather's sky that is in the cube: its colour, its turn, its two cubes and the blend between them
	Fvector4 CubeWeather = { 0.0f, 0.0f, 0.0f, 0.0f };
	float CubeBlend = -1.0f;
	nri::Descriptor* CubeViews[2] = {};
	// The map of the clouds that is in the cube (CloudLayer::DomeTurn)
	u32 CubeClouds = 0;
	// The high clouds in it: CloudWisps::Turn, and how much they cover
	u32 CubeWisps = 0;
	float CubeWispShare = 0.0f;
};
