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
#include "Shader.h"

class GfxCmdList;
struct NriBinding;

// The layer of clouds of r_clouds: where they are and how dense, for the passes that march them (common\clouds.hlsli). A map of
// large forms that repeats over the world, a profile that makes heaps of them by the height, a noise that takes billows out
// of those and a finer one that frays what is left; the wind carries each at a speed of its own. The noises' levels are made
// once. How deep they are to the sun and how much of the sky gets into them is a volume of its own, made a layer a frame.
// The sky shows them from a dome: a map of the ways up from the eye, made a part a frame while the two before it are
// blended, so nothing of it hangs on where the view looks. docs/engine/clouds.md
class CloudLayer final
{
public:
	CloudLayer() = default;
	CloudLayer(const CloudLayer&) = delete;
	CloudLayer& operator=(const CloudLayer&) = delete;
	~CloudLayer();

	void Destroy();
	// By the frame's weather and the way the sun's light goes, before its constants
	void Prepare(const Fvector3& Light);
	// The volumes that are not as the frame wants them; before the first pass that marches the clouds
	void Render(GfxCmdList& Cmd);
	// Whether there is anything to march; the volumes hold it once Render has run
	bool IsActive() const { return IsOn && !HasFailed; }
	// The old clouds and their mask are left out: these stand for them, a clear sky too
	bool IsReplacing() const { return ShadeMap.w > 0.0f; }
	// How much of the sky they hide this frame, 0 to 1: clouds next to nothing thick hide none of it
	float Cloudiness() const { return Closed() * Thickness(); }
	// The height of the middle of their layer, km
	float Middle() const { return (Now.Base + 0.5f * Now.Thickness) * 0.001f; }
	// The mean light of a clear sky, linear, made that of the sky with these clouds in it, seen from under them. IsFlashed: with a flash of lightning
	void Cover(Fvector3& Light, bool IsFlashed = true) const;
	// How fast the wind carries them, m/s, the tint of the light on them, and what its parts are multiplied by: the sun's
	// that has turned once, the sun's that has turned many times, the sky's and the ground's. With a clear sky too
	float Speed() const { return Now.Speed; }
	const Fvector3& Tint() const { return Now.Tint; }
	Fvector3 LightParts() const;
	// What they let through of the sun on the whole, 1 with none
	float SunThrough() const { return IsActive() ? SunWay.w : 1.0f; }
	// The two maps of the dome the sky is covered by, the older and the newer; null before the first is made
	CTexture* Dome(u32 Index) const { return IsActive() && HasLast ? Domes[Index == 0 && HasOld ? OldDome : LastDome]._get() : nullptr; }
	// What they take of the sun's disc, along with the dome (common\cloud_taken.hlsli)
	CTexture* Taken(u32 Index) const { return IsActive() && HasLast ? Takens[Index == 0 && HasOld ? OldDome : LastDome]._get() : nullptr; }
	// Another number for every map that is finished, 0 while there is none to show
	u32 DomeTurn() const { return Dome(1) ? DomesMade : 0; }
	CTexture* Noise() const { return LargeNoise.Volume._get(); }
	// The noise made and filled where it is not, clouds or none: for what reads it without them (the froxel fog's air).
	// Null where it cannot be; with the clouds turned off after them it is let go with them and made again here
	CTexture* NoiseFor(GfxCmdList& Cmd);
	// cloud_march of fixed_cb.hlsli
	Fvector4 MarchBy() const { return { float(Detail.Steps), float(Detail.SunSteps), float(Detail.ShadowSteps), float(Detail.Tiles) }; }
	// The map of what they leave of the sun (common\cloud_shadow.hlsli); none when they cast no shadow
	IRHISurface* Shadow() const;

	// cloud_layer, cloud_drift, cloud_weather, cloud_shade, cloud_shade_map, cloud_sky, cloud_sun, cloud_sun_low, cloud_air,
	// cloud_sun_way, cloud_light, cloud_dome_..., cloud_form, cloud_shape and cloud_drift_... of fixed_cb.hlsli
	Fvector4 Layer = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 Drift = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 Weather = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 Shade = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 ShadeMap = { 0.0f, 1.0f, 0.0f, 0.0f };
	Fvector4 SkyLight = { 0.0f, 0.0f, 0.0f, 1.0f };
	Fvector4 SunHigh = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 SunLow = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 AirLight = { 0.0f, 0.0f, 0.0f, 1.0f };
	Fvector4 SunWay = { 0.0f, 1.0f, 0.0f, 0.0f };
	Fvector4 Parts = { 1.0f, 1.0f, 1.0f, 0.0f };
	Fvector4 DomeNew = { 0.0f, 0.0f, 0.0f, -1.0f };
	Fvector4 DomeOld = { 0.0f, 0.0f, 0.0f, 1.0f };
	Fvector4 DomeLast = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 Form = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 Shape = { 1.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 FineDrift = { 0.0f, 0.0f, 1.0f, 1.0f };
	Fvector4 NoiseDrift = { 0.0f, 0.0f, 0.0f, 0.0f };
	Fvector4 ErosionDrift = { 0.0f, 0.0f, 0.0f, 0.0f };

private:
	// The mean of the sun's light at the top and at the base of the layer
	Fvector4 SunLight = { 0.0f, 0.0f, 0.0f, 0.0f };

	// What the clouds are this frame, by the weather or by the commands
	struct Settings
	{
		float Cover = 0.0f;
		float Density = 0.0f;
		float Base = 0.0f;
		float Thickness = 0.0f;
		float Speed = 0.0f;
		float Shadow = 0.0f;
		Fvector3 Tint = { 1.0f, 1.0f, 1.0f };
		// Times the light of the sun by one turn, by many, and of the sky and the ground
		Fvector3 Parts = { 1.0f, 1.0f, 1.0f };
		// How much thicker the air in front of them is made
		float Haze = 0.0f;
		// The shares of the cover that are stratus, stratocumulus, cumulus and storm, 1 in all
		Fvector4 Types = { 0.0f, 0.0f, 1.0f, 0.0f };
	};

	// The sizes of the maps and the steps of a ray, by r_cloud_quality and the commands over it
	struct Fineness
	{
		u32 DomeSize = 1024;
		u32 Steps = 96;
		u32 SunSteps = 2;
		u32 ShadowSize = 512;
		u32 ShadowSteps = 48;
		// A map of the dome is made in this many parts squared
		u32 Tiles = 4;

		bool operator==(const Fineness&) const = default;
	};

	// A volume of noise with its levels, made once of a file that is let go then
	struct MippedNoise
	{
		ref_texture Volume;
		ref_texture Source;
		xr_vector<nri::Descriptor*> Writes;
		ref_cs Pass;
		bool IsFilled = false;
	};

	static Settings Read();
	// The cover, a full one a little before 1: no sky shows through a rain
	float Closed() const;
	float FormOf() const;
	void ShapeUp();
	void Blow(const Fvector3& Along);
	// 0 for clouds next to nothing thick, 1 for any that show
	float Thickness() const;
	// What gets through of a sun this many metres along for one up
	float Through(float Flat) const;
	static Fineness Wanted();
	bool Make();
	static bool MakeNoise(MippedNoise& Of, const char* FileName, const char* Name, const char* PassName, ERHI_FORMAT Format);
	static bool FillNoise(GfxCmdList& Cmd, MippedNoise& Of);
	bool MakeLargeNoise();
	bool FillLargeNoise(GfxCmdList& Cmd);
	bool FillErosion(GfxCmdList& Cmd);
	u32 ReadShapes(NriBinding* Reads) const;
	// The maps whose size is a setting: the dome's and the shadow's
	bool MakeMaps();
	void DropMaps();
	bool Fill(GfxCmdList& Cmd);
	void Cast(const Fvector3& Light);
	void LightUp(const Fvector3& Light);
	// The mean light of a sky with these clouds in it, but for that of the air in front of them, Clear without them. Sent:
	// how much of the clouds' own gets through that air. Hidden: the share of the sky they hide
	Fvector3 Below(const Fvector3& Clear, float Sent, float& Hidden) const;
	void TurnDome(const Fvector3& Carried, bool IsLeap);
	bool DrawDome(GfxCmdList& Cmd);
	bool DrawLight(GfxCmdList& Cmd);

	Settings Now;
	Fineness Detail;

	ref_texture Map;
	ref_texture Profile;
	MippedNoise LargeNoise;
	MippedNoise FineNoise;
	// The light in the clouds, the layer of it made this frame, -1 all of them, and whether it is
	ref_texture LightVolume;
	nri::Descriptor* LightWrite = nullptr;
	ref_cs LightPass;
	int LightLayer = -1;
	bool IsLightMade = false;
	ref_rt ShadowMap;
	ref_cs ShadowPass;

	ref_texture Domes[3];
	nri::Descriptor* DomeWrites[3] = {};
	ref_texture Takens[3];
	nri::Descriptor* TakenWrites[3] = {};
	ref_cs DomePass;
	// Which of the maps is which, and how far the eye has gone from the clouds since each was begun
	u32 OldDome = 0;
	u32 LastDome = 1;
	u32 NextDome = 2;
	Fvector3 DomeWays[3] = {};
	Fvector3 DomeEye = { 0.0f, 0.0f, 0.0f };
	u32 DomeFrame = u32(-1);
	u32 DomesMade = 0;
	// The part of the next map that is made this frame, -1 all of it
	int DomeTile = -1;
	bool IsTileMade = false;
	bool HasOld = false;
	bool HasLast = false;

	bool IsOn = false;
	// Not made again until the clouds are turned off
	bool HasFailed = false;
	// NoiseFor could not make it: not tried again until the layer is let go
	bool HasNoNoise = false;
	u32 DriftFrame = u32(-1);
};
