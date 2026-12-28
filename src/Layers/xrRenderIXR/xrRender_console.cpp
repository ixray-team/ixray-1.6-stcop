#include "stdafx.h"
#include "xrRender_console.h"
#include "../../../shaders/common/debug_view.hlsli"
#include "dxRenderDeviceRender.h"
#include <cstdlib>

bool UseWeaponRainDrops = true;

u32 g_RainShading = 2;
float g_RainDropsOpacity = 1.f;
float g_RainDropsColorBlend = 0.01f;
float g_RainDropsRadius = 0.1f;
float g_RainDropsImpactRadius = 1.f;
float g_RainDropsNear = 1.f;
float g_RainDropsRefraction = 12.f;
float g_RainDropsTransmission = 0.8f;
float g_RainDropsFeather = 0.15f;
static xr_token RainShadingTokens[] =
{
	{"auto", 0},
	{"simplified", 1},
	{"pbr", 2},
	{nullptr, 0}
};

u32 g_RainDropsMode = 1;
static xr_token RainDropsModeTokens[] =
	{
		{"texture", 0},
		{"procedural", 1},
		{nullptr, 0}
};

int g_TextureTargetResolution = 8192;
int ps_r_texture_budget = 512;
float ps_r_lod_error = 1.0f;

u32 ps_r2_smapsize = 2048;
xr_token qsmapsize_token[] = {
	{ "1024", 1024 },
	{ "2048", 2048 },
	{ "3072", 3072 },
	{ "4096", 4096 },
	{ nullptr, 0   }
};

u32			ps_r_ssao_mode			=	2;

u32			ps_r_sun_shafts				=	2;
bool g_SunShaftsAlternative = true;
xr_token							qsun_shafts_token							[ ]={
	{ "st_opt_off",					0												},
	{ "st_opt_low",					1												},
	{ "st_opt_medium",				2												},
	{ "st_opt_high",				3												},
	{ nullptr,							0												}
};

u32 ps_r_shading_quality = 2;
u32 ps_r_lighting_quality = 1;
u32 ps_r_shadow_quality = 1;
u32 ps_r_culling_quality = 1;
u32 ps_r_grass_quality = 2;
bool ps_r_lamp_shadows = true;
int ps_r_aref_occlusion = 0;
int ps_r_scene_models = 1;
int ps_r_parallel_views = 0;
int ps_r_rendering_path = 0;
int ps_r_mesh_shaders = 1;
u32 g_ShadingQualityFrame = u32(-1);
u32 g_OcclusionModeFrame = 0;
u32 g_ForwardFlagsFrame = 0;
u32 g_MotionVectorsFrame = 0;
u32 ps_r_motion_vectors_quality = 1;
float ps_r_lambert_factor = 1.0f;
u32 ps_r_msaa = 0;
u32 ps_r_reflections_update_rate = 1;
u32 ps_r_offscreen_reflection_quality = 2;
float ps_r_reflections_cull_reach = 1.0f;
float ps_r_reflections_lod_error = 8.0f;
xr_token reflections_update_rate_token[] = { { "low", 0 }, { "medium", 1 }, { "high", 2 }, { nullptr, 0 } };
int ps_r_variable_shading = 0;

// Every preset takes the ids with the kept surfaces
u32 RenderingPath()
{
	return ps_r_rendering_path ? u32(ps_r_rendering_path) : 2u;
}

// Of the settings a thread compiles for, else of the frame
u32 ForwardShadingQuality()
{
	if (const ShaderSettings* Settings = ShaderSettingsScope::Current())
	{
		return Settings->ShadingQuality;
	}

	return g_ShadingQualityFrame == u32(-1) ? ps_r_shading_quality : g_ShadingQualityFrame;
}

bool ForwardDynamicLight()
{
	return ps_r_shading_quality >= 1;
}

// r_occlusion_quality: GTAO from low; low takes the normal built from the depth and keeps no history, medium the
// surfaces' normals at high shading quality and a history of the frames before; high runs as medium
static u32 OcclusionQuality()
{
	if (const ShaderSettings* Settings = ShaderSettingsScope::Current())
	{
		return Settings->HasOcclusion() ? Settings->OcclusionMode : 0;
	}

	return g_ShadingQualityFrame == u32(-1) ? ps_r_ssao_mode : g_OcclusionModeFrame;
}

bool ForwardOcclusion()
{
	return OcclusionQuality() != 0;
}

bool ForwardOcclusionHistory()
{
	return OcclusionQuality() >= 2;
}

bool ForwardMsaa()
{
	const ShaderSettings* Settings = ShaderSettingsScope::Current();
	return Settings ? Settings->IsMsaa : ps_r_msaa != 0;
}

bool ForwardOcclusionNormals()
{
	if (const ShaderSettings* Settings = ShaderSettingsScope::Current())
	{
		return Settings->HasNormals();
	}

	return ForwardOcclusion() && ForwardShadingQuality() >= 2;
}

bool ForwardHudShadows()
{
	return ForwardOcclusionNormals() && ((g_ShadingQualityFrame == u32(-1) ? ps_r2_ls_flags_ext.get() : g_ForwardFlagsFrame) & R4FLAG_SCREEN_SPACE_HUD_SHADOWS);
}

bool ForwardReflections()
{
	if (const ShaderSettings* Settings = ShaderSettingsScope::Current())
	{
		return Settings->HasReflections();
	}

	return ForwardOcclusionNormals() && ((g_ShadingQualityFrame == u32(-1) ? ps_r2_ls_flags_ext.get() : g_ForwardFlagsFrame) & R4FLAG_SSLR_ON_WORLD);
}

// From ultra shading quality, and without MSAA, whose samples the weighed targets do not have
bool ForwardWboit()
{
	return ForwardShadingQuality() >= 3 && !ForwardMsaa();
}

// r_motion_vectors_quality: low - every pixel moves as the camera does, found from the depth; high - models and the
// grass move by themselves as well. DLSS is given no less than high
bool WantObjectVelocity()
{
	return RImplementation.NeedMotionVectors() && (ps_r_motion_vectors_quality >= 1 || (g_RenderFeatures.Upscaling && ps_r_scale_mode == 2));
}

// The depth pass writes how its models and its grass have moved, for what keeps a history of the frame and for
// reflections; the thin target beside it tells them from what stands still, which takes the camera's motion
bool ForwardVelocityPass()
{
	if (const ShaderSettings* Settings = ShaderSettingsScope::Current())
	{
		return Settings->HasNormals() && (Settings->Reflections || Settings->Velocity);
	}

	return ForwardOcclusionNormals() && (ForwardReflections() || (g_ShadingQualityFrame == u32(-1) ? u32(WantObjectVelocity()) : g_MotionVectorsFrame));
}

u32 ps_r_debug_view = 0;
xr_token debug_view_token[] = { { "off", 0 }, { "overdraw_raster", 1 }, { "overdraw_shaded", 2 }, { "clusters", 3 }, { "triangles", 4 }, { "instances", 5 }, { "materials", 6 }, { "lights", 7 },
	{ "base", 8 }, { "normal", 9 }, { "roughness", 10 }, { "hemi", 11 }, { "lmap", 12 }, { "streaming", 13 }, { "lit", 14 }, { "highlight", 15 }, { "mirror", 16 }, { "heightfield", 17 }, { "velocity", 18 }, { "metalness", 19 }, { "wind", 20 },
	{ "vfog_transmittance", 21 }, { "vfog_slice", 22 },
	{ "direct", DebugView_Direct }, { "skylight", DebugView_Skylight }, { "indirect", DebugView_Indirect }, { "indirect_ao", DebugView_IndirectAO }, { nullptr, 0 } };
static_assert(std::size(debug_view_token) == DebugView_Count + 1);

// The sky (ProceduralSky.cpp)
u32 g_SkyModel = 0;
xr_token SkyModelTokens[] = { { "textures", 0 }, { "procedural", 1 }, { nullptr, 0 } };
float g_SkyGroundAlbedo = 0.29f;
float g_SkyBrightness = 1.0f;
float g_SkyHaze = 1.0f;
u32 g_SkySun = 1;
xr_token SkySunTokens[] = { { "weather", 0 }, { "multiply", 1 }, { "luma", 2 }, { nullptr, 0 } };
float g_SkySunTint = 0.5f;
float g_SkyCubemap = -1.0f;
float g_SkyDisc = 64.0f;
float g_SkyDiscSize = 2.0f;

// The clouds (CloudLayer.cpp)
u32 g_Clouds = 0;
float g_CloudCover = 0.45f;
float g_CloudDensity = 1.0f;
float g_CloudBase = 700.0f;
float g_CloudThickness = 1200.0f;
float g_CloudSpeed = 10.0f;
float g_CloudRoll = 1.0f;
u32 g_CloudType = 2;
float g_CloudShadow = 1.0f;
float g_CloudBrightness = 1.0f;
float g_CloudSun = 1.0f;
float g_CloudScattering = 1.0f;
float g_CloudAmbient = 1.0f;
float g_CloudHaze = 1.0f;
float g_CloudWisps = 1.0f;
u32 g_CloudQuality = 2;
u32 g_CloudDomeSize = 0;
int g_CloudSteps = 0;
int g_CloudSunSteps = 0;
u32 g_CloudShadowSize = 0;
int g_CloudShadowSteps = 0;
u32 g_CloudDomeTiles = 4;
// Each side is a whole number of groups of 8 in every part of the map
xr_token CloudTypeTokens[] = { { "stratus", 0 }, { "stratocumulus", 1 }, { "cumulus", 2 }, { "storm", 3 }, { nullptr, 0 } };
xr_token CloudDomeSizeTokens[] = { { "auto", 0 }, { "512", 512 }, { "768", 768 }, { "1024", 1024 }, { "1536", 1536 }, { "2048", 2048 }, { nullptr, 0 } };
xr_token CloudShadowSizeTokens[] = { { "auto", 0 }, { "256", 256 }, { "384", 384 }, { "512", 512 }, { "768", 768 }, { "1024", 1024 }, { nullptr, 0 } };
xr_token CloudDomeFramesTokens[] = { { "4", 2 }, { "16", 4 }, { "64", 8 }, { nullptr, 0 } };

// The froxel fog (VolumetricFog.cpp): its grid by r_volumetric_quality (0 none, 1 high, 2 ultra) and the console's say
u32 g_VolumetricFog = 0;
float g_VFogDistance = 0.0f;
float g_VFogNear = 0.5f;
float g_VFogDensityScale = 1.0f;
float g_VFogAmbientScale = 1.0f;
float g_VFogIblScale = 1.0f;
float g_VFogLocalRadius = 2.5f;
float g_VFogSunScale = 1.0f;
float g_VFogLocalScale = 1.0f;
int g_VFogLocalUseOmni = 1;
int g_VFogJitter = 0;
float g_VFogAnisotropy = 0.5f;
int g_VFogPixelSize = 10;
u32 g_VFogSlices = 0;
xr_token VFogSlicesTokens[] = { { "auto", 0 }, { "64", 64 }, { "80", 80 }, { "96", 96 }, { "128", 128 }, { "144", 144 }, { nullptr, 0 } };
int g_VFogSunSamples = 4;
int g_VFogLampSamples = 2;
float g_VFogSpread = 0.5f;
int g_VFogCubic = 1;
float g_VFogDither = 1.0f;
float g_VFogSky = 1.0f;
float g_VFogHaze = 0.05f;
float g_VFogBeam = 0.005f;
float g_VFogBeamSun = 0.001f;
float g_VFogTop = 30.0f;
float g_VFogThin = 1.0f;
float g_VFogHorizon = 1.0f;
float g_VFogEven = 12.0f;
float g_VFogAmbientShade = 0.5f;
float g_VFogGroundDensity = 0.0f;
float g_VFogGroundBase = 0.0f;
float g_VFogGroundHeight = 5.0f;
float g_VFogNoise = 1.0f;
float g_VFogNoiseSize = 32.0f;
float g_VFogNoiseSpeed = 0.3f;
float g_VFogNoiseWind = 2.0f;
int g_VFogTemporal = 1;
float g_VFogScatter = 0.5f;
float g_VFogScatterSky = 0.5f;
int g_VFogScatterRadius = 4;
float g_VFogTemporalTime = 0.1f;
u32 g_VFogShadowFilter = 1;
xr_token VFogShadowFilterTokens[] = { { "off", 0 }, { "3x3", 1 }, { "5x5", 2 }, { nullptr, 0 } };
int g_VFogDebugSlice = -1;
u32 g_VFogDebugSun = 0;
xr_token VFogDebugSunTokens[] = { { "off", 0 }, { "heightfield", 1 }, { "cascades", 2 }, { "source", 3 }, { nullptr, 0 } };
u32 g_VFogDebugVolume = 1;
xr_token VFogDebugVolumeTokens[] = { { "media", 0 }, { "integrated", 1 }, { "history", 2 }, { nullptr, 0 } };

u32			ps_r2_aa_type			= 0;			//	=	0;

u32 ps_r4_mblur_quality = 0;

u32			ps_screenshot_format = 2;			//	=	0;
xr_token screenshot_format_token[] = { { "jpg", 0 }, { "png", 2 }, { "tga", 1 }, { nullptr, 0 } };

// Common
extern int			psSkeletonUpdate;
float			r__dtex_range = 50;

int			ps_r__LightSleepFrames		= 10	;
int			g_AnimCubicInterpolation	= 1	;

float		ps_r__Detail_l_ambient		= 0.9f	;
float		ps_r__Detail_l_aniso		= 0.25f	;
float		ps_r__Detail_density		= 0.3f	;
float		ps_r__Detail_rainbow_hemi	= 0.75f	;

float		ps_r__Tree_SBC				= 1.5f	;	// scale bias correct

float		ps_r__WallmarkTTL			= 50.f	;
float		ps_r__WallmarkSHIFT			= 0.001f;
float		ps_r__WallmarkSHIFT_V		= 0.001f;
bool		ps_r__WallmarkDyn			= true;

float		ps_r__GLOD_ssa_start		= 256.f	;
float		ps_r__GLOD_ssa_end			=  64.f	;
float		ps_r__LOD					=  0.75f	;
float		ps_r__LOD_MU_X				= 1.0f;
float		ps_r__LOD_MU4_discard		= 0.001f;
float		ps_r__ssaDISCARD			=  3.5f	;					//RO
float		ps_r__ssaDONTSORT			=  32.f	;					//RO
float		ps_r__ssaHZBvsTEX			=  96.f	;					//RO

int			ps_r__tf_Anisotropic		= 16		;

// R1
float		ps_r1_ssaLOD_A				= 64.f	;
float		ps_r1_ssaLOD_B				= 48.f	;
float ps_r__tf_Mipbias = -0.1f;
Flags32		ps_r1_flags					= { R1FLAG_TERRAIN_MASK };		// r1-only
float		ps_r1_pps_u					= 0.f	;
float		ps_r1_pps_v					= 0.f	;

// R1-specific
int			ps_r1_GlowsPerFrame			= 16	;					// r1-only
float		ps_r1_fog_luminance			= 1.1f	;					// r1-only
int			ps_r1_use_terrain_mask		= 0;
// R2
float		ps_r2_ssaLOD_A				= 48.f	;
float		ps_r2_ssaLOD_B				= 32.f	;

Fvector3	ps_r_taa_jitter = { 0,0,0 };
Fvector3	ps_r_taa_jitter_full = { 0,0,0 };
Fvector3	ps_r_taa_jitter_scale = { 1,1,0 };

// R2-specific
Flags32		ps_r2_ls_flags = {
	R2FLAG_EXP_DONT_TEST_UNSHADOWED
	| R2FLAG_USE_NVSTENCIL
	| R3FLAG_DYN_WET_SURF
	| R2FLAG_DETAIL_BUMP
	| R2FLAG_SOFT_PARTICLES
	| R2FLAG_SOFT_WATER
	| R2FLAG_STEEP_PARALLAX
	| R2FLAG_VOLUMETRIC_LIGHTS
};	// r2-only

Flags32 ps_r2_ls_flags_ext =
{
	RFLAG_CLOUD_SHADOWS |
	R4FLAG_SCREEN_SPACE_HUD_SHADOWS |
	R4FLAG_HASHED_ALPHA_TEST
};


Flags32 ps_r__common_flags = 
{ 
	R2FLAG_USE_BUMP | RFLAG_USE_CACHE | RFLAG_NO_RAM_TEXTURES | RFLAG_MT_TEX_LOAD | RFLAG_MT_MODEL_LOAD | RFLAG_DD_TEX_LOAD
};

int opt_static = 0;
int opt_dynamic = 0;

float		ps_r2_df_parallax_h			= 0.02f;
float		ps_r2_df_parallax_range		= 60.f;
float g_HdrGray = 0.18f;
float g_HdrMinEV = -4.0f;
float g_HdrMaxEV = 2.0f;
float g_HdrCurve = 0.0f;
float g_HdrResponse = 0.65f;
HdrLocalSettings g_HdrLocal;
int g_HdrFixedLocal = 0;
HdrToneSettings g_HdrTone;
float g_HdrWhite = 0.18f;
float g_HdrMired = 0.0f;
float g_HdrTint = 0.8f;
float g_HdrPull = 0.7f;
float g_HdrField = 0.0f;
int g_HdrProfile = 0;
float g_HdrFixedEV = 0.0f;
float		ps_r2_autoexposure_bias		= 0.0f;
float		ps_r2_autoexposure_speed	= 1.f;
bool		g_Bloom						= true;
float		ps_r2_bloom_amount			= 0.04f;
float		ps_r2_tonemap_compression	= 0.7f;
float		ps_r2_tonemap_white			= 4.0f;
float		ps_r2_saturation			= 1.0f;
float		ps_r2_tonemap_desaturation	= 0.2f;
float		ps_r2_ls_depth_scale = 0.9999f; // 1.00001f
float		ps_r2_ls_depth_bias = 0.00001f; // -0.0001f
float		ps_r2_ls_squality			= 10.0f;				// 1.00f

float		ps_r2_sun_bias				= -0.01f;			// 
float		ps_r2_sun_far				= 160.f;
float		ps_r2_sun_near				= 15.f;
int			ps_r2_sun_details_cascades	= 2;
float		ps_r2_sun_depth_far_scale	= 1.00000f;			// 1.00001f
float		ps_r2_sun_depth_near_scale	= 1.0000f;			// 1.00001f
float		ps_r2_sun_lumscale			= 1.1f;				// 1.0f
float		ps_r2_sun_lumscale_hemi		= 0.95f;				// 1.0f
float		ps_r2_sun_lumscale_amb		= 0.6f;
float		ps_r2_gmaterial				= 2.2f;				// 

float		ps_r2_dhemi_sky_scale		= 0.08f;				// 1.5f
int			ps_r2_dhemi_count			= 5;				// 5
int			ps_r2_wait_sleep			= 0;

float		ps_r4_mblur_power = 0.25f;
float		ps_r1_full_detail_distance_scale = 0.5f;

float		ps_r2_lt_smooth				= 1.f;				// 1.f
float		ps_r2_slight_fade			= 0.6f;				// 1.f

float		ps_r4_vslr_distance			= 0.7f;				// 1.f

u32			g_SunContactQuality			= 2;
float		g_SunShaftsFalloff			= 0.01f;
int g_HeightfieldShadows = 0;
float g_HeightfieldBias = 0.75f;
u32 g_HeightfieldFiltering = 0;
static xr_token HeightfieldFilteringTokens[] = { { "default", 0 }, { "3x3", 1 }, { "5x5", 2 }, { "7x7", 3 }, { nullptr, 0 } };

//	x - min (0), y - focus (1.4), z - max (100)
Fvector3	ps_r2_dof					= Fvector3().set(-1.25f, 1.4f, 600.f);
float		ps_r2_dof_sky				= 30;				//	distance to sky
float		ps_r2_dof_kernel_size		= 5.0f;						//	7.0f
bool g_UseManualDofFocalLength = false;
float g_NewDofFocalLength = 10.0f;
float g_NewDofFNumber = 4.0f;
float g_NewDofFocusTime = 0.1f;
float g_DofFocusDistance = 1.4f;
float g_DofTransitionTime = 0.1f;
u32 g_DofQuality = 1;
static xr_token DofQualityTokens[] =
{
	{"low", 0},
	{"medium", 1},
	{"high", 2},
	{nullptr, 0}
};

float		ps_r2_def_aref_quality = 115.0f;

float		ps_r3_dyn_wet_surf_near		= 10.f;				// 10.0f
float		ps_r3_dyn_wet_surf_far		= 30.f;				// 30.0f
int			ps_r3_dyn_wet_surf_sm_res	= 512;				// 512
float		ps_r2_gloss_factor = 3.14f;

int			ps_r__detail_radius = 300;
float		ps_r4_cas_sharpening = 0.0f;
float		g_RainRefraction = 1.0f;
float		g_RainWidthScale = 0.1f;
u32			ps_r4_sharpening_mode = 0;

xr_token sharpening_mode_token[] =
{
	{ "tiny_sharpening", 0},
	{ "amd_cas", 1},
	{ nullptr, 0}
};

// Test float exported to shaders for development
float		ps_r__test_exp_to_shaders_1	= 1.0f;
float		ps_r__test_exp_to_shaders_2	= 1.0f;
float		ps_r__test_exp_to_shaders_3	= 1.0f;
float		ps_r__test_exp_to_shaders_4	= 1.0f;

bool		ps_r2_particle_dt			= false;

int			r_debug_render_depth		= 0;

#include "../../xrEngine/XR_IOConsole.h"
#include	"../../xrEngine/xr_ioc_cmd.h"
#include "../../xrEngine/IGame_Level.h"
#include "../../xrEngine/MonsterLogicTelemetry.h"
#include "../../xrCore/Kernel/EngineExternal.h"
#include "StaticTraversalStats.h"

class CCC_MonsterLogic : public IConsole_Command
{
public:
	CCC_MonsterLogic(const char* Name) : IConsole_Command(Name) {}
	void Execute(const char* Args) override
	{
		int Value;
		if (!xr_strcmp(Args, "on") || !xr_strcmp(Args, "1"))
		{
			Value = 1;
		}
		else if (!xr_strcmp(Args, "off") || !xr_strcmp(Args, "0"))
		{
			Value = 0;
		}
		else if (!xr_strcmp(Args, "config"))
		{
			Value = -1;
		}
		else
		{
			InvalidSyntax();
			return;
		}
		EngineExternal().SetMonsterLogicOverride(Value);
		const u32 Count = g_pGameLevel ? g_pGameLevel->ReloadMonsterLogicOptions() : 0;
		g_MonsterLogicTelemetry.Reset();
		Msg("Monster logic: %s; refreshed %u monsters", EngineExternal()[EEngineExternalMonstersLogic::EnableMonsterFactionEnemySharingIsolation] ? "ON" : "VANILLA", Count);
	}
	void Status(TStatus& S) override
	{
		const int Value = EngineExternal().GetMonsterLogicOverride();
		xr_strcpy(S, Value < 0 ? "config" : (Value ? "on" : "off"));
	}
	void Info(TInfo& I) override { xr_strcpy(I, "on/off/config"); }
	void Save(IWriter*) override {}
};

class CCC_MonsterLogicDraw : public IConsole_Command
{
public:
	CCC_MonsterLogicDraw(const char* Name) : IConsole_Command(Name) {}
	void Execute(const char* Args) override
	{
		const bool On = !xr_strcmp(Args, "on") || !xr_strcmp(Args, "1");
		if (!On && xr_strcmp(Args, "off") && xr_strcmp(Args, "0"))
		{
			InvalidSyntax();
			return;
		}
		g_MonsterLogicTelemetry.DrawEnabled.store(On, std::memory_order_relaxed);
		if (g_pGameLevel) g_pGameLevel->SetMonsterLogicDraw(On);
		if (On)
		{
			Msg("* Player sharing: green=own sight, white=close detection, yellow=radio, cyan=wireless, magenta=call; transfer arrows last 5s; yellow cross/up arrow=last known point while memory is valid");
		}
	}
	void Status(TStatus& S) override { xr_strcpy(S, g_MonsterLogicTelemetry.DrawEnabled.load(std::memory_order_relaxed) ? "on" : "off"); }
	void Info(TInfo& I) override { xr_strcpy(I, "on/off: player enemy sharing spheres and arrows"); }
	void Save(IWriter*) override {}
};

class CCC_MonsterLogicStats : public IConsole_Command
{
public:
	CCC_MonsterLogicStats(const char* Name) : IConsole_Command(Name) {}
	void Execute(const char* Args) override
	{
		if (!xr_strcmp(Args, "reset"))
		{
			g_MonsterLogicTelemetry.Reset();
			return;
		}
		const bool Full = !xr_strcmp(Args, "full") || !xr_strcmp(Args, "on") || !xr_strcmp(Args, "1");
		const bool On = Full || !xr_strcmp(Args, "brief") || !xr_strcmp(Args, "on") || !xr_strcmp(Args, "1");
		if (!On && xr_strcmp(Args, "off") && xr_strcmp(Args, "0"))
		{
			InvalidSyntax();
			return;
		}
		g_MonsterLogicTelemetry.Detailed.store(Full, std::memory_order_relaxed);
		g_MonsterLogicTelemetry.Enabled.store(On, std::memory_order_relaxed);
		g_MonsterLogicTelemetry.Reset();
		if (On)
		{
			Console->Execute("rs_fps_show on");
		}
	}
	void Status(TStatus& S) override
	{
		xr_strcpy(S, !g_MonsterLogicTelemetry.Enabled.load(std::memory_order_relaxed) ? "off" :
			g_MonsterLogicTelemetry.Detailed.load(std::memory_order_relaxed) ? "full" : "brief");
	}
	void Info(TInfo& I) override { xr_strcpy(I, "on/off/brief/full/reset"); }
	void Save(IWriter*) override {}
};



#	include "StateManager/dx10SamplerStateCache.h"

//-----------------------------------------------------------------------
// Preserve the captured coefficients across user.ltx round trips.
class HdrFloatCommand final : public CCC_Float
{
public:
	using CCC_Float::CCC_Float;

	void Execute(const char* Args) override
	{
		char* End = nullptr;
		const float Input = std::strtof(Args, &End);
		if (End == Args || !(Input >= min && Input <= max))
		{
			InvalidSyntax();
			return;
		}
		*value = Input;
	}

	void Status(TStatus& Text) override
	{
		xr_sprintf(Text, sizeof(Text), "%.9g", *value);
	}
};

// Old configs store the detail slope minus one. Save only the absolute setting.
class HdrLocalLegacyCommand final : public IConsole_Command
{
public:
	using IConsole_Command::IConsole_Command;

	void Execute(const char* Args) override
	{
		char* End = nullptr;
		const float Delta = std::strtof(Args, &End);
		if (End == Args || !(Delta >= -1.0f && Delta <= 1.0f))
		{
			InvalidSyntax();
			return;
		}
		g_HdrLocal.Detail = 1.0f + Delta;
	}

	void Status(TStatus& Text) override
	{
		xr_sprintf(Text, sizeof(Text), "%.7g", g_HdrLocal.Detail - 1.0f);
	}

	void Info(TInfo& Text) override
	{
		xr_strcpy(Text, "Detail slope offset [-1, 1], use r_hdr_local_detail for the absolute slope");
	}

	void Save(IWriter*) override {}
};

class CCC_tf_MipBias: public CCC_Float {
public:
	CCC_tf_MipBias(const char* N, float* v) : CCC_Float(N, v, -3.0f, 3.0f) {};
	void apply() {
		if (!GRHI->IsCreated()) {
			return;
		}
		float val = *value;
		clamp(val, -3.0f, 3.0f);
		RenderThread::WaitIdle();
		SSManager.SetMipLodBias(val);
	}

	virtual void Execute(const char* args) override
	{
		CCC_Float::Execute(args);
		apply();
	}

	virtual void Status(TStatus& S) override
	{
		CCC_Float::Status(S);
		apply();
	}
};

class CCC_R2GM : public CCC_Float
{
public:
	CCC_R2GM(const char* N, float*	v) : CCC_Float(N, v, 0.f, 4.f) { *v = 0; };

	virtual void	Execute	(const char* args) override
	{
		if (0==xr_strcmp(args,"on"))	{
			ps_r2_ls_flags.set	(R2FLAG_GLOBALMATERIAL,true);
		} else if (0==xr_strcmp(args,"off"))	{
			ps_r2_ls_flags.set	(R2FLAG_GLOBALMATERIAL,false);
		} else {
			CCC_Float::Execute	(args);
			if (ps_r2_ls_flags.test(R2FLAG_GLOBALMATERIAL))	{
				static const char*	name[4]	=	{ "oren", "blin", "phong", "metal" };
				float	mid		= *value	;
				int		m0		= iFloor(mid)	% 4;
				int		m1		= (m0+1)		% 4;
				float	frc		= mid - float(iFloor(mid));
				Msg		("* material set to [%s]-[%s], with lerp of [%f]",name[m0],name[m1],frc);
			}
		}
	}
};
class CCC_Screenshot : public IConsole_Command
{
public:
	CCC_Screenshot(const char* N) : IConsole_Command(N)  { };

	virtual void Execute(const char* args) override
	{
		if (g_dedicated_server)
			return;

		string_path	name;	name[0]=0;
		sscanf		(args,"%s",	name);
		const char*		image	= xr_strlen(name)?name:0;
		::Render->Screenshot(IRender_interface::SM_NORMAL,image);
	}
};

//-----------------------------------------------------------------------
class CCC_memory_stats : public IConsole_Command
{
protected	:

public		:

	CCC_memory_stats(const char* N) :	IConsole_Command(N)	{ bEmptyArgsHandled = true; };

	virtual void	Execute	(const char* args) override
	{
		u32 m_base = 0;
		u32 c_base = 0;
		u32 m_lmaps = 0; 
		u32 c_lmaps = 0;

		dxRenderDeviceRender::Instance().ResourcesGetMemoryUsage( m_base, c_base, m_lmaps, c_lmaps );
		dxRenderDeviceRender::Instance().Resources->LogVideoMemory();
		RImplementation.Scene.LogTexturePools();
		RImplementation.Pacer.LogLatency();
	}

};

class CCC_DofFar : public CCC_Float
{
public:
	CCC_DofFar(const char* N, float* V, float _min=0.0f, float _max=10000.0f) 
		: CCC_Float( N, V, _min, _max){}

	virtual void Execute(const char* args) override
	{
		float v = float(atof(args));

		if (v<ps_r2_dof.y+0.1f)
		{
			char	pBuf[256];
			snprintf(pBuf, sizeof(pBuf) / sizeof(pBuf[0]), "float value greater or equal to r2_dof_focus+0.1");
			Msg("~ Invalid syntax in call to '%s'",cName);
			Msg("~ Valid arguments: %s", pBuf);
			Console->Execute("r2_dof_focus");
		}
		else
		{
			CCC_Float::Execute(args);
			if(g_pGamePersistent)
				g_pGamePersistent->SetBaseDof(ps_r2_dof);
		}
	}

	//	CCC_Dof should save all data as well as load from config
	virtual void	Save	(IWriter *F) override {;}
};

class CCC_DofNear : public CCC_Float
{
public:
	CCC_DofNear(const char* N, float* V, float _min=0.0f, float _max=10000.0f) 
		: CCC_Float( N, V, _min, _max){}

	virtual void Execute(const char* args) override
	{
		float v = float(atof(args));

		if (v>ps_r2_dof.y-0.1f)
		{
			char	pBuf[256];
			snprintf(pBuf, sizeof(pBuf) / sizeof(pBuf[0]), "float value less or equal to r2_dof_focus-0.1");
			Msg("~ Invalid syntax in call to '%s'",cName);
			Msg("~ Valid arguments: %s", pBuf);
			Console->Execute("r2_dof_focus");
		}
		else
		{
			CCC_Float::Execute(args);
			if(g_pGamePersistent)
				g_pGamePersistent->SetBaseDof(ps_r2_dof);
		}
	}

	//	CCC_Dof should save all data as well as load from config
	virtual void	Save	(IWriter *F) override {;}
};

class CCC_DofFocus : public CCC_Float
{
public:
	CCC_DofFocus(const char* N, float* V, float _min=0.0f, float _max=10000.0f) 
		: CCC_Float( N, V, _min, _max){}

	virtual void Execute(const char* args) override
	{
		float v = float(atof(args));

		if (v>ps_r2_dof.z-0.1f)
		{
			char	pBuf[256];
			snprintf(pBuf, sizeof(pBuf) / sizeof(pBuf[0]), "float value less or equal to r2_dof_far-0.1");
			Msg("~ Invalid syntax in call to '%s'",cName);
			Msg("~ Valid arguments: %s", pBuf);
			Console->Execute("r2_dof_far");
		}
		else if (v<ps_r2_dof.x+0.1f)
		{
			char	pBuf[256];
			snprintf(pBuf, sizeof(pBuf) / sizeof(pBuf[0]), "float value greater or equal to r2_dof_far-0.1");
			Msg("~ Invalid syntax in call to '%s'",cName);
			Msg("~ Valid arguments: %s", pBuf);
			Console->Execute("r2_dof_near");
		}
		else{
			CCC_Float::Execute(args);
			if(g_pGamePersistent)
				g_pGamePersistent->SetBaseDof(ps_r2_dof);
			}
	}

	//	CCC_Dof should save all data as well as load from config
	virtual void	Save	(IWriter *F) override {;}
};

class CCC_Dof : public CCC_Vector3
{
public:
	CCC_Dof(const char* N, Fvector* V, const Fvector _min, const Fvector _max) : 
	  CCC_Vector3(N, V, _min, _max) {;}

	virtual void	Execute	(const char* args) override
	{
		Fvector v;
		if (3!=sscanf(args,"%f,%f,%f",&v.x,&v.y,&v.z))	
			InvalidSyntax(); 
		else if ( (v.x > v.y-0.1f) || (v.z < v.y+0.1f))
		{
			InvalidSyntax();
			Msg("x <= y - 0.1");
			Msg("y <= z - 0.1");
		}
		else
		{
			CCC_Vector3::Execute(args);
			if(g_pGamePersistent)
				g_pGamePersistent->SetBaseDof(ps_r2_dof);
		}
	}

	virtual void	Status	(TStatus& S) override
	{	
		xr_sprintf	(S,"%f,%f,%f",value->x,value->y,value->z);
	}

	virtual void	Info	(TInfo& I) override
	{	
		xr_sprintf(I,"vector3 in range [%f,%f,%f]-[%f,%f,%f]",min.x,min.y,min.z,max.x,max.y,max.z);
	}

};

class CCC_DumpResources : public IConsole_Command
{
public:
	CCC_DumpResources(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; };

	virtual void Execute(const char* args) override
	{
		dxRenderDeviceRender::Instance().Resources->Dump(false);
	}
};

class CCC_RecompileShaders : public IConsole_Command
{
public:
	CCC_RecompileShaders(const char* N) : IConsole_Command(N) { bEmptyArgsHandled = true; }
	virtual void Execute(const char* args)
	{
		(void)args;
		RImplementation.IsShaderReload = true;
	}
};

class CCC_DetailRadius : public CCC_Integer
{
public:
	CCC_DetailRadius(const char* N, int* V, int _min = 0, int _max = 999) : CCC_Integer(N, V, _min, _max)
	{
	};

	virtual void Execute(const char* args) override
	{
		CCC_Integer::Execute(args);
		SetDetailRadius(ps_r__detail_radius);

		if (RImplementation.GraphMain.b_loaded && (dm_current_size != dm_size))
		{
			RenderThread::WaitIdle();
			RImplementation.Details->cache_ReInitialize();
		}
	}

	virtual void Status(TStatus& S) override
	{
		CCC_Integer::Status(S);
	}
};

class CCC_DetailDensity : public CCC_Float
{
public:
	CCC_DetailDensity(const char* N, float* V, float _min = 0.0f, float _max = 10000.0f)
		: CCC_Float(N, V, _min, _max) {
	}

	virtual void Execute(const char* args) override
	{
		CCC_Float::Execute(args);

		if (RImplementation.GraphMain.b_loaded)
		{
			RenderThread::WaitIdle();
			RImplementation.Details->cache_ReInitialize();
		}
	}

	virtual void Status(TStatus& S) override
	{
		CCC_Float::Status(S);
	}
};

extern Fvector3 ps_ssfx_volumetric;

class SunShadowCacheStats final : public IConsole_Command
{
public:
	explicit SunShadowCacheStats(const char* Name) : IConsole_Command(Name)
	{
		bEmptyArgsHandled = true;
	}
	~SunShadowCacheStats() override = default;

	void Execute(const char*) override
	{
		RImplementation.DumpSunShadowCache();
	}
};

class CCC_SpotShadowCacheClear : public IConsole_Command
{
public:
	explicit CCC_SpotShadowCacheClear(const char* Name) : IConsole_Command(Name)
	{
		bEmptyArgsHandled = true;
	}

	void Execute(const char*) override
	{
		if (RImplementation.Target)
		{
			RImplementation.Target->InvalidateSpotShadowCache();
		}
	}
};

class CCC_SpotShadowCacheStats : public IConsole_Command
{
public:
	explicit CCC_SpotShadowCacheStats(const char* Name) : IConsole_Command(Name)
	{
		bEmptyArgsHandled = true;
	}

	void Execute(const char*) override
	{
		if (RImplementation.Target)
		{
			RImplementation.Target->DumpSpotShadowCache();
		}
	}
};

class CCC_DumpStaticTraversal : public IConsole_Command
{
public:
	explicit CCC_DumpStaticTraversal(const char* Name) : IConsole_Command(Name)
	{
		bEmptyArgsHandled = true;
	}

	void Execute(const char*) override
	{
		g_StaticTraversalStats.Request();
	}

	void Info(TInfo& I) override
	{
		xr_strcpy(I, "log per-sector static traversal stats of the next main view frame");
	}
};
//-----------------------------------------------------------------------
RENDER_API void		xrRender_initconsole	()
{
	CMD1(SunShadowCacheStats, "r4_sun_shadow_cache_stats");
	CMD1(CCC_SpotShadowCacheClear, "r4_spot_shadow_cache_clear");
	CMD1(CCC_SpotShadowCacheStats, "r4_spot_shadow_cache_stats");
	CMD1(CCC_DumpStaticTraversal, "r_dump_static");
	CMD1(CCC_MonsterLogic, "monster_logic");
	CMD1(CCC_MonsterLogicStats, "monster_logic_stats");
	CMD1(CCC_MonsterLogicDraw, "monster_logic_draw");

	CMD4(CCC_Integer,	"rs_skeleton_update",	&psSkeletonUpdate,	2,		128	);
	CMD4(CCC_Integer,	"r__anim_cubic",		&g_AnimCubicInterpolation,	0,	1	);
	CMD4(CCC_Float,		"r__dtex_range",		&r__dtex_range,		5,		175	);

// Common
	CMD1(CCC_Screenshot,"screenshot"			);
	CMD4(CCC_Float, "r__wallmark_ttl", &ps_r__WallmarkTTL, 1.0f, 10.f * 60.f);

	CMD4(CCC_Float,		"r__geometry_lod",		&ps_r__LOD,					0.1f,	1.2f		);
	CMD4(CCC_Float,		"r__mu_lod",			&ps_r__LOD_MU_X,			0.1f,	3.0f);

	CMD2(CCC_Vector3, "r4_ssfx_volumetric", &ps_ssfx_volumetric);
	CMD3(CCC_Token, "r4.sharpening.mode", &ps_r4_sharpening_mode, sharpening_mode_token);

#ifdef DEBUG
	CMD4(CCC_Float,		"r__mu4_discard_lod",	&ps_r__LOD_MU4_discard,		0.001f, 10.0f);
	CMD4(CCC_Float,		"r__detail_l_ambient",	&ps_r__Detail_l_ambient,	.5f,	.95f	);
	CMD4(CCC_Float,		"r__detail_l_aniso",	&ps_r__Detail_l_aniso,		.1f,	.5f		);
#endif // DEBUG

	CMD2(CCC_tf_MipBias, "r__tf_mipbias", &ps_r__tf_Mipbias);//	{-3 +3}

	// R1
	CMD4(CCC_Float,		"r_pps_u",				&ps_r1_pps_u,				-1.f,	+1.f	);
	CMD4(CCC_Float,		"r_pps_v",				&ps_r1_pps_v,				-1.f,	+1.f	);

	// R1-specific
	CMD4(CCC_Integer,	"r_glows_per_frame",	&ps_r1_GlowsPerFrame,		2,		32		);

	CMD4(CCC_Float,		"r_fog_luminance",		&ps_r1_fog_luminance,		0.2f,	5.f	);

	// R2
	CMD4(CCC_Float,		"r2_ssa_lod_a",			&ps_r2_ssaLOD_A,			0,		512		);
	CMD4(CCC_Float,		"r2_ssa_lod_b",			&ps_r2_ssaLOD_B,			0,		512		);

	// R2-specific
	CMD4(CCC_Float,		"r2_gloss_factor",		&ps_r2_gloss_factor,		.0f,	10.f	);

#ifdef DEBUG
	CMD3(CCC_Mask32,		"r2_use_nvdbt",			&ps_r2_ls_flags,			R2FLAG_USE_NVDBT);
#endif // DEBUG

	CMD4(CCC_Integer,	"r2_sun_details_cascades",&ps_r2_sun_details_cascades,0,	3		);
	CMD3(CCC_Mask32,		"r2_exp_donttest_shad",	&ps_r2_ls_flags,			R2FLAG_EXP_DONT_TEST_SHADOWED);
	
	CMD4(CCC_Float,		"r2_sun_bias",			&ps_r2_sun_bias,			-0.5,	+0.5	);
	CMD4(CCC_Float,		"r2_sun_near",			&ps_r2_sun_near,			1.f,	50.f	);
	CMD4(CCC_Float,		"r2_sun_far",			&ps_r2_sun_far,				51.f,	1000.f	);
	CMD4(CCC_Float,		"r2_sun_depth_far_scale",&ps_r2_sun_depth_far_scale,0.5,	1.5		);
	CMD4(CCC_Float,		"r2_sun_depth_near_scale",&ps_r2_sun_depth_near_scale,0.5,	1.5		);

	CMD4(CCC_Float,		"r2_sun_lumscale",		&ps_r2_sun_lumscale,		-1.0,	+3.0	);
	CMD4(CCC_Float,		"r2_sun_lumscale_hemi",	&ps_r2_sun_lumscale_hemi,	0.0,	+3.0	);
	CMD4(CCC_Float,		"r2_sun_lumscale_amb",	&ps_r2_sun_lumscale_amb,	0.0,	+3.0	);

	CMD4(CCC_Float,		"r2_ls_depth_scale",	&ps_r2_ls_depth_scale,		0.5,	1.5		);
	CMD4(CCC_Float,		"r2_ls_depth_bias",		&ps_r2_ls_depth_bias,		-0.5,	+0.5	);

	CMD4(CCC_Float,		"r2_parallax_h",		&ps_r2_df_parallax_h,		.0f,	.5f		);
	CMD4(CCC_Float,		"r2_parallax_range",	&ps_r2_df_parallax_range,	5.0f,	175.0f	);

	CMD4(CCC_Float,		"r2_slight_fade",		&ps_r2_slight_fade,			.2f,	1.f		);

	//	Igor: Depth of field
	Fvector	tw_min = {}, tw_max = {};
	tw_min.set			(-10000,-10000,0);	tw_max.set	(10000,10000,10000);
	CMD4( CCC_Dof,		"r2_dof",		&ps_r2_dof, tw_min, tw_max);
	CMD4( CCC_DofNear,	"r2_dof_near",	&ps_r2_dof.x, tw_min.x, tw_max.x);
	CMD4( CCC_DofFocus,	"r2_dof_focus", &ps_r2_dof.y, tw_min.y, tw_max.y);
	CMD4( CCC_DofFar,	"r2_dof_far",	&ps_r2_dof.z, tw_min.z, tw_max.z);
	CMD4(CCC_Float,		"r2_dof_kernel",&ps_r2_dof_kernel_size,				.0f,	80.f);
	CMD2(CCC_Boolean, "r4_ndof_manual_focal_length", &g_UseManualDofFocalLength);
	CMD4(CCC_Float, "r4_ndof_focal_length", &g_NewDofFocalLength, 1.0f, 1000.0f);
	CMD4(CCC_Float, "r4_ndof_f_number", &g_NewDofFNumber, 0.7f, 64.0f);
	CMD4(CCC_Float, "r4_ndof_focus_time", &g_NewDofFocusTime, 0.01f, 10.0f);
	CMD4(CCC_Float, "r4_ndof_focus_distance", &g_DofFocusDistance, 0.01f, 10000.0f);
	CMD4(CCC_Float, "r4_ndof_transition_time", &g_DofTransitionTime, 0.01f, 10.0f);
	CMD3(CCC_Token, "r4_ndof_quality", &g_DofQuality, DofQualityTokens);
	CMD4(CCC_Float,		"r2_dof_sky",	&ps_r2_dof_sky,						-10000.f,	10000.f);

	CMD4(CCC_Float,		"r2_sun_shafts_falloff",		&g_SunShaftsFalloff,		0.0f, 0.2f);
	CMD4(CCC_Integer, "r4_heightfield_shadows", &g_HeightfieldShadows, 0, 1);
	CMD4(CCC_Float, "r4_heightfield_bias", &g_HeightfieldBias, 0.0f, 5.0f);
	CMD3(CCC_Token, "heighfield_filtering", &g_HeightfieldFiltering, HeightfieldFilteringTokens);
	CMD4(CCC_Integer, "r_aref_occlusion", &ps_r_aref_occlusion, 0, 4);
	CMD4(CCC_Integer, "r_scene_models", &ps_r_scene_models, 0, 1);
	CMD4(CCC_Integer, "r_parallel_views", &ps_r_parallel_views, 0, 1);
	CMD4(CCC_Integer, "r_rendering_path", &ps_r_rendering_path, 0, 3);
	CMD4(CCC_Integer, "r_mesh_shaders", &ps_r_mesh_shaders, 0, 1);
	CMD3(CCC_Token, "r_debug_view", &ps_r_debug_view, debug_view_token);
	CMD4(CCC_Float, "r_vfog_distance", &g_VFogDistance, 0.0f, 2048.0f);
	CMD4(CCC_Float, "r_vfog_near", &g_VFogNear, 0.1f, 4.0f);
	CMD4(CCC_Float, "r_vfog_density_scale", &g_VFogDensityScale, 0.0f, 10.0f);
	CMD3(CCC_Token, "r_sky_model", &g_SkyModel, SkyModelTokens);
	CMD4(CCC_Float, "r_sky_ground_albedo", &g_SkyGroundAlbedo, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_sky_brightness", &g_SkyBrightness, 0.1f, 4.0f);
	CMD4(CCC_Float, "r_sky_haze", &g_SkyHaze, 0.0f, 10.0f);
	CMD3(CCC_Token, "r_sky_sun", &g_SkySun, SkySunTokens);
	CMD4(CCC_Float, "r_sky_sun_tint", &g_SkySunTint, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_sky_cubemap", &g_SkyCubemap, -1.0f, 1.0f);
	CMD4(CCC_Float, "r_sky_disc", &g_SkyDisc, 0.0f, 1000.0f);
	CMD4(CCC_Float, "r_sky_disc_size", &g_SkyDiscSize, 0.5f, 10.0f);
	CMD4(CCC_Integer, "r_clouds", (int*)&g_Clouds, 0, 2);
	CMD4(CCC_Float, "r_cloud_cover", &g_CloudCover, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_cloud_density", &g_CloudDensity, 0.0f, 4.0f);
	CMD4(CCC_Float, "r_cloud_base", &g_CloudBase, 200.0f, 4000.0f);
	CMD4(CCC_Float, "r_cloud_thickness", &g_CloudThickness, 200.0f, 4000.0f);
	CMD4(CCC_Float, "r_cloud_speed", &g_CloudSpeed, 0.0f, 100.0f);
	CMD4(CCC_Float, "r_cloud_roll", &g_CloudRoll, 0.0f, 4.0f);
	CMD3(CCC_Token, "r_cloud_type", &g_CloudType, CloudTypeTokens);
	CMD4(CCC_Float, "r_cloud_shadow", &g_CloudShadow, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_cloud_brightness", &g_CloudBrightness, 0.0f, 4.0f);
	CMD4(CCC_Float, "r_cloud_sun", &g_CloudSun, 0.0f, 4.0f);
	CMD4(CCC_Float, "r_cloud_scattering", &g_CloudScattering, 0.0f, 4.0f);
	CMD4(CCC_Float, "r_cloud_ambient", &g_CloudAmbient, 0.0f, 4.0f);
	CMD4(CCC_Float, "r_cloud_haze", &g_CloudHaze, 0.0f, 4.0f);
	CMD4(CCC_Float, "r_cloud_wisps", &g_CloudWisps, 0.0f, 4.0f);
	CMD3(CCC_Token, "r_cloud_dome_size", &g_CloudDomeSize, CloudDomeSizeTokens);
	CMD3(CCC_Token, "r_cloud_dome_frames", &g_CloudDomeTiles, CloudDomeFramesTokens);
	CMD4(CCC_Integer, "r_cloud_steps", &g_CloudSteps, 0, 256);
	CMD4(CCC_Integer, "r_cloud_sun_steps", &g_CloudSunSteps, 0, 8);
	CMD3(CCC_Token, "r_cloud_shadow_size", &g_CloudShadowSize, CloudShadowSizeTokens);
	CMD4(CCC_Integer, "r_cloud_shadow_steps", &g_CloudShadowSteps, 0, 128);
	CMD4(CCC_Float, "r_vfog_ambient_scale", &g_VFogAmbientScale, 0.0f, 10.0f);
	CMD4(CCC_Float, "r_vfog_ibl_scale", &g_VFogIblScale, 0.0f, 10.0f);
	CMD4(CCC_Float, "r_vfog_local_radius", &g_VFogLocalRadius, 0.0f, 8.0f);
	CMD4(CCC_Float, "r_vfog_sun_scale", &g_VFogSunScale, 0.0f, 10.0f);
	CMD4(CCC_Float, "r_vfog_local_scale", &g_VFogLocalScale, 0.0f, 10.0f);
	CMD4(CCC_Integer, "r_vfog_local_use_omni", &g_VFogLocalUseOmni, 0, 1);
	CMD4(CCC_Integer, "r_vfog_jitter", &g_VFogJitter, 0, 1);
	CMD4(CCC_Float, "r_vfog_anisotropy", &g_VFogAnisotropy, 0.0f, 0.9f);
	CMD4(CCC_Integer, "r_vfog_pixel_size", &g_VFogPixelSize, 4, 32);
	CMD3(CCC_Token, "r_vfog_slices", &g_VFogSlices, VFogSlicesTokens);
	CMD4(CCC_Integer, "r_vfog_sun_samples", &g_VFogSunSamples, 1, 8);
	CMD4(CCC_Integer, "r_vfog_lamp_samples", &g_VFogLampSamples, 1, 4);
	CMD4(CCC_Float, "r_vfog_sample_spread", &g_VFogSpread, 0.0f, 1.0f);
	CMD4(CCC_Integer, "r_vfog_cubic", &g_VFogCubic, 0, 1);
	CMD4(CCC_Float, "r_vfog_dither", &g_VFogDither, 0.0f, 4.0f);
	CMD4(CCC_Float, "r_vfog_sky", &g_VFogSky, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_vfog_haze", &g_VFogHaze, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_vfog_beam", &g_VFogBeam, 0.0f, 0.1f);
	CMD4(CCC_Float, "r_vfog_beam_sun", &g_VFogBeamSun, 0.0f, 0.1f);
	CMD4(CCC_Float, "r_vfog_top", &g_VFogTop, 1.0f, 1000.0f);
	CMD4(CCC_Float, "r_vfog_thin", &g_VFogThin, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_vfog_even", &g_VFogEven, 0.0f, 100.0f);
	CMD4(CCC_Float, "r_vfog_ambient_shade", &g_VFogAmbientShade, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_vfog_horizon", &g_VFogHorizon, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_vfog_ground_density", &g_VFogGroundDensity, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_vfog_ground_base", &g_VFogGroundBase, -1000.0f, 1000.0f);
	CMD4(CCC_Float, "r_vfog_ground_height", &g_VFogGroundHeight, 0.1f, 500.0f);
	CMD4(CCC_Float, "r_vfog_noise", &g_VFogNoise, 0.0f, 2.0f);
	CMD4(CCC_Float, "r_vfog_noise_size", &g_VFogNoiseSize, 8.0f, 512.0f);
	CMD4(CCC_Float, "r_vfog_noise_speed", &g_VFogNoiseSpeed, 0.0f, 2.0f);
	CMD4(CCC_Float, "r_vfog_noise_wind", &g_VFogNoiseWind, 0.0f, 8.0f);
	CMD4(CCC_Integer, "r_vfog_temporal", &g_VFogTemporal, 0, 1);
	CMD4(CCC_Float, "r_vfog_scatter", &g_VFogScatter, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_vfog_scatter_sky", &g_VFogScatterSky, 0.0f, 1.0f);
	CMD4(CCC_Integer, "r_vfog_scatter_radius", &g_VFogScatterRadius, 2, 5);
	CMD4(CCC_Float, "r_vfog_temporal_time", &g_VFogTemporalTime, 0.03f, 0.5f);
	CMD3(CCC_Token, "r_vfog_shadow_filter", &g_VFogShadowFilter, VFogShadowFilterTokens);
	CMD4(CCC_Integer, "r_vfog_debug_slice", &g_VFogDebugSlice, -1, 143);
	CMD3(CCC_Token, "r_vfog_debug_sun", &g_VFogDebugSun, VFogDebugSunTokens);
	CMD3(CCC_Token, "r_vfog_debug_volume", &g_VFogDebugVolume, VFogDebugVolumeTokens);
	CMD4(CCC_Float, "r_lambert_factor", &ps_r_lambert_factor, 0.5f, 1.0f);
	CMD3(CCC_Token, "r_reflections_update_rate", &ps_r_reflections_update_rate, reflections_update_rate_token);
	CMD4(CCC_Float, "r_reflections_cull_reach", &ps_r_reflections_cull_reach, 0.0f, 4.0f);
	CMD4(CCC_Float, "r_reflections_lod_error", &ps_r_reflections_lod_error, 1.0f, 32.0f);

	CMD4(CCC_Float,		"r3_dynamic_wet_surfaces_near",	&ps_r3_dyn_wet_surf_near,	10,	70		);
	CMD4(CCC_Float,		"r3_dynamic_wet_surfaces_far",	&ps_r3_dyn_wet_surf_far,	30,	100		);
	CMD4(CCC_Integer,	"r3_dynamic_wet_surfaces_sm_res",&ps_r3_dyn_wet_surf_sm_res,64,	2048	);

	CMD4(CCC_Float, "r4_vslr_distance", &ps_r4_vslr_distance, 0.4f, 1.f);

	// IX-Ray
	CMD4(CCC_DetailRadius, "r_grass_distance", &ps_r__detail_radius, 50, 2000);

	CMD3(CCC_Mask32, "r__no_ram_textures", &ps_r__common_flags, RFLAG_NO_RAM_TEXTURES);
	CMD3(CCC_Mask32, "r__mt_texture_load", &ps_r__common_flags, RFLAG_MT_TEX_LOAD);
	CMD3(CCC_Mask32, "r__mt_model_load", &ps_r__common_flags, RFLAG_MT_MODEL_LOAD);
	CMD4(CCC_Integer, "render.experemental.target_res", &g_TextureTargetResolution, 256, RHI_REQ_TEXTURE2D_U_OR_V_DIMENSION);
	CMD4(CCC_Integer, "r_texture_budget", &ps_r_texture_budget, 256, 16536);
	CMD3(CCC_Mask32, "r__deferred_texture_load", &ps_r__common_flags, RFLAG_DD_TEX_LOAD);
	CMD4(CCC_Integer, "r__optimize_static_geom", &opt_static, 0, 2);
	CMD4(CCC_Integer, "r__optimize_dynamic_geom", &opt_dynamic, 0, 2);
	CMD3(CCC_Mask32, "r__optimize_shadow_geom", &ps_r__common_flags, RFLAG_OPT_SHAD_GEOM);
	CMD3(CCC_Mask32, "r__shader_cache", &ps_r__common_flags, RFLAG_USE_CACHE);
	CMD1(CCC_RecompileShaders, "r_recompile_shaders");
	
	CMD3(CCC_Token, "r_screenshot_format", &ps_screenshot_format, screenshot_format_token);
	CMD4(CCC_Float, "r4_mblur_power", &ps_r4_mblur_power, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_full_detail_distance_scale", &ps_r1_full_detail_distance_scale, 0.1f, 1.0f);

	CMD3(CCC_Mask32, "r_terrain_mask", &ps_r1_flags, R1FLAG_TERRAIN_MASK);

	CMD4(CCC_Float, "r2_aref_quality", &ps_r2_def_aref_quality, 70.0f, 200.0f);
	CMD3(CCC_Mask32, "r2_use_bump", &ps_r__common_flags, R2FLAG_USE_BUMP);
	CMD3(CCC_Token, "r2_smap_size", &ps_r2_smapsize, qsmapsize_token);
	CMD3(CCC_Token, "r4_sun_contact_quality", &g_SunContactQuality, qsun_shafts_token);
	CMD3(CCC_Mask32, "r4_translucent_shadows", &ps_r2_ls_flags_ext, R4FLAG_TSHDOWS);
	CMD4(CCC_Float, "r4_rain_refraction", &g_RainRefraction, 0.0f, 4.0f);
	CMD4(CCC_Float, "r4_rain_width_scale", &g_RainWidthScale, 0.01f, 1.0f);

	CMD3(CCC_Token, "r2_rain_drops_mode", &g_RainDropsMode, RainDropsModeTokens);
	CMD3(CCC_Token, "r_rain_shading", &g_RainShading, RainShadingTokens);
	CMD4(CCC_Float, "r_rain_drops_opacity", &g_RainDropsOpacity, 0.f, 8.f);
	CMD4(CCC_Float, "r_rain_drops_color_blend", &g_RainDropsColorBlend, 0.f, 1.f);
	CMD4(CCC_Float, "r_rain_drops_radius", &g_RainDropsRadius, 0.01f, 2.f);
	CMD4(CCC_Float, "r_rain_drops_impact_radius", &g_RainDropsImpactRadius, 0.01f, 2.f);
	CMD4(CCC_Float, "r_rain_drops_near", &g_RainDropsNear, 0.f, 10.f);
	CMD4(CCC_Float, "r_rain_drops_refraction", &g_RainDropsRefraction, 0.f, 32.f);
	CMD4(CCC_Float, "r_rain_drops_transmission", &g_RainDropsTransmission, 0.f, 1.f);
	CMD4(CCC_Float, "r_rain_drops_feather", &g_RainDropsFeather, 0.f, 1.f);

	CMD4(CCC_Float, "r_hdr_gray", &g_HdrGray, 0.01f, 1.0f);
	CMD4(CCC_Float, "r_hdr_min_ev", &g_HdrMinEV, -20.0f, 16.0f);
	CMD4(CCC_Float, "r_hdr_max_ev", &g_HdrMaxEV, -20.0f, 16.0f);
	CMD4(CCC_Float, "r_hdr_curve", &g_HdrCurve, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_hdr_response", &g_HdrResponse, 0.01f, 10.0f);
	CMD1(HdrLocalLegacyCommand, "r_hdr_local");
	CMD4(CCC_Integer, "r_hdr_fixed_local", &g_HdrFixedLocal, 0, 1);
	CMD4(HdrFloatCommand, "r_hdr_local_shadows", &g_HdrLocal.Shadows, 0.0f, 2.0f);
	CMD4(HdrFloatCommand, "r_hdr_local_highlights", &g_HdrLocal.Highlights, 0.0f, 2.0f);
	CMD4(HdrFloatCommand, "r_hdr_local_detail", &g_HdrLocal.Detail, 0.0f, 2.0f);
	CMD4(HdrFloatCommand, "r_hdr_local_blend", &g_HdrLocal.Blend, 0.0f, 1.0f);
	CMD4(HdrFloatCommand, "r_hdr_tone_gamma", &g_HdrTone.Gamma, 1.0f, 3.0f);
	CMD4(HdrFloatCommand, "r_hdr_tone_surround", &g_HdrTone.Surround, 0.5f, 1.5f);
	CMD4(HdrFloatCommand, "r_hdr_tone_black", &g_HdrTone.Black, 0.0f, 1.0f);
	CMD4(HdrFloatCommand, "r_hdr_tone_white", &g_HdrTone.White, 2.0f, 200.0f);
	CMD4(HdrFloatCommand, "r_hdr_tone_glow", &g_HdrTone.Glow, 0.0f, 2.0f);
	CMD4(HdrFloatCommand, "r_hdr_tone_red", &g_HdrTone.Red, 0.0f, 2.0f);
	CMD4(HdrFloatCommand, "r_hdr_tone_gamut", &g_HdrTone.Gamut, 0.0f, 1.0f);
	CMD4(HdrFloatCommand, "r_hdr_tone_luma", &g_HdrTone.Luma, 0.0f, 1.0f);
	CMD4(HdrFloatCommand, "r_hdr_tone_rrt_sat", &g_HdrTone.RenderSaturation, 0.0f, 2.0f);
	CMD4(HdrFloatCommand, "r_hdr_tone_odt_sat", &g_HdrTone.OutputSaturation, 0.0f, 2.0f);
	CMD4(HdrFloatCommand, "r_hdr_tone_mid", &g_HdrTone.Mid, 0.1f, 48.0f);
	CMD4(HdrFloatCommand, "r_hdr_tone_high_slope", &g_HdrTone.HighSlope, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_hdr_wb", &g_HdrWhite, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_hdr_mired", &g_HdrMired, -200.0f, 200.0f);
	CMD4(CCC_Float, "r_hdr_tint", &g_HdrTint, 0.0f, 2.0f);
	CMD4(CCC_Float, "r_hdr_pull", &g_HdrPull, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_hdr_field", &g_HdrField, 0.0f, 1.0f);
	CMD4(CCC_Integer, "r_hdr_profile", &g_HdrProfile, 0, 2);
	CMD4(CCC_Float, "r_hdr_fixed_ev", &g_HdrFixedEV, -20.0f, 16.0f);
	CMD4(CCC_Float, "r_exposure_bias", &ps_r2_autoexposure_bias, -10.0f, 10.0f);
	CMD4(CCC_Float, "r_exposure_speed", &ps_r2_autoexposure_speed, 0.0f, 100.0f);
	CMD4(CCC_Float, "r_tonemap_white", &ps_r2_tonemap_white, 1.0f, 16.0f);
	CMD4(CCC_Float, "r_tonemap_compression", &ps_r2_tonemap_compression, 0.0f, 10.0f);
	CMD4(CCC_Float, "r_tonemap_desaturation", &ps_r2_tonemap_desaturation, 0.0f, 1.0f);
	CMD4(CCC_Float, "r_bloom_amount", &ps_r2_bloom_amount, 0.0f, 3.0f);
	CMD4(CCC_Float, "r_saturation", &ps_r2_saturation, 0.5f, 2.0f);
	CMD4(CCC_Float, "r_sharpening", &ps_r4_cas_sharpening, 0.0f, 1.0f);

#ifdef DEBUG_DRAW
	// Until the next change of a video setting, which sets it by r_distance_quality
	CMD4(CCC_Float, "r_lod_error", &ps_r_lod_error, 0.0f, 16.0f);
	CMD4(CCC_Integer, "r__lsleep_frames", &ps_r__LightSleepFrames, 4, 30);
	CMD4(CCC_Float, "r__ssa_glod_start", &ps_r__GLOD_ssa_start, 128, 512);
	CMD4(CCC_Float, "r__ssa_glod_end", &ps_r__GLOD_ssa_end, 16, 96);
	CMD4(CCC_Float, "r__wallmark_shift_pp", &ps_r__WallmarkSHIFT, 0.0f, 1.f);
	CMD4(CCC_Float, "r__wallmark_shift_v", &ps_r__WallmarkSHIFT_V, 0.0f, 1.f);
	CMD2(CCC_Boolean, "r__wallmark_dyn", &ps_r__WallmarkDyn);

	CMD3(CCC_Mask32, "r4_wireframe", &ps_r2_ls_flags_ext, R2FLAGEXT_WIREFRAME);//Need restart
	CMD2(CCC_R2GM, "r2em", &ps_r2_gmaterial);

	CMD2(CCC_Boolean, "ui_dbg_graphic", &Engine.External.EditorStates[(int)EditorUI::Shaders]);
	CMD2(CCC_Boolean, "ui_dbg_views", &Engine.External.EditorStates[(int)EditorUI::Helpers_DebugViews]);
	CMD1(CCC_DumpResources, "dump_resources");

	CMD2(CCC_Boolean, "r_particles_real_dt", &ps_r2_particle_dt);
	tw_min.set(-10, -10, -EPS_S);	tw_max.set(10, 10, EPS_S);
	CMD4(CCC_Vector3, "r_taa_jitter_scale", &ps_r_taa_jitter_scale, tw_min, tw_max);

	// test
	CMD4(CCC_Float, "r_developer_float_1", &ps_r__test_exp_to_shaders_1, -10000000.0f, 10000000.0f);
	CMD4(CCC_Float, "r_developer_float_2", &ps_r__test_exp_to_shaders_2, -10000000.0f, 10000000.0f);
	CMD4(CCC_Float, "r_developer_float_3", &ps_r__test_exp_to_shaders_3, -10000000.0f, 10000000.0f);
	CMD4(CCC_Float, "r_developer_float_4", &ps_r__test_exp_to_shaders_4, -10000000.0f, 10000000.0f);
	CMD1(CCC_memory_stats, "render_memory_stats");

	CMD4(CCC_Integer, "r2_wait_sleep", &ps_r2_wait_sleep, 0, 1);
	CMD4(CCC_Integer, "r2_dhemi_count", &ps_r2_dhemi_count, 4, 25);
	CMD4(CCC_Float, "r2_dhemi_sky_scale", &ps_r2_dhemi_sky_scale, 0.0f, 100.f);
	CMD4(CCC_Float, "r2_dhemi_smooth", &ps_r2_lt_smooth, 0.f, 10.f);
	CMD3(CCC_Mask32, "rs_hom_depth_draw", &ps_r2_ls_flags_ext, R_FLAGEXT_HOM_DEPTH_DRAW);
	CMD3(CCC_Mask32, "r2_shadow_cascede_zcul", &ps_r2_ls_flags_ext, R2FLAGEXT_SUN_ZCULLING);
	CMD3(CCC_Mask32, "r2_exp_donttest_uns", &ps_r2_ls_flags, R2FLAG_EXP_DONT_TEST_UNSHADOWED);

	CMD4(CCC_Integer, "rs_dbg_draw_depth", &r_debug_render_depth, 0, 1);
#endif
}

void xrRender_apply_tf()
{
	if (GRHI->IsCreated())
	{
		SSManager.SetMaxAnisotropy(ps_r__tf_Anisotropic);
	}

	Console->Execute("r__tf_mipbias");
}
