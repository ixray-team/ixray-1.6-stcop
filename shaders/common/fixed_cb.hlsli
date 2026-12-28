#ifndef FIXED_CB_HLSLI
#define FIXED_CB_HLSLI

#ifndef __cplusplus
#include "common\cbuffer.hlsli"
#endif

CBUFFER(CBFrame, 0)
	float4 timers;
	float4 fog_plane;
	float4 fog_params;
	float4 fog_color;
	float4 L_sun_color;
	float4 L_sun_dir_w;
	float4 L_sun_dir_e;
	float4 L_hemi_color;
	float4 L_ambient;
	float4 L_sky_color;
	float4 env_wind;
	float4 water_intensity;
	float4 sun_shafts_intensity;
	float4 rain_params;
	float4 nvg_color;
	float4 m_hud_params;
	float4 m_zoom_deviation;
	float4 m_affects;
	float4 m_actor_params;
	float4 m_timearrow;
	float4 m_timearrow2;
	float4 debug_view; // x: DebugView_ of debug_view.hlsli
	float4 test_exp_to_shaders_2;
	float4 color_params;
	float4 color_grading;
	float4 c_brightness;
	float4 c_colormap;
	float4 hud_rain;
	float4 rain_map[3]; // the rows that take a point of the world into the rain's map: uv in the slice, depth
	float4 rain_level; // xy, zw: the world's xz into the level's rectangle, as the puddles are laid out
	float4 rain_setup; // x: where wetness starts to fade with distance, y: where it is gone, z: the part of the slice the map takes, w: surfaces get wet
	float4 m_digiclock;
	float4 sky_sun; // the procedural sky (sky_common.hlsli). xyz: the way to the sun, under the horizon at night, w: how much of the sky is this one, the rest the weather's
	float4 sky_air; // x: the light 1 in its table stands for, y: the light the sun gives the air in the table, z: the aerosol, 1 a clear day's (r_sky_haze), w: the blend between the weather's two sky cubes
	float4 sky_weather; // rgb: the weather's sky_color as its cubes are multiplied by it, w: sky_rotation
	float4 cloud_layer; // the clouds (clouds.hlsli). x: the height of their base in the world, m, y: 1 / the layer's thickness, z: how it bends down to the horizon, 1 / (2 * radius), w: what a metre of the thickest cloud takes of the light, 0 without clouds
	float4 cloud_drift; // xz: how far the wind has carried them, m, w: 1 / the size of the map of them
	float4 cloud_weather; // x: the share of the sky they cover, yz: the xz of the point the layer bends down round, the eye's, w: the eye's height
	float4 cloud_shade; // the clouds' shadow (cloud_shadow.hlsli). xy: how far a ray to the sun goes along x and z for a metre up, zw: the xz of the map's middle at the world's zero height
	float4 cloud_shade_map; // x: 1 / the map's size, 0 without one, y: the light the clouds let through on the whole, z: how much of the shadow is laid (r_cloud_shadow), w: 1 while these clouds shade the frame
	float4 cloud_sky; // rgb: the mean light of the sky the clouds stand in, linear, w: times what a flash of lightning adds to the light on them, 1 without one
	float4 cloud_sun; // rgb: the light of the sun on the top of the clouds' layer, linear: what one that scatters it evenly sends to the eye. Without a flash of lightning
	float4 cloud_sun_way; // xyz: the unit way to that sun, w: the share of it the clouds let through on the whole
	float4 cloud_dome_new; // the maps of the clouds' dome (cloud_dome.hlsli). xyz: how far the eye has gone from the clouds since the one being made was begun, m, w: the part of it made this frame, -1 all of it
	float4 cloud_dome_old; // xyz: the same for the older of the two that are drawn, w: how much of the newer one is drawn
	float4 cloud_dome_last; // xyz: the same for the newer one, w: 1 while there is one
	float4 cloud_march; // how finely the clouds are marched (r_cloud_quality). x: the most steps of a ray of the dome, y: the steps to the sun near a point, z: the most steps of a ray of the shadow, w: into how many parts a side of the dome is split
	float4 cloud_light; // what the light on the clouds is multiplied by, its parts apart. x: the sun's that has turned once on its way to the eye, y: the sun's that has turned again and again, z: the sky's and the ground's; w: the aerosol of the air in front of them, 1 a clear day's, whatever sky is drawn
	float4 sky_disc_high; // the sun's disc (effects\sun_disc.hlsl). rgb: the light of the middle of a disc of the colour its upper edge has through the air, linear, w: its radius, radians
	float4 sky_disc_low; // rgb: the same by its lower edge, w: how far from the sun's middle the clouds glow with it, radians
	float4 cloud_sun_low; // rgb: cloud_sun at the base of the layer: a low sun has gone through more air there. w: how much thicker the air in front of the clouds is than it is, 0 not at all (r_cloud_haze, sky_air.hlsli)
	float4 cloud_air; // rgb: the light that air has in the clouds' shade, linear, w: the share of it the sun lights through them
	float4 cloud_wisps; // the high clouds behind those (cloud_wisps.hlsli). rgb: the light of the sky and the ground on them, linear, w: how much of what lies behind the thickest of them they cover, 0 without them
	float4 cloud_wisps_sun; // rgb: the sun's light up there, linear: what one that scatters it evenly sends to the eye, w: how much of their way the wind has carried them, 0-1
	float4 cloud_wisps_way; // xyz: the unit way to that sun
	float4 cloud_wisps_drift; // xy: the whole of that way along the world's x and z, in the heights they are at, z: times the sun's light that has turned once, w: that has turned many times
	float4 cloud_form; // what shapes the clouds (clouds.hlsli), the four types of them mixed. x: where their profile is read, by how much of the map is cloud, 0-1, y: how much the fine forms of the map tell, z: how much of the map is read at twice its size, w: the layer of the volume of their light made this frame, -1 all of them (cloud_lightmap.hlsl)
	float4 cloud_shape; // x: 1 / how much of the layer they fill, y: times what the noise takes, z: how uneven the base is, w: how much of the noise is its largest octave
	float4 cloud_drift_fine; // xy: how far the wind has carried the map's fine forms along the world's x and z, m, z: the value of the map at the edge of a cloud, w: 1 / (1 - it)
	float4 cloud_drift_noise; // xyz: how far it has carried the noise, m, y: up, in the noise's own heights
	float4 cloud_drift_erosion; // xyz: the same for the noise that frays their edges
	float def_aref;
	uint surface_options; // the bits of surface_options.hlsli
	float4 sky_diffuse_params; // x: blend with SH, y: linear scale, z: ground albedo, w: sky brightness
	float4 sky_ground_sun; // steady direct light on horizontal ground under the clouds
CBUFFER_END

CBUFFER(CBView, 1)
	float3x4 m_V;
	float4x4 m_P;
	float4x4 m_VP;
	float3x4 m_invV;
	float4x4 m_invP;
	float4x4 m_VP_old;
	float4x4 m_invVP_old;
	float3x4 m_probe;
	float3 eye_position;
	float3 eye_direction;
	float3 eye_normal;
	float4 m_taa_jitter;
	float4 screen_res;
	float4 scaled_screen_res;
	float4 pos_decompression_params2;
	float4 view_uv; // xy: the part of a screen target's UV range the view takes, zw: the last UV inside it
	float4 view_uv_prev; // view_uv of the frame before
	float3 eye_world; // the camera in the world, also for the HUD's view, whose eye_position is the origin
CBUFFER_END

CBUFFER(CBObject, 2)
	float3x4 m_W;
	float3x4 m_WV;
	float4x4 m_WVP;
	float4x4 m_WVP_old;
	float4 L_dynamic_props;
	float4x4 m_plmap_xform;
	float4 m_plmap_clamp[2];
CBUFFER_END

CBUFFER(CBMaterial, 3)
	float4 dt_params;
	float m_AlphaRef;
	uint BaseIsBC1;
	float4 m_lmap[2];
	float4 tfactor;
CBUFFER_END

CBUFFER(CBLight, 4)
	float4 Ldynamic_color;
	float4 Ldynamic_pos;
	float4 Ldynamic_dir;
	int Ldynamic_hud;
	float Ldynamic_smap; // the page of the shadow atlas a local light reads
	float4x4 m_shadow_sun[3];
	float4x4 m_shadow;
	float3x4 m_sunmask;
	float4x4 L_dynamic_xform;
	float3 vMinBounds;
	float3 vMaxBounds;
	float4 FrustumClipPlane[6];
	float4 SunCaptureDirectionDepth[3];
	float4 SunReceiverWarpBias[3];
	float4 SunCacheParams;
	int SunContactStart;
	float4 HeightfieldWorldToGrid; // xy: the grid's origin in the world's xz, zw: texels a metre along x and z
	float4 HeightfieldDecode; // x, y: a code into metres, z: one code's step in metres
	float4 HeightfieldGrid; // width, height, scan length, rows of the sheared scan
	float4 HeightfieldParams; // x: on, y: the ceiling's drop a scan step, z: receiver bias, w: heighfield_filtering
	float4 HeightfieldScan; // major axis (0 x, 1 z), its direction, shear, row offset
CBUFFER_END

CBUFFER(CBPass, 5)
	float4x4 m_P_hud;
	float4x4 m_texgen;
	float4x4 m_xform;
	float4x4 m_xform_v;
	float4 consts;
	float4 wave;
	float4 wind;
	float4 consts_old;
	float4 wave_old;
	float4 wind_old;
	float4 c_scale;
	float4 c_bias;
	float4 c_sun;
	float4x4 m_invP_hud;
	float4 mblur_params;
	float4x4 m_VP_hud; // the HUD's view and projection in every view, for the parts of it the scene draws
	float4x4 m_VP_hud_old;
	// The wind the scene's trees sway in, SceneView::wind_origin, wind_field and wind_grid
	float4 trees_wind_origin;
	float4 trees_wind_field;
	float4 trees_wind_grid;
CBUFFER_END

// The froxel fog of the view (common\vfog_common.hlsli, VolumetricFog.cpp), written once a frame before any surface
// and its w again by vfog_apply
CBUFFER(CBVolumetricFog, 6)
	float3x4 vfog_inv_view; // the grid's view space into the world: the frame's camera, without the jitter
	float4 vfog_grid; // x, y, z: froxels across, down and in depth, w: 0 not drawn this frame, 1 drawn and laid over what is opaque by vfog_apply, 2 after vfog_apply: a surface lays it itself, 3 the same with no grid: the weather's air alone by a point's distance (no extinction, or a pass of the froxels turned down)
	float4 vfog_depth; // x: the end of the first layer, y: of the grid, in metres of view depth, z: log(y / x), w: r_vfog_debug_sun (0 as the frame has it, 1 the heightfield alone shadows the sun in the air, 2 the cascades alone, 3 the air coloured by which of them answers)
	float4 vfog_ray; // xy: a metre of view depth across and up at the edge of the view (1 / m_P._11, 1 / m_P._22), z: how much of the fog is laid over the sky (r_vfog_sky), w: the slice r_vfog_debug_slice shows
	float4 vfog_screen; // xy: a pixel of the view in its uv, z: how many steps of the colour vfog_apply's noise spans (r_vfog_dither, 0 none), w: how many froxels to each side the points of a froxel spread
	float4 vfog_medium; // x: extinction of the air past the weather's fog_near, per metre, y: metres along the ray to there (in front of it the air is vfog_air.x of that), z, w: the points of a froxel the sun and the lamps are taken at
	float4 vfog_scatter; // rgb: the light around a point of the air far from the eye, linear, one colour all over the view: vfog_sky times r_vfog_ambient_scale, or with the weather's own sky its fog colour times that plus vfog_sky; w: how much of the closing at fog_far is laid (r_vfog_density_scale, no more than 1)
	float4 vfog_tail_medium; // x: extinction past the grid, per metre, y: metres along the ray at which nothing is left (the weather's fog_far), z: 1 / the stretch before it over which the air closes, w: above 0 vfog_apply reads the grid by a cubic filter across the view
	float4 vfog_sky; // rgb: the sky's light around a point of the air under an open sky, linear: the mean of the weather's ambient cubes over the sphere, the ground dark, times r_vfog_ibl_scale; w: r_vfog_local_radius
	float4 vfog_local; // x: 1 when the lobes of the cube around the eye are read (vfog_lobes), y: the share of their history kept, z: r_vfog_ibl_scale, w: what of a lamp's light on a surface the air scatters evenly (a quarter times r_vfog_local_scale)
	float4 vfog_sun; // rgb: what of the sun's light the air scatters evenly, linear (a quarter of its light on a surface times r_vfog_sun_scale), w: r_vfog_anisotropy, the g of the Henyey-Greenstein phase
	float4x4 vfog_prev_view_project; // the world into the clip space of the frame before, without the jitter
	float4 vfog_prev_depth; // xyz: vfog_depth of the frame before, w: its vfog_medium.y, where the air started
	float4 vfog_temporal; // x: the share of the froxels' history kept, 0 in a frame that has none, y: the frame's turn of 16 in the points' sequence, z: the shadow maps' filter in the air (r_vfog_shadow_filter: 0 one tap, 1 3x3, 2 5x5), w: 1 with r_vfog_jitter on
	float4 vfog_air; // x: the air in front of vfog_medium.y as a share of the air past it (r_vfog_haze), y: the least extinction, per metre, the lamps' light is scattered by (r_vfog_beam; 0 in a frame the air takes no lamps), z: how high above the eye the air stands, m (r_vfog_top): the sky is seen through that much of it, w: metres along the ray in front of which there is no air at all
	float4 vfog_ground; // the low air: x: its extinction at its base and under it, per metre (0: none), y: the world's height of its base, z: 1 / the height over which it thins by e, w: the least extinction the sun's light is scattered by (r_vfog_beam_sun; 0 in a frame the air takes no sun)
	float4 vfog_horizon; // the light of the air far off, that of the procedural sky over its horizon, linear, by three terms round it (Atmosphere::Horizon). rgb: its mean, w: how much of the light around it stands for there (r_vfog_horizon; 0 with no such sky or under closed clouds)
	float4 vfog_horizon_sun; // rgb: what grows with the cosine of the turn from the sun's side, w: 1 / the distance along the ray from which that light is whole
	float4 vfog_horizon_turn; // rgb: with the cosine of twice the turn, w: 1 / the height above the eye over which the weather's air thins by e (r_vfog_thin of 1 / r_vfog_top; 0: it does not)
	float4 vfog_dense; // how thick air evens out the phase (vfog_even). x: metres, the g is less by e every 1 / x of extinction (r_vfog_even), y: the extinction from which on it is, per metre, z: how much of the light around the air in the sun's shadow loses (r_vfog_ambient_shade)
	float4 vfog_noise; // the billows of the air (vfog_billows of vfog_inject). x: how much thicker and thinner they make it, 0 none (r_vfog_noise), y: 1 / the metres their noise repeats over (r_vfog_noise_size), z: the seconds of the wind around the eye they are carried ahead by, 0 where that wind is not read, w: the most that carries them, m
	float4 vfog_noise_drift; // xyz: how far the global wind has carried the noise, m, kept within one repeat
	float4 vfog_wind; // xy: the world's xz at the corner of the wind around the eye (s_vfog_wind), zw: the global wind it was composed from, m/s along x and z
CBUFFER_END

// Holds register 8 in the list of blocks: the level's frame binds its SceneForwardBlock there
CBUFFER(CBFree, 8)
	// HDR camera. Keep this block within the one 256-byte slot already streamed for it.
	float4 HdrWhite; // strength, pull to daylight, mired shift, tint scale
	float4 HdrLooks; // procedural, combined, masked, SDR decode power during histogram capture
	float4 HdrDepth[2]; // fade in start/end, fade out start/end
	float4 HdrBloom; // output texel, last bloom texel center
	float4 HdrGrid; // inverse allocated grid and broad sizes
	float4 HdrLocal; // shadow, highlight and detail slopes, broad mix. Blur dispatch uses axis and inverse size.
	float4 HdrSize; // output and meter extents
	float4 HdrRender; // render extent, histogram stripes, bloom scale
	float4 HdrTime; // dt, keep history, response, bias
	float4 HdrExposure; // gray, EV limits, curve weight
	float4 HdrCamera; // profile, fixed EV, local enabled, field strength
	// Display and grading LUT bakes share these registers.
	float4 HdrRanges[2];
	float4 HdrWeights;
	float4 HdrLayers; // linear, log, base weight, reserved
CBUFFER_END

#define DRAW_SOURCE_STATIC 0u
#define DRAW_SOURCE_SKINNED 1u
#define DRAW_SOURCE_RING 2u
#define DRAW_SOURCE_MASK 3u
#define DRAW_PAGE_SHIFT 2u
#define DRAW_PAGE_MASK 7u
#define DRAW_QUADS 32u

CBUFFER(CBDraw, 13)
	float4 L_material;
	float4 hemi_cube_pos_faces;
	float4 hemi_cube_neg_faces;
	float4 L_model_light_color;
	float4 L_model_light_dir;
	float triLOD;
	uint draw_vertex_base;
	uint draw_source_base;
	uint draw_flags;
CBUFFER_END

#endif
