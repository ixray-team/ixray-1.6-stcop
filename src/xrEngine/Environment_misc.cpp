#include "stdafx.h"
#include "Environment.h"
#include "xr_efflensflare.h"
#include "thunderbolt.h"
#include "Rain.h"

#include "IGame_Level.h"
#include "../xrServerEntities/object_broker.h"
#include "../xrServerEntities/LevelGameDef.h"
#include "../xrServerEntities/ShapeData.h"
#include "../xrSound/ai_sounds.h"

void CEnvModifier::load	(IReader* fs, u32 version)
{
	use_flags.one					();
	fs->r_fvector3	(position);
	radius			= fs->r_float	();
	power			= fs->r_float	();
	far_plane		= fs->r_float	();
	fs->r_fvector3	(fog_color);
	fog_density		= fs->r_float	();
	fs->r_fvector3	(ambient);
	fs->r_fvector3	(sky_color);
	fs->r_fvector3	(hemi_color);

	if(version>=0x0016)
	{
		use_flags.assign(fs->r_u16());
	}

	if(version>=0x0018)
	{
		shape_type = fs->r_u8();
		Fvector R, S;
		fs->r_fvector3(R);
		fs->r_fvector3(S);

		obb.m_translate.set(position);
		obb.m_rotate.set(Fmatrix().setXYZ(R));
		obb.m_halfsize.set(S);
	}
	else
		shape_type = CShapeData::cfSphere;

}

float CEnvModifier::sum(CEnvModifier& M, Fvector3& view)
{
	float _dist_sq = 0;

	switch(M.shape_type)
	{
	case CShapeData::cfSphere:
	{
		_dist_sq	=	view.distance_to_sqr(M.position);
	}
	break;
	case CShapeData::cfBox:
	{
		Fmatrix xform; M.obb.xform_get(xform);
		Fvector n, p;
		// make 6 planes from OBB
		Fplane pl[6];

		pl[0].build_unit_normal(p.set( M.obb.m_halfsize.x, 0, 0), n.set( 1, 0, 0) ).transform(xform); // +X
		pl[1].build_unit_normal(p.set(-M.obb.m_halfsize.x, 0, 0), n.set(-1, 0, 0) ).transform(xform); // -X
		pl[2].build_unit_normal(p.set( 0, M.obb.m_halfsize.y, 0), n.set( 0, 1, 0) ).transform(xform); // +Y
		pl[3].build_unit_normal(p.set( 0,-M.obb.m_halfsize.y, 0), n.set( 0,-1, 0) ).transform(xform); // -Y
		pl[4].build_unit_normal(p.set( 0, 0, M.obb.m_halfsize.z), n.set( 0, 0, 1) ).transform(xform); // +Z
		pl[5].build_unit_normal(p.set( 0, 0,-M.obb.m_halfsize.z), n.set( 0, 0,-1) ).transform(xform); // -Z

		p.set(view);

		for(int i = 0; i < 6; i++)
			if(pl[i].classify(p) > 0.0f)
				pl[i].project(p, p);

		_dist_sq	=	view.distance_to_sqr(p);
	}
	break;
	default:
		NODEFAULT;
	}

	if (_dist_sq>=(M.radius*M.radius))
		return			0;

	float	_att		=	1-_sqrt(_dist_sq)/M.radius;	//[0..1];
	float	_power		=	M.power*_att;
	

	if(M.use_flags.test(eViewDist))
	{
		far_plane			+=	M.far_plane*_power;
		use_flags.set		(eViewDist, true);
	}
	if(M.use_flags.test(eFogColor))
	{
		fog_color.mad		(M.fog_color,_power);
		use_flags.set		(eFogColor, true);
	}
	if(M.use_flags.test(eFogDensity))
	{
		fog_density			+=	M.fog_density*_power;
		use_flags.set		(eFogDensity, true);
	}

	if(M.use_flags.test(eAmbientColor))
	{
		ambient.mad			(M.ambient,_power);
		use_flags.set		(eAmbientColor, true);
	}

	if(M.use_flags.test(eSkyColor))
	{
		sky_color.mad		(M.sky_color,_power);
		use_flags.set		(eSkyColor, true);
	}

	if(M.use_flags.test(eHemiColor))
	{
		hemi_color.mad		(M.hemi_color,_power);
		use_flags.set		(eHemiColor, true);
	}
	
	return				_power;
}

//-----------------------------------------------------------------------------
// Environment ambient
//-----------------------------------------------------------------------------
void CEnvAmbient::SSndChannel::load(CInifile& config, const char* sect, const char* sectionToReadFrom)
{
	m_load_section = sectionToReadFrom ? sectionToReadFrom : sect;

    if (config.r_fvector2_nullable(m_load_section, "sound_dist", m_sound_dist))
    {
        if (m_sound_dist.x > m_sound_dist.y)
            std::swap(m_sound_dist.x, m_sound_dist.y);
        config.r_float_nullable(m_load_section, "min_distance", m_sound_dist.x);
        config.r_float_nullable(m_load_section, "max_distance", m_sound_dist.y);
    }
    else
    {
        m_sound_dist.x = config.r_float(m_load_section, "min_distance");
        m_sound_dist.y = config.r_float(m_load_section, "max_distance");
    	if (!I_ASSERT_M(m_sound_dist.x <= m_sound_dist.y,
			"In enviroment sound channel section [%s] min_distance [%f] is bigger than max_distance [%f]!",
			m_load_section.c_str(), m_sound_dist.x, m_sound_dist.y))
    	{
    		std::swap(m_sound_dist.x, m_sound_dist.y);
    	}
    }

    Ivector2 staticPeriod;
    Ivector4 period;
    if (config.r_ivector4_nullable(m_load_section, "sound_period", period)) // Pre Clear Sky
    {
        config.r_s32_nullable(m_load_section, "period0", period.x);
        config.r_s32_nullable(m_load_section, "period1", period.y);
        config.r_s32_nullable(m_load_section, "period2", period.z);
        config.r_s32_nullable(m_load_section, "period3", period.w);
        m_sound_period.set(period.mul(1000.f));
    }
    else if (config.r_ivector2_nullable(m_load_section, "sound_period", staticPeriod)) // SOC
    {
        period = { staticPeriod.x, staticPeriod.y, staticPeriod.x, staticPeriod.y };
        config.r_s32_nullable(m_load_section, "period0", period.x);
        config.r_s32_nullable(m_load_section, "period1", period.y);
        config.r_s32_nullable(m_load_section, "period2", period.z);
        config.r_s32_nullable(m_load_section, "period3", period.w);
        m_sound_period.set(period.mul(1000.f));
    }
    else // COP
    {
        m_sound_period.x = config.r_s32(m_load_section, "period0");
        m_sound_period.y = config.r_s32(m_load_section, "period1");
        m_sound_period.z = config.r_s32(m_load_section, "period2");
        m_sound_period.w = config.r_s32(m_load_section, "period3");
    }

	R_ASSERT				(m_sound_period.x <= m_sound_period.y && m_sound_period.z <= m_sound_period.w);

    const char* snds = config.r_string(m_load_section, "sounds");
    const int cnt = _GetItemCount(snds);
    string_path tmp;
    R_ASSERT3(cnt, "sounds empty", m_load_section.c_str());

	m_sounds.resize			(cnt);

	for (size_t k=0; k<cnt; ++k)
	{
		_GetItem			(snds,k,tmp);
		m_sounds[k].create	(tmp,st_Effect, ESoundTypes::SOUND_TYPE_WORLD_AMBIENT);
	}
}

CEnvAmbient::SEffect* CEnvAmbient::create_effect	(CInifile& config, const char* id)
{
	SEffect*					result = new SEffect();
	result->life_time			= iFloor(config.r_float(id,"life_time")*1000.f);
	result->particles			= config.r_string	(id,"particles");		
	VERIFY						(result->particles.size());
	result->offset				= config.r_fvector3	(id,"offset");
	result->wind_gust_factor	= config.r_float(id,"wind_gust_factor");
	
	if (config.line_exist(id,"sound"))
		result->sound.create	(config.r_string(id,"sound"),st_Effect, ESoundTypes::SOUND_TYPE_WORLD_AMBIENT);

	if (config.line_exist(id,"wind_blast_strength")) {
		result->wind_blast_strength		= config.r_float(id,"wind_blast_strength");
		result->wind_blast_direction.setHP	(deg2rad(config.r_float(id,"wind_blast_longitude")), 0.f);
		result->wind_blast_in_time		= config.r_float(id,"wind_blast_in_time");
		result->wind_blast_out_time		= config.r_float(id,"wind_blast_out_time");
		return							(result);
	}

	result->wind_blast_strength			= 0.f;
	result->wind_blast_direction.set	(0.f, 0.f, 1.f);
	result->wind_blast_in_time			= 0.f;
	result->wind_blast_out_time			= 0.f;

	return								(result);
}

CEnvAmbient::SSndChannel* CEnvAmbient::create_sound_channel	(CInifile& config, const char* id, const char* sectionToReadFrom)
{
	SSndChannel*			result = new SSndChannel();
	result->load			(config, id, sectionToReadFrom);
	return					(result);
}

CEnvAmbient::~CEnvAmbient						()
{
	destroy					();
}

void CEnvAmbient::destroy ()
{
	delete_data				(m_effects);
	delete_data				(m_sound_channels);
}

void CEnvAmbient::load( 
		CInifile& ambients_config,
		CInifile& sound_channels_config,
		CInifile& effects_config,
		const shared_str& sect
	)
{
	m_ambients_config_filename = ambients_config.fname();
	m_load_section		= sect;
	string_path			tmp;
	
	// sounds
    const char* channels = nullptr;
	bool overrideReadingSection = false;
	if (ambients_config.line_exist(sect, "sounds"))
	{
		channels = ambients_config.r_string(sect, "sounds");
		overrideReadingSection = true;
	}
    if (ambients_config.line_exist(sect, "snd_channels"))
    {
        channels = ambients_config.r_string(sect, "snd_channels");
		overrideReadingSection = false;
	}
    if (ambients_config.line_exist(sect, "sound_channels")) // higher priority
    {
        channels = ambients_config.r_string(sect, "sound_channels");
		overrideReadingSection = false;
	}

	// SOC has no separate sound channels in env ambient section
	// Env ambient IS the sound channel in SOC
	size_t cnt = overrideReadingSection ? 1 : _GetItemCount(channels);
	m_sound_channels.resize	(cnt);

	for (size_t i=0; i<cnt; ++i)
        m_sound_channels[i] = create_sound_channel(sound_channels_config, _GetItem(channels, i, tmp),
            overrideReadingSection ? m_load_section.c_str() : nullptr);

	// effects
    Fvector2 period;
    if (ambients_config.r_fvector2_nullable(sect, "effect_period", period))
    {
        ambients_config.r_float_nullable(sect, "min_effect_period", period.x);
        ambients_config.r_float_nullable(sect, "max_effect_period", period.y);
    }
    else
    {
        period.x = ambients_config.r_float(sect, "min_effect_period");
        period.y = ambients_config.r_float(sect, "max_effect_period");
    }
    m_effect_period.set(iFloor(period.x * 1000.f), iFloor(period.y * 1000.f));

	if (ambients_config.line_exist(sect, "effects"))
	{
		const char* effs = ambients_config.r_string(sect, "effects");
		cnt = _GetItemCount(effs);
		//	R_ASSERT3				(cnt,"effects empty", sect.c_str());

		m_effects.resize(cnt);
		for (size_t k = 0; k < cnt; ++k)
			m_effects[k] = create_effect(effects_config, _GetItem(effs, k, tmp));
	}

	R_ASSERT					(!m_sound_channels.empty() || !m_effects.empty());
}

//-----------------------------------------------------------------------------
// Environment descriptor
//-----------------------------------------------------------------------------
CEnvDescriptor::CEnvDescriptor	(shared_str const& identifier) :
	m_identifier		(identifier)
{
	old_style			= false;

	exec_time			= 0.0f;
	exec_time_loaded	= 0.0f;
	
	clouds_color.set	(1,1,1,1);
	sky_color.set		(1,1,1);
	sky_rotation		= 0.0f;

	far_plane			= 400.0f;;

	fog_color.set		(1,1,1);
	fog_density			= 0.0f;
	fog_distance		= 400.0f;

	rain_type			= "default";

	rain_density		= 0.0f;
	rain_color.set		(0,0,0);

	rain_angle			= 0.0f;
	rain_length			= 5.0f;
	rain_width			= 0.3f;
	rain_speed_min		= 40.0f;
	rain_speed_max		= 80.0f;
	rain_angle_rotation = 0.f;

	bolt_period			= 0.0f;
	bolt_duration		= 0.0f;

    wind_velocity		= 0.0f;
    wind_direction		= 0.0f;
    wind_intensity		= 1.0f;
    wind_debris			= 1.0f;
    
	ambient.set			(0,0,0);
	hemi_color.set		(1,1,1,1);
	sun_color.set		(1,1,1);
	sun_dir.set			(0,-1,0);

	m_fSunShaftsIntensity = 0;
	m_fWaterIntensity = 1;
	m_fAmbientScale = 1;

    lens_flare_id		= "";
	tb_id				= "";
    
	env_ambient			= nullptr;

	trees_amplitude = 0.005f;
	trees_speed = 1.00f;
	trees_rotation = 10.0f;
	trees_wave.set(.1f, .01f, .11f);
}

#define	C_CHECK(C)	if (C.x<0 || C.x>2 || C.y<0 || C.y>2 || C.z<0 || C.z>2)	{ Msg("! Invalid '%s' in env-section '%s'",#C,identifier);}
void CEnvDescriptor::load	(CEnvironment& environment, CInifile& config, const char* section)
{
	const char* identifier = m_identifier.c_str();
	bool oldStyle = false;
	if (section)
	{
		identifier = section;
		oldStyle = true;
	}

	Ivector3 tm				={0,0,0};
    [[maybe_unused]] const int result = sscanf(m_identifier.c_str(), "%d:%d:%d", &tm.x, &tm.y, &tm.z);
    //R_ASSERT3(result == 3 && (tm.x >= 0) && (tm.x < 24) && (tm.y >= 0) && (tm.y < 60) && (tm.z >= 0) && (tm.z < 60),
    //    "Incorrect weather time", m_identifier.c_str());
	exec_time				= tm.x*3600.f+tm.y*60.f+tm.z;
	exec_time_loaded		= exec_time;
	string_path				st,st_env;
	xr_strcpy				(st,config.r_string	(identifier,"sky_texture"));
	xr_strconcat(st_env,st,"#small"		);
	sky_texture_name		= st;
	sky_texture_env_name	= st_env;
	clouds_texture_name		= config.r_string	(identifier,"clouds_texture");
	const char*	cldclr			= config.r_string	(identifier,"clouds_color");
	float	multiplier		= environment.multiplier_clouds_color, save=0;
	sscanf					(cldclr,"%f,%f,%f,%f,%f",&clouds_color.x,&clouds_color.y,&clouds_color.z,&clouds_color.w,&multiplier);
	save=clouds_color.w;	clouds_color.mul		(.5f*multiplier);		
	clouds_color.w			= save; 
	
	sky_color				= config.r_fvector3	(identifier,"sky_color");
	
	if (config.line_exist(identifier,"sky_rotation"))	sky_rotation	= deg2rad(config.r_float(identifier,"sky_rotation"));
	else											sky_rotation	= 0;
	far_plane				= config.r_float	(identifier,"far_plane");
	fog_color				= config.r_fvector3	(identifier,"fog_color");
	fog_density				= config.r_float	(identifier,"fog_density");
	fog_distance			= config.r_float	(identifier,"fog_distance");

	rain_type				= 
		config.line_exist(identifier, "rain_type") ? config.r_string(identifier, "rain_type") : "default";

	rain_density			= config.r_float	(identifier,"rain_density");		clamp(rain_density,0.f,1.f);
	rain_color				= config.r_fvector3	(identifier,"rain_color");

	rain_angle = config.line_exist(identifier, "rain_angle") ? config.r_float(identifier, "rain_angle") : 0.0f;
	clampr(-30.0f, 30.0f, rain_angle);

	rain_length = config.line_exist(identifier, "rain_length") ? config.r_float(identifier, "rain_length") : 5.0f;
	rain_width = config.line_exist(identifier, "rain_width") ? config.r_float(identifier, "rain_width") : 0.3f;

	rain_speed_min = config.line_exist(identifier, "rain_speed_min") ? config.r_float(identifier, "rain_speed_min") : 40.0f;
	rain_speed_max = config.line_exist(identifier, "rain_speed_max") ? config.r_float(identifier, "rain_speed_max") : 80.0f;

	rain_angle_rotation = deg2rad(config.line_exist(identifier, "rain_angle_rotation") ? config.r_float(identifier, "rain_angle_rotation") : 0.0f);
	clampr(0.0f, 360.f, rain_angle_rotation);

	wind_velocity			= config.r_float	(identifier,"wind_velocity");
	wind_direction			= deg2rad(config.r_float(identifier,"wind_direction"));
	wind_intensity			= config.line_exist(identifier,"wind_intensity") ? config.r_float(identifier,"wind_intensity") : 1.0f;
	wind_debris				= config.line_exist(identifier,"wind_debris") ? config.r_float(identifier,"wind_debris") : 1.0f;

	const auto ReadWindEffectScale = [&](const char* Name)
	{
		float Value = 1.0f;
		config.r_float_nullable(identifier, Name, Value);
		return std::isfinite(Value) ? std::clamp(Value, 0.0f, MaxWindEffectScale) : 1.0f;
	};
	WindGusts = ReadWindEffectScale("wind_gusts");
	WindTreeSway = ReadWindEffectScale("wind_tree_sway");
	WindLeaves = ReadWindEffectScale("wind_leaves");
	WindDust = ReadWindEffectScale("wind_dust");
	WindDustOpacity = ReadWindEffectScale("wind_dust_opacity");

	if (config.line_exist(identifier, "hemisphere_color"))
	{
		hemi_color = config.r_fvector4(identifier, "hemisphere_color");
	}
	else
	{
		hemi_color = config.r_fvector4(identifier, "hemi_color");
	}
	sun_color				= config.r_fvector3	(identifier,"sun_color");

	if (oldStyle)
	{
		ambient = pSettings->r_fvector3(identifier, "ambient");

		if (config.line_exist(identifier, "env_ambient"))
			env_ambient = environment.AppendEnvAmb(config.r_string(identifier, "env_ambient"), pSettings);
	}
	else
	{
		ambient = config.r_fvector3(identifier, "ambient_color");
		if (config.line_exist(identifier, "ambient"))
			env_ambient = environment.AppendEnvAmb(config.r_string(identifier, "ambient"));
	}

	if (config.line_exist(identifier, "tree_amplitude_intensity"))
		trees_amplitude = config.r_float(identifier, "tree_amplitude_intensity");

	
	float sun_altitude = 0.f;
	float sun_longitude = 0.f;
	if (config.line_exist(identifier, "sun_altitude"))
	{
		sun_altitude = config.r_float(identifier, "sun_altitude");
		sun_longitude = config.r_float(identifier, "sun_longitude");
		sun_dir.setHP(
			deg2rad(sun_altitude),
			deg2rad(sun_longitude)
		);
		R_ASSERT(_valid(sun_dir));
	}
	else if (config.line_exist(identifier, "sun_dir"))
	{
		sun_dir.setHP(
			deg2rad(config.r_fvector2(identifier, "sun_dir").y),
			deg2rad(config.r_fvector2(identifier, "sun_dir").x)
		);
	}

	if (sun_dir.y >= 0)
	{
		// Автофикс: если y >= 0, делаем его немного отрицательным
		sun_dir.y = -fabs(sun_dir.y) - FLT_EPSILON;
		sun_dir.normalize();
	}

	VERIFY2(sun_dir.y < 0,
		make_string<const char*>("Invalid sun direction settings while loading\n"
			"Config: %s\n"
			"Time: %s\n"
			"sun_altitude = %.6f (deg), sun_longitude = %.6f (deg)\n"
			"Computed sun_dir = (%.6f, %.6f, %.6f)",
			config.fname(),
			identifier,  // Текущее время, зависит от движка
			sun_altitude, sun_longitude,
			sun_dir.x, sun_dir.y, sun_dir.z));
	
    if (oldStyle)
    {
        lens_flare_id = environment.eff_LensFlare->AppendDef(environment, pSettings,
            config.r_string(section, "flares"));
        tb_id = environment.eff_Thunderbolt->AppendDef(environment, pSettings,
            pSettings, config.r_string(section, "thunderbolt"));
    }
    else
    {
        lens_flare_id = environment.eff_LensFlare->AppendDef(
            environment, environment.m_suns_config, config.r_string(identifier, "sun"));
        tb_id = environment.eff_Thunderbolt->AppendDef(environment, environment.m_thunderbolt_collections_config,
            environment.m_thunderbolts_config, config.r_string(identifier, "thunderbolt_collection"));
    }

	if (tb_id.size())
	{
		if (!config.r_float_nullable(identifier, "bolt_period", bolt_period))
		{
			bolt_period = config.r_float(identifier, "thunderbolt_period");
		}
		if (!config.r_float_nullable(identifier, "bolt_duration", bolt_duration))
		{
			bolt_duration = config.r_float(identifier, "thunderbolt_duration");
		}
	}
	config.r_float_nullable(identifier,"sun_shafts_intensity", m_fSunShaftsIntensity);
	config.r_float_nullable(identifier,"water_intensity", m_fWaterIntensity);
	config.r_float_nullable(identifier,"ambient_scale", m_fAmbientScale);

	const auto ReadWithin = [&](const char* Name, float Default, float Least, float Most)
	{
		float Value = Default;
		config.r_float_nullable(identifier, Name, Value);
		return std::isfinite(Value) ? std::clamp(Value, Least, Most) : Default;
	};
	// A section from before the clouds is overcast if it rains or thunders. Its sun is dim already, so the clouds leave
	// a third of it, as the old mask of their shadow did
	const bool IsOvercast = rain_density > 0.01f || tb_id.size();
	CloudCover = ReadWithin("cloud_cover", IsOvercast ? 0.9f : 0.45f, 0.0f, 1.0f);
	// Without the key thunder has storm clouds, rain a low sheet with lumps in it; else heaps that close to a lumpy layer
	Fvector4 Types = { 0.0f, 0.0f, 0.0f, 1.0f };

	if (!tb_id.size())
	{
		const float Layered = std::clamp((CloudCover - 0.5f) / 0.3f, 0.0f, 1.0f);
		Types.set(0.0f, Layered, 1.0f - Layered, 0.0f);

		if (rain_density > 0.01f)
		{
			Types.set(0.5f, 0.5f, 0.0f, 0.0f);
		}
	}

	Fvector4 Asked = Types;
	config.r_fvector4_nullable(identifier, "cloud_types", Asked);
	float Whole = 0.0f;

	for (u32 Type = 0; Type < 4; ++Type)
	{
		Asked[Type] = std::isfinite(Asked[Type]) ? std::clamp(Asked[Type], 0.0f, 1.0f) : 0.0f;
		Whole += Asked[Type];
	}

	CloudTypes = Whole > 0.001f ? Asked.mul(1.0f / Whole) : Types;
	CloudShadow = ReadWithin("cloud_shadow", IsOvercast ? 0.7f : 1.0f, 0.0f, 1.0f);
	CloudDensity = ReadWithin("cloud_density", 1.0f, 0.0f, 4.0f);
	CloudBase = ReadWithin("cloud_base", 700.0f, 200.0f, 4000.0f);
	CloudThickness = ReadWithin("cloud_thickness", 1200.0f, 200.0f, 4000.0f);
	CloudSpeed = ReadWithin("cloud_speed", 10.0f, 0.0f, 100.0f);
	CloudSun = ReadWithin("cloud_sun", 1.0f, 0.0f, 4.0f);
	CloudScattering = ReadWithin("cloud_scattering", 1.0f, 0.0f, 4.0f);
	CloudAmbient = ReadWithin("cloud_ambient", 1.0f, 0.0f, 4.0f);
	CloudHaze = ReadWithin("cloud_haze", CloudHazeDefault, 0.0f, 2.0f);
	// Without the key fewer of them the fewer low ones there are, and none where the section wants no clouds
	CloudWisps = ReadWithin("cloud_wisps", CloudCover > 0.0f ? CloudWispsDefault * std::min(0.4f + 1.5f * CloudCover, 1.0f) : 0.0f, 0.0f, 1.0f);
	SkyHaze = ReadWithin("sky_haze", 1.0f, 0.0f, 10.0f);
	SkyCubemap = ReadWithin("sky_cubemap", 0.0f, 0.0f, 1.0f);

	if (config.line_exist(identifier, "luminary"))
	{
		const char* const Name = config.r_string(identifier, "luminary");
		const bool IsMoon = !xr_stricmp(Name, "moon");

		if (!IsMoon && xr_stricmp(Name, "sun"))
		{
			Msg("! Weather %s, [%s]: luminary is sun or moon, not %s", config.fname(), identifier, Name);
		}

		Luminary = IsMoon ? EnvLuminary::Moon : EnvLuminary::Sun;
	}

	const auto ReadPlace = [&](const char* Name, std::optional<float>& Value, float Least, float Most)
	{
		if (config.line_exist(identifier, Name))
		{
			Value = ReadWithin(Name, 0.0f, Least, Most);
		}
	};
	ReadPlace("sun_height", SunHeight, -90.0f, 90.0f);
	ReadPlace("moon_height", MoonHeight, -90.0f, 90.0f);
	ReadPlace("moon_azimuth", MoonAzimuth, -360.0f, 360.0f);
	config.r_fvector3_nullable(identifier, "cloud_tint", CloudTint);

	C_CHECK(clouds_color);
	C_CHECK(sky_color);
	C_CHECK(fog_color);
	C_CHECK(rain_color);
	C_CHECK(ambient);
	C_CHECK(hemi_color);
	C_CHECK(sun_color);
	C_CHECK(CloudTint);
}

void CEnvDescriptor::on_device_create	()
{
	m_pDescriptor->OnDeviceCreate(*this);
	/*
	if (sky_texture_name.size())	
		sky_texture.create		(sky_texture_name.c_str());

	if (sky_texture_env_name.size())
		sky_texture_env.create	(sky_texture_env_name.c_str());

	if (clouds_texture_name.size())	
		clouds_texture.create	(clouds_texture_name.c_str());
		*/
}

void CEnvDescriptor::on_device_destroy	()
{
	m_pDescriptor->OnDeviceDestroy();
	/*
	sky_texture.destroy		();
	sky_texture_env.destroy	();
	clouds_texture.destroy	();
	*/
}

//-----------------------------------------------------------------------------
// Environment Mixer
//-----------------------------------------------------------------------------
CEnvDescriptorMixer::CEnvDescriptorMixer(shared_str const& identifier) :
	CEnvDescriptor	(identifier)
{
}

void CEnvDescriptorMixer::destroy()
{
	m_pDescriptorMixer->Destroy();
	/*
	sky_r_textures.clear		();
	sky_r_textures_env.clear	();
	clouds_r_textures.clear		();
	*/

	//	Reuse existing code
	on_device_destroy();
/*
	sky_texture.destroy			();
	sky_texture_env.destroy		();
	clouds_texture.destroy		();
	*/
}

void CEnvDescriptorMixer::clear	()
{
	m_pDescriptorMixer->Clear();
	/*
	std::pair<u32,ref_texture>	zero = std::make_pair(u32(0),ref_texture(0));
	sky_r_textures.clear		();
	sky_r_textures.push_back	(zero);
	sky_r_textures.push_back	(zero);
	sky_r_textures.push_back	(zero);

	sky_r_textures_env.clear	();
	sky_r_textures_env.push_back(zero);
	sky_r_textures_env.push_back(zero);
	sky_r_textures_env.push_back(zero);

	clouds_r_textures.clear		();
	clouds_r_textures.push_back	(zero);
	clouds_r_textures.push_back	(zero);
	clouds_r_textures.push_back	(zero);
	*/
}

constexpr float NO_RAIN_TO_RAINY_TIME_OFFSET = 0.4f;

void CEnvDescriptorMixer::lerp	(CEnvironment* Env, CEnvDescriptor& A, CEnvDescriptor& B, float f, CEnvModifier& Mdf, float modifier_power)
{
	float	modif_power		=	1.f/(modifier_power+1);	// the environment itself
	float	fi				=	1-f;

	// XXX: it would be nice to lerp this too.
	old_style = A.old_style;

	m_pDescriptorMixer->lerp(&*A.m_pDescriptor, &*B.m_pDescriptor);
	/*
	sky_r_textures.clear		();
	sky_r_textures.push_back	(std::make_pair(0,A.sky_texture));
	sky_r_textures.push_back	(std::make_pair(1,B.sky_texture));

	sky_r_textures_env.clear	();

	sky_r_textures_env.push_back(std::make_pair(0,A.sky_texture_env));
	sky_r_textures_env.push_back(std::make_pair(1,B.sky_texture_env));

	clouds_r_textures.clear		();
	clouds_r_textures.push_back	(std::make_pair(0,A.clouds_texture));
	clouds_r_textures.push_back	(std::make_pair(1,B.clouds_texture));
	*/

	weight					=	f;

	// rain specific time weght, for making smoother rain and thunder
	float rain_f = f;
	{
		if (A.rain_density <= 0.01f) // if the previous desc did not have the rain at all - make a
		{	// delayed rain begining
			if (f < NO_RAIN_TO_RAINY_TIME_OFFSET) // dont start rain and rain effects, untill we are
				// close to the half of the cycle time
				rain_f = 0.f;
			else // if we are close to the half of the cycle time - start lerping rain
				rain_f = (f - NO_RAIN_TO_RAINY_TIME_OFFSET) /
				(1.f -
					NO_RAIN_TO_RAINY_TIME_OFFSET); // get the 0.0 - 1.0 value from offseted
			// weight for the rest of the time, when we
			// need the rain and rain effects enabled
		}
		else if (B.rain_density <= 0.01f) // if next weather is not rainy at all - then DO rain only
		{	// untill half of the cycle time is past
			if (f <
				1.f - NO_RAIN_TO_RAINY_TIME_OFFSET) // dont start rain and rain effects, untill we
				// are at least close to the half of the cycle
				rain_f =
				f /
				(1.f -
					NO_RAIN_TO_RAINY_TIME_OFFSET); // get the 0.0 - 1.0 value from offseted weight
			else // if we passed half of the time - stop rain and effects
				rain_f = 1.f;
		}
	}

	float rain_fi = 1.f - rain_f;

	R_ASSERT2(rain_f >= 0.f && rain_f <= 1.f, make_string<const char*>("rain_f = %f", rain_f));

	clouds_color.lerp		(A.clouds_color,B.clouds_color,f);

	sky_rotation			=	(fi*A.sky_rotation + f*B.sky_rotation);

	if(Mdf.use_flags.test(eViewDist))
		far_plane				=	std::min((fi*A.far_plane + f*B.far_plane + Mdf.far_plane)*modif_power, psViewDistance);
	else
		far_plane				=	std::min(fi*A.far_plane + f*B.far_plane, psViewDistance);
	
//.	fog_color.lerp			(A.fog_color,B.fog_color,f).add(Mdf.fog_color).mul(modif_power);
	fog_color.lerp			(A.fog_color,B.fog_color,f);
	if(Mdf.use_flags.test(eFogColor))
		fog_color.add(Mdf.fog_color).mul(modif_power);

//.	fog_density				=	(fi*A.fog_density + f*B.fog_density + Mdf.fog_density)*modif_power;
	fog_density				=	(fi*A.fog_density + f*B.fog_density);
	if(Mdf.use_flags.test(eFogDensity))
	{
		fog_density			+= Mdf.fog_density;
		fog_density			*= modif_power;
	}

	fog_distance			=	std::min(fi*A.fog_distance + f*B.fog_distance, psViewDistance);
	fog_near				=	(1.0f - fog_density)*0.85f * fog_distance;
	fog_far					=	0.99f * fog_distance;


	if (psDeviceFlags.test(rsClearBB))
	{
		fog_density = 0.f;
		fog_distance = 10000.f;
		fog_near = 10000.f;
		fog_far = 11000.f;
	}
	
	rain_density = rain_fi * A.rain_density + rain_f * B.rain_density;
	rain_color.lerp(A.rain_color, B.rain_color, rain_f);

	rain_angle = fi * A.rain_angle + f * B.rain_angle;
	rain_length = fi * A.rain_length + f * B.rain_length;
	rain_width = fi * A.rain_width + f * B.rain_width;

	rain_speed_min = fi * A.rain_speed_min + f * B.rain_speed_min;
	rain_speed_max = fi * A.rain_speed_max + f * B.rain_speed_max;

	rain_angle_rotation = fi * A.rain_angle_rotation + f * B.rain_angle_rotation;

	bolt_period = fi * A.bolt_period + f * B.bolt_period;
	bolt_duration = fi * A.bolt_duration + f * B.bolt_duration;

	// wind
	wind_velocity			=	fi*A.wind_velocity + f*B.wind_velocity;
	wind_direction			=	fi*A.wind_direction + f*B.wind_direction;
	wind_intensity			=	fi*A.wind_intensity + f*B.wind_intensity;
	wind_debris				=	fi*A.wind_debris + f*B.wind_debris;
	WindGusts = std::lerp(A.WindGusts, B.WindGusts, f);
	WindTreeSway = std::lerp(A.WindTreeSway, B.WindTreeSway, f);
	WindLeaves = std::lerp(A.WindLeaves, B.WindLeaves, f);
	WindDust = std::lerp(A.WindDust, B.WindDust, f);
	WindDustOpacity = std::lerp(A.WindDustOpacity, B.WindDustOpacity, f);

	CloudCover = std::lerp(A.CloudCover, B.CloudCover, f);
	CloudDensity = std::lerp(A.CloudDensity, B.CloudDensity, f);
	CloudBase = std::lerp(A.CloudBase, B.CloudBase, f);
	CloudThickness = std::lerp(A.CloudThickness, B.CloudThickness, f);
	CloudSpeed = std::lerp(A.CloudSpeed, B.CloudSpeed, f);
	CloudShadow = std::lerp(A.CloudShadow, B.CloudShadow, f);
	SkyHaze = std::lerp(A.SkyHaze, B.SkyHaze, f);
	CloudSun = std::lerp(A.CloudSun, B.CloudSun, f);
	CloudScattering = std::lerp(A.CloudScattering, B.CloudScattering, f);
	CloudAmbient = std::lerp(A.CloudAmbient, B.CloudAmbient, f);
	CloudHaze = std::lerp(A.CloudHaze, B.CloudHaze, f);
	CloudWisps = std::lerp(A.CloudWisps, B.CloudWisps, f);
	SkyCubemap = std::lerp(A.SkyCubemap, B.SkyCubemap, f);
	CloudTint.lerp(A.CloudTint, B.CloudTint, f);
	CloudTypes.lerp(A.CloudTypes, B.CloudTypes, f);

	m_fSunShaftsIntensity	=	fi*A.m_fSunShaftsIntensity + f*B.m_fSunShaftsIntensity;
	m_fWaterIntensity		=	fi*A.m_fWaterIntensity + f*B.m_fWaterIntensity;
	m_fAmbientScale			=	fi*A.m_fAmbientScale + f*B.m_fAmbientScale;

	trees_amplitude = fi * A.trees_amplitude + f * B.trees_amplitude;

	// colors
//.	sky_color.lerp			(A.sky_color,B.sky_color,f).add(Mdf.sky_color).mul(modif_power);
	sky_color.lerp			(A.sky_color,B.sky_color,f);
	if(Mdf.use_flags.test(eSkyColor))
		sky_color.add(Mdf.sky_color).mul(modif_power);

//.	ambient.lerp			(A.ambient,B.ambient,f).add(Mdf.ambient).mul(modif_power);
	ambient.lerp			(A.ambient,B.ambient,f);
	if(Mdf.use_flags.test(eAmbientColor))
		ambient.add(Mdf.ambient).mul(modif_power);

	hemi_color.lerp			(A.hemi_color,B.hemi_color,f);

	if (Mdf.use_flags.test(eHemiColor))
	{
		hemi_color.x += Mdf.hemi_color.x;
		hemi_color.y += Mdf.hemi_color.y;
		hemi_color.z += Mdf.hemi_color.z;
		hemi_color.x *= modif_power;
		hemi_color.y *= modif_power;
		hemi_color.z *= modif_power;
	}

	sun_color.lerp(A.sun_color, B.sun_color, f);

	if (rain_density > 0.f)
	{
		Env->wetness_factor += rain_density * Device.fTimeDelta * 0.025f;
	}
	else
	{
		Env->wetness_factor -= 0.0125f * Device.fTimeDelta;
	}

	clamp(Env->wetness_factor, 0.f, 1.f);

	R_ASSERT(_valid(A.sun_dir));
	R_ASSERT(_valid(B.sun_dir));
	sun_dir.lerp(A.sun_dir, B.sun_dir, f).normalize();
	R_ASSERT(_valid(sun_dir));

	VERIFY2(sun_dir.y < 0, "Invalid sun direction settings while lerp"); }

//-----------------------------------------------------------------------------
// Environment IO
//-----------------------------------------------------------------------------
CEnvAmbient* CEnvironment::AppendEnvAmb(const shared_str& sect, CInifile * pIni /*= nullptr*/)
{
    for (const auto& ambient : Ambients)
        if (ambient->name().equal(sect))
            return ambient;

    CEnvAmbient* ambient = Ambients.emplace_back(new CEnvAmbient());
    ambient->load(pIni ? *pIni : *m_ambients_config,
        pIni ? *pIni : *m_sound_channels_config,
        pIni ? *pIni : *m_effects_config, sect);
    return ambient;
}

void	CEnvironment::mods_load			()
{
	Modifiers.clear();
	string_path							path;
	if (FS.exist(path,"$level$","level.env_mod"))	
	{
		IReader*	fs	= FS.r_open		(path);
		u32			id	= 0;
		u32 ver		= 0x0015;
		u32 sz;

		while( 0!=(sz=fs->find_chunk(id)) )	
		{
			if(id==0 && sz==sizeof(u32))
			{
				ver				= fs->r_u32();
			}else
			{
				CEnvModifier		E;
				E.load				(fs, ver);
				Modifiers.push_back	(E);
			}
			id					++;
		}
		FS.r_close	(fs);
	}

	load_level_specific_ambients ();
}

void	CEnvironment::mods_unload		()
{
	Modifiers.clear();
}

CEnvModifier*	CEnvironment::new_modifier	()
{
	CEnvModifier em;
    em.shape_type = CShapeData::cfSphere;
	Modifiers.push_back(em);
    return &Modifiers.back();
}

void	CEnvironment::remove_modifier	(CEnvModifier *ptr)
{
	xr_list<CEnvModifier>::iterator it = Modifiers.begin(), end = Modifiers.end();
	for(; it != end; it++)
		if(&*it == ptr) {
			Modifiers.erase(it);
		return;
		}
}

void    CEnvironment::load_level_specific_ambients ()
{
	const shared_str level_name = g_pGameLevel->name();

	string_path path;
	xr_strconcat(path, "environment\\ambients\\", level_name.c_str(), ".ltx");

	string_path full_path;
	CInifile* level_ambients = new CInifile(
			FS.update_path(full_path, _game_config_, path),
			true,
			true,
			false);

	if (level_ambients->section_count() == 0)
	{
		xr_delete(level_ambients);
		return;
	}

    for (const auto& ambient : Ambients)
    {
        shared_str section_name = ambient->name();

        CInifile * sounds = m_sound_channels_config;
        CInifile * effects = m_effects_config;

        // choose a source ini file
        CInifile * source = nullptr;
        if (level_ambients && level_ambients->section_exist(section_name))
            source = level_ambients;
        else if (m_ambients_config && m_ambients_config->section_exist(section_name))
            source = m_ambients_config;
        else
        {
            source = pSettings;
            sounds = pSettings;
            effects = pSettings;
        }

        // check and reload if needed
        if (xr_strcmp(ambient->get_ambients_config_filename().c_str(), source->fname()))
        {
            ambient->destroy();
            ambient->load(*source, *sounds, *effects, section_name);
        }
    }

	xr_delete(level_ambients);
}

CEnvDescriptor* CEnvironment::create_descriptor	(shared_str const& identifier, CInifile* config, const char* section)
{
	CEnvDescriptor*	result = new CEnvDescriptor(identifier);
	if (config)
		result->load(*this, *config, section);
	return			result;
}

void CEnvironment::load_weathers		()
{
    if (!WeatherCycles.empty())
        return;

    FS_FileSet weathers;
    FS.file_list(weathers, "$game_weathers$", FS_ListFiles, "*.ltx");

    // CoP style weather config
    xr_string id;
    for (const auto& file : weathers)
    {
        const char* fileName = file.name.c_str();
        const size_t length = xr_strlen(fileName);
        id.assign(fileName, length - 4);
        EnvVec& env = WeatherCycles[id.c_str()];

        string_path file_path;
        FS.update_path(file_path, "$game_weathers$", fileName);
        CInifile* config = CInifile::Create(file_path);

        auto& sections = config->sections();
        env.reserve(sections.size());

        for (const auto& section : sections)
            env.emplace_back(create_descriptor(section.Name, config));

        CInifile::Destroy(config);
    }

    // SoC style weather config
    int weatherCount = 0;
    if (pSettings->section_exist("weathers"))
    {
        weatherCount = pSettings->line_count("weathers");
        Log("~ SoC style weather config detected");
    }

    for (int weatherIdx = 0; weatherIdx < weatherCount; ++weatherIdx)
    {
        const char* weatherName, *weatherSection;
        if (pSettings->r_line("weathers", weatherIdx, &weatherName, &weatherSection))
        {
            const int envCount = pSettings->line_count(weatherSection);

            EnvVec& env = WeatherCycles[weatherName];
            env.reserve(envCount);
            
            const char* executionTime, *envSection;
            for (int envIdx = 0; envIdx < envCount; ++envIdx)
            {
                if (pSettings->r_line(weatherSection, envIdx, &executionTime, &envSection))
                    env.emplace_back(create_descriptor(executionTime, pSettings, envSection));
            }
        }
    }

    R_ASSERT2(!WeatherCycles.empty(), "Empty weathers.");

    // sorting weather envs
    for (auto& cycle : WeatherCycles)
    {
        R_ASSERT3(cycle.second.size() > 1, "Environment in weather must >=2", cycle.first.c_str());
        std::sort(cycle.second.begin(), cycle.second.end(), sort_env_etl_pred);
    }

    SetWeather((*WeatherCycles.begin()).first.c_str());
}

void CEnvironment::load_weather_effects()
{
    if (!WeatherFXs.empty())
        return;

    FS_FileSet weathersEffects;
    FS.file_list(weathersEffects, "$game_weather_effects$", FS_ListFiles, "*.ltx");

    xr_string id;
    for (const auto& file : weathersEffects)
    {
        const char* fileName = file.name.c_str();
        const size_t length = xr_strlen(fileName);
        id.assign(fileName, length - 4);
        EnvVec& env = WeatherFXs[id.c_str()];

        string_path file_name;
        FS.update_path(file_name, "$game_weather_effects$", fileName);
        CInifile* config = CInifile::Create(file_name);

		CInifile::Root& sections = config->sections();
        env.reserve(sections.size() + 2);

        env.emplace_back(create_descriptor("00:00:00", nullptr));

        for (CInifile::Sect& sect : sections)
            env.emplace_back(create_descriptor(sect.Name, config));

        CInifile::Destroy(config);

        env.emplace_back(create_descriptor("24:00:00", nullptr));
        env.back()->exec_time_loaded = DAY_LENGTH;
    }

    // SoC style weather effects config
    u32 weatherEffectsCount = 0;
    if (pSettings->section_exist("weather_effects"))
    {
        weatherEffectsCount = pSettings->line_count("weather_effects");
        Log("~ SoC style weather effects config detected");
    }

    for (u32 weatherIdx = 0; weatherIdx < weatherEffectsCount; ++weatherIdx)
    {
        const char* weatherName, *weatherSection, *envSection;
        if (pSettings->r_line("weather_effects", weatherIdx, &weatherName, &weatherSection))
        {
            EnvVec& env = WeatherFXs[weatherName];
            env.emplace_back(create_descriptor("00:00:00", nullptr));

            const u32 envCount = pSettings->line_count(weatherSection);
            const char* executionTime;
            for (u32 envIdx = 0; envIdx < envCount; ++envIdx)
            {
                if (pSettings->r_line(weatherSection, envIdx, &executionTime, &envSection))
                {
                    env.emplace_back(create_descriptor(executionTime, pSettings, envSection));
                    env.back()->old_style = true;
                }
            }

            env.emplace_back(create_descriptor("24:00:00", nullptr));
            env.back()->exec_time_loaded = DAY_LENGTH;
        }
    }
    // sorting weather envs
    for (auto& fx : WeatherFXs)
    {
        R_ASSERT3(fx.second.size() > 1, "Environment in weather must >=2", fx.first.c_str());
        std::sort(fx.second.begin(), fx.second.end(), sort_env_etl_pred);
    }
}

void CEnvironment::load		()
{
	if (!CurrentEnv)
		create_mixer		();

	m_pRender->OnLoad();
	//tonemap					= Device.Resources->_CreateTexture("$user$tonemap");	//. hack
	if (!eff_Rain)    		eff_Rain 		= new CEffect_Rain();
	if (!eff_LensFlare)		eff_LensFlare 	= new CLensFlare();
	if (!eff_Thunderbolt)	eff_Thunderbolt	= new CEffect_Thunderbolt();
	
	load_weathers			();
	load_weather_effects	();
}

void CEnvironment::unload	()
{
	Held[0] = Held[1] = Shown[0] = Shown[1] = nullptr;
	EnvsMapIt _I,_E;
	// clear weathers
	_I		= WeatherCycles.begin();
	_E		= WeatherCycles.end();
	for (; _I!=_E; _I++){
		for (EnvIt it=_I->second.begin(); it!=_I->second.end(); it++)
			xr_delete	(*it);
	}

	WeatherCycles.clear		();
	// clear weather effect
	_I		= WeatherFXs.begin();
	_E		= WeatherFXs.end();
	for (; _I!=_E; _I++){
		for (EnvIt it=_I->second.begin(); it!=_I->second.end(); it++)
			xr_delete	(*it);
	}
	WeatherFXs.clear		();
	// clear ambient
	for (EnvAmbVecIt it=Ambients.begin(); it!=Ambients.end(); it++)
		xr_delete		(*it);
	Ambients.clear		();
	// misc
	xr_delete			(eff_Rain);
	xr_delete			(eff_LensFlare);
	xr_delete			(eff_Thunderbolt);
	CurrentWeather		= 0;
	CurrentWeatherName	= 0;
	CurrentEnv->clear	();
	Invalidate			();

	m_pRender->OnUnload	();
//	tonemap				= 0;
}

void EnvLook::Read(const CEnvDescriptor& Source)
{
	SkyColor = Source.sky_color;
	FogColor = Source.fog_color;
	Ambient = Source.ambient;
	SunColor = Source.sun_color;
	HemiColor = Source.hemi_color;
	CloudsColor = Source.clouds_color;
	SkyRotation = Source.sky_rotation;
	FarPlane = Source.far_plane;
	FogDensity = Source.fog_density;
	FogDistance = Source.fog_distance;
	RainDensity = Source.rain_density;
	WindVelocity = Source.wind_velocity;
	WindDirection = Source.wind_direction;
	SunShafts = Source.m_fSunShaftsIntensity;
	CloudCover = Source.CloudCover;
	CloudDensity = Source.CloudDensity;
	CloudBase = Source.CloudBase;
	CloudThickness = Source.CloudThickness;
	CloudSpeed = Source.CloudSpeed;
	CloudShadow = Source.CloudShadow;
	SkyHaze = Source.SkyHaze;
	CloudSun = Source.CloudSun;
	CloudScattering = Source.CloudScattering;
	CloudAmbient = Source.CloudAmbient;
	CloudHaze = Source.CloudHaze;
	CloudWisps = Source.CloudWisps;
	SkyCubemap = Source.SkyCubemap;
	CloudTint = Source.CloudTint;
	CloudTypes = Source.CloudTypes;
}

void EnvLook::Write(CEnvDescriptor& Target) const
{
	Target.sky_color = SkyColor;
	Target.fog_color = FogColor;
	Target.ambient = Ambient;
	Target.sun_color = SunColor;
	Target.hemi_color = HemiColor;
	Target.clouds_color = CloudsColor;
	Target.sky_rotation = SkyRotation;
	Target.far_plane = FarPlane;
	Target.fog_density = FogDensity;
	Target.fog_distance = FogDistance;
	Target.rain_density = RainDensity;
	Target.wind_velocity = WindVelocity;
	Target.wind_direction = WindDirection;
	Target.m_fSunShaftsIntensity = SunShafts;
	Target.CloudCover = CloudCover;
	Target.CloudDensity = CloudDensity;
	Target.CloudBase = CloudBase;
	Target.CloudThickness = CloudThickness;
	Target.CloudSpeed = CloudSpeed;
	Target.CloudShadow = CloudShadow;
	Target.SkyHaze = SkyHaze;
	Target.CloudSun = CloudSun;
	Target.CloudScattering = CloudScattering;
	Target.CloudAmbient = CloudAmbient;
	Target.CloudHaze = CloudHaze;
	Target.CloudWisps = CloudWisps;
	Target.SkyCubemap = SkyCubemap;
	Target.CloudTint = CloudTint;
	Target.CloudTypes = CloudTypes;
}

void EnvLook::Mix(const CEnvDescriptor& A, const CEnvDescriptor& B, float Weight)
{
	EnvLook Early, Late;
	Early.Read(A);
	Late.Read(B);
	Lerp(Early, Late, Weight);
	FarPlane = std::min(FarPlane, psViewDistance);
	FogDistance = std::min(FogDistance, psViewDistance);
}

void EnvLook::Lerp(const EnvLook& A, const EnvLook& B, float Weight)
{
	const float Rest = 1.0f - Weight;
	SkyColor.lerp(A.SkyColor, B.SkyColor, Weight);
	FogColor.lerp(A.FogColor, B.FogColor, Weight);
	Ambient.lerp(A.Ambient, B.Ambient, Weight);
	SunColor.lerp(A.SunColor, B.SunColor, Weight);
	HemiColor.lerp(A.HemiColor, B.HemiColor, Weight);
	CloudsColor.lerp(A.CloudsColor, B.CloudsColor, Weight);
	SkyRotation = Rest * A.SkyRotation + Weight * B.SkyRotation;
	FarPlane = Rest * A.FarPlane + Weight * B.FarPlane;
	FogDensity = Rest * A.FogDensity + Weight * B.FogDensity;
	FogDistance = Rest * A.FogDistance + Weight * B.FogDistance;
	RainDensity = Rest * A.RainDensity + Weight * B.RainDensity;
	WindVelocity = Rest * A.WindVelocity + Weight * B.WindVelocity;
	WindDirection = Rest * A.WindDirection + Weight * B.WindDirection;
	SunShafts = Rest * A.SunShafts + Weight * B.SunShafts;
	CloudCover = Rest * A.CloudCover + Weight * B.CloudCover;
	CloudDensity = Rest * A.CloudDensity + Weight * B.CloudDensity;
	CloudBase = Rest * A.CloudBase + Weight * B.CloudBase;
	CloudThickness = Rest * A.CloudThickness + Weight * B.CloudThickness;
	CloudSpeed = Rest * A.CloudSpeed + Weight * B.CloudSpeed;
	CloudShadow = Rest * A.CloudShadow + Weight * B.CloudShadow;
	SkyHaze = Rest * A.SkyHaze + Weight * B.SkyHaze;
	CloudSun = Rest * A.CloudSun + Weight * B.CloudSun;
	CloudScattering = Rest * A.CloudScattering + Weight * B.CloudScattering;
	CloudAmbient = Rest * A.CloudAmbient + Weight * B.CloudAmbient;
	CloudHaze = Rest * A.CloudHaze + Weight * B.CloudHaze;
	CloudWisps = Rest * A.CloudWisps + Weight * B.CloudWisps;
	SkyCubemap = Rest * A.SkyCubemap + Weight * B.SkyCubemap;
	CloudTint.lerp(A.CloudTint, B.CloudTint, Weight);
	CloudTypes.lerp(A.CloudTypes, B.CloudTypes, Weight);
}
