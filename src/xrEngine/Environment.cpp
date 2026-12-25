#include "stdafx.h"


#include "Render.h"

#include "Environment.h"
#include "xr_efflensflare.h"
#include "Rain.h"
#include "thunderbolt.h"
#include "xrHemisphere.h"
#include "perlin.h"

#include "xr_input.h"
#include "IGame_Level.h"

#include "../xrCore/xrCore.h"

#include "../Include/xrRender/EnvironmentRender.h"
#include "../Include/xrRender/LensFlareRender.h"
#include "../Include/xrRender/RainRender.h"
#include "../Include/xrRender/ThunderboltRender.h"

//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////
ENGINE_API	float			psViewDistance	= 500.f;
static const float			MAX_NOISE_FREQ	= 0.03f;

// real WEATHER->WFX transition time
#define WFX_TRANS_TIME		5.f

const float MAX_DIST_FACTOR = 0.95f;

//////////////////////////////////////////////////////////////////////////
// environment
CEnvironment::CEnvironment	() :
	CurrentEnv				(0),
	m_ambients_config		(0)
{
	bNeed_re_create_env = false;
	bWFX					= false;
	Current[0]				= 0;
	Current[1]				= 0;
    CurrentWeather			= 0;
    CurrentWeatherName		= 0;
	eff_Rain				= 0;
    eff_LensFlare 			= 0;
    eff_Thunderbolt			= 0;
	OnDeviceCreate			();
	ed_from_time			= 0.f;
	ed_to_time				= DAY_LENGTH;

	m_paused				= false;

	fGameTime				= 0.f;
    fTimeFactor				= 12.f;

	wind_strength_factor	= 0.f;
	wind_gust_factor		= 0.f;

	wind_blast_strength	= 0.f;
	wind_blast_direction.set(1.f,0.f,0.f);

	wind_blast_strength_start_value	= 0.f;
	wind_blast_strength_stop_value	= 0.f;

	// fill clouds hemi verts & faces 
	const Fvector* verts;
	CloudsVerts.resize		(xrHemisphereVertices(2,verts));
	CopyMemory				(&CloudsVerts.front(),verts,CloudsVerts.size()*sizeof(Fvector));
	const u16* indices;
	CloudsIndices.resize	(xrHemisphereIndices(2,indices));
	CopyMemory				(&CloudsIndices.front(),indices,CloudsIndices.size()*sizeof(u16));

	// perlin noise
	PerlinNoise1D			= new CPerlinNoise1D(Random.randI(0,0xFFFF));
	PerlinNoise1D->SetOctaves(2);
	PerlinNoise1D->SetAmplitude(0.66666f);

	m_ambients_config = nullptr;
	m_sound_channels_config = nullptr;
	m_effects_config = nullptr;
	m_suns_config = nullptr;
	m_thunderbolt_collections_config = nullptr;
	m_thunderbolts_config = nullptr;

    string_path filePath;
    FS.update_path(filePath, _game_config_, "environment\\environment.ltx");
    const bool environmentFolderExist = FS.exist(_game_config_, "environment\\");

    CInifile* config = pSettings;
    const char* section = "thunderbolt_common";

    if (environmentFolderExist)
    {
        config = new CInifile(FS.update_path(filePath, _game_config_, "environment\\environment.ltx"),
            true, true, false);
        section = "environment";
    }
    else
    {
        R_ASSERT4(config->section_exist(section),
            "Path (which is [Argument 1]) doesn't exist and section (which is [Argument 2]) is missing. "
            "Please, use either COP or SOC weather config", filePath, section);
    }

    // params
    if (!config->try_read(p_var_alt, section, "altitude"))
    {
        p_var_alt.x = config->r_float(section, "altitude");
        p_var_alt.y = p_var_alt.x;
    }
    p_var_alt.x = deg2rad(p_var_alt.x);
    p_var_alt.y = deg2rad(p_var_alt.y);
    p_var_long = deg2rad(config->r_float(section, "delta_longitude"));
    p_min_dist = std::min(MAX_DIST_FACTOR, config->r_float(section, "min_dist_factor"));
    p_tilt = deg2rad(config->r_float(section, "tilt"));
    p_second_prop = config->r_float(section, "second_propability");
    clamp(p_second_prop, 0.f, 1.f);
    p_sky_color = config->r_float(section, "sky_color");
    p_sun_color = config->r_float(section, "sun_color");
    p_fog_color = config->r_float(section, "fog_color");
	
	max_desired_items = config->read_if_exists<u32>("rain", "max_desired_items", 2500);
	source_offset = config->read_if_exists<float>("rain", "source_offset", 40.0f);
	max_distance = source_offset * 1.25f;
	sink_offset = -(max_distance - source_offset);

	drop_angle = config->read_if_exists<float>("rain", "drop_angle", 3.0f);
	drop_max_angle = deg2rad(config->read_if_exists<float>("rain", "drop_max_angle", 10.0f));
	drop_max_wind_vel = config->read_if_exists<float>("rain", "drop_max_wind_vel", 20.0f);

	max_particles = config->read_if_exists<u32>("rain", "max_particles", 1000);
	particles_cache = config->read_if_exists<u32>("rain", "particles_cache", 400);
	particles_time = config->read_if_exists<float>("rain", "particles_time", 0.3f);

	source_rain_radius_render = config->read_if_exists<float>("rain", "source_rain_radius_render", 12.5f);
	add_const_dist_coefficient = config->read_if_exists<u32>("rain", "add_const_dist_coefficient", 30);
	add_const_dist_coefficient_render = config->read_if_exists<u32>("rain", "add_const_dist_coefficient_render", 40);

	multiplier_clouds_color = config->read_if_exists<u32>("clouds_params", "multiplier", 1);

    if (environmentFolderExist)
	{
		xr_delete(config);
	}
	else
	{
		for (auto sect : pSettings->sections())
		{
			if (!pSettings->line_exist(sect.Name, "effects"))
			{
				continue;
			}
			m_ambients_sections.push_back(sect.Name);
		}
		m_flares_sections.push_back("");
		for (auto sect : pSettings->sections())
		{
			if (!pSettings->line_exist(sect.Name, "flare_shader"))
			{
				continue;
			}
			m_flares_sections.push_back(sect.Name);
		}
		m_thunderbolts_sections.push_back("");
		for (auto sect : pSettings->sections())
		{
			xr_string NameStr = sect.Name.c_str();
			if (!NameStr.StartWith("thunderbolt_collection"))
			{
				continue;
			}
			m_thunderbolts_sections.push_back(sect.Name);
		}
		return;
	}
    m_ambients_config =
        new CInifile(FS.update_path(filePath, _game_config_, "environment\\ambients.ltx"), true, true, false);
  
	for (auto sect : m_ambients_config->sections())
	{
		m_ambients_sections.push_back(sect.Name);
	}

	m_sound_channels_config =
        new CInifile(FS.update_path(filePath, _game_config_, "environment\\sound_channels.ltx"), true, true, false);
    m_effects_config =
        new CInifile(FS.update_path(filePath, _game_config_, "environment\\effects.ltx"), true, true, false);
    m_suns_config =
        new CInifile(FS.update_path(filePath, _game_config_, "environment\\suns.ltx"), true, true, false);

	m_flares_sections.push_back("");
	for (auto sect : m_suns_config->sections())
	{
		m_flares_sections.push_back(sect.Name);
	}

	m_thunderbolt_collections_config = new CInifile(
        FS.update_path(filePath, _game_config_, "environment\\thunderbolt_collections.ltx"), true, true, false);

	m_thunderbolts_sections.push_back("");
	for (auto sect : m_thunderbolt_collections_config->sections())
	{
		m_thunderbolts_sections.push_back(sect.Name);
	}

    m_thunderbolts_config =
        new CInifile(FS.update_path(filePath, _game_config_, "environment\\thunderbolts.ltx"), true, true, false);
}

CEnvironment::~CEnvironment	()
{
	xr_delete				(PerlinNoise1D);
	OnDeviceDestroy			();

	CInifile::Destroy		(m_ambients_config);
	m_ambients_config		= 0;

	CInifile::Destroy		(m_sound_channels_config);
	m_sound_channels_config	= 0;

	CInifile::Destroy		(m_effects_config);
	m_effects_config		= 0;

	CInifile::Destroy		(m_suns_config);
	m_suns_config			= 0;

	CInifile::Destroy		(m_thunderbolt_collections_config);
	m_thunderbolt_collections_config	= 0;

	CInifile::Destroy		(m_thunderbolts_config);
	m_thunderbolts_config	= 0;

	destroy_mixer			();
}

void CEnvironment::Invalidate()
{
	bWFX					= false;
	Current[0]				= 0;
	Current[1]				= 0;
	if (eff_LensFlare)		
		eff_LensFlare->Invalidate();
	if (eff_Rain)
		eff_Rain->InvalidateState();
}

float CEnvironment::TimeDiff(float prev, float cur)
{
	if (prev>cur)	return	(DAY_LENGTH-prev)+cur;
	else			return	cur-prev;
}

float CEnvironment::TimeWeight(float val, float min_t, float max_t)
{
	float weight	= 0.f;
	float length	= TimeDiff(min_t,max_t);
	if (!fis_zero(length,EPS)){
		if (min_t>max_t){
			if ((val>=min_t)||(val<=max_t))	weight = TimeDiff(min_t,val)/length;
		}else{
			if ((val>=min_t)&&(val<=max_t))	weight = TimeDiff(min_t,val)/length;
		}
		clamp		(weight,0.f,1.f);
	}
	return			weight;
}

void CEnvironment::ChangeGameTime(float game_time) 
{
	fGameTime = NormalizeTime(fGameTime + game_time);
}

void CEnvironment::SetGameTime(float game_time, float time_factor)
{
    if (m_paused && g_pGameLevel != nullptr)
    {
        g_pGameLevel->SetEnvironmentGameTimeFactor(iFloor(fGameTime * 1000.f), fTimeFactor);
        return;
    }

	if (bWFX)
		wfx_time -= TimeDiff(fGameTime, game_time);

	fGameTime = game_time;
	fTimeFactor = time_factor;
}

void CEnvironment::SplitTime(float time, u32& hours, u32& minutes, u32& seconds) const
{
    u32 current_time_u32 = iFloor(time);
    current_time_u32 = current_time_u32 % (24 * 60 * 60);

    hours = current_time_u32 / (60 * 60);
    current_time_u32 %= (60 * 60);

    minutes = current_time_u32 / 60;
    seconds = current_time_u32 % 60;
}

float CEnvironment::NormalizeTime(float tm)
{
	if (tm<0.f)				return tm+DAY_LENGTH;
	else if (tm>DAY_LENGTH)	return tm-DAY_LENGTH;
	else					return tm;
}

void CEnvironment::SetWeather(shared_str name, bool forced)
{
	if (name.size())	
	{
        EnvsMapIt it		= WeatherCycles.find(name);
		if (it == WeatherCycles.end())
		{
			Msg("! Invalid weather name: %s", name.c_str());
			return;
		}
        R_ASSERT3			(it!=WeatherCycles.end(),"Invalid weather name.",*name);
		CurrentCycleName	= it->first;
		if (forced)			
		{
			Invalidate();			
		}
		if (!bWFX)
		{
			CurrentWeather		= &it->second;
			CurrentWeatherName	= it->first;
		}
		if (forced)			
		{
			SelectEnvs(fGameTime);	
		}
    }
	else
	{
		FATAL				("! Empty weather name");
    }
}

bool CEnvironment::SetWeatherFX(shared_str name)
{
	if (bWFX)				return false;
	if (name.size()){
		EnvsMapIt it		= WeatherFXs.find(name);
		R_ASSERT3			(it!=WeatherFXs.end(),"Invalid weather effect name.",*name);
		EnvVec* PrevWeather = CurrentWeather; VERIFY(PrevWeather);
		CurrentWeather		= &it->second;
		CurrentWeatherName	= it->first;

		float rewind_tm		= WFX_TRANS_TIME*fTimeFactor;
		float start_tm		= fGameTime+rewind_tm;
		float current_length;
		float current_weight;
		if (Current[0]->exec_time > Current[1]->exec_time){
			float x			= fGameTime>Current[0]->exec_time?fGameTime-Current[0]->exec_time:(DAY_LENGTH-Current[0]->exec_time)+fGameTime;
			current_length	= (DAY_LENGTH-Current[0]->exec_time)+Current[1]->exec_time;
			current_weight	= x/current_length; 
		}else{
			current_length	= Current[1]->exec_time-Current[0]->exec_time;
			current_weight	= (fGameTime-Current[0]->exec_time)/current_length; 
		}
		clamp				(current_weight,0.f,1.f);

		std::sort			(CurrentWeather->begin(),CurrentWeather->end(),sort_env_etl_pred);
		CEnvDescriptor* C0	= CurrentWeather->at(0);
		CEnvDescriptor* C1	= CurrentWeather->at(1);
		CEnvDescriptor* CE	= CurrentWeather->at(CurrentWeather->size()-2);
		CEnvDescriptor* CT	= CurrentWeather->at(CurrentWeather->size()-1);
		C0->copy			(*Current[0]);	C0->exec_time = NormalizeTime(fGameTime-((rewind_tm/(Current[1]->exec_time-fGameTime))*current_length-rewind_tm));
		C1->copy			(*Current[1]);	C1->exec_time = NormalizeTime(start_tm);
		for (EnvIt t_it=CurrentWeather->begin()+2; t_it!=CurrentWeather->end()-1; t_it++)
			(*t_it)->exec_time= NormalizeTime(start_tm+(*t_it)->exec_time_loaded);
		SelectEnv			(PrevWeather,WFX_end_desc[0],CE->exec_time);
		SelectEnv			(PrevWeather,WFX_end_desc[1],WFX_end_desc[0]->exec_time+0.5f);
		CT->copy			(*WFX_end_desc[0]);CT->exec_time = NormalizeTime(CE->exec_time+rewind_tm);
		wfx_time			= TimeDiff(fGameTime,CT->exec_time);
		bWFX				= true;

		// sort wfx envs
		std::sort			(CurrentWeather->begin(),CurrentWeather->end(),sort_env_pred);

		Current[0]			= C0;
		Current[1]			= C1;
	}
	else
	{
		FATAL				("! Empty weather effect name");
	}
	return true;
}

bool CEnvironment::StartWeatherFXFromTime(shared_str name, float time) {
	if (!SetWeatherFX(name)) {
		return false;
	}

	for (EnvIt it=CurrentWeather->begin(); it!=CurrentWeather->end(); it++) {
		(*it)->exec_time = NormalizeTime((*it)->exec_time - wfx_time + time);
	}

	wfx_time = time;
	return true;
}

void CEnvironment::StopWFX	()
{
	VERIFY					(CurrentCycleName.size());
	bWFX					= false;
	SetWeather				(CurrentCycleName,false);

	Current[0]->on_device_destroy();
	Current[1]->on_device_destroy();

	Current[0]				= WFX_end_desc[0];
	Current[1]				= WFX_end_desc[1];

	Current[0]->on_device_create();
	Current[1]->on_device_create();
}

void CEnvironment::SetEnvDesc(const char* weather_section, CEnvDescriptor*& e)
{
	for (const auto& [key, descriptors] : WeatherCycles) {
		for (CEnvDescriptor* descriptor : descriptors) {
			if (descriptor->m_identifier == weather_section) {
				e = descriptor;
				return;
			}
		}
	}

	Msg("!Could not set env descriptor from section %s", weather_section);
}

IC bool lb_env_pred(const CEnvDescriptor* x, float val)
{	return x->exec_time < val;	}

void CEnvironment::SelectEnv(EnvVec* envs, CEnvDescriptor*& e, float gt)
{
	EnvIt env		= std::lower_bound(envs->begin(),envs->end(),gt,lb_env_pred);
	if (env==envs->end()){
		e			= envs->front();
	}else{
		e			= *env;
	}
}

void CEnvironment::SelectEnvs(EnvVec* envs, CEnvDescriptor*& e0, CEnvDescriptor*& e1, float gt)
{
	EnvIt env		= std::lower_bound(envs->begin(),envs->end(),gt,lb_env_pred);
	if (env==envs->end()){
		e0			= *(envs->end()-1);
		e1			= envs->front();
	}else{
		e1			= *env;
		if (env==envs->begin())	e0 = *(envs->end()-1);
		else					e0 = *(env-1);
	}
}

void CEnvironment::SelectEnvs(float gt)
{
	if(!CurrentWeather)
	{
		return;
	}

	VERIFY				(CurrentWeather);
    if ((Current[0]==Current[1])&&(Current[0]==0)){
		VERIFY			(!bWFX);
		// first or forced start
		SelectEnvs		(CurrentWeather,Current[0],Current[1],gt);
		Current[0]->on_device_create();
		Current[1]->on_device_create();
    }else{
		bool bSelect	= false;
		if (Current[0]->exec_time>Current[1]->exec_time){
			// terminator
			bSelect		= (gt>Current[1]->exec_time)&&(gt<Current[0]->exec_time);
		}else{
			bSelect		= (gt>Current[1]->exec_time);
		}
		if (bSelect){
			Current[0]->on_device_destroy();
			Current[0]	= Current[1];
			SelectEnv	(CurrentWeather,Current[1],gt);
			Current[1]->on_device_create();
		}
    }
}

void CEnvironment::lerp		(float& current_weight)
{
	if (bWFX&&(wfx_time<=0.f)) StopWFX();

	SelectEnvs				(fGameTime);
	if (Device.IsEditorMode() && (!Current[0] || !Current[1]))
	{
		return;
	}

    VERIFY					(Current[0]&&Current[1]);

	current_weight			= TimeWeight(fGameTime,Current[0]->exec_time,Current[1]->exec_time);
	// modifiers
	CEnvModifier			EM;
	EM.far_plane			= 0;
	EM.fog_color.set		( 0,0,0 );
	EM.fog_density			= 0;
	EM.ambient.set			( 0,0,0 );
	EM.sky_color.set		( 0,0,0 );
	EM.hemi_color.set		( 0,0,0 );
	EM.use_flags.zero		();

	Fvector	view			= Device.vCameraPosition;
	float	mpower			= 0;
	for (xr_list<CEnvModifier>::iterator mit=Modifiers.begin(); mit!=Modifiers.end(); mit++)
		mpower				+= EM.sum(*mit,view);

	Shown[0]				= Current[0];
	Shown[1]				= Current[1];
	CEnvDescriptor*			Over[2] = { nullptr, nullptr };
	float					OverWeight = current_weight;
	if (IsOverridden() && Override.Weight > 0.f && (Override.Cycle.size() || Override.Time >= 0.f))
	{
		EnvsMapIt			Found = Override.Cycle.size() ? WeatherCycles.find(Override.Cycle) : WeatherCycles.end();
		EnvVec*				Cycle = Found != WeatherCycles.end() && !Found->second.empty() ? &Found->second : CurrentWeather;
		const float			Time = Override.Time >= 0.f ? Override.Time : fGameTime;
		if (Cycle && !Cycle->empty())
		{
			SelectEnvs		(Cycle, Over[0], Over[1], Time);
			OverWeight		= TimeWeight(Time, Over[0]->exec_time, Over[1]->exec_time);
		}
	}
	const bool				IsSwitched = Over[0] && Over[1] && Override.Weight >= 0.5f;
	const float				GameWeight = current_weight;
	HoldOverride			(IsSwitched ? Over[0] : nullptr, IsSwitched ? Over[1] : nullptr);
	if (IsSwitched)
	{
		Shown[0]			= Over[0];
		Shown[1]			= Over[1];
		current_weight		= OverWeight;
	}

	// final lerp
	CurrentEnv->lerp		(this,*Shown[0],*Shown[1],current_weight,EM,mpower);

	if (Over[0] && Over[1])
	{
		EnvLook				Game, Scene, Mixed;
		Game.Read			(*CurrentEnv);
		Scene				= Game;
		if (IsSwitched)
		{
			Game.Mix		(*Current[0], *Current[1], GameWeight);
		}
		else
		{
			Scene.Mix		(*Over[0], *Over[1], OverWeight);
		}
		Mixed.Lerp			(Game, Scene, Override.Weight);
		Mixed.Write			(*CurrentEnv);
	}
}

void CEnvironment::OnFrame()
{
	PROF_EVENT("CEnvironment::OnFrame");
	if (g_pGameLevel == nullptr && Device.IsEditorMode())
	{
		SetGameTime(fGameTime + Device.fTimeDelta * fTimeFactor, fTimeFactor);
		if (fsimilar(ed_to_time, DAY_LENGTH) && fsimilar(ed_from_time, 0.f)) 
		{
			if (fGameTime > DAY_LENGTH)	
				fGameTime -= DAY_LENGTH;
		}
		else 
		{
			if (fGameTime > ed_to_time || fGameTime < ed_from_time)
			{
				fGameTime = ed_from_time;
				Current[0] = Current[1] = 0;
			}
		}
	}

	if (!CurrentEnv)
		return;

//	if (pInput->iGetAsyncKeyState(DIK_O))		SetWeatherFX("surge_day"); 
	float					current_weight;
	lerp					(current_weight);

	// Igor. Dynamic sun position. 
	const static bool isReadSunConfig = EngineExternal()[EEngineExternalEnvironment::ReadSunConfig];
	const bool IsSunDynamic = !isReadSunConfig && !::Render->is_sun_static() && !CurrentEnv->old_style;
	const float SunTime = IsOverridden() && Override.Time >= 0.f && Override.Weight >= 0.5f ? Override.Time : fGameTime;
	CurrentEnv->HighSunColor = CurrentEnv->sun_color;
	const std::optional<SkyPlace> Placed = PlaceLuminary(SunTime, current_weight, IsSunDynamic);
	if (!Placed && IsSunDynamic)
		calculate_dynamic_sun_dir(SunTime);

	if (IsOverridden())
		ApplyOverride();

	UpdateSkySun(SunTime, IsSunDynamic, Placed);

	VERIFY2(CurrentEnv->sun_dir.y < 0, "Invalid sun direction settings in lerp");

	PerlinNoise1D->SetFrequency		(wind_gust_factor*MAX_NOISE_FREQ);
	wind_strength_factor			= clampr(PerlinNoise1D->GetContinious(Device.fTimeGlobal)+0.5f,0.f,1.f); 

    shared_str l_id						=	(current_weight<0.5f)?Shown[0]->lens_flare_id:Shown[1]->lens_flare_id;
	eff_LensFlare->OnFrame				(l_id);
	shared_str t_id						=	(current_weight<0.5f)?Shown[0]->tb_id:Shown[1]->tb_id;
    eff_Thunderbolt->OnFrame			(t_id,CurrentEnv->bolt_period,CurrentEnv->bolt_duration);
	eff_Rain->OnFrame					();

	// ******************** Environment params (setting)
	m_pRender->OnFrame(*this);
}

// Where the sun stands at a time of the day: its azimuth and how high above the horizon, under it at night (radians).
// The moon is full: it stands where the sun does half a day later, halfway between a summer's and a winter's way
static void SolarPosition(float Time, float& Azimuth, float& Elevation, bool IsMoon = false)
{
	if (IsMoon)
	{
		Time = std::fmod(Time + 0.5f * DAY_LENGTH, DAY_LENGTH);
	}

	float g = (360.0f/365.25f)*(180.0f + Time/DAY_LENGTH);

	g = deg2rad(g);

	//	Declination
	float D = 0.396372f-22.91327f* std::cos(g)+4.02543f* std::sin(g)-0.387205f* std::cos(2*g)+
		0.051967f* std::sin(2*g)-0.154527f* std::cos(3*g) + 0.084798f* std::sin(3*g);

	if (IsMoon)
	{
		D = 0.0f;
	}

	//	Now calculate the time correction for solar angle:
	float TC = 0.004297f+0.107029f* std::cos(g)-1.837877f* std::sin(g)-0.837378f* std::cos(2*g)-
		2.340475f* std::sin(2*g);

	//	IN degrees
	float Longitude = -30.4f;

	float SHA = (Time/(DAY_LENGTH/24)-12)*15 + Longitude + TC;

	//	Need this to correctly determine SHA sign
	if (SHA>180) SHA -= 360;
	if (SHA<-180) SHA += 360;

	//	IN degrees
	float const Latitude = 50.27f;
	float const LatitudeR = deg2rad(Latitude);

	//	Now we can calculate the Sun Zenith Angle (SZA):
	float cosSZA = std::sin(LatitudeR)
		* std::sin(deg2rad(D)) + std::cos(LatitudeR)*
		std::cos(deg2rad(D)) * std::cos(deg2rad(SHA));

	clamp( cosSZA, -1.0f, 1.0f);

	float SZA = acosf(cosSZA);
	float SEA = PI/2-SZA;

	//	To finish we will calculate the Azimuth Angle (AZ):
	float cosAZ = 0.f;
	float const sin_SZA = std::sin(SZA);
	float const cos_Latitude = std::cos(LatitudeR);
	float const sin_SZA_X_cos_Latitude = sin_SZA*cos_Latitude;
	if (!fis_zero(sin_SZA_X_cos_Latitude))
		cosAZ	= (std::sin(deg2rad(D))- std::sin(LatitudeR)* std::cos(SZA))/sin_SZA_X_cos_Latitude;

	clamp( cosAZ, -1.0f, 1.0f);
	float AZ = acosf(cosAZ);

	if (SHA<0)
		AZ = 2*PI-AZ;

	Azimuth = AZ;
	Elevation = SEA;
}

void CEnvironment::calculate_dynamic_sun_dir(float Time)
{
	float AZ = 0.f;
	float SEA = 0.f;
	SolarPosition(Time, AZ, SEA);

	const Fvector2 minAngle = Fvector2().set(deg2rad(1.0f), deg2rad(3.0f));

	if (SEA<minAngle.x) SEA = minAngle.x;

	float fSunBlend = (SEA-minAngle.x)/(minAngle.y-minAngle.x);
	clamp (  fSunBlend, 0.0f, 1.0f);

	SEA = -SEA;

	R_ASSERT					( _valid(AZ) );
	R_ASSERT					( _valid(SEA) );
	CurrentEnv->sun_dir.setHP	(AZ,SEA);
	R_ASSERT					( _valid(CurrentEnv->sun_dir) );

	CurrentEnv->sun_color.mul	(fSunBlend);
}

const CEnvDescriptor& CEnvironment::LitBy(const CEnvDescriptor& Section) const
{
	return Section.Luminary == EnvLuminary::Unset && bWFX && WFX_end_desc[0] ? *WFX_end_desc[0] : Section;
}

// Places the light where a section between which the weather is has the moon or a height of its own for the sun; else
// returns none and leaves all as it was. Halfway between a section of the sun and one of the moon the one is drawn for the
// other, each in its own place, so the light never sweeps over the sky. Nothing else hangs on whose turn it is: how bright
// the light is, how high either stands and how dark the sky is are the sections' own. Under the horizon there is no light
std::optional<CEnvironment::SkyPlace> CEnvironment::PlaceLuminary(float Time, float Weight, bool IsDynamic)
{
	CurrentEnv->IsMoon = false;

	if (!Shown[0] || !Shown[1])
	{
		return std::nullopt;
	}

	const CEnvDescriptor* const Sections[2] = { &LitBy(*Shown[0]), &LitBy(*Shown[1]) };
	const bool IsMoon[2] = { IsMoonOf(*Shown[0]), IsMoonOf(*Shown[1]) };

	if (!IsMoon[0] && !IsMoon[1] && !Sections[0]->SunHeight && !Sections[1]->SunHeight)
	{
		return std::nullopt;
	}

	SkyPlace SunByHour;
	SkyPlace MoonByHour;
	SolarPosition(Time, SunByHour.Heading, SunByHour.Height);
	SolarPosition(Time, MoonByHour.Heading, MoonByHour.Height, true);
	SkyPlace Lights[2];
	SkyPlace Suns[2];

	for (u32 Index = 0; Index < 2; ++Index)
	{
		const CEnvDescriptor& Section = *Sections[Index];
		SkyPlace Own;
		Section.sun_dir.getHP(Own.Heading, Own.Height);
		Own.Height = -Own.Height;
		SkyPlace& Light = Lights[Index];
		SkyPlace& Sun = Suns[Index];
		Sun.Heading = IsDynamic || IsMoon[Index] ? SunByHour.Heading : Own.Heading;
		Sun.Height = IsDynamic || IsMoon[Index] ? SunByHour.Height : std::min(SunByHour.Height, Own.Height);

		if (IsMoon[Index])
		{
			Light = IsDynamic ? MoonByHour : Own;
			Light.Height = Section.MoonHeight ? deg2rad(*Section.MoonHeight) : Light.Height;
			// The light goes the other way than the moon is seen
			Light.Heading = Section.MoonAzimuth ? PI - deg2rad(*Section.MoonAzimuth) : Light.Heading;
		}
		else
		{
			Light = IsDynamic ? SunByHour : Own;
			Light.Height = Section.SunHeight ? deg2rad(*Section.SunHeight) : Light.Height;
		}

		Sun.Height = Section.SunHeight ? deg2rad(*Section.SunHeight) : Sun.Height;
	}

	const auto Between = [](const SkyPlace& From, const SkyPlace& To, float Way)
	{
		// The shorter way round
		const float Turn = std::remainder(To.Heading - From.Heading, PI_MUL_2);
		return SkyPlace{ From.Heading + Turn * Way, From.Height + (To.Height - From.Height) * Way };
	};

	const u32 Lit = Weight < 0.5f ? 0 : 1;
	CurrentEnv->IsMoon = IsMoon[Lit];
	const SkyPlace Light = IsMoon[0] == IsMoon[1] ? Between(Lights[0], Lights[1], Weight) : Lights[Lit];
	const SkyPlace Sun = Between(Suns[0], Suns[1], Weight);

	// The sun's as calculate_dynamic_sun_dir has it. The moon's, and that of a weather that places its sun itself, goes out
	// as it sets
	const bool IsHeld = IsDynamic && !CurrentEnv->IsMoon;
	const float Lowest = deg2rad(IsHeld ? 1.0f : 0.0f);
	const float Whole = deg2rad(IsHeld ? 3.0f : 1.0f);
	CurrentEnv->sun_color.mul(clampr((Light.Height - Lowest) / (Whole - Lowest), 0.0f, 1.0f));

	if (CurrentEnv->IsMoon)
	{
		CurrentEnv->HighSunColor = CurrentEnv->sun_color;
		CurrentEnv->MoonWay.setHP(Light.Heading, -Light.Height).invert();
	}

	CurrentEnv->sun_dir.setHP(Light.Heading, -std::max(Light.Height, deg2rad(1.0f)));
	R_ASSERT(_valid(CurrentEnv->sun_dir));
	return Sun;
}

// The sky's sun stands over sun_dir's side of the world. A weather that places its sun itself keeps it a few degrees up
// all night: there the hour takes it down, and by day it stands no higher than the weather has it. Placed: where
// PlaceLuminary has put it
void CEnvironment::UpdateSkySun(float Time, bool IsDynamic, const std::optional<SkyPlace>& Placed)
{
	float Azimuth = 0.f;
	float Height = 0.f;
	SolarPosition(Time, Azimuth, Height);

	float Heading = 0.f;
	float Pitch = 0.f;
	CurrentEnv->sun_dir.getHP(Heading, Pitch);

	if (Placed)
	{
		Heading = CurrentEnv->IsMoon ? Placed->Heading : Heading;
		Height = Placed->Height;
	}
	else if (!IsDynamic)
	{
		Height = std::min(Height, -Pitch);
	}

	// Of the moon a scene turns the light alone
	if (IsOverridden() && (Override.Mask & EnvSunDir) && !CurrentEnv->IsMoon)
	{
		Height += (Override.SunHeight - Height) * clampr(Override.Amount[0], 0.f, 1.f);
	}

	if (IsOverridden() && (Override.Mask & EnvSunDir) && CurrentEnv->IsMoon)
	{
		CurrentEnv->MoonWay.invert(CurrentEnv->sun_dir);
	}

	CurrentEnv->SkySun.setHP(Heading, -Height).invert();
	CurrentEnv->SkySunColor = CurrentEnv->sun_color;
	CurrentEnv->SteadySunDir = CurrentEnv->sun_dir;
	CurrentEnv->SteadySkyColor = CurrentEnv->sky_color;
}

void CEnvironment::create_mixer ()
{
	VERIFY					(!CurrentEnv);
	CurrentEnv				= new CEnvDescriptorMixer("00:00:00");
}

void CEnvironment::destroy_mixer()
{
	xr_delete				(CurrentEnv);
}

SThunderboltDesc* CEnvironment::thunderbolt_description			(CInifile& config, shared_str const& section)
{
	SThunderboltDesc*		result = new SThunderboltDesc();
	result->load			(config, section);
	return					(result);
}

SThunderboltCollection* CEnvironment::thunderbolt_collection	(CInifile* pIni, CInifile* thunderbolts, const char* section)
{
	SThunderboltCollection*	result = new SThunderboltCollection();
	result->load			(pIni, thunderbolts, section);
	return					(result);
}

SThunderboltCollection* CEnvironment::thunderbolt_collection(xr_vector<SThunderboltCollection*>& collection, shared_str const& id)
{
	typedef xr_vector<SThunderboltCollection*> Container;
	Container::iterator i = collection.begin();
	Container::iterator e = collection.end();
	for (; i != e; ++i)
	{
		if ((*i)->section == id)
		{
			return (*i);
		}
	}

	NODEFAULT;

	return (0);
}

CLensFlareDescriptor* CEnvironment::add_flare					(xr_vector<CLensFlareDescriptor*>& collection, shared_str const& id, CInifile * pIni)
{
	typedef xr_vector<CLensFlareDescriptor*>	Flares;

	Flares::const_iterator	i = collection.begin();
	Flares::const_iterator	e = collection.end();
	for ( ; i != e; ++i) {
		if ((*i)->section == id)
			return			(*i);
	}

	CLensFlareDescriptor*	result = new CLensFlareDescriptor();
	result->load			(pIni, id.c_str());
	collection.push_back	(result);	
	return					(result);
}

bool CEnvironment::IsOverridden() const
{
	return Device.dwFrame - Override.Frame <= 1 && (Override.Weight > 0.f || Override.Mask);
}

void CEnvironment::HoldOverride(CEnvDescriptor* E0, CEnvDescriptor* E1)
{
	CEnvDescriptor* const Wanted[2] = { E0, E1 };
	for (u32 Index = 0; Index < 2; ++Index)
	{
		CEnvDescriptor* Old = Held[Index];
		if (Old && Old != Wanted[0] && Old != Wanted[1] && Old != Current[0] && Old != Current[1])
		{
			Old->on_device_destroy();
		}
	}
	for (u32 Index = 0; Index < 2; ++Index)
	{
		Held[Index] = Wanted[Index];
		if (Wanted[Index] && Wanted[Index] != Current[0] && Wanted[Index] != Current[1])
		{
			Wanted[Index]->on_device_create();
		}
	}
}
void CEnvironment::ApplyOverride()
{
	const EnvOverride& Scene = Override;
	CEnvDescriptorMixer& Env = *CurrentEnv;
	float Of[14];
	for (u32 Bit = 0; Bit < 14; ++Bit)
	{
		Of[Bit] = (Scene.Mask >> Bit) & 1 ? clampr(Scene.Amount[Bit], 0.f, 1.f) : 0.f;
	}
	if (Of[0] > 0.f)
	{
		Fvector Aim;
		Aim.setHP(Scene.SunHeading, -Scene.SunHeight);
		Env.sun_dir.lerp(Env.sun_dir, Aim, Of[0]);
		Env.sun_dir.y = std::min(Env.sun_dir.y, -0.02f);
		Env.sun_dir.normalize();
	}

	for (Fvector3* const Colour : { &Env.sun_color, &Env.HighSunColor })
	{
		Colour->lerp(*Colour, Scene.Look.SunColor, Of[1]);
		Colour->mul(1.f + (Scene.SunBrightness - 1.f) * Of[2]);
	}

	Env.m_fSunShaftsIntensity += (Scene.Look.SunShafts - Env.m_fSunShaftsIntensity) * Of[3];
	Env.ambient.lerp(Env.ambient, Scene.Look.Ambient, Of[4]);
	const float Correction = Env.hemi_color.w;
	Env.hemi_color.lerp(Env.hemi_color, Scene.Look.HemiColor, Of[5]);
	Env.hemi_color.w = Correction;
	Env.fog_color.lerp(Env.fog_color, Scene.Look.FogColor, Of[6]);
	Env.fog_density += (Scene.Look.FogDensity - Env.fog_density) * Of[7];
	Env.fog_distance += (Scene.Look.FogDistance - Env.fog_distance) * Of[8];
	if (Of[7] > 0.f || Of[8] > 0.f)
	{
		Env.fog_near = (1.0f - Env.fog_density) * 0.85f * Env.fog_distance;
		Env.fog_far = 0.99f * Env.fog_distance;
	}
	Env.far_plane += (Scene.Look.FarPlane - Env.far_plane) * Of[9];
	Env.rain_density += (Scene.Look.RainDensity - Env.rain_density) * Of[10];
	Env.wind_velocity += (Scene.Look.WindVelocity - Env.wind_velocity) * Of[11];
	Env.wind_direction += (Scene.Look.WindDirection - Env.wind_direction) * Of[12];
	Env.sky_rotation += (Scene.Look.SkyRotation - Env.sky_rotation) * Of[13];
}
