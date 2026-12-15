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
ENGINE_API	float			psVisDistance	= 1.f;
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
	
	max_desired_items = READ_IF_EXISTS(config, r_u32, "rain", "max_desired_items", 2500);
	source_offset = READ_IF_EXISTS(config, r_float, "rain", "source_offset", 40.0f);
	max_distance = source_offset * 1.25f;
	sink_offset = -(max_distance - source_offset);

	drop_angle = READ_IF_EXISTS(config, r_float, "rain", "drop_angle", 3.0f);
	drop_max_angle = deg2rad(READ_IF_EXISTS(config, r_float, "rain", "drop_max_angle", 10.0f));
	drop_max_wind_vel = READ_IF_EXISTS(config, r_float, "rain", "drop_max_wind_vel", 20.0f);

	max_particles = READ_IF_EXISTS(config, r_u32, "rain", "max_particles", 1000);
	particles_cache = READ_IF_EXISTS(config, r_u32, "rain", "particles_cache", 400);
	particles_time = READ_IF_EXISTS(config, r_float, "rain", "particles_time", 0.3f);

	source_rain_radius_render = READ_IF_EXISTS(config, r_float, "rain", "source_rain_radius_render", 12.5f);
	add_const_dist_coefficient = READ_IF_EXISTS(config, r_u32, "rain", "add_const_dist_coefficient", 30);
	add_const_dist_coefficient_render = READ_IF_EXISTS(config, r_u32, "rain", "add_const_dist_coefficient_render", 40);

	multiplier_clouds_color = READ_IF_EXISTS(config, r_u32, "clouds_params", "multiplier", 1);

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
	WeatherEffectSun[0] = WeatherEffectSun[1] = nullptr;
	bWFX					= false;
	Current[0]				= 0;
	Current[1]				= 0;
	if (eff_LensFlare)		
		eff_LensFlare->Invalidate();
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

bool CEnvironment::RestoreWeatherCycle(shared_str Cycle, shared_str PastCycle, shared_str PastSection,
	shared_str NextCycle, shared_str NextSection)
{
	if (!Cycle.size() || !PastCycle.size() || !PastSection.size() || !NextCycle.size() || !NextSection.size() ||
		!WeatherCycles.contains(Cycle))
	{
		return false;
	}

	const auto FindKeyframe = [this](const shared_str& CycleName, const shared_str& Section) -> CEnvDescriptor*
	{
		const auto Weather = WeatherCycles.find(CycleName);
		if (Weather == WeatherCycles.end())
		{
			return nullptr;
		}

		const auto& Keyframes = Weather->second;
		const auto Keyframe = std::find_if(Keyframes.begin(), Keyframes.end(), [&Section](const CEnvDescriptor* Descriptor)
		{
			return Descriptor->m_identifier == Section;
		});
		return Keyframe != Keyframes.end() ? *Keyframe : nullptr;
	};

	auto* Past = FindKeyframe(PastCycle, PastSection);
	auto* Next = FindKeyframe(NextCycle, NextSection);
	if (!Past || !Next)
	{
		return false;
	}

	Invalidate();
	SetWeather(Cycle);
	Current[0] = Past;
	Current[1] = Next;
	Past->on_device_create();
	Next->on_device_create();
	return true;
}

bool CEnvironment::SetWeatherFX(shared_str name)
{
	return StartWeatherEffect(name, -1.f);
}

bool CEnvironment::StartWeatherFXFromTime(shared_str name, float time)
{
	return StartWeatherEffect(name, time);
}

bool CEnvironment::StartWeatherEffect(shared_str Name, float Remaining)
{
	if (bWFX || !Name.size() || !CurrentWeather || !Current[0] || !Current[1])
	{
		return false;
	}

	const auto Effect = WeatherFXs.find(Name);
	if (Effect == WeatherFXs.end() || Effect->second.size() < 4)
	{
		Msg("! Invalid weather effect: %s", Name.c_str());
		return false;
	}

	auto& Frames = Effect->second;
	std::sort(Frames.begin(), Frames.end(), sort_env_etl_pred);
	auto* From = Frames[0];
	auto* To = Frames[1];
	auto* Last = Frames[Frames.size() - 2];
	auto* Return = Frames.back();
	const float Transition = WFX_TRANS_TIME * fTimeFactor;
	const float Duration = 2.f * Transition + Last->exec_time_loaded;
	wfx_time = Remaining < 0.f ? Duration : clampr(Remaining, 0.f, Duration);
	const float Begin = NormalizeTime(fGameTime - (Duration - wfx_time));
	const float Start = Begin + Transition;

	// Restore the original timeline before choosing the entry and return skies.
	CEnvDescriptor* Background[2] = { Current[0], Current[1] };
	if (wfx_time < Duration)
	{
		SelectEnvs(CurrentWeather, Background[0], Background[1], Begin);
	}

	// Keep the original key times, including a transition between two cycles.
	WeatherEffectSun[0] = Background[0];
	WeatherEffectSun[1] = Background[1];

	// Two sky textures can be blended at once. Fade out the weaker one first,
	// then blend the dominant sky into the first authored effect frame.
	const float Weight = TimeWeight(Begin, Background[0]->exec_time, Background[1]->exec_time);
	const int Dominant = Weight >= 0.5f ? 1 : 0;
	const float DominantWeight = Dominant ? Weight : 1.f - Weight;
	const float Fade = Transition * (1.f - DominantWeight);
	From->copy(*Background[1 - Dominant]);
	To->copy(*Background[Dominant]);
	From->exec_time = NormalizeTime(Begin - Transition * DominantWeight);
	To->exec_time = NormalizeTime(Begin + Fade);

	for (auto Frame = Frames.begin() + 2; Frame != Frames.end() - 1; ++Frame)
	{
		(*Frame)->exec_time = NormalizeTime(Start + (*Frame)->exec_time_loaded);
	}

	SelectEnv(CurrentWeather, WFX_end_desc[0], Last->exec_time);
	SelectEnv(CurrentWeather, WFX_end_desc[1], NormalizeTime(WFX_end_desc[0]->exec_time + 0.5f));
	Return->copy(*WFX_end_desc[0]);
	Return->exec_time = NormalizeTime(Last->exec_time + Transition);

	// Unrotated effects inherit the sky orientation. Spread any correction
	// over the whole effect instead of turning the sky during the short fades.
	WeatherEffectStartAngle = Background[0]->sky_rotation * (1.f - Weight) + Background[1]->sky_rotation * Weight;
	const bool InheritAngle = std::all_of(Frames.begin() + 2, Frames.end() - 1, [](const CEnvDescriptor* Frame)
	{
		return fis_zero(Frame->sky_rotation);
	});
	WeatherEffectAngleDuration = InheritAngle ? Duration : 0.f;

	std::sort(Frames.begin(), Frames.end(), sort_env_pred);
	CurrentWeather = &Frames;
	CurrentWeatherName = Effect->first;
	bWFX = true;
	SelectEnvs(fGameTime);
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

	// A time step can cross midnight or skip a short transition key.
	if (bWFX)
	{
		CEnvDescriptor* Past;
		CEnvDescriptor* Next;
		SelectEnvs(CurrentWeather, Past, Next, gt);
		if (Current[0] != Past || Current[1] != Next)
		{
			for (auto* Frame : Current)
			{
				if (Frame && Frame != Past && Frame != Next)
				{
					Frame->on_device_destroy();
				}
			}
			Current[0] = Past;
			Current[1] = Next;
			Past->on_device_create();
			Next->on_device_create();
		}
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

	// final lerp
	CurrentEnv->lerp		(this,*Current[0],*Current[1],current_weight,EM,mpower);
	if (bWFX && WeatherEffectAngleDuration > 0.f)
	{
		const float Progress = clampr(1.f - wfx_time / WeatherEffectAngleDuration, 0.f, 1.f);
		CurrentEnv->sky_rotation = angle_lerp(angle_normalize(WeatherEffectStartAngle), angle_normalize(WFX_end_desc[0]->sky_rotation), Progress);
	}
	else if (bWFX && Current[1]->exec_time_loaded >= 0.f)
	{
		// Keep authored rotation keys, taking the shortest arc across north.
		CurrentEnv->sky_rotation = angle_lerp(angle_normalize(Current[0]->sky_rotation), angle_normalize(Current[1]->sky_rotation), current_weight);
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

	UpdateSunDirection();

	VERIFY2(CurrentEnv->sun_dir.y < 0, "Invalid sun direction settings in lerp");

	PerlinNoise1D->SetFrequency		(wind_gust_factor*MAX_NOISE_FREQ);
	wind_strength_factor			= clampr(PerlinNoise1D->GetContinious(Device.fTimeGlobal)+0.5f,0.f,1.f); 

    shared_str l_id						=	(current_weight<0.5f)?Current[0]->lens_flare_id:Current[1]->lens_flare_id;
	eff_LensFlare->OnFrame				(l_id);
	shared_str t_id						=	(current_weight<0.5f)?Current[0]->tb_id:Current[1]->tb_id;
    eff_Thunderbolt->OnFrame			(t_id,CurrentEnv->bolt_period,CurrentEnv->bolt_duration);
	eff_Rain->OnFrame					();

	// ******************** Environment params (setting)
	m_pRender->OnFrame(*this);
}

void CEnvironment::UpdateSunDirection()
{
	// Keep the effect lighting while sampling the sun along its normal path.
	auto* Past = bWFX ? WeatherEffectSun[0] : Current[0];
	auto* Next = bWFX ? WeatherEffectSun[1] : Current[1];
	if (!Past || !Next)
	{
		return;
	}

	static const bool ReadSunConfig = EngineExternal()[EEngineExternalEnvironment::ReadSunConfig];
	if (!ReadSunConfig && !::Render->is_sun_static() && !Past->old_style)
	{
		calculate_dynamic_sun_dir();
		return;
	}

	// StopWFX can return the sky to a future key. Follow the underlying
	// cycle until the regular sky keys bracket game time again.
	if (TimeDiff(Past->exec_time, fGameTime) > TimeDiff(Past->exec_time, Next->exec_time))
	{
		auto Cycle = WeatherCycles.find(CurrentCycleName);
		if (Cycle == WeatherCycles.end() || Cycle->second.empty())
		{
			return;
		}
		SelectEnvs(&Cycle->second, Past, Next, fGameTime);
		if (bWFX)
		{
			WeatherEffectSun[0] = Past;
			WeatherEffectSun[1] = Next;
		}
	}
	else if (!bWFX)
	{
		return;
	}

	const float Weight = TimeWeight(fGameTime, Past->exec_time, Next->exec_time);
	CurrentEnv->sun_dir.lerp(Past->sun_dir, Next->sun_dir, Weight).normalize();
}

void CEnvironment::calculate_dynamic_sun_dir()
{
	float g = (360.0f/365.25f)*(180.0f + fGameTime/DAY_LENGTH);

	g = deg2rad(g);

	//	Declination
	float D = 0.396372f-22.91327f* std::cos(g)+4.02543f* std::sin(g)-0.387205f* std::cos(2*g)+
		0.051967f* std::sin(2*g)-0.154527f* std::cos(3*g) + 0.084798f* std::sin(3*g);

	//	Now calculate the time correction for solar angle:
	float TC = 0.004297f+0.107029f* std::cos(g)-1.837877f* std::sin(g)-0.837378f* std::cos(2*g)-
		2.340475f* std::sin(2*g);

	//	IN degrees
	float Longitude = -30.4f;

	float SHA = (fGameTime/(DAY_LENGTH/24)-12)*15 + Longitude + TC;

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

	const Fvector2 minAngle = Fvector2().set(deg2rad(1.0f), deg2rad(3.0f));

	if (SEA<minAngle.x) SEA = minAngle.x;

	float fSunBlend = (SEA-minAngle.x)/(minAngle.y-minAngle.x);
	clamp (  fSunBlend, 0.0f, 1.0f);

	SEA = -SEA;

	if (SHA<0)
		AZ = 2*PI-AZ;

	R_ASSERT					( _valid(AZ) );
	R_ASSERT					( _valid(SEA) );
	CurrentEnv->sun_dir.setHP	(AZ,SEA);
	R_ASSERT					( _valid(CurrentEnv->sun_dir) );

	CurrentEnv->sun_color.mul	(fSunBlend);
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
