#ifndef EnvironmentH
#define EnvironmentH

// refs
class ENGINE_API	IRender_Visual;
class XRCORE_API	CInifile;
class ENGINE_API 	CEnvironment;

// refs - effects
class ENGINE_API	CEnvironment;
class ENGINE_API	CLensFlare;
class ENGINE_API	CEffect_Rain;
class ENGINE_API	CEffect_Thunderbolt;

class ENGINE_API	CPerlinNoise1D;

struct SThunderboltDesc;
struct SThunderboltCollection;
class CLensFlareDescriptor;

#define DAY_LENGTH		86400.f

#include "../Include/xrRender/FactoryPtr.h"
#include "../Include/xrRender/EnvironmentRender.h"

// t-defs
class ENGINE_API	CEnvModifier
{
public:
	Fvector3			position;
	float				radius;
	float				power;

	float				far_plane;
	Fvector3			fog_color;
	float				fog_density;
	Fvector3			ambient;
	Fvector3			sky_color;		
	Fvector3			hemi_color;
	Flags16				use_flags;

	u8					shape_type;
	Fobb				obb;

	void				load		(IReader* fs, u32 version);
	float				sum			(CEnvModifier&	_another, Fvector3& view);
};

class ENGINE_API	CEnvAmbient
{
public:
	struct SEffect{
		u32 			life_time;
		ref_sound		sound;		
		shared_str		particles;
		Fvector			offset;
		float			wind_gust_factor;
		float			wind_blast_in_time;
		float			wind_blast_out_time;
		float			wind_blast_strength;
		Fvector			wind_blast_direction;

			~SEffect				() = default;
	};

	using EffectVec = xr_vector<SEffect*>;
	using EffectVecIt = EffectVec::iterator;

	struct SSndChannel
	{
		shared_str				m_load_section;
		Fvector2				m_sound_dist;
		Ivector4				m_sound_period;

		typedef xr_vector<ref_sound>	sounds_type;

		void					load					(CInifile& config, const char* sect, const char* sectionToReadFrom = nullptr);
		ref_sound&				get_rnd_sound			()	{return sounds()[Random.randI((u32)sounds().size())];}
		u32						get_rnd_sound_time		()	{return (m_sound_period.z < m_sound_period.w) ? Random.randI(m_sound_period.z,m_sound_period.w) : 0;}
		u32						get_rnd_sound_first_time()	{return (m_sound_period.x < m_sound_period.y) ? Random.randI(m_sound_period.x,m_sound_period.y) : 0;}
		float					get_rnd_sound_dist		()	{return (m_sound_dist.x < m_sound_dist.y) ? Random.randF(m_sound_dist.x, m_sound_dist.y) : 0;}
			~SSndChannel			() = default;
		inline  sounds_type& sounds()  {return m_sounds;}

	protected:
		xr_vector<ref_sound>	m_sounds;
	};

	using SSndChannelVec = xr_vector<SSndChannel*>;
	using SSndChannelVecIt = SSndChannelVec::iterator;

protected:
	shared_str				m_load_section;

	EffectVec				m_effects;
	Ivector2				m_effect_period;

	SSndChannelVec			m_sound_channels;
	shared_str              m_ambients_config_filename;

public:
	IC const shared_str&	name				()	{return m_load_section;}
	IC const shared_str&	get_ambients_config_filename ()	{return m_ambients_config_filename;}

		void	load		(
								CInifile& ambients_config,
								CInifile& sound_channels_config,
								CInifile& effects_config,
								const shared_str& section
							);
	IC SEffect*				get_rnd_effect		()	{return effects().empty()?0:effects()[Random.randI((u32)effects().size())];}
	IC u32					get_rnd_effect_time ()	{return Random.randI(m_effect_period.x, m_effect_period.y);}

		SEffect*		create_effect			(CInifile& config, const char* id);
		SSndChannel*	create_sound_channel	(CInifile& config, const char* id, const char* sectionToReadFrom = nullptr);
						~CEnvAmbient			();
							void			destroy					();
	inline  EffectVec&			effects			() { return m_effects; }
	inline  SSndChannelVec&	get_snd_channels() { return m_sound_channels; }
};

// What lights the level in a section of the weather: the sun and the moon are one light
enum class EnvLuminary : u8
{
	Unset, // the sun; in a weather effect what its cycle has
	Sun,
	Moon
};

class ENGINE_API	CEnvDescriptor
{
public:
	bool				old_style;

	float				exec_time;
	float				exec_time_loaded;

	shared_str			sky_texture_name	;
	shared_str			sky_texture_env_name;
	shared_str			clouds_texture_name	;

	/*
	ref_texture			sky_texture		;
	ref_texture			sky_texture_env	;
	ref_texture			clouds_texture	;
	*/
	FactoryPtr<IEnvDescriptorRender>	m_pDescriptor;

	Fvector4			clouds_color	;
	Fvector3			sky_color		;
	float				sky_rotation	;

	float				far_plane;

	Fvector3			fog_color;
	float				fog_density;
	float				fog_distance;

	float				rain_density;
	shared_str			rain_type;
	Fvector3			rain_color;

	float				rain_angle;
	float				rain_length;
	float				rain_width;
	float				rain_speed_min;
	float				rain_speed_max;
	float				rain_angle_rotation;

	float				bolt_period;
	float				bolt_duration;

    float				wind_velocity;
    float				wind_direction;
    float				wind_intensity; // multiplies the level's wind whatever its source; 1 when the section has none
    float				wind_debris; // multiplies the leaves and the dust the wind carries; 1 when the section has none
	static constexpr float MaxWindEffectScale = 2.0f;
	float WindGusts = 1.0f;
	float WindTreeSway = 1.0f;
	float WindLeaves = 1.0f;
	float WindDust = 1.0f;
	float WindDustOpacity = 1.0f;
    
	Fvector3			ambient		;
	Fvector4			hemi_color	;	// w = R2 correction
	Fvector3			sun_color	;
	Fvector3			sun_dir		;
	float				m_fSunShaftsIntensity;
	float				m_fWaterIntensity;
	float				m_fAmbientScale;

	float				trees_amplitude;
	float				trees_speed;
	float				trees_rotation;
	Fvector3			trees_wave;

	// The volumetric clouds of r_clouds 1: the share of the sky they cover, times what they take of the light, the height
	// of their base over the world's zero and their thickness in metres, how fast the wind carries them in m/s, how much
	// of their shadow is laid and the tint of their light
	float CloudCover = 0.45f;
	// How that cover is shared by the types of clouds: stratus, stratocumulus, cumulus, storm. 1 in all
	Fvector4 CloudTypes = { 0.0f, 0.0f, 1.0f, 0.0f };
	float CloudDensity = 1.0f;
	float CloudBase = 700.0f;
	float CloudThickness = 1200.0f;
	float CloudSpeed = 10.0f;
	float CloudShadow = 1.0f;
	Fvector3 CloudTint = { 1.0f, 1.0f, 1.0f };
	// Times the light on them of the sun that comes to the eye by one turn, by many, and of the sky and the ground
	float CloudSun = 1.0f;
	float CloudScattering = 1.0f;
	float CloudAmbient = 1.0f;
	// How much thicker than it is the air between them and the eye is made, for the distance to show
	static constexpr float CloudHazeDefault = 0.35f;
	float CloudHaze = CloudHazeDefault;
	// How much of what lies behind them the high clouds cover where they are thickest
	static constexpr float CloudWispsDefault = 0.5f;
	float CloudWisps = CloudWispsDefault;
	// Times the aerosol of the procedural sky
	float SkyHaze = 1.0f;
	// How much of the section's own cubemap is mixed into the procedural sky
	float SkyCubemap = 0.0f;

	// Which light the section has and where it stands, degrees: over the horizon, under it below 0, and round the world
	// from +Z (0) to +X (90). What is not set goes by the hour
	EnvLuminary Luminary = EnvLuminary::Unset;
	std::optional<float> SunHeight;
	std::optional<float> MoonHeight;
	std::optional<float> MoonAzimuth;

//	int					lens_flare_id;
//	int					tb_id;
	shared_str			lens_flare_id;
	shared_str			tb_id;
    
	CEnvAmbient*		env_ambient;


						CEnvDescriptor	(shared_str const& identifier);

	void				load			(CEnvironment& environment, CInifile& config, const char* section = nullptr);
	void				copy			(const CEnvDescriptor& src)
	{
		float tm0		= exec_time;
		float tm1		= exec_time_loaded; 
		*this			= src;
		exec_time		= tm0;
		exec_time_loaded= tm1;
	}

	void				on_device_create	();
	void				on_device_destroy	();

	shared_str			m_identifier;
};

class ENGINE_API		CEnvDescriptorMixer: public CEnvDescriptor{
public:
	/*
	STextureList		sky_r_textures;		
	STextureList		sky_r_textures_env;	
	STextureList		clouds_r_textures;	
	*/
	FactoryPtr<IEnvDescriptorMixerRender>	m_pDescriptorMixer;
	float				weight;				

	float				fog_near;		
	float				fog_far;		
	// The way to the sun as the sky shows it: under the horizon at night, where sun_dir, which the shadows are cast
	// by, is held above it. A flash of lightning leaves it alone
	Fvector3			SkySun = { 0.0f, 1.0f, 0.0f };
	// sun_color before a flash of lightning is added to it
	Fvector3			SkySunColor = { 0.0f, 0.0f, 0.0f };
	// The same without the fade by the horizon, which is there for the shadows: the sun's disc and the clouds, which the
	// sun lights longer than the ground, go out by the air instead. The moon's is SkySunColor
	Fvector3			HighSunColor = { 0.0f, 0.0f, 0.0f };
	// sun_dir and sky_color before a flash turns the one to its bolt and brightens the other
	Fvector3			SteadySunDir = { 0.0f, -1.0f, 0.0f };
	Fvector3			SteadySkyColor = { 0.0f, 0.0f, 0.0f };
	// sun_dir and sun_color are the moon's
	bool IsMoon = false;
	// The way to the moon as it is seen: under the horizon too, where sun_dir is held above it
	Fvector3			MoonWay = { 0.0f, 1.0f, 0.0f };
public:
						CEnvDescriptorMixer	(shared_str const& identifier);
	 void lerp			(CEnvironment* parent, CEnvDescriptor& A, CEnvDescriptor& B, float f, CEnvModifier& M, float m_power);
	void				clear				();
	void				destroy				();
};

struct ENGINE_API EnvLook
{
	Fvector3 SkyColor, FogColor, Ambient, SunColor;
	Fvector4 HemiColor, CloudsColor;
	float SkyRotation, FarPlane, FogDensity, FogDistance, RainDensity, WindVelocity, WindDirection, SunShafts;
	float CloudCover, CloudDensity, CloudBase, CloudThickness, CloudSpeed, CloudShadow, SkyHaze;
	float CloudSun, CloudScattering, CloudAmbient, CloudHaze, CloudWisps, SkyCubemap;
	Fvector3 CloudTint;
	Fvector4 CloudTypes;

	void Read(const CEnvDescriptor& Source);
	void Write(CEnvDescriptor& Target) const;
	void Mix(const CEnvDescriptor& A, const CEnvDescriptor& B, float Weight);
	void Lerp(const EnvLook& A, const EnvLook& B, float Weight);
};

// The light of the frame as the renderer made it out of the weather, for the weather's editor: linear, 1 is a white surface
// that faces the noon sun of clear weather. docs/engine/light-units.md
struct EnvLightLevels
{
	// Of the sun or the moon: on the ground in the open, over the clouds, and the share they let through on the whole
	float Sun = 0.0f;
	float SunOver = 0.0f;
	float SunThrough = 1.0f;
	// The mean of the sky with its clouds, what it lights a white level surface in the open by, and the far fog
	float Sky = 0.0f;
	float Ambient = 0.0f;
	float Fog = 0.0f;
	float Cloudiness = 0.0f;
	// How much of it is by the one unit, the rest as the weather has it
	float Share = 0.0f;
};

enum EnvOverrideBit : u32
{
	EnvSunDir = 1,
	EnvSunColor = 2,
	EnvSunBrightness = 4,
	EnvSunShafts = 8,
	EnvAmbient = 16,
	EnvHemi = 32,
	EnvFogColor = 64,
	EnvFogDensity = 128,
	EnvFogDistance = 256,
	EnvFarPlane = 512,
	EnvRain = 1024,
	EnvWindVelocity = 2048,
	EnvWindDirection = 4096,
	EnvSkyRotation = 8192
};

struct ENGINE_API EnvOverride
{
	shared_str Cycle;
	float Time = -1.0f;
	float Weight = 0.0f;
	u32 Mask = 0;
	float Amount[14] = {};
	u32 Frame = u32(-8);
	EnvLook Look = {};
	float SunHeading = 0.0f, SunHeight = 0.7f, SunBrightness = 1.0f;
};

class ENGINE_API	CEnvironment
{
	friend class dxEnvironmentRender;
	struct str_pred {
		IC bool operator()(const shared_str& x, const shared_str& y) const
		{	return xr_strcmp(x,y)<0;	}
	};
public:
	using EnvAmbVec = xr_vector<CEnvAmbient*>;
	using EnvAmbVecIt = EnvAmbVec::iterator;

	using EnvVec = xr_vector<CEnvDescriptor*>;
	using EnvIt = EnvVec::iterator;

	using EnvsMap = xr_map<shared_str, EnvVec, str_pred>;
	using EnvsMapIt = EnvsMap::iterator;

private:
	// clouds
	FvectorVec				CloudsVerts;
	U16Vec					CloudsIndices;
private:
	float					NormalizeTime	(float tm);
	float					TimeDiff		(float prev, float cur);
	float					TimeWeight		(float val, float min_t, float max_t);
	void					SelectEnvs		(EnvVec* envs, CEnvDescriptor*& e0, CEnvDescriptor*& e1, float tm);
	void					SelectEnv		(EnvVec* envs, CEnvDescriptor*& e, float tm);

	void					calculate_dynamic_sun_dir(float Time);
	// Where the sky has the sun, radians
	struct SkyPlace
	{
		float Heading = 0.0f;
		float Height = 0.0f;
	};

	std::optional<SkyPlace>	PlaceLuminary(float Time, float Weight, bool IsDynamic);
	void					UpdateSkySun(float Time, bool IsDynamic, const std::optional<SkyPlace>& Placed);
	void					HoldOverride(CEnvDescriptor* E0, CEnvDescriptor* E1);
	void					ApplyOverride();
public:
	void SetEnvDesc(const char* weather_section, CEnvDescriptor*& e);
	// The section that says what lights the level in this one: itself, or in a weather effect that has no word on it the
	// cycle's
	const CEnvDescriptor& LitBy(const CEnvDescriptor& Section) const;
	bool IsMoonOf(const CEnvDescriptor& Section) const { return LitBy(Section).Luminary == EnvLuminary::Moon; }

	static bool sort_env_pred	(const CEnvDescriptor* x, const CEnvDescriptor* y)
	{	return x->exec_time < y->exec_time;	}
	static bool sort_env_etl_pred	(const CEnvDescriptor* x, const CEnvDescriptor* y)
	{	return x->exec_time_loaded < y->exec_time_loaded;	}
protected:
	CPerlinNoise1D*			PerlinNoise1D;

	float					fGameTime;
public:
	FactoryPtr<IEnvironmentRender>	m_pRender;
	bool					bNeed_re_create_env;

	float					wind_strength_factor;	
	float					wind_gust_factor;
	float					wetness_factor = 0.f;

	// wind blast params
	float					wind_blast_strength;
	Fvector					wind_blast_direction;
	Fquaternion				wind_blast_start_time;
	Fquaternion				wind_blast_stop_time;
	float					wind_blast_strength_start_value;
	float					wind_blast_strength_stop_value;
	Fquaternion				wind_blast_current;
	// Environments
	CEnvDescriptorMixer*	CurrentEnv;
	CEnvDescriptor*			Current[2];
	CEnvDescriptor*			Shown[2] = { nullptr, nullptr };
	CEnvDescriptor*			Held[2] = { nullptr, nullptr };
	EnvOverride				Override;
	EnvLightLevels			Levels;
	bool					IsOverridden() const;

	bool					bWFX;
	float					wfx_time;
	CEnvDescriptor*			WFX_end_desc[2];
    
    EnvVec*					CurrentWeather;
    shared_str				CurrentWeatherName;
	shared_str				CurrentCycleName;

	EnvsMap					WeatherCycles;
	EnvsMap					WeatherFXs;
	xr_list<CEnvModifier>	Modifiers;
	EnvAmbVec				Ambients;

	CEffect_Rain*			eff_Rain;
	CLensFlare*				eff_LensFlare;
	CEffect_Thunderbolt*	eff_Thunderbolt;

	float					fTimeFactor;

    void					SelectEnvs			(float gt);

	void					UpdateAmbient		();
	CEnvAmbient*			AppendEnvAmb		(const shared_str& sect, CInifile * pIni = nullptr);

	void					Invalidate			();
public:
							CEnvironment		();

		~CEnvironment		();

	 void	load			();
     void	unload			();

	void					mods_load			();
	void					mods_unload			();

	CEnvModifier*			new_modifier		();
	void					remove_modifier		(CEnvModifier *ptr);

	void					OnFrame				();
	void					lerp				(float& current_weight);

	void					RenderSky			();
	void					RenderClouds		();
	void					RenderFlares		();
	void					RenderLast			();

	bool					SetWeatherFX		(shared_str name);
	bool					StartWeatherFXFromTime	(shared_str name, float time);
	bool					IsWFXPlaying		(){return bWFX;}
	void					StopWFX				();

	void					SetWeather			(shared_str name, bool forced=false);
    shared_str				GetWeather			()					{ return CurrentWeatherName;}
	void					ChangeGameTime		(float game_time);
	void					SetGameTime			(float game_time, float time_factor);

	void					OnDeviceCreate		();
	void					OnDeviceDestroy		();

	// editor-related
public:
	float					ed_from_time		;
	float					ed_to_time			;
public:
    void					ED_Reload			();

    float GetGameTime()
    {
        return fGameTime;
    }
    void GetGameTime(u32& hours, u32& minutes, u32& seconds) const
    {
        SplitTime(fGameTime, hours, minutes, seconds);
    }

    void SplitTime(float time, u32& hours, u32& minutes, u32& seconds) const;

	bool					m_paused;

	CInifile*				m_ambients_config;
	CInifile*				m_sound_channels_config;
	CInifile*				m_effects_config;
	CInifile*				m_suns_config;
	CInifile*				m_thunderbolt_collections_config;
	CInifile*				m_thunderbolts_config;

	xr_vector<shared_str>	m_ambients_sections;
	xr_vector<shared_str>	m_flares_sections;
	xr_vector<shared_str>	m_thunderbolts_sections;

protected:
		CEnvDescriptor* create_descriptor	(shared_str const& identifier, CInifile* config, const char* section = nullptr);
		void load_weathers					();
		void load_weather_effects			();
		void create_mixer					();
							void destroy_mixer					();

							void load_level_specific_ambients   ();

public:
		// Creates the environment mixer without loading weathers. The editors render without
		// a weather (unlit view), but the renderer constants still read the mixer.
		void EnsureMixer							() { if (!CurrentEnv) create_mixer(); }

		SThunderboltDesc* thunderbolt_description		(CInifile& config, shared_str const& section);
		SThunderboltCollection* thunderbolt_collection	(CInifile* pIni, CInifile* thunderbolts, const char* section);
		SThunderboltCollection* thunderbolt_collection	(xr_vector<SThunderboltCollection*>& collection,  shared_str const& id);
		CLensFlareDescriptor*	add_flare				(xr_vector<CLensFlareDescriptor*>& collection, shared_str const& id, CInifile * pIni);

public:
	Fvector2					p_var_alt;
	float						p_var_long;
	float						p_min_dist;
	float						p_tilt;
	float						p_second_prop;
	float						p_sky_color;
	float						p_sun_color;
	float						p_fog_color;

	int							max_desired_items;

	float						source_offset;
	float						max_distance;
	float						sink_offset;
	float						drop_angle;
	float						drop_max_angle;
	float						drop_max_wind_vel;

	int							max_particles;
	int							particles_cache;
	float						particles_time;

	float						source_rain_radius_render;
	float						add_const_dist_coefficient;
	float						add_const_dist_coefficient_render;

	int							multiplier_clouds_color;
};

ENGINE_API extern Flags32	psEnvFlags;
// r_distance_quality: the farthest the view and the fog reach, in metres
ENGINE_API extern float		psViewDistance;

#endif //EnvironmentH