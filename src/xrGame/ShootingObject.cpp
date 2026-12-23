//////////////////////////////////////////////////////////////////////
// ShootingObject.cpp:  интерфейс для семейства стреляющих объектов 
//						(оружие и осколочные гранаты) 	
//////////////////////////////////////////////////////////////////////

#include "StdAfx.h"

#include "ShootingObject.h"
#include "WeaponAmmo.h"

#include "Actor.h"
#include "Spectator.h"
#include "game_cl_base.h"
#include "Level.h"
#include "Level_Bullet_Manager.h"
#include "game_cl_single.h"
#include "ParticlesObject.h"
#include "ShellManager.h"

#define HIT_POWER_EPSILON 0.05f
#define WALLMARK_SIZE 0.04f

CShootingObject::CShootingObject()
{
	fShotTimeCounter							= 0;
 	fOneShotTime						= 0;
	//fHitPower						= 0.0f;
	fvHitPower.set					(0.0f,0.0f,0.0f,0.0f);
	fvHitPowerCritical.set			(0.0f,0.0f,0.0f,0.0f);
	m_fStartBulletSpeed				= 1000.f;

	m_fPredBulletTime				= 0.0f;
	m_bUseAimBullet					= false;
	m_fTimeToAim					= 0.0f;
	
	bWorking						= false;

	light_render = nullptr;
}

CShootingObject::~CShootingObject()
{
	destroy_particles();
}

void CShootingObject::destroy_particles()
{
	for (auto& Particle : ShellParticles)
	{
		Particle->Destroy();
	}

	ShellParticles.clear();

	for (auto& Particle : smoke_particles)
	{
		Particle->Destroy();
	}

	smoke_particles.clear();

	for (auto& Particle : flame_particles)
	{
		Particle->Destroy();
	}

	flame_particles.clear();
}

ICF void LoadParticleStr(const char* section, const char* line, shared_str& str)
{
	if (pSettings->line_exist(section, line))
	{
		if (const char* pname = pSettings->r_string(section, line))
			str = pname;
	}
}

void CShootingObject::Load(const char* section)
{
	if(pSettings->line_exist(section,"light_disabled"))
		m_bLightShotEnabled = !pSettings->r_bool(section,"light_disabled");
	else
		m_bLightShotEnabled = true;

	//время затрачиваемое на выстрел
	fOneShotTimeSaved = pSettings->r_float(section,"rpm");
	VERIFY2(fOneShotTimeSaved >0.f, make_string<const char*>("Section [%s], line rpm = %f", section, fOneShotTimeSaved));
	fOneShotTime = 60.f / fOneShotTimeSaved;

	LoadFireParams(section);
	LoadLights(section, "");

	LoadParticleStr(section, "shell_particles", m_sShellParticles);
	LoadParticleStr(section, "smoke_particles", m_sSmokeParticles);
	LoadParticleStr(section, "flame_particles", m_sFlameParticles);
	LoadParticleStr(section, "silencer_smoke_particles", m_sSmokeSilencerParticles);
	LoadParticleStr(section, "silencer_flame_particles", m_sFlameSilencerParticles);
	LoadParticleStr(section, "grenade_flame_particles", m_sFlameGlauncherParticles);
	LoadParticleStr(section, "grenade_smoke_particles", m_sSmokeGlauncherParticles);

	vLoadedShellPoint = pSettings->line_exist(section, "shell_point") ? pSettings->r_fvector3(section, "shell_point") : zero_vel;

	m_air_resistance_factor	= READ_IF_EXISTS(pSettings,r_float,section,"air_resistance_factor",1.f);

	light_render = ::Render->light_create();
	if (::Render->get_generation() == IRender_interface::GENERATION_R2)
		light_render->set_shadow(true);
	else 
		light_render->set_shadow(false);
}

void CShootingObject::DestroyEffects()
{
	light_render.destroy();
}

void CShootingObject::LoadFireParams( const char* section )
{
	string32	buffer;
	shared_str	s_sHitPower;
	shared_str	s_sHitPowerCritical;

	//базовая дисперсия оружия
	fireDispersionBase	= deg2rad( pSettings->r_float(section,"fire_dispersion_base"	) );

	//сила выстрела и его мощьность
	s_sHitPower			= pSettings->r_string_wb(section, "hit_power" );//читаем строку силы хита пули оружия
	s_sHitPowerCritical	= READ_IF_EXISTS(pSettings, r_string_wb, section, "hit_power_critical", "0.0, 0.0, 0.0, 0.0");
	fvHitPower[egdMaster]			= (float)atof(_GetItem(*s_sHitPower,0,buffer));//первый параметр - это хит для уровня игры мастер
	fvHitPowerCritical[egdMaster]	= (float)atof(_GetItem(*s_sHitPowerCritical,0,buffer));//первый параметр - это хит для уровня игры мастер

	fvHitPower[egdNovice] = fvHitPower[egdStalker] = fvHitPower[egdVeteran] = fvHitPower[egdMaster];//изначально параметры для других уровней сложности такие же
	fvHitPowerCritical[egdNovice] = fvHitPowerCritical[egdStalker] = fvHitPowerCritical[egdVeteran] = fvHitPowerCritical[egdMaster];//изначально параметры для других уровней сложности такие же

	int num_game_diff_param=_GetItemCount(*s_sHitPower);//узнаём колличество параметров для хитов
	if (num_game_diff_param>1)//если задан второй параметр хита
	{
		fvHitPower[egdVeteran]	= (float)atof(_GetItem(*s_sHitPower,1,buffer));//то вычитываем его для уровня ветерана
	}
	if (num_game_diff_param>2)//если задан третий параметр хита
	{
		fvHitPower[egdStalker]	= (float)atof(_GetItem(*s_sHitPower,2,buffer));//то вычитываем его для уровня сталкера
	}
	if (num_game_diff_param>3)//если задан четвёртый параметр хита
	{
		fvHitPower[egdNovice]	= (float)atof(_GetItem(*s_sHitPower,3,buffer));//то вычитываем его для уровня новичка
	}

	num_game_diff_param=_GetItemCount(*s_sHitPowerCritical);//узнаём колличество параметров
	if (num_game_diff_param>1)//если задан второй параметр хита
	{
		fvHitPowerCritical[egdVeteran]	= (float)atof(_GetItem(*s_sHitPowerCritical,1,buffer));//то вычитываем его для уровня ветерана
	}
	if (num_game_diff_param>2)//если задан третий параметр хита
	{
		fvHitPowerCritical[egdStalker]	= (float)atof(_GetItem(*s_sHitPowerCritical,2,buffer));//то вычитываем его для уровня сталкера
	}
	if (num_game_diff_param>3)//если задан четвёртый параметр хита
	{
		fvHitPowerCritical[egdNovice]	= (float)atof(_GetItem(*s_sHitPowerCritical,3,buffer));//то вычитываем его для уровня новичка
	}

	fHitImpulse			= pSettings->r_float	(section, "hit_impulse" );
	//максимальное расстояние полета пули
	fireDistance		= pSettings->r_float	(section, "fire_distance" );
	//начальная скорость пули
	m_fStartBulletSpeed = pSettings->r_float	(section, "bullet_speed" );
	m_bUseAimBullet		= pSettings->r_bool		(section, "use_aim_bullet" );
	if (m_bUseAimBullet)
	{
		m_fTimeToAim		= pSettings->r_float	(section, "time_to_aim" );
	}
}

void CShootingObject::LoadLights		(const char* section, const char* prefix)
{
	string256				full_name;
	// light
	if(m_bLightShotEnabled) 
	{
		Fvector clr			= pSettings->r_fvector3		(section, xr_strconcat(full_name, prefix, "light_color"));
		light_base_color.set(clr.x,clr.y,clr.z,1);
		light_base_range	= pSettings->r_float		(section, xr_strconcat(full_name, prefix, "light_range")		);
		light_var_color		= pSettings->r_float		(section, xr_strconcat(full_name, prefix, "light_var_color")	);
		light_var_range		= pSettings->r_float		(section, xr_strconcat(full_name, prefix, "light_var_range")	);
		light_lifetime		= pSettings->r_float		(section, xr_strconcat(full_name, prefix, "light_time")		);
		light_time			= -1.f;

		m_bLightShotEnabled = light_var_range + light_base_range <= 0.f ? false : true;
	}
}

void CShootingObject::Light_Start	()
{
	if (!m_bLightShotEnabled)
	{
		return;
	}

	if (Device.dwFrame	!= light_frame)
	{
		light_frame					= Device.dwFrame;
		light_time					= light_lifetime;
		
		light_build_color.set		(Random.randFs(light_var_color,light_base_color.r),Random.randFs(light_var_color,light_base_color.g),Random.randFs(light_var_color,light_base_color.b),1);
		light_build_range			= Random.randFs(std::min(light_var_range, light_base_range), std::max(light_var_range, light_base_range));
	}
}

void CShootingObject::Light_Render	(const Fvector& P)
{
	if (!m_bLightShotEnabled)
	{
		return;
	}


	float light_scale			= light_time/light_lifetime;
	R_ASSERT(light_render);

	light_render->set_shadow	(Device.vCameraPosition.distance_to_sqr(get_CurrentFirePoint()) <= 2500.f);
	light_render->set_position	(P);
	light_render->set_color		(light_build_color.r*light_scale,light_build_color.g*light_scale,light_build_color.b*light_scale);
	light_render->set_range		(light_build_range*light_scale);

	if(	!light_render->get_active() )
	{
		light_render->set_active	(true);
	}
}

void CShootingObject::StartShellParticle(const Fvector& parent_vel)
{
	if (m_sShellParticles == nullptr || Device.vCameraPosition.distance_to_sqr(get_CurrentShellPoint()) > 25.f)
	{
		return;
	}

	xr_shared_ptr<CParticlesObject> m_pShellParticles = Particles::Details::Create(*m_sShellParticles, true);
	m_pShellParticles->SetLiveUpdate(true);
	Fmatrix pos;
	pos.set(get_ParticlesXFORM());
	pos.c.set(get_CurrentShellPoint());

	m_pShellParticles->UpdateParent(pos, parent_vel);

	CSpectator* tmp_spectr = Level().CurrentControlEntity() ? Level().CurrentControlEntity()->cast_spectator() : nullptr;
	bool in_hud_mode = IsHudModeNow();
	if (in_hud_mode && tmp_spectr && (tmp_spectr->GetActiveCam() != CSpectator::eacFirstEye))
		in_hud_mode = false;

	m_pShellParticles->Play(in_hud_mode);
	ShellParticles.push_back(m_pShellParticles);
}

void CShootingObject::StartShellEjection(const Fvector& ParentVelocity, const shared_str& Section)
{
	StartShellEjection(ParentVelocity, Section, GetShellEjectionPoint(), m_vShellDir,
		m_fShellEjectionSpeed, m_fShellEjectionDispersionAngle);
}

void CShootingObject::StartShellEjection(const Fvector& ParentVelocity, const shared_str& Section, const Fvector& Position,
	const Fvector& Direction, float Speed, float Dispersion)
{
	Fmatrix Pose = get_ParticlesXFORM();
	Pose.c = Position;
	Fvector WorldDirection;
	Pose.transform_dir(WorldDirection, Direction);
	WorldDirection.normalize_safe();
	SpawnShell(Section, {.Pose = Pose, .LinearVelocity = ParentVelocity, .Direction = WorldDirection,
		.Speed = Speed, .Dispersion = Dispersion, .RefreshPoint = true});
}

void CShootingObject::SpawnShell(const shared_str& Section, const ShellSpawnParams& Params)
{
	if (!Section.size() || !pSettings->section_exist(Section))
	{
		Msg("! [%s]: shell section '%s' doesn't exist", __FUNCTION__, Section.size() ? Section.c_str() : "<empty>");
		return;
	}

	CSE_Abstract* o = F_entity_Create(*Section);
	if (!o)
	{
		Msg("! [%s]: can't create shell from section '%s'", __FUNCTION__, Section.c_str());
		return;
	}

	Params.Pose.getXYZ(o->o_Angle);
	o->o_Position.set(Params.Pose.c);
	o->ID = o->ID_Phantom;
	o->ID_Parent = o->ID_Phantom;

	if (CSE_Shell* Shell = smart_cast<CSE_Shell*>(o))
	{
		const CObject* Weapon = smart_cast<CObject*>(this);
		Shell->weapon_id = Params.RefreshPoint && Weapon ? Weapon->ID() : ALife::INVALID_OBJECT_ID;
		if (!Params.RefreshPoint && Weapon && !g_dedicated_server)
		{
			// Keep the weapon available without replacing the sampled pose.
			Level().ShellManager().RememberSource(Section, Params.Pose.c, Weapon->ID());
		}

		Shell->eject_speed = Params.Speed;
		const bool ExplicitVelocities = CShell::HasExplicitVelocities(Shell->weapon_id, Params.Speed);
		Shell->eject_dir = ExplicitVelocities ? Params.AngularVelocity : Params.Direction;
		Shell->parent_vel = Params.LinearVelocity;
		Shell->eject_dispersion_angle = Params.Dispersion;
	}

	NET_Packet p;
	o->Spawn_Write(p, true);
	Level().Send(p, net_flags(true));

	Level().ClientReceive();
	Level().ProcessGameEvents();

	F_entity_Destroy(o);
}

void CShootingObject::StartSmokeParticle(const Fvector& parent_vel)
{
	switch (fire_mode)
	{
		case eGlauncherFire:
			if (*m_sSmokeGlauncherParticles)
				smoke_particles.push_back(Particles::Details::Create(*m_sSmokeGlauncherParticles));
			else return;
			break;
		case eSilencerFire:
			if (*m_sSmokeSilencerParticles)
				smoke_particles.push_back(Particles::Details::Create(*m_sSmokeSilencerParticles));
			else return;
			break;
		case eDefaultFire:
			if (*m_sSmokeParticles)
				smoke_particles.push_back(Particles::Details::Create(*m_sSmokeParticles));
			else return;
			break;
	}

	xr_shared_ptr<CParticlesObject>& particles_ptr = smoke_particles.back();

	if (!particles_ptr || particles_ptr->IsPlaying())
	{
		return;
	}
	Fmatrix pos;
	pos.set(get_ParticlesXFORM());
	pos.c.set(fire_mode == eGlauncherFire ? get_CurrentFirePoint2() : get_CurrentFirePoint());

	particles_ptr->UpdateParent(pos, parent_vel);

	CSpectator* tmp_spectr = Level().CurrentControlEntity() ? Level().CurrentControlEntity()->cast_spectator() : nullptr;
	bool in_hud_mode = IsHudModeNow();
	if (in_hud_mode && tmp_spectr && (tmp_spectr->GetActiveCam() != CSpectator::eacFirstEye))
		in_hud_mode = false;

	particles_ptr->Play(in_hud_mode);
}


void CShootingObject::StartFlameParticle()
{
	switch (fire_mode)
	{
		case eGlauncherFire:
			if (*m_sFlameGlauncherParticles)
			{
				flame_particles.push_back(Particles::Details::Create(*m_sFlameGlauncherParticles));
				flame_particles.back().get()->SetLiveUpdate(true);
			}
			else return;
			break;
		case eSilencerFire:
			if (*m_sFlameSilencerParticles)
			{
				flame_particles.push_back(Particles::Details::Create(*m_sFlameSilencerParticles));
				flame_particles.back().get()->SetLiveUpdate(true);
			}
			else return;
			break;
		case eDefaultFire:
			if (*m_sFlameParticles)
			{
				flame_particles.push_back(Particles::Details::Create(*m_sFlameParticles));
				flame_particles.back().get()->SetLiveUpdate(true);
			}
			else return;
			break;
	}

	xr_shared_ptr<CParticlesObject>& particles_ptr = flame_particles.back();

	if (!particles_ptr || particles_ptr->IsPlaying())
	{
		return;
	}

	Fmatrix pos;
	pos.set(get_ParticlesXFORM());
	pos.c.set(fire_mode == eGlauncherFire ? get_CurrentFirePoint2() : get_CurrentFirePoint());

	particles_ptr->SetXFORM(pos);
	
	CSpectator* tmp_spectr = Level().CurrentControlEntity() ? Level().CurrentControlEntity()->cast_spectator() : nullptr;
	bool in_hud_mode = IsHudModeNow();
	if (in_hud_mode && tmp_spectr && (tmp_spectr->GetActiveCam() != CSpectator::eacFirstEye))
		in_hud_mode = false;

	particles_ptr->Play(in_hud_mode);
}

void CShootingObject::UpdateEffects()
{
	Fmatrix pos;
	pos.set(get_ParticlesXFORM());
	pos.c.set(fire_mode == eGlauncherFire ? get_CurrentFirePoint2() : get_CurrentFirePoint());

	CSpectator* tmp_spectr = Level().CurrentControlEntity() ? Level().CurrentControlEntity()->cast_spectator() : nullptr;
	bool in_hud_mode = IsHudModeNow();
	if (in_hud_mode && tmp_spectr && (tmp_spectr->GetActiveCam() != CSpectator::eacFirstEye))
	{
		in_hud_mode = false;
	}

	u32 dwTime = Device.dwTimeGlobal;

	for (size_t Index = 0; Index < ShellParticles.size();)
	{
		auto& Particle = ShellParticles[Index];
		Particle->SetHudMode(in_hud_mode);
		if (in_hud_mode)
		{
			Particle->Update(dwTime - Particle->dwLastTime);
			Particle->dwLastTime = dwTime;
		}

		if (!Particle->IsPlaying() || Particle->m_NeedDestroy)
		{
			fast_erase(ShellParticles, Index);
		}
		else
		{
			++Index;
		}
	}

	for (size_t i = 0; i < flame_particles.size();)
	{
		flame_particles[i]->SetXFORM(pos);
		flame_particles[i]->SetHudMode(in_hud_mode);
		if (in_hud_mode)
		{
			flame_particles[i]->Update(dwTime - flame_particles[i]->dwLastTime);
			flame_particles[i]->dwLastTime = dwTime;
		}

		if (!flame_particles[i]->IsPlaying() || flame_particles[i]->m_NeedDestroy)
			fast_erase(flame_particles, i);
		else
			++i;
	}

	for (size_t i = 0; i < smoke_particles.size();)
	{
		smoke_particles[i]->UpdateParent(pos, zero_vel);
		smoke_particles[i]->SetHudMode(in_hud_mode);
		if (in_hud_mode)
		{
			smoke_particles[i]->Update(dwTime - smoke_particles[i]->dwLastTime);
			smoke_particles[i]->dwLastTime = dwTime;
		}

		if (!smoke_particles[i]->IsPlaying() || smoke_particles[i]->m_NeedDestroy)
			fast_erase(smoke_particles, i);
		else
			++i;
	}

	if (light_render && light_time>0)		
	{
		light_time -= Device.fTimeDelta;
		if (light_time<=0) StopLight();
	}
}

void CShootingObject::StopLight			()
{
	if(light_render){
		light_render->set_active(false);
	}
}

void CShootingObject::RenderLight()
{
	if ( light_render && light_time>0 ) 
	{
		Light_Render(get_CurrentFirePoint());
	}
}

bool CShootingObject::SendHitAllowed		(CObject* pUser)
{
	if (Game().IsServerControlHits())
		return OnServer();

	if (OnServer())
	{
		if (pUser->cast_actor())
		{
			if (Level().CurrentControlEntity() != pUser)
			{
				return false;
			}
		}
		return true;
	}
	else
	{
		if (pUser->cast_actor())
		{
			if (Level().CurrentControlEntity() == pUser)
			{
				return true;
			}
		}
		return false;
	}
};

extern void random_dir(Fvector& tgt_dir, const Fvector& src_dir, float dispersion);

void CShootingObject::FireBullet(const Fvector& pos, 
								 const Fvector& shot_dir, 
								 float fire_disp,
								 const CCartridge& cartridge,
								 u16 parent_id,
								 u16 weapon_id,
								 bool send_hit)
{
	Fvector dir;
	random_dir(dir,shot_dir,fire_disp);
	
	bool aim_bullet;
	if (m_bUseAimBullet)
	{
		if (ParentMayHaveAimBullet())
		{
			if (m_fPredBulletTime==0.0)
			{
				aim_bullet=true;
			}
			else
			{
				if ((Device.fTimeGlobal-m_fPredBulletTime)>=m_fTimeToAim)
				{
					aim_bullet=true;
				}
				else
				{
					aim_bullet=false;
				}
			}
		}
		else
		{
			aim_bullet=false;
		}
	}
	else
	{
		aim_bullet=false;
	}
	m_fPredBulletTime = Device.fTimeGlobal;

	const ESingleGameDifficulty hit_power_difficulty =
		UseSinglePlayerHitPower ? g_SingleGameDifficulty : egdMaster;
	float l_fHitPower = fvHitPower[hit_power_difficulty];

	const WeaponModifiers::WpnModifierType& Modifiers = *OwnerWeaponModifiers;
	l_fHitPower = l_fHitPower * Modifiers[WeaponModifiers::eHitPowerCoeff] * Modifiers[fire_mode == eSilencerFire ? WeaponModifiers::eSilencerHitPowerCoeff : WeaponModifiers::eUnsilencedHitPowerCoeff];
	const float BulletSpeed = m_fStartBulletSpeed * cur_silencer_koef.bullet_speed * Modifiers[WeaponModifiers::eBulletSpeedCoeff];
	const float HitImpulse = fHitImpulse * cur_silencer_koef.hit_impulse * Modifiers[WeaponModifiers::eHitImpulseCoeff];

	Level().BulletManager().AddBullet(pos, dir, BulletSpeed, l_fHitPower * cur_silencer_koef.hit_power, HitImpulse, parent_id, weapon_id, ALife::eHitTypeFireWound, fireDistance, cartridge, m_air_resistance_factor, send_hit, aim_bullet);
}

void CShootingObject::FireStart	()
{
	bWorking=true;	
}
void CShootingObject::FireEnd	()				
{ 
	bWorking=false;	
}

void CShootingObject::setFireDistance(float value)
{
	fireDistance = value;
}

void CShootingObject::setFireDispersionBase(float value)
{
	fireDispersionBase = value;
}

void CShootingObject::setStartBulletSpeed(float value)
{
	m_fStartBulletSpeed = value;
}

void CShootingObject::setHitImpulse(float value)
{
	fHitImpulse = value;
}

void CShootingObject::setRPM(float value)
{
	fOneShotTime = value;
}

void CShootingObject::setHitPower(const Fvector4& vec)
{
	fvHitPower = vec;
}

void CShootingObject::setHitPowerCritical(const Fvector4& vec)
{
	fvHitPowerCritical = vec;
}

void CShootingObject::DumpActiveParams(shared_str const& section_name, CInifile& dst_ini) const
{
	dst_ini.w_fvector4(section_name.c_str(), "hit_power", fvHitPower);
	dst_ini.w_float(section_name.c_str(), "hit_impulse", fHitImpulse);
	dst_ini.w_float(section_name.c_str(), "bullet_speed", m_fStartBulletSpeed);
	dst_ini.w_float(section_name.c_str(), "max_distance", fireDistance);
	dst_ini.w_float(section_name.c_str(), "disp_base", fireDispersionBase);
	//dst_ini.w_float		(section_name.c_str(), "shot_time_counter", 	fShotTimeCounter);

	dst_ini.w_float(section_name.c_str(), "sil_hit_power", m_silencer_koef.hit_power);
	dst_ini.w_float(section_name.c_str(), "sil_hit_impulse", m_silencer_koef.hit_impulse);
	dst_ini.w_float(section_name.c_str(), "sil_bullet_speed", m_silencer_koef.bullet_speed);
	dst_ini.w_float(section_name.c_str(), "sil_disp_base", m_silencer_koef.fire_dispersion);
}
