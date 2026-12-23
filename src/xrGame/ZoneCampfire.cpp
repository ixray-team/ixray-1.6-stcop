#include "StdAfx.h"
#include "ZoneCampfire.h"
#include "ParticlesObject.h"
#include "GamePersistent.h"
#include "../xrEngine/LightAnimLibrary.h"

namespace
{
	bool HasDynamicCampfireLighting()
	{
		return Render && Render->get_generation() != IRender_interface::GENERATION_R1;
	}
}

/*
CZoneCampfire* g_zone = nullptr;
void turn_zone()
{
	if(!g_zone) return;
	if(g_zone->is_on())
		g_zone->turn_off_script();
	else
		g_zone->turn_on_script();
}
*/
CZoneCampfire::CZoneCampfire()
:m_pDisabledParticles(nullptr),m_pEnablingParticles(nullptr),m_turned_on(true),m_turn_time(0)
{
//.	g_zone = this;
}

CZoneCampfire::~CZoneCampfire()
{
	Particles::Details::Destroy	(m_pDisabledParticles);
	Particles::Details::Destroy	(m_pEnablingParticles);
	m_disabled_sound.destroy	();
}

void CZoneCampfire::Load(const char* section)
{
	inherited::Load(section);
}

void CZoneCampfire::GoEnabledState()
{
	inherited::GoEnabledState();
	
	if(m_pDisabledParticles)
	{
		m_pDisabledParticles->Stop	(false);
		Particles::Details::Destroy	(m_pDisabledParticles);
	}

	m_disabled_sound.stop		();
	m_disabled_sound.destroy	();

	const char* str						= pSettings->r_string(cNameSect(),"enabling_particles");
	m_pEnablingParticles			= Particles::Details::Create(str,false);
	m_pEnablingParticles->UpdateParent(XFORM(),zero_vel);
	m_pEnablingParticles->Play		(false);
}

void CZoneCampfire::GoDisabledState()
{
	// Static lighting keeps the campfire and its idle sound active.
	if (!g_dedicated_server && !HasDynamicCampfireLighting())
	{
		return;
	}

	inherited::GoDisabledState		();

	R_ASSERT						(nullptr==m_pDisabledParticles);
	const char* str						= pSettings->r_string(cNameSect(),"disabled_particles");
	m_pDisabledParticles			= Particles::Details::Create(str,false);
	m_pDisabledParticles->UpdateParent	(XFORM(),zero_vel);
	m_pDisabledParticles->Play			(false);
	
	
	const char* DisabledSound = READ_IF_EXISTS(pSettings, r_string, cNameSect(), "disabled_sound", nullptr);
	if (DisabledSound && *DisabledSound)
	{
		m_disabled_sound.create(DisabledSound, st_Effect, sg_SourceType);
		m_disabled_sound.play_at_pos(nullptr, Position(), sm_Looped);
	}
}

#define OVL_TIME 3000
void CZoneCampfire::turn_on_script()
{
	if (HasDynamicCampfireLighting())
	{
		m_turn_time				= Device.dwTimeGlobal+OVL_TIME;
		m_turned_on				= true;
		GoEnabledState			();
	}
}

void CZoneCampfire::turn_off_script()
{
	if (HasDynamicCampfireLighting())
	{
		m_turn_time				= Device.dwTimeGlobal+OVL_TIME;
		m_turned_on				= false;
		GoDisabledState			();
	}
}

bool CZoneCampfire::is_on()
{
	return m_turned_on;
}

void CZoneCampfire::shedule_Update(u32	dt)
{
	if (!IsEnabled() && m_turn_time)
	{
		UpdateWorkload	(dt);
	}

	if(m_pIdleParticles)
	{
		Fvector vel;
		vel.mul(GamePersistent().Environment().wind_blast_direction,GamePersistent().Environment().wind_strength_factor);
		m_pIdleParticles->UpdateParent(XFORM(),vel);
	}
	inherited::shedule_Update(dt);
}


void CZoneCampfire::PlayIdleParticles(bool bIdleLight)
{
	if(m_turn_time==0 || m_turn_time-Device.dwTimeGlobal<(OVL_TIME-2000))
	{
		if (!IdleEffectsPlaying)
		{
			inherited::PlayIdleParticles(bIdleLight);
			IdleEffectsPlaying = true;
		}
		else if (bIdleLight)
		{
			StartIdleLight();
		}
		if(m_pEnablingParticles)
		{
			m_pEnablingParticles->Stop	(false);
			Particles::Details::Destroy	(m_pEnablingParticles);
		}
	}
}

void CZoneCampfire::StopIdleParticles(bool bIdleLight)
{
	if (m_turn_time == 0 || m_turn_time - Device.dwTimeGlobal < (OVL_TIME - 500))
	{
		inherited::StopIdleParticles(bIdleLight);
		IdleEffectsPlaying = false;
	}
}

bool CZoneCampfire::AlwaysTheCrow()
{
	if(m_turn_time)
		return true;
	else
		return inherited::AlwaysTheCrow();
}

void CZoneCampfire::UpdateWorkload(u32 dt)
{
	inherited::UpdateWorkload(dt);
	if(m_turn_time>Device.dwTimeGlobal)
	{
		float k = float(m_turn_time-Device.dwTimeGlobal)/float(OVL_TIME);

		if(m_turned_on)
		{
			k = 1.0f-k;
			PlayIdleParticles	(true);
			StartIdleLight		();
		}else
		{
			StopIdleParticles	(false);
		}

		if(m_pIdleLight && m_pIdleLight->get_active())
		{
			VERIFY(m_pIdleLAnim);
			int frame = 0;
			u32 clr		= m_pIdleLAnim->CalculateBGR(Device.fTimeGlobal,frame);
			Fcolor		fclr;
			fclr.set	(	((float)color_get_B(clr)/255.f)*k,
							((float)color_get_G(clr)/255.f)*k,
							((float)color_get_R(clr)/255.f)*k,
							1.f);
			
			float range = m_fIdleLightRange + 0.25f*::Random.randF(-1.f,1.f);
			range	*= k;

			m_pIdleLight->set_range	(range);
			m_pIdleLight->set_color	(fclr);
		}


	}else
	if(m_turn_time)
	{
		m_turn_time = 0;
		if(m_turned_on)
		{
			PlayIdleParticles(true);
		}else
		{
			StopIdleParticles(true);
		}
	}
}
