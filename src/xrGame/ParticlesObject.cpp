#include "StdAfx.h"
#include "ParticlesObject.h"
#include "../Include/xrRender/RenderVisual.h"
#include "../Include/xrRender/ParticleCustom.h"
#include "../Include/xrRender/particles_systems_library_interface.hpp"
#include "GamePersistent.h"
#include "../xrEngine/IGame_Level.h"
#include <cstring>

bool Particles::EffectExists(const char* Name)
{
	if (!Name || !Name[0])
	{
		return false;
	}
	if (g_dedicated_server)
	{
		// Headless servers never create particle visuals.
		return true;
	}
	if (!g_pGamePersistent || !g_pGamePersistent->pEnvironment || !g_pGamePersistent->pEnvironment->m_pRender)
	{
		return false;
	}

	PROF_EVENT("Particles.EffectExists");
	return g_pGamePersistent->pEnvironment->m_pRender->particles_systems_library().HasParticle(Name);
}

shared_str Particles::ReadEffect(const CInifile& Ini, const char* Section, const char* Key, const char* Default)
{
	const char* Names = Ini.read_if_exists<str_c>(Section, Key, "");
	if (!std::strpbrk(Names, ", \t\r\n"))
	{
		// The common single-name case needs no temporary strings.
		if (EffectExists(Names))
		{
			return Names;
		}
	}
	else
	{
		for (const xr_string& Item : xr_string(Names).Split(','))
		{
			const xr_string Name = Item.Trim();
			if (EffectExists(Name.c_str()))
			{
				return Name.c_str();
			}
		}
	}

	if (EffectExists(Default))
	{
		if (Names[0])
		{
			Msg("! Particles: [%s] %s: no match for '%.512s', using default '%s'", Section, Key, Names, Default);
		}
		return Default;
	}
	if (Names[0] || Default)
	{
		Msg("! Particles: [%s] %s: no available effect in '%.512s', visual disabled", Section, Key, Names[0] ? Names : Default);
	}
	return {};
}

CParticlesObject::CParticlesObject(const char* p_name, bool bAutoRemove, bool destroy_on_game_load) :
	m_bAutoRemove(bAutoRemove), m_destroy_on_game_load(destroy_on_game_load)
{
	renderable.pROS_Allowed = false;
	dwLastTime = Device.dwTimeGlobal;
	LevelContext = { g_pGameLevel, g_SpatialSpace };

	float time_limit = 1.0f;

	if (!g_dedicated_server)
	{
		// create visual
		renderable.visual = Render->model_CreateParticles(p_name);
		if (renderable.visual != nullptr)
		{
			IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
			V->SetLevelContext(LevelContext);
			time_limit = V->GetTimeLimit();
		}
	}

	if (time_limit > 0.f)
		m_iLifeTime = iFloor(time_limit * 1000.f);
	else
	{
		if (bAutoRemove)
			R_ASSERT3(!m_bAutoRemove, "Can't set auto-remove flag for looped particle system.", p_name);
		else
		{
			m_iLifeTime = 0;
			m_bLooped = true;
		}
	}


	// spatial
	SpatialComponent->type = ESPATIAL_TYPE::NONE;
	SpatialComponent->space = LevelContext.Spatial;
	SpatialComponent->sector = nullptr;
	renderable.pROS_Allowed = false;
}

extern ENGINE_API xr_atomic_bool g_bRendering;
CParticlesObject::~CParticlesObject()
{
	VERIFY(!g_bRendering);
	ISpatialOwner::spatial_unregister();
}

const shared_str CParticlesObject::Name()
{
	if(g_dedicated_server || renderable.visual == nullptr)	return "";

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
	return V->Name();
}

PAPI::ParticleAction* CParticlesObject::FindAction(shared_str PEName, PAPI::PActionEnum type)
{
	if(g_dedicated_server)	return nullptr;

	IParticleCustom* V	= smart_cast<IParticleCustom*>(renderable.visual); VERIFY(V);
	return (V) ? V->FindPA(PEName, type) : nullptr;
}

xr_shared_ptr<CParticlesObject> Particles::Details::Create(const char* p_name, bool bAutoRemove, bool remove_on_game_load)
{
	auto Particle = xr_make_shared<CParticlesObject>(p_name, bAutoRemove, remove_on_game_load);
	GamePersistent().ps_active_deffer.push_back(Particle);
	return Particle;
}

xr_shared_ptr<CParticlesObject> Particles::Details::CreateOneShot(const char* p_name, u32 loop_lifetime)
{
	// The constructor asserts when auto-remove is requested for a looped
	// system. Create it without that flag first, then enable auto-removal and
	// give looped systems an artificial lifetime so they cannot leak.
	xr_shared_ptr<CParticlesObject> Particle = Create(p_name, false);
	if (Particle)
	{
		Particle->m_bAutoRemove = true;
		if (Particle->IsLooped())
			Particle->m_iLifeTime = int(loop_lifetime > 0 ? loop_lifetime : 1);
	}
	return Particle;
}

//----------------------------------------------------
void CParticlesObject::Play(bool bHudMode)
{
	if (g_dedicated_server || renderable.visual == nullptr || m_bPlaying)
		return;

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
	ApplyVehicleParent();
	V->SetHudMode(bHudMode);
	V->Play();

	if(!IsLooped())
		m_iLifeTime = iFloor(V->GetTimeLimit() * 1000.f);

	m_bPlaying = true;
}

void CParticlesObject::play_at_pos(const Fvector& pos, bool xform)
{
	if (g_dedicated_server || renderable.visual == nullptr || m_bPlaying)
		return;

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
	Fmatrix m; m.translate(pos); 
	V->UpdateParent(m,zero_vel,xform);
	V->Play();

	if (!IsLooped())
		m_iLifeTime = iFloor(V->GetTimeLimit() * 1000.f);

	m_bPlaying = true;
}

void CParticlesObject::Stop(bool bDefferedStop)
{
	// An explicit stop cancels a pending StopAfter deadline. Otherwise a later
	// restart of the same system would be stopped by the stale deadline even
	// though the effect that scheduled it has already ended.
	StopAt = 0U;

	if (g_dedicated_server || renderable.visual == nullptr || !m_bPlaying)
		return;

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
	V->Stop(bDefferedStop);

	if(!bDefferedStop)
		m_bPlaying = false;
}

void CParticlesObject::StopAfter(u32 DelayMs)
{
	StopAt = Device.dwTimeGlobal + DelayMs;
}

void CParticlesObject::Update(u32 _dt, CFrustum* viewbase)
{
	if (m_NeedDestroy || (!m_bPlaying && !m_bAutoRemove)) return;
	PROF_EVENT(__FUNCTION__);

	// A looped one-shot has no natural end, and its owner may stop being
	// processed (a car going inactive while wheel damage plays). Finish the
	// burst from the global particle update instead of relying on the owner's
	// UpdateCL, which is skipped for inactive objects.
	if (StopAt != 0U && Device.dwTimeGlobal >= StopAt)
	{
		StopAt = 0U;
		Stop(true);
	}

	if (m_bPlaying && !IsPlaying())
	{
		if(m_bAutoStop)
			Stop(false);

		if (ESPATIAL_TYPE::NONE != SpatialComponent->type)
		{
			SpatialComponent->type = ESPATIAL_TYPE::NONE;
			ISpatialOwner::spatial_unregister();
		}

		m_bPlaying = false;
	}

	m_iLifeTime -= _dt;
	if (m_bAutoRemove && !IsAlive())
		Destroy();

	if (IParticleCustom* V = renderable.visual ? renderable.visual->dcast_ParticleCustom() : NULL)
	{
		if (Emitter)
		{
			ApplyVehicleParent();
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
			PROF_EVENT("Car.Particles.Simulate");
#endif
			V->OnFrame(_dt);
		}
		else
		{
			V->OnFrame(_dt);
		}

		// UpdateSpatial (+ workaround occasional bug inside particle-system)
		vis_data& vis = renderable.visual->getVisData();
		if (V->IsPlaying() && vis.sphere.R>EPS_L)
		{
			Fvector	P; float R = vis.sphere.R;
			renderable.xform.transform_tiny(P, vis.sphere.P);
			if (ESPATIAL_TYPE::NONE == SpatialComponent->type)
			{
				// First 'valid' update - register
				SpatialComponent->type = ESPATIAL_TYPE::PARTICLE;
				SpatialComponent->sphere.set(P, R);
				ISpatialOwner::spatial_register();
			}
			else
			{
				if (!P.similar(SpatialComponent->sphere.P, EPS_L * 10.f) || !fsimilar(R, SpatialComponent->sphere.R, 0.15f))
				{
					SpatialComponent->sphere.set(P, R);
					ISpatialOwner::spatial_move();
				}
			}


			if (RDEVICE.vCameraPosition_saved.distance_to_sqr(P) > _sqr(g_pGamePersistent->Environment().CurrentEnv->fog_distance + vis.sphere.R))
				return;
			
			if (viewbase && !viewbase->testSphere_dirty(P, R))
				return;
		}
		V->UpdateCache();
	}
}

void CParticlesObject::SetXFORM(const Fmatrix& m)
{
	if(g_dedicated_server || renderable.visual == nullptr) return;

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
	V->UpdateParent(m,zero_vel,true);
	renderable.xform.set(m);
}

void CParticlesObject::SetScale(float Scale)
{
	if (g_dedicated_server || renderable.visual == nullptr)
	{
		return;
	}
	IParticleCustom* Visual = renderable.visual->dcast_ParticleCustom();
	VERIFY(Visual);
	Visual->SetScale(Scale);
}

void CParticlesObject::SetOpacity(float Opacity)
{
	if (g_dedicated_server || renderable.visual == nullptr)
	{
		return;
	}
	renderable.visual->dcast_ParticleCustom()->SetOpacity(Opacity);
}

void CParticlesObject::SetParentMotionOverride(float Value)
{
	if (g_dedicated_server || renderable.visual == nullptr)
	{
		return;
	}
	IParticleCustom* Visual = renderable.visual->dcast_ParticleCustom();
	VERIFY(Visual);
	Visual->SetParentMotionOverride(Value);
}

float CParticlesObject::GetScale()
{
	if (g_dedicated_server || renderable.visual == nullptr)
	{
		return 1.0f;
	}
	IParticleCustom* Visual = renderable.visual->dcast_ParticleCustom();
	VERIFY(Visual);
	return Visual->GetScale();
}

void CParticlesObject::SetLiveUpdate(bool b)
{
	if (g_dedicated_server || renderable.visual == nullptr)
		return;

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
	V->SetLiveUpdate(b);
}

bool CParticlesObject::GetLiveUpdate()
{
	if(g_dedicated_server || renderable.visual == nullptr)
		return false;

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
	return V->GetLiveUpdate();
}

void CParticlesObject::SetHudMode(bool b)
{
	if (g_dedicated_server || renderable.visual == nullptr)
	{
		return;
	}

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom();
	VERIFY(V);
	V->SetHudMode(b);
}

bool CParticlesObject::GetHudMode()
{
	if (g_dedicated_server || renderable.visual == nullptr)
	{
		return false;
	}

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom();
	VERIFY(V);
	return V->GetHudMode();
}

void CParticlesObject::QueueVehicleParent(const Fmatrix& Transform, const Fvector& Velocity)
{
	// The car initializes the mailbox before first Play. Never hold its lock
	// while calling into the renderer or running the particle simulation.
	if (!Emitter)
	{
		Emitter = xr_make_unique<VehicleParent>();
	}
	xrCriticalSectionGuard Guard(&Emitter->Lock);
	Emitter->Transform = Transform;
	Emitter->Velocity = Velocity;
	Emitter->Pending = true;
}

void CParticlesObject::ApplyVehicleParent()
{
	if (!Emitter)
	{
		return;
	}
	Fmatrix Transform;
	Fvector Velocity;
	{
		xrCriticalSectionGuard Guard(&Emitter->Lock);
		if (!Emitter->Pending)
		{
			return;
		}
		Transform = Emitter->Transform;
		Velocity = Emitter->Velocity;
		Emitter->Pending = false;
	}
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
	PROF_EVENT("Car.Particles.ApplyParent");
#endif
	UpdateParent(Transform, Velocity);
}

void CParticlesObject::UpdateParent(const Fmatrix& m, const Fvector& vel)
{
	if(g_dedicated_server || renderable.visual == nullptr)
		return;

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
	V->UpdateParent(m,vel,false);
}

Fvector& CParticlesObject::Position()
{
	if(g_dedicated_server || renderable.visual == nullptr)
	{
		static Fvector _pos = zero_vel;
		return _pos;
	}
	vis_data &vis = renderable.visual->getVisData();
	return vis.sphere.P;
}

void CParticlesObject::renderable_Render()
{
	if (g_dedicated_server || renderable.visual == nullptr || m_NeedDestroy || !m_bPlaying)
		return;

	::Render->set_Transform	(renderable.xform);
	::Render->add_Visual	(renderable.visual);
}

//играются ли партиклы, отличается от IsAlive, тем что после
//остановки Stop партиклы могут еще доигрывать анимацию IsPlaying = true
bool CParticlesObject::IsPlaying()
{
	if(g_dedicated_server || renderable.visual == nullptr) return false;

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
	return !!V->IsPlaying();
}

u32 CParticlesObject::GetSpriteCount()
{
	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);

	return V->SpriteCount();
}
