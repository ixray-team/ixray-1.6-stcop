#include "StdAfx.h"
#include "ParticlesObject.h"
#include "../Include/xrRender/RenderVisual.h"
#include "../Include/xrRender/ParticleCustom.h"
#include "GamePersistent.h"

CParticlesObject::CParticlesObject(const char* p_name, bool bAutoRemove, bool destroy_on_game_load) :
	m_bAutoRemove(bAutoRemove), m_destroy_on_game_load(destroy_on_game_load)
{
	renderable.pROS_Allowed = false;
	dwLastTime = Device.dwTimeGlobal;

	float time_limit = 1.0f;

	if (!g_dedicated_server)
	{
		// create visual
		renderable.visual = Render->model_CreateParticles(p_name);
		if (renderable.visual != nullptr)
		{
			IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
			time_limit = V->GetTimeLimit();
		}
		else
		{
			Msg("! Particle effect or group doesn't exist: '%s'", p_name ? p_name : "<null>");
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
	if (g_dedicated_server || renderable.visual == nullptr)
	{
		return nullptr;
	}

	IParticleCustom* V	= smart_cast<IParticleCustom*>(renderable.visual); VERIFY(V);
	return (V) ? V->FindPA(PEName, type) : nullptr;
}

xr_shared_ptr<CParticlesObject> Particles::Details::Create(const char* p_name, bool bAutoRemove, bool remove_on_game_load)
{
	auto Particle = xr_make_shared<CParticlesObject>(p_name, bAutoRemove, remove_on_game_load);
	GamePersistent().ps_active_deffer.push_back(Particle);
	return Particle;
}

//----------------------------------------------------
void CParticlesObject::Play(bool bHudMode)
{
	xrCriticalSectionGuard Guard(UpdateLock);
	if (g_dedicated_server || renderable.visual == nullptr || m_bPlaying)
		return;

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
	V->SetHudMode(bHudMode);
	V->Play();

	if(!IsLooped())
		m_iLifeTime = iFloor(V->GetTimeLimit() * 1000.f);

	m_bPlaying = true;
}

void CParticlesObject::play_at_pos(const Fvector& pos, bool xform)
{
	xrCriticalSectionGuard Guard(UpdateLock);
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
	xrCriticalSectionGuard Guard(UpdateLock);
	if (g_dedicated_server || renderable.visual == nullptr || !m_bPlaying)
		return;

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);
	V->Stop(bDefferedStop);

	if(!bDefferedStop)
		m_bPlaying = false;
}

void CParticlesObject::UpdateWorld(u32 Time, CFrustum* ViewBase)
{
	xrCriticalSectionGuard Guard(UpdateLock);
	if (m_NeedDestroy || GetHudMode())
	{
		return;
	}

	Update(Time - dwLastTime, ViewBase);
	dwLastTime = Time;
}

void CParticlesObject::Update(u32 _dt, CFrustum* viewbase)
{
	UpdateInternal(_dt, viewbase, true);
}

void CParticlesObject::UpdateHud(u32 Time)
{
	const u32 Delta = Time - dwLastTime;
	// An update at the start timestamp can start a group without advancing past its stop markers.
	if (Delta == 0)
	{
		return;
	}

	UpdateInternal(Delta, nullptr, false);
	dwLastTime = Time;
}

void CParticlesObject::UpdateInternal(u32 Delta, CFrustum* ViewBase, bool TrackWorldSpatial)
{
	xrCriticalSectionGuard Guard(UpdateLock);
	if (m_NeedDestroy || (!m_bPlaying && !m_bAutoRemove)) return;
	PROF_EVENT(__FUNCTION__);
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

	m_iLifeTime -= Delta;
	if (m_bAutoRemove && !IsAlive())
		Destroy();

	if (IParticleCustom* V = renderable.visual ? renderable.visual->dcast_ParticleCustom() : NULL)
	{
		V->OnFrame(Delta);

		// UpdateSpatial (+ workaround occasional bug inside particle-system)
		vis_data& vis = renderable.visual->getVisData();
		if (TrackWorldSpatial && V->IsPlaying() && vis.sphere.R>EPS_L)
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
			
			if (ViewBase && !ViewBase->testSphere_dirty(P, R))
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

	::Render->set_Transform	(&renderable.xform);
	::Render->add_Visual	(renderable.visual);
}

void CParticlesObject::CollectShadowVisuals(const ShadowVisualSink& Submit)
{
	if (!g_dedicated_server && !m_NeedDestroy && m_bPlaying)
	{
		IRenderable::CollectShadowVisuals(Submit);
	}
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
	if (renderable.visual == nullptr)
	{
		return 0;
	}

	IParticleCustom* V = renderable.visual->dcast_ParticleCustom(); VERIFY(V);

	return V->SpriteCount();
}
