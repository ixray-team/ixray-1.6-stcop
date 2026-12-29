#include "StdAfx.h"
#ifdef DEBUG
#include "ode_include.h"
#include "../xrEngine/StatGraph.h"
#include "PHDebug.h"
#endif
#include "alife_space.h"
#include "Hit.h"
#include "PHDestroyable.h"
#include "Vehicles/Car/Car.h"
#include "../Include/xrRender/Kinematics.h"
#include "PHWorld.h"


/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
CCar::SExhaust::~SExhaust()
{
	Particles::Details::Destroy(p_pgobject);
	Particles::Details::Destroy(p_pgobject_damaged);
	Particles::Details::Destroy(p_pgobject_nitro);
}

bool CCar::IsDamagedExhaust() const
{
	// No damaged variant means the normal exhaust is used at any health.
	return m_exhaust_particles_damaged.size() != 0 && GetfHealth() < 1.f / 3.f;
}

CParticlesObject* CCar::SExhaust::GetActiveParticles() const
{
	if (pcar->IsDamagedExhaust() && p_pgobject_damaged)
	{
		return p_pgobject_damaged.get();
	}
	return p_pgobject.get();
}

void CCar::SExhaust::SetParentMotionOverride(float Value)
{
	if (p_pgobject)
	{
		p_pgobject->SetParentMotionOverride(Value);
	}
	if (p_pgobject_damaged)
	{
		p_pgobject_damaged->SetParentMotionOverride(Value);
	}
	if (p_pgobject_nitro)
	{
		p_pgobject_nitro->SetParentMotionOverride(Value);
	}
}

void CCar::SExhaust::Init()
{
	VERIFY(!physics_world()->Processing());

	const float ParentMotionOverride = GetCarParticleParentMotion();

	const char* ExhaustParticles = pcar->m_exhaust_particles.c_str();
	if (ExhaustParticles != nullptr && ExhaustParticles[0] != '\0')
	{
		p_pgobject = Particles::Details::Create(ExhaustParticles, false);
		if (p_pgobject)
		{
			p_pgobject->SetParentMotionOverride(ParentMotionOverride);
			// Fixed-step position smoothing lags rendered particles behind a
			// moving emitter; live updates render the simulated positions directly.
			p_pgobject->SetLiveUpdate(true);
			p_pgobject->QueueVehicleParent(pcar->XFORM(), zero_vel);
		}
	}

	const char* DamagedExhaustParticles = pcar->m_exhaust_particles_damaged.c_str();
	if (DamagedExhaustParticles != nullptr && DamagedExhaustParticles[0] != '\0'
		&& (ExhaustParticles == nullptr || xr_strcmp(DamagedExhaustParticles, ExhaustParticles) != 0))
	{
		p_pgobject_damaged = Particles::Details::Create(DamagedExhaustParticles, false);
		if (p_pgobject_damaged)
		{
			p_pgobject_damaged->SetParentMotionOverride(ParentMotionOverride);
			p_pgobject_damaged->SetLiveUpdate(true);
			p_pgobject_damaged->QueueVehicleParent(pcar->XFORM(), zero_vel);
		}
	}

	const char* NitroParticles = pcar->m_nitro_particles.c_str();
	if (pcar->m_nitro && pcar->b_nitro_particles_enabled && NitroParticles != nullptr && NitroParticles[0] != '\0')
	{
		p_pgobject_nitro = Particles::Details::Create(NitroParticles, false);
		if (p_pgobject_nitro)
		{
			p_pgobject_nitro->SetParentMotionOverride(ParentMotionOverride);
			p_pgobject_nitro->SetLiveUpdate(true);
			p_pgobject_nitro->QueueVehicleParent(pcar->XFORM(), zero_vel);
		}
	}
}

void CCar::SExhaust::Update()
{
	CParticlesObject* ActiveExhaust = GetActiveParticles();
	if (ActiveExhaust == nullptr && p_pgobject_nitro == nullptr)
	{
		return;
	}

	IKinematics* Kinematics = PKinematics(pcar->Visual());
	if (pcar->m_pPhysicsShell == nullptr || Kinematics == nullptr)
	{
		return;
	}

	Fvector velocity = zero_vel;
	pcar->m_pPhysicsShell->get_LinearVel(velocity);

	CBoneInstance& BI = Kinematics->LL_GetBoneInstance(bone_id);
	Fmatrix BI_M;
	BI_M = BI.mTransform;
    BI_M.mulA_43(pcar->XFORM());
	Fmatrix BI_N = BI_M;

	float exhausts_scale = (0.5f + pcar->m_engine_rpm_scale * 0.5f) * (1.f + pcar->m_engine_drive);

	Fvector particle_c = BI_N.c;
	BI_M.k.mul(exhausts_scale);
	BI_M.j.mul(exhausts_scale);
	BI_M.i.mul(exhausts_scale);
	BI_M.c = particle_c;

	if (ActiveExhaust != nullptr)
	{
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
		PROF_EVENT("Car.Exhaust.Queue");
#endif
		ActiveExhaust->QueueVehicleParent(BI_M, velocity);
	}

	if (pcar->m_nitro && p_pgobject_nitro)
	{
		if (pcar->m_nitro_particle_scale != 1.f)
		{
			Fvector nitro_c = BI_N.c;
			BI_N.k.mul(pcar->m_nitro_particle_scale);
			BI_N.j.mul(pcar->m_nitro_particle_scale);
			BI_N.i.mul(pcar->m_nitro_particle_scale);
			BI_N.c = nitro_c;
		}
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
		PROF_EVENT("Car.Nitro.Queue");
#endif
		p_pgobject_nitro->QueueVehicleParent(BI_N, velocity);
	}
}

void CCar::SExhaust::Clear()
{
	Particles::Details::Destroy(p_pgobject);
	Particles::Details::Destroy(p_pgobject_damaged);
	Particles::Details::Destroy(p_pgobject_nitro);
}

CParticlesObject* CCar::SExhaust::SelectExhaustForPlayback()
{
	// A repaired car may have only a damaged emitter. Stop it even when
	// there is no normal replacement to play.
	CParticlesObject* Active = GetActiveParticles();
	CParticlesObject* Inactive = Active == p_pgobject.get() ? p_pgobject_damaged.get() : p_pgobject.get();
	if (Inactive != nullptr && Inactive->IsPlaying())
	{
		Inactive->Stop(false);
	}
	return Active;
}

void CCar::SExhaust::Play()
{
	VERIFY(!physics_world()->Processing());

	CParticlesObject* ActiveExhaust = SelectExhaustForPlayback();
	if (ActiveExhaust == nullptr)
	{
		return;
	}

	// Stop(false) is required here: the default Stop(true) keeps m_bPlaying
	// set while the deferred stop is fading, and Play() would silently return
	// instead of restarting the exhaust after a quick engine restart.
	ActiveExhaust->Stop(false);

	Update();
	ActiveExhaust->Play(false);
}

bool CCar::SExhaust::Refresh()
{
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
	PROF_EVENT("Car.Exhaust.Refresh");
#endif
	CParticlesObject* ActiveExhaust = SelectExhaustForPlayback();
	if (ActiveExhaust == nullptr)
	{
		return false;
	}

	// The engine is running, so the selected variant (normal or damaged) must
	// keep playing. This also restarts the exhaust once the level finishes
	// loading and the particle subsystem resumes.
	if (!ActiveExhaust->IsPlaying())
	{
		Update();
		ActiveExhaust->Play(false);
		return true;
	}
	return false;
}

void CCar::SExhaust::Stop()
{
	VERIFY(!physics_world()->Processing());

	if (p_pgobject && p_pgobject->IsPlaying())
	{
		p_pgobject->Stop(true);
	}
	if (p_pgobject_damaged && p_pgobject_damaged->IsPlaying())
	{
		p_pgobject_damaged->Stop(true);
	}
}

void CCar::SExhaust::PlayNitro()
{
	VERIFY(!physics_world()->Processing());

	if(!p_pgobject_nitro) return;

	// Same deferred-stop issue as the main exhaust.
	p_pgobject_nitro->Stop(false);

	Update();
	p_pgobject_nitro->Play(false);
}

void CCar::SExhaust::StopNitro()
{
	VERIFY(!physics_world()->Processing());

	if(!p_pgobject_nitro) return;
	if(!p_pgobject_nitro->IsPlaying())
		return;

	p_pgobject_nitro->Stop(true);
}

void CCar::SExhaust::PlayPop()
{
	VERIFY(!physics_world()->Processing());

	Fvector velocity = zero_vel;
	pcar->m_pPhysicsShell->get_LinearVel(velocity);

	CBoneInstance& BI = PKinematics(pcar->Visual())->LL_GetBoneInstance(bone_id);
	Fmatrix BI_M;
	BI_M = BI.mTransform;
	BI_M.mulA_43(pcar->XFORM());

	const char* PopParticles = pcar->m_pop_particles.c_str();
	if (PopParticles == nullptr || PopParticles[0] == '\0')
	{
		return;
	}

	Level().ph_commander().add_call(new CPHOnesCondition(), new CCarParticlesPlayCall(BI_M, velocity, PopParticles));
}
