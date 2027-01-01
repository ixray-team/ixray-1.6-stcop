#pragma once
#include "../Include/xrRender/ParticleCustom.h"

class CParticlesObject : 
	public IRenderable
{
public:
	bool				m_destroy_on_game_load = false;
	bool				m_bLooped = false;
	bool				m_bPlaying = false;
	bool				m_bAutoStop = false;
	bool				m_bAutoRemove = false;
	xr_atomic_bool		m_NeedDestroy = false;
	u32					dwLastTime = 0U;
	int					m_iLifeTime = int_max;
	// Absolute time when a looped one-shot must silence its source. The
	// deadline lives on the particle object so it is processed by the global
	// particle update even when the owning object stops being updated.
	xr_atomic_u32		StopAt = 0U;
	SParticleLevelContext LevelContext = {};
	const IGame_Level* GetOwnerLevel() const { return LevelContext.Level; }

						CParticlesObject	(const char* p_name, bool bAutoRemove, bool destroy_on_game_load);
	virtual ~CParticlesObject	() override;

	virtual void		renderable_Render	() override;
	virtual void		Update				(u32 dt, CFrustum* viewbase = nullptr);
	virtual IRenderable* dcast_Renderable	() override { return this; }

	Fvector&			Position			();
	void				SetXFORM			(const Fmatrix& m);
	IC	Fmatrix&		XFORM				() {return renderable.xform;}
	void				UpdateParent		(const Fmatrix& m, const Fvector& vel);
	void QueueVehicleParent(const Fmatrix& Transform, const Fvector& Velocity);
	void SetScale(float Scale);
	void SetOpacity(float Opacity);
	void SetParentMotionOverride(float Value);
	float GetScale();
	void				SetLiveUpdate		(bool b);
	bool				GetLiveUpdate		();
	void				SetHudMode			(bool b);
	bool				GetHudMode			();
	u32					GetSpriteCount		();
	void				play_at_pos			(const Fvector& pos, bool xform=false);
	void				Play				(bool bHudMode);
	void				Stop				(bool bDefferedStop=true);
	bool				IsPlaying			();

	// Schedules Stop(true) after DelayMs in the global particle update.
	// Safe for looped effects whose owner may go inactive before the burst
	// ends. CancelStopAfter() drops a pending deadline.
	void				StopAfter			(u32 DelayMs);
	IC void				CancelStopAfter		() { StopAt = 0U; }

	IC bool				IsLooped			() { return m_bLooped; }
	IC bool				IsAutoRemove		() { return m_bAutoRemove; }
	IC bool				IsAlive				() { return m_iLifeTime > 0; }
	IC void				Destroy				() { m_NeedDestroy = true; m_iLifeTime = 0; }

	const shared_str	Name				();

	PAPI::ParticleAction* FindAction		(shared_str PEName, PAPI::PActionEnum type);
private:
	struct VehicleParent
	{
		xrCriticalSection Lock;
		Fmatrix Transform;
		Fvector Velocity;
		bool Pending = false;
	};
	xr_unique_ptr<VehicleParent> Emitter;
	void ApplyVehicleParent();
};

namespace Particles
{
	bool EffectExists(const char* Name);
	// Try configured names from left to right, then Default. A null shared_str disables the visual.
	shared_str ReadEffect(const CInifile& Ini, const char* Section, const char* Key, const char* Default = nullptr);
}

namespace Particles::Details
{
	xr_shared_ptr<CParticlesObject> Create(const char* p_name, bool bAutoRemove = true, bool remove_on_game_load = true);
	// Creates an auto-removed particle object even when the effect is looped.
	// Looped systems have no natural lifetime, so they are given a short one.
	xr_shared_ptr<CParticlesObject> CreateOneShot(const char* p_name, u32 loop_lifetime = 1000);

	template <class T>
	static IC void Destroy(T& p)
	{
		if (p)
		{
			p->Destroy();
			p = 0;
		}
	}
}
