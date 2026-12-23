#pragma once
#include "MosquitoBald.h"

class CZoneCampfire final : public CMosquitoBald
{
	using inherited = CMosquitoBald;

protected:
	xr_shared_ptr<CParticlesObject> m_pEnablingParticles;
	xr_shared_ptr<CParticlesObject> m_pDisabledParticles;
	ref_sound m_disabled_sound;
	bool m_turned_on;
	u32 m_turn_time;
	bool IdleEffectsPlaying = false;

	virtual void PlayIdleParticles(bool bIdleLight = true);
	virtual void StopIdleParticles(bool bIdleLight = true);
	virtual bool AlwaysTheCrow();
	virtual void UpdateWorkload(u32 dt);

public:
	CZoneCampfire();
	virtual ~CZoneCampfire();
	virtual void Load(const char* section);
	virtual void GoEnabledState();
	virtual void GoDisabledState();

	void turn_on_script();
	void turn_off_script();
	bool is_on();
	virtual void shedule_Update(u32 dt);
	CZoneCampfire* cast_zone_campfire() override { return this; }

	DECLARE_SCRIPT_REGISTER_FUNCTION
};
