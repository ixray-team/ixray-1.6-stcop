#pragma once

#include "ActorStateEffectProfile.h"

class CActor;
enum class EAuraPostEffectType : u8;

extern int g_ActorFx;

class ActorStateEffects
{
public:
	ActorStateEffects();
	~ActorStateEffects();

	ActorStateEffects(const ActorStateEffects&) = delete;
	ActorStateEffects& operator=(const ActorStateEffects&) = delete;

	void Update(CActor& Actor, float DeltaTime);
	void Reset();
	void Dump() const;
	bool IsAuraReplaced(EAuraPostEffectType AuraType) const;
	bool IsLegacyReplaced(EActorLegacyEffect Effect) const;
	void OnGeigerClick(float Strength);

private:
	struct PassRef
	{
		const ActorStateEffectProfile* Profile = nullptr;
		const ActorStateEffectProfile::ShaderPass* Pass = nullptr;
	};

	static constexpr u32 MaxProfiles = 32;
	static constexpr float RadiationExposureSmoothing = 0.35f;
	static constexpr float GeigerFlashDecay = 0.09f;

	void Load();
	void SortPasses();
	void UpdateSources(CActor& Actor, float DeltaTime);
	void WritePasses();

	xr_vector<xr_unique_ptr<ActorStateEffectProfile>> Profiles;
	xr_vector<PassRef> OrderedPasses;
	float SourceValues[ActorStateEffectSourceCount]{};
	float PreviousRadiation = -1.f;
	float RadiationExposure = 0.f;
	float GeigerFlash = 0.f;
	u32 ReplacedAuras = 0;
	u32 ReplacedLegacy = 0;
	bool Enabled = false;
	bool Running = false;
	bool PassLimitReported = false;
};
