#pragma once

#include "../../xrEngine/ScreenEffectParams.h"
#include "ActorStateEffectSound.h"

class CActor;

enum class EActorStateEffectSource : u8
{
	Power,
	Health,
	Bleeding,
	Radiation,
	PsyHealth,
	Satiety,
	Thirst,
	Alcohol,
	Sleepiness,
	Intoxication,
	Weight,
	RadiationExposure,
	Invalid
};

constexpr u32 ActorStateEffectSourceCount = u32(EActorStateEffectSource::Invalid);

enum class EActorLegacyEffect : u8
{
	HeavyBlood,
	HeavyBreath,
	IntoxicationPostprocess,
	ThirstPostprocess
};

enum class EActorStateEffectFlash : u8
{
	None,
	Geiger,
	Rise
};

class ActorStateEffectProfile
{
public:
	struct ShaderPass
	{
		shared_str Section;
		shared_str Shader;
		shared_str Textures;
		Fvector4 Params[ScreenEffectPass::MaxParams]{};
		u32 ParamCount = 0;
		int Order = 0;
	};

	explicit ActorStateEffectProfile(const shared_str& ProfileSection);

	ActorStateEffectProfile(const ActorStateEffectProfile&) = delete;
	ActorStateEffectProfile& operator=(const ActorStateEffectProfile&) = delete;

	bool IsValid() const;
	const shared_str& GetSection() const;
	float GetIntensity() const;
	float GetPassIntensity() const;
	const xr_vector<ShaderPass>& GetPasses() const;
	u32 GetReplacedAuras() const;
	u32 GetReplacedLegacy() const;
	float GetPulsePhase() const;
	float GetFlash(float GeigerFlash) const;

	void Update(CActor& Actor, const float* SourceValues, float DeltaTime, bool Active);
	void Stop();

	static const char* GetSourceName(EActorStateEffectSource SourceType);
	static float ReadSource(CActor& Actor, EActorStateEffectSource SourceType);

private:
	static EActorStateEffectSource ParseSource(const char* Name);
	static Fvector4 ReadParam(const shared_str& PassSection, const char* Key);

	void LoadPasses();
	void LoadSounds();
	void LoadReplaces();
	float CalculateTarget(float Value) const;
	void UpdateFlash(float Value, float DeltaTime);

	shared_str Section;
	EActorStateEffectSource Source = EActorStateEffectSource::Invalid;
	float Start = 0.f;
	float Full = 1.f;
	float CurvePower = 1.f;
	bool Smooth = false;
	float Attack = 0.f;
	float Release = 0.f;
	float Intensity = 0.f;
	Fvector2 PulseRate{};
	float PulsePhase = 0.f;
	bool HeartPulse = false;
	float AdrenalineSuppress = 0.f;
	float PassScale = 1.f;
	EActorStateEffectFlash FlashMode = EActorStateEffectFlash::None;
	float FlashThreshold = 0.f;
	float FlashGain = 1.f;
	float FlashDecay = 1.f;
	float Flash = 0.f;
	float PreviousValue = -1.f;
	xr_vector<ShaderPass> Passes;
	xr_vector<xr_unique_ptr<ActorStateEffectSound>> Sounds;
	u32 ReplacedAuras = 0;
	u32 ReplacedLegacy = 0;
	bool Valid = false;
};
