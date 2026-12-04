#include "StdAfx.h"
#include "ActorStateEffectProfile.h"

#include "../Actor.h"
#include "../ActorCondition.h"
#include "../Inventory.h"
#include "../CActorAuraPostEffectsBalancer.h"
#include "ActorWoundResponse.h"

ActorStateEffectProfile::ActorStateEffectProfile(const shared_str& ProfileSection)
	: Section(ProfileSection)
{
	if (!pSettings->section_exist(Section))
	{
		Msg("! [ActorStateEffects] Profile section [%s] is missing", Section.c_str());
		return;
	}

	const char* SourceName = READ_IF_EXISTS(pSettings, r_string, Section, "source", "");
	Source = ParseSource(SourceName);
	if (Source == EActorStateEffectSource::Invalid)
	{
		Msg("! [ActorStateEffects] Profile [%s] has unknown source [%s]", Section.c_str(), SourceName);
		return;
	}

	Start = READ_IF_EXISTS(pSettings, r_float, Section, "start", 0.f);
	Full = READ_IF_EXISTS(pSettings, r_float, Section, "full", 1.f);
	CurvePower = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "curve_power", 1.f), EPS_L);
	Smooth = READ_IF_EXISTS(pSettings, r_bool, Section, "smooth", false);
	Attack = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "attack", 0.f), 0.f);
	Release = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "release", 0.f), 0.f);
	PulseRate = READ_IF_EXISTS(pSettings, r_fvector2, Section, "pulse_rate", Fvector2().set(0.f, 0.f));
	PulseRate.x = std::max(PulseRate.x, 0.f);
	PulseRate.y = std::max(PulseRate.y, 0.f);
	HeartPulse = 0 == xr_strcmp(READ_IF_EXISTS(pSettings, r_string, Section, "pulse", ""), "heart");
	AdrenalineSuppress = clampr(READ_IF_EXISTS(pSettings, r_float, Section, "adrenaline_suppress", 0.f), 0.f, 1.f);

	const char* FlashName = READ_IF_EXISTS(pSettings, r_string, Section, "flash", "");
	if (0 == xr_strcmp(FlashName, "geiger"))
	{
		FlashMode = EActorStateEffectFlash::Geiger;
	}
	else if (0 == xr_strcmp(FlashName, "rise"))
	{
		FlashMode = EActorStateEffectFlash::Rise;
	}
	else if (FlashName[0])
	{
		Msg("! [ActorStateEffects] Profile [%s] has unknown flash mode [%s]", Section.c_str(), FlashName);
	}

	FlashThreshold = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "flash_threshold", 0.02f), 0.f);
	FlashGain = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "flash_gain", 1.f), 0.f);
	FlashDecay = std::max(READ_IF_EXISTS(pSettings, r_float, Section, "flash_decay", 1.f), EPS_L);

	LoadPasses();
	LoadSounds();
	LoadReplaces();

	Valid = !Passes.empty() || !Sounds.empty();
	if (!Valid)
	{
		Msg("! [ActorStateEffects] Profile [%s] has no valid shaders or sounds", Section.c_str());
	}
}

bool ActorStateEffectProfile::IsValid() const
{
	return Valid;
}

const shared_str& ActorStateEffectProfile::GetSection() const
{
	return Section;
}

float ActorStateEffectProfile::GetIntensity() const
{
	return Intensity;
}

float ActorStateEffectProfile::GetPassIntensity() const
{
	return Intensity * PassScale;
}

const xr_vector<ActorStateEffectProfile::ShaderPass>& ActorStateEffectProfile::GetPasses() const
{
	return Passes;
}

u32 ActorStateEffectProfile::GetReplacedAuras() const
{
	return ReplacedAuras;
}

u32 ActorStateEffectProfile::GetReplacedLegacy() const
{
	return ReplacedLegacy;
}

float ActorStateEffectProfile::GetPulsePhase() const
{
	return PulsePhase;
}

float ActorStateEffectProfile::GetFlash(float GeigerFlash) const
{
	switch (FlashMode)
	{
		case EActorStateEffectFlash::Geiger:
			return GeigerFlash;
		case EActorStateEffectFlash::Rise:
			return Flash;
		default:
			return 0.f;
	}
}

void ActorStateEffectProfile::Update(CActor& Actor, const float* SourceValues, float DeltaTime, bool Active)
{
	const float Value = SourceValues[u32(Source)];
	const float Target = Active ? CalculateTarget(Value) : 0.f;
	UpdateFlash(Active ? Value : -1.f, DeltaTime);
	const float Rate = Target > Intensity ? Attack : Release;

	if (Rate <= 0.f)
	{
		Intensity = Target;
	}
	else
	{
		const float Step = Rate * DeltaTime;
		Intensity = Target > Intensity ? std::min(Intensity + Step, Target) : std::max(Intensity - Step, Target);
	}

	const ActorWoundResponse* WoundResponse = Actor.GetWoundResponse();
	const bool UseHeart = HeartPulse && WoundResponse && WoundResponse->IsEnabled();
	PassScale = WoundResponse ? 1.f - AdrenalineSuppress * WoundResponse->GetAdrenaline() : 1.f;

	if (UseHeart)
	{
		PulsePhase = WoundResponse->GetPulsePhase();
	}
	else if (PulseRate.x > 0.f || PulseRate.y > 0.f)
	{
		PulsePhase += (PulseRate.x + (PulseRate.y - PulseRate.x) * Intensity) * DeltaTime;
		PulsePhase -= std::floor(PulsePhase);
	}

	for (const auto& ProfileSound : Sounds)
	{
		ProfileSound->Update(Actor, Intensity);
	}
}

void ActorStateEffectProfile::UpdateFlash(float Value, float DeltaTime)
{
	if (FlashMode != EActorStateEffectFlash::Rise)
	{
		return;
	}

	if (DeltaTime > EPS_S)
	{
		Flash *= std::exp(-DeltaTime / FlashDecay);
	}

	if (Value < 0.f)
	{
		Flash = 0.f;
		PreviousValue = -1.f;
		return;
	}

	if (PreviousValue >= 0.f)
	{
		const float Rise = Value - PreviousValue;
		if (Rise > FlashThreshold)
		{
			Flash = std::max(Flash, clampr(Rise * FlashGain, 0.f, 1.f));
		}
	}

	PreviousValue = Value;
}

void ActorStateEffectProfile::Stop()
{
	Intensity = 0.f;
	PassScale = 1.f;
	Flash = 0.f;
	PreviousValue = -1.f;

	for (const auto& ProfileSound : Sounds)
	{
		ProfileSound->Stop();
	}
}

const char* ActorStateEffectProfile::GetSourceName(EActorStateEffectSource SourceType)
{
	static const char* const SourceNames[ActorStateEffectSourceCount] =
	{
		"power",
		"health",
		"bleeding",
		"radiation",
		"psy_health",
		"satiety",
		"thirst",
		"alcohol",
		"sleepiness",
		"intoxication",
		"weight",
		"radiation_exposure",
	};

	const u32 Index = u32(SourceType);
	return Index < ActorStateEffectSourceCount ? SourceNames[Index] : "";
}

EActorStateEffectSource ActorStateEffectProfile::ParseSource(const char* Name)
{
	for (u32 Index = 0; Index < ActorStateEffectSourceCount; ++Index)
	{
		const EActorStateEffectSource SourceType = EActorStateEffectSource(Index);
		if (0 == xr_strcmp(Name, GetSourceName(SourceType)))
		{
			return SourceType;
		}
	}

	return EActorStateEffectSource::Invalid;
}

float ActorStateEffectProfile::ReadSource(CActor& Actor, EActorStateEffectSource SourceType)
{
	CActorCondition& Conditions = Actor.conditions();

	switch (SourceType)
	{
		case EActorStateEffectSource::Power:
			return Conditions.GetPower();
		case EActorStateEffectSource::Health:
			return Conditions.GetHealth();
		case EActorStateEffectSource::Bleeding:
			return clampr(Conditions.BleedingSpeed(), 0.f, 1.f);
		case EActorStateEffectSource::Radiation:
			return Conditions.GetRadiation();
		case EActorStateEffectSource::PsyHealth:
			return Conditions.GetPsyHealth();
		case EActorStateEffectSource::Satiety:
			return Conditions.GetSatiety();
		case EActorStateEffectSource::Thirst:
			return Conditions.GetThirst();
		case EActorStateEffectSource::Alcohol:
			return Conditions.GetAlcohol();
		case EActorStateEffectSource::Sleepiness:
			return Conditions.GetSleepiness();
		case EActorStateEffectSource::Intoxication:
			return Conditions.GetIntoxication();
		case EActorStateEffectSource::Weight:
		{
			const float MaxWeight = Actor.MaxCarryWeight();
			return MaxWeight > EPS_L ? clampr(Actor.inventory().TotalWeight() / MaxWeight, 0.f, 2.f) : 0.f;
		}
		default:
			return 0.f;
	}
}

Fvector4 ActorStateEffectProfile::ReadParam(const shared_str& PassSection, const char* Key)
{
	Fvector4 Result{};
	const char* Value = READ_IF_EXISTS(pSettings, r_string, PassSection, Key, nullptr);
	if (Value && Value[0])
	{
		sscanf(Value, "%f,%f,%f,%f", &Result.x, &Result.y, &Result.z, &Result.w);
	}
	return Result;
}

void ActorStateEffectProfile::LoadPasses()
{
	const char* PassList = READ_IF_EXISTS(pSettings, r_string, Section, "shaders", nullptr);
	if (!PassList || !PassList[0])
	{
		return;
	}

	const int PassCount = _GetItemCount(PassList);
	for (int PassIndex = 0; PassIndex < PassCount; ++PassIndex)
	{
		string256 PassName;
		_GetItem(PassList, PassIndex, PassName);
		if (!pSettings->section_exist(PassName))
		{
			Msg("! [ActorStateEffects] Shader pass section [%s] from [%s] is missing", PassName, Section.c_str());
			continue;
		}

		const char* ShaderName = READ_IF_EXISTS(pSettings, r_string, PassName, "shader", nullptr);
		if (!ShaderName || !ShaderName[0])
		{
			Msg("! [ActorStateEffects] Shader pass [%s] has no 'shader' key", PassName);
			continue;
		}

		ShaderPass& Pass = Passes.emplace_back();
		Pass.Section = PassName;
		Pass.Shader = ShaderName;
		Pass.Textures = READ_IF_EXISTS(pSettings, r_string, PassName, "textures", "");
		Pass.Order = READ_IF_EXISTS(pSettings, r_s32, PassName, "order", 0);

		for (u32 ParamIndex = 0; ParamIndex < ScreenEffectPass::MaxParams; ++ParamIndex)
		{
			string32 Key;
			xr_sprintf(Key, "param%u", ParamIndex);
			if (pSettings->line_exist(Pass.Section, Key))
			{
				Pass.Params[ParamIndex] = ReadParam(Pass.Section, Key);
				Pass.ParamCount = ParamIndex + 1;
			}
		}
	}
}

void ActorStateEffectProfile::LoadSounds()
{
	const char* SoundList = READ_IF_EXISTS(pSettings, r_string, Section, "sounds", nullptr);
	if (!SoundList || !SoundList[0])
	{
		return;
	}

	const int SoundCount = _GetItemCount(SoundList);
	for (int SoundIndex = 0; SoundIndex < SoundCount; ++SoundIndex)
	{
		string256 SoundSection;
		_GetItem(SoundList, SoundIndex, SoundSection);
		if (!pSettings->section_exist(SoundSection))
		{
			Msg("! [ActorStateEffects] Sound section [%s] from [%s] is missing", SoundSection, Section.c_str());
			continue;
		}

		auto ProfileSound = xr_make_unique<ActorStateEffectSound>(shared_str(SoundSection));
		if (ProfileSound->IsValid())
		{
			Sounds.push_back(std::move(ProfileSound));
		}
	}
}

void ActorStateEffectProfile::LoadReplaces()
{
	const char* ReplaceList = READ_IF_EXISTS(pSettings, r_string, Section, "replaces", nullptr);
	if (!ReplaceList || !ReplaceList[0])
	{
		return;
	}

	static const std::pair<const char*, EAuraPostEffectType> AuraNames[] =
	{
		{ "zone_fire", EAuraPostEffectType::Fire },
		{ "zone_radiation", EAuraPostEffectType::Radiation },
		{ "zone_psi", EAuraPostEffectType::Psi },
		{ "zone_chemical", EAuraPostEffectType::Chemical },
		{ "zone_gravity", EAuraPostEffectType::Gravity },
	};

	static const std::pair<const char*, EActorLegacyEffect> LegacyNames[] =
	{
		{ "heavy_blood", EActorLegacyEffect::HeavyBlood },
		{ "heavy_breath", EActorLegacyEffect::HeavyBreath },
		{ "intoxication_pp", EActorLegacyEffect::IntoxicationPostprocess },
		{ "thirst_pp", EActorLegacyEffect::ThirstPostprocess },
	};

	const int ReplaceCount = _GetItemCount(ReplaceList);
	for (int ReplaceIndex = 0; ReplaceIndex < ReplaceCount; ++ReplaceIndex)
	{
		string128 ReplaceName;
		_GetItem(ReplaceList, ReplaceIndex, ReplaceName);

		bool Known = false;
		for (const auto& [AuraName, AuraType] : AuraNames)
		{
			if (0 == xr_strcmp(ReplaceName, AuraName))
			{
				ReplacedAuras |= 1u << u32(AuraType);
				Known = true;
				break;
			}
		}

		for (const auto& [LegacyName, LegacyType] : LegacyNames)
		{
			if (!Known && 0 == xr_strcmp(ReplaceName, LegacyName))
			{
				ReplacedLegacy |= 1u << u32(LegacyType);
				Known = true;
			}
		}

		if (!Known)
		{
			Msg("! [ActorStateEffects] Profile [%s] has unknown replaces entry [%s]", Section.c_str(), ReplaceName);
		}
	}
}

float ActorStateEffectProfile::CalculateTarget(float Value) const
{
	const float Range = Full - Start;
	float Factor = 0.f;

	if (std::abs(Range) > EPS_L)
	{
		Factor = clampr((Value - Start) / Range, 0.f, 1.f);
	}
	else
	{
		Factor = Value >= Start ? 1.f : 0.f;
	}

	if (Smooth)
	{
		Factor = Factor * Factor * (3.f - 2.f * Factor);
	}

	if (!fsimilar(CurvePower, 1.f))
	{
		Factor = std::pow(Factor, CurvePower);
	}

	return Factor;
}
