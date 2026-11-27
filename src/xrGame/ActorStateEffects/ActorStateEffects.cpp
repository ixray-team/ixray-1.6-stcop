#include "StdAfx.h"
#include "ActorStateEffects.h"
#include "ActorStateEffectProfile.h"

#include "../Actor.h"
#include "../ActorCondition.h"
#include "../CActorAuraPostEffectsBalancer.h"
#include "../../xrEngine/IGame_Persistent.h"

int g_ActorFx = 1;

ActorStateEffects::ActorStateEffects()
{
	Load();
}

ActorStateEffects::~ActorStateEffects()
{
	Reset();
}

void ActorStateEffects::Load()
{
	constexpr const char* RootSection = "actor_state_effects";
	if (!pSettings->section_exist(RootSection))
	{
		return;
	}

	Enabled = READ_IF_EXISTS(pSettings, r_bool, RootSection, "enabled", false);
	if (!Enabled)
	{
		return;
	}

	const char* ProfileList = READ_IF_EXISTS(pSettings, r_string, RootSection, "profiles", nullptr);
	if (!ProfileList || !ProfileList[0])
	{
		return;
	}

	const int ProfileCount = _GetItemCount(ProfileList);
	for (int ProfileIndex = 0; ProfileIndex < ProfileCount; ++ProfileIndex)
	{
		if (Profiles.size() >= MaxProfiles)
		{
			Msg("! [ActorStateEffects] Profile limit %u reached, the rest are ignored", MaxProfiles);
			break;
		}

		string256 ProfileName;
		_GetItem(ProfileList, ProfileIndex, ProfileName);

		auto Profile = xr_make_unique<ActorStateEffectProfile>(shared_str(ProfileName));
		if (!Profile->IsValid())
		{
			continue;
		}

		ReplacedAuras |= Profile->GetReplacedAuras();
		ReplacedLegacy |= Profile->GetReplacedLegacy();
		Profiles.push_back(std::move(Profile));
	}

	SortPasses();

	Msg("* [ActorStateEffects] Loaded %u profiles", u32(Profiles.size()));
}

void ActorStateEffects::SortPasses()
{
	for (const auto& Profile : Profiles)
	{
		for (const ActorStateEffectProfile::ShaderPass& Pass : Profile->GetPasses())
		{
			OrderedPasses.push_back({ Profile.get(), &Pass });
		}
	}

	std::stable_sort(OrderedPasses.begin(), OrderedPasses.end(), [](const PassRef& Left, const PassRef& Right)
	{
		return Left.Pass->Order < Right.Pass->Order;
	});
}

void ActorStateEffects::Update(CActor& Actor, float DeltaTime)
{
	ScreenEffectParams& Output = g_ScreenEffects;
	Output.PassCount = 0;

	if (!Enabled || Profiles.empty())
	{
		return;
	}

	if (!g_ActorFx)
	{
		Reset();
		return;
	}

	Running = true;

	UpdateSources(Actor, DeltaTime);

	if (DeltaTime > EPS_S)
	{
		GeigerFlash *= std::exp(-DeltaTime / GeigerFlashDecay);
	}

	const bool Alive = Actor.g_Alive();
	for (const auto& Profile : Profiles)
	{
		Profile->Update(Actor, SourceValues, DeltaTime, Alive);
	}

	WritePasses();
}

void ActorStateEffects::UpdateSources(CActor& Actor, float DeltaTime)
{
	for (u32 Index = 0; Index < ActorStateEffectSourceCount; ++Index)
	{
		SourceValues[Index] = ActorStateEffectProfile::ReadSource(Actor, EActorStateEffectSource(Index));
	}

	const float Radiation = Actor.conditions().GetRadiation();
	if (PreviousRadiation < 0.f)
	{
		PreviousRadiation = Radiation;
	}

	if (DeltaTime > EPS_S)
	{
		const float Rate = std::max(Radiation - PreviousRadiation, 0.f) / DeltaTime;
		const float Blend = 1.f - std::exp(-DeltaTime / RadiationExposureSmoothing);
		RadiationExposure += (Rate - RadiationExposure) * Blend;
		PreviousRadiation = Radiation;
	}

	SourceValues[u32(EActorStateEffectSource::RadiationExposure)] = RadiationExposure;
}

bool ActorStateEffects::IsAuraReplaced(EAuraPostEffectType AuraType) const
{
	return Enabled && g_ActorFx && (ReplacedAuras & (1u << u32(AuraType))) != 0;
}

void ActorStateEffects::OnGeigerClick(float Strength)
{
	GeigerFlash = std::max(GeigerFlash, clampr(Strength, 0.f, 1.f));
}

bool ActorStateEffects::IsLegacyReplaced(EActorLegacyEffect Effect) const
{
	return Enabled && g_ActorFx && (ReplacedLegacy & (1u << u32(Effect))) != 0;
}

void ActorStateEffects::WritePasses()
{
	ScreenEffectParams& Output = g_ScreenEffects;
	u32 Count = 0;

	for (const PassRef& Ref : OrderedPasses)
	{
		const float Intensity = Ref.Profile->GetIntensity();
		if (Intensity < EPS_L)
		{
			continue;
		}

		if (Count == ScreenEffectParams::MaxPasses)
		{
			if (!PassLimitReported)
			{
				Msg("! [ActorStateEffects] More than %u shader passes are active, the rest are skipped", ScreenEffectParams::MaxPasses);
				PassLimitReported = true;
			}
			break;
		}

		const ActorStateEffectProfile::ShaderPass& Source = *Ref.Pass;
		ScreenEffectPass& Target = Output.Passes[Count++];

		Target.Name = Source.Section;
		Target.Shader = Source.Shader;
		Target.Textures = Source.Textures;
		Target.Intensity = Intensity;
		Target.Pulse = Ref.Profile->GetPulsePhase();
		Target.Flash = Ref.Profile->UsesGeigerFlash() ? GeigerFlash : 0.f;
		Target.ParamCount = Source.ParamCount;
		std::copy_n(Source.Params, Source.ParamCount, Target.Params);
	}

	Output.PassCount = Count;
}

void ActorStateEffects::Reset()
{
	g_ScreenEffects.PassCount = 0;
	PreviousRadiation = -1.f;
	RadiationExposure = 0.f;
	GeigerFlash = 0.f;

	if (!Running)
	{
		return;
	}

	for (const auto& Profile : Profiles)
	{
		Profile->Stop();
	}

	Running = false;
}

void ActorStateEffects::Dump() const
{
	Msg("* [ActorStateEffects] enabled=%d user=%d profiles=%u", Enabled ? 1 : 0, g_ActorFx, u32(Profiles.size()));
	for (const auto& Profile : Profiles)
	{
		Msg("*   [%s] intensity=%.3f passes=%u", Profile->GetSection().c_str(), Profile->GetIntensity(), u32(Profile->GetPasses().size()));
	}

	for (u32 Index = 0; Index < ActorStateEffectSourceCount; ++Index)
	{
		Msg("*   source %s=%.5f", ActorStateEffectProfile::GetSourceName(EActorStateEffectSource(Index)), SourceValues[Index]);
	}

	const ScreenEffectParams& Output = g_ScreenEffects;
	for (u32 Index = 0; Index < Output.PassCount; ++Index)
	{
		const ScreenEffectPass& Pass = Output.Passes[Index];
		Msg("*   pass %u: [%s] shader=%s intensity=%.3f", Index, Pass.Name.c_str(), Pass.Shader.c_str(), Pass.Intensity);
	}
}
