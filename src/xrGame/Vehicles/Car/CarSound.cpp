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
#include "Actor.h"
#include "PHSoundPlayer.h"
#include "../Include/xrRender/Kinematics.h"
#include "PHWorld.h"
#include "../xrEngine/CameraBase.h"
#include "../xrEngine/GameMtlLib.h"
#include "../xrEngine/bone.h"
#include "../xrSound/New/SoundMixerInternal.h"

namespace CarCabinSound
{
	u32 ImpactFlags(CCar* Car)
	{
		auto* Driver = Car ? Car->OwnerActor() : nullptr;
		return Driver && Driver->IsMyCamera() ? u32(sm_NoCarFactor | sm_NoOCC) : 0u;
	}

	u32 ImpactFlags(IPhysicsShellHolder* Source)
	{
		if (!Source || !CPhysicsShellHolder::IsAlive(Source))
		{
			return 0;
		}
		auto* Holder = smart_cast<CPhysicsShellHolder*>(Source);
		return ImpactFlags(smart_cast<CCar*>(Holder));
	}
}

constexpr float CarDeferredStopFade = 0.1f;
constexpr u32 IdleStartFadeDurationMs = 500;
constexpr float MaxEngineStartDelayMs = 10000.f;
// After a suspension sound starts, no wheel may start another one for this
// long, so left and right hitting the limit together still sound like one knock.
constexpr float SuspensionSoundTimeout = 0.3f;
constexpr float SuspensionBaseGain = 0.5f;

constexpr float ExhaustsSoundCutoffDefaultHz = 300.f;
constexpr float ExhaustsSoundCutoffMinHz = 60.f;
constexpr float ExhaustsSoundCutoffMaxHz = 2000.f;
constexpr float ExhaustsSoundFilterQ = 0.70710678f;
constexpr float ExhaustsSoundFilterSlope = 24.f;
constexpr float ExhaustsSoundSplitGain = 0.70710678f;

static void SetBiquadParams(ref_sound& Sound, SoundShaderType Type, float CutoffHz)
{
	Sound.set_shader_param(Type, "cutoff", CutoffHz);
	Sound.set_shader_param(Type, "q", ExhaustsSoundFilterQ);
	Sound.set_shader_param(Type, "slope", ExhaustsSoundFilterSlope);
}

static void SetFilter(ref_sound& Sound, bool& Attached, SoundShaderType Type, float CutoffHz, bool Enabled)
{
	if (!Sound._p || Sound.slot() == 0)
		return;

	if (Enabled)
	{
		if (!Attached)
		{
			Sound.add_shader(Type);
			SetBiquadParams(Sound, Type, CutoffHz);
			Attached = true;
		}
	}
	else if (Attached)
	{
		Sound.remove_shader(Type);
		Attached = false;
	}
}

// Loads a [car_sound] key holding either one path or a comma-separated list
// of variants. Later entries may omit the folder, e.g. "car\gear1, gear2":
// they inherit the folder of the first entry.
static void LoadCarSoundList(CInifile* ini, const char* Key, xr_vector<ref_sound>& Sounds, bool IgnoreBusShaders)
{
	if (!ini->line_exist("car_sound", Key) || !Sounds.empty())
		return;

	const xr_vector<xr_string> Names = xr_string(ini->r_string("car_sound", Key)).Split(',');
	Sounds.reserve(Names.size());

	xr_string Folder;
	for (const xr_string& RawName : Names)
	{
		xr_string Name = RawName.Trim();
		if (Name.empty())
			continue;

		const size_t Separator = Name.find_last_of("\\/");
		if (Folder.empty())
		{
			if (Separator != xr_string::npos)
				Folder = Name.substr(0, Separator + 1);
		}
		else if (Separator == xr_string::npos)
		{
			Name.insert(0, Folder.c_str());
		}

		ref_sound& Sound = Sounds.emplace_back();
		Sound.create(Name.c_str(), st_Effect, sg_SourceType);
		if (IgnoreBusShaders)
			Sound.set_ignore_bus_shaders(true);
	}
}

CCar::SCarSound::SCarSound(CCar* car)
{
	volume = 1.f;
	engine_start_delay = 0;
	time_state_start = 0;
	eCarSound = sndOff;
	pcar = car;
	relative_pos.set(0.f, 0.5f, -1.f);
	relative_engine_pos.set(0.f, 0.5f, -1.f);
	//relative_engine_exhaust_pos.set(0.f, 0.5f, -1.f);
}

CCar::SCarSound::~SCarSound()
{
	
}

void CCar::SCarSound::SExhaustsSoundPosition::Init(const ref_sound& EnginePrimary, const ref_sound& IdlePrimary, const ref_sound& DecelPrimary, const ref_sound& HeavyPrimary, const ref_sound& EngineStartPrimary, const ref_sound& EngineStopPrimary)
{
	Enabled = true;
	if (!Engine._p && EnginePrimary._p)
		Engine.clone(EnginePrimary, st_Effect, sg_SourceType);
	if (!Idle._p && IdlePrimary._p)
		Idle.clone(IdlePrimary, st_Effect, sg_SourceType);
	if (!Decel._p && DecelPrimary._p)
		Decel.clone(DecelPrimary, st_Effect, sg_SourceType);
	if (!Heavy._p && HeavyPrimary._p)
		Heavy.clone(HeavyPrimary, st_Effect, sg_SourceType);
	if (!EngineStart._p && EngineStartPrimary._p)
		EngineStart.clone(EngineStartPrimary, st_Effect, sg_SourceType);
	if (!EngineStop._p && EngineStopPrimary._p)
		EngineStop.clone(EngineStopPrimary, st_Effect, sg_SourceType);
}

void CCar::SCarSound::SExhaustsSoundPosition::ResolvePosition(CCar* Car)
{
	if (PositionResolved || !Enabled)
		return;

	IKinematics* Kinematics = Car->Visual() ? smart_cast<IKinematics*>(Car->Visual()) : nullptr;
	if (Kinematics == nullptr || Car->m_exhausts.empty())
		return;

	Fvector Sum{};
	u32 Count = 0;
	const u16 BoneCount = Kinematics->LL_BoneCount();
	for (const CCar::SExhaust& Exhaust : Car->m_exhausts)
	{
		const u16 BoneId = Exhaust.bone_id;
		if (BoneId == BI_NONE || BoneId >= BoneCount)
			continue;
		Sum.add(Kinematics->LL_GetBoneInstance(BoneId).mTransform.c);
		++Count;
	}

	PositionResolved = true;
	if (Count == 0)
		return;

	const float InvCount = 1.f / float(Count);
	LocalPosition.set(Sum.x * InvCount, Sum.y * InvCount, Sum.z * InvCount);
	HasPosition = true;
}

void CCar::SCarSound::SExhaustsSoundPosition::Destroy()
{
	Engine.destroy();
	Idle.destroy();
	Decel.destroy();
	Heavy.destroy();
	EngineStart.destroy();
	EngineStop.destroy();
	EngineFilter = SFilterState{};
	IdleFilter = SFilterState{};
	DecelFilter = SFilterState{};
	HeavyFilter = SFilterState{};
	EngineStartFilter = SFilterState{};
	EngineStopFilter = SFilterState{};
	Enabled = false;
	Inverted = false;
	PositionResolved = false;
	HasPosition = false;
	LocalPosition.set(0.f, 0.f, 0.f);
}

void CCar::SCarSound::Init()
{
	ResetIdleStartFade();
	IKinematics* Kinematics = pcar->Visual() ? smart_cast<IKinematics*>(pcar->Visual()) : nullptr;
	if (Kinematics == nullptr)
	{
		eCarSound = sndOff;
		return;
	}

	CInifile* ini = Kinematics->LL_UserData();
	if (ini && ini->section_exist("car_sound"))
	{
		if (ini->line_exist("car_sound", "snd_volume"))
		{
			volume = ini->r_float("car_sound", "snd_volume");
			if (!std::isfinite(volume))
				volume = 1.f;
			clamp(volume, 0.f, 4.f);
		}

		if (!snd_engine._p && ini->line_exist("car_sound", "snd_name"))
		{
			snd_engine.create(ini->r_string("car_sound", "snd_name"), st_Effect, sg_SourceType);
			pcar->m_sound = true;
		}

		if (!snd_engine_start._p && ini->line_exist("car_sound", "engine_start"))
			snd_engine_start.create(ini->r_string("car_sound", "engine_start"), st_Effect, sg_SourceType);

		if (!snd_engine_stop._p && ini->line_exist("car_sound", "engine_stop"))
			snd_engine_stop.create(ini->r_string("car_sound", "engine_stop"), st_Effect, sg_SourceType);

		const float fengine_start_delay = ini->read_if_exists<float>("car_sound", "engine_sound_start_dellay", 0.25f);
		float engine_start_length = 0.f;
		if (snd_engine_start._p)
		{
			engine_start_length = snd_engine_start.get_length_sec();
			if (!(engine_start_length > 0.f) && snd_engine_start._p->fn_attached[0].size())
			{
				engine_start_length = XRay::Sound::Mixer::GetDuration(snd_engine_start._p->fn_attached[0].c_str());
			}
		}

		float StartDelay = (snd_engine_start._p ? engine_start_length * 1000.f : 1.f) * fengine_start_delay;
		if (!std::isfinite(StartDelay) || StartDelay < 0.f)
			StartDelay = 0.f;

		// A stale or corrupted sound duration must not keep the engine in the
		// starter state forever.
		engine_start_delay = iFloor(std::min(StartDelay, MaxEngineStartDelayMs));

		if (ini->line_exist("car_sound", "relative_pos"))
			relative_pos.set(ini->r_fvector3("car_sound", "relative_pos"));

		if (ini->line_exist("car_sound", "relative_engine_pos"))
		{
			relative_engine_pos.set(ini->r_fvector3("car_sound", "relative_engine_pos"));
			RelativeEnginePositionSet = true;
		}
		else
		{
			relative_engine_pos.set(relative_pos);
			RelativeEnginePositionSet = false;
		}

		//if (ini->line_exist("car_sound", "relative_engine_exhaust_pos"))
		//	relative_engine_exhaust_pos.set(ini->r_fvector3("car_sound", "relative_engine_exhaust_pos"));
		//else
		//	relative_engine_exhaust_pos.set(ini->r_fvector3("car_sound", "relative_pos"));

		// Gearbox clicks and the light switch lever are not muffled in the cabin;
		// the suspension knock is heard through the body and follows the usual
		// car sound bus.
		LoadCarSoundList(ini, "transmission_switch", snd_transmission, true);
		LoadCarSoundList(ini, "suspension_sound", snd_suspension, false);
		SuspensionImpacts.resize(snd_suspension.size());
		LoadCarSoundList(ini, "lights_sound", snd_lights, true);
		LoadCarSoundList(ini, "light_break_sound", LightBreakSounds, false);

		if (!snd_gas._p && ini->line_exist("car_sound", "gas_sound"))
		{
			snd_gas.create(ini->r_string("car_sound", "gas_sound"), st_Effect, sg_SourceType);
			pcar->m_sound = true;
		}

		if (!snd_brake_release._p && ini->line_exist("car_sound", "brake_release_sound"))
			snd_brake_release.create(ini->r_string("car_sound", "brake_release_sound"), st_Effect, sg_SourceType);

		if (!snd_valve._p && ini->line_exist("car_sound", "valve_sound"))
			snd_valve.create(ini->r_string("car_sound", "valve_sound"), st_Effect, sg_SourceType);

		if (!snd_turbo._p && ini->line_exist("car_sound", "turbo_sound"))
		{
			snd_turbo.create(ini->r_string("car_sound", "turbo_sound"), st_Effect, sg_SourceType);
			pcar->m_sound = true;
		}

		if (!snd_limiter._p && ini->line_exist("car_sound", "limiter_sound"))
		{
			snd_limiter.create(ini->r_string("car_sound", "limiter_sound"), st_Effect, sg_SourceType);
			pcar->m_sound = true;
		}

		if (!snd_idle._p && ini->line_exist("car_sound", "idle_sound"))
		{
			snd_idle.create(ini->r_string("car_sound", "idle_sound"), st_Effect, sg_SourceType);
			pcar->m_sound = true;
		}

		if (!snd_engine_decel._p && ini->line_exist("car_sound", "decel_sound"))
		{
			snd_engine_decel.create(ini->r_string("car_sound", "decel_sound"), st_Effect, sg_SourceType);
			pcar->m_sound = true;
		}

		if (!snd_engine_heavy._p && ini->line_exist("car_sound", "heavy_sound"))
		{
			snd_engine_heavy.create(ini->r_string("car_sound", "heavy_sound"), st_Effect, sg_SourceType);
			pcar->m_sound = true;
		}

		if (!snd_blower._p && ini->line_exist("car_sound", "blower_sound"))
		{
			snd_blower.create(ini->r_string("car_sound", "blower_sound"), st_Effect, sg_SourceType);
		pcar->m_sound = true;
		}

		if (pcar->m_nitro)
		{
			if (!snd_nitro._p && ini->line_exist("car_sound", "nitro_sound"))
			{
				snd_nitro.create(ini->r_string("car_sound", "nitro_sound"), st_Effect, sg_SourceType);
				snd_nitro.set_ignore_bus_shaders(true);
			}

			if (!snd_nitro_stop._p && ini->line_exist("car_sound", "nitro_stop"))
			{
				snd_nitro_stop.create(ini->r_string("car_sound", "nitro_stop"), st_Effect, sg_SourceType);
				snd_nitro_stop.set_ignore_bus_shaders(true);
			}

			if (!snd_nitro_start._p && ini->line_exist("car_sound", "nitro_start"))
			{
				snd_nitro_start.create(ini->r_string("car_sound", "nitro_start"), st_Effect, sg_SourceType);
				snd_nitro_start.set_ignore_bus_shaders(true);
			}

			pcar->m_sound = true;
		}

		if (!snd_whine._p && ini->line_exist("car_sound", "whine_sound"))
		{
			snd_whine.create(ini->r_string("car_sound", "whine_sound"), st_Effect, sg_SourceType);
			snd_whine.set_ignore_bus_shaders(true);
		}

		if (!snd_whine_reverse._p && ini->line_exist("car_sound", "whine_reverse_sound"))
		{
			snd_whine_reverse.create(ini->r_string("car_sound", "whine_reverse_sound"), st_Effect, sg_SourceType);
			snd_whine_reverse.set_ignore_bus_shaders(true);
		}

		if (!snd_horn._p && ini->line_exist("car_sound", "horn_sound"))
			snd_horn.create(ini->r_string("car_sound", "horn_sound"), st_Effect, sg_SourceType);

		if (!snd_pop._p && ini->line_exist("car_sound", "pop_sound"))
			snd_pop.create(ini->r_string("car_sound", "pop_sound"), st_Effect, sg_SourceType);

		if (!snd_fire._p && ini->line_exist("car_sound", "fire_sound"))
			snd_fire.create(ini->r_string("car_sound", "fire_sound"), st_Effect, sg_SourceType);

		//if (!snd_engine_exhaust._p && ini->line_exist("car_sound", "snd_name_exhaust"))
		//{
		//	snd_engine_exhaust.create(ini->r_string("car_sound", "snd_name_exhaust"), st_Effect, sg_SourceType);
		//	pcar->m_exhaust_sound = true;
		//}
		//
		//if (!snd_limiter_exhaust._p && ini->line_exist("car_sound", "limiter_sound_exhaust"))
		//{
		//	snd_limiter_exhaust.create(ini->r_string("car_sound", "limiter_sound_exhaust"), st_Effect, sg_SourceType);
		//	pcar->m_exhaust_sound = true;
		//}
		//
		//if (!snd_idle_exhaust._p && ini->line_exist("car_sound", "idle_sound_exhaust"))
		//{
		//	snd_idle_exhaust.create(ini->r_string("car_sound", "idle_sound_exhaust"), st_Effect, sg_SourceType);
		//	pcar->m_exhaust_sound = true;
		//}
		//
		//if (!snd_engine_decel_exhaust._p && ini->line_exist("car_sound", "decel_sound_exhaust"))
		//{
		//	snd_engine_decel_exhaust.create(ini->r_string("car_sound", "decel_sound_exhaust"), st_Effect, sg_SourceType);
		//	pcar->m_exhaust_sound = true;
		//}

		// Mirror the main engine loops and the start/stop one-shots from the
		// middle of the exhaust bones when the car config opts in.
		if (ini->read_if_exists<bool>("car_sound", "exhaust_sound", false))
		{
			const float RawCutoffHz = ini->read_if_exists<float>("car_sound", "exhaust_sound_cutoff", ExhaustsSoundCutoffDefaultHz);
			ExhaustsSoundPosition.Inverted = std::isfinite(RawCutoffHz) && RawCutoffHz < 0.f;
			float CutoffHz = ExhaustsSoundPosition.Inverted ? -RawCutoffHz : RawCutoffHz;
			if (!std::isfinite(CutoffHz) || CutoffHz <= 0.f)
				CutoffHz = ExhaustsSoundCutoffDefaultHz;
			ExhaustsSoundPosition.CutoffHz = std::clamp(CutoffHz, ExhaustsSoundCutoffMinHz, ExhaustsSoundCutoffMaxHz);

			ExhaustsSoundPosition.Init(snd_engine, snd_idle, snd_engine_decel, snd_engine_heavy, snd_engine_start, snd_engine_stop);
		}

	}
	//else
	//{
	//	Msg("! Car doesn't contain sound params");
	//}
	eCarSound = sndOff;
	if (pcar->b_engine_on)
		Drive();
}
void CCar::SCarSound::SetSoundPosition(ref_sound &snd)
{
	VERIFY(!physics_world()->Processing());
	if (snd._p && snd.is_playing())
	{
		Fvector pos;
		pcar->XFORM().transform_tiny(pos,relative_pos);
		snd.set_position		(pos);
	}
}

void CCar::SCarSound::SetEngineSoundPosition(ref_sound& snd)
{
	VERIFY(!physics_world()->Processing());
	if (snd._p && snd.is_playing())
	{
		Fvector pos;
		pcar->XFORM().transform_tiny(pos, relative_engine_pos);
		snd.set_position(pos);
	}
}

void CCar::SCarSound::UpdateEngineVoiceFilters(ref_sound& Sound, ref_sound& Exhaust, SExhaustsSoundPosition::SFilterState& Filter)
{
	const bool CopyActive = ExhaustsSoundPosition.IsActive() && Exhaust._p && Exhaust.is_playing();
	if (CopyActive)
	{
		if (ExhaustsSoundPosition.Inverted)
		{
			SetFilter(Exhaust, Filter.ExhaustHighPass, SoundShaderType::HighPass, ExhaustsSoundPosition.CutoffHz, true);
			SetFilter(Exhaust, Filter.ExhaustLowPass, SoundShaderType::LowPass, ExhaustsSoundPosition.CutoffHz, false);
		}
		else
		{
			SetFilter(Exhaust, Filter.ExhaustLowPass, SoundShaderType::LowPass, ExhaustsSoundPosition.CutoffHz, true);
			SetFilter(Exhaust, Filter.ExhaustHighPass, SoundShaderType::HighPass, ExhaustsSoundPosition.CutoffHz, false);
		}
	}

	SetPrimaryVoiceFilters(Sound, Filter, CopyActive);
}

void CCar::SCarSound::SetPrimaryVoiceFilters(ref_sound& Sound, SExhaustsSoundPosition::SFilterState& Filter, bool Enabled)
{
	const bool Inverted = ExhaustsSoundPosition.Inverted;
	SetFilter(Sound, Filter.PrimaryHighPass, SoundShaderType::HighPass, ExhaustsSoundPosition.CutoffHz, Enabled && !Inverted);
	SetFilter(Sound, Filter.PrimaryLowPass, SoundShaderType::LowPass, ExhaustsSoundPosition.CutoffHz, Enabled && Inverted);
}

void CCar::SCarSound::PlayEngineLoop(ref_sound& Sound, ref_sound& Exhaust, SExhaustsSoundPosition::SFilterState& Filter)
{
	if (!Sound._p || Sound.is_playing())
		return;

	const bool HasCopy = ExhaustsSoundPosition.IsActive() && Exhaust._p;
	if (!HasCopy)
		SetPrimaryVoiceFilters(Sound, Filter, false);

	Sound.play(pcar, sm_Looped | sm_NoOCC);
	if (!Sound.is_playing())
		return;

	if (!HasCopy)
		return;

	Exhaust.play(pcar, sm_Looped | sm_NoOCC);
	if (Exhaust.is_playing())
	{
		Fvector Pos;
		pcar->XFORM().transform_tiny(Pos, ExhaustsSoundPosition.LocalPosition);
		Exhaust.set_position(Pos);
	}
	UpdateEngineVoiceFilters(Sound, Exhaust, Filter);
}

void CCar::SCarSound::PlayEngineOneShot(ref_sound& Sound, ref_sound& Exhaust, SExhaustsSoundPosition::SFilterState& Filter, float Volume, u32 Flags)
{
	if (!Sound._p)
		return;

	const bool HasCopy = ExhaustsSoundPosition.IsActive() && Exhaust._p;
	if (!HasCopy)
		SetPrimaryVoiceFilters(Sound, Filter, false);

	Sound.play(pcar, Flags);
	if (!Sound.is_playing())
		return;

	if (HasCopy)
	{
		Exhaust.play(pcar, Flags);
		if (Exhaust.is_playing())
		{
			Fvector Pos;
			pcar->XFORM().transform_tiny(Pos, ExhaustsSoundPosition.LocalPosition);
			Exhaust.set_position(Pos);
		}
	}
	SetEngineSoundPosition(Sound);

	UpdateEngineVoiceFilters(Sound, Exhaust, Filter);
	const bool CopyActive = HasCopy && Exhaust.is_playing();
	const float Gain = CopyActive ? Volume * ExhaustsSoundSplitGain : Volume;
	Sound.set_volume(Gain);
	if (CopyActive)
		Exhaust.set_volume(Gain);
}

void CCar::SCarSound::StopEngineVoice(ref_sound& Sound, ref_sound& Exhaust)
{
	if (Sound._p)
		Sound.stop_deffered(CarDeferredStopFade);
	if (Exhaust._p)
		Exhaust.stop_deffered(CarDeferredStopFade);
}

void CCar::SCarSound::StopStarterVoice()
{
	if ((snd_engine_start._p && snd_engine_start.is_playing()) ||
		(ExhaustsSoundPosition.EngineStart._p && ExhaustsSoundPosition.EngineStart.is_playing()))
	{
		StopEngineVoice(snd_engine_start, ExhaustsSoundPosition.EngineStart);
	}
}

void CCar::SCarSound::ResetIdleStartFade()
{
	IdleStartFadePending = false;
	IdleStartFadeActive = false;
	IdleStartFadeStartTime = 0;
}

float CCar::SCarSound::UpdateIdleStartFade(bool IdlePlaying)
{
	if (IdleStartFadePending)
	{
		if (!IdlePlaying)
			return 0.f;

		IdleStartFadePending = false;
		IdleStartFadeActive = true;
		IdleStartFadeStartTime = Device.dwTimeGlobal;
	}

	if (!IdleStartFadeActive)
		return 1.f;

	const u32 ElapsedMs = Device.dwTimeGlobal - IdleStartFadeStartTime;
	if (ElapsedMs >= IdleStartFadeDurationMs)
	{
		IdleStartFadeActive = false;
		return 1.f;
	}

	return float(ElapsedMs) / float(IdleStartFadeDurationMs);
}

void CCar::SCarSound::SetEngineLoopFrequency(ref_sound& Sound, ref_sound& Exhaust, float Frequency)
{
	Sound.set_frequency(Frequency);
	if (ExhaustsSoundPosition.IsActive() && Exhaust._p && Exhaust.is_playing())
		Exhaust.set_frequency(Frequency);
}

void CCar::SCarSound::SetEngineVoiceVolume(ref_sound& Sound, ref_sound& Exhaust, SExhaustsSoundPosition::SFilterState& Filter, float Volume)
{
	UpdateEngineVoiceFilters(Sound, Exhaust, Filter);

	const bool CopyActive = ExhaustsSoundPosition.IsActive() && Exhaust._p && Exhaust.is_playing();
	const float Gain = CopyActive ? Volume * ExhaustsSoundSplitGain : Volume;
	Sound.set_volume(Gain);
	if (CopyActive)
		Exhaust.set_volume(Gain);
}

void CCar::SCarSound::SetEngineVoicePosition(ref_sound& Sound, ref_sound& Exhaust)
{
	SetEngineSoundPosition(Sound);
	if (ExhaustsSoundPosition.IsActive() && Exhaust._p && Exhaust.is_playing())
	{
		Fvector Pos;
		pcar->XFORM().transform_tiny(Pos, ExhaustsSoundPosition.LocalPosition);
		Exhaust.set_position(Pos);
	}
}

void CCar::SCarSound::RecordSuspensionTravel(SWheel& Wheel, float Distance, const Fvector& LocalPos)
{
	if (snd_suspension.empty())
	{
		return;
	}

	const float Limit = Wheel.suspension_distance;
	const float Excess = Limit > EPS_L ? clampr((Distance - Limit) / Limit, 0.f, 1.f) : 0.f;
	const float Gain = SuspensionBaseGain + (1.f - SuspensionBaseGain) * Excess;
	const bool Entered = Wheel.SuspensionImpactId == 0;
	if (Entered)
	{
		Wheel.SuspensionImpactId = PendingSuspensionImpact.Id;
		if (Device.fTimeGlobal < LastSuspensionSoundTime + SuspensionSoundTimeout)
		{
			// Wheels loading together can deepen the same knock. Once they all rebound,
			// an unrelated hit during the cooldown must not raise its tail.
			const u64 ActiveId = SuspensionImpacts[LastSuspensionVariant].Id;
			const auto& Wheels = pcar->m_wheels_map;
			if (ActiveId != 0 && std::any_of(Wheels.begin(), Wheels.end(),
				[ActiveId](const auto& Entry) { return Entry.second.SuspensionImpactId == ActiveId; }))
			{
				Wheel.SuspensionImpactId = ActiveId;
			}
		}
	}

	// Keep peaks across physics substeps, even if a wheel rebounds before the sound update.
	if (Wheel.SuspensionImpactId == PendingSuspensionImpact.Id)
	{
		if (Gain > PendingSuspensionImpact.Peak)
		{
			PendingSuspensionImpact.Peak = Gain;
			PendingSuspensionImpact.LocalPos.set(0.f, LocalPos.y, LocalPos.z);
		}
		if (Entered)
		{
			pcar->PlaySoundEvent(SoundEventSuspension);
		}
		return;
	}
	for (auto& Impact : SuspensionImpacts)
	{
		if (Impact.Id == Wheel.SuspensionImpactId)
		{
			Impact.Peak = std::max(Impact.Peak, Gain);
			break;
		}
	}
}

void CCar::SCarSound::UpdateSuspensionSounds()
{
	for (size_t Index = 0; Index < SuspensionImpacts.size(); ++Index)
	{
		auto& Impact = SuspensionImpacts[Index];
		if (Impact.Id == 0)
		{
			continue;
		}
		ref_sound& Sound = snd_suspension[Index];
		if (!Sound.is_playing())
		{
			Impact.Id = 0;
			continue;
		}
		Fvector Pos;
		pcar->XFORM().transform_tiny(Pos, Impact.LocalPos);
		Sound.set_position(Pos);
		const float Volume = volume * Impact.Peak;
		if (Volume != Impact.AppliedVolume)
		{
			Sound.set_volume(Volume);
			Impact.AppliedVolume = Volume;
		}
	}
}

//void CCar::SCarSound::SetEngineExhaustSoundPosition(ref_sound& snd)
//{
//	VERIFY(!physics_world()->Processing());
//	if (snd._p && snd.is_playing())
//	{
//		Fvector pos;
//		pcar->XFORM().transform_tiny(pos, relative_engine_exhaust_pos);
//		snd.set_position(pos);
//	}
//}

void CCar::SCarSound::UpdateStarting()
{	
	VERIFY(!physics_world()->Processing());
	ExhaustsSoundPosition.ResolvePosition(pcar);
	SetEngineVoicePosition(snd_engine_start, ExhaustsSoundPosition.EngineStart);
	if ((snd_engine_stop._p && snd_engine_stop.is_playing()) || (ExhaustsSoundPosition.EngineStop._p && ExhaustsSoundPosition.EngineStop.is_playing()))
		StopEngineVoice(snd_engine_stop, ExhaustsSoundPosition.EngineStop);

	if (!pcar->b_engine_on)
	{
		// A failed start (including an attempt without fuel) plays the stop
		// sound right after engine_sound_start_dellay, without waiting for the
		// rest of the starter clip. A cancelled attempt must drop the starter
		// immediately instead of waiting for that delay.
		const bool AttemptTimeElapsed = time_state_start + engine_start_delay < Device.dwTimeGlobal;
		if (!pcar->b_starting || AttemptTimeElapsed)
		{
			pcar->b_starting = false;
			pcar->StopExhausts();
			Stop();
		}
		return;
	}

	if (time_state_start + engine_start_delay < Device.dwTimeGlobal)
	{
		PlayEngineLoop(snd_engine, ExhaustsSoundPosition.Engine, ExhaustsSoundPosition.EngineFilter);
		//turbo
		if (snd_turbo._p)
		{
			if (!snd_turbo.is_playing())
				snd_turbo.play(pcar, sm_Looped | sm_NoOCC);
		}
		//idle
		PlayEngineLoop(snd_idle, ExhaustsSoundPosition.Idle, ExhaustsSoundPosition.IdleFilter);
		//decel
		PlayEngineLoop(snd_engine_decel, ExhaustsSoundPosition.Decel, ExhaustsSoundPosition.DecelFilter);
		//heavy
		PlayEngineLoop(snd_engine_heavy, ExhaustsSoundPosition.Heavy, ExhaustsSoundPosition.HeavyFilter);
		//low
		if (snd_blower._p)
		{
			if (!snd_blower.is_playing())
				snd_blower.play(pcar, sm_Looped | sm_NoOCC);
		}
		//engine exhaust
		//if (snd_engine_exhaust._p)
		//{
		//	if (!snd_engine_exhaust.is_playing())
		//		snd_engine_exhaust.play(pcar, sm_Looped);
		//}
		////idle exhaust
		//if (snd_idle_exhaust._p)
		//{
		//	if (!snd_idle_exhaust.is_playing())
		//		snd_idle_exhaust.play(pcar, sm_Looped);
		//}
		////decel exhaust
		//if (snd_engine_decel_exhaust._p)
		//{
		//	if (!snd_engine_decel_exhaust.is_playing())
		//		snd_engine_decel_exhaust.play(pcar, sm_Looped);
		//}
	}
	UpdateDrive();
	if(snd_engine_start._p && !snd_engine_start.is_playing())Drive();
}

void CCar::SCarSound::UpdateStalling()
{
	VERIFY(!physics_world()->Processing());
	SetEngineVoicePosition(snd_engine_stop, ExhaustsSoundPosition.EngineStop);
	if(!snd_engine_stop._p || !snd_engine_stop.is_playing())SwitchOff();
}
void CCar::SCarSound::UpdateDrive()
{
	VERIFY(!physics_world()->Processing());
	ExhaustsSoundPosition.ResolvePosition(pcar);

	// UpdateStarting() is the usual place that starts the looped sounds, but a
	// running engine restored from a save skips the starter. Starting them here
	// also recovers if the first play happened while the sound was suspended
	// during level loading. During a normal start the starter sequence owns the
	// delay, so do not start the loops before engine_start_delay has elapsed.
	const bool EngineLoopsAllowed = pcar->b_engine_on &&
		(eCarSound != sndStarting || time_state_start + engine_start_delay < Device.dwTimeGlobal);
	if (EngineLoopsAllowed)
	{
		auto PlayLoop = [this](ref_sound& sound)
		{
			if (sound._p && !sound.is_playing())
				sound.play(pcar, sm_Looped | sm_NoOCC);
		};

		PlayEngineLoop(snd_engine, ExhaustsSoundPosition.Engine, ExhaustsSoundPosition.EngineFilter);
		PlayLoop(snd_turbo);
		PlayEngineLoop(snd_idle, ExhaustsSoundPosition.Idle, ExhaustsSoundPosition.IdleFilter);
		PlayEngineLoop(snd_engine_decel, ExhaustsSoundPosition.Decel, ExhaustsSoundPosition.DecelFilter);
		PlayEngineLoop(snd_engine_heavy, ExhaustsSoundPosition.Heavy, ExhaustsSoundPosition.HeavyFilter);
		PlayLoop(snd_blower);
	}

	if (pcar->m_sound)
	{
		float sound_torque = 0.f;
		if (pcar->m_sound_rpm)
			sound_torque = pcar->m_sound_rpm;
		else
			sound_torque = pcar->m_torque_rpm;
		if (!std::isfinite(sound_torque) || sound_torque <= EPS)
			sound_torque = 1.f;

		float state_change_up = pcar->m_sound_state_change_up;//3.2f;
		float state_change_down = pcar->m_sound_state_change_down;// 2.5f;
		float idle_state_change_up = pcar->m_sound_idle_change_up;// 12.f;
		float idle_state_change_down = pcar->m_sound_idle_change_down;// 0.5f;
		if (pcar->IsTransmissionSwitching())
			state_change_down *= pcar->m_sound_state_switch_factor;
		else
		{
			if (pcar->brp)
			{
				state_change_up *= 3.f;
				state_change_down *= 1.1f;
			}
		}

		float idle_rpm_change = 5.f;
		float lim_threshold = 0.005f;

		const SDriveFeedback Feedback = pcar->GetDriveFeedback();
		if (pcar->m_nitro_engage)
		{
			state_change_up *= 1.5f;
		}
		float vol = volume;
		if (pcar->IsTransmissionSwitching())
			vol *= pcar->m_transmission_switch_volume;

		//Msg("pcar->m_engine_rpm_scale %f", pcar->m_engine_rpm_scale);

		if (!pcar->m_engine_drive)
		{
			pcar->m_heavy_sound_boost += 10.f * Device.fTimeDelta;
			clamp(pcar->m_heavy_sound_boost, 0.f, 1.f);
		}
		//Msg("decel_sound_boost %f", pcar->m_heavy_sound_boost);


		pcar->m_engine_state_scale = pcar->m_engine_drive;
		if (pcar->m_engine_state_scale > pcar->m_engine_state_scale_last)
			pcar->m_engine_state_scale = pcar->m_engine_state_scale_last + state_change_up * Device.fTimeDelta;
		if (pcar->m_engine_state_scale < pcar->m_engine_state_scale_last)
			pcar->m_engine_state_scale = pcar->m_engine_state_scale_last - state_change_down * Device.fTimeDelta;

		pcar->m_idle_state_scale = pcar->m_engine_drive;
		if (pcar->m_idle_state_scale > pcar->m_idle_state_scale_last)
			pcar->m_idle_state_scale = pcar->m_idle_state_scale_last + idle_state_change_up *  Device.fTimeDelta;
		if (pcar->m_idle_state_scale < pcar->m_idle_state_scale_last)
			pcar->m_idle_state_scale = pcar->m_idle_state_scale_last - idle_state_change_down * Device.fTimeDelta;

		clamp(pcar->m_engine_state_scale, 0.f, 1.f);
		clamp(pcar->m_idle_state_scale, 0.f, 1.f);
		pcar->m_engine_state_scale_last = pcar->m_engine_state_scale;
		pcar->m_idle_state_scale_last = pcar->m_idle_state_scale;

		//Msg("engine state scale %f", sqrtf(pcar->m_engine_state_scale));

		pcar->m_engine_idle_volume_scale = 1.f - ((pcar->m_engine_rpm_scale - EPS) * idle_rpm_change);
		clamp(pcar->m_engine_idle_volume_scale, 0.f, 1.f);
		pcar->m_engine_idle_volume_scale -= pcar->m_idle_state_scale;
		clamp(pcar->m_engine_idle_volume_scale, 0.f, 1.f);

		//Msg("m_engine_idle_volume_scale %f", sqrtf(pcar->m_engine_idle_volume_scale));

		float state_vol = 1.f;
		float decel_vol = 1.f;
		float state_freq = 1.f;
		if (snd_engine_decel._p)
		{
			state_vol = sqrtf(pcar->m_engine_state_scale);
			decel_vol = sqrtf(1.f - pcar->m_engine_state_scale);
		}
		else
		{
			state_vol = pcar->m_engine_state_scale_min + (1.f - pcar->m_engine_state_scale_min) * sqrtf(pcar->m_engine_state_scale);
			state_freq = 0.7f + 0.3f * state_vol;
		}
		
		float idle_vol = 1.f;
		float idle_freq = 1.f;
		if (snd_idle._p)
		{
			idle_vol = sqrtf(1.f - pcar->m_engine_idle_volume_scale);
			SetEngineLoopFrequency(snd_idle, ExhaustsSoundPosition.Idle, 1.5f - 0.5f * sqrtf(pcar->m_engine_idle_volume_scale));
			const float IdleStartFade = UpdateIdleStartFade(EngineLoopsAllowed && snd_idle.is_playing());
			SetEngineVoiceVolume(snd_idle, ExhaustsSoundPosition.Idle, ExhaustsSoundPosition.IdleFilter, sqrtf(pcar->m_engine_idle_volume_scale) * volume * IdleStartFade);
			SetEngineVoicePosition(snd_idle, ExhaustsSoundPosition.Idle);
		}
		else
		{
			idle_vol = pcar->m_engine_idle_volume + (1.f - pcar->m_engine_idle_volume) * sqrtf(1.f - pcar->m_engine_idle_volume_scale);
			idle_freq = 0.5f + 0.5f * idle_vol;
		}

		float engine_lim_vol = 1.f;
		if (snd_limiter._p)
		{
			if (pcar->m_engine_drive && lim_threshold > 0.f)
			{
				pcar->m_limiter_volume = (pcar->m_engine_rpm_scale - (1.f - lim_threshold * 1.5f)) / lim_threshold;
				clamp(pcar->m_limiter_volume, 0.f, 1.f);
			}
			else
				pcar->m_limiter_volume = 0.f;

			// Keep the limiter loop alive at zero volume. Stopping it when the
			// threshold is not reached would fade the slot, and the next hit
			// would restart the loop, resetting its phase and gain in one block.
			if (pcar->m_limiter_volume > 0.f && !snd_limiter.is_playing())
				snd_limiter.play(pcar, sm_Looped | sm_NoOCC);

			if (snd_limiter.is_playing())
			{
				//Msg("m_limiter_volume %f", sqrtf(pcar->m_limiter_volume));
				snd_limiter.set_frequency(Feedback.Pitch);
				snd_limiter.set_volume(sqrtf(pcar->m_limiter_volume) * volume * Feedback.Volume);
				SetEngineSoundPosition(snd_limiter);
			}
			engine_lim_vol = 0.3f + (0.7f * sqrt(1.f - pcar->m_limiter_volume));
		}

		float delay = pcar->m_transmission_switch_delay;
		if (pcar->m_nitro_engage)
			delay *= pcar->m_nitro_switch_boost;

		float sound_rpm = pcar->m_current_rpm;
		if (pcar->IsTransmissionSwitching() && delay > 0.f)
		{
			float x = (Device.fTimeGlobal - pcar->m_transmission_switch_sound_time) * (1.f / delay);
			x = 0.5f * sinf(PI * x - PI * 0.5f) + 0.5f;
			clamp(x, 0.f, 1.f);
			//Msg("XXXXX %f", x);
			sound_rpm = pcar->m_transmission_switch_rpm - (pcar->m_transmission_switch_rpm - pcar->m_current_rpm) * x;
		}
		//Msg("sound rpm %f", sound_rpm);

		if (pcar->m_sound_switch_effect_type == 1 && pcar->m_sound_effect < pcar->m_sound_switch_effect_duration)
		{
			float trans = float(pcar->CurrentTransmission()) - 1.f;
			clamp(trans, 1.f, trans);
			trans = 1.f / trans;
			//("trans %f", trans);
			float y = 1.f + trans * pcar->m_sound_switch_effect_power * 0.01f * Random.randF(0.8f, 1.2f) * (pcar->m_sound_effect - pcar->m_sound_switch_effect_duration) * sinf(pcar->m_sound_effect);
			sound_rpm *= y;
			pcar->m_sound_effect += pcar->m_sound_switch_effect_speed * Feedback.Pitch * 25.f * Device.fTimeDelta;
			clamp(pcar->m_sound_effect, 0.f, pcar->m_sound_switch_effect_duration);
			//Msg("sound_effect %f", y);
		}

		float heavy = 1.f;
		if (snd_engine_heavy._p)
		{
			//if (pcar->m_engine_state_scale > 0.f || pcar->m_idle_state_scale > 0.f)
			//{
				pcar->m_heavy_sound_boost = (pcar->m_heavy_sound_boost - 1.5f * Device.fTimeDelta);
				clamp(pcar->m_heavy_sound_boost, 0.f, 1.f);
				float freq = (pcar->m_engine_heavy_constant + pcar->m_engine_heavy_rpm * (1.f - pcar->m_engine_rpm_scale) + pcar->m_engine_heavy_switch * pcar->m_heavy_sound_boost) * Feedback.Pitch;
				clamp(freq, 0.f, 1.f);
				pcar->m_engine_heavy = sqrtf(freq) * state_vol * idle_vol * engine_lim_vol;
				heavy = sqrtf(1.f - freq);
				//Msg("heavy %f", heavy);
			//}
			//else
			//	pcar->m_engine_heavy = 0.f;
		}

		pcar->m_engine_sound_scale_absolute = (pcar->m_engine_sound_scale_min + (0.5f * sound_rpm) / sound_torque) * pcar->m_engine_sound_scale_factor;
		if (!std::isfinite(pcar->m_engine_sound_scale_absolute))
			pcar->m_engine_sound_scale_absolute = pcar->m_engine_sound_scale_min;
		clamp(pcar->m_engine_sound_scale_absolute, pcar->m_engine_sound_scale_min, pcar->m_engine_sound_scale_max);
		pcar->m_engine_sound_scale = pcar->m_engine_sound_scale_absolute * state_freq * idle_freq;
		if (!std::isfinite(pcar->m_engine_sound_scale))
			pcar->m_engine_sound_scale = pcar->m_engine_sound_scale_min;
		pcar->m_engine_volume_scale = state_vol * idle_vol * engine_lim_vol * heavy;
		if (!std::isfinite(pcar->m_engine_volume_scale))
			pcar->m_engine_volume_scale = 0.f;
		clamp(pcar->m_engine_volume_scale, 0.f, 1.f);

		if (snd_engine._p)
		{
			const bool engine_can_play = pcar->m_engine_volume_scale > 0.f && (time_state_start + engine_start_delay < Device.dwTimeGlobal || eCarSound != sndStarting);

			if (engine_can_play)
				PlayEngineLoop(snd_engine, ExhaustsSoundPosition.Engine, ExhaustsSoundPosition.EngineFilter);

			// Keep the loop alive at idle; stopping it makes the mixer fade the
			// slot, so pressing gas again restores volume only after the fade.
			if (snd_engine.is_playing())
			{
				SetEngineLoopFrequency(snd_engine, ExhaustsSoundPosition.Engine, pcar->m_engine_sound_scale * Feedback.Pitch);
				SetEngineVoiceVolume(snd_engine, ExhaustsSoundPosition.Engine, ExhaustsSoundPosition.EngineFilter, engine_can_play ? pcar->m_engine_volume_scale * vol * Feedback.Volume : 0.f);
				SetEngineVoicePosition(snd_engine, ExhaustsSoundPosition.Engine);
			}
		}

		if (snd_engine_heavy._p)
		{
			// Keep the loop alive at zero volume: a deferred stop fades the
			// slot, and the next play resets its phase and gain in one block.
			if (pcar->m_engine_heavy > 0.f && (time_state_start + engine_start_delay < Device.dwTimeGlobal || eCarSound != sndStarting))
				PlayEngineLoop(snd_engine_heavy, ExhaustsSoundPosition.Heavy, ExhaustsSoundPosition.HeavyFilter);

			if (snd_engine_heavy.is_playing())
			{
				SetEngineLoopFrequency(snd_engine_heavy, ExhaustsSoundPosition.Heavy, pcar->m_engine_sound_scale * Feedback.Pitch);
				SetEngineVoiceVolume(snd_engine_heavy, ExhaustsSoundPosition.Heavy, ExhaustsSoundPosition.HeavyFilter, pcar->m_engine_heavy * vol * Feedback.Volume);
				SetEngineVoicePosition(snd_engine_heavy, ExhaustsSoundPosition.Heavy);
				//Msg("heavy %f", pcar->m_engine_heavy);
			}
		}

		if (snd_engine_decel._p)
		{
			pcar->m_engine_decel_volume_scale = decel_vol * idle_vol * engine_lim_vol;

			if (pcar->m_engine_decel_volume_scale > 0.f && (time_state_start + engine_start_delay < Device.dwTimeGlobal || eCarSound != sndStarting))
			{
				PlayEngineLoop(snd_engine_decel, ExhaustsSoundPosition.Decel, ExhaustsSoundPosition.DecelFilter);
			}
			else
			{
				pcar->m_decel_sound_boost += 0.3f * Device.fTimeDelta;
				clamp(pcar->m_decel_sound_boost, 0.9f, 1.15f);
				// Keep the decel loop alive at zero volume. Stopping it here
				// makes the next decel restart the loop, resetting its phase and
				// gain in one block; it is stopped only when the engine stops.
			}

			if (snd_engine_decel.is_playing())
			{
				SetEngineLoopFrequency(snd_engine_decel, ExhaustsSoundPosition.Decel, pcar->m_engine_sound_scale * Feedback.Pitch);
				SetEngineVoiceVolume(snd_engine_decel, ExhaustsSoundPosition.Decel, ExhaustsSoundPosition.DecelFilter, pcar->m_engine_decel_volume_scale * pcar->m_decel_sound_boost * vol);
				//Msg("decel ON %f", pcar->m_engine_decel_volume_scale * pcar->m_decel_sound_boost);
				//Msg("decel freq %f", pcar->m_engine_sound_scale);
				SetEngineVoicePosition(snd_engine_decel, ExhaustsSoundPosition.Decel);
				pcar->m_decel_sound_boost -= 0.2f * Device.fTimeDelta;
				clamp(pcar->m_decel_sound_boost, 0.9f, 1.15f);
			}
		}

		//turbo
		if (snd_turbo._p)
		{
			if (pcar->m_engine_drive)
				pcar->m_turbo_scale = pcar->m_turbo_scale + (pcar->m_turbo_scale_max - pcar->m_turbo_scale) * Device.fTimeDelta * pcar->m_turbo_scale_speed;
			else
				pcar->m_turbo_scale = pcar->m_turbo_scale + (pcar->m_turbo_scale_min - pcar->m_turbo_scale) * Device.fTimeDelta * pcar->m_turbo_scale_speed * 0.3f;

			clamp(pcar->m_turbo_scale, pcar->m_turbo_scale_min, pcar->m_turbo_scale_max);
			//Msg("turbo scale %f", pcar->m_turbo_scale);

			pcar->m_turbo_volume_scale = 0.4f + 0.5f * pcar->m_engine_state_scale + 0.3f * pcar->m_turbo_scale;

			snd_turbo.set_frequency((0.5f * pcar->m_turbo_scale + 0.5f * pcar->m_turbo_scale * pcar->m_engine_rpm_scale) * Feedback.Pitch);
			snd_turbo.set_volume(pcar->m_turbo_volume_scale * volume * Feedback.Volume);
			SetEngineSoundPosition(snd_turbo);
		}
		//turbo
		//blower
		if (snd_blower._p)
		{
			float blower_scale = pcar->m_engine_state_scale;
			if (pcar->e_state_drive == drive && pcar->IsTransmissionSwitching())
				blower_scale = 1.f;
			float blower_vol = (pcar->m_blower_volume_min + (1.f - pcar->m_blower_volume_min) * blower_scale);

			float scale = 1.f;
			if (pcar->m_blower_sound_forward)
			{
				Fvector	dir;
				dir.sub(Device.vCameraPosition, pcar->Position());
				const float dist_sq = dir.square_magnitude();
				if (dist_sq > EPS && pcar->Direction().square_magnitude() > EPS)
				{
					dir.div(_sqrt(dist_sq));
					scale = dir.dotproduct(pcar->Direction());
				}
				clamp(scale, 0.f, 1.f);
				blower_vol *= (1.f - pcar->m_blower_sound_forward) + (scale * pcar->m_blower_sound_forward);
			}
			if (!std::isfinite(blower_vol))
				blower_vol = 0.f;
			clamp(blower_vol, 0.f, 1.f);
			if (pcar->m_blower_rpm_current < pcar->m_engine_rpm_scale)
				pcar->m_blower_rpm_current = pcar->m_engine_rpm_scale;
			else
				pcar->m_blower_rpm_current = pcar->m_blower_rpm_current - pcar->m_blower_inertia * (pcar->m_blower_rpm_current - pcar->m_engine_rpm_scale);

			float blower_freq = (pcar->m_blower_scale_min + pcar->m_blower_rpm_scale * pcar->m_blower_rpm_current + 0.1f * pcar->m_engine_state_scale + 0.05f * scale) * Feedback.Pitch;
			if (!std::isfinite(blower_freq) || blower_freq <= 0.f)
				blower_freq = 0.01f;
			clamp(blower_freq, 0.01f, 8.f);
			snd_blower.set_frequency(blower_freq);
			snd_blower.set_volume(blower_vol * vol * Feedback.Volume);
			SetEngineSoundPosition(snd_blower);
			//Msg("blower freq %f", blower_freq);
		}
		//blower
		//nitro
		if (snd_nitro._p)
		{
			if (pcar->m_nitro_engage)
			{
				if (!snd_nitro.is_playing())
				{
					snd_nitro.play(pcar, sm_Looped | sm_NoCarFactor | sm_NoOCC);
				}
			}
			else
			{
				if (snd_nitro.is_playing())
				{
					snd_nitro.set_volume(0.f);
					snd_nitro.stop_deffered(CarDeferredStopFade);
				}
			}
			if (pcar->m_nitro_engage && snd_nitro.is_playing())
			{
				snd_nitro.set_frequency(0.7f + 0.3f * (pcar->m_engine_sound_scale_absolute));
				if (!pcar->IsTransmissionSwitching())
					snd_nitro.set_volume(volume);
				else
					snd_nitro.set_volume(volume * 0.6f);
				//Msg("nitro %f", 0.7f + 0.3f * (pcar->m_engine_sound_scale / Feedback.Pitch));
				SetSoundPosition(snd_nitro);
			}
		}
		//nitro

		SetEngineSoundPosition(snd_valve);
		for (ref_sound& Sound : snd_transmission)
			SetSoundPosition(Sound);
		SetSoundPosition(snd_nitro_start);
		SetSoundPosition(snd_nitro_stop);
		SetSoundPosition(snd_pop);
		SetSoundPosition(snd_brake_release);
		SetSoundPosition(snd_gas);
	}
}

void CCar::SCarSound::SwitchState(ESoundState new_state)
{
	eCarSound=new_state;
	time_state_start=Device.dwTimeGlobal;
}
void CCar::SCarSound::Update()
{
	PROF_EVENT("Car.Sound");
	VERIFY(!physics_world()->Processing());

	SetSoundPosition(snd_fire);

	UpdateSuspensionSounds();

	// The light switch click is a short one-shot, but keep it attached to the
	// car for the frames it is still playing.
	for (ref_sound& Sound : snd_lights)
		SetSoundPosition(Sound);

	// A running engine must not stay in a stop/stall sound state. This can
	// happen after loading when the restored engine state arrives after an
	// older Stop()/Stall(), leaving the stop sound fading over the idle loop.
	if (pcar->b_engine_on && (eCarSound == sndStoping || eCarSound == sndStalling))
	{
		Drive();
	}
	else if (eCarSound == sndOff)
	{
		// Init() resets the sound state when the car is spawned. A restored
		// running engine must not stay silent if that reset happened after
		// RestoreEngineAndLights() or if the first play was lost while the
		// sound subsystem was still loading.
		if (!pcar->b_engine_on)
		{
			pcar->m_engine_state_scale = pcar->m_engine_state_scale_min;
			return;
		}

		Drive();
	}
	switch (eCarSound)
	{
	case sndStarting	:UpdateStarting	()	;	break;
	case sndDrive		:UpdateDrive	()	;	break;
	case sndStalling	:UpdateStalling	()	;	break;
	case sndStoping		:UpdateStalling	()	;	break;
	}
	

}

void CCar::SCarSound::SwitchOn()
{
	pcar->processing_activate();
}
void CCar::SCarSound::Destroy()
{
	SwitchOff();
	ResetIdleStartFade();
	snd_engine.destroy	();
	ExhaustsSoundPosition.Destroy();
	//snd_engine_exhaust.destroy();
	for (ref_sound& Sound : snd_transmission)
		Sound.destroy();
	snd_transmission.clear();
	for (ref_sound& Sound : snd_suspension)
		Sound.destroy();
	snd_suspension.clear();
	SuspensionImpacts.clear();
	++PendingSuspensionImpact.Id;
	PendingSuspensionImpact.Peak = 0.f;
	LastSuspensionSoundTime = -1000.f;
	for (ref_sound& Sound : snd_lights)
		Sound.destroy();
	snd_lights.clear();
	for (ref_sound& Sound : LightBreakSounds)
	{
		Sound.destroy();
	}
	LightBreakSounds.clear();
	LastBodyBreakTime = -1000.f;
	snd_engine_stop.destroy();
	snd_engine_start.destroy();
	snd_gas.destroy();
	snd_brake_release.destroy();
	snd_turbo.destroy();
	snd_valve.destroy();
	snd_idle.destroy();
	//snd_idle_exhaust.destroy();
	snd_limiter.destroy();
	//snd_limiter_exhaust.destroy();
	snd_engine_decel.destroy();
	//snd_engine_decel_exhaust.destroy();
	snd_engine_heavy.destroy();
	snd_blower.destroy();
	snd_nitro.destroy();
	snd_nitro_start.destroy();
	snd_nitro_stop.destroy();
	snd_pop.destroy();
	snd_whine.destroy();
	snd_whine_reverse.destroy();
	snd_horn.destroy();
	snd_fire.destroy();
}

void CCar::SCarSound::SwitchOff()
{
	eCarSound=sndOff;
	ResetIdleStartFade();
	pcar->processing_deactivate();
}

void CCar::SCarSound::Start()
{
	VERIFY(!physics_world()->Processing());
	ResetIdleStartFade();
	// Start the idle fade only for an actual engine start. Restoring a running
	// engine calls Drive() directly and keeps the idle loop at full target gain.
	IdleStartFadePending = true;
	if(eCarSound==sndOff) SwitchOn();
	SwitchState(sndStarting);

	// A new start must not be masked by a stale stop sound from a previous
	// failed start or from a state restored before the engine chunk arrived.
	if ((snd_engine_stop._p && snd_engine_stop.is_playing()) || (ExhaustsSoundPosition.EngineStop._p && ExhaustsSoundPosition.EngineStop.is_playing()))
		StopEngineVoice(snd_engine_stop, ExhaustsSoundPosition.EngineStop);

	if (snd_engine_start._p)
	{
		ExhaustsSoundPosition.ResolvePosition(pcar);
		PlayEngineOneShot(snd_engine_start, ExhaustsSoundPosition.EngineStart, ExhaustsSoundPosition.EngineStartFilter, volume, sm_NoOCC);
	}
}

void CCar::SCarSound::StopSounds(ESoundState new_state)
{
	VERIFY(!physics_world()->Processing());
	ResetIdleStartFade();
	StopStarterVoice();
	if (eCarSound == sndOff)
		return;

	SwitchState(new_state);
	StopEngineVoice(snd_engine, ExhaustsSoundPosition.Engine);
	if (snd_turbo._p)
		snd_turbo.stop_deffered(CarDeferredStopFade);
	if (snd_nitro._p)
		snd_nitro.stop_deffered(CarDeferredStopFade);
	if (snd_limiter._p)
		snd_limiter.stop_deffered(CarDeferredStopFade);
	StopEngineVoice(snd_idle, ExhaustsSoundPosition.Idle);
	StopEngineVoice(snd_engine_decel, ExhaustsSoundPosition.Decel);
	StopEngineVoice(snd_engine_heavy, ExhaustsSoundPosition.Heavy);
	if (snd_blower._p)
		snd_blower.stop_deffered(CarDeferredStopFade);

	if (snd_engine_stop._p)
	{
		ExhaustsSoundPosition.ResolvePosition(pcar);
		PlayEngineOneShot(snd_engine_stop, ExhaustsSoundPosition.EngineStop, ExhaustsSoundPosition.EngineStopFilter, volume, sm_NoOCC);
	}
}

void CCar::SCarSound::Stop()
{
	StopSounds(sndStoping);
}

void CCar::SCarSound::Stall()
{
	StopSounds(sndStalling);
}

void CCar::SCarSound::Drive()
{
	VERIFY(!physics_world()->Processing());
	if(eCarSound==sndOff) SwitchOn();
	SwitchState(sndDrive);

	// A resumed engine skips the starter sequence. Do not leave a stale
	// starter/stop one-shot playing over the looped engine sounds.
	StopStarterVoice();
	if ((snd_engine_stop._p && snd_engine_stop.is_playing()) || (ExhaustsSoundPosition.EngineStop._p && ExhaustsSoundPosition.EngineStop.is_playing()))
		StopEngineVoice(snd_engine_stop, ExhaustsSoundPosition.EngineStop);
}

void CCar::SCarSound::TransmissionSwitch()
{
	VERIFY(!physics_world()->Processing());
	if (snd_transmission.empty() || pcar->Owner() == nullptr)
	{
		return;
	}

	// One lever movement takes transmission_switch_delay. Restarting the click
	// inside that window turns a held or quickly tapped shift key into a burst
	// of overlapping gearbox sounds, so a shift that arrives too early is
	// silent instead of being queued for later.
	if (Device.fTimeGlobal < pcar->m_transmission_sound_last_time + pcar->m_transmission_switch_delay)
	{
		return;
	}

	// Pick a random variant, preferring one that is not still playing so a
	// fast gear change starts a fresh sample instead of restarting the old one.
	size_t Index = size_t(Random.randI(snd_transmission.size()));
	for (size_t Offset = 0; Offset < snd_transmission.size(); ++Offset)
	{
		const size_t Candidate = (Index + Offset) % snd_transmission.size();
		if (snd_transmission[Candidate]._p && !snd_transmission[Candidate].is_playing())
		{
			Index = Candidate;
			break;
		}
	}

	ref_sound& Sound = snd_transmission[Index];
	if (Sound._p && !Sound.is_playing())
	{
		// Gearbox sounds are not attenuated by the car interior volume.
		Sound.play(pcar, sm_NoCarFactor | sm_NoOCC);
		Sound.set_frequency(Random.randF(0.93f, 1.07f));
		pcar->m_transmission_sound_last_time = Device.fTimeGlobal;
	}
	SetSoundPosition(Sound);
}

void CCar::SCarSound::Suspension()
{
	VERIFY(!physics_world()->Processing());
	if (snd_suspension.empty() || PendingSuspensionImpact.Peak == 0.f)
	{
		return;
	}
	const SSuspensionImpact Hit = PendingSuspensionImpact;
	++PendingSuspensionImpact.Id;
	PendingSuspensionImpact.Peak = 0.f;

	if (Device.fTimeGlobal < LastSuspensionSoundTime + SuspensionSoundTimeout)
	{
		return;
	}

	const size_t First = size_t(Random.randI(snd_suspension.size()));
	for (size_t Offset = 0; Offset < snd_suspension.size(); ++Offset)
	{
		const size_t Index = (First + Offset) % snd_suspension.size();
		ref_sound& Sound = snd_suspension[Index];
		if (!Sound._p || Sound.is_playing())
		{
			continue;
		}

		Fvector Pos;
		pcar->XFORM().transform_tiny(Pos, Hit.LocalPos);
		auto& Impact = SuspensionImpacts[Index];
		Impact = Hit;
		Impact.AppliedVolume = volume * SuspensionBaseGain;
		Sound.play_at_pos(pcar, Pos, sm_NoOCC);
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
		CarCollisionDebug::Sound(pcar, "suspension", Pos);
#endif
		Sound.set_volume(Impact.AppliedVolume);
		Sound.set_frequency(Random.randF(0.93f, 1.07f));
		LastSuspensionVariant = Index;
		LastSuspensionSoundTime = Device.fTimeGlobal;
		break;
	}
}

namespace CarGlassSound
{
	ref_sound* Pick(const char* Glass, const char* Other)
	{
		const auto First = GMLib.GetMaterialIt(Glass);
		const auto Second = GMLib.GetMaterialIt(Other);
		if (First == GMLib.LastMaterial() || Second == GMLib.LastMaterial())
		{
			return nullptr;
		}
		auto* Pair = GMLib.GetMaterialPair(u16(First - GMLib.FirstMaterial()), u16(Second - GMLib.FirstMaterial()));
		if (!Pair || Pair->CollideSounds.empty())
		{
			return nullptr;
		}
		auto& Sounds = Pair->CollideSounds;
		auto& Sound = Sounds[size_t(Random.randI(Sounds.size()))];
		return Sound._p ? &Sound : nullptr;
	}

	ref_sound* PickBreak()
	{
		// In the stock library glass_fall is a collision effect. Some packs
		// omit the car-specific pair but still provide generic glass.
		if (auto* Sound = Pick("objects\\glass", "objects\\car_cabine"))
		{
			return Sound;
		}
		if (auto* Sound = Pick("objects\\glass", "default"))
		{
			return Sound;
		}
		return Pick("materials\\glass", "default_object");
	}
}

void CCar::SCarSound::PlayBodyBreak(IKinematics& Model, const IKinematics::BodyDentLight* Lamp, const IKinematics::BodyDentGlassBreak& Glass)
{
	// A single impact can cross the lens and lamp thresholds in successive steps.
	constexpr float BreakInterval = 0.15f;
	if (volume <= 0.f || Device.fTimeGlobal < LastBodyBreakTime + BreakInterval)
	{
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
		const float Remaining = std::max(0.f, LastBodyBreakTime + BreakInterval - Device.fTimeGlobal);
		CarCollisionDebug::ImpactSound(pcar, "body-break", pcar->Position(), volume <= 0.f ? "muted" : "cooldown", volume, 0.f, 0.f, u32(Remaining * 1000.f));
#endif
		return;
	}
	ref_sound* Sound = nullptr;
	Fvector Position = Glass.Position;
	u16 Bone = Glass.Bone;
	if (Lamp && !LightBreakSounds.empty())
	{
		auto& Variant = LightBreakSounds[size_t(Random.randI(LightBreakSounds.size()))];
		if (Variant._p)
		{
			Sound = &Variant;
			Position.add(Lamp->Center, Lamp->Shift);
			Bone = Lamp->Bone;
		}
	}
	if (!Sound && Glass.DisplacementSquared > 0.f)
	{
		Sound = CarGlassSound::PickBreak();
	}
	if (!Sound)
	{
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
		CarCollisionDebug::ImpactSound(pcar, "body-break", pcar->Position(), "no-sound", 0.f, 0.f, 0.f);
#endif
		return;
	}
	// Hidden light bones can have a zeroed skinning matrix.
	if (Bone < Model.LL_BoneCount() && Model.LL_GetBoneVisible(Bone))
	{
		Model.LL_GetBoneInstance(Bone).mRenderTransform.transform_tiny(Position);
	}
	Position.add(pcar->DoorDentOffset(Model, Bone));
	pcar->XFORM().transform_tiny(Position);
	Sound->play_no_feedback(nullptr, sm_NoOCC | CarCabinSound::ImpactFlags(pcar), 0.f, &Position, &volume);
	LastBodyBreakTime = Device.fTimeGlobal;
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
	CarCollisionDebug::ImpactSound(pcar, "body-break", Position, "requested", volume, 0.f, 0.f);
#endif
}

void CCar::SCarSound::LightsSwitch()
{
	VERIFY(!physics_world()->Processing());
	if (snd_lights.empty())
		return;

	// Every toggle produces its own click, so replay the chosen variant even
	// when the previous click is still fading. A quick on/off/on sequence stays
	// responsive instead of swallowing the later presses.
	ref_sound& Sound = snd_lights[size_t(Random.randI(snd_lights.size()))];
	if (!Sound._p)
		return;

	// The switch lever is inside the cabin: it must not be damped by the
	// interior volume or the cabin low-pass meant for the outside world.
	Sound.play(pcar, sm_NoCarFactor | sm_NoOCC);
	Sound.set_volume(volume);
	Sound.set_frequency(Random.randF(0.95f, 1.05f));
	SetSoundPosition(Sound);
}

void CCar::SCarSound::Valve()
{
	VERIFY(!physics_world()->Processing());
	if (snd_valve._p && snd_turbo._p && eCarSound != sndOff)
	{
		//clamp(pcar->m_valve_time, 0.f, 1.f);
		float rpm_scale = (pcar->m_engine_rpm_scale - 0.15f) / 0.79f;
		clamp(rpm_scale, 0.f, 1.f);

		const float TurboSpan = pcar->m_turbo_scale_max - pcar->m_turbo_scale_min;
		if (TurboSpan > EPS)
		{
			const float TurboMid = 0.5f * (pcar->m_turbo_scale - pcar->m_turbo_scale_min);
			pcar->m_valve_volume_scale = rpm_scale *
				((pcar->m_turbo_scale - TurboMid - pcar->m_turbo_scale_min) /
					(pcar->m_turbo_scale_max - TurboMid - pcar->m_turbo_scale_min));
		}
		else
		{
			pcar->m_valve_volume_scale = 0.f;
		}

		if (!std::isfinite(pcar->m_valve_volume_scale))
			pcar->m_valve_volume_scale = 0.f;
		clamp(pcar->m_valve_volume_scale, 0.f, 1.f);

		snd_valve.play(pcar, sm_NoOCC);
		pcar->m_engine_valve = 0;
		float switch_vol = 1.f;
		if (pcar->IsTransmissionSwitching())
			switch_vol *= pcar->m_valve_switch_volume;
		float time = (Device.fTimeGlobal - pcar->m_valve_time) * 4.f;
		clamp(time, 0.f, 1.f);
		//time = powf(time, 2.f);
		pcar->m_valve_time = Device.fTimeGlobal;

		float Volume = pcar->m_valve_volume_scale * switch_vol * time;
		if (!std::isfinite(Volume))
			Volume = 0.f;
		clamp(Volume, 0.f, 4.f);

		snd_valve.set_volume(Volume);
		snd_valve.set_frequency((0.6f + 0.4f * pcar->m_valve_volume_scale) * Random.randF(0.95f, 1.05f));
		SetEngineSoundPosition(snd_valve);
	}
}

void CCar::SCarSound::Gas()
{
	if (snd_gas._p && eCarSound != sndOff)
	{
		snd_gas.play(pcar, sm_NoOCC);
		pcar->m_gas_volume_scale = volume;
		snd_gas.set_volume(pcar->m_gas_volume_scale);
		snd_gas.set_frequency(1.f);
		SetEngineSoundPosition(snd_gas);
	}
}

void CCar::SCarSound::BrakeRelease()
{
	VERIFY(!physics_world()->Processing());
	if (snd_brake_release._p)
	{
		float brake_vol = 1.f;
		if (pcar->m_break_time > EPS)
			brake_vol = (Device.fTimeGlobal - pcar->m_break_start) / pcar->m_break_time;
		if (!std::isfinite(brake_vol))
			brake_vol = 0.f;
		clamp(brake_vol, 0.f, 1.f);
		brake_vol = powf(brake_vol, 1.4f);
		snd_brake_release.play(pcar, sm_NoOCC);
		snd_brake_release.set_volume(volume * brake_vol);
		snd_brake_release.set_frequency((0.8f + 0.2f * brake_vol) * Random.randF(0.91f, 1.09f));
	}
	SetSoundPosition(snd_brake_release);
}

void CCar::SCarSound::NitroStart()
{
	VERIFY(!physics_world()->Processing());
	if (snd_nitro_start._p)
	{
		snd_nitro_start.play(pcar, sm_NoCarFactor | sm_NoOCC);
		snd_nitro_start.set_volume(volume);
	}
	SetSoundPosition(snd_nitro_start);
}

void CCar::SCarSound::NitroStop()
{
	VERIFY(!physics_world()->Processing());
	if (snd_nitro_stop._p)
	{
		snd_nitro_stop.play(pcar, sm_NoCarFactor | sm_NoOCC);
		snd_nitro_stop.set_volume(volume);
	}
	pcar->m_nitro_engage_time = Device.fTimeGlobal;
	SetSoundPosition(snd_nitro_stop);
}

void CCar::SCarSound::PopSound()
{
	VERIFY(!physics_world()->Processing());
	if (snd_pop._p)
	{
		snd_pop.play(pcar, sm_NoOCC);
		snd_pop.set_volume(volume);
		snd_pop.set_frequency(Random.randF(0.9f, 1.1f));
	}
	SetSoundPosition(snd_pop);
}

void CCar::SCarSound::Whine()
{
	VERIFY(!physics_world()->Processing());
	if (!snd_whine._p && !snd_whine_reverse._p)
		return;

	// whine_sound alone covers both directions. whine_reverse_sound alone is
	// reverse only. With both, forward uses whine_sound and reverse uses
	// whine_reverse_sound. Each sound scales its frequency with its own speed.
	const bool ReverseGear = pcar->CurrentTransmission() == 0;
	const bool UseReverse = ReverseGear && snd_whine_reverse._p;
	ref_sound& Sound = UseReverse ? snd_whine_reverse : snd_whine;
	ref_sound& Other = UseReverse ? snd_whine : snd_whine_reverse;

	// Only one direction is audible at a time.
	if (Other._p && Other.is_playing())
		Other.stop_deffered(CarDeferredStopFade);

	if (!Sound._p)
		return;

	const float Speed = UseReverse ? pcar->m_whine_reverse_speed : pcar->m_whine_speed;

	if (pcar->m_driving_wheels.empty() || Speed <= EPS)
	{
		pcar->m_whine_volume_scale = 0.f;
		if (Sound.is_playing())
			Sound.stop_deffered(CarDeferredStopFade);
		return;
	}

	float avg_speed = 0.f;
	for (SWheelDrive& Drive : pcar->m_driving_wheels)
		avg_speed += std::abs(Drive.ASpeed()) * Drive.pwheel->radius;

	if (!std::isfinite(avg_speed))
	{
		pcar->m_whine_sound_scale = 0.f;
		pcar->m_whine_volume_scale = 0.f;
		if (Sound.is_playing())
			Sound.stop_deffered(CarDeferredStopFade);
		return;
	}

	avg_speed = std::max(avg_speed - 1.f, 0.f);
	avg_speed = 2.f * sqrtf(((avg_speed * 3.6f) / float(pcar->m_driving_wheels.size())) / Speed);
	if (!std::isfinite(avg_speed))
		avg_speed = 0.f;
	clamp(avg_speed, 0.f, 2.f);


	float vol_start = (avg_speed * 7.f - 1.f);
	clamp(vol_start, 0.f, 1.f);

	if (vol_start > 0.f)
	{
		if (!Sound.is_playing())
			Sound.play(pcar, sm_Looped | sm_NoCarFactor | sm_NoOCC);

		if (Sound.is_playing())
		{
			const float Dt = std::clamp(Device.fTimeDelta, 0.f, 0.1f);
			float boost = 1.f;
			if (pcar->m_nitro_engage)
			{
				boost = 1.04f;
			}

			pcar->m_whine_sound_scale = (1.f - 2.5f * Dt) * pcar->m_whine_sound_scale + 2.5f * avg_speed * Dt;
			if (!std::isfinite(pcar->m_whine_sound_scale))
			{
				pcar->m_whine_sound_scale = 0.f;
			}
			clamp(pcar->m_whine_sound_scale, 0.f, 4.f);

			float state_scale = pcar->m_engine_state_scale;
			if (pcar->b_engine_on == false)
			{
				state_scale = 0.f;
			}

			float vol = vol_start * avg_speed * 0.45f + vol_start * 0.55f * state_scale;

			if (pcar->IsTransmissionSwitching() && pcar->e_state_drive == drive)
			{
				vol *= pcar->m_transmission_switch_volume;
			}
			if (pcar->active_camera == nullptr || pcar->active_camera->tag != EctFirstCam || !pcar->Owner())
				vol *= pcar->m_whine_exterior_volume;

			if (!std::isfinite(vol))
				vol = 0.f;
			clamp(vol, 0.f, 4.f);
			if (pcar->m_whine_volume_decrease > 0.f && !UseReverse)
			{
				// The gear gain belongs to whine_sound only; a dedicated
				// whine_reverse_sound keeps its own volume. Reverse still counts
				// as first gear when it falls back to whine_sound. Each following
				// gear multiplies the volume by the configured step (0 disables).
				const size_t Gear = ReverseGear ? 1 : std::max<size_t>(1, pcar->CurrentTransmission());
				vol *= powf(pcar->m_whine_volume_decrease, float(Gear - 1));
			}

			float Frequency = pcar->m_whine_sound_scale * boost;
			if (!std::isfinite(Frequency) || Frequency <= 0.f)
				Frequency = 0.01f;
			clamp(Frequency, 0.01f, 8.f);

			pcar->m_whine_volume_scale = vol;
			Sound.set_volume(vol * volume);
			Sound.set_frequency(Frequency);
			SetSoundPosition(Sound);
		}
	}
	else if (Sound.is_playing())
	{
		// Fade the loop out with the same inertia as m_whine_sound_scale
		// instead of muting it in one frame.
		if (pcar->m_whine_volume_scale <= 0.f)
			return;

		const float Dt = std::clamp(Device.fTimeDelta, 0.f, 0.1f);
		pcar->m_whine_volume_scale = (1.f - 2.5f * Dt) * pcar->m_whine_volume_scale;
		if (!std::isfinite(pcar->m_whine_volume_scale))
			pcar->m_whine_volume_scale = 0.f;
		clamp(pcar->m_whine_volume_scale, 0.f, 4.f);

		const float FadeVolume = pcar->m_whine_volume_scale * volume;
		if (std::isfinite(FadeVolume) && FadeVolume > 0.1f)
		{
			// Keep the pitch moving with the wheels while the loop is still
			// audible; only stop calculating it once the volume hits the cutoff.
			float boost = 1.f;
			if (pcar->m_nitro_engage)
			{
				boost = 1.04f;
			}

			pcar->m_whine_sound_scale = (1.f - 2.5f * Dt) * pcar->m_whine_sound_scale + 2.5f * avg_speed * Dt;
			if (!std::isfinite(pcar->m_whine_sound_scale))
				pcar->m_whine_sound_scale = 0.f;
			clamp(pcar->m_whine_sound_scale, 0.f, 4.f);

			float Frequency = pcar->m_whine_sound_scale * boost;
			if (!std::isfinite(Frequency) || Frequency <= 0.f)
				Frequency = 0.01f;
			clamp(Frequency, 0.01f, 8.f);

			Sound.set_volume(FadeVolume);
			Sound.set_frequency(Frequency);
			SetSoundPosition(Sound);
		}
		else
		{
			pcar->m_whine_volume_scale = 0.f;
			Sound.set_volume(0.f);
			Sound.stop_deffered(CarDeferredStopFade);
		}
	}
}

void CCar::SCarSound::Horn(bool start)
{
	VERIFY(!physics_world()->Processing());
	if (snd_horn._p)
	{
		if (start)
		{
			if (!snd_horn.is_playing())
				snd_horn.play(pcar, sm_Looped | sm_NoOCC);
		}
		else
		{
			if (snd_horn.is_playing())
				snd_horn.stop_deffered(CarDeferredStopFade);
		}
			SetSoundPosition(snd_horn);
	}
}

void CCar::SCarSound::StartFire()
{
	if (!snd_fire._p || snd_fire.is_playing())
		return;

	snd_fire.play(pcar, sm_Looped | sm_NoOCC);
	snd_fire.set_volume(volume);
}

void CCar::SCarSound::StopFire()
{
	if (snd_fire._p && snd_fire.is_playing())
		snd_fire.stop_deffered(CarDeferredStopFade);
}

namespace CarCabinSound
{
	// Cutoff of the cabin low_pass, 0 when off. Only the car with the actor sets it
	float g_CabinCutoffHz = 0.0f;

	// World sounds, their reverb sends and the zone reverbs; not music
	template <typename TCallback>
	void ForEachCabinBus(TCallback&& Callback)
	{
		for (const char* Name : {"effects", "shooting", "shooting_far", "shooting_indoor"})
		{
			if (const u32 Bus = XRay::Sound::Mixer::FindBus(Name))
			{
				Callback(Bus);
			}
		}

		const SoundBus* Buses = XRay::Sound::Mixer::GetBuses();
		for (u32 BusIdx = 0; BusIdx < SND_BUS_COUNT; BusIdx++)
		{
			if (Buses[BusIdx].IsUsed && Buses[BusIdx].IsGenerated)
			{
				Callback(BusIdx + 1);
			}
		}
	}

	// CutoffHz <= 0 removes the muffling
	void SetCabinMuffling(float CutoffHz)
	{
		using namespace XRay::Sound;
		if (CutoffHz <= 0.0f)
		{
			if (g_CabinCutoffHz > 0.0f)
			{
				ForEachCabinBus([](u32 Bus) { Mixer::RemoveBusShader(Bus, SoundShaderType::LowPass, true); });
			}
			g_CabinCutoffHz = 0.0f;
			return;
		}

		if (g_CabinCutoffHz <= 0.0f)
		{
			// Spatial only: UI and HUD sounds are not in the world
			ForEachCabinBus([](u32 Bus) { Mixer::AddBusShader(Bus, SoundShaderType::LowPass, true); });
		}

		// Every call queues commands, skip changes under 1 Hz
		if (std::abs(CutoffHz - g_CabinCutoffHz) >= 1.0f)
		{
			ForEachCabinBus([CutoffHz](u32 Bus) { Mixer::SetBusShaderParam(Bus, SoundShaderType::LowPass, "cutoff", CutoffHz); });
			g_CabinCutoffHz = CutoffHz;
		}
	}
}


void CCar::ResetCabinSound()
{
	psSoundCarFactor = 1.f;
	CarCabinSound::SetCabinMuffling(0.0f);
}

void CCar::UpdateInteriorSoundFactor(bool FirstPersonView)
{
	if (!Owner())
		return;

	// The gunner stands on the turret, outside the cabin: a first person view
	// on the turret keeps the open-world sound without interior muffling.
	const bool CabinView = FirstPersonView && !IsGunnerActive();

	float InteriorVolume = m_interior_volume;
	clamp(InteriorVolume, 0.f, 1.f);

	// An open normal door connects the cabin with the outside, so the
	// interior volume moves halfway towards the exterior volume.
	if (CabinView && HasOpenNormalDoor())
	{
		InteriorVolume = 0.5f * (InteriorVolume + 1.f);
	}

	psSoundCarFactor = CabinView ? InteriorVolume : 1.f;

	constexpr float InteriorMinCutoffHz = 500.f;
	if (CabinView && psSoundCarFactor < 0.999f)
	{
		CarCabinSound::SetCabinMuffling(XRay::Sound::LowPass::CutoffFromFactor(psSoundCarFactor * psSoundCarFactor, InteriorMinCutoffHz));
	}
	else
	{
		CarCabinSound::SetCabinMuffling(0.0f);
	}
}

void CCar::LoadCollisionSounds()
{
	if (g_dedicated_server || !pSettings || !pSettings->line_exist(cNameSect_str(), "collision_sounds"))
		return;

	const char* SectionName = pSettings->r_string(cNameSect_str(), "collision_sounds");
	if (SectionName == nullptr || SectionName[0] == '\0')
		return;

	if (!pSettings->section_exist(SectionName))
	{
		Msg("! [%s] collision_sounds section '%s' does not exist", cNameSect_str(), SectionName);
		return;
	}

	// The material pairs are global, so load each section only once.
	static xr_vector<xr_string> LoadedSections;
	const xr_string Section(SectionName);
	if (std::find(LoadedSections.begin(), LoadedSections.end(), Section) != LoadedSections.end())
		return;

	const CInifile::Sect& Config = pSettings->r_section(SectionName);
	u32 Overridden = 0;
	for (const CInifile::Item& Item : Config.Data)
	{
		const char* Key = Item.first.c_str();
		const char* Separator = strchr(Key, '|');
		if (Separator == nullptr || Separator == Key || Separator[1] == '\0')
		{
			Msg("! [%s] collision_sounds: invalid pair '%s', expected 'material0|material1'", cNameSect_str(), Key);
			continue;
		}

		const char* SoundList = Item.second.c_str();
		if (SoundList == nullptr || SoundList[0] == '\0')
		{
			// An empty value keeps the sounds loaded from gamemtl.xr.
			continue;
		}

		const xr_string Material0(Key, Separator - Key);
		const char* Material1 = Separator + 1;

		// Wheels use their own tire sound system.
		if (0 == _stricmp(Material0.c_str(), "objects\\car_wheel") || 0 == _stricmp(Material1, "objects\\car_wheel"))
			continue;

		auto It0 = GMLib.GetMaterialIt(Material0.c_str());
		auto It1 = GMLib.GetMaterialIt(Material1);
		if (It0 == GMLib.LastMaterial() || It1 == GMLib.LastMaterial())
		{
#ifndef MASTER_GOLD
			Msg("~ [%s] collision_sounds: skipping pair '%s' (material not present in this game)", cNameSect_str(), Key);
#endif
			continue;
		}

		const u16 Index0 = u16(It0 - GMLib.FirstMaterial());
		const u16 Index1 = u16(It1 - GMLib.FirstMaterial());
		SGameMtlPair* Pair = GMLib.GetMaterialPair(Index0, Index1);
		if (Pair == nullptr)
		{
#ifndef MASTER_GOLD
			Msg("~ [%s] collision_sounds: skipping pair '%s' (missing in gamemtl.xr)", cNameSect_str(), Key);
#endif
			continue;
		}

		for (ref_sound& Sound : Pair->CollideSounds)
			Sound.destroy();
		Pair->CollideSounds.clear();

		const int Count = _GetItemCount(SoundList);
		Pair->CollideSounds.resize(Count);
		string128 SoundName;
		for (int i = 0; i < Count; ++i)
		{
			Pair->CollideSounds[i].create(_GetItem(SoundList, i, SoundName), st_Effect, sg_SourceType);
		}
		++Overridden;
	}

	Msg("* [%s] collision_sounds: overridden %u material pairs from '%s'", cNameSect().c_str(), Overridden, SectionName);
	LoadedSections.push_back(Section);
}

void CCar::PlayDynamicCollisionSound(SGameMtl* CarMaterial, SGameMtl* OtherMaterial, const Fvector& Position, float RelativeSpeed)
{
	if (g_dedicated_server || CarMaterial == nullptr || OtherMaterial == nullptr)
		return;

	// A resting or slowly pushed prop must not play the impact sound every
	// physics step. The static collision path uses its own velocity thresholds;
	// dynamic contacts need a small car-specific one.
	constexpr float MinRelativeSpeed = 1.f;
	constexpr u32 SoundCooldownMs = 150;

	float Volume = RelativeSpeed / 8.f;
	clamp(Volume, 0.15f, 1.f);
	if (RelativeSpeed < MinRelativeSpeed || Device.dwTimeGlobal < m_collision_sound_time)
	{
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
		const u32 Delay = Device.dwTimeGlobal < m_collision_sound_time ? m_collision_sound_time - Device.dwTimeGlobal : 0;
		CarCollisionDebug::ImpactSound(this, "dynamic", Position, RelativeSpeed < MinRelativeSpeed ? "threshold" : "cooldown", Volume, RelativeSpeed, MinRelativeSpeed, Delay);
#endif
		return;
	}

	const u16 CarIndex = GMLib.GetMaterialIdx(CarMaterial->ID);
	const u16 OtherIndex = GMLib.GetMaterialIdx(OtherMaterial->ID);
	SGameMtlPair* Pair = GMLib.GetMaterialPair(CarIndex, OtherIndex);
	if (Pair == nullptr || Pair->CollideSounds.empty())
	{
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
		CarCollisionDebug::ImpactSound(this, "dynamic", Position, Pair ? "no-sound" : "no-pair", Volume, RelativeSpeed, MinRelativeSpeed);
#endif
		return;
	}

	ref_sound* Sound = &Pair->CollideSounds[::Random.randI(Pair->CollideSounds.size())];
	if (Sound == nullptr || Sound->_p == nullptr)
	{
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
		CarCollisionDebug::ImpactSound(this, "dynamic", Position, "invalid-sound", Volume, RelativeSpeed, MinRelativeSpeed);
#endif
		return;
	}

	m_collision_sound_time = Device.dwTimeGlobal + SoundCooldownMs;

	float Frequency = ::Random.randF(0.9f, 1.1f);
	Fvector SoundPosition = Position;
	// Car impact sounds are not muffled by occluders, like the engine.
	Sound->play_no_feedback(nullptr, sm_NoOCC | CarCabinSound::ImpactFlags(this), 0, &SoundPosition, &Volume, &Frequency);
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
	CarCollisionDebug::ImpactSound(this, "dynamic", SoundPosition, "requested", Volume, RelativeSpeed, MinRelativeSpeed);
#endif
}

void CCar::LoadSoundDefinitions(CInifile* ini)
{
	m_engine_sound_scale_max = ini->read_if_exists<float>("car_sound", "engine_sound_scale_max", m_engine_sound_scale_max);
	m_engine_sound_scale_min = ini->read_if_exists<float>("car_sound", "engine_sound_scale_min", m_engine_sound_scale_min);
	m_engine_sound_scale_factor = ini->read_if_exists<float>("car_sound", "engine_sound_scale_factor", m_engine_sound_scale_factor);
	m_engine_idle_volume = ini->read_if_exists<float>("car_sound", "engine_idle_volume", m_engine_idle_volume);
	m_sound_state_change_up = ini->read_if_exists<float>("car_sound", "sound_state_change_up", m_sound_state_change_up);
	m_sound_state_change_down = ini->read_if_exists<float>("car_sound", "sound_state_change_down", m_sound_state_change_down);
	m_sound_idle_change_up = ini->read_if_exists<float>("car_sound", "sound_idle_change_up", m_sound_idle_change_up);
	m_sound_idle_change_down = ini->read_if_exists<float>("car_sound", "sound_idle_change_down", m_sound_idle_change_down);
	m_sound_state_switch_factor = ini->read_if_exists<float>("car_sound", "sound_state_switch_factor", m_sound_state_switch_factor);
	m_sound_state_after_switch = ini->read_if_exists<float>("car_sound", "sound_state_after_switch", m_sound_state_after_switch);
	m_sound_switch_effect_type = ini->read_if_exists<u32>("car_sound", "sound_switch_effect_type", m_sound_switch_effect_type);
	m_sound_switch_effect_power = ini->read_if_exists<float>("car_sound", "sound_switch_effect_power", m_sound_switch_effect_power);
	m_sound_switch_effect_speed = ini->read_if_exists<float>("car_sound", "sound_switch_effect_speed", m_sound_switch_effect_speed);
	m_sound_switch_effect_duration = ini->read_if_exists<float>("car_sound", "sound_switch_effect_duration", m_sound_switch_effect_duration);
	m_turbo_scale_max = ini->read_if_exists<float>("car_sound", "turbo_scale_max", m_turbo_scale_max);
	m_turbo_scale_min = ini->read_if_exists<float>("car_sound", "turbo_scale_min", m_turbo_scale_min);
	m_turbo_scale_speed = ini->read_if_exists<float>("car_sound", "turbo_scale_speed", m_turbo_scale_speed);
	m_valve_switch_volume = ini->read_if_exists<float>("car_sound", "valve_switch_volume", m_valve_switch_volume);
	m_blower_scale_min = ini->read_if_exists<float>("car_sound", "blower_scale_min", m_blower_scale_min);
	m_blower_rpm_scale = ini->read_if_exists<float>("car_sound", "blower_rpm_scale", m_blower_rpm_scale);
	m_blower_volume_min = ini->read_if_exists<float>("car_sound", "blower_volume_min", m_blower_volume_min);
	m_blower_inertia = ini->read_if_exists<float>("car_sound", "blower_inertia", m_blower_inertia);
	m_blower_sound_forward = ini->read_if_exists<float>("car_sound", "blower_sound_forward", m_blower_sound_forward);
	m_engine_state_scale_min = ini->read_if_exists<float>("car_sound", "engine_state_scale_min", m_engine_state_scale_min);
	m_engine_heavy_constant = ini->read_if_exists<float>("car_sound", "engine_heavy_constant", m_engine_heavy_constant);
	m_engine_heavy_rpm = ini->read_if_exists<float>("car_sound", "engine_heavy_rpm", m_engine_heavy_rpm);
	m_engine_heavy_switch = ini->read_if_exists<float>("car_sound", "engine_heavy_switch", m_engine_heavy_switch);
	m_whine_speed = ini->read_if_exists<float>("car_sound", "whine_speed", m_whine_speed);
	m_whine_reverse_speed = ini->read_if_exists<float>("car_sound", "whine_reverse_speed", m_whine_speed);
	m_whine_exterior_volume = ini->read_if_exists<float>("car_sound", "whine_exterior_volume", m_whine_exterior_volume);
	m_whine_volume_decrease = ini->read_if_exists<float>("car_sound", "whine_volume_decrease", m_whine_volume_decrease);

	auto ClampFinite = [](float& Value, float Low, float High, float Fallback)
	{
		if (!std::isfinite(Value))
			Value = Fallback;
		clamp(Value, Low, High);
	};

	ClampFinite(m_engine_sound_scale_min, 0.01f, 10.f, 0.5f);
	ClampFinite(m_engine_sound_scale_max, m_engine_sound_scale_min, 20.f, 1.5f);
	ClampFinite(m_engine_sound_scale_factor, 0.01f, 10.f, 1.f);
	ClampFinite(m_engine_idle_volume, 0.f, 1.f, 0.8f);
	ClampFinite(m_sound_state_change_up, 0.f, 100.f, 3.f);
	ClampFinite(m_sound_state_change_down, 0.f, 100.f, 2.5f);
	ClampFinite(m_sound_idle_change_up, 0.f, 100.f, 25.f);
	ClampFinite(m_sound_idle_change_down, 0.f, 100.f, 0.6f);
	ClampFinite(m_sound_state_switch_factor, 0.f, 10.f, 3.f);
	ClampFinite(m_sound_state_after_switch, 0.f, 1.f, 0.f);
	ClampFinite(m_sound_switch_effect_power, -100.f, 100.f, 1.f);
	ClampFinite(m_sound_switch_effect_speed, 0.f, 100.f, 1.f);
	ClampFinite(m_sound_switch_effect_duration, 0.f, 100.f, 20.f);
	ClampFinite(m_turbo_scale_min, 0.01f, 10.f, 0.2f);
	ClampFinite(m_turbo_scale_max, m_turbo_scale_min, 20.f, 1.f);
	ClampFinite(m_turbo_scale_speed, 0.f, 10.f, 1.5f);
	ClampFinite(m_valve_switch_volume, 0.f, 4.f, 0.8f);
	ClampFinite(m_blower_scale_min, 0.f, 10.f, 0.3f);
	ClampFinite(m_blower_rpm_scale, 0.f, 10.f, 0.9f);
	ClampFinite(m_blower_volume_min, 0.f, 1.f, 0.3f);
	ClampFinite(m_blower_inertia, 0.f, 1.f, 0.1f);
	ClampFinite(m_blower_sound_forward, 0.f, 1.f, 0.5f);
	ClampFinite(m_engine_state_scale_min, 0.f, 1.f, 0.8f);
	ClampFinite(m_engine_heavy_constant, -100.f, 100.f, 0.2f);
	ClampFinite(m_engine_heavy_rpm, -100.f, 100.f, 0.2f);
	ClampFinite(m_engine_heavy_switch, -100.f, 100.f, 0.f);
	ClampFinite(m_whine_speed, 0.01f, 1000.f, 50.f);
	ClampFinite(m_whine_reverse_speed, 0.01f, 1000.f, m_whine_speed);
	ClampFinite(m_whine_exterior_volume, 0.f, 4.f, 1.f);
	ClampFinite(m_whine_volume_decrease, 0.f, 1.f, 0.75f);
}

void CCar::UpdateWheelTireSound(SWheel& Wheel, float SpeedKmH)
{
	const u32 ContactAge = Device.dwTimeGlobal - Wheel.collision_params.last_contact_time;
	const bool WheelAirborne = ContactAge > TireSoundContactTimeoutMs;
	const bool WheelStopped = SpeedKmH < 1.f && Wheel.GetSurfaceSpeed() < 0.5f;
	if (WheelAirborne || WheelStopped)
	{
		Wheel.UpdateSounds();
		if (Wheel.tire_drive._p)
			Wheel.tire_drive.stop();
		if (Wheel.tire_drive_damaged._p)
			Wheel.tire_drive_damaged.stop();
	}
}
