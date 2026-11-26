#include "StdAfx.h"
#include "ActorStateEffectSound.h"

#include "../Actor.h"
#include "../actor_defs.h"

ActorStateEffectSound::ActorStateEffectSound(const shared_str& Section)
{
	Start = clampr(READ_IF_EXISTS(pSettings, r_float, Section, "start", 0.f), 0.f, 1.f);
	Volume = READ_IF_EXISTS(pSettings, r_fvector2, Section, "volume", Fvector2().set(0.f, 1.f));
	Frequency = READ_IF_EXISTS(pSettings, r_fvector2, Section, "freq", Fvector2().set(1.f, 1.f));

	const char* SoundName = READ_IF_EXISTS(pSettings, r_string, Section, "sound", nullptr);
	if (!SoundName || !SoundName[0])
	{
		Msg("! [ActorStateEffects] Sound section [%s] has no 'sound' key", Section.c_str());
		return;
	}

	string_path Path;
	if (!FS.exist(Path, "$game_sounds$", SoundName, ".ogg"))
	{
		Msg("! [ActorStateEffects] Sound [%s] from [%s] is missing", SoundName, Section.c_str());
		return;
	}

	Sound.create(SoundName, st_Effect, sg_SourceType);
	Valid = true;
}

ActorStateEffectSound::~ActorStateEffectSound()
{
	Sound.destroy();
}

bool ActorStateEffectSound::IsValid() const
{
	return Valid;
}

void ActorStateEffectSound::Update(CActor& Actor, float Intensity)
{
	if (!Valid)
	{
		return;
	}

	if (Intensity <= Start + EPS_L)
	{
		Stop();
		return;
	}

	const float Range = 1.f - Start;
	const float Factor = Range > EPS_L ? clampr((Intensity - Start) / Range, 0.f, 1.f) : 1.f;
	const Fvector Position = Fvector().set(0.f, ACTOR_HEIGHT, 0.f);

	if (!Sound.is_playing())
	{
		Sound.play_at_pos(&Actor, Position, sm_Looped | sm_2D);
	}
	else
	{
		Sound.set_position(Position);
	}

	Sound.set_volume(Volume.x + (Volume.y - Volume.x) * Factor);
	Sound.set_frequency(Frequency.x + (Frequency.y - Frequency.x) * Factor);
}

void ActorStateEffectSound::Stop()
{
	if (Sound.is_playing())
	{
		Sound.stop();
	}
}
