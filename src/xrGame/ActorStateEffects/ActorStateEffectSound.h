#pragma once

class CActor;

class ActorStateEffectSound
{
public:
	explicit ActorStateEffectSound(const shared_str& Section);
	~ActorStateEffectSound();

	ActorStateEffectSound(const ActorStateEffectSound&) = delete;
	ActorStateEffectSound& operator=(const ActorStateEffectSound&) = delete;

	bool IsValid() const;
	void Update(CActor& Actor, float Intensity);
	void Stop();

private:
	ref_sound Sound;
	float Start = 0.f;
	Fvector2 Volume{};
	Fvector2 Frequency{};
	bool Valid = false;
};
