#pragma once

#include "../xrEngine/ObjectAnimator.h"

class IntroCamera
{
	struct Clip
	{
		xr_string File;
		bool Absolute = false;
		CObjectAnimator Animator;

		Clip() = default;
		Clip(const Clip&) = delete;
		Clip& operator=(const Clip&) = delete;
	};

	xr_list<Clip> Clips;
	xr_vector<ref_sound> Sounds;
	u32 EffectorId = 0;
	u32 Started = 0;
	u32 StartTime = 0;
	double Offset = 0;
	bool Preload = false;
	bool Compensate = false;

	void AddClips(const char* List, bool Absolute);
	void PreloadSounds(const char* List);

public:
	void Prepare(const char* LevelName);
	bool Begin(const char* File, u32 Id, bool Absolute, CObjectAnimator& Animator, bool& UseClock, u32& Start);
};
