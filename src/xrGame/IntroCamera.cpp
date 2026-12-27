#include "StdAfx.h"
#include "IntroCamera.h"

void IntroCamera::AddClips(const char* List, bool Absolute)
{
	const int Count = _GetItemCount(List);
	for (int Index = 0; Index < Count; ++Index)
	{
		string_path Name;
		_GetItem(List, Index, Name);
		if (*Name)
		{
			Clip& Entry = Clips.emplace_back();
			Entry.File = Name;
			Entry.Absolute = Absolute;
		}
	}
}

void IntroCamera::PreloadSounds(const char* List)
{
	const int Count = _GetItemCount(List);
	for (int Index = 0; Index < Count; ++Index)
	{
		string_path Name;
		_GetItem(List, Index, Name);
		if (!*Name || xr_strlen(Name) >= sizeof(string256) - 4)
		{
			continue;
		}

		string_path Path;
		if (!FS.exist(Path, "$game_sounds$", Name, ".ogg"))
		{
			Msg("! [intro_camera] Missing sound: %s", Name);
			continue;
		}
		// Streamed Ogg files are reopened by the audio target. Warm their file pages too.
		if (IReader* Reader = FS.r_open(Path))
		{
			xr_scope_exit Close([&] { FS.r_close(Reader); });
			xr_vector<u8> Buffer(std::min(Reader->length(), intptr_t(1024 * 1024)));
			Reader->r(Buffer.data(), static_cast<int>(Buffer.size()));
		}
		Sounds.emplace_back().create(Name, st_Effect, sg_SourceType);
	}
}

void IntroCamera::Prepare(const char* LevelName)
{
	Clips.clear();
	Sounds.clear();
	Started = 0;
	Offset = 0;
	constexpr const char* Section = "intro_camera";
	if (!pSettings->section_exist(Section) ||
		xr_stricmp(READ_IF_EXISTS(pSettings, r_string, Section, "level", ""), LevelName) != 0)
	{
		return;
	}

	const bool Warmup = READ_IF_EXISTS(pSettings, r_bool, Section, "warmup_route", false);
	Preload = READ_IF_EXISTS(pSettings, r_bool, Section, "preload_resources", false);
	Compensate = READ_IF_EXISTS(pSettings, r_bool, Section, "compensate_time", false);
	if (!Warmup && !Preload && !Compensate)
	{
		return;
	}

	EffectorId = READ_IF_EXISTS(pSettings, r_u32, Section, "effector_id", 0);
	AddClips(READ_IF_EXISTS(pSettings, r_string, Section, "absolute", ""), true);
	const u32 AbsoluteCount = static_cast<u32>(Clips.size());
	AddClips(READ_IF_EXISTS(pSettings, r_string, Section, "relative", ""), false);

	// Keep the last third of the original frame budget for the player's surroundings.
	const u32 Budget = Warmup ? Device.dwPrecacheFrame * 2 / 3 : 0;
	xr_vector<Fmatrix> Views;
	u32 Cached = 0;
	for (auto& Entry : Clips)
	{
		if (!Preload && (!Budget || !Entry.Absolute))
		{
			continue;
		}

		string_path Path;
		if (!FS.exist(Path, "$level$", Entry.File.c_str()) && !FS.exist(Path, "$game_anims$", Entry.File.c_str()))
		{
			Msg("! [intro_camera] Missing motion: %s", Entry.File.c_str());
			Clips.clear();
			return;
		}

		CObjectAnimator& Animator = Entry.Animator;
		Animator.Load(Entry.File.c_str());
		if (Budget && Entry.Absolute)
		{
			Animator.Play(false);
			const u32 Samples = std::max(1u, Budget / AbsoluteCount);
			for (u32 Index = 0; Index < Samples && Views.size() < Budget; ++Index)
			{
				const float Fraction = Samples == 1 ? 0.5f : float(Index) / float(Samples - 1);
				Animator.Seek(Fraction * Animator.GetLength());
				Views.push_back(Animator.XFORM());
			}
		}
		if (Preload)
		{
			++Cached;
		}
		else
		{
			Animator.Clear();
		}
	}
	if (Preload)
	{
		PreloadSounds(READ_IF_EXISTS(pSettings, r_string, Section, "sounds", ""));
	}
	Msg("* [intro_camera] views=%u cached=%u sounds=%u clock=%d", u32(Views.size()), Cached, u32(Sounds.size()), Compensate);
	Device.SetPrecacheViews(std::move(Views));
	if (!Preload && !Compensate)
	{
		Clips.clear();
	}
}

bool IntroCamera::Begin(const char* File, u32 Id, bool Absolute, CObjectAnimator& Animator, bool& UseClock, u32& Start)
{
	if (Id != EffectorId || Clips.empty())
	{
		return false;
	}
	Clip& Entry = Clips.front();
	if (Entry.Absolute != Absolute || xr_stricmp(Entry.File.c_str(), File) != 0)
	{
		// Do not apply a stale clock after another cutscene takes over the same ID.
		if (Started != 0)
		{
			Clips.clear();
			Sounds.clear();
		}
		return false;
	}
	if (Started == 0)
	{
		StartTime = Device.dwTimeGlobal;
	}
	if (Preload)
	{
		Animator.TakeMotions(Entry.Animator);
	}
	else
	{
		Animator.Load(File);
	}
	Animator.Play(false);
	UseClock = Compensate;
	// Preserve overshoot at cuts, including the frame when Lua queues the next effector.
	Start = StartTime + u32(Offset * 1000.0 + 0.5);
	Offset += Animator.GetLength();
	Clips.pop_front();
	if (Clips.empty())
	{
		Sounds.clear();
	}
	++Started;
	Msg("* [intro_camera] clip=%u cached=%d elapsed=%u expected_end=%.3f", Started, Preload, Device.dwTimeGlobal - StartTime, Offset);
	return true;
}
