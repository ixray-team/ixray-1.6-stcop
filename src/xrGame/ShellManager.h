#pragma once
#include "StdAfx.h"
#include "Shell.h"
#include <algorithm>

struct SShellManager
{
private:
	static constexpr size_t MaxShells = 128;
	xr_deque<CShell*> Active;

	struct PendingSource
	{
		shared_str Section;
		Fvector Position;
		ALife::_OBJECT_ID Weapon;
		u32 Time;
	};

	xr_deque<PendingSource> PendingSources;

public:
	void RememberSource(const shared_str& Section, const Fvector& Position, ALife::_OBJECT_ID Weapon)
	{
		if (PendingSources.size() >= MaxShells)
		{
			PendingSources.pop_front();
		}
		PendingSources.push_back({Section, Position, Weapon, Device.dwTimeGlobal});
	}

	ALife::_OBJECT_ID TakeSource(const shared_str& Section, const Fvector& Position)
	{
		constexpr u32 SourceLifetimeMs = 2000;
		while (!PendingSources.empty() && Device.dwTimeGlobal - PendingSources.front().Time > SourceLifetimeMs)
		{
			PendingSources.pop_front();
		}

		const auto It = std::ranges::find_if(PendingSources, [&](const PendingSource& Entry)
		{
			return Entry.Section == Section && Entry.Position == Position;
		});
		if (It == PendingSources.end())
		{
			return ALife::INVALID_OBJECT_ID;
		}

		const auto Weapon = It->Weapon;
		PendingSources.erase(It);
		return Weapon;
	}

	void Push(CShell* Shell)
	{
		VERIFY(Shell && std::ranges::find(Active, Shell) == Active.end());
		if (Active.size() == MaxShells)
		{
			auto* Oldest = Active.front();
			Active.pop_front();
			Oldest->DestroyObject();
		}
		Active.push_back(Shell);
	}

	void Remove(const CShell* Shell)
	{
		std::erase(Active, Shell);
	}
};
