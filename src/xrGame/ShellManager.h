#pragma once
#include "StdAfx.h"
#include "Shell.h"
#include <algorithm>

struct SShellManager
{
private:
	static constexpr size_t MAX_SHELLS = 128;
	xr_deque<CShell*> active;

	struct PendingSource
	{
		shared_str Section;
		Fvector Position;
		ALife::_OBJECT_ID Weapon;
		u32 Time;
	};
	xr_deque<PendingSource> pending_sources;

public:
	void RememberSource(const shared_str& section, const Fvector& position, ALife::_OBJECT_ID weapon)
	{
		if (pending_sources.size() >= MAX_SHELLS)
			pending_sources.pop_front();
		pending_sources.push_back({section, position, weapon, Device.dwTimeGlobal});
	}

	ALife::_OBJECT_ID TakeSource(const shared_str& section, const Fvector& position)
	{
		while (!pending_sources.empty() && Device.dwTimeGlobal - pending_sources.front().Time > 2000u)
			pending_sources.pop_front();

		const auto it = std::ranges::find_if(pending_sources, [&](const PendingSource& entry)
		{
			return entry.Section == section && entry.Position == position;
		});
		if (it == pending_sources.end())
			return ALife::INVALID_OBJECT_ID;

		const auto weapon = it->Weapon;
		pending_sources.erase(it);
		return weapon;
	}

	void Push(CShell* shell)
	{
		VERIFY(shell && std::ranges::find(active, shell) == active.end());
		if (active.size() == MAX_SHELLS)
		{
			auto* oldest = active.front();
			active.pop_front();
			oldest->DestroyObject();
		}
		active.push_back(shell);
	}

	void Remove(CShell* shell)
	{
		std::erase(active, shell);
	}
};
