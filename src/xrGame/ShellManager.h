#pragma once
#include "StdAfx.h"
#include "Shell.h"
#include <algorithm>

struct SShellManager
{
private:
	static constexpr size_t MAX_SHELLS = 128;
	xr_deque<CShell*> active;

public:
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
