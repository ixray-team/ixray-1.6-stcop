#pragma once
#include "StdAfx.h"
#include "Shell.h"

struct SShellManager
{
	static constexpr size_t MAX_SHELLS = 128;

	xr_deque<CShell*> managed_shells;

	void Push(CShell* shell)
	{
		Remove(shell);

		while (managed_shells.size() >= MAX_SHELLS)
		{
			CShell* oldest = managed_shells.front();
			managed_shells.pop_front();
			oldest->DestroyObject();
		}

		managed_shells.push_back(shell);
	}

	void Remove(const CShell* shell)
	{
		std::erase(managed_shells, shell);
	}
};
