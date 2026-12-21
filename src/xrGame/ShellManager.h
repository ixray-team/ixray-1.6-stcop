#pragma once
#include "StdAfx.h"
#include "Shell.h"
#include <algorithm>

struct SShellManager
{
private:
	static constexpr size_t MaxShells = 128;
	xr_deque<CShell*> Active;

public:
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
