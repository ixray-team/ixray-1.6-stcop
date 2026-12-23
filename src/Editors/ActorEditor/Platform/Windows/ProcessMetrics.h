#pragma once

#include <psapi.h>

namespace Platform
{
	struct ProcessMetrics
	{
		u64 PrivateBytes = 0;
		DWORD Handles = 0;

		bool Sample()
		{
			PROCESS_MEMORY_COUNTERS_EX Counters = {};
			if (!GetProcessMemoryInfo(GetCurrentProcess(), reinterpret_cast<PROCESS_MEMORY_COUNTERS*>(&Counters), sizeof(Counters)) ||
				!GetProcessHandleCount(GetCurrentProcess(), &Handles))
			{
				return false;
			}
			PrivateBytes = Counters.PrivateUsage;
			return true;
		}
	};
}
