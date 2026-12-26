#pragma once

#ifdef DEBUG_DRAW
#include "../PHContact.h"

// Sidecar for the current dCollide output. Do not change ODE's contact layout or
// use surface fields: material callbacks and the solver own those fields.
namespace ContactOrigin
{
	inline thread_local const void* Base = nullptr;
	inline thread_local size_t Stride = 0;
	inline thread_local size_t Written = 0;
	inline thread_local xr_vector<SContactOrigin> Entries;

	inline void Record(const void* First, int Count, const char* Feature, const Fvector& Normal, bool Recovery = false)
	{
		if (!Base || Count <= 0)
		{
			return;
		}
		const auto Offset = reinterpret_cast<uintptr_t>(First) - reinterpret_cast<uintptr_t>(Base);
		if (Offset % Stride != 0 || Offset / Stride >= Entries.size())
		{
			return;
		}
		const size_t Start = Offset / Stride;
		for (size_t I = Start; I < Start + size_t(Count) && I < Entries.size(); ++I)
		{
			Entries[I] = {Feature, Normal, Recovery};
			Written = std::max(Written, I + 1);
		}
	}
}
#endif
