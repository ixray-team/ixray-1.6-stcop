#pragma once

#include "../Platform/Windows/ProcessMetrics.h"
#include <charconv>

namespace EditorAutotest
{
	inline u32 Option(const char* Name, u32 Default)
	{
		const xr_string_view Args(Core.Params);
		const auto Index = Args.find(Name);
		if (Index == xr_string_view::npos)
		{
			return Default;
		}
		const auto Value = Args.substr(Index + xr_strlen(Name));
		u32 Result = 0;
		const auto Parsed = std::from_chars(Value.data(), Value.data() + Value.size(), Result);
		return Parsed.ec == std::errc() ? Result : 0;
	}

	constexpr s64 Median(s64 A, s64 B, s64 C)
	{
		return A + B + C - std::min({A, B, C}) - std::max({A, B, C});
	}

	constexpr bool WithinBudget(s64 Bytes, s64 Handles, u32 Budget)
	{
		return Bytes <= s64(Budget) * 1024 * 1024 && Handles <= 4;
	}

	static_assert(Median(100, 10000, 101) == 101);
	static_assert(WithinBudget(1048576, 4, 1));
	static_assert(!WithinBudget(1048577, 0, 1));
	static_assert(!WithinBudget(0, 5, 1));

	inline bool MeasureGrowth(const char* Editor, u32 Cycles, u32 Budget, bool (*MemoryCycle)())
	{
		if (Cycles < 6 || Cycles > 10000 || !Budget || Budget > 4096)
		{
			return false;
		}
		for (int I = 0; I < 6; ++I)
		{
			if (!MemoryCycle())
			{
				return false;
			}
		}
		// Compare equal idle states. Median windows tolerate a single transient spike.
		// The UI retains log messages. Buffer samples before measuring and log them afterwards.
		xr_vector<Platform::ProcessMetrics> Samples(Cycles);
		for (auto& Sample : Samples)
		{
			if (!MemoryCycle() || !Sample.Sample())
			{
				return false;
			}
		}
		for (u32 I = 0; I < Cycles; ++I)
		{
			Msg("[%sMemory] cycle=%u private=%llu handles=%lu", Editor, I + 1, Samples[I].PrivateBytes, Samples[I].Handles);
		}
		const auto* First = Samples.data();
		const auto* Last = First + Cycles - 3;
		const s64 Bytes = Median(Last[0].PrivateBytes, Last[1].PrivateBytes, Last[2].PrivateBytes) -
			Median(First[0].PrivateBytes, First[1].PrivateBytes, First[2].PrivateBytes);
		const s64 Handles = Median(Last[0].Handles, Last[1].Handles, Last[2].Handles) -
			Median(First[0].Handles, First[1].Handles, First[2].Handles);
		Msg("[EditorAutotest] MEMORY cycles=%u privateDelta=%lld handleDelta=%lld limitMiB=%u", Cycles, Bytes, Handles, Budget);
		return WithinBudget(Bytes, Handles, Budget);
	}

}
