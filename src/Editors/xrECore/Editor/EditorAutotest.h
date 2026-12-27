#pragma once

#include "ELog.h"

namespace EditorAutotest
{
	enum class Mode
	{
		Disabled,
		Smoke,
		Regression
	};

	inline Mode ParseMode(xr_string_view Arguments)
	{
		// Require an explicit switch, never a substring of an asset path.
		while (!Arguments.empty())
		{
			const auto End = Arguments.find_first_of(" \t");
			const auto Argument = Arguments.substr(0, End);
			if (Argument == "-editor_autotest")
			{
				return Mode::Regression;
			}
			if (Argument == "-editor_smoke")
			{
				return Mode::Smoke;
			}
			if (End == xr_string_view::npos)
			{
				break;
			}
			Arguments.remove_prefix(End + 1);
		}
		return Mode::Disabled;
	}

	inline bool Check(const char* Name, bool (*Test)())
	{
		Msg("[EditorAutotest] START %s", Name);
		xrLogger::FlushLog();
		const bool Passed = !ELog.BatchError && Test() && !ELog.BatchError;
		Msg("[EditorAutotest] %s %s", Passed ? "PASS" : "FAIL", Name);
		xrLogger::FlushLog();
		return Passed;
	}

	// Each executable supplies its own tests after the first frame.
	bool Run(Mode Tests);

	inline int Finish(bool Passed)
	{
		Passed = Passed && !ELog.BatchError;
		Msg("[EditorAutotest] %s Shutdown", Passed ? "PASS" : "FAIL");
		xrLogger::FlushLog();
		return Passed ? 0 : 1;
	}
}
