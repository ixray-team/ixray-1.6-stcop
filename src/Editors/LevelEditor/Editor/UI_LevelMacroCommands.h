#pragma once

#include <nlohmann/json.hpp>

class CCommandVar;

namespace SdkMacro
{
class MacroBatch final
{
	const xr_path& Directory;
	u32 Depth = 0;

	bool ExecuteTextCommand(u32 Command, CCommandVar First, CCommandVar Second);

public:
	explicit MacroBatch(const xr_path& Directory)
		: Directory(Directory) {}

	bool RunText(const xr_string& Text);
	CCommandVar Execute(u32 Command, CCommandVar First, CCommandVar Second);
};

bool CommandFailed(u32 Command, CCommandVar& Result, nlohmann::json* Report = nullptr);
} // namespace SdkMacro

CCommandVar ExecAIStageMacroCommand(u32 Command, const xr_string& First, const xr_string& Second, nlohmann::json& Report);
