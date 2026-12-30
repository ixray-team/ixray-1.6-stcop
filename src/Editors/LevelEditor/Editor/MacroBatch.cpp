#include "stdafx.h"
#include "UI_LevelMacroCommands.h"
#include "MacroFile.h"

namespace SdkMacro
{
static bool ReadChild(const xr_string& Name, const xr_path& Directory, xr_string& Text)
{
	if (Name.empty() || Directory.empty())
	{
		return false;
	}
	const xr_path Path = IsUTF8(Name.c_str()) ? Files::FromUtf8(Name) : xr_path(Name);
	const xr_path Child = Path.is_absolute() ? Path : Directory / Path;
	if (Files::Query(Child) != Files::State::Missing)
	{
		return Files::IsInDirectory(Child, Directory) && ReadBytes(Child, Text, type_max(u32));
	}

	// Legacy macro slots may refer to a file in the editor's import alias.
	if (Path.has_parent_path() || Path.has_root_name() || Name.size() >= sizeof(string_path) || Name.find(':') != Name.npos)
	{
		return false;
	}
	auto File = FS.exist(Name.c_str()) ? FS.rg_open(Name.c_str()) : FS.rg_open(_import_, Name.c_str());
	if (!File)
	{
		return false;
	}
	Text.assign(static_cast<const char*>(File->pointer()), File->length());
	return true;
}

CCommandVar MacroBatch::Execute(u32 Command, CCommandVar First, CCommandVar Second)
{
	if (Command == COMMAND_LOAD)
	{
		if (!First.IsString() || xr_string(First).empty())
		{
			return 0u;
		}
		return ExecCommand(Command, First, static_cast<u32>(LevelLoadMode::Immediate));
	}
	if (Command == COMMAND_EXECUTE_COMMAND_LIST)
	{
		return u32(First.IsString() && RunText(xr_string(First)));
	}
	if (Command == COMMAND_RUN_MACRO)
	{
		if (First.IsInteger())
		{
			const auto& Slots = GetEditorCommands()[Command]->sub_commands;
			const u32 Index = First;
			if (Index >= Slots.size())
			{
				return 0u;
			}
			First = Slots[Index]->p0;
		}
		xr_string Text;
		return u32(First.IsString() && ReadChild(xr_string(First), Directory, Text) && RunText(Text));
	}
	return ExecCommand(Command, First, Second);
}

bool MacroBatch::ExecuteTextCommand(u32 Command, CCommandVar First, CCommandVar Second)
{
	auto Result = Execute(Command, First, Second);
	return !CommandFailed(Command, Result);
}

bool MacroBatch::RunText(const xr_string& Text)
{
	constexpr u32 MaxDepth = 16;
	if (Depth >= MaxDepth || Text.find('\0') != xr_string::npos)
	{
		return false;
	}
	++Depth;
	const xr_scope_exit RestoreDepth([this]
									 { --Depth; });
	return ExecuteCommandList(Text.c_str(), false, xr_make_delegate(this, &MacroBatch::ExecuteTextCommand));
}
} // namespace SdkMacro
