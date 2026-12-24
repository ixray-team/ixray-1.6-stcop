#include "StdAfx.h"
#include "pch_script.h"
#include "console_registrator.h"
#include "../xrEngine/xr_ioc_cmd.h"
#include "../xrScripts/script_engine.h"
#include "../xrScripts/script_process.h"
#include "ai_space.h"

using namespace luabind;

CConsole*	console()
{
	return Console;
}

int get_console_integer( CConsole* c, const char* cmd )
{
	int min = 0, max = 0;
	int val = c->GetInteger ( cmd, min, max );
	return val;
}

float get_console_float( CConsole* c, const char* cmd )
{
	float min = 0.0f, max = 0.0f;
	float val = c->GetFloat ( cmd, min, max );
	return val;
}

bool get_console_bool( CConsole* c, const char* cmd )
{
	return c->GetBool( cmd );
}

void execute_console_command_deferred	(CConsole* c, const char* string_to_execute)
{
	g_pEventManager->Event.Defer	("KERNEL:console", size_t(xr_strdup(string_to_execute)) );
}

class CCC_ScriptLuaCommand : public IConsole_Command {
	// The registered name is a string of the VM, the command and its key in the console outlive it
	shared_str OwnedName;
	CScriptEngine* Owner = nullptr;

public:
	xr_vector<shared_str> m_fill_tips;
	luabind::functor<void> functor;

	CCC_ScriptLuaCommand(const char* N, luabind::functor<void>& funct, const char* m_tips_string) : IConsole_Command(N)
	{
		OwnedName = N;
		cName = OwnedName.c_str();
		bEmptyArgsHandled = true;
		functor = funct;
		Owner = CScriptEngine::EngineFromState(functor.lua_state());

		int cnt = _GetItemCount(m_tips_string);
		m_fill_tips.reserve(cnt);

		for (int i = 0; i < cnt; ++i)
		{
			string128 tmp;
			m_fill_tips.push_back(_GetItem(m_tips_string, i, tmp));
		}
	};

	void ReleaseEngine(const CScriptEngine* Engine)
	{
		if (Owner == Engine)
		{
			functor.reset();
			Owner = nullptr;
		}
	}

	virtual void Execute(const char* args) override
	{
		if (!functor.is_valid())
		{
			Msg("! Script command '%s' is not registered in the current game", Name());
			return;
		}

		int cnt = _GetItemCount(args);
		luabind::object params_to_lua = luabind::newtable(functor.lua_state());

		for (int i = 0; i < cnt; ++i)
		{
			string128 tmp;
			params_to_lua[i + 1] = _GetItem(args, i, tmp);
		}

		functor(params_to_lua);
	}

	virtual void fill_tips(vecTips& tips, u32 mode) override
	{
		tips = m_fill_tips;
		IConsole_Command::fill_tips(tips, mode);
	}
};

void registerLuaCommand(CConsole* c, const char* command_name, luabind::functor<void> functor, const char* m_tips_string)
{
	if (!command_name)
	{
		ai().script_engine().script_log(ScriptStorage::eLuaMessageTypeError, "! Error missing lua command name");
		return;
	}
	auto it = c->Commands.find(command_name);

	if (it != c->Commands.end())
	{
		if (CCC_ScriptLuaCommand* new_cmd = smart_cast<CCC_ScriptLuaCommand*>(it->second))
		{
			// The destructor removes the command from the console
			delete new_cmd;
		}
	}

	CCC_ScriptLuaCommand* new_cmd = new CCC_ScriptLuaCommand(command_name, functor, m_tips_string);
	c->Commands[new_cmd->Name()] = new_cmd;
}

void ScriptConsole::ReleaseEngine(const CScriptEngine* Engine)
{
	if (Console == nullptr || Engine == nullptr)
	{
		return;
	}

	// The commands stay registered without a function: this may run on the loading thread,
	// where the command list must not be changed. The next registration replaces them.
	for (const auto& [Name, Command] : Console->Commands)
	{
		if (CCC_ScriptLuaCommand* ScriptCommand = smart_cast<CCC_ScriptLuaCommand*>(Command))
		{
			ScriptCommand->ReleaseEngine(Engine);
		}
	}
}

#pragma optimize("s",on)
void console_registrator::script_register(lua_State *L)
{
	module(L)
	[
		def("get_console",					&console),

		class_<CConsole>("CConsole")
			.def("execute", &CConsole::Execute)
			.def("execute_script",			&CConsole::ExecuteScript)
			.def("show",					&CConsole::Show)
			.def("hide",					&CConsole::Hide)

			.def("register_lua_command",	&registerLuaCommand)

			.def("get_string",				&CConsole::GetString)
			.def("get_integer",				&get_console_integer)
			.def("get_bool",				&get_console_bool)
			.def("get_float",				&get_console_float)
			.def("get_token",				&CConsole::GetToken)
	];
}