#pragma once

#include "../xrScripts/script_export_space.h"

class CScriptEngine;

struct console_registrator{
	DECLARE_SCRIPT_REGISTER_FUNCTION
};

namespace ScriptConsole
{
	// Must be called before the VM of the engine is closed: commands keep references to its functions
	void ReleaseEngine(const CScriptEngine* Engine);
}
