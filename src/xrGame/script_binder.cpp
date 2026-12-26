////////////////////////////////////////////////////////////////////////////
//	Module 		: script_binder.cpp
//	Created 	: 26.03.2004
//  Modified 	: 26.03.2004
//	Author		: Dmitriy Iassenev
//	Description : Script objects binder
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "pch_script.h"
#include "ai_space.h"
#include "../xrScripts/script_engine.h"
#include "script_binder.h"
#include "xrServer_Objects_ALife.h"
#include "script_binder_object.h"
#include "script_game_object.h"
#include "GameObject.h"
#include "Level.h"

#ifdef IXR_WINDOWS
// Runs before unwinding, while Lua and engine stacks still point at failed call.
static int LogEngineFailure(const EXCEPTION_POINTERS* Failure)
{
	constexpr DWORD CppException = 0xE06D7363;
	const DWORD Code = Failure->ExceptionRecord->ExceptionCode;
	if (Code == CppException || Code == EXCEPTION_STACK_OVERFLOW)
	{
		return EXCEPTION_CONTINUE_SEARCH;
	}

	Msg("! [LUA] Engine failure 0x%08x inside script call", Code);

	lua_State* State = ai().script_engine().lua();
	lua_Debug Info = {};
	constexpr int MaxLevels = 16;
	for (int StackLevel = 0; StackLevel < MaxLevels && lua_getstack(State, StackLevel, &Info); ++StackLevel)
	{
		lua_getinfo(State, "nSl", &Info);
		Msg("! [LUA] %2d : %s(%d) : %s", StackLevel, Info.short_src, Info.currentline, Info.name ? Info.name : "");
	}

	LogStackTrace("engine stack trace:");
	return EXCEPTION_CONTINUE_SEARCH;
}
#endif

static void UpdateBinder(CScriptBinderObject* Binder, u32 TimeDelta)
{
#ifdef IXR_WINDOWS
	__try
	{
		Binder->shedule_Update(TimeDelta);
	}
	__except (LogEngineFailure(GetExceptionInformation()))
	{
	}
#else
	Binder->shedule_Update(TimeDelta);
#endif
}

void CScriptBinder::ReportFailure(const char* Method)
{
	const CGameObject* Object = smart_cast<CGameObject*>(this);
	Msg("! [LUA] Script binder of object [%s] failed in %s and is removed, its scripts will not run until next load", Object ? Object->cName().c_str() : "unknown", Method);
}

CScriptBinder::CScriptBinder		()
{
	init					();
}

CScriptBinder::~CScriptBinder		()
{
	VERIFY					(!m_object);
}

void CScriptBinder::init			()
{
	m_object				= 0;
}

void CScriptBinder::clear			()
{
	try {
		xr_delete			(m_object);
	}
	catch(...) {
		m_object			= 0;
	}
	init					();
}

void CScriptBinder::reinit			()
{
	if (m_object) {
		try {
			m_object->reinit	();
		}
		catch(...) {
			ReportFailure("reinit");
			clear			();
		}
	}
}

void CScriptBinder::Load			(const char* section)
{
}

void CScriptBinder::reload(const char* section)
{
	PROF_EVENT("CScriptBinder::reload");

	VERIFY(!m_object);
	if (!pSettings->line_exist(section, "script_binding"))
		return;

	luabind::functor<void>	lua_function;
	if (!ai().script_engine().functor(pSettings->r_string(section, "script_binding"), lua_function))
	{
		ai().script_engine().script_log(ScriptStorage::eLuaMessageTypeError, "function %s is not loaded!", pSettings->r_string(section, "script_binding"));
		return;
	}

	CGameObject* game_object = smart_cast<CGameObject*>(this);

	try
	{
		lua_function(game_object ? game_object->lua_game_object() : 0);
	}
	catch (...)
	{
		ReportFailure("reload");
		clear();
		return;
	}

	if (m_object)
	{
		try
		{
			m_object->reload(section);
		}
		catch (...)
		{
			ReportFailure("reload");
			clear();
		}
	}
}

bool CScriptBinder::net_Spawn(CSE_Abstract* DC)
{
	PROF_EVENT("CScriptBinder::net_Spawn");
	CSE_Abstract* abstract = (CSE_Abstract*)DC;
	CSE_ALifeObject* object = smart_cast<CSE_ALifeObject*>(abstract);

	if (object && m_object)
	{
		try
		{
			return m_object->net_Spawn(object);
		}
		catch (...)
		{
			ReportFailure("net_Spawn");
			clear();
		}
	}

	return true;
}

void CScriptBinder::net_Destroy()
{
	PROF_EVENT("CScriptBinder::net_Destroy");
	if (m_object)
	{
		try
		{
			m_object->net_Destroy();
		}
		catch(...)
		{
			ReportFailure("net_Destroy");
			clear();
		}
	}

	xr_delete(m_object);
}

void CScriptBinder::set_object(CScriptBinderObject* object)
{
	if (IsGameTypeSingleCompatible())
	{
		VERIFY2(!m_object, "Cannot bind to the object twice!");
		m_object = object;
	}
	else
	{
		xr_delete(object);
	}
}

void CScriptBinder::shedule_Update(u32 time_delta)
{
	PROF_EVENT("CScriptBinder::shedule_Update");
	if (m_object)
	{
		try {
			UpdateBinder(m_object, time_delta);
		}
		catch (...) {
			ReportFailure("shedule_Update");
			g_pScriptEngine->print_stack();
			clear();
		}
		
	}
}

void CScriptBinder::save			(NET_Packet &output_packet)
{
	PROF_EVENT("CScriptBinder::save")
	if (m_object) {
		try {
			m_object->save	(&output_packet);
		}
		catch(...) {
			ReportFailure("save");
			clear			();
		}
	}
}

void CScriptBinder::load			(IReader &input_packet)
{
	PROF_EVENT("CScriptBinder::load")
	if (m_object) {
		try {
			m_object->load	(&input_packet);
		}
		catch(...) {
			ReportFailure("load");
			clear			();
		}
	}
}

bool CScriptBinder::net_SaveRelevant()
{
	if (m_object) {
		try {
			return			(m_object->net_SaveRelevant());
		}
		catch(...) {
			ReportFailure("net_SaveRelevant");
			clear			();
		}
	}
	return							(false);
}

void CScriptBinder::net_Relcase		(CObject *object)
{
	PROF_EVENT("CScriptBinder::net_Relcase")
	CGameObject						*game_object = object->cast_game_object();
	if (m_object && game_object) {
		try {
			m_object->net_Relcase	(game_object->lua_game_object());
		}
		catch(...) {
			ReportFailure("net_Relcase");
			clear			();
		}
	}
}
