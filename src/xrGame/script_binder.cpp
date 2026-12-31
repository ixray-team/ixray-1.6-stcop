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
#include "../xrEngine/IGame_Level.h"
#include "script_game_object.h"
#include "GameObject.h"
#include "Level.h"
#include "../xrServerEntities/clsid_game.h"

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

namespace ScriptBinding
{
bool HasActor()
{
	if (g_pScriptEngine == nullptr)
		return false;

	const luabind::object db = luabind::get_globals(g_pScriptEngine->lua())["db"];
	if (!db.is_valid() || db.type() == LUA_TNIL)
		return false;

	const luabind::object actor = db["actor"];
	return actor.is_valid() && actor.type() != LUA_TNIL;
}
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
	{
		return;
	}

	// Levels without the LevelScripts resource (sandbox/viewer degraded
	// sessions) run scriptless on purpose: attaching a binder would execute
	// alife-dependent game scripts on the shared Lua state and error out
	// (or, parallel to a running game, collide with its script globals).
	if (g_pGameLevel != nullptr && !g_pGameLevel->HasLevelResource(ELevelResource::LevelScripts))
	{
		return;
	}

	const char* Binding = pSettings->r_string(section, "script_binding");
	// An empty override explicitly disables a binder inherited from a parent section.
	if (!Binding || !*Binding)
	{
		return;
	}

	luabind::functor<void>	lua_function;
	if (!ai().script_engine().functor(Binding, lua_function))
	{
		ai().script_engine().script_log(ScriptStorage::eLuaMessageTypeError, "function %s is not loaded!", pSettings->r_string(section, "script_binding"));
		return;
	}

	CGameObject* game_object = smart_cast<CGameObject*>(this);

	try
	{
		auto script_obj = game_object ? game_object->lua_game_object() : nullptr;
		lua_function(script_obj);
	}
	catch (...)
	{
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
			clear();
		}
	}
}

void CScriptBinder::set_client_data_version(u16 version)
{
	m_object_id_size = u8(version < SPAWN_VERSION_SCRIPT_U32_ID ? sizeof(u16) : sizeof(u32));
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
			if (object->s_name == "smart_terrain")
				Msg("! SMART_TERRAIN native binder threw: id=%u", object->ID);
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
			clear();
		}
	}

	if (m_object != nullptr)
	{
		m_object->m_object = nullptr;
		xr_delete(m_object);
	}
}

void CScriptBinder::set_object(CScriptBinderObject* object)
{
	if (IsGameTypeSingleCompatible())
	{
		IVERIFY(object);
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
	if (m_object && (g_pGameLevel == nullptr || !Level().IsWorldTeardown()))
	{
		try {
			m_object->shedule_Update(time_delta);
		}
		catch (...) {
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
			clear			();
		}
	}
}

void CScriptBinder::load			(IReader &input_packet)
{
	PROF_EVENT("CScriptBinder::load")
	input_packet.set_script_object_id_size(m_object_id_size);
	if (m_object) {
		try {
			m_object->load	(&input_packet);
		}
		catch(...) {
			clear			();
		}
	}
}

void CScriptBinder::Serialize(ISaveObject& Object)
{
	if (m_object) {
		try {
			m_object->Serialize(&Object);
		}
		catch (...) {
			clear();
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
			clear			();
		}
	}
	return							(false);
}

void CScriptBinder::net_Relcase		(CObject *object)
{
	// Destruction callbacks still release each binder's own resources. The
	// discarded world needs no N-by-N Lua notifications or argument wrappers.
	if (!m_object || (g_pGameLevel && Level().IsWorldTeardown()))
	{
		return;
	}
	PROF_EVENT("CScriptBinder::net_Relcase")
	CGameObject						*game_object = object->cast_game_object();
	// Autonomous native crows do not own script links. Explicitly scripted
	// flyers retain notification semantics during ordinary online/offline changes.
	if (game_object && game_object->CLS_ID == CLSID_AI_SCAVENGER_CROW && !game_object->ScriptCallbacksEnabled())
	{
		return;
	}

	if (m_object && m_object->has_net_relcase())
	{
		PROF_EVENT("CScriptBinder::net_Relcase")
		CGameObject *game_object = object->cast_game_object();
		
		if (game_object)
		{
			try 
			{
				m_object->net_Relcase(game_object->lua_game_object());
			}
			catch(...)
			{
				clear();
			}
		}
	}
}
