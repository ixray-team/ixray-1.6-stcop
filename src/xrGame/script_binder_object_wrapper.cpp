////////////////////////////////////////////////////////////////////////////
//	Module 		: script_binder_object_wrapper.cpp
//	Created 	: 29.03.2004
//  Modified 	: 29.03.2004
//	Author		: Dmitriy Iassenev
//	Description : Script object binder wrapper
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "pch_script.h"
#include "../xrScripts/script_engine.h"
#include "script_binder_object_wrapper.h"
#include "script_game_object.h"
#include "xrServer_Objects_ALife.h"

CScriptBinderObjectWrapper::CScriptBinderObjectWrapper	(CScriptGameObject *object) :
	CScriptBinderObject	(object)
{
}

CScriptBinderObjectWrapper::~CScriptBinderObjectWrapper ()
{
}

void CScriptBinderObjectWrapper::reinit					()
{
	luabind::call_member<void>		(this,"reinit");
}

void CScriptBinderObjectWrapper::reinit_static			(CScriptBinderObject *script_binder_object)
{
	script_binder_object->CScriptBinderObject::reinit	();
}

void CScriptBinderObjectWrapper::reload					(const char* section)
{
	luabind::call_member<void>		(this,"reload",section);
}

void CScriptBinderObjectWrapper::reload_static			(CScriptBinderObject *script_binder_object, const char* section)
{
	script_binder_object->CScriptBinderObject::reload	(section);
}

bool CScriptBinderObjectWrapper::net_Spawn				(SpawnType DC)
{
	return							(luabind::call_member<bool>(this,"net_spawn",DC));
}

bool CScriptBinderObjectWrapper::net_Spawn_static		(CScriptBinderObject *script_binder_object, SpawnType DC)
{
	return							(script_binder_object->CScriptBinderObject::net_Spawn(DC));
}

void CScriptBinderObjectWrapper::net_Destroy			()
{
	luabind::call_member<void>		(this,"net_destroy");
}

void CScriptBinderObjectWrapper::net_Destroy_static		(CScriptBinderObject *script_binder_object)
{
	script_binder_object->CScriptBinderObject::net_Destroy();
}

void CScriptBinderObjectWrapper::net_Import				(NET_Packet *net_packet)
{
	luabind::call_member<void>		(this,"net_import",net_packet);
}

void CScriptBinderObjectWrapper::net_Import_static		(CScriptBinderObject *script_binder_object, NET_Packet *net_packet)
{
	script_binder_object->CScriptBinderObject::net_Import	(net_packet);
}

void CScriptBinderObjectWrapper::net_Export				(NET_Packet *net_packet)
{
	luabind::call_member<void>		(this,"net_export",net_packet);
}

void CScriptBinderObjectWrapper::net_Export_static		(CScriptBinderObject *script_binder_object, NET_Packet *net_packet)
{
	script_binder_object->CScriptBinderObject::net_Export	(net_packet);
}

namespace ScriptBinderDiagnostics
{
	struct UpdateContext
	{
		CScriptGameObject* Object;
		u32 Delta;

		void Write(lua_State* State) const
		{
			const char* Section = Object ? Object->Section() : nullptr;
			if (!Section)
			{
				Msg("[LUA] binder.update frame=%u dt=%u object unavailable", Device.dwFrame, Delta);
				return;
			}

			const u32 Id = Object->ID();
			const char* Name = Object->Name();
			Msg("[LUA] binder.update frame=%u dt=%u object=%s id=%u section=%s", Device.dwFrame, Delta, Name ? Name : "<unnamed>", Id, Section);
			if (!lua_checkstack(State, 4))
			{
				return;
			}

			// Never invoke script autoload or metamethods while reporting an error.
			const int Top = lua_gettop(State);
			const xr_scope_exit RestoreStack([State, Top] { lua_settop(State, Top); });
			lua_pushliteral(State, "db");
			lua_rawget(State, LUA_GLOBALSINDEX);
			if (!lua_istable(State, -1))
			{
				return;
			}
			lua_pushliteral(State, "storage");
			lua_rawget(State, -2);
			if (!lua_istable(State, -1))
			{
				return;
			}
			lua_rawgeti(State, -1, Id);
			if (!lua_istable(State, -1))
			{
				return;
			}

			for (const char* Field : { "ini_filename", "active_scheme", "active_section", "loaded_ini_filename", "loaded_active_section" })
			{
				lua_pushstring(State, Field);
				lua_rawget(State, -2);
				if (lua_type(State, -1) == LUA_TSTRING)
				{
					Msg("[LUA] db.storage[%u].%s=%.512s", Id, Field, lua_tostring(State, -1));
				}
				lua_pop(State, 1);
			}
		}
	};
}

void CScriptBinderObjectWrapper::shedule_Update(u32 time_delta)
{
	ScriptBinderDiagnostics::UpdateContext Context { m_object, time_delta };
	auto& Logger = CScriptEngine::ErrorContext();
	const auto Previous = Logger;
	const xr_scope_exit RestoreLogger([&] { Logger = Previous; });
	Logger = xr_make_delegate(&Context, &ScriptBinderDiagnostics::UpdateContext::Write);
	luabind::call_member<void>(this, "update", time_delta);
}

void CScriptBinderObjectWrapper::shedule_Update_static	(CScriptBinderObject *script_binder_object, u32 time_delta)
{
	script_binder_object->CScriptBinderObject::shedule_Update	(time_delta);
}

void CScriptBinderObjectWrapper::save					(NET_Packet *output_packet)
{
	luabind::call_member<void>		(this,"save",output_packet);
}

void CScriptBinderObjectWrapper::save_static			(CScriptBinderObject *script_binder_object, NET_Packet *output_packet)
{
	script_binder_object->CScriptBinderObject::save		(output_packet);
}

void CScriptBinderObjectWrapper::load					(IReader *input_packet)
{
	luabind::call_member<void>		(this,"load",input_packet);
}

void CScriptBinderObjectWrapper::load_static			(CScriptBinderObject *script_binder_object, IReader *input_packet)
{
	script_binder_object->CScriptBinderObject::load		(input_packet);
}

bool CScriptBinderObjectWrapper::net_SaveRelevant		()
{
	return							(luabind::call_member<bool>(this,"net_save_relevant"));
}

bool CScriptBinderObjectWrapper::net_SaveRelevant_static(CScriptBinderObject *script_binder_object)
{
	return							(script_binder_object->CScriptBinderObject::net_SaveRelevant());
}

void CScriptBinderObjectWrapper::net_Relcase			(CScriptGameObject *object)
{
	static const bool isSoC = EngineExternal().ShadowOfChernobylMode();
	if (isSoC)
	{
		luabind::call_member<void>		(this,"net_Relcase",object);
	}
}

void CScriptBinderObjectWrapper::net_Relcase_static		(CScriptBinderObject *script_binder_object, CScriptGameObject *object)
{
	script_binder_object->CScriptBinderObject::net_Relcase	(object);
}