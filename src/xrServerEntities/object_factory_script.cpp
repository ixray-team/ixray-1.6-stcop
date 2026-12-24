////////////////////////////////////////////////////////////////////////////
//	Module 		: object_factory_script.cpp
//	Created 	: 27.05.2004
//  Modified 	: 28.06.2004
//	Author		: Dmitriy Iassenev
//	Description : Object factory script export
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "pch_script.h"

#include "object_factory.h"
#include "ai_space.h"
#include "../xrScripts/script_engine.h"
#include "object_item_script.h"
#ifndef NO_XR_GAME
#	include "console_registrator.h"
#endif
#include <luabind/detail/class_cache.hpp>

class CSE_Abstract;
class CSE_ALifeObject;
class CSE_ALifeDynamicObject;
class CSE_ALifeSmartZone;
class CSE_ALifeCreatureActor;
class CALifeSimulator;
class CALifeSmartTerrainTask;

namespace ScriptFactoryDetail
{
	template <typename T>
	void ResetClassCache()
	{
#ifdef LUABIND_NOT_THREADSAFE
		luabind::detail::class_cache<T>::state = nullptr;
		luabind::detail::class_cache<T>::class_ = nullptr;
#endif
	}
}

void CObjectFactory::register_script_class	(const char* client_class, const char* server_class, const char* clsid, const char* script_clsid)
{
#ifndef NO_XR_GAME
	luabind::object				client;
	if (!ai().script_engine().function_object(client_class,client,LUA_TUSERDATA)) {
		ai().script_engine().script_log	(eLuaMessageTypeError,"Cannot register class %s",client_class);
		return;
	}
#endif
	luabind::object				server;
	if (!ai().script_engine().function_object(server_class,server,LUA_TUSERDATA)) {
		ai().script_engine().script_log	(eLuaMessageTypeError,"Cannot register class %s",server_class);
		return;
	}
	
	add							(
		new CObjectItemScript(
#ifndef NO_XR_GAME
			client,
#endif
			server,
			TEXT2CLSID(clsid),
			script_clsid
		)
	);
}

void CObjectFactory::register_script_class			(const char* unknown_class, const char* clsid, const char* script_clsid)
{
	luabind::object				creator;
	if (!ai().script_engine().function_object(unknown_class,creator,LUA_TUSERDATA)) {
		ai().script_engine().script_log	(eLuaMessageTypeError,"Cannot register class %s",unknown_class);
		return;
	}
	add							(
		new CObjectItemScript(
#ifndef NO_XR_GAME
			creator,
#endif
			creator,
			TEXT2CLSID(clsid),
			script_clsid
		)
	);
}

void CObjectFactory::register_script_classes()
{
	ai();
}

const CObjectItemAbstract* CObjectFactory::FindItem(const CLASS_ID& clsid) const
{
	actualize();
	const auto it = std::find_if(m_clsids.begin(), m_clsids.end(), CObjectItemPredicateCLSID(clsid));
	return it == m_clsids.end() ? nullptr : *it;
}

void CObjectFactory::release_script_engine(const CScriptEngine* engine) const
{
	for (CObjectItemAbstract* item : m_clsids)
	{
		if (CObjectItemScript* scriptItem = dynamic_cast<CObjectItemScript*>(item))
			scriptItem->ReleaseCreators(engine);
	}

#ifndef NO_XR_GAME
	ScriptConsole::ReleaseEngine(engine);
#endif
}

void CObjectFactory::init_script(const char* str)
{
	luabind::functor<void>	result;

	if (!ai().script_engine().functor(str, result)) 
	{
		ai().script_engine().script_log(eLuaMessageTypeError, "Cannot load class registrator %s!", str);
		return;
	}

	result(const_cast<CObjectFactory*>(&object_factory()));
}

void CObjectFactory::export_classes(lua_State* L)
{
	ScriptFactoryDetail::ResetClassCache<CSE_Abstract>();
	ScriptFactoryDetail::ResetClassCache<CSE_ALifeObject>();
	ScriptFactoryDetail::ResetClassCache<CSE_ALifeDynamicObject>();
	ScriptFactoryDetail::ResetClassCache<CSE_ALifeSmartZone>();
	ScriptFactoryDetail::ResetClassCache<CSE_ALifeCreatureActor>();
	ScriptFactoryDetail::ResetClassCache<CALifeSimulator>();
	ScriptFactoryDetail::ResetClassCache<CALifeSmartTerrainTask>();
	extern void export_classes(lua_State * L);
	export_classes(L);
}

using namespace luabind;

struct CInternal{};

void CObjectFactory::register_script	() const
{
	actualize					();

	ScriptFactoryDetail::ResetClassCache<CInternal>();
	luabind::class_<CInternal>	instance("clsid");
	const_iterator I = clsids().begin(), B = I;
	const_iterator E = clsids().end();
	for (; I != E; ++I)
		instance = std::move(instance).enum_("_clsid")[luabind::value(*(*I)->script_clsid(), int(I - B))];

	lua_State* L = ai().script_engine().lua();
	luabind::module(L)[std::move(instance)]; // это представление нельзя обработать как таблицу

	lua_newtable(L);
	I = B;
	for (; I != E; ++I)
	{
		lua_pushinteger(L, int(I - B));
		lua_setfield(L, -2, *(*I)->script_clsid());
	}
	lua_setglobal(L, "clsid_table"); // это представление можно обработать как таблицу :)
}

#pragma optimize("s",on)
void CObjectFactory::script_register(lua_State *L)
{
	module(L)
	[
		class_<CObjectFactory>("object_factory")
			.def("register",	(void (CObjectFactory::*)(const char*,const char*,const char*,const char*))(&CObjectFactory::register_script_class))
			.def("register",	(void (CObjectFactory::*)(const char*,const char*,const char*))(&CObjectFactory::register_script_class))
	];
}
