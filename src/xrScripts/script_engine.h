////////////////////////////////////////////////////////////////////////////
//	Module 		: script_engine.h
//	Created 	: 01.04.2004
//  Modified 	: 01.04.2004
//	Author		: Dmitriy Iassenev
//	Description : XRay Script Engine
////////////////////////////////////////////////////////////////////////////

#pragma once

#include "script_storage.h"
#include "script_export_space.h"
#include "script_space_forward.h"
#include "../xrCore/Containers/associative_vector.h"
#include "script_engine_space.h"

class CScriptProcess;
class CScriptThread;
class CScriptIniFile;
struct lua_State;
struct lua_Debug;

class SCRIPTS_API CScriptEngine :
	public CScriptStorage 
{
public:
	typedef CScriptStorage											inherited;
	typedef ScriptEngine::EScriptProcessors							EScriptProcessors;
	typedef associative_vector<EScriptProcessors,CScriptProcess*>	CScriptProcessStorage;

	//Alun: Allow directory structuring for scripts
	using	script_list_type = xr_string_map<xr_string, xr_string>;
	script_list_type xray_scripts;

#if defined(IXRAY_UNIT_TEST)
	struct SScriptCoverage
	{
		static constexpr u32 MaxModules = 512;
		bool Capture = false;
		u64 Calls = 0;
		u64 Errors = 0;
		u64 DroppedCalls = 0;
		xr_string_map<xr_string, u64> Modules;
	};
	SScriptCoverage ScriptCoverage;
	void StartScriptCoverage();
	void StopScriptCoverage();
#endif

private:
#if defined(IXRAY_UNIT_TEST)
	void UpdateScriptCoverageHooks();
#endif
	bool						m_reload_modules;
	// _g is loaded into _G, so namespace_loaded cannot tell that it has already run
	bool						GlobalScriptLoaded = false;

protected:
	CScriptProcessStorage		m_script_processes;
	int							m_stack_level;
	shared_str					m_class_registrators;

private:
	string128					m_last_no_file;
	u32							m_last_no_file_length;
	xr_hash_map<xr_string, CScriptIniFile*> IniCache;
	xrCriticalSection IniCacheLock;

	friend class CScriptIniFile;
	void ClearIniCache();
	void ReleaseCachedIni(CScriptIniFile* File);

			bool				no_file_exists				(const char* file_name, u32 string_length);
			void				add_no_file					(const char* file_name, u32 string_length);

public:
								CScriptEngine				();
	virtual						~CScriptEngine				();
			void				init						();
	virtual	void				unload						();
	static	int					lua_panic					(lua_State *L);
	static	void				lua_error					(lua_State *L);
	static	int					lua_pcall_failed			(lua_State *L);
	static	int					lua_pcall_message			(lua_State *L);
#ifdef DEBUG_DRAW
	static	void				lua_hook_call				(lua_State *L, lua_Debug *dbg);
#endif // #ifdef DEBUG_DRAW
			void				setup_callbacks				();
		static CScriptEngine* EngineFromState(lua_State* L);
			CScriptIniFile* GetCachedIni(const char* Name);
			void				load_common_scripts			();
			bool				load_file					(const char*	caScriptName, const char* namespace_name);
	IC		CScriptProcess		*script_process				(const EScriptProcessors &process_id) const;
	IC		void				add_script_process			(const EScriptProcessors &process_id, CScriptProcess *script_process);
			void				remove_script_process		(const EScriptProcessors &process_id);
			void				setup_auto_load				();
			void				process_file_if_exists		(const char* file_name, bool warn_if_not_exist);
			void				process_file				(const char* file_name);
			void				process_file				(const char* file_name, bool reload_modules);
			bool				function_object				(const char* function_to_call, luabind::object &object, int type = LUA_TFUNCTION);
			void				register_script_classes		();
	IC		void				parse_script_namespace		(const char* function_to_call, LPSTR name_space, u32 const namespace_size, LPSTR function, u32 const function_size);

	template <typename _result_type>
	IC		bool				functor						(const char* function_to_call, luabind::functor<_result_type> &lua_function);

	virtual	void				on_error					(lua_State* state);
			void				collect_all_garbage			();
			bool				BakeApi						(const char* FilePath);

	DECLARE_SCRIPT_REGISTER_FUNCTION
};

extern SCRIPTS_API CScriptEngine* g_pScriptEngine;

#include "script_engine_inline.h"