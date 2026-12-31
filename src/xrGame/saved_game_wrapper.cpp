////////////////////////////////////////////////////////////////////////////
//	Module 		: saved_game_wrapper.cpp
//	Created 	: 21.02.2006
//  Modified 	: 21.02.2006
//	Author		: Dmitriy Iassenev
//	Description : saved game wrapper class
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "saved_game_wrapper.h"
#include "alife_time_manager.h"
#include "alife_object_registry.h"
#include "xrServer_Objects_ALife_Monsters.h"
#include "ai_space.h"
#include "game_graph.h"
#include "alife_simulator_header.h"
#include "alife_simulator.h"
#include "alife_spawn_registry.h"
#include "../xrEngine/string_table.h"
#include <../xrCore/Save/SaveManager.h>

extern const char* alife_section;

const char* CSavedGameWrapper::saved_game_full_name	(const char* saved_game_name, string_path& result, const char* extension)
{
	string_path					temp;
	xr_strconcat(temp,saved_game_name,extension);
	FS.update_path				(result,"$game_saves$",temp);
	return						(result);
}

bool CSavedGameWrapper::saved_game_exist		(const char* saved_game_name)
{
	if (!saved_game_name || !saved_game_name[0])
		return false;

	string_path					file_name;
	return FS.exist(saved_game_full_name(saved_game_name, file_name, IXRAY_DEF_SAVE_EXTENSION));
}

bool CSavedGameWrapper::valid_saved_game		(IReader &stream)
{
	stream.rewind();
	if (stream.length() < 12)
		return					(false);

	if (EngineExternal()[EEngineExternalSystem::AdvancedSerialization])
	{
		ESaveVariableType type;
		stream.r(&type, sizeof(ESaveVariableType));
		if (type != ESaveVariableType::t_chunk) {
			return false;
		}
	} else
	{
		if (stream.r_u32() != u32(-1))
		{
			return					(false);
		}

		if (stream.r_u32() < ALIFE_VERSION)
		{
			return					(false);
		}
	}

	return						(true);
}

bool CSavedGameWrapper::valid_saved_game		(const char* saved_game_name)
{
	if (!saved_game_exist(saved_game_name))
		return false;

	string_path					file_name;
	saved_game_full_name(saved_game_name, file_name, IXRAY_DEF_SAVE_EXTENSION);
	IReader						*stream = FS.r_open(file_name);
	if (!stream)
		return false;

	const bool result = valid_saved_game(*stream);
	FS.r_close					(stream);
	return						(result);
}

CSavedGameWrapper::CSavedGameWrapper			(const char* saved_game_name)
{
	CALifeTimeManager time_manager(alife_section);
	m_game_time = time_manager.game_time();
	m_actor_health = 1.f;
	m_level_id = _LEVEL_ID(-1);
	m_level_name = "";

	if (!saved_game_exist(saved_game_name))
		return;

	string_path					file_name;
	saved_game_full_name(saved_game_name, file_name, IXRAY_DEF_SAVE_EXTENSION);
	IReader						*stream = FS.r_open(file_name);
	if (!stream)
	{
		Msg("! Cannot open saved game %s", file_name);
		return;
	}

	if (!valid_saved_game(*stream)) {
		FS.r_close				(stream);
		return;
	}

	if (EngineExternal()[EEngineExternalSystem::AdvancedSerialization])
	{
		SGameInfoFast data;
		if (!CSaveManager::GetInstance().GetGameInfoFast(stream, data)) {
			FS.r_close(stream);
			return;
		}
		m_game_time = data.m_game_time;
		m_actor_health = data.m_actor_health;
		m_level_id = data.m_level_id;
		m_level_name = data.m_level_name;
		FS.r_close(stream);
		return;
	}

	u32							source_count = stream->r_u32();
	void						*source_data = xr_malloc(source_count);
	rtc_decompress				(source_data,source_count,stream->pointer(),stream->length() - 3*sizeof(u32));
	FS.r_close					(stream);

	IReader						reader(source_data,source_count);

	{
		CALifeTimeManager		time_manager(alife_section);
		time_manager.load		(reader);
		m_game_time				= time_manager.game_time();
	}

	{
		R_ASSERT2				(reader.find_chunk(OBJECT_CHUNK_DATA),"Can't find chunk OBJECT_CHUNK_DATA!");
		u32						count = reader.r_u32();
		VERIFY					(count > 0);
		CSE_ALifeDynamicObject	*object = CALifeObjectRegistry::get_object(reader);
		VERIFY					(object->ID == 0);
		CSE_ALifeCreatureActor	*actor = smart_cast<CSE_ALifeCreatureActor*>(object);
		VERIFY					(actor);

		m_actor_health			= actor->get_health();

		IReader* chunk			= reader.open_chunk(SPAWN_CHUNK_DATA);
		R_ASSERT2				(chunk,"Spawn version mismatch - REBUILD SPAWN!");

		string_path				spawn_file_name;
		{
			IReader* sub_chunk	= chunk->open_chunk(0);
			if (!sub_chunk) {
				chunk->close	();
				F_entity_Destroy(object);
				m_level_id		= _LEVEL_ID(-1);
				m_level_name	= "";
				return;
			}
			sub_chunk->r_stringZ(spawn_file_name, sizeof(spawn_file_name));
			sub_chunk->close	();
		}

		chunk->close			();

		if (!FS.exist(file_name, "$game_spawn$", spawn_file_name, ".spawn")) {
			F_entity_Destroy	(object);
			m_level_id			= _LEVEL_ID(-1);
			m_level_name		= "";
			return;
		}

		IReader* spawn			= nullptr;
		bool b_destroy_spawn = true;
		if(ai().get_alife() && ai().alife().spawns().get_spawn_name()==spawn_file_name)
		{
			spawn				= ai().alife().spawns().get_spawn_file();
			b_destroy_spawn		= false;
		}else
			spawn				= FS.r_open(file_name);

		if (!spawn) {
			F_entity_Destroy	(object);
			m_level_id			= _LEVEL_ID(-1);
			m_level_name		= "";
			return;
		}

		chunk					= spawn->open_chunk(4);
		if (!chunk) 
		{
			string_path graph_path;
			FS.update_path(graph_path, "$game_data$", GRAPH_NAME);
			chunk = FS.r_open(graph_path);
		}

		if (!chunk)
		{
			F_entity_Destroy	(object);
			if(b_destroy_spawn)
				FS.r_close		(spawn);
			m_level_id			= _LEVEL_ID(-1);
			m_level_name		= "";
			return;
		}

		{
			CGameGraph			graph(*chunk);
			const CGameGraph::CVertex* vertex = graph.vertex(object->m_tGraphID);
			if (vertex == nullptr)
			{
				Msg("! Saved actor graph vertex %u is unavailable in a graph with %u vertices", object->m_tGraphID, graph.header().vertex_count());
				m_level_id = _LEVEL_ID(-1);
				m_level_name = "";
			}
			else
			{
				m_level_id = vertex->level_id();
				if (graph.header().level_exist(m_level_id))
					m_level_name = graph.header().level(m_level_id).name();
				else
					m_level_name = g_pStringTable->translate("ui_st_error");
			}
		}

		chunk->close			();
		if(b_destroy_spawn)
			FS.r_close		(spawn);
		F_entity_Destroy		(object);
	}

	xr_free						(source_data);
}
