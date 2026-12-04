////////////////////////////////////////////////////////////////////////////
//	Module 		: game_spawn_constructor.cpp
//	Created 	: 16.10.2004
//  Modified 	: 16.10.2004
//	Author		: Dmitriy Iassenev
//	Description : Game spawn constructor
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "game_spawn_constructor.h"
#include "object_broker.h"
#include "level_spawn_constructor.h"
#include "xrServer_Objects_ALife_All.h"
#include "../xrAI.h"
#include "server_entity_wrapper.h"
#include "../factory_api.h"
#include "../Graph/graph_engine.h"
#include "patrol_path_storage.h"
#include "../../UI/CompilersUI.h"

extern const char* GAME_CONFIG;
extern const char* generate_temp_file_name(const char* header0, const char* header1, string_path& buffer);

static void* __cdecl luabind_allocator(void* context, const void* pointer, size_t const size) {
	if (!size) {
		void* non_const_pointer = const_cast<LPVOID>(pointer);
		xr_free(non_const_pointer);
		return nullptr;
	}

	if (!pointer) {
		return xr_malloc(size);
	}

	void* non_const_pointer = const_cast<LPVOID>(pointer);
	return xr_realloc(non_const_pointer, size);
}

CGameSpawnConstructor::CGameSpawnConstructor(const char* name, const char* output, const char* start, bool no_separator_check)
{
	load_spawns						(name,no_separator_check);
	process_spawns					();
	process_actor					(start);
	save_spawn						(output);
}

CGameSpawnConstructor::~CGameSpawnConstructor	()
{
	delete_data						(m_level_spawns);
	delete_data						(m_spawn_graph);
	xr_delete						(m_game_graph);
	xr_delete						(m_game_info);
	xr_delete						(m_patrol_path_storage);
}

IC	shared_str CGameSpawnConstructor::actor_level_name()
{
	string256						temp;
	return							(
		xr_strconcat(
			temp,
			*game_graph().header().level(
				game_graph().vertex(
					m_actor->m_tGraphID
				)->level_id()).name(),
			".spawn"
		)
	);
}

extern void read_levels			(CInifile *ini, xr_set<CLevelInfo> &m_levels, bool rebuild_graph, xr_vector<const char*> *);
void fill_needed_levels	(LPSTR levels, xr_vector<const char*> &result);

void CGameSpawnConstructor::load_spawns	(const char* name, bool no_separator_check)
{
	m_spawn_id							= 0;

	// init spawn graph
	m_spawn_graph						= new SPAWN_GRAPH();
	
	// init ini file
	m_game_info							= new CInifile(INI_FILE);
	R_ASSERT							(m_game_info->section_exist("levels"));

	// init patrol path storage
	m_patrol_path_storage				= new CPatrolPathStorage();
	xr_vector<const char*>					needed_levels;
	string4096							levels_string;
	xr_strcpy							(levels_string,name);
	_strlwr								(levels_string);
	fill_needed_levels					(levels_string,needed_levels);

	// fill level info
	read_levels							(
		&game_info(),
		m_levels,
		false,
		&needed_levels
	);

	// init game graph
	generate_temp_file_name				("game_graph","",m_game_graph_id);
	xrMergeGraphs						(m_game_graph_id,name,false);
	m_game_graph						= new CGameGraph(m_game_graph_id);

	// load levels
	GameGraph::SLevel					level;
	LEVEL_INFO_STORAGE::const_iterator	I = m_levels.begin();
	LEVEL_INFO_STORAGE::const_iterator	E = m_levels.end();
	for ( ; I != E; ++I) {
		level.m_offset					= (*I).m_offset;
		level.m_name					= (*I).m_name;
		level.m_id						= (*I).m_id;
		Msg								("%9s %2d %s","level",level.id(),*(*I).m_name);
		m_level_spawns.push_back		(new CLevelSpawnConstructor(level,this,no_separator_check));
	}

	string256							temp;
	xr_sprintf								(temp,"There are no valid levels (with AI-map and graph) in the section 'levels' in the '%s' to build spawn file from!",GAME_CONFIG);
	R_ASSERT2							(!m_level_spawns.empty(),temp);
}

void CGameSpawnConstructor::process_spawns	()
{
	LEVEL_SPAWN_STORAGE::iterator		I = m_level_spawns.begin();
	LEVEL_SPAWN_STORAGE::iterator		E = m_level_spawns.end();
	for ( ; I != E; ++I)
		(*I)->Execute					();
 
	I									= m_level_spawns.begin();
	for ( ; I != E; ++I)
		(*I)->update					();

	verify_level_changers				();
	verify_spawns						();
}

void CGameSpawnConstructor::verify_spawns			(ALife::_SPAWN_ID spawn_id)
{
	xr_vector<ALife::_SPAWN_ID>::iterator	J = std::find(m_temp0.begin(),m_temp0.end(),spawn_id);
	R_ASSERT3								(J == m_temp0.end(),"RECURSIVE Spawn group chain found in spawn",m_spawn_graph->vertex(spawn_id)->data()->object().name_replace());
	m_temp0.push_back						(spawn_id);

	SPAWN_GRAPH::CVertex					*vertex = m_spawn_graph->vertex(spawn_id);
	SPAWN_GRAPH::const_iterator				I = vertex->edges().begin();
	SPAWN_GRAPH::const_iterator				E = vertex->edges().end();
	for ( ; I != E; ++I)
		verify_spawns						((*I).vertex_id());
}

void CGameSpawnConstructor::verify_spawns			()
{
	SPAWN_GRAPH::const_vertex_iterator		I = m_spawn_graph->vertices().begin();
	SPAWN_GRAPH::const_vertex_iterator		E = m_spawn_graph->vertices().end();
	for ( ; I != E; ++I) {
		m_temp0.clear						();
		verify_spawns						((*I).second->vertex_id());
	}
}

void CGameSpawnConstructor::verify_level_changers	()
{
	if (m_level_changers.empty())
		return;

	Msg										("List of the level changers which are invalid for some reasons");
	LEVEL_CHANGER_STORAGE::const_iterator	I = m_level_changers.begin();
	LEVEL_CHANGER_STORAGE::const_iterator	E = m_level_changers.end();
	for ( ; I != E; ++I)
		Msg									("%s",(*I)->name_replace());

	VERIFY2									(m_level_changers.empty(),"Some of the level changers setup incorrectly");
}

u32 GetSpawnTargetCount()
{
	return SpawnWrite::TargetCount;
}

const char* GetSpawnTargetName(u32 Index)
{
	return Index < SpawnWrite::TargetCount ? SpawnWrite::Targets[Index].Name : SpawnWrite::Targets[0].Name;
}

void CGameSpawnConstructor::save_spawn(const char* output)
{
	CMemoryWriter					stream;

	const u16 SpawnVersion = SpawnWrite::TargetVersion(gCompilerMode.AI_SpawnTarget);
	SpawnWrite::ScopedVersion SpawnWriteVersion(SpawnVersion);
	const u16 PreviousFactoryVersion = set_spawn_write_version(SpawnVersion);
	if (SpawnVersion != SPAWN_VERSION)
	{
		Msg("~ Writing all.spawn as spawn version %u", SpawnVersion);
	}

	m_spawn_header.m_version		= XRAI_CURRENT_VERSION;
	m_spawn_header.m_guid			= generate_guid();
	m_spawn_header.m_graph_guid		= game_graph().header().guid();
	m_spawn_header.m_spawn_count	= spawn_graph().vertex_count();
	m_spawn_header.m_level_count	= (u32)m_level_spawns.size();
	
	stream.open_chunk				(0);
	stream.w_u32					(m_spawn_header.m_version);
	save_data						(m_spawn_header.m_guid,stream);
	save_data						(m_spawn_header.m_graph_guid,stream);
	stream.w_u32					(m_spawn_header.m_spawn_count);
	stream.w_u32					(m_spawn_header.m_level_count);
	stream.close_chunk				();
	
	stream.open_chunk				(1);
	save_data						(spawn_graph(),stream);
	stream.close_chunk				();

	stream.open_chunk				(2);
	save_data						(m_level_points,stream);
	stream.close_chunk				();

	stream.open_chunk				(3);
	save_data						(m_patrol_path_storage,stream);
	stream.close_chunk				();

	stream.open_chunk				(4);
	m_game_graph->save				(stream);
	stream.close_chunk				();

	set_spawn_write_version(PreviousFactoryVersion);

#if defined(IXRAY_UNIT_TEST)
	Msg("* COMPILER_SMOKE: writing spawn chunks");
#endif
	stream.save_to					(*spawn_name(output));
#if defined(IXRAY_UNIT_TEST)
	Msg("* COMPILER_SMOKE: spawn chunks written");
#endif
}

shared_str CGameSpawnConstructor::spawn_name(const char* output)
{
	string_path file_name;
	if (gCompilerMode.AI_FreeMPBuild)
	{
		xr_string LevelPath = *actor_level_name();
		LevelPath.erase(LevelPath.find('.'));
		LevelPath += xr_string("\\") + output + ".spawn";

		FS.update_path(file_name, _game_levels_, LevelPath.c_str());
	}
	else if (!output)
	{
		FS.update_path(file_name, "$game_spawn$", *actor_level_name());
	}
	else
	{
		actor_level_name();
		string_path out;
		xr_strconcat(out, output, ".spawn");
#if defined(IXRAY_UNIT_TEST)
		if (gCompilerMode.AI_SpawnOutputToAppdata)
			FS.update_path(file_name, _app_data_root_, out);
		else
#endif
			FS.update_path(file_name, "$game_spawn$", out);
	}

	return (file_name);
}

void CGameSpawnConstructor::add_story_object	(ALife::_STORY_ID id, CSE_ALifeDynamicObject *object, const char* level_name)
{
	if (id == INVALID_STORY_ID)
		return;

	ALife::STORY_P_PAIR_IT		I = m_story_objects.find(id);
	if (I != m_story_objects.end()) {
		Msg						("Object %s, story id %d",object->name_replace(),object->m_story_id);
		Msg						("Object %s, story id %d",(*I).second->name_replace(),(*I).second->m_story_id);
		VERIFY3					(I == m_story_objects.end(),"There are several objects which has the same unique story ID, level ",level_name);
	}
	
	m_story_objects.insert		(std::make_pair(id,object));
}

void CGameSpawnConstructor::add_object				(CSE_Abstract *object)
{
 	object->m_tSpawnID			= spawn_id();
	spawn_graph().add_vertex	(new CServerEntityWrapper(object),object->m_tSpawnID);
}

void CGameSpawnConstructor::remove_object			(CSE_Abstract *object)
{
	spawn_graph().remove_vertex	(object->m_tSpawnID);
}

void CGameSpawnConstructor::process_actor			(const char* start_level_name)
{
	m_actor							= 0;
	
	LEVEL_SPAWN_STORAGE::iterator	I = m_level_spawns.begin();
	LEVEL_SPAWN_STORAGE::iterator	E = m_level_spawns.end();
	for ( ; I != E; ++I) {
		if (!(*I)->actor())
			continue;

		Msg							("Actor is on the level %s",*game_graph().header().level(game_graph().vertex((*I)->actor()->m_tGraphID)->level_id()).name());
		VERIFY2						(!m_actor,"There must be the SINGLE level with ACTOR!");
		m_actor						= (*I)->actor();
	}

	R_ASSERT2						(m_actor,"There is no ACTOR spawn point!");

	if (!start_level_name || !xr_strlen(start_level_name))
		return;

	if (!xr_strcmp(*actor_level_name(),start_level_name))
		return;

	const CGameGraph::SLevel		&level = game_graph().header().level(start_level_name);
	GameGraph::_GRAPH_ID				dest = GameGraph::_GRAPH_ID(-1);
	u32 Result;
	bool							failed = game_graph().SearchNearestVertex(m_actor->m_tGraphID,level.id(),Result);
	if (failed) {
		Msg							("! Cannot build path via game graph from the current level to the level %s!",start_level_name);
		float						min_dist = flt_max;
		Fvector						current = game_graph().vertex(m_actor->m_tGraphID)->game_point();
		GameGraph::_GRAPH_ID			n = game_graph().header().vertex_count();
		for (GameGraph::_GRAPH_ID i=0; i<n; ++i) {
			if (game_graph().vertex(i)->level_id() == level.id()) {
				float				distance = game_graph().vertex(i)->game_point().distance_to_sqr(current);
				if (distance < min_dist) {
					min_dist		= distance;
					dest			= i;
				}
			}
		}
		if (!game_graph().vertex(dest)) {
			Msg						("! There is no game vertices on the level %s, cannot jump to the specified level",start_level_name);
			return;
		}
	}
	else
		dest						= Result;

	m_actor->m_tGraphID				= dest;
	m_actor->m_tNodeID				= game_graph().vertex(dest)->level_vertex_id();
	m_actor->o_Position				= game_graph().vertex(dest)->level_point();

}

void clear_temp_folder	()
{
	string_path		folder;
	FS.update_path	(folder,"$app_data_root$","temp");

	std::error_code	Error;
	for (const std::filesystem::directory_entry& Entry : std::filesystem::directory_iterator(folder, Error))
	{
		if (!Entry.is_regular_file())
			continue;

		const xr_string	Name = Entry.path().filename().string().c_str();
		if (std::filesystem::remove(Entry.path(), Error))
			Msg		("file %s is successfully deleted",Name.c_str());
		else
			Msg		("cannot delete file %s",Name.c_str());
	}
}