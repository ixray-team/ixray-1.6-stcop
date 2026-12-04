////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_monster_patrol_path_manager.cpp
//	Created 	: 01.11.2005
//  Modified 	: 22.11.2005
//	Author		: Dmitriy Iassenev
//	Description : ALife monster patrol path manager class
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "alife_monster_patrol_path_manager.h"
#include "xrServer_Objects_ALife_Monsters.h"
#include "ai_space.h"
#include "patrol_path_storage.h"
#include "patrol_path.h"
#include "patrol_point.h"
#include "patrol_path_manager_space.h"
#include "game_graph.h"

CALifeMonsterPatrolPathManager::CALifeMonsterPatrolPathManager	(object_type *object)
{
	VERIFY					(object);
	m_object				= object;
	
	m_path					= 0;
	
	m_actual				= true;
	m_completed				= true;
	
	m_current_vertex_index	= u32(-1);
	m_previous_vertex_index	= u32(-1);
	m_start_vertex_index	= u32(-1);

	start_type				(PatrolPathManager::ePatrolStartTypeNearest);
	route_type				(PatrolPathManager::ePatrolRouteTypeContinue);
	use_randomness			(true);
}

void CALifeMonsterPatrolPathManager::path						(const shared_str &path_name)
{
	m_path = ai().patrol_paths().shared_path(path_name, true);
	if (m_path == nullptr)
	{
		m_actual = true;
		m_completed = true;
	}
}

void CALifeMonsterPatrolPathManager::path(const CPatrolPath* path)
{
	if (m_path.get() == path)
		return;
	if (path == nullptr)
	{
		m_actual = false;
		m_path.reset();
		return;
	}

	xr_shared_ptr<const CPatrolPath> sharedPath;
	for (const auto& entry : ai().patrol_paths().patrol_paths())
	{
		if (entry.second.get() == path)
		{
			sharedPath = entry.second;
			break;
		}
	}
	if (sharedPath == nullptr)
	{
		Msg("! CALifeMonsterPatrolPathManager::path: unregistered path %p rejected", path);
		return;
	}
	m_actual = false;
	m_path = std::move(sharedPath);
}

const CALifeMonsterPatrolPathManager::_GRAPH_ID &CALifeMonsterPatrolPathManager::target_game_vertex_id	() const
{
	return								(
		path().vertex(
			m_current_vertex_index
		)->data().game_vertex_id()
	);
}

const u32 &CALifeMonsterPatrolPathManager::target_level_vertex_id	() const
{
	return								(
		path().vertex(
			m_current_vertex_index
		)->data().level_vertex_id()
	);
}

const Fvector &CALifeMonsterPatrolPathManager::target_position	() const
{
	return								(
		path().vertex(
			m_current_vertex_index
		)->data().position()
	);
}

void CALifeMonsterPatrolPathManager::select_nearest			()
{
	m_current_vertex_index				= u32(-1);
	if (ai().get_game_graph() == nullptr)
		return;
	const auto& graph = ai().game_graph();
	const auto* objectVertex = graph.vertex(object().get_object().m_tGraphID);
	if (objectVertex == nullptr)
		return;
	Fvector								global_position = objectVertex->game_point();
	float								best_distance = flt_max;
	CPatrolPath::const_vertex_iterator	I = path().vertices().begin();
	CPatrolPath::const_vertex_iterator	E = path().vertices().end();
	for ( ; I != E; ++I) {
		if ((*I).second == nullptr)
			continue;
		const auto* pathVertex = graph.vertex((*I).second->data().game_vertex_id());
		if (pathVertex == nullptr)
			continue;
		if ((*I).second->data().game_vertex_id() == object().get_object().m_tGraphID) {
			m_current_vertex_index		= (*I).second->vertex_id();
			break;
		}

		float							distance = global_position.distance_to(pathVertex->game_point());

		if (distance >= best_distance)
			continue;

		best_distance					= distance;
		m_current_vertex_index			= (*I).second->vertex_id();
	}
}

void CALifeMonsterPatrolPathManager::actualize				()
{
	m_current_vertex_index				= u32(-1);
	m_previous_vertex_index				= u32(-1);
	m_actual							= true;
	m_completed							= false;

	switch (start_type()) {
		case PatrolPathManager::ePatrolStartTypeFirst : {
			m_current_vertex_index		= 0;
			break;
		}
		case PatrolPathManager::ePatrolStartTypeLast : {
			m_current_vertex_index		= (u32) path().vertices().size() - 1;
			break;
		}
		case PatrolPathManager::ePatrolStartTypeNearest : {
			select_nearest				();
			break;
		}
		case PatrolPathManager::ePatrolStartTypePoint : {
			m_current_vertex_index		= m_start_vertex_index;
			break;
		}
		case PatrolPathManager::ePatrolStartTypeNext :
			// we advisedly do not process this case since it is far-fetched
		default	: NODEFAULT;
	};

	if (m_current_vertex_index >= path().vertices().size() || path().vertex(m_current_vertex_index) == nullptr)
	{
		Msg("! CALifeMonsterPatrolPathManager: start vertex %u is unavailable in a path with %u vertices; navigation stopped", m_current_vertex_index, static_cast<u32>(path().vertices().size()));
		m_completed = true;
	}
}

bool CALifeMonsterPatrolPathManager::location_reached			() const
{
	if (object().get_object().m_tGraphID != target_game_vertex_id())
		return							(false);

	if (object().get_object().m_tNodeID != target_level_vertex_id())
		return							(false);

	return								(true);
}

void CALifeMonsterPatrolPathManager::navigate					()
{
	const CPatrolPath::CVertex			&vertex = *path().vertex(m_current_vertex_index);

	typedef CPatrolPath::CVertex::EDGES	EDGES;
	EDGES::const_iterator				I = vertex.edges().begin(), B = I;
	EDGES::const_iterator				E = vertex.edges().end();

	u32									branching_factor = 0;
	for ( ; I != E; ++I) {
		if (*I == m_previous_vertex_index)
			continue;

		++branching_factor;
	}

	if (!branching_factor) {
		switch (route_type()) {
			case PatrolPathManager::ePatrolRouteTypeStop : {
				VERIFY					(!m_completed);
				m_completed				= true;
				return;
			};
			case PatrolPathManager::ePatrolRouteTypeContinue : {
				if (vertex.edges().empty()) {
					VERIFY				(!m_completed);
					m_completed			= true;
					return;
				}

				if (vertex.edges().size() != 1 || vertex.edges().front().vertex_id() != m_previous_vertex_index)
				{
					Msg("! CALifeMonsterPatrolPathManager: vertex %u has no outgoing patrol edge; navigation stopped", m_current_vertex_index);
					m_completed = true;
					return;
				}
				std::swap				(m_current_vertex_index,m_previous_vertex_index);
				return;
			};
			default : NODEFAULT;
		};
		return;
	}

	u32									chosen = use_randomness() ? object().get_object().randI(branching_factor) : 0;
	u32									branch = 0;
	for (I = B; I != E; ++I) {
		if (*I == m_previous_vertex_index)
			continue;

		if (chosen == branch)
			break;

		++branch;
	}

	VERIFY								(I != E);
	m_previous_vertex_index				= m_current_vertex_index;
	m_current_vertex_index				= (*I).vertex_id();
}

void CALifeMonsterPatrolPathManager::update					()
{
	if (!m_path || m_path->vertices().empty())
	{
		m_actual = true;
		m_completed = true;
		return;
	}

	if (completed())
		return;

	if (!actual())
		actualize						();

	if (completed() || !location_reached())
		return;

	navigate							();
}
