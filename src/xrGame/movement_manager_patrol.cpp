////////////////////////////////////////////////////////////////////////////
//	Module 		: movement_manager_patrol.cpp
//	Created 	: 03.12.2003
//  Modified 	: 03.12.2003
//	Author		: Dmitriy Iassenev
//	Description : Movement manager for patrol paths
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "pch_script.h"
#include "movement_manager.h"
#include "patrol_path_manager.h"
#include "level_path_manager.h"
#include "detail_path_manager.h"
#include "ai_object_location.h"
#include "Creature.h"
#include "level_path_builder.h"
#include "detail_path_builder.h"

void CMovementManager::process_patrol_path()
{
	if (ai().get_level_graph() == nullptr || !ai().level_graph().has_nodes())
		return;

	if (!level_path().actual() && (m_path_state > ePathStateBuildLevelPath))
		m_path_state		= ePathStateBuildLevelPath;

	if (!patrol().actual() && (m_path_state > ePathStateSelectPatrolPoint)) {
//		Msg					("[%6d][%s] actuality is false 2",Device.dwFrame,*object().cName());
		m_path_state		= ePathStateSelectPatrolPoint;
	}

	switch (m_path_state) {
		case ePathStateSelectPatrolPoint : {
			patrol().select_point(object().Position(),level_path().m_dest_vertex_id);
			if (patrol().failed())
				break;

			if (patrol().completed()) {
				m_path_state	= ePathStatePathCompleted;
				break;
			}

			m_path_state		= ePathStateBuildLevelPath;
		}
		case ePathStateBuildLevelPath : {
			if (!level_path_builder().setup(
				object().ai_location().level_vertex_id(),
				level_dest_vertex_id(),
				patrol().extrapolate_path(),
				&patrol().destination_position()
			))
				break;

			if (can_use_distributed_computations())
			{
				level_path_builder().register_to_process	();
				break;
			}

			if (level_path().failed())
			{
				level_path_builder().process();
			}
			else
			{
				build_level_path();
			}

			break;
		}
		case ePathStateContinueLevelPath : {
			if (level_path().failed() || level_path().path().empty())
			{
				m_path_state = ePathStateBuildLevelPath;
				break;
			}
			level_path().select_intermediate_vertex();
			
			m_path_state		= ePathStateBuildDetailPath;
		}
		case ePathStateBuildDetailPath : {
			detail().set_state_patrol_path(patrol().extrapolate_path());
			detail().set_start_position(object().Position());
			detail().set_start_direction(Fvector().setHP(-m_body.current.yaw,0));
			detail().set_dest_position(patrol().destination_position());
			
			detail_path_builder().setup(
				level_path().path(),
				level_path().intermediate_index()
			);

			if (can_use_distributed_computations())
			{
				detail_path_builder().register_to_process();
				break;
			}

			detail_path_builder().process	();
			
			break;
		}
		case ePathStatePathVerification:
		{
			if (!patrol().actual())
			{
				m_path_state = ePathStateSelectPatrolPoint;
			}
			else if (!level_path().actual())
			{
				m_path_state = ePathStateBuildLevelPath;
			}
			else if (!detail().actual())
			{
				m_path_state = ePathStateBuildLevelPath;
			}
			else if (detail().completed(object().Position(), !detail().state_patrol_path()))
			{
				m_path_state = ePathStateContinueLevelPath;
				if (level_path().completed())
				{
					m_path_state = ePathStateSelectPatrolPoint;
					if (patrol().completed())
					{
						m_path_state = ePathStatePathCompleted;
					}
				}
			}
			break;
		}
		case ePathStatePathCompleted :
		{
			if (!patrol().actual())
			{
				m_path_state = ePathStateSelectPatrolPoint;
			}
			break;
		}
		default : NODEFAULT;
	}
}
