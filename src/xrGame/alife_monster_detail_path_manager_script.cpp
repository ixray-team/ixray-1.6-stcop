////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_monster_brain_script.cpp
//	Created 	: 02.11.2005
//  Modified 	: 22.11.2005
//	Author		: Dmitriy Iassenev
//	Description : ALife monster detail path manager class script export
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "pch_script.h"
#include "alife_monster_detail_path_manager.h"
#include "alife_smart_terrain_task.h"

#include "ai_space.h"
#include "game_graph.h"
#include "xrServer_Objects_ALife_Monsters.h"
#include "alife_online_offline_group_brain.h"
#include "alife_monster_movement_manager.h"

using namespace luabind;

class OfflinePathRestrictions
{
	xr_shared_ptr<xr_vector<u8>> Vertices = xr_make_shared<xr_vector<u8>>(ai().game_graph().header().vertex_count(), 0);

public:
	void Add(CSE_ALifeSpaceRestrictor* Zone)
	{
		const auto& Graph = ai().game_graph();
		if (!Zone || !Graph.valid_vertex_id(Zone->m_tGraphID))
		{
			return;
		}

		const auto LevelId = Graph.vertex(Zone->m_tGraphID)->level_id();
		Fmatrix Transform;
		Transform.setXYZ(Zone->o_Angle);
		Transform.c.set(Zone->o_Position);
		for (const auto& Shape : Zone->shapes)
		{
			Fsphere Sphere;
			Fmatrix Inverse;
			if (Shape.type == 0)
			{
				Sphere = Shape.data.sphere;
				Transform.transform_tiny(Sphere.P, Shape.data.sphere.P);
			}
			else if (Shape.type == 1)
			{
				Fmatrix Box;
				Box.mul_43(Transform, Shape.data.box);
				if (!Inverse.invert_b(Box))
				{
					continue;
				}
			}
			else
			{
				continue;
			}

			for (u32 Id = 0; Id < Vertices->size(); ++Id)
			{
				const auto* Vertex = Graph.vertex(Id);
				if (Vertex->level_id() != LevelId || (*Vertices)[Id])
				{
					continue;
				}

				const Fvector& Point = Vertex->level_point();
				if (Shape.type == 0)
				{
					(*Vertices)[Id] = Sphere.contains(Point);
				}
				else
				{
					Fvector Local;
					Inverse.transform_tiny(Local, Point);
					(*Vertices)[Id] = std::abs(Local.x) <= 0.5f && std::abs(Local.y) <= 0.5f && std::abs(Local.z) <= 0.5f;
				}
			}
		}
	}

	void Apply(CSE_ALifeOnlineOfflineGroup& Squad) const
	{
		Squad.brain().movement().detail().SetAvoidVertices(Vertices);
	}

	bool Contains(u32 Id) const
	{
		return Id < Vertices->size() && (*Vertices)[Id];
	}
};

#pragma optimize("s",on)
void CALifeMonsterDetailPathManager::script_register	(lua_State *L)
{
	module(L)
	[
		class_<OfflinePathRestrictions>("offline_path_restrictions")
			.def(constructor<>())
			.def("add", &OfflinePathRestrictions::Add)
			.def("apply", &OfflinePathRestrictions::Apply)
			.def("contains", &OfflinePathRestrictions::Contains),

		class_<CALifeMonsterDetailPathManager>("CALifeMonsterDetailPathManager")
			.def("target",		(void (CALifeMonsterDetailPathManager::*)(const GameGraph::_GRAPH_ID &, const u32 &, const Fvector &))(&CALifeMonsterDetailPathManager::target))
			.def("target",		(void (CALifeMonsterDetailPathManager::*)(const GameGraph::_GRAPH_ID &))(&CALifeMonsterDetailPathManager::target))
			.def("target",		(void (CALifeMonsterDetailPathManager::*)(const CALifeSmartTerrainTask *))(&CALifeMonsterDetailPathManager::target))
			.def("speed",		(void (CALifeMonsterDetailPathManager::*)(const float &))(&CALifeMonsterDetailPathManager::speed))
			.def("speed",		(const float &(CALifeMonsterDetailPathManager::*)() const)(&CALifeMonsterDetailPathManager::speed))
			.def("completed",	&CALifeMonsterDetailPathManager::completed)
			.def("actual",		&CALifeMonsterDetailPathManager::actual)
			.def("failed",		&CALifeMonsterDetailPathManager::failed)
	];
}
