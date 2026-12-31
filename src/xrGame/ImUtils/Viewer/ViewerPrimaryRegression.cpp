#include "StdAfx.h"
#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "../../Level.h"
#include "../../Actor.h"
#include "../../GamePersistent.h"
#include "../../GametaskManager.h"
#include "../../map_manager.h"
#include "../../map_location.h"
#include "../../ui/UIGameCustom.h"
#include "../../ai_space.h"
#include "../../alife_simulator.h"
#include "../../alife_graph_registry.h"
#include "../../alife_object_registry.h"
#include "../../alife_level_registry.h"
#include "../../alife_schedule_registry.h"
#include "../../alife_story_registry.h"
#include "../../inventory_item.h"
#include "../../ai_object_location.h"
#include "../../level_graph.h"
#include "../../level_path_manager.h"
#include "../../level_path_builder.h"
#include "../../restricted_object.h"
#include "../../ai/stalker/ai_stalker.h"
#include "../../stalker_movement_manager_smart_cover.h"
#include "../../game_sv_base.h"
#include "../../xrServer.h"
#include "../../../xrPhysics/IPHWorld.h"
#include "../../../xrEngine/CustomHUD.h"
#include "../../../xrCore/Kernel/EngineExternal.h"

namespace ViewerLifecycleDetail
{
bool PrimaryReady();
}

namespace ViewerPrimaryTestDetail
{
CSE_ALifeDynamicObject* FindServerStalker(const CActor* actor);
}

namespace ImUtils::Viewer::ViewerSessionDetail
{
bool FindLocalClientID(xrServer* server, ClientID& out);
}

namespace ImUtils::Viewer
{
bool CViewerSession::VerifyMapAndTaskStorageNow()
{
	if (ViewerSessionDetail::Manager == nullptr || ViewerSessionDetail::Manager->PrimaryLevel == nullptr)
		return false;
	CPrimaryEditorContextGuard primary;
	CLevel& level = *ViewerSessionDetail::Manager->PrimaryLevel;
	if (level.Services.AI != g_ai_space)
	{
		Msg("! [registry] primary AI service does not belong to the primary level");
		return false;
	}
	CMapManager& map = level.MapManager();
	xrCriticalSectionGuard guard(map.UpdateCS);
	u32 locations = 0;
	for (const SLocationKey& entry : map.Locations())
	{
		if (entry.location == nullptr)
		{
			Msg("! [registry] null primary map location: spot='%s' id=%u index=%u", entry.spot_type.c_str(), entry.object_id, locations);
			return false;
		}
		if (entry.location->AIContextForTest() != g_ai_space)
		{
			Msg("! [registry] map location has a foreign AI owner: spot='%s' id=%u owner=%p expected=%p", entry.spot_type.c_str(), entry.object_id, entry.location->AIContextForTest(), g_ai_space);
			return false;
		}
		++locations;
	}
	u32 tasks = 0;
	for (const SGameTaskKey& entry : level.GameTaskManager()->GetGameTasks())
	{
		if (entry.getGameTask() == nullptr)
		{
			Msg("! [registry] null primary game task: id='%s' index=%u", entry.task_id.c_str(), tasks);
			return false;
		}
		++tasks;
	}
	Msg("* [registry] primary map/task storage after loading: locations=%u tasks=%u AI=%p -> PASS", locations, tasks, g_ai_space);
	return true;
}

bool CViewerSession::SpawnPrimaryRegressionNpc()
{
	if (ViewerSessionDetail::Manager == nullptr || ViewerSessionDetail::Manager->PrimaryLevel == nullptr || g_actor == nullptr)
	{
		return false;
	}
	const char* section = EngineExternal().ShadowOfChernobylMode() ? "esc_stalker_respawn_1" : "sim_default_stalker_0";
	if (!pSettings->section_exist(section))
	{
		return false;
	}
	CPrimaryEditorContextGuard primary;
	CLevel& level = *ViewerSessionDetail::Manager->PrimaryLevel;
	if (level.GetResourceState(ELevelResource::Collision) != EResourceState::Ready || GetCurrentPhysicsWorld() == nullptr ||
		level.RemoteServerEndpoint() == nullptr || level.RemoteServerEndpoint()->game == nullptr)
	{
		return false;
	}
	Fvector position = g_actor->Position();
	position.x += 2.f;
	CSE_Abstract* entity = level.spawn_item(section, position, ai().level_graph().vertex_id(position), ALife::INVALID_OBJECT_ID, true);
	if (entity == nullptr)
	{
		Msg("! [primary-regression] stock NPC section '%s' could not be created", section);
		return false;
	}
	ClientID clientId = level.GetClientID();
	if (clientId.value() == 0 && !ViewerSessionDetail::FindLocalClientID(level.RemoteServerEndpoint(), clientId))
	{
		F_entity_Destroy(entity);
		return false;
	}
	CSE_Abstract* spawned = level.RemoteServerEndpoint()->game->spawn_end(entity, clientId);
	if (spawned == nullptr)
	{
		F_entity_Destroy(entity);
		Msg("! [primary-regression] the primary server rejected the stock NPC spawn");
		return false;
	}
	PrimaryNpcId = spawned->ID;
	Lifecycle.PrimaryRegressionSpawned = true;
	Msg("* [primary-regression] spawned stock NPC '%s' id=%u through the primary server", section, u32(PrimaryNpcId));
	return true;
}

int CViewerSession::ReconcilePrimaryExistingClientForTest()
{
	CLevel& level = *ViewerSessionDetail::Manager->PrimaryLevel;
	CSE_ALifeDynamicObject* selected = nullptr;
	CObject* client = nullptr;
	for (const auto& [id, object] : ai().alife().objects().objects())
	{
		if (object == nullptr || !object->m_bOnline || object->ID_Parent != ALife::INVALID_OBJECT_ID || !object->can_switch_online())
		{
			continue;
		}
		CObject* candidate = level.Objects.net_Find(object->ID);
		if (candidate != nullptr && candidate->cast_inventory_item() != nullptr && !candidate->getDestroy() && candidate->Local())
		{
			selected = object;
			client = candidate;
			break;
		}
	}
	if (selected == nullptr)
	{
		if (Lifecycle.Ticks < 120)
		{
			return 0;
		}
		Msg("* [primary-regression] no independent online inventory item is available for existing-client ALife reconciliation");
		return 1;
	}
	CALifeSimulator* simulator = ai().get_alife();
	if (simulator == nullptr)
	{
		return -1;
	}
	const ALife::_OBJECT_ID id = selected->ID;
	const auto storyObject = [simulator, selected]
	{
		const auto& objects = simulator->story_objects().objects();
		const auto it = objects.find(selected->m_story_id);
		return it != objects.end() ? it->second : nullptr;
	};
	CSE_ALifeDynamicObject* storyBefore = storyObject();
	const u64 onlineBefore = simulator->SwitchStats.Online.load(std::memory_order_relaxed);
	selected->m_bOnline = false;
	simulator->set_switch_centre(selected->o_Position);
	simulator->update_switch();
	const bool passed = selected->ID == id && selected->m_bOnline && level.Server->ID_to_entity(id) == selected && level.Objects.net_Find(id) == client &&
						!client->getDestroy() && simulator->objects().object(id, true) == selected && storyObject() == storyBefore &&
						simulator->graph().level().object(id, true) == selected && simulator->scheduled().object(id, true) == nullptr &&
						simulator->SwitchStats.Online.load(std::memory_order_relaxed) > onlineBefore;
	Msg("* [primary-regression] existing-client ALife reconciliation id=%u section='%s' same-client=%d online=%d story=%d registries=%d -> %s",
		id,
		selected->s_name.c_str(),
		level.Objects.net_Find(id) == client,
		selected->m_bOnline,
		storyObject() == storyBefore,
		simulator->graph().level().object(id, true) == selected && simulator->scheduled().object(id, true) == nullptr,
		passed ? "PASS" : "FAIL");
	return passed ? 1 : -1;
}

int CViewerSession::PreparePrimaryLifetimeProbe(bool requireUnscripted)
{
	if (ViewerSessionDetail::Manager == nullptr || ViewerSessionDetail::Manager->PrimaryLevel == nullptr)
	{
		return -1;
	}
	CPrimaryEditorContextGuard primary;
	CLevel& level = *ViewerSessionDetail::Manager->PrimaryLevel;
	if (!requireUnscripted)
	{
		for (u32 index = 0; index < level.Objects.o_count(); ++index)
		{
			CAI_Stalker* stalker = level.Objects.o_get_by_iterator(index)->cast_stalker();
			if (stalker != nullptr && stalker->CObject::cast_actor() == nullptr && !stalker->getDestroy() && stalker->g_Alive() &&
				stalker->Visual() != nullptr && stalker->Visual()->dcast_PKinematicsAnimated() != nullptr)
			{
				return 1;
			}
		}
	}
	if (++Lifecycle.PrimaryLifetimeWait > 240)
	{
		Msg("! [primary-regression] no animated primary NPC became available through the stock ALife switch");
		return -1;
	}
	if (!Lifecycle.PrimaryLifetimeRequested)
	{
		Lifecycle.PrimaryLifetimeRequested = true;
		Msg("* [primary-regression] waiting for an animated primary NPC without moving the actor or spawning a duplicate player");
	}
	if (!requireUnscripted && Lifecycle.PrimaryLifetimeWait == 1)
	{
		if (CSE_ALifeDynamicObject* object = ViewerPrimaryTestDetail::FindServerStalker(g_actor))
		{
			PrimaryNpcId = object->ID;
			if (!Lifecycle.PrimaryLifetimeSwitchCaptured)
			{
				Lifecycle.PrimaryLifetimeSwitchCentre = ai().alife().switch_centre();
				Lifecycle.PrimaryLifetimeSwitchCaptured = true;
			}
			ai().alife().set_switch_centre(object->o_Position);
			ai().get_alife()->update_switch();
			Msg("* [primary-regression] brought existing offline NPC %u ('%s') online through the stock switch", PrimaryNpcId, object->name());
		}
	}
	if (Lifecycle.PrimaryLifetimeWait % 120 == 0)
	{
		Msg("* [primary-regression] waiting for a suitable NPC: level=%s objects=%u wait=%u", level.name().c_str(), level.Objects.o_count(), Lifecycle.PrimaryLifetimeWait);
	}
	if ((requireUnscripted || PrimaryNpcId == ALife::INVALID_OBJECT_ID) && !Lifecycle.PrimaryRegressionSpawned && Lifecycle.PrimaryLifetimeWait >= 120)
	{
		if (!SpawnPrimaryRegressionNpc())
		{
			Lifecycle.PrimaryRegressionSpawned = true;
		}
	}
	return 0;
}

void CViewerSession::RestorePrimaryLifetimeSwitch()
{
	if (!Lifecycle.PrimaryLifetimeSwitchCaptured)
		return;
	if (ViewerSessionDetail::Manager != nullptr && ViewerSessionDetail::Manager->PrimaryLevel != nullptr)
	{
		CPrimaryEditorContextGuard primary;
		if (ai().get_alife() != nullptr)
			ai().alife().set_switch_centre(Lifecycle.PrimaryLifetimeSwitchCentre);
	}
	Lifecycle.PrimaryLifetimeSwitchCaptured = false;
	Lifecycle.PrimaryLifetimeSwitchCentre = {};
}

void CViewerSession::RestorePrimaryNavigationRegression()
{
	RestorePrimaryLifetimeSwitch();
	auto& probe = Lifecycle.PrimaryNavigation;
	if (!probe.Captured || ViewerSessionDetail::Manager == nullptr || ViewerSessionDetail::Manager->PrimaryLevel == nullptr)
	{
		probe = {};
		return;
	}
	CPrimaryEditorContextGuard primary;
	CObject* object = ViewerSessionDetail::Manager->PrimaryLevel->Objects.net_Find(probe.ObjectId);
	CAI_Stalker* stalker = object != nullptr ? object->cast_stalker() : nullptr;
	if (stalker != nullptr)
	{
		stalker->movement().level_path_builder().remove();
		stalker->movement().detail_path_builder().remove();
		stalker->movement().set_path_type(static_cast<MovementManager::EPathType>(probe.PathType));
		stalker->movement().set_movement_type(static_cast<MonsterSpace::EMovementType>(probe.MovementType));
		stalker->movement().enable_movement(probe.Enabled);
		const ILevelGraph* Graph = ai().get_level_graph();
		if (probe.Destination != u32(-1) && Graph != nullptr && Graph->has_nodes() && Graph->valid_vertex_id(probe.Destination) && stalker->movement().restrictions().accessible(probe.Destination))
		{
			stalker->movement().set_level_dest_vertex(probe.Destination);
		}
		else if (probe.Destination != u32(-1))
		{
			stalker->movement().set_path_type(MovementManager::ePathTypeNoPath);
			stalker->movement().level_path().make_inactual();
		}
		stalker->movement().update(0);
	}
	probe = {};
}

int CViewerSession::TickPrimaryNavigationRegression()
{
	auto& probe = Lifecycle.PrimaryNavigation;
	if (!ViewerLifecycleDetail::PrimaryReady() || ViewerSessionDetail::Manager == nullptr)
	{
		return 0;
	}
	CPrimaryEditorContextGuard primary;
	CLevel& level = *ViewerSessionDetail::Manager->PrimaryLevel;
	const auto& manager = *ViewerSessionDetail::Manager;
	if (g_pGameLevel != &level || g_actor != manager.PrimaryActor || g_ai_space != manager.PrimaryAiSpace || g_hud != manager.PrimaryHud ||
		g_pGameCustom != manager.PrimaryGameUI || g_SpatialSpace != level.Services.Spatial || g_SpatialSpacePhysic != level.Services.SpatialPhysic ||
		GetCurrentPhysicsWorld() != level.Services.Physics || g_actor == nullptr || !g_actor->g_Alive() || level.CurrentViewEntity() != g_actor ||
		level.Server == nullptr || level.game == nullptr || level.GameTaskManager() == nullptr || ai().get_alife() == nullptr ||
		level.IsParallel() || level.IsWorldTeardown())
	{
		Msg("! [primary-regression] primary level, actor, HUD, AI, physics, server or task-manager ownership is invalid after loading");
		return -1;
	}
	for (const CViewerSession& session : ViewerSessionDetail::Manager->Sessions)
	{
		if (session.IsActive())
		{
			Msg("! [primary-regression] a Viewer session was active during the ordinary-game control");
			return -1;
		}
	}

	if (!Lifecycle.PrimaryExistingClientChecked)
	{
		const int reconciliation = ReconcilePrimaryExistingClientForTest();
		if (reconciliation < 0)
		{
			return -1;
		}
		if (reconciliation == 0)
		{
			return 0;
		}
		Lifecycle.PrimaryExistingClientChecked = true;
	}

	if (!probe.Captured)
	{
		++probe.Wait;
		const ILevelGraph* graph = ai().get_level_graph();
		if (graph == nullptr || !graph->has_nodes())
		{
			if (probe.Wait % 120 == 0)
			{
				Msg("* [primary-regression] waiting for level graph: pointer=%p nodes=%d level=%s", graph, graph != nullptr && graph->has_nodes(), level.name().c_str());
			}
			return 0;
		}
		CAI_Stalker* selected = nullptr;
		float nearestDistance = flt_max;
		const CLevelGraph* nativeGraph = dynamic_cast<const CLevelGraph*>(graph);
		if (nativeGraph == nullptr)
		{
			Msg("! [primary-regression] the active level graph has no stock vertex-position implementation");
			return -1;
		}
		const auto chooseDestination = [nativeGraph, graph](CAI_Stalker* stalker)
		{
			xr_vector<std::pair<u32, float>> candidates;
			const u32 count = graph->header().vertex_count();
			const u32 stride = std::max(1u, count / 128u);
			for (u32 vertex = 0; vertex < count; vertex += stride)
			{
				if (!stalker->movement().accessible(vertex, EPS_L))
				{
					continue;
				}
				const float distance = nativeGraph->vertex_position(vertex).distance_to_sqr(stalker->Position());
				if (distance > 25.f)
				{
					candidates.emplace_back(vertex, distance);
				}
			}
			std::sort(candidates.begin(), candidates.end(), [](const auto& left, const auto& right)
					  { return left.second < right.second; });
			CBasePathManager<ILevelGraph, SBaseParameters<float, u32, u32>, u32, u32> pathProbe(&stalker->movement().restrictions());
			pathProbe.reinit(graph);
			pathProbe.set_evaluator(stalker->movement().base_level_params());
			u32 attempts = 0;
			for (const auto& [vertex, distance] : candidates)
			{
				pathProbe.build_path(stalker->ai_location().level_vertex_id(), vertex);
				if (!pathProbe.failed() && pathProbe.path().size() > 1)
				{
					return vertex;
				}
				if (++attempts >= 16)
				{
					break;
				}
			}
			return u32(-1);
		};
		for (u32 index = 0; index < level.Objects.o_count(); ++index)
		{
			CAI_Stalker* candidate = level.Objects.o_get_by_iterator(index)->cast_stalker();
			if (candidate == nullptr || candidate->CObject::cast_actor() != nullptr || candidate->getDestroy() || !candidate->g_Alive() || candidate->GetScriptControl() ||
				candidate->GetCurrentAction() != nullptr || candidate->movement().wait_for_distributed_computation() || candidate->movement().current_params().cover() != nullptr ||
				candidate->movement().target_params().cover() != nullptr || !graph->valid_vertex_id(candidate->ai_location().level_vertex_id()))
			{
				continue;
			}
			const float distance = candidate->Position().distance_to_sqr(g_actor->Position());
			const u32 target = chooseDestination(candidate);
			if (target == u32(-1) || distance >= nearestDistance)
			{
				continue;
			}
			selected = candidate;
			nearestDistance = distance;
			probe.Target = target;
		}
		if (selected == nullptr)
		{
			return PreparePrimaryLifetimeProbe(true) < 0 ? -1 : 0;
		}

		probe.ObjectId = selected->ID();
		probe.PathType = selected->movement().path_type();
		probe.MovementType = selected->movement().movement_type();
		probe.Enabled = selected->movement().enabled();
		probe.Destination = selected->movement().level_dest_vertex_id();
		probe.StartPosition = selected->Position();
		probe.StartTime = Device.TimerAsync_MMT();
		probe.Captured = true;
		Msg("* [primary-regression] selected NPC=%u section='%s' script-control=%d actions=%u target=%u", selected->ID(), selected->cNameSect().c_str(), selected->GetScriptControl(), selected->GetActionCount(), probe.Target);
		selected->movement().level_path_builder().remove();
		selected->movement().set_path_type(MovementManager::ePathTypeNoPath);
		selected->movement().set_path_type(MovementManager::ePathTypeLevelPath);
		selected->movement().set_movement_type(MonsterSpace::eMovementTypeWalk);
		selected->movement().enable_movement(true);
		selected->movement().set_level_dest_vertex(probe.Target);
		selected->movement().update(0);
		selected->movement().update_path();
		Msg("* [primary-regression] initial path request state=%d actual=%d level-path=%u detail-path=%u wait=%d enabled=%d nodes=%d teardown=%d", selected->movement().path_state_for_test(), selected->movement().actual(), u32(selected->movement().level_path().path().size()), u32(selected->movement().path().size()), selected->movement().wait_for_distributed_computation(), selected->movement().enabled(), graph->has_nodes(), level.IsWorldTeardown());
		return 0;
	}

	CObject* object = level.Objects.net_Find(probe.ObjectId);
	CAI_Stalker* stalker = object != nullptr ? object->cast_stalker() : nullptr;
	if (stalker == nullptr)
	{
		RestorePrimaryNavigationRegression();
		return -1;
	}
	if (!stalker->movement().enabled())
	{
		stalker->movement().enable_movement(true);
	}
	stalker->movement().set_path_type(MovementManager::ePathTypeLevelPath);
	stalker->movement().set_movement_type(MonsterSpace::eMovementTypeWalk);
	if (stalker->movement().level_dest_vertex_id() != probe.Target)
	{
		stalker->movement().set_level_dest_vertex(probe.Target);
	}
	stalker->movement().update(0);
	const float distance = probe.StartPosition.distance_to(stalker->Position());
	const u32 pathSize = u32(stalker->movement().path().size());
	const bool routeValid = pathSize != 0 && stalker->movement().actual() && stalker->movement().level_dest_vertex_id() == probe.Target;
	const bool waiting = ++probe.Wait <= 1800 && Device.TimerAsync_MMT() - probe.StartTime <= 60000;
	if (waiting && (!routeValid || distance <= 0.25f))
	{
		return 0;
	}
	const bool passed = routeValid && distance > 0.25f;
	Msg("* [primary-regression] level=%s NPC=%u path=%u actual=%d distance=%.3f destination=%u -> %s",
		level.name().c_str(),
		probe.ObjectId,
		pathSize,
		stalker->movement().actual(),
		distance,
		probe.Target,
		passed ? "PASS" : "FAIL");
	Msg("* [primary-regression] elapsed-ms=%u speed=%.4f desired=%.4f travel=%u/%u completed=%d cover=%p/%p start=[%.3f %.3f %.3f] position=[%.3f %.3f %.3f]",
		Device.TimerAsync_MMT() - probe.StartTime,
		stalker->movement().speed(),
		stalker->movement().old_desirable_speed(),
		stalker->movement().detail().curr_travel_point_index(),
		pathSize,
		stalker->movement().path_completed(),
		stalker->movement().current_params().cover(),
		stalker->movement().target_params().cover(),
		VPUSH(probe.StartPosition),
		VPUSH(stalker->Position()));
	if (!passed)
	{
		Msg("! [primary-regression] level-path=%u actual=%d failed=%d distributed=%d movement-type=%d path-type=%d state=%d evaluator=%p source=%u actual-destination=%u at-once=%d script-control=%d actions=%u",
			u32(stalker->movement().level_path().path().size()),
			stalker->movement().level_path().actual(),
			stalker->movement().level_path().failed(),
			stalker->movement().wait_for_distributed_computation(),
			int(stalker->movement().movement_type()),
			int(stalker->movement().path_type()),
			stalker->movement().path_state_for_test(),
			stalker->movement().level_path().evaluator(),
			stalker->ai_location().level_vertex_id(),
			stalker->movement().level_dest_vertex_id(),
			stalker->movement().build_path_at_once_for_test(),
			stalker->GetScriptControl(),
			stalker->GetActionCount());
	}
	RestorePrimaryNavigationRegression();
	return passed ? 1 : -1;
}
} // namespace ImUtils::Viewer
#endif
