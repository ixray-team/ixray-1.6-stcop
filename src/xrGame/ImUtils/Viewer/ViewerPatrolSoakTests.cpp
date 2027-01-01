#include "StdAfx.h"
#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "../../Actor.h"
#include "../../Actor_Flags.h"
#include "../../Level.h"
#include "../../GamePersistent.h"
#include "../../MainMenu.h"
#include "../../ai_space.h"
#include "../../alife_simulator.h"
#include "../../alife_object_registry.h"
#include "../../alife_monster_patrol_path_manager.h"
#include "../../patrol_path_manager.h"
#include "../../patrol_path_params.h"
#include "../../patrol_path_storage.h"
#include "../../patrol_path.h"
#include "../../script_movement_action.h"
#include "../../script_entity_action.h"
#include "../../ai/monsters/snork/snork.h"
#include "../../ai/monsters/control_manager.h"
#include "../../ai/monsters/control_path_builder.h"
#include "../../movement_manager.h"
#include "../../../xrServerEntities/xrServer_Objects_ALife_Monsters.h"
#include "../../../xrServerEntities/xrServer_Objects_ALife.h"
#include "../../../xrEngine/x_ray.h"
#include "../../../xrEngine/Autotest.h"

namespace ViewerPatrolSoakDetail
{
	const char* SnorkPathName()
	{
		return "zat_b33_snork_jump_02_walk";
	}

	bool PrimaryReady()
	{
		const ImUtils::Viewer::CViewerSessionManager* manager = ImUtils::Viewer::ViewerSessionDetail::Manager;
		const CLevel* level = manager != nullptr ? manager->PrimaryLevel : nullptr;
		const CActor* actor = manager != nullptr ? manager->PrimaryActor : nullptr;
		return level != nullptr && !level->IsParallel() && level->bReady && actor != nullptr && actor->g_Alive() && !load_screen_renderer.IsActive() &&
			(g_pGamePersistent->m_pMainMenu == nullptr || !g_pGamePersistent->m_pMainMenu->IsActive());
	}

	void MoveActor(const Fvector& position)
	{
		ImUtils::Viewer::CViewerSessionManager* manager = ImUtils::Viewer::ViewerSessionDetail::Manager;
		if (manager == nullptr || manager->PrimaryActor == nullptr)
			return;
		Fvector destination = position;
		destination.y += 1.5f;
		manager->PrimaryActor->SetActorPosition(destination);
		if (ai().get_alife() != nullptr)
			ai().get_alife()->update_switch();
	}

	CSE_ALifeDynamicObject* ServerObject(ALife::_OBJECT_ID id)
	{
		return ai().get_alife() != nullptr && id != ALife::INVALID_OBJECT_ID ? ai().alife().objects().object(id, true) : nullptr;
	}

	CSE_ALifeDynamicObject* FindSmartTerrain(const char* name)
	{
		if (ai().get_alife() == nullptr)
			return nullptr;
		for (const auto& [id, object] : ai().alife().objects().objects())
		{
			if (object == nullptr || object->cast_smart_zone() == nullptr)
				continue;
			if ((object->name() != nullptr && 0 == _stricmp(object->name(), name)) || (object->name_replace() != nullptr && 0 == _stricmp(object->name_replace(), name)))
				return object;
		}
		return nullptr;
	}

	const char* SmartTerrainName(const CSE_ALifeDynamicObject* object)
	{
		if (object == nullptr)
			return "<missing>";
		const char* specific = object->name_replace();
		return specific != nullptr && specific[0] != 0 ? specific : object->name();
	}

	bool IsSnorkOnPath(CBaseMonster* monster, const char* pathName = SnorkPathName())
	{
		if (monster == nullptr || smart_cast<CSnork*>(monster) == nullptr)
			return false;
		CPatrolPathManager& patrol = monster->control().path_builder().patrol();
		return patrol.get_path() != nullptr && 0 == xr_strcmp(patrol.path_name().c_str(), pathName);
	}

	CSnork* FindSnorkOnPath(bool logCandidates)
	{
		const u32 count = Level().Objects.o_count();
		for (u32 index = 0; index < count; ++index)
		{
			CObject* object = Level().Objects.o_get_by_iterator(index);
			CGameObject* gameObject = object != nullptr ? object->cast_game_object() : nullptr;
			CBaseMonster* monster = gameObject != nullptr ? gameObject->cast_base_monster() : nullptr;
			if (monster == nullptr || smart_cast<CSnork*>(monster) == nullptr)
				continue;
			if (logCandidates)
			{
				CPatrolPathManager& patrol = monster->control().path_builder().patrol();
				Msg("* [patrol-soak] snork candidate id=%u alive=%d path='%s'", monster->ID(), monster->g_Alive(), patrol.get_path() != nullptr ? patrol.path_name().c_str() : "<none>");
			}
			if (monster->g_Alive() && !monster->getDestroy() && IsSnorkOnPath(monster))
				return smart_cast<CSnork*>(monster);
		}
		return nullptr;
	}

	bool CheckActionOwnership(CActor& actor)
	{
		const shared_str pathName = SnorkPathName();
		const xr_shared_ptr<const CPatrolPath> shared = ai().patrol_paths().shared_path(pathName, true);
		if (shared == nullptr || shared->vertex_count() == 0)
		{
			Msg("! [patrol-soak] required stock path '%s' is absent or empty", pathName.c_str());
			return false;
		}

		CPatrolPathParams params(pathName.c_str());
		if (params.m_path != shared)
		{
			Msg("! [patrol-soak] patrol params did not retain the registry owner");
			return false;
		}
		const long initialOwners = shared.use_count();
		{
			CScriptMovementAction full(MonsterSpace::eMA_WalkFwd, &params, 1.f, MonsterSpace::eSP_Default);
			CScriptMovementAction body(MonsterSpace::eBodyStateStand, MonsterSpace::eMovementTypeWalk, DetailPathManager::eDetailPathTypeSmooth, &params);
			CScriptMovementAction shortForm(MonsterSpace::eMA_WalkFwd, &params);
			if (full.m_path != shared || body.m_path != shared || shortForm.m_path != shared || shared.use_count() != initialOwners + 3)
			{
				Msg("! [patrol-soak] movement constructors created independent path owners");
				return false;
			}

			CScriptEntityAction entityAction;
			entityAction.SetAction(full);
			CScriptMovementAction rawAction;
			rawAction.SetPatrolPath(shared.get(), pathName);
			if (entityAction.m_tMovementAction.m_path != shared || rawAction.m_path != shared || shared.use_count() != initialOwners + 5)
			{
				Msg("! [patrol-soak] script copying or the raw Lua entry point did not share ownership");
				return false;
			}

			CPatrolPath foreign("not_a_registered_patrol_path");
			rawAction.SetPatrolPath(&foreign, pathName);
			if (rawAction.m_path != shared || shared.use_count() != initialOwners + 5)
			{
				Msg("! [patrol-soak] an unregistered raw path replaced a valid shared owner");
				return false;
			}

			CPatrolPathManager manager(nullptr, &actor);
			manager.set_path(shared, pathName);
			manager.set_path(shared.get(), pathName);
			manager.set_path(&foreign, pathName);
			if (manager.get_path() != shared.get() || shared.use_count() != initialOwners + 6)
			{
				Msg("! [patrol-soak] patrol manager did not preserve shared ownership");
				return false;
			}
			manager.set_path(static_cast<const CPatrolPath*>(nullptr), pathName);
			if (manager.get_path() != nullptr || shared.use_count() != initialOwners + 5)
			{
				Msg("! [patrol-soak] clearing a patrol manager damaged another owner");
				return false;
			}
		}
		if (shared.use_count() != initialOwners)
		{
			Msg("! [patrol-soak] action destruction left an unexpected owner count");
			return false;
		}
		return true;
	}

	bool CheckServerOwnership(CSnork& snork)
	{
		CSE_ALifeDynamicObject* serverObject = ServerObject(snork.ID());
		CSE_ALifeMonsterAbstract* serverMonster = serverObject != nullptr ? serverObject->cast_monster_abstract() : nullptr;
		const xr_shared_ptr<const CPatrolPath> shared = ai().patrol_paths().shared_path(SnorkPathName(), true);
		if (serverMonster == nullptr || shared == nullptr)
			return false;
		const long initialOwners = shared.use_count();
		CALifeMonsterPatrolPathManager probe(serverMonster);
		probe.path(shared.get());
		if (shared.use_count() != initialOwners + 1)
		{
			Msg("! [patrol-soak] server patrol manager created an independent owner");
			return false;
		}
		CPatrolPath foreign("not_a_registered_server_patrol_path");
		probe.path(&foreign);
		if (&probe.path() != shared.get() || shared.use_count() != initialOwners + 1)
		{
			Msg("! [patrol-soak] rejecting an unregistered server path changed the existing owner");
			return false;
		}
		probe.path(static_cast<const CPatrolPath*>(nullptr));
		return shared.use_count() == initialOwners;
	}

	bool CyclePatrolStorage(const xr_shared_ptr<const CPatrolPath>& retained)
	{
		string_path fileName;
		if (retained == nullptr || !FS.exist(fileName, "$level$", "level.game"))
			return false;
		IReader* stream = FS.r_open(fileName);
		if (stream == nullptr)
			return false;

		const u32 vertexCount = retained->vertex_count();
		ai().patrol_paths_raw().unload();
		const bool survived = retained->vertex_count() == vertexCount;
		ai().patrol_paths_raw().load_raw(ai().get_level_graph(), ai().get_cross_table(), ai().get_game_graph(), *stream);
		FS.r_close(stream);
		const xr_shared_ptr<const CPatrolPath> restored = ai().patrol_paths().shared_path(SnorkPathName(), true);
		const bool passed = survived && restored != nullptr && restored->vertex_count() == vertexCount;
		Msg("* [patrol-soak] patrol registry unload/reload: retained=%d restored=%d vertices=%u", survived, restored != nullptr, vertexCount);
		return passed;
	}
}

void ImUtils::Viewer::CViewerSession::StartPatrolSoakTest(const char* args)
{
	int seconds = 15;
	if (SimulationStress.Active || PatrolSoak.Active || Lifecycle.Active || (args != nullptr && args[0] != 0 && sscanf(args, "%d", &seconds) != 1))
	{
		Msg("! viewer_patrol_soak_test [seconds_per_smart_terrain]");
		return;
	}
	if (!IsActive() || ActivePreset().EditorKind != EViewerEditorKind::LevelSandbox)
	{
		if (ViewerState.Session == EViewerSessionState::Starting || Requests.Contains(EViewerRequest::StartSession))
		{
			Autotest::DeferCompletion();
			PatrolSoak = {};
			PatrolSoak.Active = true;
			PatrolSoak.DwellTicks = u32(clampr(seconds, 1, 120) * 60);
			Msg("* [patrol-soak] start deferred until the requested level sandbox is active");
			return;
		}
		Msg("! [patrol-soak] an active level sandbox is required; no substitute viewer was started");
		if (AutorunDone)
			Console->Execute("quit");
		return;
	}
	Autotest::DeferCompletion();
	PatrolSoak = {};
	PatrolSoak.Active = true;
	PatrolSoak.DwellTicks = u32(clampr(seconds, 1, 120) * 60);
	Msg("* [patrol-soak] start: primary Zaton, every smart terrain for %d seconds, stock snork path '%s'", seconds, ViewerPatrolSoakDetail::SnorkPathName());
}

void ImUtils::Viewer::CViewerSession::FinishPatrolSoakTest(bool passed, const char* reason)
{
	const u32 visited = PatrolSoak.SmartTerrainIndex;
	const u32 total = PatrolSoak.SmartTerrainCount;
	const u32 snorkId = PatrolSoak.SnorkId;
	const u32 ticks = PatrolSoak.TotalTicks;
	const bool restorePosition = PatrolSoak.Stage != SViewerPatrolSoakState::EStage::WaitPrimary;
	const bool hadGodModeCapture = PatrolSoak.GodModeCaptured;
	const bool godModeAtStart = PatrolSoak.GodModeAtStart;
	PatrolSoak.Active = false;
	if (PatrolSoak.GodModeCaptured)
	{
		psActorFlags.set(AF_GOD_MODE, PatrolSoak.GodModeAtStart);
		PatrolSoak.GodModeCaptured = false;
	}
	const bool godModeRestored = !hadGodModeCapture || GodMode() == godModeAtStart;
	if (!godModeRestored)
		passed = false;
	if (restorePosition && ViewerPatrolSoakDetail::PrimaryReady())
		ViewerPatrolSoakDetail::MoveActor(PatrolSoak.StartPosition);
	Msg("* [patrol-soak] %s: %s; smart=%u/%u ticks=%u snork=%u ownership=%d storage-cycle=%d god-restored=%d", passed ? "PASS" : "FAIL", reason, visited, total, ticks, snorkId,
		PatrolSoak.OwnershipPassed, PatrolSoak.StorageCyclePassed, godModeRestored);
	if (AutorunDone)
	{
		if (Autotest::Active())
			Autotest::Complete(passed);
		else
			Console->Execute("quit");
	}
}

void ImUtils::Viewer::CViewerSession::TickPatrolSoakTest()
{
	if (!PatrolSoak.Active || ViewerState.Session == EViewerSessionState::Starting || Requests.Contains(EViewerRequest::StartSession))
		return;
	CPrimaryEditorContextGuard primaryContext;
	if (!IsActive() || ActivePreset().EditorKind != EViewerEditorKind::LevelSandbox)
	{
		FinishPatrolSoakTest(false, "the level sandbox was closed or replaced");
		return;
	}
	++PatrolSoak.TotalTicks;
	const u32 wait = PatrolSoak.Wait++;
	if (PatrolSoak.Stage == SViewerPatrolSoakState::EStage::WaitPrimary)
	{
		if (ViewerPatrolSoakDetail::PrimaryReady() && ViewerState.HasActor)
		{
			if (0 != _stricmp(g_pGameLevel->name().c_str(), "zaton"))
			{
				FinishPatrolSoakTest(false, "the primary level is not Zaton");
				return;
			}
			PatrolSoak.StartPosition = g_actor->Position();
			PatrolSoak.GodModeAtStart = GodMode();
			PatrolSoak.GodModeCaptured = true;
			psActorFlags.set(AF_GOD_MODE, true);
			PatrolSoak.Stage = SViewerPatrolSoakState::EStage::Prepare;
			PatrolSoak.Wait = 0;
			Msg("* [patrol-soak] primary Zaton and the viewer actor are ready; god mode is enabled for the test and will be restored");
			return;
		}
		if (wait > 18000)
			FinishPatrolSoakTest(false, "primary Zaton or the viewer actor did not become ready");
		return;
	}
	if (!ViewerPatrolSoakDetail::PrimaryReady())
	{
		const CViewerSessionManager* manager = ViewerSessionDetail::Manager;
		const CLevel* level = manager != nullptr ? manager->PrimaryLevel : nullptr;
		const CActor* actor = manager != nullptr ? manager->PrimaryActor : nullptr;
		const bool menuActive = g_pGamePersistent->m_pMainMenu != nullptr && g_pGamePersistent->m_pMainMenu->IsActive();
		Msg("! [patrol-soak] readiness lost: level=%p ready=%d actor=%p alive=%d health=%.3f loading=%d menu=%d name='%s'", level, level != nullptr && level->bReady,
			actor, actor != nullptr && actor->g_Alive(), actor != nullptr ? actor->GetfHealth() : 0.f, load_screen_renderer.IsActive(), menuActive, level != nullptr ? level->name().c_str() : "<null>");
		FinishPatrolSoakTest(false, "the primary actor or ready Zaton level was lost");
		return;
	}
	if (!ViewerState.HasActor)
	{
		FinishPatrolSoakTest(false, "the viewer actor was lost");
		return;
	}

	switch (PatrolSoak.Stage)
	{
	case SViewerPatrolSoakState::EStage::Prepare:
	{
		if (ai().get_alife() == nullptr || !ViewerPatrolSoakDetail::CheckActionOwnership(*g_actor))
		{
			FinishPatrolSoakTest(false, "shared patrol ownership checks failed");
			return;
		}
		PatrolSoak.OwnershipPassed = true;
		PatrolSoak.SmartTerrainCount = 0;
		u32 candidateCount = 0;
		const IGameGraph& gameGraph = ai().game_graph();
		const u32 gameVertexCount = gameGraph.header().vertex_count();
		for (const auto& [id, object] : ai().alife().objects().objects())
		{
			if (object == nullptr || object->cast_smart_zone() == nullptr)
				continue;
			++candidateCount;
			if (object->m_tGraphID == GameGraph::_GRAPH_ID(-1) || object->m_tGraphID >= gameVertexCount ||
				gameGraph.vertex(object->m_tGraphID)->level_id() != ai().level_graph().level_id())
				continue;
			if (PatrolSoak.SmartTerrainCount >= SViewerPatrolSoakState::MaxSmartTerrains)
			{
				FinishPatrolSoakTest(false, "Zaton smart terrain count exceeds the explicit test-state capacity");
				return;
			}
			PatrolSoak.SmartTerrains[PatrolSoak.SmartTerrainCount++] = id;
		}
		CSE_ALifeDynamicObject* snorkSmart = ViewerPatrolSoakDetail::FindSmartTerrain("zat_b33");
		const xr_shared_ptr<const CPatrolPath> path = ai().patrol_paths().shared_path(ViewerPatrolSoakDetail::SnorkPathName(), true);
		const CPatrolPath::CVertex* observation = path != nullptr && !path->vertices().empty() ? path->vertices().begin()->second : nullptr;
		if (PatrolSoak.SmartTerrainCount == 0 || snorkSmart == nullptr || observation == nullptr)
		{
			Msg("! [patrol-soak] prerequisites: smart='%s' path=%p vertices=%u observation=%p", snorkSmart != nullptr ? snorkSmart->name() : "<missing>", path.get(), path != nullptr ? path->vertex_count() : 0, observation);
			FinishPatrolSoakTest(false, "Zaton smart terrains or the stock snork observation point are unavailable");
			return;
		}
		PatrolSoak.SnorkSmartId = snorkSmart->ID;
		PatrolSoak.SnorkPosition = observation->data().position();
		PatrolSoak.SnorkPosition.z += 45.f;
		PatrolSoak.SmartTerrainIndex = 0;
		PatrolSoak.Stage = SViewerPatrolSoakState::EStage::VisitSmartTerrain;
		PatrolSoak.Wait = 0;
		Msg("* [patrol-soak] ownership PASS; %u smart terrains queued from %u registry candidates", PatrolSoak.SmartTerrainCount, candidateCount);
		return;
	}
	case SViewerPatrolSoakState::EStage::VisitSmartTerrain:
	{
		if (PatrolSoak.SmartTerrainIndex >= PatrolSoak.SmartTerrainCount)
		{
			FinishPatrolSoakTest(false, "smart terrain index escaped the recorded set");
			return;
		}
		const ALife::_OBJECT_ID id = PatrolSoak.SmartTerrains[PatrolSoak.SmartTerrainIndex];
		CSE_ALifeDynamicObject* smart = ViewerPatrolSoakDetail::ServerObject(id);
		if (smart == nullptr)
		{
			FinishPatrolSoakTest(false, "a recorded smart terrain disappeared before its visit");
			return;
		}
		if (wait == 0)
		{
			ViewerPatrolSoakDetail::MoveActor(smart->o_Position);
			Msg("* [patrol-soak] visiting smart '%s' (%u/%u), dwell=%u ticks", ViewerPatrolSoakDetail::SmartTerrainName(smart), PatrolSoak.SmartTerrainIndex + 1, PatrolSoak.SmartTerrainCount, PatrolSoak.DwellTicks);
		}
		if (wait < PatrolSoak.DwellTicks)
			return;
		++PatrolSoak.SmartTerrainIndex;
		Msg("* [patrol-soak] visited smart '%s' (%u/%u)", ViewerPatrolSoakDetail::SmartTerrainName(smart), PatrolSoak.SmartTerrainIndex, PatrolSoak.SmartTerrainCount);
		PatrolSoak.Wait = 0;
		if (PatrolSoak.SmartTerrainIndex < PatrolSoak.SmartTerrainCount)
			return;
		ViewerPatrolSoakDetail::MoveActor(PatrolSoak.SnorkPosition);
		PatrolSoak.Stage = SViewerPatrolSoakState::EStage::FindSnork;
		Msg("* [patrol-soak] all smart terrains visited; waiting for the stock snork on '%s'", ViewerPatrolSoakDetail::SnorkPathName());
		return;
	}
	case SViewerPatrolSoakState::EStage::FindSnork:
	{
		if (wait % 60 == 0 && ai().get_alife() != nullptr)
			ai().get_alife()->update_switch();
		CSnork* snork = ViewerPatrolSoakDetail::FindSnorkOnPath(wait != 0 && wait % 300 == 0);
		if (snork == nullptr)
		{
			if (wait > 3600)
				FinishPatrolSoakTest(false, "no live stock CSnork acquired the required patrol path");
			return;
		}
		PatrolSoak.SnorkId = snork->ID();
		PatrolSoak.SnorkPosition = snork->Position();
		Msg("* [patrol-soak] stock snork id=%u acquired path '%s'", PatrolSoak.SnorkId, ViewerPatrolSoakDetail::SnorkPathName());
		if (!ViewerPatrolSoakDetail::CheckServerOwnership(*snork))
		{
			FinishPatrolSoakTest(false, "server patrol ownership check failed");
			return;
		}
		const xr_shared_ptr<const CPatrolPath> retained = ai().patrol_paths().shared_path(ViewerPatrolSoakDetail::SnorkPathName(), true);
		PatrolSoak.StorageCyclePassed = ViewerPatrolSoakDetail::CyclePatrolStorage(retained);
		if (!PatrolSoak.StorageCyclePassed)
		{
			FinishPatrolSoakTest(false, "live patrol registry unload/reload failed");
			return;
		}
		ViewerPatrolSoakDetail::MoveActor(PatrolSoak.StartPosition);
		PatrolSoak.Stage = SViewerPatrolSoakState::EStage::WaitOffline;
		PatrolSoak.Wait = 0;
		return;
	}
	case SViewerPatrolSoakState::EStage::WaitOffline:
	{
		CSE_ALifeDynamicObject* serverObject = ViewerPatrolSoakDetail::ServerObject(PatrolSoak.SnorkId);
		CObject* clientObject = Level().Objects.net_Find(PatrolSoak.SnorkId);
		if (wait % 60 == 0 && ai().get_alife() != nullptr)
			ai().get_alife()->update_switch();
		if (serverObject != nullptr && !serverObject->m_bOnline && clientObject == nullptr)
		{
			Msg("* [patrol-soak] snork offline teardown PASS: server offline and client object destroyed");
			ViewerPatrolSoakDetail::MoveActor(PatrolSoak.SnorkPosition);
			PatrolSoak.Stage = SViewerPatrolSoakState::EStage::WaitOnline;
			PatrolSoak.Wait = 0;
			return;
		}
		if (wait > 3600)
			FinishPatrolSoakTest(false, "stock snork did not complete offline teardown");
		return;
	}
	case SViewerPatrolSoakState::EStage::WaitOnline:
	{
		if (wait % 60 == 0 && ai().get_alife() != nullptr)
			ai().get_alife()->update_switch();
		CObject* clientObject = Level().Objects.net_Find(PatrolSoak.SnorkId);
		CGameObject* gameObject = clientObject != nullptr ? clientObject->cast_game_object() : nullptr;
		CBaseMonster* monster = gameObject != nullptr ? gameObject->cast_base_monster() : nullptr;
		if (monster != nullptr && monster->g_Alive() && ViewerPatrolSoakDetail::IsSnorkOnPath(monster))
		{
			Msg("* [patrol-soak] snork online respawn PASS: id=%u path restored", PatrolSoak.SnorkId);
			monster->Die(g_actor);
			monster->setDestroy(true);
			PatrolSoak.Stage = SViewerPatrolSoakState::EStage::WaitDestroyed;
			PatrolSoak.Wait = 0;
			return;
		}
		if (wait > 3600)
			FinishPatrolSoakTest(false, "stock snork did not return online with its patrol path");
		return;
	}
	case SViewerPatrolSoakState::EStage::WaitDestroyed:
	{
		if (Level().Objects.net_Find(PatrolSoak.SnorkId) != nullptr)
		{
			if (wait > 1200)
				FinishPatrolSoakTest(false, "dead stock snork was not destroyed");
			return;
		}
		if (!PatrolSoak.DestructionObserved)
		{
			PatrolSoak.DestructionObserved = true;
			PatrolSoak.Wait = 0;
			Msg("* [patrol-soak] dead snork client teardown observed; draining deferred destruction");
			return;
		}
		if (wait >= 120)
			FinishPatrolSoakTest(true, "all smart terrains, patrol ownership, offline/online and dead-snork teardown passed");
		return;
	}
	case SViewerPatrolSoakState::EStage::WaitPrimary:
		break;
	}
}
#endif
