#include "StdAfx.h"
#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "../../Level.h"
#include "../../Actor.h"
#include "../../ai_space.h"
#include "../../alife_simulator.h"
#include "../../alife_object_registry.h"
#include "../../alife_graph_registry.h"
#include "../../alife_story_registry.h"
#include "../../AnomalyZone.h"
#include "../../GamePersistent.h"
#include "../../GameObject.h"
#include "../../ai_object_location.h"
#include "../../GametaskManager.h"
#include "../../GameTask.h"
#include "../../InventoryOwner.h"
#include "../../Inventory.h"
#include "../../InventoryWeaponSlotLayout.h"
#include "../../HudItem.h"
#include "../../Weapon.h"
#include "../../MainMenu.h"
#include "../../ui/UIStalkersRankingWnd.h"
#include "../../ui/UIGameCustom.h"
#include "../../ui/UITalkWnd.h"
#include "../../ui/UIGameTutorial.h"
#include "../../../xrScripts/script_engine.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../../xrEngine/Autotest.h"
#include "../../../xrEngine/xr_collide_form.h"
#include "../../../xrCore/Kernel/EngineExternal.h"
#include "../../../xrServerEntities/xrServer_Objects_ALife.h"
#include "../../../xrServerEntities/xrServer_Objects_ALife_Monsters.h"
#include "../../../xrServerEntities/character_info.h"
#include "../../ScriptsSubsystems/StoryID/StoryIDManager.h"
#include "../../saved_game_wrapper.h"
#include "../../level_graph.h"
#include "../../space_restrictor.h"
#include "../../../xrCore/xr_ini.h"
#include "../../ai/stalker/ai_stalker.h"
#include "../../stalker_animation_manager.h"
#include "../../stalker_animation_data.h"
#include "../../stalker_animation_data_storage.h"
#include "../../script_binder_object_wrapper.h"
#include "../../../xrUI/ui_base.h"
#include "../../../xrEngine/FontManager.h"
#include "../../ActorEffector.h"
#include "../../movement_manager.h"
#include "../../stalker_movement_manager_smart_cover.h"
#include "../../CharacterPhysicsSupport.h"
#include "../../PHMovementControl.h"
#include "../../ai/monsters/bloodsucker/bloodsucker.h"
#include "../../../xrEngine/CameraBase.h"
#include "../../../xrPhysics/IPHWorld.h"
#include "../../xrServer.h"
#include "../../game_sv_base.h"
#include "../../game_cl_single.h"

namespace ImUtils::Viewer::ViewerSessionDetail
{
	bool FindLocalClientID(xrServer* server, ClientID& out);
}

extern void start_tutorial(const char* name);
extern void stop_tutorial();
extern CUIGameCustom* CurrentGameUI();

namespace ViewerLifecycleDetail
{
	bool AnimationStorageLifetimeProbe();
}

namespace ViewerPrimaryTestDetail
{
	bool Ready()
	{
		if (g_pGameLevel == nullptr || g_pGameLevel->IsParallel() || !g_pGameLevel->bReady || g_actor == nullptr || !g_actor->g_Alive())
		{
			Msg("! viewer_primary_test: a live primary actor is required");
			return false;
		}
		if (g_pGamePersistent->m_pMainMenu != nullptr && g_pGamePersistent->m_pMainMenu->IsActive())
		{
			Msg("! viewer_primary_test: the primary main menu is active; close it first");
			return false;
		}
		return true;
	}

	bool SameText(const char* left, const char* right)
	{
		return left != nullptr && right != nullptr && 0 == _stricmp(left, right);
	}

	bool IniStoryMatches(const CInifile& ini, const char* storyId)
	{
		if (!ini.section_exist("story_object"))
			return false;
		const char* key = nullptr;
		const char* value = nullptr;
		return ini.r_line("story_object", 0, &key, &value) && SameText(key, "story_id") && SameText(value, storyId);
	}

	ALife::_STORY_ID NumericStoryId(const char* storyId)
	{
		if (ai().get_script_engine() == nullptr)
			return ALife::_STORY_ID(-1);
		const luabind::object storyIds = luabind::get_globals(ai().script_engine().lua())["story_ids"];
		if (storyIds.type() != LUA_TTABLE)
			return ALife::_STORY_ID(-1);
		const luabind::object value = storyIds[storyId];
		return value.type() == LUA_TNUMBER ? ALife::_STORY_ID(luabind::object_cast<int>(value)) : ALife::_STORY_ID(-1);
	}

	bool StoryMatches(CSE_ALifeDynamicObject& object, const char* storyId, ALife::_STORY_ID numericId)
	{
		if (SameText(object.name(), storyId) || SameText(object.name_replace(), storyId) || SameText(object.m_script_story_ID.c_str(), storyId))
			return true;
		if (numericId != ALife::_STORY_ID(-1) && object.m_story_id == numericId)
			return true;
		if (SameText(CScriptStoryIDManager::GetInstance().GetID(object.ID), storyId) || IniStoryMatches(object.spawn_ini(), storyId))
			return true;
		return SameText(pSettings->read_if_exists<str_c>(object.name(), "story_id", nullptr), storyId);
	}

	CSE_ALifeDynamicObject* FindStoryObject(const char* storyId)
	{
		if (ai().get_alife() == nullptr)
			return nullptr;
		const ALife::_STORY_ID numericId = NumericStoryId(storyId);
		const ALife::_OBJECT_ID registeredId = CScriptStoryIDManager::GetInstance().GetID(storyId);
		if (CSE_ALifeDynamicObject* registered = ai().alife().objects().object(registeredId, true); registered != nullptr && StoryMatches(*registered, storyId, numericId))
			return registered;
		if (numericId != ALife::_STORY_ID(-1))
		{
			if (CSE_ALifeDynamicObject* registered = ai().alife().story_objects().object(numericId, true); registered != nullptr && StoryMatches(*registered, storyId, numericId))
				return registered;
		}
		u32 logged = 0;
		for (const auto& [id, object] : ai().alife().objects().objects())
		{
			if (object == nullptr)
				continue;
			if (StoryMatches(*object, storyId, numericId))
			{
				Msg("* viewer_test_dialogue: matched id=%u section='%s' name='%s' script-story='%s' story=%u online=%d", object->ID, object->name(), object->name_replace(),
					object->m_script_story_ID.c_str(), unsigned(object->m_story_id), object->m_bOnline);
				return object;
			}
			if (logged < 4 && ((object->name_replace() != nullptr && strstr(object->name_replace(), "barmen") != nullptr) || (object->name() != nullptr && strstr(object->name(), "barmen") != nullptr)))
			{
				++logged;
				Msg("* viewer_test_dialogue: candidate id=%u section='%s' name='%s' script-story='%s' story=%u online=%d", object->ID, object->name(), object->name_replace(),
					object->m_script_story_ID.c_str(), unsigned(object->m_story_id), object->m_bOnline);
			}
		}
		return nullptr;
	}

	CSE_ALifeDynamicObject* FindServerStalker(const CActor* actor)
	{
		if (actor == nullptr || ai().get_alife() == nullptr || ai().alife().graph().actor() == nullptr || !ai().level_graph().has_nodes())
			return nullptr;
		const GameGraph::_LEVEL_ID currentLevel = ai().level_graph().level_id();
		CSE_ALifeDynamicObject* nearest = nullptr;
		float nearestDistance = flt_max;
		for (const auto& [id, object] : ai().alife().objects().objects())
		{
			CSE_ALifeHumanStalker* candidate = smart_cast<CSE_ALifeHumanStalker*>(object);
			if (candidate == nullptr || candidate->m_bOnline || !candidate->g_Alive() || candidate->m_tNodeID == u32(-1) ||
				candidate->ID_Parent != ALife::INVALID_OBJECT_ID || !candidate->can_switch_online() ||
				candidate->m_tGraphID >= ai().game_graph().header().vertex_count() || ai().game_graph().vertex(candidate->m_tGraphID)->level_id() != currentLevel)
				continue;
			const float distance = candidate->o_Position.distance_to_sqr(actor->Position());
			if (distance < nearestDistance)
			{
				nearest = candidate;
				nearestDistance = distance;
			}
		}
		return nearest;
	}

	CInventoryOwner* FindStoryClientObject(const char* storyId, ALife::_STORY_ID numericId)
	{
		const u32 count = Level().Objects.o_count();
		for (u32 index = 0; index < count; ++index)
		{
			CGameObject* object = Level().Objects.o_get_by_iterator(index)->cast_game_object();
			if (object == nullptr)
				continue;
			if (SameText(object->cName().c_str(), storyId) || SameText(object->cNameSect().c_str(), storyId) ||
				(numericId != ALife::_STORY_ID(-1) && object->story_id() == numericId) || (object->spawn_ini() != nullptr && IniStoryMatches(*object->spawn_ini(), storyId)))
				return object->cast_inventory_owner();
			CInventoryOwner* owner = object->cast_inventory_owner();
			if (owner != nullptr &&
				(SameText(owner->CharacterInfo().Profile().c_str(), storyId) || SameText(owner->CharacterInfo().GetSpecificCharacterId().c_str(), storyId)))
				return owner;
		}
		return nullptr;
	}

	CAnomalyZone* FindAnomaly(ALife::_OBJECT_ID id)
	{
		if (g_pGameLevel == nullptr || id == ALife::INVALID_OBJECT_ID)
			return nullptr;
		CObject* object = g_pGameLevel->Objects.net_Find(id);
		CGameObject* gameObject = object != nullptr ? object->cast_game_object() : nullptr;
		return gameObject != nullptr ? gameObject->cast_anomaly_zone() : nullptr;
	}

	CAnomalyZone* FindAvailableAnomaly()
	{
		CAnomalyZone* nearest = nullptr;
		float nearestDistance = flt_max;
		const u32 count = Level().Objects.o_count();
		for (u32 index = 0; index < count; ++index)
		{
			CGameObject* object = Level().Objects.o_get_by_iterator(index)->cast_game_object();
			CAnomalyZone* zone = object != nullptr ? object->cast_anomaly_zone() : nullptr;
			if (zone == nullptr || zone->cast_zone_campfire() != nullptr || !zone->IsEnabled() || zone->ZoneState() == CAnomalyZone::eZoneStateDisabled ||
				zone->CFORM() == nullptr || zone->getDestroy() || zone->CFORM()->getRadius() <= 0.1f)
				continue;
			const float distance = zone->Position().distance_to_sqr(g_actor->Position());
			if (distance < nearestDistance)
			{
				nearest = zone;
				nearestDistance = distance;
			}
		}
		return nearest;
	}

	CSE_ALifeDynamicObject* FindServerAnomaly()
	{
		if (ai().get_alife() == nullptr)
			return nullptr;
		CSE_ALifeDynamicObject* nearest = nullptr;
		float nearestDistance = flt_max;
		for (const auto& [id, object] : ai().alife().objects().objects())
		{
			if (object == nullptr || object->cast_anomalous_zone() == nullptr || object->m_bOnline)
				continue;
			const float distance = object->o_Position.distance_to_sqr(g_actor->Position());
			if (distance < nearestDistance)
			{
				nearest = object;
				nearestDistance = distance;
			}
		}
		return nearest;
	}

	void QuestStatus()
	{
		const shared_str id = "zat_b30_compass_to_barmen_task";
		const CGameTask* task = Level().GameTaskManager()->HasGameTask(id, false);
		Msg("* viewer_test_quest: present=%d state=%d", task != nullptr, task != nullptr ? int(task->GetTaskState()) : -1);
	}

	void RankingSnapshot()
	{
		bool hadActor = false;
		{
			xrCriticalSectionGuard guard(Level().StatisticHumansLock);
			hadActor = std::find(Level().StatisticHumans.begin(), Level().StatisticHumans.end(), SLevelStatisticHuman{ g_actor->ID() }) != Level().StatisticHumans.end();
		}
		add_human_to_top_list(g_actor->ID());
		const auto entries = StalkersRanking::Snapshot();
		const bool found = std::any_of(entries.begin(), entries.end(), [](const StalkersRanking::Entry& entry) { return entry.Id == g_actor->ID(); });
		CUIStalkersRankingWnd rankingWindow;
		rankingWindow.Init();
		rankingWindow.Show(true);
		const bool populated = rankingWindow.GetTopList().GetItem(0) != nullptr;
		rankingWindow.Show(false);
		remove_human_from_top_list(g_actor->ID());
		if (hadActor)
			add_human_to_top_list(g_actor->ID());
		const bool captured = ImUtils::Viewer::CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->SwapChainRTV, "soc_ranking_primary.bmp");
		const bool capturedScene = ImUtils::Viewer::CViewerRenderer::DumpRTVToBmp(GRHI->DevicePtr->RenderRTV, "soc_ranking_scene_rtv.bmp");
		Msg("* [ranking-regression] current-ID snapshot entries=%u actor-present=%d window-populated=%d restored=%d primary-frame=%d intermediate-frame=%d -> %s", u32(entries.size()), found, populated, hadActor, captured, capturedScene,
			(found && populated && captured && capturedScene) ? "PASS" : "FAIL");
		if (Autotest::Active())
			Autotest::Complete(found && populated && captured && capturedScene);
	}

	struct SQuickloadTestState
	{
		CLevel* Level = nullptr;
		const CObject* PreviousActor = nullptr;
		const CALifeSimulator* PreviousAlife = nullptr;
		ALife::_OBJECT_ID HelicopterId = ALife::INVALID_OBJECT_ID;
		xr_string SaveName;
		u32 StartedAt = 0;
		bool LoadRequested = false;
		bool TransitionObserved = false;
	};

	void FinishQuickloadTest(const xr_shared_ptr<SQuickloadTestState>& state, bool passed)
	{
		Msg("* [quickload-regression] helicopter-spawned=%d load-requested=%d transition-observed=%d actor-restored=%d -> %s",
			state->HelicopterId != ALife::INVALID_OBJECT_ID, state->LoadRequested, state->TransitionObserved, passed, passed ? "PASS" : "FAIL");
		if (Autotest::Active())
			Autotest::Complete(passed);
	}

	void TickQuickloadTest(const xr_shared_ptr<SQuickloadTestState>& state)
	{
		CLevel& level = *state->Level;
		if (!state->LoadRequested)
		{
			CObject* object = level.Objects.net_Find(state->HelicopterId);
			if (object != nullptr && object->cast_helicopter() != nullptr && object->processing_enabled())
			{
				state->LoadRequested = true;
				string256 command;
				xr_sprintf(command, "load %s", state->SaveName.c_str());
				Console->Execute(command);
			}
		}
		else
		{
			if (level.IsWorldTeardown() || level.CurrentControlEntity() == nullptr || g_actor == nullptr || load_screen_renderer.IsActive() || loading_save_timer_started)
				state->TransitionObserved = true;
			CObject* actor = level.CurrentControlEntity();
			CActor* liveActor = actor != nullptr ? actor->cast_actor() : nullptr;
			const bool replacedWorld = actor != state->PreviousActor || ai().get_alife() != state->PreviousAlife;
			if (state->TransitionObserved && replacedWorld && level.bReady && !level.IsWorldTeardown() && liveActor != nullptr)
			{
				const bool passed = g_pGameLevel == &level && g_actor == liveActor && level.CurrentEntity() == liveActor && level.Objects.net_Find(actor->ID()) == actor && liveActor->g_Alive() && !actor->getDestroy();
				FinishQuickloadTest(state, passed);
				return;
			}
		}
		if (Device.TimerAsync() - state->StartedAt >= 60000)
		{
			FinishQuickloadTest(state, false);
			return;
		}
		level.schedule_callback(&level, 100, [state] { TickQuickloadTest(state); });
	}

	void StartQuickloadTest(const char* saveName)
	{
		if (!EngineExternal().ShadowOfChernobylMode() || !CSavedGameWrapper::saved_game_exist(saveName))
		{
			Msg("! [quickload-regression] a valid SoC save is required: '%s'", saveName);
			if (Autotest::Active())
				Autotest::Complete(false);
			return;
		}
		Autotest::DeferCompletion();
		CLevel* level = static_cast<CLevel*>(g_pGameLevel);
		Fvector position = g_actor->Position();
		position.x += 5.f;
		position.y += 5.f;
		CSE_Abstract* entity = level->spawn_item("helicopter", position, ai().level_graph().vertex_id(position), ALife::INVALID_OBJECT_ID, true);
		if (CSE_ALifeHelicopter* helicopter = entity != nullptr ? smart_cast<CSE_ALifeHelicopter*>(entity) : nullptr; helicopter != nullptr)
		{
			helicopter->startup_animation = "idle";
			if (helicopter->engine_sound.size() == 0)
				helicopter->engine_sound = pSettings->r_string("helicopter", "broken_snd");
		}
		const ClientID clientId = level->GetClientID();
		if (entity == nullptr || clientId.value() == 0 || level->RemoteServerEndpoint() == nullptr || level->RemoteServerEndpoint()->game == nullptr)
		{
			if (entity != nullptr)
				F_entity_Destroy(entity);
			if (Autotest::Active())
				Autotest::Complete(false);
			return;
		}
		CSE_Abstract* spawned = level->RemoteServerEndpoint()->game->spawn_end(entity, clientId);
		if (spawned == nullptr)
		{
			if (Autotest::Active())
				Autotest::Complete(false);
			return;
		}
		auto state = xr_make_shared<SQuickloadTestState>();
		state->Level = level;
		state->PreviousActor = g_actor;
		state->PreviousAlife = ai().get_alife();
		state->HelicopterId = spawned->ID;
		state->SaveName = saveName;
		state->StartedAt = Device.TimerAsync();
		level->schedule_callback(level, 500, [state] { TickQuickloadTest(state); });
	}
}

void ImUtils::Viewer::CViewerSession::PrimaryTestNow(const char* args)
{
	string64 operation = {};
	if (args == nullptr || sscanf(args, "%63s", operation) != 1)
	{
		Msg("! viewer_primary_test <dialogue_prepare|dialogue_start|dialogue_stop|tutorial_start|tutorial_stop|quest_start|quest_complete|quest_status|anomaly_prepare|anomaly_enter|anomaly_status|anomaly_leave|quickload_helicopter>");
		return;
	}
	if (!ViewerPrimaryTestDetail::Ready())
		return;

	if (0 == _stricmp(operation, "quickload_helicopter"))
	{
		const char* saveName = strchr(args, ' ');
		saveName = saveName != nullptr ? saveName + 1 : "regression_cordon";
		while (*saveName == ' ')
			++saveName;
		ViewerPrimaryTestDetail::StartQuickloadTest(*saveName != 0 ? saveName : "regression_cordon");
		return;
	}

	if (0 == _stricmp(operation, "hud_spawn"))
	{
		PrimaryNpcId = ALife::INVALID_OBJECT_ID;
		if (Lifecycle.HudNpcSection[0] == 0)
		{
			for (u32 index = 0; index < Level().Objects.o_count(); ++index)
			{
				CAI_Stalker* candidate = Level().Objects.o_get_by_iterator(index)->cast_stalker();
				if (candidate != nullptr && candidate->CObject::cast_actor() == nullptr && candidate->g_Alive() && pSettings->section_exist(candidate->cNameSect()))
				{
					xr_strcpy(Lifecycle.HudNpcSection, candidate->cNameSect().c_str());
					break;
				}
			}
			if (Lifecycle.HudNpcSection[0] == 0)
			{
				const char* section = EngineExternal().ShadowOfChernobylMode() ? "esc_stalker_respawn_1" : "sim_default_stalker_0";
				if (!pSettings->section_exist(section))
				{
					Msg("! [hud-isolation] no live non-player stalker and the stock NPC section '%s' is unavailable", section);
					return;
				}
				xr_strcpy(Lifecycle.HudNpcSection, section);
				Msg("* [hud-isolation] using the stock non-player NPC section '%s' because no live NPC is available", section);
			}
		}
		if (Level().Server == nullptr || Level().Server->game == nullptr)
			return;
		CSE_ALifeDynamicObject* object = ViewerPrimaryTestDetail::FindServerStalker(g_actor);
		if (object == nullptr)
		{
			Msg("! [hud-isolation] no live or offline ALife NPC is available for the primary HUD fixture");
			return;
		}
		PrimaryNpcId = object->ID;
		Fvector position = object->o_Position;
		position.x += 2.f;
		g_actor->SetActorPosition(position);
		if (!object->m_bOnline)
		{
			ai().alife().set_switch_centre(g_actor->Position());
			ai().get_alife()->update_switch();
		}
		Msg("* [hud-isolation] bringing the existing ALife NPC %u ('%s') online through the stock switch: level=%u graph=%u position=[%.3f %.3f %.3f] online=%d",
			PrimaryNpcId, object->name(), ai().level_graph().level_id(), object->m_tGraphID, VPUSH(object->o_Position), object->m_bOnline);
		return;
	}
	if (0 == _stricmp(operation, "dialogue_prepare"))
	{
		constexpr const char* BarmanStory = "zat_a2_stalker_barmen";
		PrimaryNpcId = ALife::INVALID_OBJECT_ID;
		CSE_ALifeDynamicObject* object = ViewerPrimaryTestDetail::FindStoryObject(BarmanStory);
		if (object != nullptr)
		{
			PrimaryNpcId = object->ID;
			Fvector position = object->o_Position;
			position.x += 2.f;
			g_actor->SetActorPosition(position);
			if (!object->m_bOnline && ai().get_alife() != nullptr)
				ai().get_alife()->update_switch();
			Msg("* viewer_test_dialogue: server id=%u online=%d graph=%u used-ai=%d direct-control=%d client=%p", PrimaryNpcId, object->m_bOnline, object->m_tGraphID,
				object->used_ai_locations(), object->m_bDirectControl, Level().Objects.net_Find(PrimaryNpcId));
			return;
		}
		CInventoryOwner* partner = ViewerPrimaryTestDetail::FindStoryClientObject(BarmanStory, ViewerPrimaryTestDetail::NumericStoryId(BarmanStory));
		if (partner == nullptr)
		{
			Msg("! viewer_test_dialogue: the real barman is absent from the primary server and client; no substitute was spawned");
			return;
		}
		CGameObject* gameObject = partner->cast_game_object();
		if (gameObject == nullptr)
		{
			Msg("! viewer_test_dialogue: the matched barman has no client game object");
			return;
		}
		PrimaryNpcId = gameObject->ID();
		Msg("* viewer_test_dialogue: existing online barman id=%u section='%s'", PrimaryNpcId, gameObject->cNameSect().c_str());
		return;
	}
	if (0 == _stricmp(operation, "dialogue_start"))
	{
		CObject* object = Level().Objects.net_Find(PrimaryNpcId);
		CInventoryOwner* partner = object != nullptr ? object->cast_inventory_owner() : nullptr;
		if (partner == nullptr)
		{
			Msg("! viewer_test_dialogue: barman is not online on the primary client");
			return;
		}
		Fvector position = object->Position();
		position.x += 1.5f;
		g_actor->SetActorPosition(position);
		g_actor->RunTalkDialog(partner, false);
		CUIGameCustom* ui = CurrentGameUI();
		const bool shown = ui != nullptr && ui->TalkMenu != nullptr && ui->TalkMenu->IsActiveTalkUi();
		Msg("* viewer_test_dialogue: talking=%d ui-shown=%d partner=%u", g_actor->IsTalking(), shown, PrimaryNpcId);
		return;
	}
	if (0 == _stricmp(operation, "dialogue_stop"))
	{
		if (g_actor->IsTalking())
			g_actor->StopTalk();
		CUIGameCustom* ui = CurrentGameUI();
		const bool shown = ui != nullptr && ui->TalkMenu != nullptr && ui->TalkMenu->IsActiveTalkUi();
		Msg("* viewer_test_dialogue: closed=%d ui-shown=%d", !g_actor->IsTalking(), shown);
		return;
	}
	if (0 == _stricmp(operation, "tutorial_start"))
	{
		start_tutorial("intro_game");
		const CUISequencer* tutorial = Level().Flow.Tutorial;
		Msg("* viewer_test_tutorial: active=%d name='%s'", tutorial != nullptr, tutorial != nullptr ? tutorial->m_name : "invalid");
		return;
	}
	if (0 == _stricmp(operation, "tutorial_stop"))
	{
		stop_tutorial();
		Msg("* viewer_test_tutorial: stopped=%d", Level().Flow.Tutorial == nullptr);
		return;
	}
	if (0 == _stricmp(operation, "quest_start"))
	{
		try
		{
			luabind::functor<luabind::object> getManager;
			if (!ai().script_engine().functor("task_manager.get_task_manager", getManager))
			{
				Msg("! viewer_test_quest: stock task manager is unavailable");
				return;
			}
			luabind::object manager = getManager();
			luabind::object giveTask = manager["give_task"];
			if (giveTask.type() != LUA_TFUNCTION)
			{
				Msg("! viewer_test_quest: stock give_task is unavailable");
				return;
			}
			giveTask(manager, "zat_b30_compass_to_barmen_task");
			ViewerPrimaryTestDetail::QuestStatus();
		}
		catch (const std::exception& error)
		{
			Msg("! viewer_test_quest: %s", error.what());
		}
		return;
	}
	if (0 == _stricmp(operation, "quest_complete"))
	{
		g_actor->GiveInfoPortion("zat_b30_barmen_got_af");
		ViewerPrimaryTestDetail::QuestStatus();
		return;
	}
	if (0 == _stricmp(operation, "quest_status"))
	{
		ViewerPrimaryTestDetail::QuestStatus();
		return;
	}
	if (0 == _stricmp(operation, "anomaly_prepare"))
	{
		PrimaryAnomalyId = ALife::INVALID_OBJECT_ID;
		if (CAnomalyZone* zone = ViewerPrimaryTestDetail::FindAvailableAnomaly())
		{
			PrimaryAnomalyId = zone->ID();
			const Fvector& position = zone->Position();
			Msg("* viewer_test_anomaly: existing zone id=%u section='%s' enabled=%d position=[%.3f %.3f %.3f]", PrimaryAnomalyId, zone->cNameSect().c_str(), zone->IsEnabled(),
				position.x, position.y, position.z);
			return;
		}
		CSE_ALifeDynamicObject* object = ViewerPrimaryTestDetail::FindServerAnomaly();
		if (object == nullptr)
		{
			Msg("! viewer_test_anomaly: no real anomaly exists in the primary level; no substitute was spawned");
			return;
		}
		PrimaryAnomalyId = object->ID;
		g_actor->SetActorPosition(object->o_Position);
		if (ai().get_alife() != nullptr)
			ai().get_alife()->update_switch();
		Msg("* viewer_test_anomaly: existing server zone id=%u section='%s' online=%d client=%p", PrimaryAnomalyId, object->name(), object->m_bOnline, ViewerPrimaryTestDetail::FindAnomaly(PrimaryAnomalyId));
		return;
	}
	if (0 == _stricmp(operation, "anomaly_enter"))
	{
		CAnomalyZone* zone = ViewerPrimaryTestDetail::FindAnomaly(PrimaryAnomalyId);
		if (zone == nullptr)
		{
			Msg("! viewer_test_anomaly: client zone is unavailable");
			return;
		}
		g_actor->SetActorPosition(zone->Position());
		Msg("* viewer_test_anomaly: entered id=%u section='%s'", PrimaryAnomalyId, zone->cNameSect().c_str());
		return;
	}
	if (0 == _stricmp(operation, "anomaly_status"))
	{
		CAnomalyZone* zone = ViewerPrimaryTestDetail::FindAnomaly(PrimaryAnomalyId);
		if (zone == nullptr)
		{
			Msg("! viewer_test_anomaly: client zone is unavailable");
			return;
		}
		const bool inside = SZoneObjectInfo::get(zone, g_actor);
		Msg("* viewer_test_anomaly: inside=%d zone-state=%d actor-alive=%d primary-objects=%u", inside,
			int(zone->ZoneState()), g_actor->g_Alive(), Level().Objects.o_count());
		return;
	}
	if (0 == _stricmp(operation, "anomaly_leave"))
	{
		CAnomalyZone* zone = ViewerPrimaryTestDetail::FindAnomaly(PrimaryAnomalyId);
		if (zone != nullptr)
		{
			Fvector position = zone->Position();
			position.z += 12.f;
			g_actor->SetActorPosition(position);
		}
		Msg("* viewer_test_anomaly: left id=%u", PrimaryAnomalyId);
		PrimaryAnomalyId = ALife::INVALID_OBJECT_ID;
		return;
	}
	if (0 == _stricmp(operation, "ranking"))
	{
		ViewerPrimaryTestDetail::RankingSnapshot();
		return;
	}
	if (0 == _stricmp(operation, "bloodsucker_probe"))
	{
		CLevel* level = static_cast<CLevel*>(g_pGameLevel);
		Fvector position = g_actor->Position();
		position.x += 2.f;
		position.y += 1.f;
		CSE_Abstract* entity = level->spawn_item("bloodsucker_normal", position, ai().level_graph().vertex_id(position), ALife::INVALID_OBJECT_ID, true);
		const ClientID clientId = level->GetClientID();
		if (entity == nullptr || clientId.value() == 0 || level->RemoteServerEndpoint() == nullptr || level->RemoteServerEndpoint()->game == nullptr)
		{
			if (entity != nullptr)
				F_entity_Destroy(entity);
			if (Autotest::Active())
				Autotest::Complete(false);
			return;
		}
		CSE_Abstract* spawned = level->RemoteServerEndpoint()->game->spawn_end(entity, clientId);
		if (spawned == nullptr)
		{
			if (Autotest::Active())
				Autotest::Complete(false);
			return;
		}
		const ALife::_OBJECT_ID id = spawned->ID;
		level->schedule_callback(level, 500, [level, id]
		{
			CObject* object = level->Objects.net_Find(id);
			CAI_Bloodsucker* monster = object != nullptr ? smart_cast<CAI_Bloodsucker*>(object->cast_game_object()) : nullptr;
			if (monster != nullptr)
				monster->jump(monster->Position(), 1.f);
			const bool passed = monster != nullptr && monster->Visual() != nullptr;
			Msg("* [bloodsucker-regression] stock SoC model spawn and scripted jump guard -> %s", passed ? "PASS" : "FAIL");
			if (Autotest::Active())
				Autotest::Complete(passed);
		});
		return;
	}
	Msg("! viewer_primary_test: unknown operation '%s'", operation);
}


namespace ViewerLifecycleDetail
{
	constexpr const char* EditorNames[] = { "sandbox", "ogf", "material", "particle", "ai" };
	constexpr ImUtils::Viewer::EViewerEditorKind EditorKinds[] = {
		ImUtils::Viewer::EViewerEditorKind::LevelSandbox,
		ImUtils::Viewer::EViewerEditorKind::OgfPreview,
		ImUtils::Viewer::EViewerEditorKind::MaterialEditor,
		ImUtils::Viewer::EViewerEditorKind::ParticleEditor,
		ImUtils::Viewer::EViewerEditorKind::AiEditor,
	};
	constexpr const char* StageNames[] = { "viewer-ready", "start-primary", "skip-intro", "editor-checks", "save-load", "wait-save", "primary-gameplay", "change-level", "save-transition", "tool-windows", "next-editor" };

	void CloseToolWindows();

	const char* EditorName(ImUtils::Viewer::EViewerEditorKind kind)
	{
		switch (kind)
		{
		case ImUtils::Viewer::EViewerEditorKind::LevelSandbox: return "sandbox";
		case ImUtils::Viewer::EViewerEditorKind::OgfPreview: return "ogf";
		case ImUtils::Viewer::EViewerEditorKind::MaterialEditor: return "material";
		case ImUtils::Viewer::EViewerEditorKind::ParticleEditor: return "particle";
		case ImUtils::Viewer::EViewerEditorKind::AiEditor: return "ai";
		}
		return "unknown";
	}

	bool PrimaryAvailable(bool allowLoading)
	{
		const CLevel* primary = ImUtils::Viewer::ViewerSessionDetail::Manager != nullptr ? ImUtils::Viewer::ViewerSessionDetail::Manager->PrimaryLevel : nullptr;
		if (primary == nullptr && g_pGameLevel != nullptr && !g_pGameLevel->IsParallel())
			primary = static_cast<const CLevel*>(g_pGameLevel);
		const CActor* actor = ImUtils::Viewer::ViewerSessionDetail::Manager != nullptr ? ImUtils::Viewer::ViewerSessionDetail::Manager->PrimaryActor : g_actor;
		return primary != nullptr && !primary->IsParallel() && primary->bReady && actor != nullptr && actor->g_Alive() &&
			(allowLoading || !load_screen_renderer.IsActive()) && (g_pGamePersistent->m_pMainMenu == nullptr || !g_pGamePersistent->m_pMainMenu->IsActive());
	}

	bool PrimaryCanContinue()
	{
		return PrimaryAvailable(true);
	}

	bool PrimaryReady();

	bool IsNoWeaponRestrictor(CSpaceRestrictor& restrictor)
	{
		if (strstr(restrictor.cName().c_str(), "noweap") != nullptr)
			return true;
		CInifile* ini = restrictor.spawn_ini();
		return ini != nullptr && ini->section_exist("logic") && strstr(ini->read_if_exists<str_c>("logic", "active", ""), "no_weapon") != nullptr;
	}

	bool PrimaryInsideNoWeaponZone()
	{
		if (ImUtils::Viewer::ViewerSessionDetail::Manager == nullptr || ImUtils::Viewer::ViewerSessionDetail::Manager->PrimaryActor == nullptr || ImUtils::Viewer::ViewerSessionDetail::Manager->PrimaryLevel == nullptr)
			return false;
		const Fsphere bounds = { ImUtils::Viewer::ViewerSessionDetail::Manager->PrimaryActor->Position(), 0.5f };
		for (u32 index = 0; index < ImUtils::Viewer::ViewerSessionDetail::Manager->PrimaryLevel->Objects.o_count(); ++index)
		{
			CSpaceRestrictor* restrictor = ImUtils::Viewer::ViewerSessionDetail::Manager->PrimaryLevel->Objects.o_get_by_iterator(index)->cast_restrictor();
			if (restrictor != nullptr && restrictor->CFORM() != nullptr && IsNoWeaponRestrictor(*restrictor) && restrictor->inside(bounds))
				return true;
		}
		return false;
	}

	bool MovePrimaryOutsideNoWeaponZone(ImUtils::Viewer::SViewerLifecycleTestState& Lifecycle)
	{
		if (Lifecycle.OMFExitZoneRequested || ImUtils::Viewer::ViewerSessionDetail::Manager == nullptr)
			return Lifecycle.OMFExitZoneRequested;
		ImUtils::Viewer::CViewerSessionManager& manager = *ImUtils::Viewer::ViewerSessionDetail::Manager;
		CActor* actor = manager.PrimaryActor;
		const ILevelGraph* graph = ai().get_level_graph();
		if (actor == nullptr || actor->cam_Active() == nullptr || graph == nullptr || !graph->has_nodes())
			return false;
		const Fvector original = actor->Position();
		const Fsphere originalBounds = { original, 0.5f };
		xr_vector<CSpaceRestrictor*> noWeapons;
		for (u32 objectIndex = 0; objectIndex < manager.PrimaryLevel->Objects.o_count(); ++objectIndex)
		{
			CSpaceRestrictor* restrictor = manager.PrimaryLevel->Objects.o_get_by_iterator(objectIndex)->cast_restrictor();
			if (restrictor == nullptr || restrictor->CFORM() == nullptr || !IsNoWeaponRestrictor(*restrictor))
				continue;
			noWeapons.push_back(restrictor);
			if (restrictor->inside(originalBounds))
			{
				Msg("* [editor-checks] no-weapon restrictor '%s' contains the original position; position=[%.3f %.3f %.3f] radius=%.3f",
					restrictor->cName().c_str(), VPUSH(restrictor->Position()), restrictor->Radius());
			}
		}
		u32 selectedVertex = u32(-1);
		Fvector selectedPosition = {};
		float nearestDistance = flt_max;
		for (u32 vertex = 0; vertex < graph->header().vertex_count(); ++vertex)
		{
			if (!graph->valid_vertex_id(vertex))
				continue;
			Fvector candidate = graph->vertex_position(vertex);
			candidate.y += 0.1f;
			Fsphere bounds = { candidate, 0.5f };
			bool insideNoWeapon = false;
			for (const CSpaceRestrictor* restrictor : noWeapons)
			{
				if (!restrictor->inside(bounds))
					continue;
				insideNoWeapon = true;
				break;
			}
			if (insideNoWeapon)
				continue;
			const float distance = original.distance_to_sqr(candidate);
			if (distance >= nearestDistance)
				continue;
			selectedVertex = vertex;
			selectedPosition = candidate;
			nearestDistance = distance;
		}
		if (graph->valid_vertex_id(selectedVertex))
		{
			Lifecycle.OMFExitActor.Position = original;
			Lifecycle.OMFExitActor.Yaw = actor->cam_Active()->yaw;
			Lifecycle.OMFExitActor.Pitch = actor->cam_Active()->pitch;
			Lifecycle.OMFExitActor.Captured = true;
			Lifecycle.OMFExitZoneRequested = true;
			actor->SetActorPosition(selectedPosition);
			Msg("* [editor-checks] moved the primary actor from [%.3f %.3f %.3f] to graph vertex %u at [%.3f %.3f %.3f] outside every no-weapon restrictor; distance=%.3f",
				VPUSH(original), selectedVertex, VPUSH(selectedPosition), sqrtf(nearestDistance));
			return true;
		}
		Lifecycle.OMFExitZoneRequested = true;
		Msg("! [editor-checks] no graph vertex outside the registered no-weapon restrictors was found");
		return false;
	}

	void RestorePrimaryWeaponExit(ImUtils::Viewer::SViewerLifecycleTestState& Lifecycle)
	{
		if (!Lifecycle.OMFExitActor.Captured)
		{
			Lifecycle.OMFExitZoneRequested = false;
			return;
		}
		if (ImUtils::Viewer::ViewerSessionDetail::Manager != nullptr && ImUtils::Viewer::ViewerSessionDetail::Manager->PrimaryLevel != nullptr)
		{
			ImUtils::Viewer::CPrimaryEditorContextGuard primary;
			CActor* actor = ImUtils::Viewer::ViewerSessionDetail::Manager->PrimaryActor;
			if (actor != nullptr && actor->cam_Active() != nullptr)
			{
				actor->SetActorPosition(Lifecycle.OMFExitActor.Position);
				actor->cam_Active()->Set(Lifecycle.OMFExitActor.Yaw, Lifecycle.OMFExitActor.Pitch, 0.f);
				actor->cam_Active()->prev_yaw = Lifecycle.OMFExitActor.Yaw;
				actor->cam_Active()->prev_pitch = Lifecycle.OMFExitActor.Pitch;
			}
		}
		Lifecycle.OMFExitActor = {};
		Lifecycle.OMFExitZoneRequested = false;
	}

	bool PreparePrimaryHudItem(u32 Wait, ImUtils::Viewer::SViewerLifecycleTestState& Lifecycle)
	{
		if (!PrimaryReady() || ImUtils::Viewer::ViewerSessionDetail::Manager == nullptr)
			return false;
		ImUtils::Viewer::CPrimaryEditorContextGuard editorContext;
		ImUtils::Viewer::CViewerSessionManager& manager = *ImUtils::Viewer::ViewerSessionDetail::Manager;
		CActor* actor = manager.PrimaryActor;
		if (Wait % 120 == 0)
		{
			Msg("! [editor-checks] primary HUD prerequisites: actor=%p primary-hud=%p model=%p", actor, manager.PrimaryPlayerHud,
				manager.PrimaryPlayerHud != nullptr ? manager.PrimaryPlayerHud->GetModel() : nullptr);
		}
		if (actor == nullptr || manager.PrimaryPlayerHud == nullptr || (!EngineExternal().ShadowOfChernobylMode() && manager.PrimaryPlayerHud->GetModel() == nullptr))
			return false;
		if (EngineExternal().ShadowOfChernobylMode() && manager.PrimaryPlayerHud->GetModel() == nullptr)
			return true;
		if (actor->IsTalking())
		{
			actor->StopTalk();
			Msg("* [editor-checks] closed the primary dialogue before the OMF weapon check");
			return false;
		}
		CInventory& inventory = actor->inventory();
		if (Wait % 120 == 0)
		{
			CUIGameCustom* gameUI = CurrentGameUI();
			Msg("! [editor-checks] primary input: disabled=%d precache=%u paused=%d local-player=%p current=%p actor=%p remote=%d ui=%p active=%u next=%u",
				manager.PrimaryLevel->InputDisabled, Device.dwPrecacheFrame, Device.Paused(), manager.PrimaryLevel->game != nullptr ? manager.PrimaryLevel->game->local_player : nullptr,
				manager.PrimaryLevel->CurrentEntity(), actor, actor->Remote(), gameUI != nullptr ? gameUI->TopInputReceiver() : nullptr, inventory.GetActiveSlot(), inventory.GetNextActiveSlot());
		}
		PIItem active = inventory.ActiveItem();
		CHudItem* activeHud = active != nullptr ? active->cast_hud_item() : nullptr;
		CWeapon* activeWeapon = active != nullptr ? active->cast_weapon() : nullptr;
		const bool activeHidden = activeWeapon != nullptr && (activeWeapon->IsHidden() || activeWeapon->IsHiding());
		if (activeHud != nullptr && !activeHidden)
		{
			const bool ready = activeWeapon != nullptr ? activeWeapon->show_crosshair() : activeHud->HudItemData() != nullptr;
			if (!ready && Wait % 120 == 0)
			{
				Msg("* [editor-checks] active HUD '%s' is not ready: state=%u next=%u pending=%d zoom=%d zoom-hide=%d laser=%d attachments=%u hud-data=%p crosshair=%d movement=0x%x",
					active->object().cNameSect().c_str(), activeHud->GetState(), activeHud->GetNextState(), activeHud->IsPending(), activeHud->IsZoomed(), activeWeapon != nullptr && activeWeapon->ZoomHideCrosshair(),
					activeWeapon != nullptr && activeWeapon->m_bTacticalLaserStatus, activeWeapon != nullptr ? u32(activeWeapon->m_flash_lasers.size()) : 0, activeHud->HudItemData(), ready, actor->GetMovementState(eReal));
			}
			return ready;
		}
		if (activeHidden && Wait % 120 == 0)
		{
			const attachable_hud_item* attached = g_player_hud != nullptr ? g_player_hud->attached_item(0) : nullptr;
			const attachable_hud_item* second = g_player_hud != nullptr ? g_player_hud->attached_item(1) : nullptr;
			const CHudItem* secondItem = second != nullptr ? second->m_parent_hud_item : nullptr;
			Msg("* [editor-checks] active weapon '%s' is hidden or hiding: state=%u next=%u active-slot=%u next-slot=%u; selecting another existing item instead of toggling the same slot",
				active->object().cNameSect().c_str(), activeWeapon->GetState(), activeWeapon->GetNextState(), inventory.GetActiveSlot(), inventory.GetNextActiveSlot());
			Msg("* [editor-checks] hide motion='%s' definition=%p time=%u/%u/%u now=%u running=%d started=%u attached=%p/%p parent=%p/%p focus=%d hud-view=%d overlay=%d anim-state=%u",
				activeWeapon->m_current_motion.c_str(), activeWeapon->m_current_motion_def, activeWeapon->m_dwMotionStartTm, activeWeapon->m_dwMotionCurrTm, activeWeapon->m_dwMotionEndTm, Device.dwTimeGlobal,
				activeWeapon->m_bStopAtEndAnimIsRunning, activeWeapon->m_startedMotionState, activeWeapon->HudItemData(), attached, activeWeapon,
				attached != nullptr ? attached->m_parent_hud_item : nullptr, actor->IsFocused(), actor->HUDview(), activeWeapon->OverlayActive(), activeWeapon->AnimState());
			if (secondItem != nullptr)
			{
				Msg("* [editor-checks] second-hand '%s' state=%u next=%u pending=%d motion='%s' definition=%p time=%u/%u now=%u running=%d overlay=%d anim-state=%u",
					secondItem->HudSection().c_str(), secondItem->GetState(), secondItem->GetNextState(), secondItem->IsPending(), secondItem->m_current_motion.c_str(), secondItem->m_current_motion_def,
					secondItem->m_dwMotionCurrTm, secondItem->m_dwMotionEndTm, Device.dwTimeGlobal, secondItem->m_bStopAtEndAnimIsRunning,
					secondItem->OverlayActive(), secondItem->AnimState());
			}
		}
		if (inventory.GetNextActiveSlot() != NO_ACTIVE_SLOT && inventory.GetNextActiveSlot() != inventory.GetActiveSlot() && inventory.ItemFromSlot(inventory.GetNextActiveSlot()) != nullptr)
			return false;

		constexpr u16 Slots[] = { INV_SLOT_2, INV_SLOT_3, KNIFE_SLOT, BINOCULAR_SLOT, PISTOL_SLOT_NEW };
		for (u32 index = 0; index < std::size(Slots); ++index)
		{
			PIItem item = inventory.ItemFromSlot(Slots[index]);
			const EGameActions action = static_cast<EGameActions>(InventoryWeaponSlotToGameAction(Slots[index]));
			if (item == nullptr || item == active || item->cast_hud_item() == nullptr || action == kWeaponCycleNoGameAction)
				continue;
			if (inventory.IsSlotBlocked(item))
			{
				bool zoneHidden = false;
				if (ai().get_script_engine() != nullptr)
				{
					luabind::functor<bool> checkZone;
					zoneHidden = ai().script_engine().functor("bind_stalker.check_for_weapon_hide_by_zones", checkZone) && checkZone();
				}
				if (zoneHidden)
					MovePrimaryOutsideNoWeaponZone(Lifecycle);
				if (Wait % 120 == 0)
				{
					Msg("* [editor-checks] waiting for the game to release blocked weapon slot %u without changing its lock count; can=%d movement=0x%x holder=%p focus=%d external=%d talking=%d zone-hide=%d exit-requested=%d", Slots[index],
						inventory.m_slots[Slots[index]].CanBeActivated(), actor->GetMovementState(eReal), actor->Holder(), actor->IsCameraFocusInputLocked(), actor->input_external_handler_installed(), actor->IsTalking(), zoneHidden, Lifecycle.OMFExitZoneRequested);
				}
				return false;
			}
			for (int key = 0; key < SDL_SCANCODE_COUNT; ++key)
			{
				if (!is_binded(action, key))
					continue;
				if (Wait % 120 == 0)
				{
					Msg("! [editor-checks] equip guards: slot=%u current=%u can=%d blocked=%d skip=%d focus=%d external=%d animator=%d action=%d level-block=%d capture=%d talking=%d movement=0x%x holder=%p allow=%d next-item=%p",
						item->BaseSlot(), item->CurrSlot(), inventory.m_slots[Slots[index]].CanBeActivated(), inventory.IsSlotBlocked(item),
						manager.PrimaryLevel->game->local_player != nullptr && manager.PrimaryLevel->game->local_player->IsSkip(),
						actor->IsCameraFocusInputLocked(), actor->input_external_handler_installed(), actor->HudAnimator() != nullptr && actor->HudAnimator()->IsAnyAnimatorActive(),
						get_binded_action(key), manager.PrimaryLevel->is_block_action(static_cast<EGameActions>(action)), GImGUIManager->IsCapturingInputs(), actor->IsTalking(), actor->GetMovementState(eReal), actor->Holder(),
						g_player_hud->allow_activation(item->cast_hud_item()), inventory.ItemFromSlot(inventory.GetNextActiveSlot()));
				}
				manager.PrimaryLevel->IR_OnKeyboardPress(key);
				manager.PrimaryLevel->IR_OnKeyboardRelease(key);
				Msg("* [editor-checks] requested the primary inventory's existing '%s' through its normal key binding", item->object().cNameSect().c_str());
				return false;
			}
		}
		if (Wait % 120 == 0)
		{
			CUIGameCustom* gameUI = CurrentGameUI();
			Msg("! [editor-checks] primary input: disabled=%d precache=%u paused=%d local-player=%p current=%p actor=%p remote=%d ui=%p active=%u next=%u",
				manager.PrimaryLevel->InputDisabled, Device.dwPrecacheFrame, Device.Paused(), manager.PrimaryLevel->game != nullptr ? manager.PrimaryLevel->game->local_player : nullptr,
				manager.PrimaryLevel->CurrentEntity(), actor, actor->Remote(), gameUI != nullptr ? gameUI->TopInputReceiver() : nullptr, inventory.GetActiveSlot(), inventory.GetNextActiveSlot());
		}
		return false;
	}

	bool AnimationStorageLifetimeProbe()
	{
		if (ImUtils::Viewer::ViewerSessionDetail::Manager == nullptr || ImUtils::Viewer::ViewerSessionDetail::Manager->PrimaryLevel == nullptr)
			return false;
		ImUtils::Viewer::CPrimaryEditorContextGuard primary;
		bool BinderVerified = false;
		bool BinderCandidateSeen = false;
		CLevel& level = *ImUtils::Viewer::ViewerSessionDetail::Manager->PrimaryLevel;
		for (u32 index = 0; index < level.Objects.o_count(); ++index)
		{
			CAI_Stalker* stalker = level.Objects.o_get_by_iterator(index)->cast_stalker();
			if (stalker == nullptr || stalker->CObject::cast_actor() != nullptr || !stalker->g_Alive() || stalker->Visual() == nullptr)
				continue;
			IKinematicsAnimated* skeleton = stalker->Visual()->dcast_PKinematicsAnimated();
			if (skeleton == nullptr)
				continue;
			if (!BinderVerified)
			{
				auto* Wrapper = stalker->lua_game_object() != nullptr ? dynamic_cast<CScriptBinderObjectWrapper*>(stalker->lua_game_object()->binded_object()) : nullptr;
				if (Wrapper != nullptr)
				{
					BinderCandidateSeen = true;
					auto& Self = luabind::detail::wrap_access::ref(*Wrapper);
					lua_State* State = Self.state();
					if (State == nullptr || !Self.m_strong_ref.is_valid())
					{
						Msg("! [script-binder] invalid native reference: NPC=%u section='%s' state=%p", stalker->ID(), stalker->cNameSect().c_str(), State);
						return false;
					}
					ai().script_engine().collect_all_garbage();
					const int StackTop = lua_gettop(State);
					Self.get(State);
					const bool Alive = !lua_isnil(State, -1);
					lua_settop(State, StackTop);
					if (!Alive)
					{
						Msg("! [script-binder] Lua self was collected: NPC=%u section='%s'", stalker->ID(), stalker->cNameSect().c_str());
						return false;
					}
					Wrapper->shedule_Update(1);
					BinderVerified = true;
					Msg("* [script-binder] Lua self survives a full collection and executes the normal update callback");
				}
			}
			stalker->animation().reload();
			xr_shared_ptr<const CStalkerAnimationData> data = stalker_animation_data_storage().object(skeleton);
			if (data == nullptr || data->MotionSlots.size() != skeleton->LL_MotionsSlotCount())
			{
				Msg("! [animation-storage] incompatible descriptor: NPC=%u section='%s' data=%p slots=%u expected=%u", stalker->ID(), stalker->cNameSect().c_str(), data.get(),
					data != nullptr ? u32(data->MotionSlots.size()) : 0, skeleton->LL_MotionsSlotCount());
				return false;
			}
			xr_weak_ptr<const CStalkerAnimationData> observer = data;
			stalker_animation_data_storage().clear();
			data.reset();
			if (observer.expired() || (BinderCandidateSeen && !BinderVerified))
			{
				Msg("! [animation-storage] lifetime failed: NPC=%u expired=%d binder-seen=%d binder-verified=%d", stalker->ID(), observer.expired(), BinderCandidateSeen, BinderVerified);
				return false;
			}
			Msg("* [animation-storage] registry clear preserves a live NPC's descriptor and motion-slot signatures");
			return true;
		}
		Msg("! [animation-storage] no live primary NPC with an animated visual was found");
		return false;
	}

	bool PrimaryReady()
	{
		return PrimaryAvailable(false);
	}
}

int ImUtils::Viewer::CViewerSession::RunHudIsolationProbeNow()
{
	if (!IsActive() || SessionActor == nullptr || SessionHudManager == nullptr || !ViewerLifecycleDetail::PrimaryReady())
		return -1;
	CViewerSessionManager& manager = *ViewerSessionDetail::Manager;
	if (!ViewerLifecycleDetail::PreparePrimaryHudItem(Lifecycle.CheckWait, Lifecycle))
		return Lifecycle.CheckWait > 240 ? -1 : 0;
	if (Lifecycle.OriginalDifficulty < 0)
	{
		Lifecycle.OriginalDifficulty = g_SingleGameDifficulty;
		if (EngineExternal()[EEngineExternalUI::DisableHudRenderingOnMaster] && Lifecycle.OriginalDifficulty >= egdVeteran)
			g_SingleGameDifficulty = egdNovice;
	}
	const auto targetPoint = [](const CObject* target)
	{
		Fvector point = target->Position();
		const CAI_Stalker* stalker = const_cast<CObject*>(target)->cast_stalker();
		if (stalker != nullptr && stalker->character_physics_support() != nullptr && stalker->character_physics_support()->movement() != nullptr)
		{
			const Fbox& box = const_cast<CAI_Stalker*>(stalker)->character_physics_support()->movement()->Box();
			if (box.y2 > box.y1)
			{
				Fvector center;
				box.getcenter(center);
				point.add(center);
				return point;
			}
		}
		point.y += 0.75f;
		return point;
	};
	const auto captureActor = [](CActor* actor, SViewerLifecycleTestState::SHudActorState& state)
	{
		if (state.Captured)
			return;
		state.Position = actor->Position();
		state.Yaw = actor->cam_Active()->yaw;
		state.Pitch = actor->cam_Active()->pitch;
		state.Captured = true;
	};
	const auto aimAt = [&targetPoint](CActor* actor, CObject* target)
	{
		if (actor == nullptr || target == nullptr || actor->cam_Active() == nullptr)
			return;
		const Fvector center = targetPoint(target);
		Fvector origin = actor->Position();
		origin.y += actor->CameraHeight();
		const Fvector direction = center - origin;
		const float horizontal = sqrtf(direction.x * direction.x + direction.z * direction.z);
		CCameraBase* camera = actor->cam_Active();
		camera->StopLookingAtPoint();
		camera->Set(atan2(direction.x, direction.z), -atan2(direction.y, horizontal), 0.f);
		camera->prev_yaw = camera->yaw;
		camera->prev_pitch = camera->pitch;
	};
	const auto placeActor = [&aimAt, &captureActor](CActor* actor, CObject* target, SViewerLifecycleTestState::SHudActorState& state)
	{
		captureActor(actor, state);
		const Fvector offsets[] = { { 0.f, 0.f, 2.f }, { 0.f, 0.f, -2.f }, { 2.f, 0.f, 0.f }, { -2.f, 0.f, 0.f } };
		for (const Fvector& offset : offsets)
		{
			Fvector position = target->Position();
			position.add(offset);
			actor->SetActorPosition(position);
			aimAt(actor, target);
			Fvector origin = actor->Position();
			origin.y += actor->CameraHeight();
			Fvector direction = target->Position() - origin;
			const CAI_Stalker* stalker = target->cast_stalker();
			if (stalker != nullptr && stalker->character_physics_support() != nullptr && stalker->character_physics_support()->movement() != nullptr)
			{
				Fvector center;
				const_cast<CAI_Stalker*>(stalker)->character_physics_support()->movement()->Box().getcenter(center);
				direction.add(center);
			}
			const float distance = direction.magnitude();
			if (distance < EPS_S)
				continue;
			collide::rq_result result;
			if (!actor->OwningLevel().ObjectSpace.RayPick(origin, direction.normalize(), distance, collide::rqtBoth, result, actor))
				continue;
			if ((!result.IsStatic() && result.GetDynamic() == target) || (result.IsStatic() && result.range >= distance - 0.05f))
				return true;
		}
		return false;
	};
	const auto holdTarget = [](CAI_Stalker* stalker, SViewerLifecycleTestState::SHudMovementState& state)
	{
		if (stalker == nullptr)
			return;
		if (!state.Captured)
		{
			state.PathType = stalker->movement().path_type();
			state.MovementType = stalker->movement().movement_type();
			state.Enabled = stalker->movement().enabled();
			state.Captured = true;
		}
		stalker->movement().enable_movement(false);
		stalker->movement().set_movement_type(MonsterSpace::eMovementTypeStand);
		stalker->movement().set_path_type(MovementManager::ePathTypeNoPath);
	};
	if (Lifecycle.CheckWait == 1)
	{
		CAI_Stalker* npc = nullptr;
		float nearest = flt_max;
		for (u32 index = 0; index < manager.PrimaryLevel->Objects.o_count(); ++index)
		{
			CAI_Stalker* candidate = manager.PrimaryLevel->Objects.o_get_by_iterator(index)->cast_stalker();
			if (candidate == nullptr || candidate->CObject::cast_actor() != nullptr || !candidate->g_Alive() || candidate->ID() == manager.PrimaryActor->ID() || !pSettings->section_exist(candidate->cNameSect()))
				continue;
			const float distance = candidate->Position().distance_to_sqr(manager.PrimaryActor->Position());
			if (distance < nearest)
			{
				npc = candidate;
				nearest = distance;
			}
		}
		if (npc != nullptr)
		{
			PrimaryNpcId = npc->ID();
			xr_strcpy(Lifecycle.HudNpcSection, npc->cNameSect().c_str());
		}
		else
		{
			CPrimaryEditorContextGuard primary;
			PrimaryTestNow("hud_spawn");
		}
		if (Lifecycle.HudNpcSection[0] == 0)
			return -1;
		if (!SpawnSectionNow(Lifecycle.HudNpcSection) || ViewerState.LastSpawnedId < 0)
			return -1;
		CObject* primaryObject = manager.PrimaryLevel->Objects.net_Find(PrimaryNpcId);
		if (primaryObject == nullptr)
			return 0;
		{
			CPrimaryEditorContextGuard primary;
			holdTarget(primaryObject->cast_stalker(), Lifecycle.HudPrimaryMovement);
			aimAt(manager.PrimaryActor, primaryObject);
		}
		CObject* object = SessionLevel->Objects.net_Find(ALife::_OBJECT_ID(ViewerState.LastSpawnedId));
		if (object == nullptr)
			return 0;
		holdTarget(object->cast_stalker(), Lifecycle.HudViewerMovement);
		Fvector position = object->Position();
		position.z += 2.f;
		SessionActor->SetActorPosition(position);
		aimAt(SessionActor, object);
		return 0;
	}
	if (PrimaryNpcId == ALife::INVALID_OBJECT_ID)
	{
		for (u32 index = 0; index < manager.PrimaryLevel->Objects.o_count(); ++index)
		{
			CAI_Stalker* candidate = manager.PrimaryLevel->Objects.o_get_by_iterator(index)->cast_stalker();
			if (candidate == nullptr || candidate->CObject::cast_actor() != nullptr || !candidate->g_Alive() || candidate->cNameSect() != Lifecycle.HudNpcSection ||
				candidate->Position().distance_to_sqr(manager.PrimaryActor->Position()) > 25.f || manager.PrimaryLevel->Objects.net_Find(candidate->ID()) != candidate)
				continue;
			PrimaryNpcId = candidate->ID();
			break;
		}
		if (PrimaryNpcId == ALife::INVALID_OBJECT_ID)
		{
			if (Lifecycle.CheckWait % 30 == 0)
				Msg("* [hud-isolation] waiting for the primary client NPC through the stock spawn path");
			return Lifecycle.CheckWait > 240 ? -1 : 0;
		}
		if (!SpawnSectionNow(Lifecycle.HudNpcSection) || ViewerState.LastSpawnedId < 0)
			return -1;
	}
	if (Lifecycle.CheckWait < 30)
		return 0;
	CObject* primaryObject = manager.PrimaryLevel->Objects.net_Find(PrimaryNpcId);
	CObject* viewerObject = SessionLevel->Objects.net_Find(ALife::_OBJECT_ID(ViewerState.LastSpawnedId));
	if (primaryObject == nullptr || viewerObject == nullptr)
	{
		CPrimaryEditorContextGuard primary;
		const IClient* client = manager.PrimaryLevel->Server != nullptr ? manager.PrimaryLevel->Server->ID_to_client(ClientID(1)) : nullptr;
		Msg("! [hud-isolation] client spawn unresolved: id=%u objects=%u viewer-id=%d client=%u local-sv=%u direct=%d client1=%p local=%d pending=%u postponed=%u visuals=%u",
			u32(PrimaryNpcId), manager.PrimaryLevel->Objects.o_count(), ViewerState.LastSpawnedId, manager.PrimaryLevel->GetClientID().value(),
			manager.PrimaryLevel->game != nullptr ? manager.PrimaryLevel->game->local_svdpnid.value() : 0, manager.PrimaryLevel->UseDirectConnection(), client,
			client != nullptr && client->flags.bLocal, manager.PrimaryLevel->PendingSpawnID, u32(manager.PrimaryLevel->m_postponedPackets.size()), u32(manager.PrimaryLevel->m_PendingSpawnVisuals.size()));
		for (u32 index = 0; index < manager.PrimaryLevel->Objects.o_count(); ++index)
		{
			CObject* candidate = manager.PrimaryLevel->Objects.o_get_by_iterator(index);
			if (0 != _stricmp(candidate->cNameSect().c_str(), Lifecycle.HudNpcSection))
				continue;
			Msg("! [hud-isolation] candidate level=%p object=%p class-stalker=%p id=%u registered=%p distance=%.3f", manager.PrimaryLevel, candidate, candidate->cast_stalker(), candidate->ID(),
				manager.PrimaryLevel->Objects.net_Find(candidate->ID()), candidate->Position().distance_to(manager.PrimaryActor->Position()));
		}
		return -1;
	}
	{
		CPrimaryEditorContextGuard primary;
		const SLevelServices& services = manager.PrimaryLevel->Services;
		if (g_pGameLevel != manager.PrimaryLevel || g_actor != manager.PrimaryActor || g_ai_space != services.AI || GetCurrentPhysicsWorld() != services.Physics ||
			g_SpatialSpace != services.Spatial || g_SpatialSpacePhysic != services.SpatialPhysic || g_pGamePersistent->pEnvironment != services.Environment ||
			g_hud != manager.PrimaryHud || g_pGameCustom != manager.PrimaryGameUI)
		{
			Msg("! [primary-context] level=%p/%p actor=%p/%p ai=%p/%p physics=%p/%p spatial=%p/%p environment=%p/%p hud=%p/%p ui=%p/%p",
				g_pGameLevel, manager.PrimaryLevel, g_actor, manager.PrimaryActor, g_ai_space, services.AI, GetCurrentPhysicsWorld(), services.Physics,
				g_SpatialSpace, services.Spatial, g_pGamePersistent->pEnvironment, services.Environment, g_hud, manager.PrimaryHud, g_pGameCustom, manager.PrimaryGameUI);
			return -1;
		}
		holdTarget(primaryObject->cast_stalker(), Lifecycle.HudPrimaryMovement);
		placeActor(manager.PrimaryActor, primaryObject, Lifecycle.HudPrimaryActor);
	}
	holdTarget(viewerObject->cast_stalker(), Lifecycle.HudViewerMovement);
	placeActor(SessionActor, viewerObject, Lifecycle.HudViewerActor);
	if (Lifecycle.CheckWait == 30 || Lifecycle.CheckWait % 60 == 0)
	{
		const Fvector primaryCamera = manager.PrimaryActor->cam_Active()->Position();
		Fvector center;
		primaryObject->Center(center);
		const Fvector primaryTargetDirection = center - primaryCamera;
		Msg("* [hud-isolation] primary-object id=%u visible=%d remote=%d enabled=%d center=[%.3f %.3f %.3f] camera=[%.3f %.3f %.3f] target-direction=[%.3f %.3f %.3f]",
			u32(PrimaryNpcId), primaryObject->getVisible(), primaryObject->Remote(), primaryObject->getEnabled(), VPUSH(center), VPUSH(primaryCamera), VPUSH(primaryTargetDirection));
	}

	auto& primaryHud = *static_cast<CHUDManager*>(manager.PrimaryHud);
	collide::rq_result& primaryQuery = primaryHud.GetCurrentRayQuery();
	const CObject* primaryTarget = primaryQuery.valid() && !primaryQuery.IsStatic() ? primaryQuery.GetDynamic() : nullptr;
	collide::rq_result& viewerQuery = SessionHudManager->GetCurrentRayQuery();
	const CObject* viewerTarget = viewerQuery.valid() && !viewerQuery.IsStatic() ? viewerQuery.GetDynamic() : nullptr;
	const bool primaryValid = primaryTarget != nullptr && primaryTarget->ID() == PrimaryNpcId && manager.PrimaryLevel->Objects.net_Find(primaryTarget->ID()) == primaryTarget;
	const bool viewerValid = viewerTarget != nullptr && viewerTarget->ID() == ALife::_OBJECT_ID(ViewerState.LastSpawnedId) && SessionLevel->Objects.net_Find(viewerTarget->ID()) == viewerTarget;
	if (!primaryValid || !viewerValid)
	{
		if (Lifecycle.CheckWait % 60 == 0)
			Msg("! [hud-isolation] waiting primary=%p/%u viewer=%p/%d", primaryTarget, primaryTarget != nullptr ? u32(primaryTarget->ID()) : 0, viewerTarget, ViewerState.LastSpawnedId);
		return Lifecycle.CheckWait > 240 ? -1 : 0;
	}
	const u32 pendingFonts = UI().Font().PendingStringCountForTest();
	Msg("* [hud-isolation] target-state primary-visible=%d viewer-visible=%d primary-owner=%p viewer-owner=%p primary-inventory=%p viewer-inventory=%p flags=%08X",
		primaryTarget->getVisible(), viewerTarget->getVisible(), const_cast<CObject*>(primaryTarget)->cast_entity_alive(), const_cast<CObject*>(viewerTarget)->cast_entity_alive(), const_cast<CObject*>(primaryTarget)->cast_inventory_owner(), const_cast<CObject*>(viewerTarget)->cast_inventory_owner(), psHUD_Flags.flags);
	if (SessionPlayerHud == manager.PrimaryPlayerHud || g_player_hud != SessionPlayerHud || SessionHudManager == manager.PrimaryHud ||
		SessionGameUI == manager.PrimaryGameUI || !Lifecycle.FontIsolationVerified || primaryHud.TestTextTarget() != PrimaryNpcId || SessionHudManager->TestTextTarget() != ALife::_OBJECT_ID(ViewerState.LastSpawnedId))
	{
		Msg("! [hud-isolation] wrong owner primary-player-hud=%p viewer-player-hud=%p active-player-hud=%p primary-hud=%p viewer-hud=%p primary-ui=%p viewer-ui=%p pending-fonts=%u primary-text=%u viewer-text=%u",
			manager.PrimaryPlayerHud, SessionPlayerHud, g_player_hud, manager.PrimaryHud, SessionHudManager, manager.PrimaryGameUI, SessionGameUI, pendingFonts, primaryHud.TestTextTarget(), SessionHudManager->TestTextTarget());
		for (const auto& [name, font] : UI().Font().Fonts)
		{
			if (font->PendingStringCountForTest() != 0)
				Msg("! [hud-isolation] pending font '%s' count=%u", name.c_str(), font->PendingStringCountForTest());
		}
		return -1;
	}
	Msg("* [hud-isolation] PASS primary-target=%u viewer-target=%u independent cameras, ray queries, player HUDs and font flush", u32(PrimaryNpcId), ViewerState.LastSpawnedId);
	return 1;
}

void ImUtils::Viewer::CViewerSession::RestoreHudProbeState()
{
	ViewerLifecycleDetail::RestorePrimaryWeaponExit(Lifecycle);
	RestorePrimaryLifetimeSwitch();
	if (Lifecycle.OriginalDifficulty >= 0)
		g_SingleGameDifficulty = static_cast<ESingleGameDifficulty>(Lifecycle.OriginalDifficulty);
	const auto restore = [](CObject* object, SViewerLifecycleTestState::SHudMovementState& state)
	{
		if (state.Captured && object != nullptr && object->cast_stalker() != nullptr)
		{
			CAI_Stalker& stalker = *object->cast_stalker();
			stalker.movement().set_path_type(static_cast<MovementManager::EPathType>(state.PathType));
			stalker.movement().set_movement_type(static_cast<MonsterSpace::EMovementType>(state.MovementType));
			stalker.movement().enable_movement(state.Enabled);
			stalker.movement().update(0);
		}
		state = {};
	};
	const auto restoreActor = [](CActor* actor, SViewerLifecycleTestState::SHudActorState& state)
	{
		if (state.Captured && actor != nullptr && actor->cam_Active() != nullptr)
		{
			actor->SetActorPosition(state.Position);
			actor->cam_Active()->Set(state.Yaw, state.Pitch, 0.f);
			actor->cam_Active()->prev_yaw = state.Yaw;
			actor->cam_Active()->prev_pitch = state.Pitch;
		}
		state = {};
	};
	if (ViewerSessionDetail::Manager != nullptr && ViewerSessionDetail::Manager->PrimaryLevel != nullptr)
	{
		CPrimaryEditorContextGuard primary;
		restore(ViewerSessionDetail::Manager->PrimaryLevel->Objects.net_Find(PrimaryNpcId), Lifecycle.HudPrimaryMovement);
		restoreActor(ViewerSessionDetail::Manager->PrimaryActor, Lifecycle.HudPrimaryActor);
	}
	if (SessionLevel != nullptr)
	{
		CLevelSlotGuard guard(this, SessionLevel, ViewerState.Primary);
		restore(SessionLevel->Objects.net_Find(ALife::_OBJECT_ID(ViewerState.LastSpawnedId)), Lifecycle.HudViewerMovement);
		restoreActor(SessionActor, Lifecycle.HudViewerActor);
	}
	Lifecycle.OriginalDifficulty = -1;
}

void ImUtils::Viewer::CViewerSession::StartLifecycleTest(const char* args)
{
	string64 mode = {};
	string64 saveName = {};
	string64 editor = {};
	if (SimulationStress.Active || Lifecycle.Active || PatrolSoak.Active || args == nullptr || sscanf(args, "%63s %63s %63s", mode, saveName, editor) < 2 ||
		(0 != _stricmp(mode, "viewer_first") && 0 != _stricmp(mode, "in_game") && 0 != _stricmp(mode, "menu_only") && 0 != _stricmp(mode, "primary_only") && 0 != _stricmp(mode, "transition_only")))
	{
		Msg("! viewer_lifecycle_test <viewer_first|in_game|menu_only|primary_only|transition_only> <save_name> [sandbox|ogf|material|particle|ai]");
		return;
	}
	if (!CSavedGameWrapper::saved_game_exist(saveName) || !CSavedGameWrapper::valid_saved_game(saveName))
	{
		Msg("! [lifecycle] save '%s' is absent or invalid", saveName);
		return;
	}

	Autotest::DeferCompletion();
	Lifecycle = {};
	Lifecycle.MenuWasActive = g_pGamePersistent->m_pMainMenu != nullptr && g_pGamePersistent->m_pMainMenu->IsActive();
	Lifecycle.Active = true;
	Lifecycle.MenuOnly = 0 == _stricmp(mode, "menu_only");
	Lifecycle.TransitionOnly = 0 == _stricmp(mode, "transition_only");
	Lifecycle.PrimaryOnly = Lifecycle.TransitionOnly || 0 == _stricmp(mode, "primary_only");
	Lifecycle.ViewerFirst = Lifecycle.MenuOnly || 0 == _stricmp(mode, "viewer_first");
	Lifecycle.PrimaryLoadCount = Lifecycle.TransitionOnly ? 2 : 0;
	Lifecycle.TransitionReload = Lifecycle.TransitionOnly;
	Lifecycle.SingleEditor = editor[0] != 0;
	xr_strcpy(Lifecycle.SaveName, saveName);
	if (Lifecycle.SingleEditor)
	{
		int index = 0;
		while (index < int(std::size(ViewerLifecycleDetail::EditorNames)) && 0 != _stricmp(editor, ViewerLifecycleDetail::EditorNames[index]))
			++index;
		if (index == int(std::size(ViewerLifecycleDetail::EditorNames)))
		{
			Lifecycle = {};
			Msg("! [lifecycle] unknown editor '%s'", editor);
			return;
		}
		Lifecycle.EditorIndex = index;
	}
	Lifecycle.ExpectedEditor = ViewerLifecycleDetail::EditorKinds[Lifecycle.EditorIndex];
	if (Lifecycle.ViewerFirst)
	{
		string128 command;
		xr_sprintf(command, "viewer_editor %s on", ViewerLifecycleDetail::EditorNames[Lifecycle.EditorIndex]);
		Console->Execute(command);
		Lifecycle.EditorStarted = true;
	}
	else
	{
		SetLifecycleStage(SViewerLifecycleTestState::EStage::StartPrimary);
	}
	Msg("* [lifecycle] start mode=%s save=%s editor=%s", mode, saveName, Lifecycle.SingleEditor ? editor : "all");
}

void ImUtils::Viewer::CViewerSession::SetLifecycleStage(SViewerLifecycleTestState::EStage stage)
{
	ViewerLifecycleDetail::RestorePrimaryWeaponExit(Lifecycle);
	Lifecycle.Stage = stage;
	Lifecycle.Ticks = 0;
	Lifecycle.CheckIndex = 0;
	Lifecycle.CheckWait = 0;
	Lifecycle.OMFNoModelWait = 0;
	Lifecycle.Ui.Active = false;
	Lifecycle.WaitObserved = false;
	Lifecycle.PrimaryLifetimeWait = 0;
	Lifecycle.PrimaryLifetimeRequested = false;
	Lifecycle.PrimaryRegressionSpawned = false;
	Lifecycle.StageStartMs = Device.TimerAsync_MMT();
	Msg("* [lifecycle] stage %s", ViewerLifecycleDetail::StageNames[u32(stage)]);
}

void ImUtils::Viewer::CViewerSession::FinishLifecycleTest(bool passed, const char* reason)
{
	ViewerLifecycleDetail::CloseToolWindows();
	RestorePrimaryNavigationRegression();
	RestoreHudProbeState();
	if (Lifecycle.PrimaryInspectorHud != nullptr)
	{
		if (ViewerSessionDetail::Manager != nullptr && ViewerSessionDetail::Manager->PrimaryHud == Lifecycle.PrimaryInspectorHud)
		{
			CHUDManager& primaryHud = *static_cast<CHUDManager*>(Lifecycle.PrimaryInspectorHud);
			primaryHud.world_prims.m_flags = Lifecycle.PrimaryInspectorSceneFlags;
			primaryHud.world_prims.m_zone_flags = Lifecycle.PrimaryInspectorZoneFlags;
		}
		Engine.External.EditorStates[static_cast<u8>(EditorUI::LevelInspector)] = Lifecycle.PrimaryInspectorWindowOpen;
		Lifecycle.PrimaryInspectorHud = nullptr;
	}
	if (Lifecycle.OriginalWeatherCycle[0] != 0 && IsActive())
		SetWeatherCycleNow(Lifecycle.OriginalWeatherCycle);
	Msg("* [lifecycle] %s: editor=%s, %s", passed ? "PASS" : "FAIL", ViewerLifecycleDetail::EditorName(Lifecycle.ExpectedEditor), reason);
	Lifecycle.Active = false;
	Lifecycle.Ui.Active = false;
	if (Lifecycle.RestoreCapture)
	{
		GImGUIManager->SetCaptureInputs(false);
		Lifecycle.RestoreCapture = false;
	}
	Engine.External.EditorStates[static_cast<u8>(EditorUI::Tools_OMFEditor)] = false;
	if (!Lifecycle.PrimaryOnly)
		Console->Execute("sandbox_stop");
	Console->Execute("keypress_on_start 1");
	if (ViewerLifecycleDetail::PrimaryReady() || !Lifecycle.MenuWasActive)
		Console->Execute("main_menu off");
	else
		Lifecycle.RestoreMenu = true;
	if (AutorunDone)
	{
		if (Autotest::Active())
			Autotest::Complete(passed);
		else
			Console->Execute("quit");
	}
}

void ImUtils::Viewer::CViewerSession::TickLifecycleTest()
{
	if (!Lifecycle.Active)
		return;
	if (Lifecycle.AssetTest.Stage != EViewerAssetTestStage::Inactive)
	{
		TickAssetTest();
		return;
	}
	const u32 elapsedMs = Device.TimerAsync_MMT() - Lifecycle.StageStartMs;
	const bool loadingStage = Lifecycle.Stage == SViewerLifecycleTestState::EStage::WaitSave || Lifecycle.Stage == SViewerLifecycleTestState::EStage::ChangeLevel;
	if (++Lifecycle.Ticks > 18000 || elapsedMs > (loadingStage ? 900000u : 180000u))
	{
		Msg("! [lifecycle] stage %s wall-clock timeout after %u ms", ViewerLifecycleDetail::StageNames[u32(Lifecycle.Stage)], elapsedMs);
		FinishLifecycleTest(false, "stage wall-clock timeout");
		return;
	}

	switch (Lifecycle.Stage)
	{
	case SViewerLifecycleTestState::EStage::WaitViewer:
	{
		if (WindowState.ShowScenePicker && !Lifecycle.Ui.Active)
		{
			UiProbeStart("Open selected scene", "Saved scenes");
			return;
		}
		if (!IsActive() || ActivePreset().EditorKind != Lifecycle.ExpectedEditor)
			return;
		Msg("* [lifecycle] editor '%s' remains active", ViewerLifecycleDetail::EditorName(Lifecycle.ExpectedEditor));
		SetLifecycleStage(SViewerLifecycleTestState::EStage::EditorChecks);
		break;
	}
	case SViewerLifecycleTestState::EStage::StartPrimary:
	{
		if (Lifecycle.TransitionOnly && !Lifecycle.StartCommandSent)
		{
			Lifecycle.StartCommandSent = true;
			string128 command;
			xr_sprintf(command, "start server(%s/single/alife/load)", Lifecycle.SaveName);
			Console->Execute(command);
			SetLifecycleStage(SViewerLifecycleTestState::EStage::WaitSave);
			return;
		}
		if (ViewerLifecycleDetail::PrimaryCanContinue())
		{
			SetLifecycleStage(SViewerLifecycleTestState::EStage::SkipIntro);
			return;
		}
		if (!Lifecycle.StartCommandSent)
		{
			Lifecycle.StartCommandSent = true;
			Console->Execute("start server(all/single/alife/new)");
		}
		return;
	}
	case SViewerLifecycleTestState::EStage::SkipIntro:
	{
		if (!ViewerLifecycleDetail::PrimaryCanContinue())
			return;
		if (!ViewerLifecycleDetail::PrimaryReady())
		{
			Console->Execute("viewer_primary_continue");
			return;
		}
		if (g_pGameLevel->Flow.ActiveInput != nullptr)
		{
			Console->Execute("viewer_primary_continue");
			return;
		}
		if (Lifecycle.PrimaryOnly)
			SetLifecycleStage(SViewerLifecycleTestState::EStage::SaveLoad);
		else if (Lifecycle.OtherEditorsPending)
			SetLifecycleStage(SViewerLifecycleTestState::EStage::EditorChecks);
		else
			SetLifecycleStage(Lifecycle.EditorStarted ? SViewerLifecycleTestState::EStage::SaveLoad : SViewerLifecycleTestState::EStage::NextEditor);
		break;
	}
	case SViewerLifecycleTestState::EStage::EditorChecks:
		TickEditorChecks();
		break;
	case SViewerLifecycleTestState::EStage::SaveLoad:
	{
		string128 command;
		xr_sprintf(command, "load %s", Lifecycle.SaveName);
		Console->Execute(command);
		SetLifecycleStage(SViewerLifecycleTestState::EStage::WaitSave);
		break;
	}
	case SViewerLifecycleTestState::EStage::WaitSave:
	{
		if (!ViewerLifecycleDetail::PrimaryReady())
		{
			Lifecycle.WaitObserved = true;
			if (ViewerLifecycleDetail::PrimaryCanContinue())
				Console->Execute("viewer_primary_continue");
			return;
		}
		if (!Lifecycle.WaitObserved)
			return;
		if (!VerifyMapAndTaskStorageNow())
		{
			FinishLifecycleTest(false, "primary map/task registry contains an incomplete entry after save loading");
			return;
		}
		if (static_cast<CLevel*>(g_pGameLevel)->IsWorldTeardown())
		{
			FinishLifecycleTest(false, "world teardown remained set after save loading");
			return;
		}
		if (Lifecycle.PrimaryOnly)
		{
			const int navigation = TickPrimaryNavigationRegression();
			if (navigation == 0)
				return;
			if (navigation < 0)
			{
				FinishLifecycleTest(false, "ordinary primary AI navigation or manager ownership failed after save loading");
				return;
			}
			const int lifetime = PreparePrimaryLifetimeProbe();
			if (lifetime == 0)
				return;
			if (lifetime < 0 || !ViewerLifecycleDetail::AnimationStorageLifetimeProbe())
			{
				FinishLifecycleTest(false, "primary Lua/animation storage failed after save loading");
				return;
			}
			++Lifecycle.PrimaryLoadCount;
			if (Lifecycle.PrimaryLoadCount < 2)
			{
				SetLifecycleStage(SViewerLifecycleTestState::EStage::SaveLoad);
				break;
			}
		}
		if (!Lifecycle.PrimaryOnly && (!IsActive() || ActivePreset().EditorKind != Lifecycle.ExpectedEditor ||
			(ActivePreset().EditorKind == EViewerEditorKind::LevelSandbox && !ViewerState.HasActor)))
		{
			FinishLifecycleTest(false, "viewer session or actor was lost during save loading");
			return;
		}
		Msg("* [lifecycle] save loaded, primary level=%s, viewer=%s", g_pGameLevel->name().c_str(), Lifecycle.PrimaryOnly ? "none" : ViewerLifecycleDetail::EditorName(Lifecycle.ExpectedEditor));
		if (Lifecycle.PrimaryOnly && !EngineExternal().CallOfPripyatMode())
			SetLifecycleStage(SViewerLifecycleTestState::EStage::NextEditor);
		else if (!EngineExternal().CallOfPripyatMode())
		{
			Msg("* [lifecycle] platform '%s': resource, viewer and top-bar checks use the active game's content; CoP quests and level transitions are not applicable", EngineExternal().GetCurrentPlatformFullName());
			SetLifecycleStage(SViewerLifecycleTestState::EStage::NextEditor);
		}
		else if (Lifecycle.TransitionReload)
		{
			Lifecycle.TransitionReload = false;
			xr_strcpy(Lifecycle.ExpectedLevel, "pripyat");
			Console->Execute("jump_to_level pripyat");
			SetLifecycleStage(SViewerLifecycleTestState::EStage::ChangeLevel);
		}
		else if (Lifecycle.GameplayCompleted)
		{
			xr_strcpy(Lifecycle.ExpectedLevel, "jupiter");
			Console->Execute("jump_to_level jupiter");
			SetLifecycleStage(SViewerLifecycleTestState::EStage::ChangeLevel);
		}
		else
		{
			SetLifecycleStage(SViewerLifecycleTestState::EStage::PrimaryGameplay);
		}
		break;
	}
	case SViewerLifecycleTestState::EStage::PrimaryGameplay:
		TickPrimaryGameplayChecks();
		break;
	case SViewerLifecycleTestState::EStage::ChangeLevel:
	{
		if (Lifecycle.Ticks % 120 == 0)
		{
			const CLevel* primary = ViewerSessionDetail::Manager != nullptr ? ViewerSessionDetail::Manager->PrimaryLevel : nullptr;
			const CActor* actor = ViewerSessionDetail::Manager != nullptr ? ViewerSessionDetail::Manager->PrimaryActor : g_actor;
			Msg("* [lifecycle] transition wait ready=%d can=%d observed=%d level=%s expected=%s primary=%p ready=%d actor=%p/%p alive=%d loading=%d menu=%d input=%p",
				ViewerLifecycleDetail::PrimaryReady(), ViewerLifecycleDetail::PrimaryCanContinue(), Lifecycle.WaitObserved, g_pGameLevel != nullptr ? g_pGameLevel->name().c_str() : "<none>",
				Lifecycle.ExpectedLevel, primary, primary != nullptr ? int(primary->bReady) : -1, g_actor, actor, actor != nullptr ? int(actor->g_Alive()) : -1,
				load_screen_renderer.IsActive(), g_pGamePersistent->m_pMainMenu != nullptr && g_pGamePersistent->m_pMainMenu->IsActive(), g_pGameLevel != nullptr ? g_pGameLevel->Flow.ActiveInput : nullptr);
		}
		if (!ViewerLifecycleDetail::PrimaryReady())
		{
			Lifecycle.WaitObserved = true;
			if (ViewerLifecycleDetail::PrimaryCanContinue())
				Console->Execute("viewer_primary_continue");
			return;
		}
		if (!Lifecycle.WaitObserved || 0 != _stricmp(g_pGameLevel->name().c_str(), Lifecycle.ExpectedLevel))
			return;
		if (!Lifecycle.PrimaryOnly && (!IsActive() || ActivePreset().EditorKind != Lifecycle.ExpectedEditor ||
			(ActivePreset().EditorKind == EViewerEditorKind::LevelSandbox && !ViewerState.HasActor)))
		{
			FinishLifecycleTest(false, "viewer session or actor was lost during level transition");
			return;
		}
		if (Lifecycle.PrimaryOnly)
		{
			if (static_cast<CLevel*>(g_pGameLevel)->IsWorldTeardown())
			{
				FinishLifecycleTest(false, "world teardown remained set after the primary level transition");
				return;
			}
			const int navigation = TickPrimaryNavigationRegression();
			if (navigation == 0)
				return;
			if (navigation < 0)
			{
				FinishLifecycleTest(false, "ordinary primary AI navigation or manager ownership failed after the level transition");
				return;
			}
			const int lifetime = PreparePrimaryLifetimeProbe();
			if (lifetime == 0)
				return;
			if (lifetime < 0 || !ViewerLifecycleDetail::AnimationStorageLifetimeProbe())
			{
				FinishLifecycleTest(false, "primary Lua/animation storage failed after the level transition");
				return;
			}
		}
		Msg("* [lifecycle] primary level changed to %s, viewer=%s", Lifecycle.ExpectedLevel, Lifecycle.PrimaryOnly ? "none" : "active");
		if (0 == _stricmp(Lifecycle.ExpectedLevel, "jupiter"))
		{
			Console->Execute("save viewer_transition_jupiter");
			SetLifecycleStage(SViewerLifecycleTestState::EStage::SaveTransition);
			return;
		}
		SetLifecycleStage(SViewerLifecycleTestState::EStage::NextEditor);
		break;
	}
	case SViewerLifecycleTestState::EStage::SaveTransition:
		if (Lifecycle.Ticks > 60 && CSavedGameWrapper::saved_game_exist("viewer_transition_jupiter") && CSavedGameWrapper::valid_saved_game("viewer_transition_jupiter"))
		{
			Lifecycle.TransitionReload = true;
			Console->Execute("load viewer_transition_jupiter");
			SetLifecycleStage(SViewerLifecycleTestState::EStage::WaitSave);
		}
		break;
	case SViewerLifecycleTestState::EStage::ToolWindows:
		TickToolWindowChecks();
		break;
	case SViewerLifecycleTestState::EStage::NextEditor:
	{
		if (Lifecycle.PrimaryOnly)
		{
			FinishLifecycleTest(true, Lifecycle.TransitionOnly ? "controlled Jupiter load, primary AI/managers and Pripyat transition passed without a Viewer" :
				EngineExternal().CallOfPripyatMode() ? "ordinary new game, repeated save/load, AI/managers, dialogue/task/tutorial/anomaly and level transitions passed without a Viewer" :
				"ordinary new game, repeated save/load, AI/managers, Lua and animation lifetime passed without a Viewer");
			return;
		}
		if (Lifecycle.EditorStarted && !Lifecycle.ToolWindowsDone)
		{
			Lifecycle.ToolWindowsDone = true;
			SetLifecycleStage(SViewerLifecycleTestState::EStage::ToolWindows);
			return;
		}
		if (Lifecycle.EditorStarted && (Lifecycle.SingleEditor || Lifecycle.EditorIndex >= int(std::size(ViewerLifecycleDetail::EditorNames))))
		{
			FinishLifecycleTest(true, Lifecycle.MenuOnly ? "editor and tool UI from the main menu passed" :
				EngineExternal().CallOfPripyatMode() ? "editor and tool UI, save/load, Jupiter save/reload and Pripyat transition passed" : "editor and tool UI plus platform save/load passed");
			return;
		}
		if (Lifecycle.ViewerFirst && !Lifecycle.SingleEditor && Lifecycle.EditorIndex == 0)
		{
			++Lifecycle.EditorIndex;
		}
		Lifecycle.ExpectedEditor = ViewerLifecycleDetail::EditorKinds[Lifecycle.EditorIndex];
		Msg("* [lifecycle] next editor=%s index=%d", ViewerLifecycleDetail::EditorNames[Lifecycle.EditorIndex], Lifecycle.EditorIndex);
		string128 command;
		xr_sprintf(command, "viewer_editor %s on", ViewerLifecycleDetail::EditorNames[Lifecycle.EditorIndex++]);
		Console->Execute(command);
		Lifecycle.EditorStarted = true;
		Lifecycle.ActorRequested = false;
		Lifecycle.ToolWindowsDone = false;
		SetLifecycleStage(SViewerLifecycleTestState::EStage::WaitViewer);
		break;
	}
	}
}
#endif
