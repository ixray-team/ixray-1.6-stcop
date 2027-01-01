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
#include "../../alife_time_manager.h"
#include "../../ai/stalker/ai_stalker.h"
#include "../../stalker_movement_manager_smart_cover.h"
#include "../../ai/monsters/basemonster/base_monster.h"
#include "../../ai/monsters/control_manager.h"
#include "../../ai/monsters/control_path_builder.h"
#include "../../ai/monsters/snork/snork.h"
#include "../../script_entity.h"
#include "../../memory_manager.h"
#include "../../enemy_manager.h"
#include "../../script_entity_action.h"
#include "../../script_movement_action.h"
#include "../../patrol_path_manager.h"
#include "../../patrol_path_storage.h"
#include "../../patrol_path.h"
#include "../../game_sv_base.h"
#include "../../saved_game_wrapper.h"
#include "../../../xrScripts/script_engine.h"
#include "../../../xrScripts/exports/script_ini_file.h"
#include "../../../xrServerEntities/xrServer_Objects_ALife_Monsters.h"
#include "../../script_game_object.h"
#include "../../smart_cover_object.h"
#include "../../smart_cover.h"
#include "../../../xrCore/xr_ini.h"
#include "../../../xrEngine/Autotest.h"
#include <luabind/error.hpp>
#include <filesystem>

namespace ViewerSimulationStressDetail
{
	void SetScriptedJobOfflinePermission(const ImUtils::Viewer::SViewerSimulationStressState& state, bool value)
	{
		if (ai().get_alife() == nullptr)
			return;
		ai().get_alife()->set_switch_offline(state.JobNpcId, value);
		if (state.JobGroupCaptured)
			ai().get_alife()->set_switch_offline(state.JobGroupId, value);
	}

	void LogScriptedJobState(const ImUtils::Viewer::SViewerSimulationStressState& state, const char* phase)
	{
		if (g_pGameLevel == nullptr || g_ai_space == nullptr || ai().get_alife() == nullptr)
			return;
		CSE_ALifeDynamicObject* serverObject = ai().alife().objects().object(state.JobNpcId, true);
		if (serverObject == nullptr)
		{
			Msg("! [simulation-stress] job state '%s': NPC %u has no server object", phase, state.JobNpcId);
			return;
		}
		const CSE_ALifeMonsterAbstract* monster = serverObject->cast_monster_abstract();
		CSE_ALifeDynamicObject* group = monster != nullptr && monster->m_group_id != ALife::INVALID_OBJECT_ID ? ai().alife().objects().object(monster->m_group_id, true) : nullptr;
		const CSE_ALifeOnlineOfflineGroup* onlineGroup = group != nullptr ? group->cast_online_offline_group() : nullptr;
		CObject* client = Level().Objects.net_Find(state.JobNpcId);
		const Fvector& position = client != nullptr ? client->Position() : serverObject->o_Position;
		const char* section = "<unavailable>";
		const char* scheme = "<unavailable>";
		const char* gulag = "<unavailable>";
		try
		{
			if (ai().get_script_engine() != nullptr)
			{
				const luabind::object globals = luabind::get_globals(ai().script_engine().lua());
				const luabind::object database = globals["db"];
				const luabind::object allStorage = database["storage"];
				const luabind::object npcStorage = allStorage[state.JobNpcId];
				const luabind::object activeSection = npcStorage["active_section"];
				const luabind::object activeScheme = npcStorage["active_scheme"];
				const luabind::object gulagName = npcStorage["gulag_name"];
				section = activeSection.type() == LUA_TSTRING ? luabind::object_cast<const char*>(activeSection) : "<nil>";
				scheme = activeScheme.type() == LUA_TSTRING ? luabind::object_cast<const char*>(activeScheme) : "<nil>";
				gulag = gulagName.type() == LUA_TSTRING ? luabind::object_cast<const char*>(gulagName) : "<nil>";
			}
			Msg("* [simulation-stress] job state '%s': npc=%u online=%d native-online=%d native-offline=%d scripted-online=%d scripted-offline=%d group=%u group-online=%d group-offline=%d members=%u graph=%u node=%u position=(%.2f,%.2f,%.2f) destroy=%d wait=%u restore=%d restore-wait=%u section='%s' scheme='%s' gulag='%s'", phase, state.JobNpcId, serverObject->m_bOnline,
				serverObject->CSE_ALifeObject::can_switch_online(), serverObject->CSE_ALifeObject::can_switch_offline(), serverObject->can_switch_online(), serverObject->can_switch_offline(),
				monster != nullptr ? monster->m_group_id : ALife::INVALID_OBJECT_ID, group != nullptr ? group->m_bOnline : false, group != nullptr ? group->can_switch_offline() : false,
				onlineGroup != nullptr ? onlineGroup->squad_members().size() : 0,
				serverObject->m_tGraphID, serverObject->m_tNodeID, position.x, position.y, position.z, client != nullptr ? client->getDestroy() : false, state.JobWaitTicks, state.RestorePending, state.RestoreWaitTicks, section, scheme, gulag);
		}
		catch (const std::exception& error)
		{
			Msg("! [simulation-stress] cannot inspect Lua job state for NPC %u: %s", state.JobNpcId, error.what());
		}
	}

	constexpr u64 MillisecondsPerDay = 24ull * 60ull * 60ull * 1000ull;
	constexpr u64 CheckpointIntervalMs = 60000;
	constexpr u32 RequiredModuleCount = 39;

	const char* RequiredModule(u32 index)
	{
		switch (index)
		{
		case 0: return "sim_board";
		case 1: return "sim_squad_scripted";
		case 2: return "sim_squad_actions";
		case 3: return "simulation_objects";
		case 4: return "smart_terrain";
		case 5: return "se_stalker";
		case 6: return "se_monster";
		case 7: return "bind_stalker";
		case 8: return "bind_monster";
		case 9: return "xr_logic";
		case 10: return "xr_reach_task";
		case 11: return "xr_walker";
		case 12: return "xr_patrol";
		case 13: return "xr_cover";
		case 14: return "xr_smartcover";
		case 15: return "mob_walker";
		case 16: return "mob_home";
		case 17: return "mob_jump";
		case 18: return "mob_combat";
		case 19: return "mob_state_mgr";
		case 20: return "mob_death";
		case 21: return "stalker_generic";
		case 22: return "xr_combat";
		case 23: return "xr_hit";
		case 24: return "xr_danger";
		case 25: return "xr_death";
		case 26: return "xr_remark";
		case 27: return "xr_animpoint";
		case 28: return "xr_camper";
		case 29: return "xr_hear";
		case 30: return "xr_gather_items";
		case 31: return "xr_wounded";
		case 32: return "xr_abuse";
		case 33: return "post_combat_idle";
		case 34: return "smart_covers";
		case 35: return "state_mgr";
		case 36: return "state_mgr_movement";
		case 37: return "state_mgr_goap";
		case 38: return "move_mgr";
		}
		return "";
	}

	constexpr u64 FullModuleMask()
	{
		return (1ull << RequiredModuleCount) - 1ull;
	}

	u64 WallMilliseconds()
	{
		return Device.TimerAsync_MMT();
	}

	u64 VirtualMilliseconds()
	{
		return ai().alife().time_manager().game_time();
	}

	u64 ElapsedWall(const ImUtils::Viewer::SViewerSimulationStressState& state)
	{
		const u64 current = WallMilliseconds();
		return state.ResumeRequested ? state.ResumeWallMs + current - state.StartWallTime : current - state.StartWallTime;
	}

	u64 ElapsedVirtual(const ImUtils::Viewer::SViewerSimulationStressState& state)
	{
		const u64 current = g_ai_space == nullptr || ai().get_alife() == nullptr ? state.StartVirtualTime : VirtualMilliseconds();
		return state.ResumeRequested ? state.ResumeVirtualMs + current - state.StartVirtualTime : current - state.StartVirtualTime;
	}

	u64 ElapsedDevice(const ImUtils::Viewer::SViewerSimulationStressState& state)
	{
		const u64 current = Device.dwTimeGlobal;
		return state.ResumeRequested ? state.ResumeDeviceMs + current - state.StartDeviceTime : current - state.StartDeviceTime;
	}

	void UpdateRequiredModules(ImUtils::Viewer::SViewerSimulationStressState& state)
	{
		const auto& coverage = ai().script_engine().ScriptCoverage;
		for (u32 index = 0; index < RequiredModuleCount; ++index)
		{
			const u64 bit = 1ull << index;
			if ((state.RequiredModuleMask & bit) != 0)
				continue;
			for (const auto& [source, calls] : coverage.Modules)
			{
				if (calls != 0 && strstr(source.c_str(), RequiredModule(index)) != nullptr)
				{
					state.RequiredModuleMask |= bit;
					break;
				}
			}
		}
	}

	void AccumulateRuntime(ImUtils::Viewer::SViewerSimulationStressState& state)
	{
		if (g_ai_space == nullptr)
			return;
		if (ai().get_alife() != nullptr)
		{
			const auto switches = ai().alife().SwitchStats.Snapshot();
			state.Counters.Online += switches.Online - state.PreviousOnline;
			state.Counters.Offline += switches.Offline - state.PreviousOffline;
			state.Counters.SwitchCandidates += switches.Candidates - state.PreviousCandidates;
			state.PreviousOnline = switches.Online;
			state.PreviousOffline = switches.Offline;
			state.PreviousCandidates = switches.Candidates;

			const auto updates = ai().alife().UpdateStats.Snapshot();
			state.Counters.UpdateCalls += updates.UpdateCalls - state.PreviousUpdateCalls;
			state.Counters.SwitchPasses += updates.SwitchPasses - state.PreviousSwitchPasses;
			state.Counters.ScheduledPasses += updates.ScheduledPasses - state.PreviousScheduledPasses;
			state.PreviousUpdateCalls = updates.UpdateCalls;
			state.PreviousSwitchPasses = updates.SwitchPasses;
			state.PreviousScheduledPasses = updates.ScheduledPasses;
		}
		if (ai().get_script_engine() != nullptr)
		{
			const auto& coverage = ai().script_engine().ScriptCoverage;
			state.Counters.LuaCalls += coverage.Calls - state.PreviousLuaCalls;
			state.Counters.ScriptErrors += coverage.Errors - state.PreviousScriptErrors;
			state.PreviousLuaCalls = coverage.Calls;
			state.PreviousScriptErrors = coverage.Errors;
			UpdateRequiredModules(state);
		}
		state.Counters.MemoryPeak = std::max(state.Counters.MemoryPeak, static_cast<u64>(Memory.mem_usage()));
	}

	void WriteU64(IWriter* writer, const char* name, u64 value)
	{
		writer->w_printf("%s=%llu\n", name, static_cast<unsigned long long>(value));
	}

	void WriteCounters(IWriter* writer, const ImUtils::Viewer::SSimulationStressCounters& counters)
	{
		WriteU64(writer, "online", counters.Online);
		WriteU64(writer, "offline", counters.Offline);
		WriteU64(writer, "switch_candidates", counters.SwitchCandidates);
		WriteU64(writer, "update_calls", counters.UpdateCalls);
		WriteU64(writer, "switch_passes", counters.SwitchPasses);
		WriteU64(writer, "scheduled_passes", counters.ScheduledPasses);
		WriteU64(writer, "validation_rounds", counters.ValidationRounds);
		WriteU64(writer, "validated_objects", counters.ValidatedObjects);
		WriteU64(writer, "validated_actions", counters.ValidatedActions);
		WriteU64(writer, "patrol_attached", counters.PatrolAttached);
		WriteU64(writer, "smart_cover_observations", counters.SmartCoverObservations);
		WriteU64(writer, "combat_observations", counters.CombatObservations);
		WriteU64(writer, "script_controlled_observations", counters.ScriptControlledObservations);
		WriteU64(writer, "explicit_job_observations", counters.ExplicitJobObservations);
		WriteU64(writer, "storage_reloads", counters.StorageReloads);
		WriteU64(writer, "ownership_checks", counters.OwnershipChecks);
		WriteU64(writer, "lua_calls", counters.LuaCalls);
		WriteU64(writer, "script_errors", counters.ScriptErrors);
		WriteU64(writer, "memory_peak", counters.MemoryPeak);
	}

	void ReadCounters(const CInifile& state, ImUtils::Viewer::SSimulationStressCounters& counters)
	{
		counters.Online = state.r_u64("stress", "online");
		counters.Offline = state.r_u64("stress", "offline");
		counters.SwitchCandidates = state.r_u64("stress", "switch_candidates");
		counters.UpdateCalls = state.r_u64("stress", "update_calls");
		counters.SwitchPasses = state.r_u64("stress", "switch_passes");
		counters.ScheduledPasses = state.r_u64("stress", "scheduled_passes");
		counters.ValidationRounds = state.r_u64("stress", "validation_rounds");
		counters.ValidatedObjects = state.r_u64("stress", "validated_objects");
		counters.ValidatedActions = state.r_u64("stress", "validated_actions");
		counters.PatrolAttached = state.r_u64("stress", "patrol_attached");
		counters.SmartCoverObservations = state.r_u64("stress", "smart_cover_observations");
		counters.CombatObservations = state.r_u64("stress", "combat_observations");
		counters.ScriptControlledObservations = state.r_u64("stress", "script_controlled_observations");
		counters.ExplicitJobObservations = state.r_u64("stress", "explicit_job_observations");
		counters.StorageReloads = state.r_u64("stress", "storage_reloads");
		counters.OwnershipChecks = state.r_u64("stress", "ownership_checks");
		counters.LuaCalls = state.r_u64("stress", "lua_calls");
		counters.ScriptErrors = state.r_u64("stress", "script_errors");
		counters.MemoryPeak = state.r_u64("stress", "memory_peak");
	}

	bool ValidateObject(CObject& object, ImUtils::Viewer::SSimulationStressCounters& counters)
	{
		if (object.OwnerLevel != g_pGameLevel || !_valid(object.Position()))
			return false;
		++counters.ValidatedObjects;
		CGameObject* gameObject = object.cast_game_object();
		CScriptEntity* entity = gameObject != nullptr ? gameObject->cast_script_entity() : nullptr;
		if (entity != nullptr)
		{
			const u32 actionCount = entity->GetActionCount();
			for (u32 index = 0; index < actionCount; ++index)
			{
				const CScriptEntityAction* action = entity->GetActionByIndex(index);
				if (action == nullptr)
					return false;
				++counters.ValidatedActions;
				if (action->m_tMovementAction.m_path != nullptr && action->m_tMovementAction.m_path->vertex_count() == 0)
					return false;
			}
			if (entity->GetScriptControl())
				++counters.ScriptControlledObservations;
		}
		const CCreature* creature = gameObject != nullptr ? gameObject->cast_creature() : nullptr;
		if (creature != nullptr && creature->GetMemoryManager() != nullptr && creature->memory().enemy().selected() != nullptr)
			++counters.CombatObservations;
		if (CAI_Stalker* stalker = object.cast_stalker())
		{
			if (stalker->movement().in_smart_cover())
				++counters.SmartCoverObservations;
			if (stalker->movement().patrol().get_path() != nullptr)
			{
				++counters.PatrolAttached;
				if (!stalker->GetScriptControl())
					++counters.ExplicitJobObservations;
			}
		}
		else if (CBaseMonster* monster = object.cast_base_monster())
		{
			if (monster->control().path_builder().patrol().get_path() != nullptr)
			{
				++counters.PatrolAttached;
				if (!monster->GetScriptControl())
					++counters.ExplicitJobObservations;
			}
		}
		return true;
	}
}

namespace ViewerPatrolSoakDetail
{
	bool PrimaryReady();
	void MoveActor(const Fvector& position);
	CSE_ALifeDynamicObject* ServerObject(ALife::_OBJECT_ID id);
	const char* SmartTerrainName(const CSE_ALifeDynamicObject* object);
	CSnork* FindSnorkOnPath(bool logCandidates);
	bool CheckActionOwnership(CActor& actor);
	bool CheckServerOwnership(CSnork& snork);
	bool CyclePatrolStorage(const xr_shared_ptr<const CPatrolPath>& retained);
	const char* SnorkPathName();
}

namespace ViewerPrimaryTestDetail
{
	CSE_ALifeDynamicObject* FindStoryObject(const char* storyId);
}

namespace ViewerSimulationStressDetail
{
	bool ValidCheckpoint(const CInifile& state)
	{
		if (!state.section_exist("stress") || !state.line_exist("stress", "version") || state.r_u32("stress", "version") != 1 ||
			!state.line_exist("stress", "mode") || 0 != _stricmp(state.r_string("stress", "mode"), "endurance"))
			return false;
		const char* required[] = {
			"save", "wall_ms", "virtual_ms", "device_ms", "last_checkpoint_wall", "checkpoint_index", "snork_checked", "required_mask",
			"online", "offline", "switch_candidates", "update_calls", "switch_passes", "scheduled_passes", "validation_rounds", "validated_objects", "validated_actions",
			"patrol_attached", "smart_cover_observations", "combat_observations", "script_controlled_observations", "explicit_job_observations", "storage_reloads", "ownership_checks",
			"lua_calls", "script_errors", "memory_peak"
		};
		for (const char* name : required)
		{
			if (!state.line_exist("stress", name))
				return false;
		}
		return true;
	}

	bool ReadCheckpointFile(const char* path, ImUtils::Viewer::SViewerSimulationStressState& result)
	{
		if (!FS.exist(path))
			return false;
		CInifile state(path);
		if (!ValidCheckpoint(state))
			return false;
		const char* saveName = state.r_string("stress", "save");
		if (saveName == nullptr || xr_strlen(saveName) >= sizeof(result.PendingSaveName) || !CSavedGameWrapper::saved_game_exist(saveName) || !CSavedGameWrapper::valid_saved_game(saveName))
			return false;
		result.ResumeVirtualMs = state.r_u64("stress", "virtual_ms");
		result.ResumeWallMs = state.r_u64("stress", "wall_ms");
		result.ResumeDeviceMs = state.r_u64("stress", "device_ms");
		result.LastCheckpointWall = state.r_u64("stress", "last_checkpoint_wall");
		result.CheckpointIndex = state.r_u32("stress", "checkpoint_index");
		result.SnorkChecked = state.r_u32("stress", "snork_checked") != 0;
		result.RequiredModuleMask = state.r_u64("stress", "required_mask");
		ReadCounters(state, result.Counters);
		xr_strcpy(result.PendingSaveName, saveName);
		return true;
	}
}

void ImUtils::Viewer::CViewerSession::WriteSimulationStressCheckpoint()
{
	if (SimulationStress.PendingSaveName[0] == 0 || !CSavedGameWrapper::saved_game_exist(SimulationStress.PendingSaveName) || !CSavedGameWrapper::valid_saved_game(SimulationStress.PendingSaveName))
		return;

	string_path directory;
	FS.update_path(directory, _app_data_root_, "simulation_stress");
	std::error_code error;
	std::filesystem::create_directories(directory, error);
	if (error)
	{
		Msg("! [simulation-stress] cannot create the checkpoint directory '%s'", directory);
		return;
	}
	string_path path;
	xr_strconcat(path, directory, "/", SimulationStress.Mode == SViewerSimulationStressState::EMode::Endurance ? "state.ltx" : "state_marathon.ltx");
	IWriter* writer = FS.w_open(path);
	if (writer == nullptr)
	{
		Msg("! [simulation-stress] cannot write checkpoint '%s'", path);
		return;
	}
	writer->w_printf("[stress]\nversion=1\n");
	writer->w_printf("mode=%s\n", SimulationStress.Mode == SViewerSimulationStressState::EMode::Endurance ? "endurance" : "marathon");
	writer->w_printf("save=%s\n", SimulationStress.PendingSaveName);
	ViewerSimulationStressDetail::WriteU64(writer, "wall_ms", ViewerSimulationStressDetail::ElapsedWall(SimulationStress));
	ViewerSimulationStressDetail::WriteU64(writer, "virtual_ms", ViewerSimulationStressDetail::ElapsedVirtual(SimulationStress));
	ViewerSimulationStressDetail::WriteU64(writer, "device_ms", ViewerSimulationStressDetail::ElapsedDevice(SimulationStress));
	ViewerSimulationStressDetail::WriteU64(writer, "last_checkpoint_wall", ViewerSimulationStressDetail::ElapsedWall(SimulationStress));
	ViewerSimulationStressDetail::WriteU64(writer, "checkpoint_index", SimulationStress.CheckpointIndex + 1);
	ViewerSimulationStressDetail::WriteU64(writer, "snork_checked", SimulationStress.SnorkChecked ? 1 : 0);
	ViewerSimulationStressDetail::WriteU64(writer, "required_mask", SimulationStress.RequiredModuleMask);
	ViewerSimulationStressDetail::WriteCounters(writer, SimulationStress.Counters);
	FS.w_close(writer);

	string_path backup;
	xr_strconcat(backup, path, ".previous");
	std::filesystem::copy_file(path, backup, std::filesystem::copy_options::overwrite_existing, error);
	if (error)
	{
		Msg("! [simulation-stress] cannot back up checkpoint '%s'", path);
		return;
	}
	++SimulationStress.CheckpointIndex;
	SimulationStress.LastCheckpointWall = ViewerSimulationStressDetail::ElapsedWall(SimulationStress);
	SimulationStress.PendingSaveName[0] = 0;
	SimulationStress.CheckpointPendingTicks = 0;
	Msg("* [simulation-stress] checkpoint %u saved", SimulationStress.CheckpointIndex);
	if (SimulationStress.ResumeJobsAfterCheckpoint)
	{
		SimulationStress.ResumeJobsAfterCheckpoint = false;
		if (!StartScriptedJobs())
			FinishSimulationStressTest(false, "scripted jobs could not resume after a checkpoint");
	}
}

bool ImUtils::Viewer::CViewerSession::ReadSimulationStressCheckpoint()
{
	string_path path;
	FS.update_path(path, _app_data_root_, "simulation_stress\\state.ltx");
	bool loaded = ViewerSimulationStressDetail::ReadCheckpointFile(path, SimulationStress);
	if (!loaded)
	{
		xr_strconcat(path, path, ".previous");
		loaded = ViewerSimulationStressDetail::ReadCheckpointFile(path, SimulationStress);
	}
	if (!loaded)
		return false;

	string128 command;
	xr_sprintf(command, "load %s", SimulationStress.PendingSaveName);
	Console->Execute(command);
	SimulationStress.Stage = SViewerSimulationStressState::EStage::ResumeLoading;
	Msg("* [simulation-stress] resuming from '%s' at %llu virtual ms", SimulationStress.PendingSaveName, static_cast<unsigned long long>(SimulationStress.ResumeVirtualMs));
	return true;
}

void ImUtils::Viewer::CViewerSession::ValidateSimulationStressObjects()
{
	++SimulationStress.Counters.ValidationRounds;
	const u32 count = Level().Objects.o_count();
	for (u32 index = 0; index < count; ++index)
	{
		CObject* object = Level().Objects.o_get_by_iterator(index);
		if (object == nullptr || object->getDestroy())
			continue;
		if (!ViewerSimulationStressDetail::ValidateObject(*object, SimulationStress.Counters))
		{
			FinishSimulationStressTest(false, "an object or script action has invalid ownership or path data");
			return;
		}
	}
	for (const auto& [id, object] : ai().alife().objects().objects())
	{
		if (object == nullptr)
			continue;
		const CSE_ALifeCreatureAbstract* creature = object->cast_creature_abstract();
		if (creature != nullptr && creature->g_Alive() && creature->get_killer_id() != ALife::INVALID_OBJECT_ID)
		{
			Msg("! [simulation-stress] live server creature has a killer: id=%u section='%s' health=%.6f killer=%u", id, object->name(), creature->get_health(), creature->get_killer_id());
			FinishSimulationStressTest(false, "a live server creature has a serialized killer");
			return;
		}
		++SimulationStress.Counters.ValidatedObjects;
	}
}

void ImUtils::Viewer::CViewerSession::StartSimulationStressTest(const char* args)
{
	char mode[32] = {};
	float days = 28.f;
	float acceleration = 0.f;
	if (args == nullptr || sscanf(args, "%31s %f %f", mode, &days, &acceleration) < 1)
	{
		Msg("! simulation_stress_test <marathon|endurance> [days] [factor] [resume]");
		return;
	}
	const bool marathon = 0 == _stricmp(mode, "marathon");
	const bool endurance = 0 == _stricmp(mode, "endurance");
	const bool resume = strstr(args, "resume") != nullptr;
	if (SimulationStress.Active || SimulationStress.PendingStart || Lifecycle.Active || PatrolSoak.Active || (!marathon && !endurance) || days <= 0.f || days > 28.f || (marathon && acceleration <= 0.f) || (endurance && acceleration < 0.f))
	{
		Msg("! simulation_stress_test <marathon|endurance> [days] [factor] [resume]");
		return;
	}
	if (marathon && acceleration == 0.f)
		acceleration = 1000.f;
	if (endurance && acceleration == 0.f)
		acceleration = 1.f;
	Autotest::DeferCompletion();
	if (endurance && acceleration != 1.f)
	{
		Msg("! [simulation-stress] endurance must use the real-time factor 1");
		return;
	}
	if (resume && marathon)
	{
		Msg("! [simulation-stress] resume is supported for endurance mode only");
		return;
	}
	if (!IsActive() || ActivePreset().EditorKind != EViewerEditorKind::LevelSandbox)
	{
		if (ViewerState.Session == EViewerSessionState::Starting || Requests.Contains(EViewerRequest::StartSession))
		{
			SimulationStress.PendingStart = true;
			SimulationStress.PendingArgs = args;
			Msg("* [simulation-stress] start deferred until the requested level sandbox is active");
			return;
		}
		Msg("! [simulation-stress] an active level sandbox is required");
		if (AutorunDone)
			Autotest::Complete(false);
		return;
	}
	if (SimulationStress.RestoreFailed || SimulationStress.RestorePending || SimulationStress.ScriptedJobsActive)
	{
		Msg("! [simulation-stress] the previous scripted job was not restored; reload its original save before restarting");
		if (AutorunDone)
			Autotest::Complete(false);
		return;
	}

	SimulationStress = {};
	SimulationStress.Active = true;
	SimulationStress.Mode = marathon ? SViewerSimulationStressState::EMode::Marathon : SViewerSimulationStressState::EMode::Endurance;
	SimulationStress.ResumeRequested = resume;
	SimulationStress.Days = days;
	SimulationStress.Acceleration = acceleration;
	SimulationStress.TargetVirtualMs = static_cast<u64>(days * float(ViewerSimulationStressDetail::MillisecondsPerDay));
	SimulationStress.Stage = SViewerSimulationStressState::EStage::WaitPrimary;
	if (resume && !ReadSimulationStressCheckpoint())
	{
		FinishSimulationStressTest(false, "a valid two-phase endurance checkpoint is unavailable");
		return;
	}
	Msg("* [simulation-stress] start mode=%s days=%.4f factor=%.1f resume=%d", marathon ? "marathon" : "endurance", days, acceleration, resume);
}

bool ImUtils::Viewer::CViewerSession::StartScriptedJobs()
{
	if (SimulationStress.ScriptedJobsActive)
		return true;

	CAI_Stalker* selectedNpc = nullptr;
	smart_cover::object* selectedCover = nullptr;
	CSE_ALifeDynamicObject* stock = ViewerPrimaryTestDetail::FindStoryObject("zat_a2_stalker_barmen");
	if (stock != nullptr)
	{
		CObject* object = Level().Objects.net_Find(stock->ID);
		CAI_Stalker* stalker = object != nullptr ? object->cast_stalker() : nullptr;
		if (stalker != nullptr && stalker->g_Alive() && !stalker->getDestroy())
			selectedNpc = stalker;
	}
	const u32 count = Level().Objects.o_count();
	for (u32 index = 0; index < count; ++index)
	{
		CObject* candidate = Level().Objects.o_get_by_iterator(index);
		smart_cover::object* cover = candidate != nullptr ? smart_cast<smart_cover::object*>(candidate) : nullptr;
		if (cover != nullptr && cover->HasCover() && 0 == _stricmp(cover->cName().c_str(), "zat_a2_sc_barmen"))
		{
			selectedCover = cover;
			break;
		}
	}
	float nearestDistance = 50.f;
	if (selectedNpc != nullptr && selectedCover != nullptr)
		nearestDistance = selectedNpc->Position().distance_to(selectedCover->Position());
	else if (selectedCover != nullptr && SimulationStress.JobRetryCount > 0)
	{
		for (u32 index = 0; index < count; ++index)
		{
			CObject* object = Level().Objects.o_get_by_iterator(index);
			CAI_Stalker* stalker = object != nullptr ? object->cast_stalker() : nullptr;
			if (stalker == nullptr || !stalker->g_Alive() || stalker->getDestroy())
				continue;
			const float distance = stalker->Position().distance_to(selectedCover->Position());
			if (distance < nearestDistance)
			{
				selectedNpc = stalker;
				nearestDistance = distance;
			}
		}
	}
	const bool patrolReady = ai().patrol_paths().shared_path(ViewerPatrolSoakDetail::SnorkPathName(), true) != nullptr;
	if (selectedNpc == nullptr || selectedCover == nullptr || !patrolReady)
	{
		if (!SimulationStress.FixturePositionInitialized)
		{
			SimulationStress.FixturePositionInitialized = true;
			if (stock != nullptr)
			{
				ViewerPatrolSoakDetail::MoveActor(stock->o_Position);
				Msg("* [simulation-stress] moved the primary actor to existing stock NPC %u through the ordinary ALife switch", stock->ID);
				return false;
			}
		}
		if (SimulationStress.FixtureWaitTicks % 300 == 0)
			Msg("* [simulation-stress] waiting for stock fixture: stalker=%d cover=%d patrol-path=%d", selectedNpc != nullptr, selectedCover != nullptr, patrolReady);
		return false;
	}
	SimulationStress.FixtureAttempted = true;

	constexpr char config[] =
		"[patrol@simulation_stress]\n"
		"commander = true\n"
		"formation = back\n"
		"meet = no_meet\n"
		"invulnerable = true\n"
		"combat_ignore_cond = true\n"
		"gather_items_enabled = false\n"
		"help_wounded_enabled = false\n"
		"corpse_detection_enabled = false\n"
		"use_camp = false\n"
		"[remark@simulation_stress]\n"
			"target = story | actor\n"
			"anim = threat\n"
			"meet = no_meet\n"
			"invulnerable = true\n"
			"combat_ignore_cond = true\n"
			"gather_items_enabled = false\n"
			"help_wounded_enabled = false\n"
			"corpse_detection_enabled = false\n"
			"use_camp = false\n"
			"[camper@simulation_stress]\n"
			"shoot = none\n"
			"sniper = false\n"
			"def_state_moving = patrol\n"
			"def_state_campering = threat\n"
			"def_state_campering_fire = threat_fire\n"
			"meet = no_meet\n"
			"invulnerable = true\n"
			"combat_ignore_cond = true\n"
			"gather_items_enabled = false\n"
			"help_wounded_enabled = false\n"
			"corpse_detection_enabled = false\n"
			"use_camp = false\n"
			"[smartcover@simulation_stress]\n"
		"cover_state = idle_target\n"
		"idle_min_time = 1\n"
		"idle_max_time = 2\n"
		"lookout_min_time = 1\n"
		"lookout_max_time = 2\n"
		"use_in_combat = false\n"
		"meet = no_meet\n"
		"invulnerable = true\n"
		"combat_ignore_cond = true\n"
		"gather_items_enabled = false\n"
		"help_wounded_enabled = false\n"
		"corpse_detection_enabled = false\n"
		"use_camp = false\n";
	IReader reader((void*)config, sizeof(config) - 1);
	SimulationStress.JobIni.reset(new CScriptIniFile(&reader, FS.get_path(_game_config_)->m_Path));
	SimulationStress.JobIni->set_readonly(false);
	SimulationStress.JobIni->w_string("patrol@simulation_stress", "path_walk", ViewerPatrolSoakDetail::SnorkPathName(), "");
	SimulationStress.JobIni->w_string("camper@simulation_stress", "path_walk", ViewerPatrolSoakDetail::SnorkPathName(), "");
	SimulationStress.JobIni->w_string("camper@simulation_stress", "path_look", "zat_b33_snork_jump_02_01", "");
	SimulationStress.JobIni->w_string("smartcover@simulation_stress", "cover_name", selectedCover->cName().c_str(), "");
	CScriptGameObject* npc = selectedNpc->lua_game_object();
	SimulationStress.JobNpcId = selectedNpc->ID();
	SimulationStress.OriginalJobIni = npc->spawn_ini();
	SimulationStress.OriginalJobSection.clear();
	SimulationStress.OriginalJobScheme.clear();
	SimulationStress.OriginalGulagName.clear();
	CSE_ALifeDynamicObject* serverObject = ViewerPatrolSoakDetail::ServerObject(SimulationStress.JobNpcId);
	if (serverObject == nullptr)
	{
		Msg("! [simulation-stress] the selected NPC has no server object");
		return false;
	}
	SimulationStress.JobOriginalCanSwitchOffline = serverObject->CSE_ALifeObject::can_switch_offline();
	SimulationStress.JobGroupId = ALife::INVALID_OBJECT_ID;
	SimulationStress.JobGroupCaptured = false;
	if (const CSE_ALifeMonsterAbstract* groupMember = serverObject->cast_monster_abstract(); groupMember != nullptr && groupMember->m_group_id != ALife::INVALID_OBJECT_ID)
	{
		SimulationStress.JobGroupId = groupMember->m_group_id;
		const CSE_ALifeDynamicObject* group = ai().alife().objects().object(SimulationStress.JobGroupId, true);
		SimulationStress.JobGroupCaptured = group != nullptr;
		SimulationStress.JobOriginalGroupCanSwitchOffline = group != nullptr && group->can_switch_offline();
	}
	ViewerSimulationStressDetail::SetScriptedJobOfflinePermission(SimulationStress, false);
	SimulationStress.JobOriginalInvulnerable = selectedNpc->invulnerable();
	selectedNpc->invulnerable(true);
	SimulationStress.ScriptedJobsActive = true;

	try
	{
		lua_State* state = ai().script_engine().lua();
		const luabind::object globals = luabind::get_globals(state);
		const luabind::object database = globals["db"];
		const luabind::object storage = database["storage"];
		const luabind::object npcStorage = storage[selectedNpc->ID()];
		const luabind::object originalSection = npcStorage["active_section"];
		if (originalSection.is_valid() && originalSection.type() == LUA_TSTRING)
			SimulationStress.OriginalJobSection = luabind::object_cast<const char*>(originalSection);
		const luabind::object originalScheme = npcStorage["active_scheme"];
		if (originalScheme.is_valid() && originalScheme.type() == LUA_TSTRING)
			SimulationStress.OriginalJobScheme = luabind::object_cast<const char*>(originalScheme);
		const luabind::object originalIni = npcStorage["ini"];
		if (originalIni.is_valid() && originalIni.type() != LUA_TNIL)
			SimulationStress.OriginalJobIni = luabind::object_cast<CScriptIniFile*>(originalIni);
		const luabind::object originalGulag = npcStorage["gulag_name"];
		if (originalGulag.is_valid() && originalGulag.type() == LUA_TSTRING)
			SimulationStress.OriginalGulagName = luabind::object_cast<const char*>(originalGulag);
		npcStorage["gulag_name"] = "";
		SimulationStress.JobAnchor = selectedNpc->Position();
		SimulationStress.JobAnchor.x += 3.f;
		luabind::functor<bool> switchSection;
		if (!ai().script_engine().functor("xr_logic.switch_to_section", switchSection))
		{
			Msg("! [simulation-stress] xr_logic.switch_to_section is unavailable");
			return false;
		}
		const bool patrolAssigned = switchSection(npc, SimulationStress.JobIni.get(), "patrol@simulation_stress");
		Msg("* [simulation-stress] stock patrol job assigned to NPC %u", selectedNpc->ID());
		const bool coverAssigned = switchSection(npc, SimulationStress.JobIni.get(), "smartcover@simulation_stress");
		const luabind::object activeSection = npcStorage["active_section"];
		const luabind::object activeScheme = npcStorage["active_scheme"];
		Msg("* [simulation-stress] stock smart-cover job assigned to NPC %u at '%s' (%.2f m); previous='%s' gulag='%s' patrol=%d cover=%d active='%s' scheme='%s' script-control=%d", selectedNpc->ID(), selectedCover->cName().c_str(), nearestDistance,
			SimulationStress.OriginalJobSection.empty() ? "<nil>" : SimulationStress.OriginalJobSection.c_str(), SimulationStress.OriginalGulagName.c_str(), patrolAssigned, coverAssigned,
			activeSection.type() == LUA_TSTRING ? luabind::object_cast<const char*>(activeSection) : "<nil>", activeScheme.type() == LUA_TSTRING ? luabind::object_cast<const char*>(activeScheme) : "<nil>", selectedNpc->GetScriptControl());
		ViewerSimulationStressDetail::LogScriptedJobState(SimulationStress, "assigned");
		return true;
	}
	catch (const std::exception& error)
	{
		Msg("! [simulation-stress] cannot activate stock scripted jobs: %s", error.what());
		return false;
	}
}

bool ImUtils::Viewer::CViewerSession::RestoreScriptedJobs()
{
	if (!SimulationStress.ScriptedJobsActive && !SimulationStress.RestorePending)
		return !SimulationStress.RestoreFailed;
	if (SimulationStress.RestoreFailed)
		return false;

	const ALife::_OBJECT_ID npcId = SimulationStress.JobNpcId;
	CScriptIniFile* originalIni = SimulationStress.OriginalJobIni;
	const xr_string originalSection = SimulationStress.OriginalJobSection;
	const xr_string originalGulag = SimulationStress.OriginalGulagName;
	if (g_pGameLevel == nullptr || g_ai_space == nullptr || ai().get_script_engine() == nullptr || originalIni == nullptr)
	{
		SimulationStress.RestoreFailed = true;
		SimulationStress.RestorePending = false;
		return false;
	}

	const xr_string originalScheme = SimulationStress.OriginalJobScheme;
	CObject* object = Level().Objects.net_Find(npcId);
	CAI_Stalker* stalker = object != nullptr ? object->cast_stalker() : nullptr;
	CSE_ALifeDynamicObject* serverObject = ViewerPatrolSoakDetail::ServerObject(npcId);
	CSE_ALifeCreatureAbstract* serverCreature = serverObject != nullptr ? smart_cast<CSE_ALifeCreatureAbstract*>(serverObject) : nullptr;
	if ((stalker != nullptr && !stalker->g_Alive()) || (stalker == nullptr && serverCreature != nullptr && !serverCreature->g_Alive()))
	{
		try
		{
			const luabind::object globals = luabind::get_globals(ai().script_engine().lua());
			const luabind::object database = globals["db"];
			const luabind::object storage = database["storage"];
			const luabind::object npcStorage = storage[npcId];
			if (npcStorage.is_valid() && npcStorage.type() == LUA_TTABLE)
			{
				npcStorage["ini"] = originalIni;
				npcStorage["active_section"] = originalSection.empty() ? "nil" : originalSection.c_str();
				npcStorage["active_scheme"] = originalScheme.empty() ? "nil" : originalScheme.c_str();
				npcStorage["gulag_name"] = originalGulag.c_str();
			}
			const luabind::object offlineObjects = database["offline_objects"];
			const luabind::object offline = offlineObjects[npcId];
			if (offline.is_valid() && offline.type() == LUA_TTABLE)
			{
				offline["active_section"] = originalSection.empty() ? "nil" : originalSection.c_str();
				offline["active_scheme"] = originalScheme.empty() ? "nil" : originalScheme.c_str();
			}
			if (stalker != nullptr)
				stalker->invulnerable(SimulationStress.JobOriginalInvulnerable);
			if (ai().get_alife() != nullptr)
			{
				ai().get_alife()->set_switch_offline(npcId, SimulationStress.JobOriginalCanSwitchOffline);
				if (SimulationStress.JobGroupCaptured)
					ai().get_alife()->set_switch_offline(SimulationStress.JobGroupId, SimulationStress.JobOriginalGroupCanSwitchOffline);
			}
			SimulationStress.ScriptedJobsActive = false;
			SimulationStress.RestorePending = false;
			SimulationStress.RestoreWaitTicks = 0;
			SimulationStress.JobIni.reset();
			SimulationStress.OriginalJobIni = nullptr;
			SimulationStress.JobNpcId = ALife::INVALID_OBJECT_ID;
			SimulationStress.OriginalJobSection.clear();
			SimulationStress.OriginalJobScheme.clear();
			SimulationStress.OriginalGulagName.clear();
		SimulationStress.JobGroupCaptured = false;
		SimulationStress.JobGroupId = ALife::INVALID_OBJECT_ID;
			Msg("* [simulation-stress] NPC %u died during the probe; original metadata restored without reactivating logic", npcId);
			return true;
		}
		catch (const std::exception& error)
		{
			SimulationStress.RestoreFailed = true;
			SimulationStress.RestorePending = false;
			Msg("! [simulation-stress] cannot restore metadata for dead NPC %u: %s", npcId, error.what());
			return false;
		}
	}
	if (stalker == nullptr)
	{
		if (serverObject == nullptr || ai().get_alife() == nullptr)
		{
			SimulationStress.RestoreFailed = true;
			SimulationStress.RestorePending = false;
			return false;
		}
		if (!SimulationStress.RestorePending)
		{
			const luabind::object globals = luabind::get_globals(ai().script_engine().lua());
			const luabind::object database = globals["db"];
			const luabind::object offlineObjects = database["offline_objects"];
			const luabind::object offline = offlineObjects[npcId];
			if (offline.is_valid() && offline.type() == LUA_TTABLE)
				offline["active_section"] = "nil";
			const luabind::object storage = database["storage"];
			const luabind::object npcStorage = storage[npcId];
			if (npcStorage.is_valid() && npcStorage.type() == LUA_TTABLE)
			{
				npcStorage["active_section"] = "nil";
				npcStorage["active_scheme"] = "nil";
			}
			SimulationStress.RestorePending = true;
			SimulationStress.RestoreWaitTicks = 0;
			SimulationStress.ScriptedJobsActive = false;
			Msg("* [simulation-stress] waiting for offline NPC %u to return online", npcId);
		}
		const CSE_ALifeMonsterAbstract* groupMember = serverObject->cast_monster_abstract();
		const CSE_ALifeDynamicObject* group = groupMember != nullptr && groupMember->m_group_id != ALife::INVALID_OBJECT_ID ? ai().alife().objects().object(groupMember->m_group_id, true) : nullptr;
		ViewerPatrolSoakDetail::MoveActor(group != nullptr ? group->o_Position : serverObject->o_Position);
		ai().get_alife()->set_switch_offline(npcId, true);
		ai().get_alife()->set_switch_online(npcId, true);
		if (group != nullptr)
		{
			ai().get_alife()->set_switch_offline(group->ID, true);
			ai().get_alife()->set_switch_online(group->ID, true);
		}
		if (SimulationStress.RestoreWaitTicks % 60 == 0)
		{
			ViewerSimulationStressDetail::LogScriptedJobState(SimulationStress, "offline-restore");
			ai().get_alife()->update_switch();
		}
		if (++SimulationStress.RestoreWaitTicks > 1800)
		{
			SimulationStress.RestorePending = false;
			SimulationStress.RestoreFailed = true;
			Msg("! [simulation-stress] NPC %u did not return online within the bounded restore interval", npcId);
			return false;
		}
		return true;
	}
	try
	{
		CScriptGameObject* npc = stalker->lua_game_object();
		const luabind::object globals = luabind::get_globals(ai().script_engine().lua());
		const luabind::object database = globals["db"];
		const luabind::object storage = database["storage"];
		const luabind::object npcStorage = storage[npcId];
		stalker->invulnerable(SimulationStress.JobOriginalInvulnerable);
		ai().get_alife()->set_switch_offline(npcId, SimulationStress.JobOriginalCanSwitchOffline);
		if (SimulationStress.JobGroupCaptured)
			ai().get_alife()->set_switch_offline(SimulationStress.JobGroupId, SimulationStress.JobOriginalGroupCanSwitchOffline);
		npcStorage["gulag_name"] = originalGulag.c_str();
		luabind::functor<void> callback;
		const char* function = originalSection.empty() ? "xr_logic.configure_schemes" : "xr_logic.switch_to_section";
		if (!ai().script_engine().functor(function, callback))
		{
			SimulationStress.RestoreFailed = true;
			return false;
		}
		if (!originalSection.empty())
		{
			callback(npc, originalIni, originalSection.c_str());
			const luabind::object restoredSection = npcStorage["active_section"];
			if (restoredSection.type() != LUA_TSTRING || originalSection != luabind::object_cast<const char*>(restoredSection))
			{
				SimulationStress.RestoreFailed = true;
				SimulationStress.RestorePending = false;
				return false;
			}
		}
		else
			callback(npc, originalIni, "", 0, "logic", originalGulag.c_str());
		SimulationStress.ScriptedJobsActive = false;
		SimulationStress.RestorePending = false;
		SimulationStress.RestoreWaitTicks = 0;
		SimulationStress.JobIni.reset();
		SimulationStress.OriginalJobIni = nullptr;
		SimulationStress.JobNpcId = ALife::INVALID_OBJECT_ID;
		SimulationStress.OriginalJobSection.clear();
		SimulationStress.OriginalJobScheme.clear();
		SimulationStress.OriginalGulagName.clear();
		SimulationStress.JobGroupCaptured = false;
		SimulationStress.JobGroupId = ALife::INVALID_OBJECT_ID;
		return true;
	}
	catch (const std::exception& error)
	{
		Msg("! [simulation-stress] cannot restore the original NPC job: %s", error.what());
		SimulationStress.RestoreFailed = true;
		SimulationStress.RestorePending = false;
		return false;
	}
}

bool ImUtils::Viewer::CViewerSession::TickEnduranceCoverage()
{
	enum class ECoverageStep : u8
	{
		Remark,
		Camper,
		MobJump,
		MobWalker,
		MobDeath,
		WaitForDeath,
	};
	constexpr u64 RemarkMask = 1ull << 26;
	constexpr u64 CamperMask = 1ull << 28;
	constexpr u64 JumpMask = 1ull << 17;
	constexpr u64 DeathMask = 1ull << 20;
	ViewerSimulationStressDetail::AccumulateRuntime(SimulationStress);
	if (SimulationStress.Counters.ScriptErrors != 0)
	{
		FinishSimulationStressTest(false, "Lua reported a runtime error during endurance module coverage");
		return false;
	}
	auto advance = [this](ECoverageStep step)
	{
		SimulationStress.EnduranceCoverageStep = static_cast<u32>(step);
		SimulationStress.EnduranceCoverageWaitTicks = 0;
	};
	auto switchSection = [this](CGameObject& object, CScriptIniFile* ini, const char* section)
	{
		try
		{
			luabind::functor<bool> callback;
			if (ini == nullptr || !ai().script_engine().functor("xr_logic.switch_to_section", callback) || !callback(object.lua_game_object(), ini, section))
			{
				Msg("! [simulation-stress] cannot activate endurance section '%s' on NPC %u", section, object.ID());
				return false;
			}
			return true;
		}
		catch (const std::exception& error)
		{
			Msg("! [simulation-stress] endurance section '%s' failed on NPC %u: %s", section, object.ID(), error.what());
			return false;
		}
	};
	const u32 wait = ++SimulationStress.EnduranceCoverageWaitTicks;
	if (wait > 1800)
	{
		Msg("! [simulation-stress] endurance coverage timeout: step=%u snork=%u mask=0x%llx", SimulationStress.EnduranceCoverageStep, SimulationStress.CoverageSnorkId,
			static_cast<unsigned long long>(SimulationStress.RequiredModuleMask));
		FinishSimulationStressTest(false, "an endurance Lua scheme did not execute within its bounded interval");
		return false;
	}
	if (wait % 60 == 0)
	{
		ValidateSimulationStressObjects();
		if (!SimulationStress.Active)
			return false;
	}

	constexpr u64 CoverageMask = RemarkMask | CamperMask | JumpMask | DeathMask;
	if (SimulationStress.ResumeRequested && (SimulationStress.RequiredModuleMask & CoverageMask) == CoverageMask)
		return true;
	if (SimulationStress.EnduranceCoverageStep == static_cast<u32>(ECoverageStep::Remark) && (SimulationStress.RequiredModuleMask & RemarkMask) != 0)
		advance(ECoverageStep::Camper);
	if (SimulationStress.EnduranceCoverageStep == static_cast<u32>(ECoverageStep::Camper) && (SimulationStress.RequiredModuleMask & CamperMask) != 0)
		advance(ECoverageStep::MobJump);
	if (SimulationStress.EnduranceCoverageStep == static_cast<u32>(ECoverageStep::MobJump) && (SimulationStress.RequiredModuleMask & JumpMask) != 0)
		advance(ECoverageStep::MobWalker);

	switch (static_cast<ECoverageStep>(SimulationStress.EnduranceCoverageStep))
	{

	case ECoverageStep::Remark:
	{
		CObject* object = Level().Objects.net_Find(SimulationStress.JobNpcId);
		CAI_Stalker* stalker = object != nullptr ? object->cast_stalker() : nullptr;
		if (stalker == nullptr || !stalker->g_Alive() || !switchSection(*stalker, SimulationStress.JobIni.get(), "remark@simulation_stress"))
		{
			FinishSimulationStressTest(false, "the stock stalker could not start the real remark scheme");
			return false;
		}
		Msg("* [simulation-stress] endurance remark assigned to NPC %u", stalker->ID());
		advance(ECoverageStep::Camper);
		return false;
	}
	case ECoverageStep::Camper:
	{
		ViewerPatrolSoakDetail::MoveActor(SimulationStress.JobAnchor);
		if ((SimulationStress.RequiredModuleMask & RemarkMask) == 0)
			return false;
		CObject* object = Level().Objects.net_Find(SimulationStress.JobNpcId);
		CAI_Stalker* stalker = object != nullptr ? object->cast_stalker() : nullptr;
		if (stalker == nullptr || !stalker->g_Alive() || !switchSection(*stalker, SimulationStress.JobIni.get(), "camper@simulation_stress"))
		{
			FinishSimulationStressTest(false, "the stock stalker could not start the real camper scheme after remark");
			return false;
		}
		Msg("* [simulation-stress] endurance camper assigned to NPC %u", stalker->ID());
		advance(ECoverageStep::MobJump);
		return false;
	}
	case ECoverageStep::MobJump:
	{
		if ((SimulationStress.RequiredModuleMask & CamperMask) == 0)
			return false;
		if (SimulationStress.CoverageMonsterIni == nullptr)
		{
			SimulationStress.CoverageMonsterIni.reset(new CScriptIniFile(true, "scripts\\zaton\\zat_b33_snork_jump.ltx", _game_config_));
			if (!SimulationStress.CoverageMonsterIni->section_exist("mob_jump@zat_b33_snork_jump_05_01") ||
				!SimulationStress.CoverageMonsterIni->section_exist("mob_walker@zat_b33_snork_jump_05"))
			{
				FinishSimulationStressTest(false, "the stock fifth snork job configuration is incomplete");
				return false;
			}
		}
		CSnork* snork = SimulationStress.CoverageSnorkId != ALife::INVALID_OBJECT_ID ? smart_cast<CSnork*>(Level().Objects.net_Find(SimulationStress.CoverageSnorkId)) : nullptr;
		if (snork != nullptr && (!snork->g_Alive() || snork->getDestroy()))
		{
			FinishSimulationStressTest(false, "the stock fifth snork died before the jump probe");
			return false;
		}
		if (snork != nullptr)
		{
			try
			{
				const luabind::object globals = luabind::get_globals(ai().script_engine().lua());
				const luabind::object database = globals["db"];
				const luabind::object storage = database["storage"];
				const luabind::object modules = globals["modules"];
				const luabind::object mobileType = modules["stype_mobile"];
				luabind::functor<void> configure;
				if (mobileType.type() != LUA_TNUMBER || !ai().script_engine().functor("xr_logic.configure_schemes", configure))
				{
					FinishSimulationStressTest(false, "the stock monster configuration path is unavailable");
					return false;
				}
				configure(snork->lua_game_object(), SimulationStress.CoverageMonsterIni.get(), "scripts\\zaton\\zat_b33_snork_jump.ltx", luabind::object_cast<int>(mobileType), "logic@zat_b33_snork_jump_05", "zat_b33");
				const luabind::object npcStorage = storage[snork->ID()];
				const luabind::object deathHandler = npcStorage["mob_death"];
				if (deathHandler.type() != LUA_TTABLE)
				{
					FinishSimulationStressTest(false, "the stock fifth snork has no registered mob_death handler after ordinary logic configuration");
					return false;
				}
			}
			catch (const std::exception& error)
			{
				Msg("! [simulation-stress] cannot configure the stock fifth snork: %s", error.what());
				FinishSimulationStressTest(false, "ordinary stock logic configuration failed for the fifth snork");
				return false;
			}
			if (!switchSection(*snork, SimulationStress.CoverageMonsterIni.get(), "mob_jump@zat_b33_snork_jump_05_01"))
			{
				FinishSimulationStressTest(false, "the stock fifth snork could not start mob_jump");
				return false;
			}
			Msg("* [simulation-stress] endurance stock mob_jump assigned to snork %u", snork->ID());
			advance(ECoverageStep::MobWalker);
			return false;
		}
		try
		{
			CSE_ALifeDynamicObject* squad = ViewerPrimaryTestDetail::FindStoryObject("zat_b33_snork_second_wave");
			if (squad == nullptr && !SimulationStress.CoverageSquadRequested)
			{
				luabind::functor<void> createSquad;
				if (!ai().script_engine().functor("xr_effects.create_squad", createSquad))
				{
					FinishSimulationStressTest(false, "the stock second-wave squad creation function is unavailable");
					return false;
				}
				luabind::object parameters = luabind::newtable(ai().script_engine().lua());
				parameters[1] = "zat_b33_snork_second_wave";
				parameters[2] = "zat_b33";
				createSquad(g_actor->lua_game_object(), luabind::object(), parameters);
				SimulationStress.CoverageSquadRequested = true;
				Msg("* [simulation-stress] requested the stock second-wave snork squad through the ordinary ALife script");
			}
			if (squad != nullptr)
			{
				CSE_ALifeOnlineOfflineGroup* group = squad->cast_online_offline_group();
				const auto& members = group != nullptr ? group->squad_members() : CSE_ALifeOnlineOfflineGroup::MEMBERS{};
				if (members.empty())
				{
					FinishSimulationStressTest(false, "the stock second-wave squad has no snork");
					return false;
				}
				const auto& [id, member] = *members.begin();
				CSE_ALifeDynamicObject* server = member != nullptr && member->g_Alive() ? ViewerPatrolSoakDetail::ServerObject(id) : nullptr;
				if (server == nullptr)
				{
					FinishSimulationStressTest(false, "the stock second-wave squad member is missing or dead");
					return false;
				}
				SimulationStress.CoverageSnorkId = server->ID;
				ViewerPatrolSoakDetail::MoveActor(server->o_Position);
				ai().get_alife()->set_switch_online(server->ID, true);
				Msg("* [simulation-stress] waiting for stock fifth snork %u to come online", server->ID);
			}
			return false;
		}
		catch (const std::exception& error)
		{
			Msg("! [simulation-stress] cannot acquire the stock fifth snork: %s", error.what());
			FinishSimulationStressTest(false, "the stock fifth snork could not be acquired through ordinary ALife");
			return false;
		}
	}
	case ECoverageStep::MobWalker:
	{
		if ((SimulationStress.RequiredModuleMask & JumpMask) == 0)
			return false;
		CSnork* snork = smart_cast<CSnork*>(Level().Objects.net_Find(SimulationStress.CoverageSnorkId));
		if (snork == nullptr || !snork->g_Alive() || !switchSection(*snork, SimulationStress.CoverageMonsterIni.get(), "mob_walker@zat_b33_snork_jump_05"))
		{
			FinishSimulationStressTest(false, "the stock fifth snork could not restore mob_walker with its stock death handler");
			return false;
		}
		Msg("* [simulation-stress] endurance stock death handler restored on snork %u", SimulationStress.CoverageSnorkId);
		advance(ECoverageStep::MobDeath);
		return false;
	}
	case ECoverageStep::MobDeath:
	{
		CSnork* snork = smart_cast<CSnork*>(Level().Objects.net_Find(SimulationStress.CoverageSnorkId));
		if (snork == nullptr || !snork->g_Alive())
		{
			FinishSimulationStressTest(false, "the stock fifth snork was lost before its ordinary death callback");
			return false;
		}
		if (wait < 60)
			return false;
		snork->Die(g_actor);
		SimulationStress.CoverageDeathRequested = true;
		try
		{
			const luabind::object globals = luabind::get_globals(ai().script_engine().lua());
			const luabind::object database = globals["db"];
			const luabind::object storage = database["storage"];
			const luabind::object npcStorage = storage[SimulationStress.CoverageSnorkId];
			if (npcStorage.type() == LUA_TTABLE)
			{
				const luabind::object death = npcStorage["death"];
				if (death.type() == LUA_TTABLE)
				{
					const luabind::object killer = death["killer"];
					SimulationStress.CoverageDeathCallbackObserved = killer.type() == LUA_TNUMBER && luabind::object_cast<int>(killer) == static_cast<int>(g_actor->ID());
				}
			}
		}
		catch (const std::exception& error)
		{
			Msg("! [simulation-stress] cannot validate the stock snork death callback: %s", error.what());
		}
		snork->setDestroy(true);
		if (!SimulationStress.CoverageDeathCallbackObserved)
		{
			FinishSimulationStressTest(false, "the stock fifth snork did not record its ordinary actor-killer death callback");
			return false;
		}
		Msg("* [simulation-stress] stock snork %u death callback recorded killer %u", SimulationStress.CoverageSnorkId, g_actor->ID());
		advance(ECoverageStep::WaitForDeath);
		return false;
	}
	case ECoverageStep::WaitForDeath:
	{
		if ((SimulationStress.RequiredModuleMask & DeathMask) != 0 && SimulationStress.CoverageDeathCallbackObserved)
		{
			Msg("* [simulation-stress] endurance remark, camper, mob_jump and mob_death callbacks observed");
			return true;
		}
		if (SimulationStress.CoverageDeathRequested && wait % 300 == 0)
			Msg("* [simulation-stress] waiting for the stock mob_death callback on snork %u", SimulationStress.CoverageSnorkId);
		return false;
	}
	}
	FinishSimulationStressTest(false, "invalid endurance coverage stage");
	return false;
}

void ImUtils::Viewer::CViewerSession::FinishSimulationStressTest(bool passed, const char* reason)
{
	CPrimaryEditorContextGuard primaryContext;
	if (SimulationStress.RestorePending)
	{
		SimulationStress.FinishPending = true;
		SimulationStress.FinishPassed = passed;
		xr_strcpy(SimulationStress.FinishReason, reason);
		return;
	}
	const bool jobsRestored = RestoreScriptedJobs();
	if (!jobsRestored)
		passed = false;
	ViewerSimulationStressDetail::AccumulateRuntime(SimulationStress);
	if (SimulationStress.Counters.ScriptErrors != 0)
		passed = false;
	const bool hadGodModeCapture = SimulationStress.GodModeCaptured;
	const bool godModeAtStart = SimulationStress.GodModeAtStart;
	if (SimulationStress.GodModeCaptured)
	{
		psActorFlags.set(AF_GOD_MODE, SimulationStress.GodModeAtStart);
		SimulationStress.GodModeCaptured = false;
	}
	const bool godModeRestored = !hadGodModeCapture || GodMode() == godModeAtStart;
	if (!godModeRestored)
		passed = false;
	if (SimulationStress.ScriptCoverageStarted && g_ai_space != nullptr && ai().get_script_engine() != nullptr)
	{
		ai().script_engine().StopScriptCoverage();
		SimulationStress.ScriptCoverageStarted = false;
	}
	if (SimulationStress.StartVirtualTime != 0)
	{
		Device.time_factor(SimulationStress.PreviousTimeFactor);
		if (g_pGameLevel != nullptr && Level().Server != nullptr && Level().Server->game != nullptr)
		{
			Level().Server->game->SetGameTimeFactor(SimulationStress.PreviousAlifeTimeFactor);
			Level().Server->game->SetEnvironmentGameTimeFactor(SimulationStress.PreviousEnvironmentTimeFactor);
		}
	}

	const u64 wall = SimulationStress.StartWallTime != 0 ? ViewerSimulationStressDetail::ElapsedWall(SimulationStress) : 0;
	const u64 virtualMs = SimulationStress.StartVirtualTime != 0 ? ViewerSimulationStressDetail::ElapsedVirtual(SimulationStress) : 0;
	const bool timeRestored = Device.time_factor() == SimulationStress.PreviousTimeFactor;
	if (!timeRestored)
		passed = false;
	const auto& counters = SimulationStress.Counters;
	Msg("* [simulation-stress] %s: %s; wall=%llu ms virtual=%llu ms zones=%u/%u online=%llu offline=%llu candidates=%llu updates=%llu validations=%llu objects=%llu actions=%llu patrol=%llu covers=%llu combat=%llu explicit=%llu reloads=%llu lua=%llu errors=%llu modules=0x%llx memory-peak=%llu jobs-restored=%d god-restored=%d time-restored=%d", passed ? "PASS" : "FAIL", reason,
		static_cast<unsigned long long>(wall), static_cast<unsigned long long>(virtualMs), SimulationStress.VisitedZones, SimulationStress.SmartTerrainCount,
		static_cast<unsigned long long>(counters.Online), static_cast<unsigned long long>(counters.Offline), static_cast<unsigned long long>(counters.SwitchCandidates),
		static_cast<unsigned long long>(counters.UpdateCalls), static_cast<unsigned long long>(counters.ValidationRounds), static_cast<unsigned long long>(counters.ValidatedObjects),
		static_cast<unsigned long long>(counters.ValidatedActions), static_cast<unsigned long long>(counters.PatrolAttached), static_cast<unsigned long long>(counters.SmartCoverObservations),
		static_cast<unsigned long long>(counters.CombatObservations), static_cast<unsigned long long>(counters.ExplicitJobObservations), static_cast<unsigned long long>(counters.StorageReloads),
		static_cast<unsigned long long>(counters.LuaCalls), static_cast<unsigned long long>(counters.ScriptErrors), static_cast<unsigned long long>(SimulationStress.RequiredModuleMask),
		static_cast<unsigned long long>(counters.MemoryPeak), jobsRestored, godModeRestored, timeRestored);
	if (!passed)
	{
		for (u32 index = 0; index < ViewerSimulationStressDetail::RequiredModuleCount; ++index)
		{
			if ((SimulationStress.RequiredModuleMask & (1ull << index)) == 0)
				Msg("! [simulation-stress] required Lua module not observed: %s", ViewerSimulationStressDetail::RequiredModule(index));
		}
	}
	SimulationStress.Active = false;
	if (AutorunDone)
	{
		if (Autotest::Active())
			Autotest::Complete(passed);
		else
			Console->Execute("quit");
	}
}

void ImUtils::Viewer::CViewerSession::TickSimulationStressTest()
{
	if (SimulationStress.PendingStart)
	{
		if (ViewerState.Session == EViewerSessionState::Starting || Requests.Contains(EViewerRequest::StartSession))
			return;
		const xr_string args = std::move(SimulationStress.PendingArgs);
		SimulationStress.PendingStart = false;
		SimulationStress.PendingArgs.clear();
		StartSimulationStressTest(args.c_str());
	}
	if (!SimulationStress.Active)
		return;
	CPrimaryEditorContextGuard primaryContext;
	if (SimulationStress.ScriptedJobsActive && SimulationStress.JobNpcId != ALife::INVALID_OBJECT_ID && ai().get_alife() != nullptr)
		ViewerSimulationStressDetail::SetScriptedJobOfflinePermission(SimulationStress, false);
	if (SimulationStress.RestorePending)
	{
		if (!RestoreScriptedJobs())
		{
			SimulationStress.FinishPending = false;
			FinishSimulationStressTest(false, "the offline NPC could not be restored");
			return;
		}
		if (SimulationStress.RestorePending)
			return;
		if (SimulationStress.FinishPending)
		{
			const bool passed = SimulationStress.FinishPassed;
			string128 reason;
			xr_strcpy(reason, SimulationStress.FinishReason);
			SimulationStress.FinishPending = false;
			FinishSimulationStressTest(passed, reason);
			return;
		}
	}
	if (SimulationStress.Stage == SViewerSimulationStressState::EStage::ScriptedJobs && SimulationStress.ResumeProbeAfterRestore && !SimulationStress.RestorePending)
	{
		SimulationStress.ResumeProbeAfterRestore = false;
		if (!StartScriptedJobs())
		{
			FinishSimulationStressTest(false, "the smart-cover job could not be resumed after an ordinary offline/online transition");
			return;
		}
		Msg("* [simulation-stress] smart-cover job resumed after the offline NPC returned online");
	}
	if (!IsActive() || ActivePreset().EditorKind != EViewerEditorKind::LevelSandbox)
	{
		FinishSimulationStressTest(false, "the level sandbox was closed or replaced");
		return;
	}
	if (SimulationStress.Stage == SViewerSimulationStressState::EStage::ResumeLoading)
	{
		const bool ready = ViewerPatrolSoakDetail::PrimaryReady() && ViewerState.HasActor && g_pGameLevel->Flow.ActiveInput == nullptr;
		if (!ready)
		{
			SimulationStress.ResumeStableTicks = 0;
			++SimulationStress.ResumeWaitTicks;
			if (SimulationStress.ResumeWaitTicks % 600 == 0)
				Msg("* [simulation-stress] waiting for primary and viewer actors after resume: primary-ready=%d viewer-actor=%d", ViewerPatrolSoakDetail::PrimaryReady(), ViewerState.HasActor);
			if (SimulationStress.ResumeWaitTicks >= 3600)
			{
				FinishSimulationStressTest(false, "primary and viewer actors were not both restored after the save load");
				return;
			}
			Console->Execute("viewer_primary_continue");
			return;
		}
		if (++SimulationStress.ResumeStableTicks < 120)
			return;
		SimulationStress.ResumeWaitTicks = 0;
		SimulationStress.ResumeStableTicks = 0;
		SimulationStress.Stage = SViewerSimulationStressState::EStage::Prepare;
		return;
	}
	if (SimulationStress.Stage == SViewerSimulationStressState::EStage::WaitPrimary)
	{
		if (!ViewerPatrolSoakDetail::PrimaryReady() || !ViewerState.HasActor)
			return;
		if (0 != _stricmp(g_pGameLevel->name().c_str(), "zaton"))
		{
			FinishSimulationStressTest(false, "the primary level is not Zaton");
			return;
		}
		SimulationStress.Stage = SViewerSimulationStressState::EStage::Prepare;
		return;
	}
	if (!ViewerPatrolSoakDetail::PrimaryReady() || !ViewerState.HasActor)
	{
		if (SimulationStress.ResumeRequested && SimulationStress.Stage == SViewerSimulationStressState::EStage::Prepare)
		{
			SimulationStress.ResumeStableTicks = 0;
			SimulationStress.Stage = SViewerSimulationStressState::EStage::ResumeLoading;
			return;
		}
		FinishSimulationStressTest(false, "the primary actor, viewer actor or ready Zaton level was lost");
		return;
	}
	if (SimulationStress.Stage == SViewerSimulationStressState::EStage::Prepare)
	{
		if (ai().get_alife() == nullptr || ai().get_script_engine() == nullptr || ai().script_engine().ScriptCoverage.Capture || Level().Server == nullptr || Level().Server->game == nullptr)
		{
			FinishSimulationStressTest(false, "ALife, Lua or another coverage driver is unavailable");
			return;
		}
		if (!StartScriptedJobs())
		{
			if (SimulationStress.FixtureAttempted)
			{
				FinishSimulationStressTest(false, "stock patrol or smart-cover job activation failed");
				return;
			}
			if (++SimulationStress.FixtureWaitTicks >= 1800)
			{
				FinishSimulationStressTest(false, "the stock stalker, smart cover or patrol path did not become available within the bounded preparation interval");
				return;
			}
			return;
		}
		if (SimulationStress.FixtureWaitTicks != 0)
			Msg("* [simulation-stress] stock fixture became ready after %u ticks", SimulationStress.FixtureWaitTicks);
		SimulationStress.PreviousTimeFactor = Device.time_factor();
		SimulationStress.PreviousAlifeTimeFactor = Level().Server->game->GetGameTimeFactor();
		SimulationStress.PreviousEnvironmentTimeFactor = Level().Server->game->GetEnvironmentGameTimeFactor();
		SimulationStress.GodModeAtStart = GodMode();
		SimulationStress.GodModeCaptured = true;
		psActorFlags.set(AF_GOD_MODE, true);
		Device.time_factor(SimulationStress.Acceleration);
		Level().Server->game->SetGameTimeFactor(1.f);
		Level().Server->game->SetEnvironmentGameTimeFactor(1.f);
		SimulationStress.StartVirtualTime = ViewerSimulationStressDetail::VirtualMilliseconds();
		SimulationStress.StartDeviceTime = Device.dwTimeGlobal;
		SimulationStress.StartWallTime = ViewerSimulationStressDetail::WallMilliseconds();
		SimulationStress.LastCheckpointWall = 0;
		SimulationStress.PendingSaveName[0] = 0;
		const auto switches = ai().alife().SwitchStats.Snapshot();
		const auto updates = ai().alife().UpdateStats.Snapshot();
		SimulationStress.PreviousOnline = switches.Online;
		SimulationStress.PreviousOffline = switches.Offline;
		SimulationStress.PreviousCandidates = switches.Candidates;
		SimulationStress.PreviousUpdateCalls = updates.UpdateCalls;
		SimulationStress.PreviousSwitchPasses = updates.SwitchPasses;
		SimulationStress.PreviousScheduledPasses = updates.ScheduledPasses;
		ai().script_engine().StartScriptCoverage();
		SimulationStress.ScriptCoverageStarted = true;
		if (!ViewerPatrolSoakDetail::CheckActionOwnership(*g_actor))
		{
			FinishSimulationStressTest(false, "shared patrol ownership validation failed");
			return;
		}
		++SimulationStress.Counters.OwnershipChecks;
		if (!StartScriptedJobs())
		{
			FinishSimulationStressTest(false, "stock patrol or smart-cover job activation failed");
			return;
		}
		for (const auto& [id, object] : ai().alife().objects().objects())
		{
			if (object == nullptr || object->cast_smart_zone() == nullptr)
				continue;
			const IGameGraph& graph = ai().game_graph();
			if (object->m_tGraphID == GameGraph::_GRAPH_ID(-1) || object->m_tGraphID >= graph.header().vertex_count() || graph.vertex(object->m_tGraphID)->level_id() != ai().level_graph().level_id())
				continue;
			if (SimulationStress.SmartTerrainCount >= SViewerSimulationStressState::MaxSmartTerrains)
			{
				FinishSimulationStressTest(false, "the current level exceeds the explicit smart terrain capacity");
				return;
			}
			SimulationStress.SmartTerrains[SimulationStress.SmartTerrainCount++] = id;
		}
		if (SimulationStress.SmartTerrainCount == 0)
		{
			FinishSimulationStressTest(false, "no smart terrains were found in the current level");
			return;
		}
		if (SimulationStress.ResumeRequested)
		{
			const u64 elapsed = ViewerSimulationStressDetail::ElapsedVirtual(SimulationStress);
			SimulationStress.VisitedZones = std::min(static_cast<u64>(SimulationStress.SmartTerrainCount), elapsed * SimulationStress.SmartTerrainCount / SimulationStress.TargetVirtualMs);
			SimulationStress.CurrentZone = SimulationStress.VisitedZones == 0 ? u32(-1) : SimulationStress.VisitedZones - 1;
		}
		SimulationStress.Stage = SViewerSimulationStressState::EStage::ScriptedJobs;
		Msg("* [simulation-stress] prepared %u smart terrains", SimulationStress.SmartTerrainCount);
		return;
	}

	if (SimulationStress.Stage == SViewerSimulationStressState::EStage::ScriptedJobs)
	{
		ViewerSimulationStressDetail::AccumulateRuntime(SimulationStress);
		if (SimulationStress.Counters.ScriptErrors != 0)
		{
			FinishSimulationStressTest(false, "Lua reported a runtime error during the scripted-job probe");
			return;
		}
		ViewerPatrolSoakDetail::MoveActor(SimulationStress.JobAnchor);
		if (++SimulationStress.JobWaitTicks % 60 == 0)
		{
			ValidateSimulationStressObjects();
			if (!SimulationStress.Active)
				return;
		}
		CObject* object = Level().Objects.net_Find(SimulationStress.JobNpcId);
		CAI_Stalker* stalker = object != nullptr ? object->cast_stalker() : nullptr;
		CSE_ALifeDynamicObject* serverObject = ViewerPatrolSoakDetail::ServerObject(SimulationStress.JobNpcId);
		const CSE_ALifeCreatureAbstract* serverCreature = stalker == nullptr && serverObject != nullptr ? smart_cast<CSE_ALifeCreatureAbstract*>(serverObject) : nullptr;
		const bool serverDead = serverCreature != nullptr && !serverCreature->g_Alive();
		if ((stalker != nullptr && !stalker->g_Alive()) || serverDead)
		{
			if (SimulationStress.JobRetryCount >= 3)
			{
				FinishSimulationStressTest(false, "three scripted-job probes were interrupted by NPC deaths");
				return;
			}
			++SimulationStress.JobRetryCount;
			if (!RestoreScriptedJobs())
			{
				FinishSimulationStressTest(false, "metadata for a dead probe NPC could not be restored");
				return;
			}
			SimulationStress.JobWaitTicks = 0;
			if (!StartScriptedJobs())
			{
				FinishSimulationStressTest(false, "a replacement smart-cover probe could not be activated");
				return;
			}
			Msg("* [simulation-stress] replacement probe %u/3 assigned to NPC %u", SimulationStress.JobRetryCount, SimulationStress.JobNpcId);
			return;
		}
		if (stalker == nullptr && serverObject != nullptr && !serverObject->m_bOnline)
		{
			if (SimulationStress.JobOfflineRetryCount >= 3)
			{
				FinishSimulationStressTest(false, "three scripted-job probes could not recover the NPC from an ordinary offline transition");
				return;
			}
			++SimulationStress.JobOfflineRetryCount;
			SimulationStress.ResumeProbeAfterRestore = true;
			ViewerSimulationStressDetail::LogScriptedJobState(SimulationStress, "offline-probe");
			if (!RestoreScriptedJobs())
			{
				FinishSimulationStressTest(false, "the offline probe NPC could not be restored");
				return;
			}
			return;
		}
		if (SimulationStress.JobWaitTicks % 300 == 0)
			ViewerSimulationStressDetail::LogScriptedJobState(SimulationStress, "cover-wait");
		if (stalker != nullptr && SimulationStress.JobWaitTicks % 300 == 0)
		{
			const auto& target = stalker->movement().target_params();
			const smart_cover::cover* cover = target.cover();
			const Fvector& position = stalker->Position();
			Msg("* [simulation-stress] cover wait: npc=%u position=(%.2f,%.2f,%.2f) target='%s' loophole='%s' resolved=%d distance=%.2f path-completed=%d detail-actual=%d detail-completed=%d script-control=%d", stalker->ID(), position.x, position.y, position.z,
				target.cover_id().c_str(), target.cover_loophole() != nullptr ? target.cover_loophole()->id().c_str() : "<none>", cover != nullptr,
				cover != nullptr ? position.distance_to(cover->object().Position()) : -1.f, stalker->movement().path_completed(), stalker->movement().detail().actual(), stalker->movement().detail().completed(position), stalker->GetScriptControl());
		}
		if (stalker != nullptr && stalker->movement().in_smart_cover())
		{
			ValidateSimulationStressObjects();
			if (!SimulationStress.Active)
				return;
			SimulationStress.Stage = SimulationStress.Mode == SViewerSimulationStressState::EMode::Endurance ? SViewerSimulationStressState::EStage::EnduranceCoverage : SViewerSimulationStressState::EStage::Run;
			Msg("* [simulation-stress] NPC %u entered smart cover after %u ticks", SimulationStress.JobNpcId, SimulationStress.JobWaitTicks);
			return;
		}
		if (SimulationStress.JobWaitTicks >= 1800)
		{
			FinishSimulationStressTest(false, "the selected NPC did not enter smart cover within the bounded probe interval");
			return;
		}
		return;
	}

	if (SimulationStress.Stage == SViewerSimulationStressState::EStage::EnduranceCoverage)
	{
		if (TickEnduranceCoverage())
		{
			if (!SimulationStress.ResumeRequested && !SimulationStress.CoverageDeathCallbackObserved)
			{
				FinishSimulationStressTest(false, "endurance coverage completed without the required stock snork death callback");
				return;
			}
			SimulationStress.Stage = SViewerSimulationStressState::EStage::Run;
			SimulationStress.LastCheckpointWall = ViewerSimulationStressDetail::ElapsedWall(SimulationStress);
		}
		return;
	}

	ViewerSimulationStressDetail::AccumulateRuntime(SimulationStress);
	if (SimulationStress.Counters.ScriptErrors != 0)
	{
		FinishSimulationStressTest(false, "Lua reported a runtime error");
		return;
	}
	const u64 virtualElapsed = ViewerSimulationStressDetail::ElapsedVirtual(SimulationStress);
	const u64 deviceElapsed = ViewerSimulationStressDetail::ElapsedDevice(SimulationStress);
	const u64 clockDifference = virtualElapsed > deviceElapsed ? virtualElapsed - deviceElapsed : deviceElapsed - virtualElapsed;
	if (clockDifference > 60000)
	{
		FinishSimulationStressTest(false, "ALife and device clocks diverged by more than one virtual minute");
		return;
	}
	if (++SimulationStress.ValidationCountdown >= 120)
	{
		SimulationStress.ValidationCountdown = 0;
		ValidateSimulationStressObjects();
		if (!SimulationStress.Active)
			return;
	}

	if (SimulationStress.PendingSaveName[0] != 0)
	{
		WriteSimulationStressCheckpoint();
		if (!SimulationStress.Active)
			return;
		if (SimulationStress.PendingSaveName[0] != 0 && ++SimulationStress.CheckpointPendingTicks > 600)
		{
			FinishSimulationStressTest(false, "a rotating save checkpoint did not become valid");
			return;
		}
	}
	else if (ViewerSimulationStressDetail::ElapsedWall(SimulationStress) - SimulationStress.LastCheckpointWall >= ViewerSimulationStressDetail::CheckpointIntervalMs)
	{
		if (!RestoreScriptedJobs())
		{
			FinishSimulationStressTest(false, "the original NPC job could not be restored before a checkpoint");
			return;
		}
		if (SimulationStress.RestorePending)
			return;
		SimulationStress.ResumeJobsAfterCheckpoint = SimulationStress.CheckpointIndex == 0;
		xr_strcpy(SimulationStress.PendingSaveName, (SimulationStress.CheckpointIndex & 1) == 0 ? "simulation_stress_a" : "simulation_stress_b");
		string128 command;
		xr_sprintf(command, "save %s", SimulationStress.PendingSaveName);
		Console->Execute(command);
		SimulationStress.CheckpointPendingTicks = 0;
	}

	const u32 zone = std::min(static_cast<u64>(SimulationStress.SmartTerrainCount - 1), virtualElapsed * SimulationStress.SmartTerrainCount / SimulationStress.TargetVirtualMs);
	if (zone != SimulationStress.CurrentZone)
	{
		SimulationStress.CurrentZone = zone;
		SimulationStress.VisitedZones = std::max(SimulationStress.VisitedZones, zone + 1);
		const ALife::_OBJECT_ID id = SimulationStress.SmartTerrains[zone];
		CSE_ALifeDynamicObject* smart = ViewerPatrolSoakDetail::ServerObject(id);
		if (smart == nullptr)
		{
			FinishSimulationStressTest(false, "a recorded smart terrain disappeared");
			return;
		}
		ViewerPatrolSoakDetail::MoveActor(smart->o_Position);
		const xr_shared_ptr<const CPatrolPath> retained = ai().patrol_paths().shared_path(ViewerPatrolSoakDetail::SnorkPathName(), true);
		if (retained == nullptr || !ViewerPatrolSoakDetail::CyclePatrolStorage(retained))
		{
			FinishSimulationStressTest(false, "patrol storage reload failed with live NPCs");
			return;
		}
		++SimulationStress.Counters.StorageReloads;
		Msg("* [simulation-stress] zone %u/%u '%s' virtual=%llu ms wall=%llu ms", zone + 1, SimulationStress.SmartTerrainCount, ViewerPatrolSoakDetail::SmartTerrainName(smart),
			static_cast<unsigned long long>(virtualElapsed), static_cast<unsigned long long>(ViewerSimulationStressDetail::ElapsedWall(SimulationStress)));
	}

	if (!SimulationStress.SnorkChecked)
	{
		if (CSnork* snork = ViewerPatrolSoakDetail::FindSnorkOnPath(false))
		{
			if (!ViewerPatrolSoakDetail::CheckServerOwnership(*snork))
			{
				FinishSimulationStressTest(false, "server patrol ownership validation failed");
				return;
			}
			SimulationStress.SnorkChecked = true;
			++SimulationStress.Counters.OwnershipChecks;
			Msg("* [simulation-stress] stock snork ownership passed: id=%u", snork->ID());
		}
	}

	if (virtualElapsed < SimulationStress.TargetVirtualMs)
		return;
	if (SimulationStress.VisitedZones != SimulationStress.SmartTerrainCount || !SimulationStress.SnorkChecked || SimulationStress.RequiredModuleMask != ViewerSimulationStressDetail::FullModuleMask() ||
		SimulationStress.Counters.Online + SimulationStress.Counters.Offline == 0 || SimulationStress.Counters.PatrolAttached == 0 || SimulationStress.Counters.SmartCoverObservations == 0 ||
		SimulationStress.Counters.CombatObservations == 0 || SimulationStress.Counters.ExplicitJobObservations == 0 || SimulationStress.Counters.StorageReloads == 0)
	{
		FinishSimulationStressTest(false, "one or more mandatory simulation criteria are incomplete");
		return;
	}
	FinishSimulationStressTest(true, "all virtual-time, ownership, Lua, job, combat and online/offline checks passed");
}
#endif
