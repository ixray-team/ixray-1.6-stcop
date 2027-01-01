#include "StdAfx.h"
#include "ViewerEditor.h"
#include "ViewerSession.h"
#include "ViewerSceneStorage.h"
#include "../../../xrCore/FS_internal.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../../xrCore/Kernel/appinfo.h"

#include <filesystem>
#include <thread>

namespace ImUtils::Viewer
{
	namespace ViewerEditorDetail
	{
		constexpr u32 StateMagic = 0x31555658;
		constexpr u32 StateVersion = 1;
	}

	const char* CViewerEditor::HistoryFolder() const
	{
		return EditorSession != nullptr ? CViewerSceneStorage::Folder(EditorSession->ActivePreset().EditorKind) : nullptr;
	}

	bool CViewerEditor::WriteState(IWriter& state)
	{
		if (EditorSession == nullptr)
			return false;
		const SViewerState& view = EditorSession->GetState();
		state.w_u32(ViewerEditorDetail::StateMagic);
		state.w_u32(ViewerEditorDetail::StateVersion);
		state.w_fvector3(view.CamPos);
		state.w_float(view.CamYaw);
		state.w_float(view.CamPitch);
		state.w_float(view.CamSpeed);
		state.w_u8(view.FreeCamActive);
		state.w_u8(view.HasActor);
		state.w_u8(view.SimulationPaused);
		state.w_u8(view.LightingOverride);
		state.w_float(view.SunAzimuthDeg);
		state.w_float(view.SunElevationDeg);
		state.w_float(view.SunIntensity);
		state.w_float(view.AmbientIntensity);
		state.w_float(view.FogDensity);
		state.w_u32(view.RenderPassFlags.flags);
		state.w_u8(view.RenderPassOverride);
		state.w_s32(view.WireframeMode);
		state.w_s32(view.WireframeObjectId);
		state.w_u32(view.InspectorSceneFlags.flags);
		state.w_u32(view.InspectorZoneFlags.flags);
		state.w_u32(view.InspectorSkeletonFlags.flags);
		state.w_u32(view.InspectorSelectionFlags.flags);
		state.w_u32(view.InspectorTextFlags.flags);
		state.w_u64(view.InspectorSpatialMask);
		state.w_s32(view.InspectorWaypointMode);
		state.w_stringZ(view.InspectorWaypointPrefix);
		state.w_u8(view.InspectorZBuffer);
		state.w_u8(view.InspectorVisibleCurrents);
		return WriteModeState(state);
	}

	bool CViewerEditor::ReadState(IReader& state)
	{
		if (EditorSession == nullptr)
			return false;
		RestoreActor = false;
		if (state.elapsed() < 4 || state.r_u32() != ViewerEditorDetail::StateMagic)
		{
			state.seek(0);
			return ReadModeState(state);
		}
		if (state.elapsed() < 4 || state.r_u32() != ViewerEditorDetail::StateVersion)
			return false;
		SViewerState& view = EditorSession->ViewerState;
		if (state.elapsed() < 93)
			return false;
		state.r_fvector3(view.CamPos);
		view.CamYaw = state.r_float();
		view.CamPitch = state.r_float();
		view.CamSpeed = state.r_float();
		view.FreeCamActive = state.r_u8() != 0;
		RestoreActor = state.r_u8() != 0;
		view.SimulationPaused = state.r_u8() != 0;
		view.LightingOverride = state.r_u8() != 0;
		view.SunAzimuthDeg = state.r_float();
		view.SunElevationDeg = state.r_float();
		view.SunIntensity = state.r_float();
		view.AmbientIntensity = state.r_float();
		view.FogDensity = state.r_float();
		view.RenderPassFlags.flags = state.r_u32();
		view.RenderPassOverride = state.r_u8() != 0;
		view.WireframeMode = state.r_s32();
		view.WireframeObjectId = state.r_s32();
		view.InspectorSceneFlags.flags = state.r_u32();
		view.InspectorZoneFlags.flags = state.r_u32();
		view.InspectorSkeletonFlags.flags = state.r_u32();
		view.InspectorSelectionFlags.flags = state.r_u32();
		view.InspectorTextFlags.flags = state.r_u32();
		view.InspectorSpatialMask = state.r_u64();
		view.InspectorWaypointMode = state.r_s32();
		if (state.elapsed() < 3)
			return false;
		const char* text = static_cast<const char*>(state.pointer());
		if (std::find(text, text + state.elapsed(), '\0') == text + state.elapsed())
			return false;
		state.r_stringZ(view.InspectorWaypointPrefix, sizeof(view.InspectorWaypointPrefix));
		if (state.elapsed() < 2)
			return false;
		view.InspectorZBuffer = state.r_u8() != 0;
		view.InspectorVisibleCurrents = state.r_u8() != 0;
		if (!_valid(view.CamPos) || !_valid(view.CamYaw) || !_valid(view.CamPitch) || !_valid(view.CamSpeed) || view.CamSpeed <= 0.f ||
			!_valid(view.SunAzimuthDeg) || !_valid(view.SunElevationDeg) || !_valid(view.SunIntensity) || !_valid(view.AmbientIntensity) || !_valid(view.FogDensity))
			return false;
		IReader modeState(state.pointer(), state.elapsed());
		if (!ReadModeState(modeState) || !modeState.eof())
			return false;
		state.advance(modeState.tell());
		return true;
	}

	bool CViewerEditor::CanSimulate() const
	{
		return EditorSession != nullptr && EditorSession->ActivePreset().EditorKind == EViewerEditorKind::LevelSandbox;
	}

	bool CViewerEditor::EnsureActor(CViewerSession& session)
	{
		if (session.GetState().HasActor || session.ActorSpawnAttempted)
			return true;
		session.ActorSpawnAttempted = session.SpawnActorNow();
		return session.ActorSpawnAttempted;
	}

	void CViewerEditor::SetSimulating(CViewerSession& session, bool enabled)
	{
		if (enabled == SimulationActive)
			return;
		if (enabled && session.ActivePreset().EditorKind != EViewerEditorKind::LevelSandbox)
			return;
		if (enabled && !EnsureActor(session))
			return;
		if (enabled)
		{
			SimulationRestoreFreeCam = session.ViewerState.FreeCamActive;
			session.GetWindowState().SettingsOpen = false;
			session.GetWindowState().ShowScenePicker = false;
			session.ViewerState.FreeCamActive = false;
		}
		SimulationActive = enabled;
		session.ViewerState.InputCapture = enabled;
		session.GetWindowState().SimulationCursorOwned = enabled;
		if (!enabled)
			session.ViewerState.FreeCamActive = SimulationRestoreFreeCam;
		if (GImGUIManager != nullptr)
		{
			GImGUIManager->SetCaptureInputs(!enabled);
			GImGUIManager->SetExclusiveMouseCapture(enabled);
		}
		SDL_SetWindowRelativeMouseMode(g_AppInfo.Window, false);
		session.UpdateGameInput();
	}

	void CViewerCpuPool::Init(u32 bytes)
	{
		Shutdown();
		if (bytes == 0)
			return;
		Storage = xr_unique_ptr<u8[]>(static_cast<u8*>(Memory.mem_alloc(bytes)));
		Size = bytes;
	}

	void CViewerCpuPool::Shutdown()
	{
		Storage.reset();
		Size = 0;
		Used = 0;
		Peak = 0;
	}

	bool CViewerCpuPool::Resize(u32 bytes, bool allow)
	{
		if (bytes == Size)
			return true;
		if (Used != 0 || !allow)
			return false;
		Init(bytes);
		return Size == bytes;
	}

	void* CViewerCpuPool::Allocate(u32 bytes, u32 alignment)
	{
		if (bytes == 0 || Size == 0 || Used >= Size || alignment == 0 || (alignment & (alignment - 1)) != 0)
			return nullptr;
		const u32 padding = (alignment - Used % alignment) % alignment;
		if (padding > Size - Used || bytes > Size - Used - padding)
			return nullptr;
		const u32 aligned = Used + padding;
		if (aligned > Size || bytes > Size - aligned)
			return nullptr;
		Used = aligned + bytes;
		Peak = std::max(Peak, Used);
		return Storage.get() + aligned;
	}

	void CViewerEditor::Configure(SViewerPreset& preset)
	{
		if (preset.EditorKind != EViewerEditorKind::LevelSandbox)
		{
			preset.SpawnActor = false;
			preset.ArmActor = false;
			preset.Resources.set(u32(ELevelResource::Hud), false);
			preset.Resources.set(u32(ELevelResource::LevelScripts), false);
		}
		MemoryConfig = preset.Memory;
	}

	void CViewerEditor::OnEnter(CViewerSession& session)
	{
		EditorSession = &session;
		RestoreActor = false;
		SimulationActive = false;
		CpuPool.Init(MemoryConfig.CpuBytes);
		if (!HasPersistentState())
			return;
		if (!session.ActivePreset().SceneFile.empty())
		{
			xr_string historyPath;
			u64 cursor = 0;
			const bool loaded = CViewerSceneStorage::Load(session.ActivePreset().SceneFile.c_str(), u32(session.ActivePreset().EditorKind), PendingSceneState, historyPath, cursor);
			const bool opened = loaded && History.Open(historyPath.c_str(), false);
			const bool cursorValid = opened && History.SetCursor(cursor);
			Msg("* %s: scene state loaded=%d bytes=%u history='%s' opened=%d cursor=%llu valid=%d", Name(), loaded, PendingSceneState.size(), historyPath.c_str(), opened, (unsigned long long)cursor, cursorValid);
			if (cursorValid)
				return;
			Msg("! %s: cannot restore scene '%s'; starting with temporary history", Name(), session.ActivePreset().SceneFile.c_str());
			PendingSceneState.clear();
		}
		string_path path;
		const xr_string file = xr_string(HistoryFolder()) + "\\history.bin";
		FS.update_path(path, _app_data_root_, file.c_str());
		History.Open(path);
	}

	void CViewerEditor::OnSessionReady(CViewerSession& session)
	{
		if (!RestoreLatest(session))
			CommitHistory("initial state");
		if (RestoreActor && !session.ActivePreset().SpawnActorOnlyOnSimulate && !session.GetState().HasActor)
			EnsureActor(session);
		RestoreActor = false;
	}

	void CViewerEditor::OnExit(CViewerSession& session)
	{
		SetSimulating(session, false);
		CpuPool.Shutdown();
		PendingSceneState.clear();
		EditorSession = nullptr;
	}

	void CViewerEditor::Tick(CViewerSession& session)
	{
		CpuPool.Reset();
		TickEditor(session);
	}

	void CViewerEditor::CenterCamera(CViewerSession& session, const Fvector& focus, float distance, float pitch)
	{
		session.SetCameraFocus(focus, distance, pitch);
	}

	bool CViewerEditor::CommitHistory(const char* label)
	{
		if (!HasPersistentState())
			return true;
		CMemoryWriter state;
		if (!WriteState(state))
			return false;
		if (!History.Append(label, state))
		{
			Msg("! %s: history append failed for '%s' in '%s'", Name(), label, History.Path());
			return false;
		}
		return true;
	}

	bool CViewerEditor::RestoreEntry(CViewerSession& session, u64 id)
	{
#if defined(IXRAY_UNIT_TEST)
		Msg("* [editor-checks] restore entry %llu current %llu path '%s'", (unsigned long long)id, (unsigned long long)History.CurrentId(), History.Path());
#endif
		CMemoryWriter state;
		if (!History.Restore(id, state))
		{
			Msg("! %s: cannot restore history entry %llu, cursor %llu, records %u, file '%s'", Name(), (unsigned long long)id, (unsigned long long)History.CurrentId(), History.EntryCount(), History.Path());
			return false;
		}
		IReader reader(state.pointer(), state.size());
		if (!ReadState(reader) || !reader.eof())
		{
			Msg("! %s: state decode failed at history entry %llu", Name(), (unsigned long long)id);
			return false;
		}
		Restored(session);
		return History.SetCursor(id + 1);
	}

	bool CViewerEditor::RestoreLatest(CViewerSession& session)
	{
		bool restored = false;
		if (PendingSceneState.size() != 0)
		{
			IReader reader(PendingSceneState.pointer(), PendingSceneState.size());
			if (!ReadState(reader) || !reader.eof())
				return false;
			Restored(session);
			PendingSceneState.clear();
			restored = true;
		}
		else
		{
			restored = History.CurrentId() != 0 && RestoreEntry(session, History.CurrentId() - 1);
		}
		if (restored)
			session.CameraInitialized = true;
		return restored;
	}

	bool CViewerEditor::Undo(CViewerSession& session)
	{
		return History.CanUndo() && RestoreEntry(session, History.CurrentId() - 2);
	}

	bool CViewerEditor::Redo(CViewerSession& session)
	{
		return History.CanRedo() && RestoreEntry(session, History.CurrentId());
	}

	bool CViewerEditor::ApplyMemory(CViewerSession& session)
	{
		CpuPool.Reset();
		if (!CpuPool.Resize(MemoryConfig.CpuBytes, MemoryConfig.AllowCpuResize))
		{
			Msg("! %s: CPU resize rejected while allocations are outstanding or resizing is disabled", Name());
			return false;
		}
		const u32 previous = session.GpuPool.BudgetBytes();
		if (previous != MemoryConfig.GpuBytes)
		{
			if (!MemoryConfig.AllowGpuResize)
			{
				Msg("! %s: GPU resize is disabled", Name());
				return false;
			}
			CViewerGpuPool replacement;
			if (!replacement.Init(MemoryConfig.GpuBytes) || !session.RebuildRuntimeTerrainScene(replacement))
			{
				Msg("! %s: GPU reallocation failed; preserving the previous pool and terrain", Name());
				return false;
			}
			session.GpuPool.Swap(replacement);
			if (session.SceneRenderer() != nullptr)
				session.SceneRenderer()->SetRuntimeTerrainBufferAllocator(&session.GpuPool);
		}
		session.Preset.Memory = MemoryConfig;
		session.GetWindowState().Preset.Memory = MemoryConfig;
		Msg("* %s: GPU pool %u bytes; CPU scratch %u bytes", Name(), session.GpuPool.BudgetBytes(), CpuPool.Capacity());
		return true;
	}

#if defined(IXRAY_UNIT_TEST)
	bool CViewerEditor::VerifyMemoryRollbackForTest(CViewerSession& session)
	{
		if (!session.IsActive() || session.SceneRenderer() == nullptr || session.Preset.Terrain.Kind == Sandbox::ETerrainKind::PrebuiltLevel || !session.SessionTerrainScene)
			return false;
		CViewerGpuPool pool;
		u8 data[16] = {};
		const bool initialized = pool.Init(64 * 1024);
		CViewerGpuPool::SBuffer allocation = pool.CreateVertexBuffer(data, sizeof(data));
		const bool invalidRejected = initialized && allocation.IsValid() && !pool.Init(1) && pool.BudgetBytes() == 64 * 1024 && pool.VertexStats().Used == sizeof(data);
		pool.Destroy(allocation);
		pool.Shutdown();

		const Sandbox::STerrainParams originalTerrain = session.Preset.Terrain;
		const SViewerMemoryConfig originalMemory = MemoryConfig;
		const u32 originalBudget = session.GpuPool.BudgetBytes();
		const COffsetAllocator::SStats originalStats = session.GpuPool.VertexStats();
		session.Preset.Terrain.Kind = Sandbox::ETerrainKind::Analytic;
		session.Preset.Terrain.Analytic = Sandbox::EAnalyticPreset::Slope;
		session.Preset.Terrain.Size = 128.f;
		session.Preset.Terrain.Cell = 1.f;
		MemoryConfig.GpuBytes = 64 * 1024;
		MemoryConfig.AllowGpuResize = true;
		const bool rejected = !ApplyMemory(session);
		const bool preserved = rejected && session.GpuPool.BudgetBytes() == originalBudget && session.GpuPool.VertexStats().Used == originalStats.Used &&
			session.GpuPool.VertexStats().AllocationCount == originalStats.AllocationCount && session.SessionTerrainScene && session.SceneRenderer()->HasRuntimeTerrainScene();
		session.Preset.Terrain = originalTerrain;
		MemoryConfig = originalMemory;
		CpuPool.Reset();
		CpuPool.Resize(originalMemory.CpuBytes, true);
		Msg("* %s: GPU allocation rollback -> %s", Name(), invalidRejected && preserved ? "PASS" : "FAIL");
		return invalidRejected && preserved;
	}
#endif

	bool CViewerEditor::HandleRequest(CViewerSession& session, EViewerEditorCommand command, const char* argument, float value)
	{
		switch (command)
		{
		case EViewerEditorCommand::Undo:
			return Undo(session);
		case EViewerEditorCommand::Redo:
			return Redo(session);
		case EViewerEditorCommand::SelectHistory:
		{
			if (argument == nullptr || argument[0] == 0)
				return false;
			const u64 id = strtoull(argument, nullptr, 10);
			return RestoreEntry(session, id);
		}
		case EViewerEditorCommand::SaveScene:
		{
			session.RefreshStateSnapshot();
			if (!CommitHistory("save scene"))
				return false;
			session.Preset.SpawnActor = session.GetState().HasActor;
			session.GetWindowState().Preset.SpawnActor = session.Preset.SpawnActor;
			CMemoryWriter state;
			xr_string name = argument != nullptr ? argument : "";
			if (name.empty() && !session.ActivePreset().SceneFile.empty())
				name = std::filesystem::path(session.ActivePreset().SceneFile.c_str()).stem().string().c_str();
			if (name.empty())
				name = SceneName;
			return WriteState(state) && CViewerSceneStorage::Save(session, HistoryFolder(), name.c_str(), state, History);
		}
		case EViewerEditorCommand::ApplyMemory:
		{
			u32 gpuBytes = 0;
			u32 cpuBytes = 0;
			int allow = 0;
			const int fields = argument != nullptr ? sscanf(argument, "%u %u %d", &gpuBytes, &cpuBytes, &allow) : 0;
			if (fields >= 1)
				MemoryConfig.GpuBytes = clampr(gpuBytes, 64u * 1024u, 512u * 1024u * 1024u);
			if (fields >= 2)
				MemoryConfig.CpuBytes = clampr(cpuBytes, 1024u, 16u * 1024u * 1024u);
			if (fields >= 3)
			{
				MemoryConfig.AllowGpuResize = allow != 0;
				MemoryConfig.AllowCpuResize = allow != 0;
			}
			return ApplyMemory(session);
		}
		case EViewerEditorCommand::TestHistory:
#if defined(IXRAY_UNIT_TEST)
			return TestHistory(session);
#else
			return false;
#endif
		default:
			return EditorRequest(session, command, argument, value);
		}
	}

	void CViewerEditor::RenderUI(CViewerSession& session)
	{
		AssetTooltipSeen = false;
		DrawEditor(session);
		if (ImGui::CollapsingHeader("Memory"))
		{
			ImGui::InputScalar("GPU bytes", ImGuiDataType_U32, &MemoryConfig.GpuBytes);
			ImGui::InputScalar("CPU bytes", ImGuiDataType_U32, &MemoryConfig.CpuBytes);
			ImGui::Checkbox("Allow GPU reallocation", &MemoryConfig.AllowGpuResize);
			ImGui::Checkbox("Allow CPU reallocation", &MemoryConfig.AllowCpuResize);
			ImGui::Text("CPU scratch: %u / %u bytes (peak %u)", CpuPool.UsedBytes(), CpuPool.Capacity(), CpuPool.PeakBytes());
			if (ImGui::Button("Apply memory limits"))
				session.RequestEditorCommand(EViewerEditorCommand::ApplyMemory);
		}
		if (HasPersistentState() && ImGui::CollapsingHeader("Scene and history", ImGuiTreeNodeFlags_DefaultOpen))
		{
			ImGui::TextDisabled("Use File/Save scene and Actions/Undo or Redo. The complete state remains on disk.");
			ImGui::Text("Cursor: %llu / %u states. Select any entry to restore it.", (unsigned long long)History.CurrentId(), History.EntryCount());
			ImGui::SetNextItemWidth(180.f);
			ImGui::SliderInt("Visible history entries", &HistoryVisibleEntries, 5, 100);
			if (ImGui::BeginChild("HistoryEntries", ImVec2(0.f, ImGui::GetFrameHeightWithSpacing() * HistoryVisibleEntries), true, ImGuiWindowFlags_HorizontalScrollbar))
			{
				ImGuiListClipper clipper;
				clipper.Begin(History.EntryCount());
				while (clipper.Step())
				{
					for (int index = clipper.DisplayStart; index < clipper.DisplayEnd; ++index)
					{
						const SViewerHistoryEntry* entry = History.Entry(index);
						if (entry == nullptr)
							continue;
						ImGui::PushID(int(entry->Id));
						char label[96];
						xr_sprintf(label, "%llu %s", (unsigned long long)entry->Id, entry->Label);
						const bool selected = History.CurrentId() == entry->Id + 1;
						const bool restore = ImGui::Selectable(label, selected);
						session.UiProbeObserve("History entry", restore);
						if (restore && !selected)
						{
							char id[32];
							xr_sprintf(id, "%llu", (unsigned long long)entry->Id);
							session.RequestEditorCommand(EViewerEditorCommand::SelectHistory, id);
						}
						ImGui::PopID();
					}
				}
			}
			ImGui::EndChild();
			ImGui::TextDisabled("Only visible rows are drawn; full states stay on disk.\n%s", History.Path());
		}
		if (!AssetTooltipSeen && AssetTooltipWasSeen)
		{
			session.RequestEditorCommand(EViewerEditorCommand::ScenePreview, "c:");
		}
		AssetTooltipWasSeen = AssetTooltipSeen;
	}

#if defined(IXRAY_UNIT_TEST)
	bool CViewerEditor::TestHistory(CViewerSession& session)
	{
		if (!HasPersistentState() || !session.IsActive())
			return false;
		Msg("* [editor-checks] disk-history fixture begins with yaw source '%s'", History.Path());
		string_path originalPath;
		xr_strcpy(originalPath, History.Path());
		const bool originalTemporary = History.IsTemporary();
		const u64 originalCursor = History.CurrentId();
		CMemoryWriter originalState;
		if (!WriteState(originalState))
			return false;
		auto restoreState = [&]
		{
			const bool historyValid = History.Open(originalPath, originalTemporary) && History.IsTemporary() == originalTemporary && History.SetCursor(originalCursor);
			IReader reader(originalState.pointer(), originalState.size());
			const bool stateValid = ReadState(reader) && reader.eof();
			if (stateValid)
				Restored(session);
			return historyValid && stateValid;
		};
		const xr_string relative = xr_string(HistoryFolder()) + "\\history.selftest.bin";
		string_path testPath;
		FS.update_path(testPath, _app_data_root_, relative.c_str());
		bool fixtureReady = false;
		for (u32 attempt = 0; attempt < 20 && !fixtureReady; ++attempt)
		{
			std::error_code error;
			const bool regularFile = std::filesystem::is_regular_file(testPath, error);
			if (regularFile)
				std::filesystem::permissions(testPath, std::filesystem::perms::owner_all, std::filesystem::perm_options::replace, error);
			if (error && error != std::errc::no_such_file_or_directory)
				return false;
			CFileWriter fixture(testPath, EFileWriterMode::Truncate);
			fixtureReady = fixture.valid();
			if (fixtureReady)
				fixture.flush();
			else
				std::this_thread::sleep_for(std::chrono::milliseconds(5));
		}
		if (!fixtureReady)
		{
			restoreState();
			return false;
		}
		if (!History.Open(testPath))
		{
			restoreState();
			return false;
		}
		bool passed = true;
		for (u32 index = 0; index < 25; ++index)
		{
			char label[32];
			xr_sprintf(label, "test %02u", index);
			PrepareHistoryTest(session, index);
			passed &= VerifyHistoryTestState(session, index);
			passed &= CommitHistory(label);
		}
		passed &= History.EntryCount() == 25;
		u32 undone = 0;
		while (History.CanUndo())
		{
			if (!Undo(session))
			{
				Msg("! %s: undo failed at %u, cursor %llu", Name(), undone, (unsigned long long)History.CurrentId());
				passed = false;
				break;
			}
			++undone;
		}
		passed &= undone == 24 && VerifyHistoryTestState(session, 0);
		u32 redone = 0;
		while (History.CanRedo())
		{
			if (!Redo(session))
			{
				Msg("! %s: redo failed at %u, cursor %llu", Name(), redone, (unsigned long long)History.CurrentId());
				passed = false;
				break;
			}
			++redone;
		}
		passed &= redone == 24 && VerifyHistoryTestState(session, 24);
		passed &= RestoreEntry(session, 12) && VerifyHistoryTestState(session, 12) && History.CanUndo() && History.CanRedo();
		passed &= RestoreEntry(session, 24) && VerifyHistoryTestState(session, 24);
		const u64 cursor = History.CurrentId();
		History.Open(History.Path());
		passed &= History.CurrentId() == cursor && History.CanUndo();
		passed &= RestoreLatest(session) && VerifyHistoryTestState(session, 24);
		History.Discard();
		passed &= restoreState();
		Msg("* %s: 25 records, undo %u, redo %u, selectable cursor %llu -> %s", Name(), undone, redone, (unsigned long long)cursor, passed ? "PASS" : "FAIL");
		return passed;
	}
#endif
}
