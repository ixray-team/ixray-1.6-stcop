#pragma once

#include "ViewerEditorHistory.h"

namespace ImUtils::Viewer { class CViewerSession; class CViewerRenderer; }

namespace ImUtils::Viewer
{
	struct SViewerPreset;

	enum class EViewerEditorKind : u8
	{
		LevelSandbox,
		OgfPreview,
		ParticleEditor,
		AiEditor,
		MaterialEditor,
	};

	enum class EViewerEditorCommand : u8
	{
		Load,
		SetParameter,
		Undo,
		Redo,
		ApplyMemory,
		TestHistory,
		SelectHistory,
		SaveScene,
		Play,
		Stop,
		Save,
		Rotate,
		Reset,
		ScenePreview,
	};

	struct SViewerMemoryConfig
	{
		u32 GpuBytes = 4u * 1024u * 1024u;
		u32 CpuBytes = 64u * 1024u;
		bool AllowGpuResize = false;
		bool AllowCpuResize = false;
	};

	class CViewerCpuPool
	{
	public:
		void Init(u32 bytes);
		void Reset() { Used = 0; }
		void Shutdown();
		bool Resize(u32 bytes, bool allow);
		void* Allocate(u32 bytes, u32 alignment = 16);
		u32 Capacity() const { return Size; }
		u32 UsedBytes() const { return Used; }
		u32 PeakBytes() const { return Peak; }

	private:
		xr_unique_ptr<u8[]> Storage;
		u32 Size = 0;
		u32 Used = 0;
		u32 Peak = 0;
	};

	class IViewerMode
	{
	public:
		virtual ~IViewerMode() = default;
		virtual const char* Name() const = 0;
		virtual bool FreeCameraEnabled() const { return true; }
		virtual bool CanSimulate() const { return false; }
		virtual bool IsSimulating() const { return false; }
		virtual void SetSimulating(CViewerSession& session, bool enabled) {}
		virtual bool CanUndo() const { return false; }
		virtual bool CanRedo() const { return false; }
		virtual void Configure(SViewerPreset& preset) {}
		virtual void OnEnter(CViewerSession& session) {}
		virtual void OnExit(CViewerSession& session) {}
		virtual void OnSessionReady(CViewerSession& session) {}
		virtual void Tick(CViewerSession& session) {}
		virtual void RenderUI(CViewerSession& session) {}
		virtual void DrawTopBarActions(CViewerSession& session) {}
		virtual bool HandleRequest(CViewerSession& session, EViewerEditorCommand command, const char* argument, float value) { return false; }
	};

	class CViewerEditor : public IViewerMode
	{
	public:
		~CViewerEditor() override = default;
		void Configure(SViewerPreset& preset) override;
		void OnEnter(CViewerSession& session) override;
		void OnExit(CViewerSession& session) override;
		void OnSessionReady(CViewerSession& session) override;
		void Tick(CViewerSession& session) override;
		void RenderUI(CViewerSession& session) override;
		bool CanSimulate() const override;
		bool IsSimulating() const override { return SimulationActive; }
		void SetSimulating(CViewerSession& session, bool enabled) override;
		bool CanUndo() const override { return History.CanUndo(); }
		bool CanRedo() const override { return History.CanRedo(); }
		bool HandleRequest(CViewerSession& session, EViewerEditorCommand command, const char* argument, float value) override;
		virtual bool BeginAssetPreview(CViewerSession& session) { return false; }
		virtual void EndAssetPreview(CViewerSession& session, bool rendered) {}
		virtual CViewerRenderer* AssetPreviewRenderer() { return nullptr; }
		virtual CViewerRenderer* AssetPreviewAuxiliaryRenderer() { return nullptr; }
		virtual void BeginAssetPreviewAuxiliary(CViewerSession& session) {}
		virtual void EndAssetPreviewAuxiliary(CViewerSession& session, bool rendered) {}
		SViewerMemoryConfig MemoryConfig;
		CViewerCpuPool CpuPool;
		CViewerEditorHistory History;
#if defined(IXRAY_UNIT_TEST)
		bool CommitHistoryForTest(const char* label) { return CommitHistory(label); }
		bool VerifyMemoryRollbackForTest(CViewerSession& session);
		u32 AssetTooltipFramesForTest() const { return AssetTooltipFrames; }
#endif

	protected:
		CViewerSession* EditorSession = nullptr;
		char SceneName[64] = "scene";
		CMemoryWriter PendingSceneState;
		int HistoryVisibleEntries = 10;
		virtual const char* HistoryFolder() const;
		virtual bool HasPersistentState() const { return true; }
		bool WriteState(IWriter& state);
		bool ReadState(IReader& state);
		virtual bool WriteModeState(IWriter& state) { return true; }
		virtual bool ReadModeState(IReader& state) { return true; }
		virtual void Restored(CViewerSession& session) {}
		virtual void PrepareHistoryTest(CViewerSession& session, u32 index) {}
		virtual bool VerifyHistoryTestState(CViewerSession& session, u32 index) { return true; }
		virtual void DrawEditor(CViewerSession& session) {}
		virtual void TickEditor(CViewerSession& session) {}
		virtual bool EditorRequest(CViewerSession& session, EViewerEditorCommand command, const char* argument, float value) { return false; }
		bool CommitHistory(const char* label);
		bool RestoreEntry(CViewerSession& session, u64 id);
		bool RestoreLatest(CViewerSession& session);
		bool Undo(CViewerSession& session);
		bool Redo(CViewerSession& session);
		bool ApplyMemory(CViewerSession& session);
		bool TestHistory(CViewerSession& session);
		void CenterCamera(CViewerSession& session, const Fvector& focus, float distance, float pitch = -0.2f);
		void MarkAssetTooltip()
		{
			AssetTooltipSeen = true;
#if defined(IXRAY_UNIT_TEST)
			++AssetTooltipFrames;
#endif
		}

	private:
		bool AssetTooltipSeen = false;
		bool AssetTooltipWasSeen = false;
		bool EnsureActor(CViewerSession& session);
		bool SimulationActive = false;
		bool SimulationRestoreFreeCam = false;
		bool RestoreActor = false;
#if defined(IXRAY_UNIT_TEST)
		u32 AssetTooltipFrames = 0;
#endif
	};
}
