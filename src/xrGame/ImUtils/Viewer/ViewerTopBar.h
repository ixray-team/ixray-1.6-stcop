#pragma once

#include "ViewerEditor.h"

namespace ImUtils::Viewer
{
	class CViewerSession;
	struct SViewerWindowState;

	enum class EViewerShortcutAction : u8
	{
		Open,
		OpenRecent,
		Close,
		Simulate,
		Settings,
		SaveScene,
		Undo,
		Redo,
		Count,
	};

	struct SViewerShortcut
	{
		u32 Key = 0;
		u32 Modifiers = 0;
	};

	struct SViewerShortcutSet
	{
		SViewerShortcut Bindings[size_t(EViewerShortcutAction::Count)] = {};
	};

	SViewerShortcutSet DefaultViewerShortcuts();
	void TickViewerShortcuts(CViewerSession& session);
	bool ViewerShortcutConsumesKey(CViewerSession& session, u32 key);
	bool ViewerConsumesPrimaryShortcut(int key);
	void DrawViewerTopBar(CViewerSession& session);
	void SetViewerEditorVisible(EViewerEditorKind kind, bool visible);
}

namespace ImUtils::Viewer::ViewerWindowDetail
{
	void DrawSessionControls(CViewerSession& session, SViewerWindowState& ui);
	void DrawTerrainEditor(CViewerSession& session, SViewerWindowState& ui);
	void DrawResourceMaskEditor(SViewerWindowState& ui, bool sessionBusy);
	void DrawLiveToggles(CViewerSession& session);
	void DrawFreeCameraControls(CViewerSession& session);
	void DrawLightingControls(CViewerSession& session);
	void DrawOverlayControls(CViewerSession& session);
	void DrawResourceStates(CViewerSession& session);
	void DrawGpuPoolStats(CViewerSession& session);
	void DrawModeSection(CViewerSession& session);
}
