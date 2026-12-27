#pragma once

class IRHISurface;
class IRHIShaderResourceView;

namespace ImUtils::Viewer
{
class CViewerSession;
struct SViewerPreset;
enum class EViewerEditorKind : u8;

struct SViewerSavedScene
{
	xr_string Name;
	string_path Scene = {};
	string_path History = {};
	string_path Preview = {};
};

class CViewerSceneStorage
{
public:
	~CViewerSceneStorage();
	void Refresh(const char* folder);
	bool Empty() const { return Scenes.empty(); }
	void DrawOpenModal(CViewerSession& session);
	void Open() { OpenRequested = true; }
	bool PreviewReadyForTest() const { return PreviewView != nullptr; }

	static const char* Folder(EViewerEditorKind kind);
	static bool HasScenes(EViewerEditorKind kind);
	static bool ReadPreset(const char* path, SViewerPreset& preset, u32 expectedKind);
	static bool Load(const char* path, u32 expectedKind, CMemoryWriter& state, xr_string& history, u64& cursor);
	static bool Save(CViewerSession& session, const char* folder, const char* name, const CMemoryWriter& state, class CViewerEditorHistory& history);

private:
	void ReleasePreview();
	void Select(const SViewerSavedScene& scene);

	xr_vector<SViewerSavedScene> Scenes;
	xr_string Selected;
	IRHISurface* PreviewSurface = nullptr;
	IRHIShaderResourceView* PreviewView = nullptr;
	bool OpenRequested = false;
};
} // namespace ImUtils::Viewer
