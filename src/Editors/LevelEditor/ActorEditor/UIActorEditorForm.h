#pragma once
#include "../Viewports/IViewport.h"

class CActorTools;
class UIKeyForm;
class UIActorLibrary;
class CContentView;

// Actor Editor workspace: a top bar tab with its own dock space.
// While the tab is active the global Tools is the actor tool, so the xrECore input,
// render and command hooks drive it.
class UIActorEditorForm :
	public IViewport
{
public:
	enum RenderMode
	{
		Render_Editor,
		Render_Engine
	};

	enum EAnimMode
	{
		e8bit,
		e16bit,
		e32bit
	};

	UIActorEditorForm();
	virtual ~UIActorEditorForm();

	virtual void Draw() override;
	virtual void Render() override;

	static void Create(int Tab);
	// Switches to the tab and loads the object when a file is given
	static void Open(const char* FileName = nullptr);
	// Opens a library object (name relative to $objects$, without extension) and frames it
	static void OpenLibraryObject(const char* RefName);
	// Reloads the scene instances of a library .object saved by the Actor Editor
	static void OnObjectSaved(const char* FileName);
	static void Destroy();
	static bool IsActive();
	// Actor tool while the Actor Editor tab is active, otherwise nullptr
	static CActorTools* GetActiveTool();
	// Menus of the main menu bar while the tab is active
	static void DrawMainMenu();
	// .object, .skl and .omf files dropped on the editor
	static void DropFile(const xr_string& File);

	static RenderMode GetRenderMode();
	static void SetRenderMode(bool EngineMode);
	static int GetPickMode();
	static UIKeyForm* GetKeyForm();
	static CContentView* GetContentView() { return ContentBrowser; }

private:
	// Viewport activation, with the tab
	static void OnViewActivate();
	static void OnViewDeactivate();

	void DrawRenderToolBar(ImVec2 Pos, ImVec2 Size);
	void DrawObjectTool();
	void DrawObjectItems();
	void DrawProperties();
	void DrawReferences();
	void StartReferenceSearch(const xr_string& Name);
	void SyncReferences();
	void DrawSkeletonFlag(const char* Id, const char* Icon, const char* Hint, u32 Flag, ImDrawFlags Rounding);
	void SetSmooth(ESmoothGroup Smooth);
	void SetAnim(EAnimMode Anim);

	static UIActorEditorForm* Form;
	static CContentView* ContentBrowser;

	CActorTools* Tool = nullptr;
	UIKeyForm* KeyForm = nullptr;
	UIActorLibrary* Library = nullptr;
	int PickMode = 2;
	RenderMode Mode = Render_Editor;
	EAnimMode AnimMode = e8bit;

	// Reference View: the scene is copied on the primary thread, a task matches the references
	struct SReferenceEntry
	{
		shared_str ObjectName;
		shared_str RefName;
	};
	xr_vector<SReferenceEntry> ReferenceSnapshot;
	xr_vector<u32> ReferenceMatches;
	xr_vector<shared_str> References;
	xr_string ReferenceTarget;
	xr_task_group ReferenceTask;
	std::atomic_bool ReferenceDone = true;
	bool ReferenceRunning = false;
};
