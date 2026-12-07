#pragma once
#ifndef IMGUI_API
#include <imgui.h>
#endif

struct SDL_Window;

namespace ImGui
{
	extern ENGINE_API ImFont* LightFont;
	extern ENGINE_API ImFont* RegularFont;
	extern ENGINE_API ImFont* MediumFont;
	extern ENGINE_API ImFont* BoldFont;
}

extern ENGINE_API float psImGuiScale;
extern ENGINE_API int psImGuiDockWindow;
extern ENGINE_API int psImGuiGameWindow;
// What the game's picture takes of the Game window: all of it, the largest part of a set shape, or a set size shown
// scaled into it
extern ENGINE_API int psGameViewMode;
extern ENGINE_API float psGameViewAspect;
extern ENGINE_API int psGameViewWidth;
extern ENGINE_API int psGameViewHeight;

class ENGINE_API CImGuiManager
{
private:
	using ImGuiCallback = std::function<void()>;

	struct DrawCommand
	{
		shared_str Name;
		ImGuiCallback Function;
	};

	xr_map<u32, DrawCommand> RenderFrameData;
	xr_vector<IReader*> ImGuiFontsPtr;

	bool DrawUIRender = true;
	bool CaptureInputs = false;
	bool HasPlatformWindowFocus = false;
	CTimer PlatformTimer;
	bool MouseLook = false;
	ImGuiStyle BaseStyle;
	ImGuiStyle PlainStyle;
	bool HasTheme = false;
	bool IsStyleDirty = false;
	float AppliedScale = 0.0f;
	ImVec2 MouseLookDelta = ImVec2(0.0f, 0.0f);
	u8 MouseLookSkip = 0;

public:
	ImGuiCallback PlatformInitCallback = nullptr;
	ImGuiCallback PlatformDestroyCallback = nullptr;
	ImGuiCallback PlatformNewFrameCallback = nullptr;
	ImGuiCallback HiddenCallback = nullptr;

	// What the open main tool adds to the top bar: items of File, Edit and View, its own menus after them, and
	// what stands on the bar itself
	struct ToolMenus
	{
		ImGuiCallback File = nullptr;
		ImGuiCallback Edit = nullptr;
		ImGuiCallback View = nullptr;
		ImGuiCallback Menus = nullptr;
		ImGuiCallback Bar = nullptr;
	};

	ToolMenus Tool;

	// Buttons a tool keeps at the right end of the top bar: drawn between the two calls on every frame it wants them.
	// The bar grows to the tallest strip; strips wider than the room right of the bar's own items scroll in it
	bool BeginBarStrip(const char* Id, float Height);
	void EndBarStrip();
	// A line between two groups of a strip, right of the last item
	static void BarSeparator();
	float TakeBarHeight()
	{
		const float Height = BarHeight;
		BarHeight = 0.0f;
		return Height;
	}
	// Where the bar's own items end and where the bar ends, in the bar's pixels: called after those items, before the
	// strips. Draws the strips' scrollbar from the width they took the frame before
	void SetBarSpan(float Left, float Right);
	// How much of the picture's top the top bar covers, in the picture's own pixels
	float GetBarCover() const;

public:
	CImGuiManager() = default;
	~CImGuiManager() = default;

	void InitPlatform();
	void Destroy();

	void ApplyMainViewport(ImGuiCallback RenderFunction);
	void Subscribe(shared_str Name, u32 RenderPriority, ImGuiCallback&& RenderFunction);
	void Unsubscribe(shared_str Name);
	void UnsubscribeAll();

	void Render();
	void AfterRender();
	// The two halves of Render and of AfterRender: what the tools build and what their windows are, on the thread that
	// owns the window; what is drawn of them, on the thread that owns the graphics device
	void Build();
	void Draw();
	void UpdatePlatform();
	void RenderPlatform();

	// The style every window takes from the next frame on, unscaled; null gives the engine's own back
	void SetTheme(const ImGuiStyle* Theme);

	void UpdateCapture();
	// What Alt switches: whether the tools or the game take the keyboard and the mouse
	void SetCapture(bool IsCaptured) { CaptureInputs = IsCaptured; }
	// What Ctrl+Alt switches: the tools' windows; without them the game takes the input and the whole main window
	void SetPanels(bool IsShown);
	bool IsCapturingInputs() const;
	bool IsFocused() const;
	void SetMouseLook(bool IsEnabled);
	bool IsMouseLook() const;
	bool IsButtonHeld(bool IsMiddle) const;
	void AddMouseLook(float X, float Y);
	ImVec2 TakeMouseLook();

	void NewPlatformFrame() const;

	bool IsGUIRendering() const;

	// The game's picture is a window among the tools (imgui_game_window), not the whole main window behind them
	bool IsGameViewWindow() const;
	// The mouse inside the picture, 0 to 1 a side
	ImVec2 GetGameViewMouse() const;
	// The mouse is over the picture and no tool window is over it there; the Game window itself does not count
	bool IsGameViewHovered() const;
	// The colour of the game's picture under the mouse, without the tools drawn over it
	bool ReadGameViewColor(float (&Color)[3]) const;
	// Where the picture is on the screen, in ImGui's coordinates: set by what draws it, every frame
	// The size the frame draws at for the Game window, no larger than the targets. False while the picture fills the
	// main window
	bool FitGameView(u32 MaxWidth, u32 MaxHeight, u32& Width, u32& Height) const;

	// Where the game's picture is on the screen, in ImGui's coordinates: the Game window's image, or the main
	// window's corner and the view's size. A tool that turns the mouse into a ray or draws over the picture
	// takes this, not the main viewport
	struct GameViewRect
	{
		ImVec2 Pos;
		ImVec2 Size;
	};

	GameViewRect GetGameViewRect() const { return { GameViewPos, GameViewSize }; }

	// The viewport and the OS window that show the picture: the Game window's own when it is out of the main
	// window, else the main ones. The game's keyboard focus, mouse grab and cursor warps belong to that window,
	// and what draws over the picture draws into that viewport
	ImGuiViewport* GetGameViewport() const;
	// The Game window's own list, null while the picture is not in a Game window that is shown: what is drawn into it
	// lies over the picture and under the other windows, wherever the Game window is
	ImDrawList* GetGameDrawList() const { return GameDrawList; }
	SDL_Window* GetGameWindow() const;

	// The room the Game window had for the picture when it was last drawn; zero while it is not shown
	ImVec2 GameViewRoom = ImVec2(0.0f, 0.0f);
	ImVec2 GameViewPos = ImVec2(0.0f, 0.0f);
	ImVec2 GameViewSize = ImVec2(0.0f, 0.0f);
	float BarHeight = 0.0f, BarLeft = 0.0f, BarRight = 0.0f, BarEnd = 0.0f, BarScroll = 0.0f, StripStart = 0.0f;
	ImGuiID StripId = 0;
	ImGuiID GameViewportId = 0;
	ImDrawList* GameDrawList = nullptr;
	u32 GameWindowId = 0;

public:
	static CImGuiManager& Instance();

	enum ERenderPriority
	{
		eHight = 1,
		eMedium = 24,
		eLow = 48
	};

private:
	void LoadImGuiFont(ImFont*& FontHandle, const char* Font, const float scale);
};
