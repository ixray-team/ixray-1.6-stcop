#pragma once
#include "GameFont.h"

class ENGINE_API CFontManager final :
	public pureDeviceReset
{
public:
	// Hud font
	CGameFont* pFontDI;
	CGameFont* pFontMedium;
	CGameFont* pFontSystem;
	CGameFont* pFontSystem16;
	CGameFont* pFontStat;

	xr_map<shared_str, CGameFont*> Fonts;
	xr_map<u16, shared_str> GamepadButtonMappings;

	CFontManager();
	virtual ~CFontManager();

	void InitializeFonts();

	void Render();
#if defined(IXRAY_UNIT_TEST)
	u32 PendingStringCountForTest() const;
#endif
	virtual void OnDeviceReset() override;

	CGameFont* GetFont(const shared_str& name, u32 flags = 0);
	CGameFont* CloneFont(const shared_str& name);
protected:

	shared_str FontConsoleName = "ui_font_console";
	shared_str FontMediumName = "hud_font_medium";
	shared_str FontSystem16Name = "ui_font_letterica16_russian";
	shared_str FontSystemName = "ui_font_letterica18_russian";
	shared_str FontStatName = "stat_font";
};

extern ENGINE_API CFontManager* g_FontManager;

class ENGINE_API CFontPendingQueue final
{
public:
	CFontPendingQueue() = default;
	~CFontPendingQueue() = default;
	void Reset() { Entries.clear(); }
	CFontPendingQueue(const CFontPendingQueue&) = delete;
	CFontPendingQueue& operator=(const CFontPendingQueue&) = delete;

private:
	struct SEntry
	{
		CGameFont* Font = nullptr;
		CGameFont::SPendingState Pending;
	};

	xr_vector<SEntry> Entries;
	friend class CFontPendingScope;
};

class ENGINE_API CFontPendingScope final
{
public:
	explicit CFontPendingScope(CFontManager& FontManager);
	CFontPendingScope(CFontManager& FontManager, CFontPendingQueue& Queue, bool Enabled = true);
	~CFontPendingScope();
	CFontPendingScope(const CFontPendingScope&) = delete;
	CFontPendingScope& operator=(const CFontPendingScope&) = delete;

private:
	void Save(CFontPendingQueue& Queue);
	void Restore(CFontPendingQueue& Queue);
	void Clear();

	CFontManager& Manager;
	CFontPendingQueue* ActiveQueue = nullptr;
	CFontPendingQueue Saved;
	bool Active = false;
};
