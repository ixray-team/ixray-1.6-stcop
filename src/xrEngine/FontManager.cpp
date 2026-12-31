#include "stdafx.h"
#include "FontManager.h"
#include "IGame_ObjectPool.h"
#include "../xrCore/FormatParsers/XML/xrXMLParser.h"
#include <freetype/freetype.h>
#include <freetype/ftmodapi.h>

ENGINE_API CFontManager* g_FontManager = nullptr;

u32 TextureDimension = 2048u * 2u;

CFontManager::CFontManager()
{
	PROF_EVENT("CFontManager::CFontManager");
	g_FontManager = this;

	CXml xml;
	if (xml.Load(CONFIG_PATH, UI_PATH, "ascii_mappings\\controller_mapping.xml"))
	{
		for (int i = 0; i < xml.GetNodesNum("", 0, "mapping"); i++)
		{
			u16 id = xml.ReadAttribInt("mapping", i, "ascii");
			GamepadButtonMappings[id] = xml.ReadAttrib("mapping", i, "texture_id");
		}
	}
	Device.seqDeviceReset.Add(this, REG_PRIORITY_HIGH);
	pFontDI = nullptr;
	pFontMedium = nullptr;
	pFontSystem = nullptr;
	pFontSystem16 = nullptr;
	pFontStat = nullptr;

	TextureDimension = EngineExternal().GetFontAltasSize();
}

CFontManager::~CFontManager()
{
	Device.seqDeviceReset.Remove(this);

	for (auto& fontPair : Fonts) 
	{
		xr_delete(fontPair.second);
	}
	Fonts.clear();
	GamepadButtonMappings.clear();
}

void CFontManager::InitializeFonts()
{
	PROF_EVENT("InitializeFonts");
	pFontDI = GetFont(FontConsoleName); //hud_font_di
	pFontMedium = GetFont(FontMediumName);
	pFontSystem = GetFont(FontSystemName);
	pFontSystem16 = GetFont(FontSystem16Name);
	pFontStat = GetFont(FontStatName);
}

void CFontManager::Render()
{
	for (const auto& [FontName, Font] : Fonts)
		Font->OnRender();
}

CFontPendingScope::CFontPendingScope(CFontManager& FontManager) : Manager(FontManager), Active(true)
{
	Save(Saved);
}

CFontPendingScope::CFontPendingScope(CFontManager& FontManager, CFontPendingQueue& Queue, bool Enabled) : Manager(FontManager), ActiveQueue(&Queue), Active(Enabled)
{
	if (!Active)
		return;
	Save(Saved);
	Restore(*ActiveQueue);
}

CFontPendingScope::~CFontPendingScope()
{
	if (!Active)
		return;
	if (ActiveQueue != nullptr)
		Save(*ActiveQueue);
	else
		Clear();
	Restore(Saved);
}

void CFontPendingScope::Save(CFontPendingQueue& Queue)
{
	Queue.Entries.clear();
	Queue.Entries.reserve(Manager.Fonts.size());
	for (const auto& [FontName, Font] : Manager.Fonts)
	{
		if (Font == nullptr)
			continue;
		CFontPendingQueue::SEntry& Entry = Queue.Entries.emplace_back();
		Entry.Font = Font;
		Font->DetachPending(Entry.Pending);
	}
}

void CFontPendingScope::Restore(CFontPendingQueue& Queue)
{
	for (CFontPendingQueue::SEntry& Entry : Queue.Entries)
	{
		if (Entry.Font != nullptr)
			Entry.Font->RestorePending(Entry.Pending);
	}
}

void CFontPendingScope::Clear()
{
	for (const auto& [FontName, Font] : Manager.Fonts)
	{
		if (Font != nullptr)
			Font->Clear();
	}
}

#if defined(IXRAY_UNIT_TEST)
u32 CFontManager::PendingStringCountForTest() const
{
	u32 Result = 0;
	for (const auto& [FontName, Font] : Fonts)
		Result += Font->PendingStringCountForTest();
	return Result;
}
#endif

CGameFont* CFontManager::GetFont(const shared_str& name, u32 flags /*= 0*/)
{
	VERIFY2(!IGame_ObjectPool::IsParallelLoad(), "Primary-thread work in a parallel CObject::Load: queue it with IGame_ObjectPool::RunOnPrimaryThread");
	auto FontIter = Fonts.find(name);
	if (FontIter == Fonts.end())
	{
		CGameFont* NewFont = new CGameFont(name.c_str(), flags);
		Fonts[name] = NewFont;
		return NewFont;
	}

	return FontIter->second;
}

CGameFont* CFontManager::CloneFont(const shared_str& name)
{
	auto it = Fonts.find(name);
	if (it != Fonts.end())
	{
		CGameFont* font = new CGameFont(name.c_str(), 0);
		shared_str newName;
		newName.printf("%s_cloned", name.c_str());
		Fonts[newName] = font;
		return font;
	}

	FATAL("Failed to clone font which wasn't initialized");
	return nullptr;
}

void CFontManager::OnDeviceReset()
{
	// Removed old fonts
	for (auto& [Name, Font] : Fonts)
		Font->ReInit();

	InitializeFonts();
}
