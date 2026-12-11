#pragma once

#include "../../xrCore/_stl_extensions.h"
#include "../../xrCore/xrstring.h"
#include "../../xrCore/FormatParsers/XML/xrXMLParser.h"

class CUIXml;

enum class EHudFireModeKind : u8
{
	None,
	Single,
	Burst,
	Auto,
	GrenadeLauncher,
};

struct SHudFireMode final
{
	EHudFireModeKind Kind = EHudFireModeKind::None;
	int BurstSize = 0;
};

namespace HudFireMode
{
	constexpr const char* GrenadeLauncherCode = "GL";

	SHudFireMode Parse(const shared_str& Code);
	void FormatCode(s8 Mode, string16& OutCode);
} // namespace HudFireMode

class CUIHudFireModeTable final
{
public:
	void LoadFromXml(CUIXml& Xml, XML_NODE* FireModeNode);

	bool FindIcon(const shared_str& Code, shared_str& OutIcon) const;
	bool FindLabel(const shared_str& Code, shared_str& OutLabel) const;
	bool HasGrenadeLauncher() const;

private:
	bool FindInSettings(const shared_str& Code, int Field, shared_str& OutValue) const;

	xr_map<shared_str, shared_str> IconAliases;
	xr_map<shared_str, shared_str> LabelAliases;
	bool UseSettings = false;
};
