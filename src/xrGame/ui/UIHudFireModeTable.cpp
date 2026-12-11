#include "StdAfx.h"
#include "UIHudFireModeTable.h"

#include "../../xrUI/xrUIXmlParser.h"

namespace HudFireMode
{
	constexpr const char* SettingsSection = "hud_fire_modes";

	SHudFireMode Parse(const shared_str& Code)
	{
		SHudFireMode Mode;
		if (!Code.size())
		{
			return Mode;
		}

		const char* Text = Code.c_str();
		if (xr_strcmp(Text, GrenadeLauncherCode) == 0)
		{
			Mode.Kind = EHudFireModeKind::GrenadeLauncher;
			return Mode;
		}
		if (Text[0] == 'A' || Text[0] == 'a')
		{
			Mode.Kind = EHudFireModeKind::Auto;
			return Mode;
		}

		const int Count = atoi(Text);
		if (Count == 1)
		{
			Mode.Kind = EHudFireModeKind::Single;
		}
		else if (Count > 1)
		{
			Mode.Kind = EHudFireModeKind::Burst;
			Mode.BurstSize = Count;
		}
		else if (Count < 0)
		{
			Mode.Kind = EHudFireModeKind::Auto;
		}
		return Mode;
	}

	void FormatCode(s8 Mode, string16& OutCode)
	{
		if (Mode < 0)
		{
			xr_strcpy(OutCode, "A");
			return;
		}
		xr_sprintf(OutCode, "%d", int(Mode));
	}

	void ReadAliases(CUIXml& Xml, XML_NODE* FireModeNode, const char* NodeName, const char* ValueAttrib, bool Overwrite, xr_map<shared_str, shared_str>& OutAliases)
	{
		const int Count = Xml.GetNodesNum(FireModeNode, NodeName);
		for (int Index = 0; Index < Count; ++Index)
		{
			XML_NODE* AliasNode = Xml.NavigateToNode(FireModeNode, NodeName, Index);
			if (!AliasNode)
			{
				continue;
			}

			const shared_str Code = Xml.ReadAttrib(AliasNode, "text", "");
			const shared_str Value = Xml.ReadAttrib(AliasNode, ValueAttrib, "");
			if (Code.size() && Value.size() && (Overwrite || OutAliases.find(Code) == OutAliases.end()))
			{
				OutAliases[Code] = Value;
			}
		}
	}
} // namespace HudFireMode

void CUIHudFireModeTable::LoadFromXml(CUIXml& Xml, XML_NODE* FireModeNode)
{
	IconAliases.clear();
	LabelAliases.clear();
	UseSettings = pSettings->section_exist(HudFireMode::SettingsSection);

	if (FireModeNode)
	{
		HudFireMode::ReadAliases(Xml, FireModeNode, "mode_mapping", "icon", true, IconAliases);
		HudFireMode::ReadAliases(Xml, FireModeNode, "mode_label", "st", true, LabelAliases);
		HudFireMode::ReadAliases(Xml, FireModeNode, "mode_mapping", "st", false, LabelAliases);
	}

	if (UseSettings)
	{
		return;
	}

	if (IconAliases.empty())
	{
		IconAliases["1"] = "icon_fmode_single";
		IconAliases["a"] = "icon_fmode_auto";
		IconAliases["A"] = "icon_fmode_auto";
		IconAliases["2"] = "icon_fmode_2burst";
		IconAliases["3"] = "icon_fmode_3burst";
	}

	if (LabelAliases.empty())
	{
		LabelAliases["1"] = "ui_fire_mode_single";
		LabelAliases["a"] = "ui_fire_mode_auto";
		LabelAliases["A"] = "ui_fire_mode_auto";
		LabelAliases["2"] = "ui_fire_mode_burst_2";
		LabelAliases["3"] = "ui_fire_mode_burst_3";
	}
}

bool CUIHudFireModeTable::FindIcon(const shared_str& Code, shared_str& OutIcon) const
{
	const auto AliasIt = IconAliases.find(Code);
	if (AliasIt != IconAliases.end())
	{
		OutIcon = AliasIt->second;
		return true;
	}
	return FindInSettings(Code, 0, OutIcon);
}

bool CUIHudFireModeTable::FindLabel(const shared_str& Code, shared_str& OutLabel) const
{
	const auto AliasIt = LabelAliases.find(Code);
	if (AliasIt != LabelAliases.end() && AliasIt->second.size())
	{
		OutLabel = AliasIt->second;
		return true;
	}
	return FindInSettings(Code, 1, OutLabel);
}

bool CUIHudFireModeTable::HasGrenadeLauncher() const
{
	const shared_str Code = HudFireMode::GrenadeLauncherCode;
	if (IconAliases.find(Code) != IconAliases.end() || LabelAliases.find(Code) != LabelAliases.end())
	{
		return true;
	}
	return UseSettings && pSettings->line_exist(HudFireMode::SettingsSection, "grenade_launcher");
}

bool CUIHudFireModeTable::FindInSettings(const shared_str& Code, int Field, shared_str& OutValue) const
{
	if (!UseSettings)
	{
		return false;
	}

	const SHudFireMode Mode = HudFireMode::Parse(Code);
	string32 BurstKey = {};
	const char* Keys[2] = {};
	switch (Mode.Kind)
	{
	case EHudFireModeKind::Single:
		Keys[0] = "single";
		break;
	case EHudFireModeKind::Auto:
		Keys[0] = "auto";
		break;
	case EHudFireModeKind::GrenadeLauncher:
		Keys[0] = "grenade_launcher";
		break;
	case EHudFireModeKind::Burst:
		xr_sprintf(BurstKey, "burst_%d", Mode.BurstSize);
		Keys[0] = BurstKey;
		Keys[1] = "burst_n";
		break;
	default:
		return false;
	}

	for (const char* Key : Keys)
	{
		if (!Key || !pSettings->line_exist(HudFireMode::SettingsSection, Key))
		{
			continue;
		}

		string256 Value = {};
		_GetItem(pSettings->r_string(HudFireMode::SettingsSection, Key), Field, Value);
		if (Value[0])
		{
			OutValue = Value;
			return true;
		}
	}
	return false;
}
