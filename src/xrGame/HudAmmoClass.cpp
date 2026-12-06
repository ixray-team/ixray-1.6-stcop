#include "StdAfx.h"
#include "HudAmmoClass.h"

namespace HudAmmoClass
{
	constexpr const char* RegistrySection = "hud_ammo_classes";
	constexpr const char* ItemClassKey = "hud_ammo_class";
	constexpr const char* ClassMarkKey = "mark_texture";

	bool IsDefined()
	{
		return pSettings->section_exist(RegistrySection);
	}

	const char* FindClassSection(const char* ItemSection)
	{
		if (!ItemSection || !ItemSection[0] || !pSettings->line_exist(ItemSection, ItemClassKey))
		{
			return nullptr;
		}

		const char* ClassName = pSettings->r_string(ItemSection, ItemClassKey);
		if (!ClassName || !ClassName[0])
		{
			return nullptr;
		}

		if (!IsDefined() || !pSettings->line_exist(RegistrySection, ClassName))
		{
			Msg("! HudAmmoClass: unknown class [%s] in section [%s]", ClassName, ItemSection);
			return nullptr;
		}

		const char* ClassSection = pSettings->r_string(RegistrySection, ClassName);
		if (!ClassSection || !ClassSection[0] || !pSettings->section_exist(ClassSection))
		{
			Msg("! HudAmmoClass: class [%s] points to missing section [%s]", ClassName, ClassSection ? ClassSection : "");
			return nullptr;
		}

		return ClassSection;
	}

	SLineRef FindLine(const char* ItemSection, const char* ClassSection, const char* ItemKey, const char* ClassKey)
	{
		if (ItemSection && pSettings->line_exist(ItemSection, ItemKey))
		{
			return {ItemSection, ItemKey};
		}

		if (ClassSection && pSettings->line_exist(ClassSection, ClassKey))
		{
			return {ClassSection, ClassKey};
		}

		return {};
	}

	bool HasClassMark(const char* ClassSection)
	{
		return ClassSection && pSettings->line_exist(ClassSection, ClassMarkKey);
	}
} // namespace HudAmmoClass
