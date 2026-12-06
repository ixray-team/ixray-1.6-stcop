#pragma once

namespace HudAmmoClass
{
	struct SLineRef
	{
		const char* Section = nullptr;
		const char* Key = nullptr;

		explicit operator bool() const
		{
			return Section != nullptr;
		}
	};

	bool IsDefined();
	const char* FindClassSection(const char* ItemSection);
	SLineRef FindLine(const char* ItemSection, const char* ClassSection, const char* ItemKey, const char* ClassKey);
	bool HasClassMark(const char* ClassSection);
} // namespace HudAmmoClass
