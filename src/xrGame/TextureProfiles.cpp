#include "StdAfx.h"
#include "pch_script.h"
#include "GamePersistent.h"
#include "../xrEngine/device.h"
#include "../Include/xrRender/RenderDeviceRender.h"

namespace TextureProfiles
{
	static bool ValidPath(const char* Path)
	{
		return Path && *Path && *Path != '\\' && *Path != '/' && !strstr(Path, "..") &&
			!strpbrk(Path, "$:,") && xr_strlen(Path) < 240;
	}

	static xr_string Normalize(const char* Path)
	{
		xr_string Result = Path;
		std::replace(Result.begin(), Result.end(), '/', '\\');
		xr_strlwr(Result);
		if (Result.ends_with(".dds"))
		{
			Result.resize(Result.size() - 4);
		}
		return Result;
	}
}

bool CTextureProfiles::Register(const char* Id, const char* Path, int Priority)
{
	string_path FullPath;
	if (!Id || !*Id || !TextureProfiles::ValidPath(Path) || !FS.exist(FullPath, "$game_config$", Path))
	{
		return false;
	}

	auto& Entry = Groups[Id];
	if (Entry.Path != FullPath)
	{
		Entry.Selected.clear();
		Entry.Path = FullPath;
	}
	Entry.Priority = Priority;
	return true;
}

bool CTextureProfiles::Select(const char* Id, const char* Section)
{
	auto It = Groups.find(Id);
	if (It == Groups.end() || !Section)
	{
		return false;
	}

	auto& Entry = It->second;
	if (!*Section)
	{
		Entry.Selected.clear();
		return true;
	}

	CInifile Config(Entry.Path.c_str(), true, true, false);
	if (!Config.section_exist(Section))
	{
		Msg("! Texture profile %s has no section [%s]", Id, Section);
		return false;
	}

	Overrides Next;
	for (const auto& Item : Config.r_section(Section).Data)
	{
		if (!TextureProfiles::ValidPath(*Item.first) || !TextureProfiles::ValidPath(*Item.second))
		{
			Msg("! Invalid texture path in %s [%s]", Id, Section);
			return false;
		}

		auto Name = TextureProfiles::Normalize(*Item.first);
		auto Target = TextureProfiles::Normalize(*Item.second);
		string_path File;
		if (Name.empty() || Target.empty() || !FS.exist(File, "$game_textures$", Target.c_str(), ".dds"))
		{
			Msg("! Texture profile %s [%s] missing %s.dds", Id, Section, Target.c_str());
			return false;
		}
		Next[Name] = Target;
	}

	Entry.Selected.swap(Next);
	return true;
}

bool CTextureProfiles::Remove(const char* Id)
{
	return Groups.erase(Id) != 0;
}

void CTextureProfiles::Apply()
{
	// Map order breaks equal priorities deterministically, independent of script startup order.
	xr_vector<const Group*> Ordered;
	for (const auto& [Id, Entry] : Groups)
	{
		Ordered.push_back(&Entry);
	}
	std::stable_sort(Ordered.begin(), Ordered.end(), [](const Group* Left, const Group* Right)
	{
		return Left->Priority < Right->Priority;
	});

	Pending.clear();
	for (const Group* Entry : Ordered)
	{
		for (const auto& [Name, Target] : Entry->Selected)
		{
			Pending[Name] = Target;
		}
	}

	if (!Scheduled)
	{
		Scheduled = true;
		g_loading_events.push_back(LOADING_EVENT(this, &CTextureProfiles::ApplyPending));
	}
}

bool CTextureProfiles::ApplyPending()
{
	Scheduled = false;
	Device.m_pRender->ApplyTextureProfiles(Pending);
	Pending.clear();
	return true;
}

void CTextureProfiles::ScriptRegister(lua_State* L)
{
	using namespace luabind;
	module(L, "render")
	[
		def("register_texture_profile", +[](const char* Id, const char* Path) { return GamePersistent().Profiles.Register(Id, Path, 0); }),
		def("register_texture_profile", +[](const char* Id, const char* Path, int Priority) { return GamePersistent().Profiles.Register(Id, Path, Priority); }),
		def("set_texture_profile", +[](const char* Id, const char* Section) { return GamePersistent().Profiles.Select(Id, Section); }),
		def("remove_texture_profile", +[](const char* Id) { return GamePersistent().Profiles.Remove(Id); }),
		def("apply_texture_profiles", +[]() { GamePersistent().Profiles.Apply(); })
	];
}
