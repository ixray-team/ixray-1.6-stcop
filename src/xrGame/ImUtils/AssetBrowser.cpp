#include "StdAfx.h"
#include "AssetBrowser.h"
#include "../xrEngine/Render.h"

namespace ImUtils::AssetBrowser
{
namespace AssetBrowserDetail
{
xr_string Lowercase(xr_string_view text)
{
	xr_string result(text.data(), u32(text.size()));
	std::transform(result.begin(), result.end(), result.begin(), [](char value)
				   { return char(std::tolower(static_cast<unsigned char>(value))); });
	return result;
}

void AddFiles(xr_vector<SEntry>& entries, const char* root, const char* mask)
{
	FS_FileSet files;
	FS.file_list(files, root, FS_ListFiles, mask);
	for (const FS_File& file : files)
	{
		if (file.name.size() >= sizeof(string_path))
		{
			continue;
		}
		entries.push_back({file.name, (file.attrib & FS_File::flVFS) != 0});
	}
}
} // namespace AssetBrowserDetail

void CBrowser::Reset(EKind kind)
{
	Kind = kind;
	Entries.clear();
	Filter[0] = 0;
	Renderer = nullptr;
}

void CBrowser::Refresh(IRender_interface* renderer)
{
	if (renderer != nullptr)
	{
		Renderer = renderer;
	}
	Entries.clear();
	if (Kind == EKind::Models)
	{
		AssetBrowserDetail::AddFiles(Entries, _game_meshes_, "*.ogf");
	}
	else if (Kind == EKind::Textures)
	{
		AssetBrowserDetail::AddFiles(Entries, _game_textures_, "*.dds");
		for (SEntry& entry : Entries)
		{
			const char* extension = strext(entry.Path.c_str());
			if (extension != nullptr)
				entry.Path.resize(size_t(extension - entry.Path.c_str()));
		}
	}
	else if (Kind == EKind::Particles && Renderer != nullptr && Renderer->particle_library() != nullptr)
	{
		for (const shared_str& name : Renderer->particle_library()->vec_all_particles())
		{
			Entries.push_back({name.c_str(), true});
		}
	}
	else if (Kind == EKind::Shaders && Renderer != nullptr)
	{
		xr_vector<shared_str> names;
		Renderer->get_blender_names(names);
		for (const shared_str& name : names)
		{
			Entries.push_back({name.c_str(), true});
		}
	}
	std::sort(Entries.begin(), Entries.end(), [](const SEntry& left, const SEntry& right)
			  { return _stricmp(left.Path.c_str(), right.Path.c_str()) < 0; });
	Entries.erase(std::unique(Entries.begin(), Entries.end(), [](const SEntry& left, const SEntry& right)
							  { return _stricmp(left.Path.c_str(), right.Path.c_str()) == 0; }),
				  Entries.end());
}

void DrawScenePreview(const char* title, void* scene, bool available, const char* unavailable, const ImVec2& size)
{
	ImGui::SeparatorText(title);
	if (!available || scene == nullptr)
	{
		ImGui::BeginChild(title, size, true);
		ImGui::TextWrapped("%s", unavailable);
		ImGui::EndChild();
		return;
	}
	ImGui::Image(scene, size);
}
} // namespace ImUtils::AssetBrowser
