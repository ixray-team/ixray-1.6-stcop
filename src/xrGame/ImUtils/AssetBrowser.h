#pragma once

class IRender_interface;

namespace ImUtils::AssetBrowser
{
namespace AssetBrowserDetail
{
xr_string Lowercase(xr_string_view text);
}

enum class EKind : u8
{
	Models,
	Particles,
	Shaders,
	Textures,
};

struct SEntry
{
	xr_string Path;
	bool Packed = false;
};

void DrawScenePreview(const char* title, void* scene, bool available, const char* unavailable, const ImVec2& size = ImVec2(240.f, 160.f));

class CBrowser
{
public:
	void Reset(EKind kind);
	void Refresh(IRender_interface* renderer);
	template <typename F>
	void Draw(const char* title, const char* selected, void* scenePreview, F&& select)
	{
		ImGui::PushID(title);
		ImGui::SeparatorText(title);
		if (ImGui::Button("Refresh"))
		{
			Refresh(Renderer);
		}
		ImGui::SameLine();
		ImGui::Text("%u assets", Count());
		ImGui::InputTextWithHint("Filter", "name or folder", Filter, sizeof(Filter));
		const xr_string query = AssetBrowserDetail::Lowercase(Filter);
		if (ImGui::BeginChild("AssetList", ImVec2(0.f, 160.f), true))
		{
			auto drawEntry = [&](const SEntry& entry)
			{
				ImGui::PushID(entry.Path.c_str());
				const bool chosen = ImGui::Selectable(entry.Path.c_str(), selected != nullptr && entry.Path == selected);
				if (ImGui::IsItemHovered() && entry.Packed)
				{
					ImGui::SetTooltip("Available through the VFS (packed or loose game data)");
				}
				if (chosen)
				{
					select(entry.Path.c_str());
				}
				ImGui::PopID();
			};
			if (query.empty())
			{
				ImGuiListClipper clipper;
				clipper.Begin(int(Entries.size()));
				while (clipper.Step())
				{
					for (int index = clipper.DisplayStart; index < clipper.DisplayEnd; ++index)
					{
						drawEntry(Entries[index]);
					}
				}
			}
			else
			{
				for (const SEntry& entry : Entries)
				{
					if (AssetBrowserDetail::Lowercase(entry.Path).find(query) != xr_string::npos)
					{
						drawEntry(entry);
					}
				}
			}
		}
		ImGui::EndChild();
		if (selected != nullptr && selected[0] != 0)
		{
			ImGui::TextWrapped("Selected: %s", selected);
		}
		DrawScenePreview("Scene preview", scenePreview, scenePreview != nullptr && selected != nullptr && selected[0] != 0, "No object is available for a scene preview.", ImVec2(240.f, 140.f));
		ImGui::PopID();
	}
	u32 Count() const { return static_cast<u32>(Entries.size()); }
	const char* Path(u32 index) const { return index < Entries.size() ? Entries[index].Path.c_str() : nullptr; }

private:
	EKind Kind = EKind::Models;
	IRender_interface* Renderer = nullptr;
	xr_vector<SEntry> Entries;
	char Filter[128] = {};
};
} // namespace ImUtils::AssetBrowser
