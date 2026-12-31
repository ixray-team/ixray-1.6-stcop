#pragma once

#if defined(IXRAY_UNIT_TEST)
#include <imgui_internal.h>
#endif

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
	template <typename F, typename P, typename O>
	void Draw(const char* title, const char* selected, F&& select, P&& preview, O&& observe, const ImVec2& listSize = ImVec2(0.f, 160.f), bool showTooltips = true)
	{
		ImGui::PushID(title);
		ImGui::SeparatorText(title);
		observe(title, false);
		if (ImGui::Button("Refresh"))
		{
			Refresh(Renderer);
		}
		ImGui::SameLine();
		ImGui::Text("%u assets", Count());
		ImGui::InputTextWithHint("Filter", "name or folder", Filter, sizeof(Filter));
		const xr_string query = AssetBrowserDetail::Lowercase(Filter);
#if defined(IXRAY_UNIT_TEST)
		if (!query.empty())
		{
			const ImVec2 Cursor = ImGui::GetCursorScreenPos();
			const ImRect& Clip = ImGui::GetCurrentWindow()->ClipRect;
			const float RowHeight = ImGui::GetFrameHeightWithSpacing();
			if (Cursor.y + RowHeight >= Clip.Max.y)
				ImGui::SetScrollY(ImGui::GetScrollY() + Cursor.y + RowHeight * 2.f - Clip.Max.y);
		}
#endif
		if (ImGui::BeginChild("AssetList", listSize, true))
		{
			auto drawEntry = [&](const SEntry& entry)
			{
				ImGui::PushID(entry.Path.c_str());
				const bool chosen = ImGui::Selectable(entry.Path.c_str(), selected != nullptr && entry.Path == selected, 0, ImVec2(ImGui::GetContentRegionAvail().x, 0.f));
				observe(entry.Path.c_str(), chosen);
				if (showTooltips && ImGui::BeginItemTooltip())
				{
					ImGui::TextDisabled("%s", entry.Path.c_str());
					if (entry.Packed)
					{
						ImGui::TextDisabled("Available through the VFS (packed or loose game data)");
					}
					preview(entry.Path.c_str());
					ImGui::EndTooltip();
				}
				else if (!showTooltips && ImGui::IsItemHovered())
				{
					preview(entry.Path.c_str());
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
		ImGui::PopID();
	}
	u32 Count() const { return static_cast<u32>(Entries.size()); }
	const char* Path(u32 index) const { return index < Entries.size() ? Entries[index].Path.c_str() : nullptr; }
#if defined(IXRAY_UNIT_TEST)
	void SetFilterForTest(const char* path) { xr_strcpy(Filter, sizeof(Filter), path != nullptr ? path : ""); }
#endif

private:
	EKind Kind = EKind::Models;
	IRender_interface* Renderer = nullptr;
	xr_vector<SEntry> Entries;
	char Filter[128] = {};
};
} // namespace ImUtils::AssetBrowser
