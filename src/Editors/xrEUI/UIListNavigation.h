#pragma once

#include "imgui.h"

namespace UIListNavigation
{
	XREUI_API int Direction();
	XREUI_API void ScrollToRow(ImVec2 Min, ImVec2 Max);
	XREUI_API bool MoveIndex(int& Index, int Count);

	// Submit rows in draw order so hidden items never participate in navigation.
	template <typename T>
	class Rows
	{
	public:
		void Begin(bool Enabled = true)
		{
			Step = Enabled ? Direction() : 0;
			Target.reset();
			Found = false;
		}

		void Add(const T& Item, bool Selected)
		{
			if (!Step || (Found && (Step < 0 || Target)))
			{
				return;
			}
			if (Selected)
			{
				Found = true;
				if (Step > 0)
				{
					Target.reset();
				}
				return;
			}
			// Before reaching the selection, retain the previous row for Up
			// or the first row for Down if the selection is outside the list.
			if (Step < 0 || !Target)
			{
				Target = Item;
				Min = ImGui::GetItemRectMin();
				Max = ImGui::GetItemRectMax();
			}
		}

		T Finish() const
		{
			if (Target)
			{
				ScrollToRow(Min, Max);
			}
			return Target.value_or(T{});
		}

	private:
		int Step = 0;
		bool Found = false;
		xr_optional<T> Target;
		ImVec2 Min, Max;
	};

	template <typename Getter>
	bool ListBox(const char* Label, int& Index, int Count, int Height, Getter GetName)
	{
		const float RowHeight = ImGui::GetTextLineHeightWithSpacing();
		const float Size = RowHeight * (Height + 0.25f) + ImGui::GetStyle().FramePadding.y * 2.f;
		if (!ImGui::BeginListBox(Label, ImVec2(0.f, Size)))
		{
			return false;
		}

		const bool Moved = MoveIndex(Index, Count);
		bool Changed = Moved;
		ImGuiListClipper Clipper;
		Clipper.Begin(Count, RowHeight);
		if (Index >= 0 && Index < Count)
		{
			Clipper.IncludeItemByIndex(Index);
		}
		while (Clipper.Step())
		{
			for (int I = Clipper.DisplayStart; I < Clipper.DisplayEnd; ++I)
			{
				ImGui::PushID(I);
				const char* Name = GetName(I);
				if (ImGui::Selectable(Name ? Name : "<unknown>", I == Index))
				{
					Index = I;
					Changed = true;
				}
				if (I == Index)
				{
					ImGui::SetItemDefaultFocus();
					if (Moved)
					{
						ScrollToRow(ImGui::GetItemRectMin(), ImGui::GetItemRectMax());
					}
				}
				ImGui::PopID();
			}
		}
		ImGui::EndListBox();
		return Changed;
	}
}
