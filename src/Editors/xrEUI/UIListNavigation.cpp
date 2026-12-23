#include "stdafx.h"
#include "UIListNavigation.h"
#include "imgui_internal.h"

int UIListNavigation::Direction()
{
	if (!ImGui::IsWindowFocused() || ImGui::IsAnyItemActive() || ImGui::GetIO().WantTextInput ||
		(ImGui::GetCurrentContext()->CurrentItemFlags & ImGuiItemFlags_Disabled))
	{
		return 0;
	}

	return int(ImGui::IsKeyPressed(ImGuiKey_DownArrow)) - int(ImGui::IsKeyPressed(ImGuiKey_UpArrow));
}

void UIListNavigation::ScrollToRow(ImVec2 Min, ImVec2 Max)
{
	ImGui::ScrollToRect(ImGui::GetCurrentWindow(), ImRect(Min, Max), ImGuiScrollFlags_KeepVisibleEdgeY | ImGuiScrollFlags_NoScrollParent);
}

bool UIListNavigation::MoveIndex(int& Index, int Count)
{
	const int Step = Direction();
	if (!Step || Count <= 0)
	{
		return false;
	}

	const int Next = Index < 0 || Index >= Count ? (Step > 0 ? 0 : Count - 1) : Index + Step;
	if (Next < 0 || Next >= Count)
	{
		return false;
	}
	Index = Next;
	return true;
}
