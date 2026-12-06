#include "StdAfx.h"
#include "CutsceneManagerAdjust.h"
#include "CutsceneManager.h"
#include "imgui_internal.h"

void RenderCutsceneAdjust()
{
#ifndef MASTER_GOLD
	static bool EnableAdjust = false;
	CCutsceneManager& CutsceneManager = CCutsceneManager::GetInstance();
	bool& IsOpen = Engine.External.EditorStates[static_cast<u8>(EditorUI::CutsceneAdjust)];
	if (!IsOpen)
	{
		EnableAdjust = false;
		CutsceneManager.SetAdjust(false);
		return;
	}

	if (ImGui::Begin("CutsceneAdjust", &IsOpen))
	{
		ImGui::Checkbox("Enable", &EnableAdjust);
		if (EnableAdjust != CutsceneManager.GetAdjust())
		{
			CutsceneManager.SetAdjust(EnableAdjust);
		}

		if (!EnableAdjust)
		{
			ImGui::End();
			return;
		}

		if (ImGui::Button("Save"))
		{
			CutsceneManager.SaveAdjust();
		}

		ImGui::SameLine();
		if (ImGui::Button("Reset"))
		{
			CutsceneManager.ResetAdjust();
		}

		if (pSettings->section_exist("cutscenes"))
		{
			const auto& Cutscenes = pSettings->r_section("cutscenes");
			const bool PrevCapture = ImGui::GetIO().WantCaptureKeyboard;
			ImGui::GetIO().WantCaptureKeyboard = true;
			ImGui::BeginListBox("Cutscenes");
			static u64 CurrentIdx = 0;
			for (u64 i = 0; i < Cutscenes.Data.size(); ++i)
			{
				const bool Selected = CurrentIdx == i;
				if (ImGui::Selectable(Cutscenes.Data[i].first.c_str(), Selected, ImGuiSelectableFlags_SelectOnNav))
				{
					CurrentIdx = i;
				}

				if (Selected)
				{
					ImGui::SetItemDefaultFocus();
					CutsceneManager.SetAdjustSection(Cutscenes.Data[i].first);
				}
			}

			ImGui::GetIO().WantCaptureKeyboard = PrevCapture;
			ImGui::EndListBox();

			if (ImGui::TreeNodeEx("Objects"))
			{
				CutsceneManager.DrawData();
				ImGui::TreePop();
			}
		}
	}

	ImGui::End();
	if (!IsOpen)
	{
		EnableAdjust = false;
		CutsceneManager.SetAdjust(false);
	}
#endif
}
