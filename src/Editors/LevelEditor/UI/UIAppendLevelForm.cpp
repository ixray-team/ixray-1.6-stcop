#include "stdafx.h"
#include "UIAppendLevelForm.h"

UIAppendLevelForm::UIAppendLevelForm()
{
}

void UIAppendLevelForm::AppendFromFile()
{
	LUI->LoaderEvent.wait();

	xr_string FileName;
	if (!EFS.GetOpenName(_maps_, FileName, false, 0, -1, "*.level"))
		return;

	if (IsUTF8(FileName.c_str()))
		FileName = Platform::UTF8_to_CP1251(FileName);
	xr_strlwr(FileName);

	// same as File > Open: keep level loading off a frame in progress
	Device.secondary_tasks.wait();
	UI->SetStatus("Appending level...");
	Scene->AppendLevel(FileName.c_str());
	UI->ResetStatus();
	ExecCommand(COMMAND_UPDATE_PROPERTIES);
	UI->RedrawScene();
}

void UIAppendLevelForm::Draw()
{
	static const char* Sides[] = { "+Z (north)", "-Z (south)", "+X (east)", "-X (west)" };

	ImGui::SetNextWindowSize({ 420.f, 0.f }, ImGuiCond_FirstUseEver);
	if (ImGui::Begin("Append Level", &bOpen, ImGuiWindowFlags_NoDocking | ImGuiWindowFlags_NoCollapse))
	{
		if (ImGui::Button("Append Level..."))
			AppendFromFile();

		ImGui::TextDisabled("Sectors and portals are not loaded with an appended level.");
		ImGui::TextDisabled("Recalculate them (Sector tool) after placing.");
		ImGui::Separator();

		if (m_Rows.size() < Scene->m_AppendedLevels.size())
			m_Rows.resize(Scene->m_AppendedLevels.size());

		for (u32 i = 0; i < Scene->m_AppendedLevels.size(); ++i)
		{
			const EScene::SAppendedLevel& L = Scene->m_AppendedLevels[i];
			SRowState& R = m_Rows[i];

			ImGui::PushID((int)i);
			string256 Header;
			xr_sprintf(Header, "%s (%d objects)###lvl", L.Name.c_str(), (int)L.Objects.size());

			if (ImGui::CollapsingHeader(Header, ImGuiTreeNodeFlags_DefaultOpen))
			{
				// place next to the scene as it was before this append
				ImGui::SetNextItemWidth(120.f);
				ImGui::Combo("Side", &R.Side, Sides, IM_ARRAYSIZE(Sides));
				ImGui::SameLine();
				ImGui::SetNextItemWidth(80.f);
				ImGui::InputFloat("Gap (m)", &R.Gap, 0.f, 0.f, "%.1f");
				ImGui::SameLine();
				if (ImGui::Button("Place"))
					Scene->PlaceAppendedLevel(i, R.Side, R.Gap);

				// fine tune
				ImGui::SetNextItemWidth(240.f);
				ImGui::InputFloat3("Offset (m)", &R.Offset.x, "%.2f");
				ImGui::SameLine();
				if (ImGui::Button("Move"))
					Scene->OffsetAppendedLevel(i, R.Offset);

				if (ImGui::Button("Select"))	{ Scene->SelectObjects(false); Scene->SelectAppendedLevel(i, true); }
				ImGui::SameLine();
				if (ImGui::Button("Deselect"))	Scene->SelectAppendedLevel(i, false);
				ImGui::SameLine();
				if (ImGui::Button("Lock"))		Scene->LockAppendedLevel(i, true);
				ImGui::SameLine();
				if (ImGui::Button("Unlock"))	Scene->LockAppendedLevel(i, false);
				ImGui::SameLine();
				if (ImGui::Button("Hide"))		Scene->ShowAppendedLevel(i, false);
				ImGui::SameLine();
				if (ImGui::Button("Show"))		Scene->ShowAppendedLevel(i, true);
			}
			ImGui::PopID();
		}
	}
	ImGui::End();
}
