#include "stdafx.h"
#include "UIListNavigation.h"
#include "ReferenceReplacer.h"

UIReferenceReplacer::UIReferenceReplacer()
{
}

UIReferenceReplacer::~UIReferenceReplacer()
{
	SceneReferences.clear();
}

void UIReferenceReplacer::Draw()
{
	if (ImGui::Begin("References Replacer", &bOpen, ImGuiWindowFlags_AlwaysAutoResize))
	{
		bool HasItemInScene = false;

		ImGui::Text("Scene References: ");
		ImGui::SetNextItemWidth(340);
		if (ImGui::BeginListBox("##Scene References"))
		{
			UIListNavigation::Rows<const xr_string*> Navigation;
			Navigation.Begin();
			for (const xr_string& Ref : SceneReferences)
			{
				if (!ReferenceFilter.empty() && !Ref.Contains(ReferenceFilter))
				{
					continue;
				}

				const bool Active = xr_stricmp(Ref.c_str(), InputFile) == 0;
				HasItemInScene |= Active;
				if (ImGui::Selectable(Ref.c_str(), Active))
				{
					xr_strcpy(InputFile, Ref.c_str());
				}
				Navigation.Add(&Ref, Active);
			}
			if (auto* Target = Navigation.Finish())
			{
				xr_strcpy(InputFile, Target->c_str());
			}

			ImGui::EndListBox();
		}

		ImGui::Text("Old: ");
		ImGui::SameLine();
		ImGui::SetNextItemWidth(302);
		if (ImGui::InputText("##inputRP", InputFile, sizeof(InputFile)))
		{
			ReferenceFilter = InputFile;
		}

		ImGui::Text("New: ");
		ImGui::SameLine();
		ImGui::SetNextItemWidth(246);
		ImGui::InputText("##OutputRP", OutputFile, sizeof(OutputFile));
		ImGui::SameLine();

		if (ImGui::Button("Select"))
		{
			UIChooseForm::SelectItem(smObject, 1, InputFile, 0, 0, 0, 0, 0);
			Selected = true;
		}

		ImGui::BeginDisabled(!HasItemInScene);
		if (ImGui::Button("Replace"))
		{
			ESceneObjectTool* ObjectToolPtr = static_cast<ESceneObjectTool*>(Scene->GetTool(OBJCLASS_SCENEOBJECT));
			for (CCustomObject* SceneObject : ObjectToolPtr->GetObjects())
			{
				CSceneObject* Object = (CSceneObject*)SceneObject;

				if (Object->m_ReferenceName == InputFile)
				{
					Object->m_ReferenceName = OutputFile;
					Object->ReferenceChange(nullptr);
				}
			}
		}
		ImGui::EndDisabled();
	}
	ImGui::End();

	if (Selected)
	{
		bool change = false;
		shared_str result;
		if (UIChooseForm::GetResult(change, result) && change)
		{
			xr_strcpy(OutputFile, *result);
			Selected = false;
		}

		UIChooseForm::Update();
	}
}

void UIReferenceReplacer::UpdateReferences()
{
	ESceneObjectTool* ObjectToolPtr = static_cast<ESceneObjectTool*>(Scene->GetTool(OBJCLASS_SCENEOBJECT));
	for (CCustomObject* SceneObject : ObjectToolPtr->GetObjects())
	{
		SceneReferences.emplace(SceneObject->RefName());
	}
}
