#include "stdafx.h"
#include "UIPropertiesForm.h"
#include "../xrEUI/IconsFontAwesome7.h"

namespace
{
	void ClearTree(UIPropertiesItem& Root)
	{
		for (UITreeItem* Child : Root.Items)
		{
			xr_delete(Child);
		}
		Root.Items.clear();
	}
}

UIPropertiesForm::UIPropertiesForm() :
	m_Root("", this), SearchRoot("", this)
{
	m_bModified = false;
	m_EditChooseValue = nullptr;
	m_EditShortcutValue = nullptr;
	m_EditTextureValue = nullptr;
	m_EditTextValueData = nullptr;
	m_Flags.zero();
}

UIPropertiesForm::~UIPropertiesForm()
{
	xr_free(m_EditTextValueData);
	ClearProperties();
}

void UIPropertiesForm::UpdateCallbacks()
{
	bool HasResult = false;

	if (m_EditChooseValue)
	{
		shared_str result;
		if (UIChooseForm::GetResult(HasResult, result))
		{
			if (HasResult)
			{
				if (m_EditChooseValue->AfterEdit<ChooseValue, shared_str>(result))
				{
					if (m_EditChooseValue->ApplyValue<ChooseValue, shared_str>(result))
					{
						Modified();
					}
				}
			}

			m_EditChooseValue = nullptr;
		}

		UIChooseForm::Update();
	}

	if (m_EditTextureValue)
	{
		shared_str result;
		if (UIChooseForm::GetResult(HasResult, result))
		{
			if (HasResult)
			{
				if (result.c_str() == nullptr)
				{
					xr_string result_as_str = "$null";
					if (m_EditTextureValue->AfterEdit<CTextValue, xr_string>(result_as_str))
					{
						if (m_EditTextureValue->ApplyValue<CTextValue, const char*>(result_as_str.c_str()))
						{
							Modified();
						}
					}
				}
				else
				{
					xr_string result_as_str = result.c_str();
					if (m_EditTextureValue->AfterEdit<CTextValue, xr_string>(result_as_str))
					{
						if (m_EditTextureValue->ApplyValue<CTextValue, const char*>(result_as_str.c_str()))
						{
							Modified();
						}
					}
				}
			}

			m_EditTextureValue = nullptr;
		}
		UIChooseForm::Update();
	}

	if (m_EditShortcutValue)
	{
		xr_shortcut result;
		if (UIKeyPressForm::GetResult(HasResult, result))
		{
			if (HasResult)
			{
				if (m_EditShortcutValue->AfterEdit<ShortcutValue, xr_shortcut>(result))
				{
					if (m_EditShortcutValue->ApplyValue<ShortcutValue, xr_shortcut>(result))
					{
						Modified();
					}
				}
			}
			m_EditShortcutValue = nullptr;
		}
	}

}
void UIPropertiesForm::Draw()
{
	if (!TreeReady)
	{
		return;
	}

	DrawComplete = false;
	
	UpdateCallbacks();

	const float BorderSize		= XRay::ImGui::GetEditorSize(XRay::ImGui::EEditorSizes::TableBorder);
	const float Padding			= XRay::ImGui::GetEditorSize(XRay::ImGui::EEditorSizes::TableTextPaddingY);
	const float ButtonPaddingX	= XRay::ImGui::GetEditorSize(XRay::ImGui::EEditorSizes::ButtonPaddingH);
	const float Icon			= XRay::ImGui::GetEditorSize(XRay::ImGui::EEditorSizes::IconSize) * 0.7f;

	ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, { BorderSize, BorderSize });
	if (!IsSearchDisabled)
	{
		const size_t TableRowHeight = XRay::ImGui::GetEditorSize(XRay::ImGui::EEditorSizes::TableRowHeight);

		ImGui::SetNextItemWidth(ImGui::GetContentRegionAvail().x - TableRowHeight);
		ImGui::PushStyleVar(ImGuiStyleVar_FrameRounding, 0.0f);
		ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, { ButtonPaddingX, Padding });
		string32 FindStr = {};
		xr_strcpy(FindStr, m_SearchText.c_str());

		if (ImGui::InputTextWithHint("##search", "Search...", FindStr, sizeof(FindStr)))
		{
			m_SearchText = FindStr;
			ClearTree(SearchRoot);
		}

		ImGui::SameLine();
		if (ImGui::Button(ICON_FA_GEAR))
		{
			ImGui::OpenPopup("MenuEdit");
		}

		if (ImGui::BeginPopup("MenuEdit"))
		{
			if (ImGui::MenuItem("Collapse All"))
			{
				m_Root.SetOpenRecursive(false);
				SearchRoot.SetOpenRecursive(false);
			}

			if (ImGui::MenuItem("Expand All"))
			{
				m_Root.SetOpenRecursive(true);
				SearchRoot.SetOpenRecursive(true);
			}

			ImGui::EndPopup();
		}

		if (GUIManager->SearchIcon)
		{
			ImVec2 IconSize = { Icon, Icon };

			ImGui::SameLine();
			ImVec2 CursorPos = ImGui::GetCursorPos();
			ImGui::SetCursorPos(ImVec2(CursorPos.x - IconSize.x - BorderSize - Padding - TableRowHeight, CursorPos.y + (TableRowHeight - Icon) / 2.f));

			ImGui::Image(GUIManager->SearchIcon, IconSize);
		}

		IsSearchActive = !m_SearchText.empty();

		ImGui::PopStyleVar(2);

		ImGui::PushStyleColor(ImGuiCol_ChildBg, XRay::ImGui::GetEditorColor(XRay::ImGui::EEditorColors::BackgroundTint).Value);
		ImGui::BeginChild("##Scroll");
		ImGui::BeginChild("##Content", { -2.f, 0.f }, ImGuiChildFlags_AutoResizeY);
	}

	static constexpr ImGuiTableFlags DefFlags = ImGuiTableFlags_BordersInner | ImGuiTableFlags_Resizable;
	ImGuiTableFlags Flags = DefFlags | (IsFitMode ? ImGuiTableFlags_SizingFixedFit : ImGuiTableFlags_Resizable);

	ImGui::PushStyleVar(ImGuiStyleVar_CellPadding, ImVec2(0, ImGui::GetStyle().CellPadding.y));

	if (ImGui::BeginTable("props", 2, Flags))
	{
		ImGui::TableSetupColumn(" Name", ImGuiTableColumnFlags_WidthFixed, 0.0f);
		ImGui::TableSetupColumn(" Prop", ImGuiTableColumnFlags_WidthStretch);
		ImGui::TableHeadersRow();

		ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, ImVec2(XRay::ImGui::GetEditorSize(XRay::ImGui::EEditorSizes::ButtonPaddingH), 0));
		ImGui::PushStyleVar(ImGuiStyleVar_FrameRounding, 0.f);
		ImGui::PushStyleVar(ImGuiStyleVar_CellPadding, ImVec2(0, 0));

		if (IsSearchActive)
		{
			DrawFilteredProperties();
		}
		else
		{
			m_Root.DrawRoot();
		}

		ImGui::PopStyleVar(3);

		ImGui::EndTable();
	}

	ImGui::PopStyleVar();
	if (!IsSearchDisabled)
	{
		ImGui::EndChild();
		ImGui::EndChild();
		ImGui::PopStyleColor();
	}
	ImGui::PopStyleVar();

	DrawComplete = true;
}

void UIPropertiesForm::ResetEnd()
{
}

void UIPropertiesForm::SetItems(PropItemVec Items)
{
	TreeTasks.wait();
	m_Items = std::move(Items);
	m_SearchText.clear();
	for (PropItem* Property : m_Items)
	{
		Property->m_Owner = this;
	}
}

void UIPropertiesForm::AssignItemsAsync(PropItemVec Items)
{
	SetItems(std::move(Items));
	if (m_Items.empty())
	{
		return;
	}

	TreeReady = false;
	TreeTasks.run([this]()
	{
		BuildTree();
		TreeReady = true;
	});
}

void UIPropertiesForm::AssignItems(PropItemVec& items)
{
	SetItems(items);
	BuildTree();
}

void UIPropertiesForm::BuildTree()
{
	// Only group property descriptors by key. Bound scene values stay on the editor thread.
	for (PropItem* Property : m_Items)
	{
		auto* Item = static_cast<UIPropertiesItem*>(m_Root.AppendItem(Property->Key()));
		VERIFY(Item);
		Item->PItem = Property;
		Item->IsTexture = Property->IsTextureItem;
	}
}

PropItem* UIPropertiesForm::FindItemOfName(shared_str name)
{
	TreeTasks.wait();
	for (PropItem* I : m_Items)
	{
		const char* key = I->Key();
		if (strrchr(key, '\\'))
		{
			key = strrchr(key, '\\') + 1;
		}
		if (name == key)
		{
			return I;
		}
	}
	return nullptr;
}

void UIPropertiesForm::ClearProperties()
{
	TreeTasks.wait();
	VERIFY(!m_EditChooseValue);
	ClearTree(m_Root);
	ClearTree(SearchRoot);
	for (PropItem* I : m_Items)
	{
		xr_delete(I);
	}
	m_Items.clear();

	m_SearchText = "";
	m_SearchText.clear();
}

PropItem* UIPropertiesForm::FindItem(const char* name)
{
	TreeTasks.wait();
	UIPropertiesItem*Item = static_cast<UIPropertiesItem *>( m_Root.FindItem(name));
	if (Item)
	{
		return Item->PItem;
	}
	return nullptr;
}

UIPropertiesItem* UIPropertiesForm::FindPropItem(const char* path)
{
	TreeTasks.wait();
	UIPropertiesItem* Item = static_cast<UIPropertiesItem*>(m_Root.FindItem(path));
	if (Item)
	{
		return Item;
	}
	return nullptr;
}

void UIPropertiesForm::DrawEditText()
{
	if (ImGui::BeginPopupContextItem("EditText", 0))
	{
		ImGui::BeginGroup();
		if (ImGui::Button("Ok"))
		{
			CTextValue* V1 = dynamic_cast<CTextValue*>(m_EditTextValue->GetFrontValue());
			if (V1)
			{
				xr_string out = m_EditTextValueData;
				if (m_EditTextValue->AfterEdit<CTextValue, xr_string>(out))
				{
					if (m_EditTextValue->ApplyValue<CTextValue, const char*>(out.c_str()))
					{
						xr_free(m_EditTextValueData);
						Modified();
						ImGui::CloseCurrentPopup();
					}
				}
			}
			else
			{
				RTextValue* V2 = dynamic_cast<RTextValue*>(m_EditTextValue->GetFrontValue());
				if (V2)
				{
					shared_str out = !IsUTF8(m_EditTextValueData) ? m_EditTextValueData : Platform::UTF8_to_CP1251(m_EditTextValueData).data();
					if (m_EditTextValue->AfterEdit<RTextValue, shared_str>(out))
					{
						if (m_EditTextValue->ApplyValue<RTextValue, shared_str>(out))
						{
							xr_free(m_EditTextValueData);
							Modified();
							ImGui::CloseCurrentPopup();
						}
						else
						{
							ImGui::CloseCurrentPopup();
						}
					}
				}
				else
				{
					STextValue* V3 = dynamic_cast<STextValue*>(m_EditTextValue->GetFrontValue());
					if (V3)
					{
						xr_string out = m_EditTextValueData;
						if (m_EditTextValue->AfterEdit<STextValue, xr_string>(out))
						{
							if (m_EditTextValue->ApplyValue<STextValue, xr_string>(out))
							{
								xr_free(m_EditTextValueData);
								Modified();
								ImGui::CloseCurrentPopup();
							}
						}
					}
					else
					{
						VERIFY(false);
					}
				}
			}
		}
		ImGui::SameLine(0);

		if (ImGui::Button("Cancel"))
		{
			xr_free(m_EditTextValueData);
			ImGui::CloseCurrentPopup();
		}
		ImGui::SameLine(0);

		if (ImGui::Button("Apply"))
		{
			CTextValue* V1 = dynamic_cast<CTextValue*>(m_EditTextValue->GetFrontValue());
			if (V1)
			{
				xr_string out = m_EditTextValueData;
				if (m_EditTextValue->AfterEdit<CTextValue, xr_string>(out))
				{
					if (m_EditTextValue->ApplyValue<CTextValue, const char*>(out.c_str()))
					{
						Modified();
					}
				}
			}
			else
			{
				RTextValue* V2 = dynamic_cast<RTextValue*>(m_EditTextValue->GetFrontValue());
				if (V2)
				{
					shared_str out = m_EditTextValueData;
					if (m_EditTextValue->AfterEdit<RTextValue, shared_str>(out))
					{
						if (m_EditTextValue->ApplyValue<RTextValue, shared_str>(out))
						{
							Modified();
						}
					}
				}
				else
				{
					STextValue* V3 = dynamic_cast<STextValue*>(m_EditTextValue->GetFrontValue());
					if (V3)
					{
						xr_string out = m_EditTextValueData;
						if (m_EditTextValue->AfterEdit<STextValue, xr_string>(out))
						{
							if (m_EditTextValue->ApplyValue<STextValue, xr_string>(out))
							{
								Modified();
							}
						}
					}
					else
					{
						VERIFY(false);
					}
				}
			}
		}ImGui::SameLine(150);

		if (ImGui::Button("Load"))
		{
			xr_string fn;
			if (EFS.GetOpenName("$import$", fn, false, NULL, 2)) 
			{
				xr_string buf;
				FS.TryLoad(fn);
				IReader* F = FS.r_open(fn.c_str());

				F->r_stringZ(buf);
				xr_free(m_EditTextValueData);
				m_EditTextValueData = xr_strdup(buf.c_str());
				m_EditTextValueDataSize = xr_strlen(m_EditTextValueData)+1;
				FS.r_close(F);
			}
		}
		
		ImGui::SameLine(0);
		if (ImGui::Button("Save"))
		{
			xr_string fn;
			if (EFS.GetSaveName("$import$", fn, NULL, 2))
			{
				CMemoryWriter F;
				F.w_stringZ(m_EditTextValueData);
				if (!F.save_to(fn.c_str()))
					Msg("!Can't save text file: %s", fn.c_str());
			}
		}
		
		ImGui::SameLine(0);
		if (ImGui::Button("Clear")) { m_EditTextValueData[0] = 0; }
		ImGui::EndGroup();

		if (m_EditTextValueData)
		{
			if (!IsUTF8(m_EditTextValueData))
			{
				xr_string CopyStr = m_EditTextValueData;
				xr_free(m_EditTextValueData);
				m_EditTextValueData = xr_strdup(Platform::ANSI_TO_UTF8(CopyStr).c_str());
				m_EditTextValueDataSize = xr_strlen(m_EditTextValueData) + 1;
			}

			auto ResizeText = [](ImGuiInputTextCallbackData* Data) -> int
			{
				auto& Form = *static_cast<UIPropertiesForm*>(Data->UserData);
				if (Data->BufSize > Form.m_EditTextValueDataSize)
				{
					Form.m_EditTextValueData = static_cast<char*>(xr_realloc(Form.m_EditTextValueData, Data->BufSize));
					Form.m_EditTextValueDataSize = Data->BufSize;
				}
				Data->Buf = Form.m_EditTextValueData;
				return 0;
			};

			if (ImGui::InputTextMultiline("##text", m_EditTextValueData, m_EditTextValueDataSize, ImVec2(500, 200),
				ImGuiInputTextFlags_CallbackResize, ResizeText, this))
			{
				const xr_string Text = Platform::UTF8_to_CP1251(m_EditTextValueData);
				xr_free(m_EditTextValueData);
				m_EditTextValueData = xr_strdup(Text.c_str());
				m_EditTextValueDataSize = xr_strlen(m_EditTextValueData) + 1;
			}
		}
		
		ImGui::EndPopup();
	}
}

void UIPropertiesForm::DrawEditGameType()
{
	if (ImGui::BeginPopupContextItem("EditGameType", 0))
	{
		R_ASSERT(m_EditGameTypeValue);

		bool test = false;
		ImGui::BeginGroup();
		{
			bool cheked = m_EditGameTypeChooser.MatchType(eGameIDSingle);
			if (ImGui::Checkbox("Single", &cheked))
			{
				m_EditGameTypeChooser.m_GameType.set(eGameIDSingle, cheked);
			}
		}
		{
			bool cheked = m_EditGameTypeChooser.MatchType(eGameIDDeathmatch);
			if (ImGui::Checkbox("DM", &cheked))
			{
				m_EditGameTypeChooser.m_GameType.set(eGameIDDeathmatch, cheked);
			}
		}
		{
			bool cheked = m_EditGameTypeChooser.MatchType(eGameIDTeamDeathmatch);
			if (ImGui::Checkbox("TDM", &cheked))
			{
				m_EditGameTypeChooser.m_GameType.set(eGameIDTeamDeathmatch, cheked);
			}
		}
		{
			bool cheked = m_EditGameTypeChooser.MatchType(eGameIDArtefactHunt);
			if (ImGui::Checkbox("ArtefactHunt", &cheked))
			{
				m_EditGameTypeChooser.m_GameType.set(eGameIDArtefactHunt, cheked);
			}
		}
		{
			bool cheked = m_EditGameTypeChooser.MatchType(eGameIDCaptureTheArtefact);
			if (ImGui::Checkbox("CTA", &cheked))
			{
				m_EditGameTypeChooser.m_GameType.set(eGameIDCaptureTheArtefact, cheked);
			}
		}
		{
			bool cheked = m_EditGameTypeChooser.MatchType(eGameIDFreeMP);
			if (ImGui::Checkbox("FMP", &cheked))
			{
				m_EditGameTypeChooser.m_GameType.set(eGameIDFreeMP, cheked);
			}

		}
		{
			bool cheked = m_EditGameTypeChooser.MatchType(eGameIDCapturePoints);
			if (ImGui::Checkbox("CP", &cheked))
			{
				m_EditGameTypeChooser.m_GameType.set(eGameIDCapturePoints, cheked);
			}

		}
		ImGui::EndGroup(); ImGui::SameLine();

		ImGui::BeginGroup();
		if (ImGui::Button("Ok", ImVec2(ImGui::GetFrameHeight() * 6, 0)))
		{
			if (m_EditGameTypeValue->AfterEdit<GameTypeValue, GameTypeChooser>(m_EditGameTypeChooser))
				if (m_EditGameTypeValue->ApplyValue<GameTypeValue, GameTypeChooser>(m_EditGameTypeChooser))
				{
					Modified();
				}
			ImGui::CloseCurrentPopup();
		}
		if (ImGui::Button("Cancel", ImVec2(ImGui::GetFrameHeight() * 6, 0)))
		{
			m_EditGameTypeValue = nullptr;
			ImGui::CloseCurrentPopup();
		}
		ImGui::EndGroup();
		ImGui::EndPopup();
	}
}

void UIPropertiesForm::DrawFilteredProperties()
{
	if (SearchRoot.Items.empty())
	{
		for (PropItem* PItem : m_Items)
		{
			if (DoesItemMatchSearch(PItem->Key()))
			{
				UIPropertiesItem* Item = static_cast<UIPropertiesItem*>(SearchRoot.AppendItem(PItem->Key()));
				VERIFY(Item);
				Item->PItem = PItem;
				Item->IsTexture = PItem->IsTextureItem;
			}
		}
	}

	SearchRoot.DrawRoot();
}

bool UIPropertiesForm::DoesItemMatchSearch(shared_str ItemName)
{
	if (!ItemName || m_SearchText.empty())
	{
		return true;
	}

	const char* key = *ItemName;
	if (strrchr(key, '\\'))
	{
		key = strrchr(key, '\\') + 1;
	}

	xr_string itemName = key;
	xr_string searchLower = m_SearchText;

	xr_strlwr(itemName);
	xr_strlwr(searchLower);

	return itemName.Contains(searchLower);
}

int UIPropertiesForm::GetVisibleItemsCount()
{
	if (!IsSearchActive)
	{
		return m_Items.size();
	}

	int Count = 0;
	for (PropItem* item : m_Items)
	{
		if (DoesItemMatchSearch(item->key))
		{
			Count++;
		}
	}
	return Count;
}
