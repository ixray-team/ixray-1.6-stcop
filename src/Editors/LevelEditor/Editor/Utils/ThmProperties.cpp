#include "stdafx.h"
#include "ThmProperties.h"

CUIThmProperties::CUIThmProperties()
{
	bOpen = false;
}

void CUIThmProperties::Load(const xr_path& File)
{
	mProps.ClearProperties();
	ThmPtr.reset();
	FileName = File.xstring();

	ECustomThumbnail::THMType FileType;
	{
		auto Reader = FS.rg_open(FileName.c_str());
		if (!Reader || Reader->find_chunk(THM_CHUNK_TYPE) != sizeof(u32))
		{
			Msg("! Cannot read thumbnail type: %s", FileName.c_str());
			return;
		}
		FileType = static_cast<ECustomThumbnail::THMType>(Reader->r_u32());
		if (FileType == ECustomThumbnail::ETObject && EGroupThumbnail::IsGroupFile(*Reader))
		{
			FileType = ECustomThumbnail::ETGroup;
		}
	}

	PropItemVec Vec;
	auto LoadThumbnail = [&]<class T>(T* Thumbnail)
	{
		ThmPtr.reset(Thumbnail);
		if (!Thumbnail->Load(FileName.c_str(), ""))
		{
			Msg("! Cannot load thumbnail: %s", FileName.c_str());
			ThmPtr.reset();
			return;
		}

		if constexpr (std::is_same_v<T, ETextureThumbnail>)
		{
			Thumbnail->FillProp(Vec, &CUIThmProperties::OnPropChange);
		}
		else
		{
			Thumbnail->FillProp(Vec);
		}
	};

	switch (FileType)
	{
	case ECustomThumbnail::ETGroup:
		LoadThumbnail(new EGroupThumbnail(FileName.c_str(), false));
		break;
	case ECustomThumbnail::ETObject:
		LoadThumbnail(new EObjectThumbnail(FileName.c_str(), false));
		break;
	case ECustomThumbnail::ETSound:
		LoadThumbnail(new ESoundThumbnail(FileName.c_str(), false, true));
		break;
	case ECustomThumbnail::ETTexture:
		LoadThumbnail(new ETextureThumbnail(FileName.c_str(), false));
		break;
	default:
		Msg("! Unsupported thumbnail type: %s", FileName.c_str());
		return;
	}

	mProps.AssignItems(Vec);
}

void CUIThmProperties::Show()
{
	bOpen = ThmPtr != nullptr;
	if (!bOpen)
	{
		return;
	}
	ImGui::SetWindowFocus("Thumbnail View");
}

void CUIThmProperties::Draw()
{
	if (!bOpen)
		return;

	BeginDraw();

	if (ImGui::Begin("Thumbnail View", &bOpen))
	{
		ImGui::TextUnformatted(FileName.c_str());
		ImGui::Separator();

		ImVec2 WndSize = ImGui::GetWindowSize();
		WndSize.y -= 100;
		if (ImGui::BeginChild("#TVHelper", WndSize))
		{
			mProps.Draw();
		}
		ImGui::EndChild();
		ImGui::Separator();

		if (ImGui::Button("Save"))
		{
			ThmPtr->Save(0, "");
			FS.set_file_age(FileName.c_str(), xr_chrono_to_time_t(std::chrono::system_clock::now()));
		}
	}
	ImGui::End();

	EndDraw();
}

void CUIThmProperties::OnPropChange(PropValue* prop)
{
}
