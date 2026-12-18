#include "xrCore.h"
#include "UiSettings.h"

#include <imgui.h>
#include <imgui_internal.h>

#include <algorithm>
#include <cstdlib>
#include <cstring>

namespace Insights
{
	void UiSettings::Add(const char* Key, bool* Value)
	{
		Item Entry = { Key };
		Entry.Bool = Value;
		Items.push_back(Entry);
	}

	void UiSettings::Add(const char* Key, int* Value)
	{
		Item Entry = { Key };
		Entry.Int = Value;
		Items.push_back(Entry);
	}

	void UiSettings::Add(const char* Key, float* Value)
	{
		Item Entry = { Key };
		Entry.Float = Value;
		Items.push_back(Entry);
	}

	float UiSettings::Read(const Item& Entry) const
	{
		if (Entry.Bool != nullptr)
		{
			return *Entry.Bool ? 1.0f : 0.0f;
		}
		if (Entry.Int != nullptr)
		{
			return float(*Entry.Int);
		}
		return *Entry.Float;
	}

	void UiSettings::Apply(const char* Key, const char* Text)
	{
		for (Item& Entry : Items)
		{
			if (strcmp(Entry.Key, Key) != 0)
			{
				continue;
			}
			if (Entry.Bool != nullptr)
			{
				*Entry.Bool = atoi(Text) != 0;
			}
			else if (Entry.Int != nullptr)
			{
				*Entry.Int = atoi(Text);
			}
			else
			{
				*Entry.Float = float(atof(Text));
			}
			Entry.Last = Read(Entry);
			return;
		}
	}

	void UiSettings::Write(ImGuiTextBuffer* Buffer) const
	{
		Buffer->appendf("[Insights][Options]\n");
		for (const Item& Entry : Items)
		{
			if (Entry.Float != nullptr)
			{
				Buffer->appendf("%s=%g\n", Entry.Key, *Entry.Float);
			}
			else
			{
				Buffer->appendf("%s=%d\n", Entry.Key, int(Read(Entry)));
			}
		}
		Buffer->append("\n");
	}

	void UiSettings::Register()
	{
		for (Item& Entry : Items)
		{
			Entry.Last = Read(Entry);
		}

		ImGuiSettingsHandler Handler;
		Handler.TypeName = "Insights";
		Handler.TypeHash = ImHashStr("Insights");
		Handler.UserData = this;
		Handler.ReadOpenFn = [](ImGuiContext*, ImGuiSettingsHandler*, const char* Name) -> void*
		{
			return strcmp(Name, "Options") == 0 ? reinterpret_cast<void*>(1) : nullptr;
		};
		Handler.ReadLineFn = [](ImGuiContext*, ImGuiSettingsHandler* Self, void*, const char* Line)
		{
			const char* Equal = strchr(Line, '=');
			if (Equal == nullptr || Equal == Line)
			{
				return;
			}
			char Key[64] = {};
			const size_t Length = std::min(size_t(Equal - Line), sizeof(Key) - 1);
			memcpy(Key, Line, Length);
			static_cast<UiSettings*>(Self->UserData)->Apply(Key, Equal + 1);
		};
		Handler.WriteAllFn = [](ImGuiContext*, ImGuiSettingsHandler* Self, ImGuiTextBuffer* Buffer)
		{
			static_cast<const UiSettings*>(Self->UserData)->Write(Buffer);
		};
		ImGui::AddSettingsHandler(&Handler);
	}

	void UiSettings::Update()
	{
		bool Changed = false;
		for (Item& Entry : Items)
		{
			const float Value = Read(Entry);
			if (Value != Entry.Last)
			{
				Entry.Last = Value;
				Changed = true;
			}
		}
		if (Changed)
		{
			ImGui::MarkIniSettingsDirty();
		}
	}
}
