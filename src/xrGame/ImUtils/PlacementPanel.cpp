#include "StdAfx.h"
#include "pch_script.h"
#include "PlacementPanel.h"
#include "../../xrEngine/xr_input.h"
#if defined(DEBUG_DRAW) && defined(IXR_WINDOWS)
#include <imgui.h>
#endif

namespace ScriptPlacement
{
#if defined(DEBUG_DRAW) && defined(IXR_WINDOWS)
static xr_string ForDisplay(const xr_string& Input)
{
	return IsUTF8(Input.c_str()) ? Input : Platform::ANSI_TO_UTF8(Input);
}
static xr_string Text(const luabind::object& Object, const char* Field)
{
	auto Value = luabind::object_cast_nothrow<const char*>(Object[Field]);
	return Value && *Value ? *Value : "";
}

static float NumberField(const luabind::object& Object, const char* Field)
{
	auto Value = luabind::object_cast_nothrow<float>(Object[Field]);
	return Value && std::isfinite(*Value) ? *Value : 0.f;
}

#endif
// Copy all values before rendering. No Lua or world access in the draw callback.
bool Panel::Publish(const luabind::object& Data)
{
#if defined(DEBUG_DRAW) && defined(IXR_WINDOWS)
	if (Data.type() != LUA_TTABLE)
	{
		return false;
	}
	xr_vector<Row> Values;
	for (int I = 1; I <= 4096; ++I)
	{
		luabind::object Source = Data[I];
		if (Source.type() != LUA_TTABLE)
		{
			break;
		}
		Row Item;
		Item.Kind = Text(Source, "kind");
		auto Label = Text(Source, "label");
		auto Value = Text(Source, "value");
		if (Item.Kind == "item")
		{
			Item.Search = xr_strlwr_rus(Platform::UTF8_to_CP1251(ForDisplay(Label + " " + Value)));
		}
		Item.Label = ForDisplay(Label.c_str());
		Item.Value = ForDisplay(Value.c_str());
		Item.Detail = ForDisplay(Text(Source, "detail").c_str());
		Item.Number = NumberField(Source, "number");
		Item.Low = NumberField(Source, "low");
		Item.High = NumberField(Source, "high");
		Values.push_back(std::move(Item));
	}
	if (Values.empty() || !Open())
	{
		return false;
	}
	xrCriticalSectionGuard Guard(&Lock);
	Rows.swap(Values);
	Title = ForDisplay(Text(Data, "title").c_str()) + "###ObjectPlacement";
	Status = ForDisplay(Text(Data, "status").c_str());
	Prompt = ForDisplay(Text(Data, "prompt").c_str());
	Reset = ForDisplay(Text(Data, "reset").c_str());
	Shortcut = int(NumberField(Data, "key"));
	Cancel = int(NumberField(Data, "cancel"));
	if (!Visible)
	{
		Visible = true;
		Listening = 0;
		Pressed();
	}
	return true;
#else
	return false;
#endif
}

const char* Panel::Poll()
{
	xrCriticalSectionGuard Guard(&Lock);
	Delivered.swap(Event);
	Event.clear();
	return Delivered.c_str();
}

void Panel::Dismiss()
{
	Close();
	xrCriticalSectionGuard Guard(&Lock);
	Visible = false;
	Rows.clear();
	Event.clear();
	Listening = 0;
}

#if defined(DEBUG_DRAW) && defined(IXR_WINDOWS)
void Panel::Send(int Index, const char* Value)
{
	if (Event.empty())
	{
		Event = std::to_string(Index).c_str() + xr_string(" ") + Value;
	}
}

int Panel::Pressed()
{
	int Result = 0;
	for (int Key = 1; Key <= MOUSE_8; ++Key)
	{
		if (Key >= SDL_SCANCODE_COUNT && Key < MOUSE_1)
		{
			continue;
		}
		const bool Held = pInput && pInput->iGetAsyncKeyState(Key);
		if (Held && !Down[Key])
		{
			Result = Key;
		}
		Down[Key] = Held;
	}
	return Result;
}

void Panel::DrawRow(Row& Item, int Index)
{
	const char* Label = Item.Label.c_str();
	const float Width = ImGui::GetContentRegionAvail().x;
	ImGui::PushID(Index);
	if (Item.Kind == "header")
	{
		ImGui::SeparatorText(Label);
	}
	else if (Item.Kind == "text")
	{
		ImGui::TextWrapped("%s", Label);
	}
	else if (Item.Kind == "button")
	{
		if (ImGui::Button(Label))
		{
			Send(Index, "click");
		}
		if (!Item.Detail.empty())
		{
			ImGui::SameLine();
			ImGui::TextColored(ImVec4(.69f, .72f, .75f, 1.f), "%s", Item.Detail.c_str());
		}
	}
	else if (Item.Kind == "item")
	{
		const float Height = ImGui::GetTextLineHeightWithSpacing() * 2.f;
		ImGui::BeginGroup();
		ImGui::TextUnformatted(Label);
		ImGui::TextColored(ImVec4(.59f, .63f, .66f, 1.f), "%s", Item.Value.c_str());
		ImGui::EndGroup();
		if (ImGui::IsItemHovered() && !Item.Detail.empty())
		{
			ImGui::SetTooltip("%s", Item.Detail.c_str());
		}
		ImGui::SameLine(Width * .66f);
		if (ImGui::Button(Rows.front().Value.c_str(), ImVec2(Width * .145f, Height)))
		{
			Send(Index, "give");
		}
		ImGui::SameLine();
		if (ImGui::Button(Rows.front().Detail.c_str(), ImVec2(-1, Height)))
		{
			Send(Index, "place");
		}
	}
	else if (Item.Kind == "bind")
	{
		ImGui::AlignTextToFramePadding();
		ImGui::TextUnformatted(Label);
		ImGui::SameLine(Width * .49f);
		if (ImGui::Button(Listening == Index ? Prompt.c_str() : Item.Value.c_str(), ImVec2(Width * .31f, 0)))
		{
			Listening = Index;
		}
		ImGui::SameLine();
		if (ImGui::Button(Reset.c_str(), ImVec2(-1, 0)))
		{
			Listening = 0;
			Send(Index, "reset");
		}
	}
	else if (Item.Kind == "toggle")
	{
		bool Value = Item.Number != 0.f;
		if (ImGui::Checkbox(Label, &Value))
		{
			Send(Index, Value ? "1" : "0");
		}
	}
	else if (Item.Kind == "number" || Item.Kind == "time")
	{
		ImGui::AlignTextToFramePadding();
		ImGui::TextUnformatted(Label);
		ImGui::SameLine(Width * .49f);
		ImGui::SetNextItemWidth(-1);
		if (Item.Kind == "time")
		{
			int Minute = std::clamp(int(Item.Number), 0, 1439);
			string32 Clock;
			xr_sprintf(Clock, "%02d:%02d", Minute / 60, Minute % 60);
			if (ImGui::SliderInt("##time", &Minute, 0, 1439, Clock, ImGuiSliderFlags_AlwaysClamp))
			{
				Item.Number = float(Minute);
			}
		}
		else
		{
			ImGui::SliderFloat("##value", &Item.Number, Item.Low, Item.High, Item.Value == "int" ? "%.0f" : "%.2f", ImGuiSliderFlags_AlwaysClamp);
		}
		if (ImGui::IsItemDeactivatedAfterEdit())
		{
			string32 Buffer;
			xr_sprintf(Buffer, "%.3f", Item.Number);
			Send(Index, Buffer);
		}
	}
	ImGui::PopID();
}
#endif

void Panel::DrawModal()
{
#if defined(DEBUG_DRAW) && defined(IXR_WINDOWS)
	xrCriticalSectionGuard Guard(&Lock);
	if (!Visible || Rows.empty())
	{
		return;
	}
	const int Key = Pressed();
	if (Key && Listening)
	{
		if (Key != Cancel)
		{
			Send(Listening, std::to_string(Key).c_str());
		}
		Listening = 0;
	}
	else if (Key && (Key == Cancel || (Key == Shortcut && !ImGui::GetIO().WantTextInput)))
	{
		Send(0, "close");
	}

	bool Opened = true;
	const auto Screen = ImGui::GetIO().DisplaySize;
	ImGui::SetNextWindowSize(ImVec2(std::min(930.f, Screen.x * .92f), std::min(700.f, Screen.y * .9f)), ImGuiCond_FirstUseEver);
	ImGui::SetNextWindowPos(ImVec2(Screen.x * .5f, Screen.y * .5f), ImGuiCond_FirstUseEver, ImVec2(.5f, .5f));
	ImGui::SetNextWindowSizeConstraints(ImVec2(std::min(710.f, Screen.x), std::min(360.f, Screen.y)), Screen);
	if (ImGui::Begin(Title.c_str(), &Opened, ImGuiWindowFlags_NoDocking | ImGuiWindowFlags_NoCollapse))
	{
		if (ImGui::BeginTabBar("##placement_tabs"))
		{
			for (size_t I = 0; I < Rows.size();)
			{
				auto& Tab = Rows[I++];
				size_t End = I;
				while (End < Rows.size() && Rows[End].Kind != "tab")
				{
					++End;
				}
				if (Tab.Kind == "tab" && ImGui::BeginTabItem(Tab.Label.c_str()))
				{
					if (ImGui::IsItemActivated())
					{
						Listening = 0;
					}
					xr_string Needle;
					if (I < End && Rows[I].Kind == "search")
					{
						ImGui::SetNextItemWidth(-1);
						ImGui::InputTextWithHint("##find", Rows[I].Label.c_str(), Filter, sizeof(Filter));
						Needle = xr_strlwr_rus(Platform::UTF8_to_CP1251(Filter));
						++I;
					}
					if (ImGui::BeginChild(Tab.Label.c_str(), ImVec2(0, -ImGui::GetFrameHeightWithSpacing() * 1.5f)))
					{
						ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(8.f, 7.f));
						for (size_t J = I; J < End; ++J)
						{
							auto& Item = Rows[J];
							if (Item.Kind == "item" && !Needle.empty() && Item.Search.find(Needle) == xr_string::npos)
							{
								continue;
							}
							DrawRow(Item, int(J + 1));
						}
						ImGui::PopStyleVar();
					}
					ImGui::EndChild();
					ImGui::EndTabItem();
				}
				I = End;
			}
			ImGui::EndTabBar();
		}
		ImGui::Separator();
		ImGui::TextWrapped("%s", Status.c_str());
	}
	ImGui::End();
	if (!Opened)
	{
		Send(0, "close");
	}
#endif
}
} // namespace ScriptPlacement
