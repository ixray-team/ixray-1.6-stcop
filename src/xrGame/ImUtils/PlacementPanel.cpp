#include "StdAfx.h"
#include "pch_script.h"
#include "PlacementPanel.h"
#include "../../xrEngine/xr_input.h"
#if defined(DEBUG_DRAW) && defined(IXR_WINDOWS)
#include <imgui.h>
#include <SDL3/SDL.h>
#include "PlacementThumbnail.h"
#endif

namespace ScriptPlacement
{
#if defined(DEBUG_DRAW) && defined(IXR_WINDOWS)
// File selection is owned by SDL. Only bounded text crosses into Lua. The add-on validates its format.
struct FileSelection
{
	static constexpr size_t Limit = 262144;
	SDL_DialogFileFilter Filter{};
	xr_string Payload, Location, Result, Pattern, Description, DialogError;
	int Index = 0;
	bool Save = false;
	std::atomic<bool> Finished{false};
	std::atomic<bool> Cancelled{false};
	void Complete(const char* Path)
	{
		Result = "failed";
		if (!Path || Cancelled.load())
		{
			return;
		}
		const size_t Length = xr_strlen(Path);
		const size_t N = Pattern.size();
		if (Length <= N + 1 || Path[Length - N - 1] != '.' || SDL_strcasecmp(Path + Length - N, Pattern.c_str()) != 0)
		{
			Result = "extension_error";
			return;
		}
		if (Save)
		{
			if (Payload.empty() || Payload.size() > Limit)
			{
				return;
			}
			if (SDL_SaveFile(Path, Payload.data(), Payload.size()))
			{
				Result = "saved";
			}
			return;
		}
		SDL_IOStream* File = SDL_IOFromFile(Path, "rb");
		if (!File)
		{
			return;
		}
		const auto Size = SDL_GetIOSize(File);
		if (Size == 0 || Size > Sint64(Limit))
		{
			Result = "size_error";
		}
		else if (Size > 0)
		{
			xr_string Buffer;
			Buffer.resize(size_t(Size));
			if (SDL_ReadIO(File, Buffer.data(), Buffer.size()) == Buffer.size() && Buffer.find('\0') == xr_string::npos)
			{
				Result = "data " + Buffer;
			}
		}
		SDL_CloseIO(File);
	}
	static void SDLCALL Selected(void* User, const char* const* Files, int)
	{
		auto* Owner = static_cast<xr_shared_ptr<FileSelection>*>(User);
		auto& Job = **Owner;
		if (!Files)
		{
			// SDL keeps the error on the calling thread, which may be a dialog worker.
			Job.DialogError = SDL_GetError();
			Job.Result = "dialog_error";
		}
		else if (!Files[0])
		{
			Job.Result = "cancel";
		}
		else
		{
			Job.Complete(Files[0]);
		}
		Job.Finished.store(true, std::memory_order_release);
		delete Owner;
	}
};
void Panel::BeginFile(Row& Item, int Index)
{
	if (Dialog)
	{
		return;
	}
	Dialog = xr_make_shared<FileSelection>();
	Dialog->Save = Item.Kind == "save";
	Dialog->Index = Index;
	Dialog->Payload = Item.Payload;
	// Limit the system dialog to data files. Never accept a script-supplied path.
	Dialog->Pattern = Item.Value == "pfint" || Item.Value == "layout" ? Item.Value : xr_string("txt");
	Dialog->Location = "layout." + Dialog->Pattern;
	Dialog->Description = Item.Label + " (*." + Dialog->Pattern + ")";
	Dialog->Filter = {Dialog->Description.c_str(), Dialog->Pattern.c_str()};
	auto* Job = new xr_shared_ptr<FileSelection>(Dialog);
	if (Dialog->Save)
	{
		SDL_ShowSaveFileDialog(&FileSelection::Selected, Job, SDL_GetKeyboardFocus(), &Dialog->Filter, 1, Dialog->Location.c_str());
	}
	else
	{
		SDL_ShowOpenFileDialog(&FileSelection::Selected, Job, SDL_GetKeyboardFocus(), &Dialog->Filter, 1, nullptr, false);
	}
}
void Panel::PollFile()
{
	if (Dialog && Dialog->Finished.load(std::memory_order_acquire) && Event.empty())
	{
		if (!Dialog->DialogError.empty())
		{
			Msg("! [placement] File dialog: %s", Dialog->DialogError.c_str());
		}
		Send(Dialog->Index, Dialog->Result.c_str());
		Dialog.reset();
	}
}

// A read-only shortcut legend. The placement controller keeps all mouse and keyboard input.
void Panel::DrawShortcuts()
{
	const auto Screen = ImGui::GetIO().DisplaySize;
	const auto Measure = [](const xr_string& Text)
	{ return ImGui::CalcTextSize(Text.c_str()).x; };
	const float Font = ImGui::GetFontSize();
	const float Margin = std::clamp(Screen.y * .024f, 10.f, 30.f);
	const float Pad = Font * .85f;
	const float Gap = Font * .8f;
	float KeyWidth = 0.f;
	float ActionWidth = 0.f;
	for (const auto& Item : Rows)
	{
		KeyWidth = std::max(KeyWidth, Measure(Item.Label));
		ActionWidth = std::max(ActionWidth, Measure(Item.Value) + (Item.Detail.empty() ? 0.f : Gap + Measure(Item.Detail)));
	}
	const float MaxWidth = std::max(1.f, std::min(Screen.x - 2 * Margin, std::max(360.f, Screen.x * .43f)));
	KeyWidth = std::min(KeyWidth + Pad, MaxWidth * .36f);
	const float Width = std::min(MaxWidth, std::max({KeyWidth + ActionWidth + Gap, Measure(Caption) + Measure(Prompt) + 2 * Gap, Measure(Status) + Pad * 1.6f, Font * 19.f}) + Pad * 2.f);
	const float Step = std::min(Font * 1.86f, (Screen.y - 2 * Margin) / (Rows.size() + 3.5f));
	const float Header = Step * 1.4f, Footer = Step * 1.32f;
	const float X = Screen.x - Margin - Width, Y = Margin;
	const float L = X + Pad, R = X + Width - Pad;
	const float Top = Y + Header + Step * .22f;
	const float Base = Top + (Rows.size() + .22f) * Step;
	const float Mid = Base + Footer * .5f;
	ImDrawList* Draw = ImGui::GetForegroundDrawList();
	const auto Text = [&](const xr_string& String, float Left, float Center, float Space, ImU32 Color)
	{
		const float Size = std::min(Step * .76f, Font * std::min(1.f, Space / std::max(Measure(String), 1.f)));
		if (Size > 0.f && !String.empty())
		{
			Draw->AddText(ImGui::GetFont(), Size, {std::round(Left), std::round(Center - Size * .5f)}, Color, String.c_str());
		}
	};
	constexpr ImU32 White = IM_COL32(241, 244, 249, 255);
	constexpr ImU32 CaptionColor = IM_COL32(157, 205, 252, 255);
	constexpr ImU32 Body = IM_COL32(210, 218, 228, 255);
	constexpr ImU32 Border = IM_COL32(91, 106, 126, 180);
	const auto& Tag = Rows.front().Tag;
	const ImU32 State = Tag == "success" ? IM_COL32(128, 223, 157, 255) : Tag == "danger" ? IM_COL32(255, 137, 123, 255)
																						  : IM_COL32(243, 199, 120, 255);
	Draw->AddRectFilled({X, Y}, {X + Width, Base + Footer}, IM_COL32(16, 19, 24, 239), 5.f);
	Draw->AddRectFilled({X, Y}, {X + Width, Y + Header}, IM_COL32(35, 47, 63, 255), 5.f, ImDrawFlags_RoundCornersTop);
	Draw->AddRect({X, Y}, {X + Width, Base + Footer}, Border, 5.f);
	const float Badge = std::min(Width * .32f, Measure(Prompt));
	Text(Caption, L, Y + Header * .5f, R - L - Badge - Gap, White);
	Text(Prompt, R - Badge, Y + Header * .5f, Badge, CaptionColor);
	float CY = Top + Step * .5f;
	const float Action = L + KeyWidth + Gap;
	for (const auto& Item : Rows)
	{
		const float K = std::min(KeyWidth, std::max(Measure(Item.Label) + Pad, Font * 1.8f));
		const ImVec2 A{L, CY - Step * .386f}, B{L + K, CY + Step * .386f};
		Draw->AddRectFilled(A, B, IM_COL32(42, 57, 75, 255), 3.f);
		Draw->AddRect(A, B, IM_COL32(68, 93, 119, 255), 3.f);
		Text(Item.Label, L + (K - std::min(K - Pad, Measure(Item.Label))) * .5f, CY, K - Pad, CaptionColor);
		const float Value = Item.Detail.empty() ? 0.f : std::min(Measure(Item.Detail), (R - Action) * .76f);
		Text(Item.Value, Action, CY, R - Action - (Value > 0.f ? Value + Gap : 0.f), Body);
		Text(Item.Detail, R - Value, CY, Value, CaptionColor);
		CY += Step;
	}
	Draw->AddLine({L, Base}, {R, Base}, Border);
	Draw->AddCircleFilled({L + Font * .28f, Mid}, Font * .24f, State);
	Text(Status, L + Pad * 1.35f, Mid, R - L - Pad * 1.35f, State);
}

void Panel::DrawOverlay()
{
	if (Rows.front().Kind == "shortcut")
	{
		DrawShortcuts();
		return;
	}
	const auto Size = ImGui::GetIO().DisplaySize;
	ImDrawList* Draw = ImGui::GetForegroundDrawList();
	const float X = Size.x * .5f, Y = Size.y * .5f;
	const auto TextAt = [Draw](const xr_string& Message, float CX, float CY, ImU32 Color)
	{
		const auto Bounds = ImGui::CalcTextSize(Message.c_str());
		Draw->AddText(ImVec2(CX - Bounds.x * .5f, CY - Bounds.y * .5f), Color, Message.c_str());
	};
	constexpr ImU32 White = IM_COL32(241, 244, 249, 255);
	constexpr ImU32 Muted = IM_COL32(180, 193, 205, 255);
	constexpr ImU32 Surface = IM_COL32(21, 24, 29, 235);
	if (Rows.front().Kind == "hint")
	{
		const float Half = std::max(ImGui::CalcTextSize(Status.c_str()).x, ImGui::CalcTextSize(Caption.c_str()).x) * .5f + 18.f;
		const float Mid = Size.y * .735f;
		Draw->AddRectFilled({X - Half, Mid - 27}, {X + Half, Mid + 27}, Surface, 5.f);
		TextAt(Caption, X, Mid - 10, White);
		TextAt(Status, X, Mid + 10, Muted);
		return;
	}
	const float Radius = std::min(192.f, Size.y * .245f);
	const float Inner = Radius * .38f;
	const float Arc = PI_MUL_2 / float(Rows.size());
	Draw->AddCircleFilled({X, Y}, Inner - 2, Surface, 64);
	Draw->AddCircle({X, Y}, Inner - 2, IM_COL32(105, 124, 145, 190), 64, 1.f);
	for (size_t I = 0; I < Rows.size(); ++I)
	{
		const Row& Item = Rows[I];
		const float Angle = -PI_DIV_2 + Arc * float(I);
		const auto At = [X, Y](float R, float A)
		{ return ImVec2(X + R * std::cos(A), Y + R * std::sin(A)); };
		const auto Background = Item.Selected ? (Item.Tag == "danger" ? IM_COL32(150, 57, 51, 253) : IM_COL32(43, 100, 154, 253)) : Surface;
		const auto Flags = Draw->Flags;
		Draw->Flags &= ~ImDrawListFlags_AntiAliasedFill;
		for (int N = 0; N < 32; ++N)
		{
			const float Start = Angle - Arc * .5f + .012f;
			const float D = (Arc - .024f) / 32;
			const float A = Start + N * D;
			Draw->AddQuadFilled(At(Inner, A), At(Radius, A), At(Radius, A + D), At(Inner, A + D), Background);
		}
		Draw->Flags = Flags;
		const auto P = At((Inner + Radius) * .5f, Angle);
		const auto Bounds = ImGui::CalcTextSize(Item.Label.c_str());
		const float Scale = std::min(1.f, (Radius - Inner - 8.f) / std::max(Bounds.x, 1.f));
		Draw->AddText(ImGui::GetFont(), ImGui::GetFontSize() * Scale, {P.x - Bounds.x * Scale * .5f, P.y - Bounds.y * Scale * .5f}, Item.Selected ? White : Muted, Item.Label.c_str());
		if (Item.Selected)
		{
			Draw->AddCircleFilled(At(Inner - 12.f, Angle), 4, White);
		}
	}
	TextAt(Caption, X, Y - Radius - 25, White);
	TextAt(Status, X, Y, White);
}
void Panel::DrawCard(Row& Item, int Index, float Width)
{
	ImGui::PushID(Index);
	const auto Top = ImGui::GetCursorScreenPos();
	const float Height = std::min(146.f, Width * .68f);
	const ImVec2 Bottom(Top.x + Width, Top.y + Height);
	auto* Draw = ImGui::GetWindowDrawList();
	Draw->AddRectFilled(Top, Bottom, IM_COL32(39, 44, 50, 255), 5.f);
	ImGui::InvisibleButton("##model", {Width, Height});
	if (ImGui::IsItemClicked())
	{
		Send(Index, "place");
	}
	const bool Hover = ImGui::IsItemHovered();
	if (Hover)
	{
		Draw->AddRect(Top, Bottom, IM_COL32(111, 164, 215, 255), 5.f);
	}
	auto Found = Images.find(Item.Model);
	if (Found == Images.end() && PendingImages > 0 && Images.size() < 384)
	{
		--PendingImages;
		auto Picture = xr_make_shared<Thumbnail>();
		Picture->Build(Item.Model);
		Found = Images.emplace(Item.Model, Picture).first;
	}
	if (Found != Images.end() && Found->second->View)
	{
		const float Half = Height * Thumbnail::W / (2.f * Thumbnail::H);
		Draw->AddImage(Found->second->View->GetRawSRV(), {Top.x + Width * .5f - Half, Top.y}, {Top.x + Width * .5f + Half, Bottom.y});
	}
	else
	{
		Draw->AddText({Top.x + 12, Top.y + 10}, IM_COL32(187, 190, 197, 255), Found == Images.end() ? "..." : "OGF");
	}
	if (Hover)
	{
		ImGui::BeginTooltip();
		ImGui::TextUnformatted(Item.Label.c_str());
		ImGui::TextDisabled("%s", Item.Value.c_str());
		ImGui::TextUnformatted(Item.Detail.c_str());
		ImGui::EndTooltip();
	}
	const auto Start = ImGui::GetCursorPos();
	ImGui::PushTextWrapPos(Start.x + Width);
	ImGui::PushClipRect(ImGui::GetCursorScreenPos(), ImVec2(Bottom.x, ImGui::GetCursorScreenPos().y + ImGui::GetTextLineHeight() * 2.2f), true);
	ImGui::TextUnformatted(Item.Label.c_str());
	ImGui::PopClipRect();
	ImGui::PopTextWrapPos();
	ImGui::SetCursorPosY(Start.y + ImGui::GetTextLineHeight() * 2.2f + 3.f);
	const bool Give = !Rows.front().Value.empty();
	if (Give)
	{
		if (ImGui::Button(Rows.front().Value.c_str(), ImVec2((Width - 6) * .4f, 0)))
		{
			Send(Index, "give");
		}
		ImGui::SameLine(0, 6.f);
	}
	if (ImGui::Button(Rows.front().Detail.c_str(), ImVec2(Give ? (Width - 6) * .6f : Width, 0)))
	{
		Send(Index, "place");
	}
	ImGui::PopID();
}
void Panel::DrawGrid(size_t Begin, size_t End, const xr_string& Needle)
{
	xr_vector<int> Order;
	for (size_t I = Begin; I < End; ++I)
	{
		if (Needle.empty() || Rows[I].Search.find(Needle) != xr_string::npos)
		{
			Order.push_back(int(I));
		}
	}
	if (Order.empty())
	{
		ImGui::TextDisabled("0");
		return;
	}
	const float Space = ImGui::GetContentRegionAvail().x;
	const int Columns = std::clamp(int(Space / 190.f), 1, 6);
	const float Width = (Space - 12.f * (Columns - 1)) / Columns;
	const float Step = std::min(146.f, Width * .68f) + ImGui::GetTextLineHeight() * 2.2f + ImGui::GetFrameHeight() + 25.f;
	const auto Origin = ImGui::GetCursorPos();
	PendingImages = 2;
	ImGuiListClipper Clipper;
	Clipper.Begin((int(Order.size()) + Columns - 1) / Columns, Step);
	while (Clipper.Step())
	{
		for (int Line = Clipper.DisplayStart; Line < Clipper.DisplayEnd; ++Line)
		{
			for (int Col = 0; Col < Columns; ++Col)
			{
				const int N = Line * Columns + Col;
				if (N >= int(Order.size()))
				{
					break;
				}
				ImGui::SetCursorPos({Origin.x + Col * (Width + 12.f), Origin.y + Line * Step});
				ImGui::BeginGroup();
				DrawCard(Rows[Order[N]], Order[N] + 1, Width);
				ImGui::EndGroup();
			}
		}
	}
}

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
bool Panel::Publish(const luabind::object& Data, bool Passive)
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
		Item.Model = Text(Source, "model");
		Item.Payload = Text(Source, "payload");
		Item.Tag = Text(Source, "tag");
		Item.Inline = NumberField(Source, "same") != 0;
		Item.Selected = NumberField(Source, "selected") != 0;
		auto Label = Text(Source, "label");
		auto Value = Text(Source, "value");
		if (Item.Kind == "item" || Item.Kind == "card")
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
	if (Values.empty() || !Open(!Passive))
	{
		return false;
	}
	xrCriticalSectionGuard Guard(&Lock);
	Rows.swap(Values);
	Caption = ForDisplay(Text(Data, "title"));
	Title = Caption + "###ObjectPlacement";
	Overlay = Passive;
	Focus = ForDisplay(Text(Data, "focus"));
	const auto Current = Text(Data, "edit_id");
	if (Current != EditId || !Visible)
	{
		EditId = Current;
		const auto Value = ForDisplay(Text(Data, "name"));
		xr_strcpy(Name, sizeof(Name), Value.size() < sizeof(Name) ? Value.c_str() : "");
	}
	Status = ForDisplay(Text(Data, "status").c_str());
	Prompt = ForDisplay(Text(Data, "prompt").c_str());
	Reset = ForDisplay(Text(Data, "reset").c_str());
	Shortcut = int(NumberField(Data, "key"));
	Cancel = int(NumberField(Data, "cancel"));
	if (!Visible)
	{
		Visible = true;
		Listening = 0;
		if (!Overlay)
		{
			Pressed();
		}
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
#if defined(DEBUG_DRAW) && defined(IXR_WINDOWS)
	if (Dialog)
	{
		Dialog->Cancelled.store(true);
		Dialog.reset();
	}
#endif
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
	bool HoveredLabel = false;
	ImGui::PushID(Index);
	if (Item.Inline)
	{
		ImGui::SameLine();
	}
	if (Item.Kind == "name")
	{
		ImGui::SetNextItemWidth(std::min(Width * .67f, 420.f));
		ImGui::InputTextWithHint("##name", Label, Name, sizeof(Name));
	}
	else if (Item.Kind == "action" || Item.Kind == "save" || Item.Kind == "open")
	{
		if (Item.Tag == "danger")
		{
			ImGui::PushStyleColor(ImGuiCol_Button, IM_COL32(109, 52, 47, 255));
		}
		if (Item.Tag == "primary")
		{
			ImGui::PushStyleColor(ImGuiCol_Button, IM_COL32(43, 92, 135, 255));
		}
		if (ImGui::Button(Label))
		{
			if (Item.Kind == "save" || Item.Kind == "open")
			{
				BeginFile(Item, Index);
			}
			else if (Item.Value == "name")
			{
				Send(Index, (xr_string("name ") + Platform::UTF8_to_CP1251(Name)).c_str());
			}
			else
			{
				Send(Index, "click");
			}
		}
		if (Item.Tag == "danger" || Item.Tag == "primary")
		{
			ImGui::PopStyleColor();
		}
	}
	else if (Item.Kind == "select")
	{
		if (ImGui::Selectable("##select", Item.Selected, 0, {0, ImGui::GetTextLineHeight() * 2 + 8}))
		{
			Send(Index, "click");
		}
		const auto Pos = ImGui::GetItemRectMin();
		auto* Draw = ImGui::GetWindowDrawList();
		Draw->AddText({Pos.x + 9, Pos.y + 5}, IM_COL32(222, 229, 238, 255), Label);
		Draw->AddText({Pos.x + 9, Pos.y + 6 + ImGui::GetTextLineHeight()}, IM_COL32(158, 174, 189, 255), Item.Detail.c_str());
	}
	else if (Item.Kind == "header")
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
		HoveredLabel = ImGui::IsItemHovered();
		if (ImGui::GetItemRectSize().x + ImGui::GetStyle().ItemSpacing.x < Width * .49f)
		{
			ImGui::SameLine(Width * .49f);
		}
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
	if (!Item.Detail.empty() && (Item.Kind == "number" || Item.Kind == "time" || Item.Kind == "toggle") &&
		(HoveredLabel || ImGui::IsItemHovered()))
	{
		ImGui::BeginTooltip();
		ImGui::PushTextWrapPos(ImGui::GetFontSize() * 24.f);
		ImGui::TextUnformatted(Item.Detail.c_str());
		ImGui::PopTextWrapPos();
		ImGui::EndTooltip();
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
	if (Overlay)
	{
		DrawOverlay();
		return;
	}
	PollFile();
	const int Key = Dialog ? 0 : Pressed();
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
	ImGui::SetNextWindowSize(ImVec2(std::min(1010.f, Screen.x * .92f), std::min(700.f, Screen.y * .9f)), ImGuiCond_FirstUseEver);
	ImGui::SetNextWindowPos(ImVec2(Screen.x * .5f, Screen.y * .5f), ImGuiCond_FirstUseEver, ImVec2(.5f, .5f));
	ImGui::SetNextWindowSizeConstraints(ImVec2(std::min(710.f, Screen.x), std::min(360.f, Screen.y)), Screen);
	if (ImGui::Begin(Title.c_str(), &Opened, ImGuiWindowFlags_NoDocking | ImGuiWindowFlags_NoCollapse))
	{
		ImGui::BeginDisabled(bool(Dialog));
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
				if (Tab.Kind == "tab" && ImGui::BeginTabItem(Tab.Label.c_str(), nullptr, (!Focus.empty() && Tab.Label == Focus) ? ImGuiTabItemFlags_SetSelected : 0))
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
						if (I < End && Rows[I].Kind == "card")
						{
							DrawGrid(I, End, Needle);
						}
						else
						{
							for (size_t J = I; J < End; ++J)
							{
								auto& Item = Rows[J];
								if (Item.Kind == "item" && !Needle.empty() && Item.Search.find(Needle) == xr_string::npos)
								{
									continue;
								}
								DrawRow(Item, int(J + 1));
							}
						}
						ImGui::PopStyleVar();
					}
					ImGui::EndChild();
					ImGui::EndTabItem();
				}
				I = End;
			}
			ImGui::EndTabBar();
			Focus.clear();
		}
		ImGui::EndDisabled();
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
