#include "StdAfx.h"
#ifdef DEBUG_DRAW
#include "HudShellTuner.h"
#include "ImUtils.h"
#include "../Level.h"
#include "../HUDManager.h"
#include "../Weapon.h"
#include "../Shell.h"
#include "../player_hud.h"
#include "../../xrEngine/SkeletonMotions.h"
#include "../../Include/xrRender/animation_blend.h"
#include "../../xrPhysics/IPHWorld.h"
#include "../../Include/xrRender/KinematicsAnimated.h"
#include "../../xrEngine/Fmesh.h"
#include <filesystem>
#include <fstream>

extern bool forceSPDraw;
extern bool forceAdditionalSPDraw;
extern float _delta_pos;

namespace ShellPreview
{
struct Trace
{
	u32 Id;
	shared_str Section;
	Fvector Linear, Angular;
	xr_vector<Fvector> Points;
	xr_optional<Fvector> Exit;
};

struct ShellPlayback
{
	CMotionDef* Def = nullptr;
	MotionID Clip;
	float Duration = 0.f;
	float Scale = 0.f;
	shared_str Section;
	float Time = 0.f;
	bool Timer = false;
	bool Unbound = false;
};

static constexpr bool Crossed(float From, float To, float Time)
{
	return From < Time && Time <= To;
}

enum class PlaybackMode { Stopped, Playing, Paused };

struct Timeline
{
	float Cursor = 0.f;
	float Previous = 0.f;
	float End = 0.f;
	float Duration = 0.f;
	PlaybackMode Mode = PlaybackMode::Stopped;
	bool Started = false;
	bool Slow = false;
	int DragRow = -1;
	int DragSpan = 0;
	float Offset = 0.f;
};

struct Session
{
	u32 WeaponId = ALife::INVALID_OBJECT_ID;
	u32 Frame = 0;
	shared_str HudName;
	int Extra = -1;
	int Binding = -1;
	shared_str Alias;
	int StepMs = 1;
	int Variant = 0;
	int Interval = 0;
	bool Freeze = false;
	bool AutoEject = false;
	Timeline Track;
	xr_string SaveStatus;
	xr_deque<Trace> Trails;
};

static Session State;
static HudShellTuner Player;

static constexpr bool KeepSession(bool WindowOpen, bool Preview, u32 FramesSincePanel)
{
	return WindowOpen && (Preview || FramesSincePanel <= 1);
}

static_assert(KeepSession(true, true, 120));
static_assert(!KeepSession(false, true, 0));
static_assert(KeepSession(true, false, 1) && !KeepSession(true, false, 2));

static_assert(Crossed(-0.0000100f, 0.f, 0.f));
static_assert(Crossed(.37f, .43f, .4f));
static_assert(!Crossed(.43f, .37f, .4f));
static_assert(Crossed(0.f, .4f, .4f));
static_assert(!Crossed(.4f, .4f, .4f));

static bool Active()
{
	return KeepSession(Engine.External.EditorStates[static_cast<u8>(EditorUI::Game_HudAdjustManager)],
		State.Track.Mode != PlaybackMode::Stopped, Device.dwFrame - State.Frame);
}

static bool HideDrops = false;

static bool Filtered(const auto& Binding)
{
	return HideDrops && Binding.ShellSection.size() && Binding.Speed && *Binding.Speed == 0.f;
}

static CWeapon* ActiveGun(u32 Id, const shared_str& HudName)
{
	auto* Hud = g_player_hud ? g_player_hud->attached_item(0) : nullptr;
	auto* Gun = Hud && Hud->m_parent_hud_item ? Hud->m_parent_hud_item->cast_weapon() : nullptr;
	return Gun && Gun->ID() == Id && !Gun->getDestroy() && Gun->GetHUDmode() && Hud->m_sect_name == HudName ? Gun : nullptr;
}

static void StopPreview()
{
	auto& Track = State.Track;
	if (Track.Started && g_pGameLevel && !Level().IsParallel())
	{
		auto* Gun = ActiveGun(State.WeaponId, State.HudName);
		if (Gun && Gun->GetState() == CHudItem::eIdle && !Gun->IsPending() && Gun->m_current_motion == State.Alias)
		{
			Gun->PlayAnimIdle();
		}
	}
	Track = {};
}

static void PoseAt(IKinematicsAnimated& Model, MotionID Clip, float Seconds)
{
	auto* Def = Clip.valid() ? Model.LL_GetMotionDef(Clip) : nullptr;
	if (!Def)
	{
		return;
	}
	for (u16 Part = 0; Part < Model.partitions().count(); ++Part)
	{
		for (u32 I = 0; I < Model.LL_PartBlendsCount(Part); ++I)
		{
			CBlend* B = Model.LL_PartBlend(Part, I);
			if (B && B->motionID == Clip && B->blend_state() != CBlend::eFREE_SLOT && B->blend_state() != CBlend::eFalloff)
			{
				B->playing = false;
				B->timeCurrent = std::min(Seconds * Def->Speed(), std::max(0.f, B->timeTotal - END_EPS));
			}
		}
	}
	Model.dcast_PKinematics()->CalculateBones_Invalidate();
}

static void RememberMarks(attachable_hud_item& Hud, const ShellPlayback& Playback)
{
	const auto& Source = Hud.MotionModel()->LL_MotionsSlot(Playback.Clip.slot);
	Hud.OriginalShellMarks[Source.id()].try_emplace(Playback.Clip.idx, Playback.Def->marks);
}

static void MoveInterval(motion_marks& Group, int Index, float Time, float Duration)
{
	auto& Spans = Group.intervals;
	auto& Span = Spans[Index];
	const float Length = Span.second - Span.first;
	const float Start = Index ? Spans[Index - 1].second : 0.f;
	const float End = Index + 1 < int(Spans.size()) ? Spans[Index + 1].first : Duration;
	const float Low = std::max(Start, xr_string_view(*Group.name).starts_with("shells_hud_out") ? .001f : 0.f);
	if (Length >= 0.f && Low <= End - Length)
	{
		Span.first = std::clamp(Time, Low, End - Length);
		Span.second = Span.first + Length;
	}
}

static ShellPlayback ResolveClip(attachable_hud_item& Hud)
{
	auto* Arms = Hud.MotionModel();
	const auto* Motion = Hud.m_hand_motions.find_motion(State.Alias);
	if (!Arms || !Motion || State.Variant >= int(Motion->m_animations.size()))
	{
		return {};
	}
	const auto& Variant = Motion->m_animations[State.Variant];
	const MotionID Clip = Hud.HandsClip(*Motion, Variant);
	auto* Def = Clip.valid() ? Arms->LL_GetMotionDef(Clip) : nullptr;
	auto* Root = Def ? Arms->LL_GetRootMotion(Clip) : nullptr;
	if (!Root || !Def->StopAtEnd() || Def->Speed() * Motion->m_anim_speed <= EPS)
	{
		return {};
	}
	const float Scale = Def->Speed() * Motion->m_anim_speed;
	return {Def, Clip, Root->GetLength() / Scale, Scale};
}

static void DrawTimelineTrack(attachable_hud_item& Hud, const ShellPlayback& Playback,
	const shared_str& Mark, float* Timer)
{
	auto& T = State.Track;
	auto* Def = Playback.Def;
	const float Duration = Playback.Duration, Scale = Playback.Scale;
	const float End = T.End;
	const float Unit = ImGui::GetFontSize();
	const float Width = std::max(4.f * Unit, ImGui::GetContentRegionAvail().x);
	const float Rows = float(std::max(size_t(1), Def->marks.size()));
	const float Height = Unit * 1.65f + Rows * 6.f;
	const ImVec2 P = ImGui::GetCursorScreenPos();
	const float Left = P.x + 7.f, Span = Width - 14.f, Base = P.y + Height - 3.f;
	const auto X = [&](float At) { return Left + Span * std::clamp(At / End, 0.f, 1.f); };
	auto* Draw = ImGui::GetWindowDrawList();
	ImGui::InvisibleButton("##shell-time", {Width, Height});
	const bool Down = ImGui::IsItemActive(), Click = ImGui::IsItemActivated();
	const ImVec2 Mouse = ImGui::GetMousePos();
	const float MouseTime = std::clamp((Mouse.x - Left) / Span, 0.f, 1.f) * End;
	ImGui::SetItemTooltip("Drag to scrub or move a mark by Step. Ctrl snaps to frames.");
	if (Click)
	{
		T.DragRow = -1;
		T.Offset = 0.f;
	}
	Draw->AddRectFilled(P, {P.x + Width, P.y + Height}, ImGui::GetColorU32(ImGuiCol_FrameBg), 4.f);
	const float Frame = SAMPLE_SPF / Scale;
	const int Step = std::max(1, iCeil(6.f * End / (Frame * Span)));
	for (int I = 0; I * Frame <= Duration; I += Step)
	{
		const float Pos = X(I * Frame);
		Draw->AddLine({Pos, P.y}, {Pos, P.y + (I % (5 * Step) ? 3.f : 7.f)}, ImGui::GetColorU32(ImGuiCol_TextDisabled));
	}

	auto Marker = [&](float At, float Until, float Y, int Row, int Index, const char* Name, bool Selected)
	{
		const float A = X(At), B = X(Until);
		const ImU32 Color = Selected ? IM_COL32(255, 202, 65, 255) : IM_COL32(100, 183, 226, 255);
		Draw->AddLine({A,Y}, {B,Y}, Color, 3.f);
		Draw->AddCircleFilled({A,Y}, 2.8f, Color);
		const float Mid = P.y + Unit * .9f;
		if (Selected)
		{
			Draw->AddLine({A, Mid}, {A, Y}, Color);
			Draw->AddQuadFilled({A,Mid-5}, {A+5,Mid}, {A,Mid+5}, {A-5,Mid}, Color);
		}
		const bool Diamond = Selected && std::abs(Mouse.x - A) <= 6.f && std::abs(Mouse.y - Mid) <= 7.f;
		if ((ImGui::IsItemHovered() || Click) && (Diamond || (std::abs(Mouse.y - Y) <= 3.f && Mouse.x >= A - 4.f && Mouse.x <= B + 4.f)))
		{
			ImGui::SetMouseCursor(ImGuiMouseCursor_ResizeEW);
			ImGui::SetTooltip("%s  %.3f s  /  %.1f fr", Name, At, At / Frame);
			if (Click)
			{
				T.DragRow = Row;
				T.DragSpan = Index;
				T.Offset = Diamond ? 0.f : MouseTime - At;
			}
		}
	};
	if (Timer)
	{
		Marker(*Timer, *Timer, Base, -2, 0, "shell_time", true);
	}
	for (int Row = 0; Row < int(Def->marks.size()); ++Row)
	{
		const auto& Group = Def->marks[Row];
		for (int I = 0; I < int(Group.intervals.size()); ++I)
		{
			const auto& Range = Group.intervals[I];
			Marker(Range.first, Range.second, Base - 6.f * Row, Row, I, *Group.name, Group.name == Mark);
		}
	}

	if (Down)
	{
		T.Mode = PlaybackMode::Paused;
		float At = MouseTime - T.Offset;
		const float Snap = ImGui::GetIO().KeyCtrl ? Frame : State.StepMs * .001f;
		At = roundf(At / Snap) * Snap;
		At = std::clamp(At, 0.f, End);
		const bool Moving = ImGui::IsMouseDragging(ImGuiMouseButton_Left);
		if (T.DragRow == -2 && Timer)
		{
			if (Moving)
			{
				*Timer = At;
			}
			At = *Timer;
		}
		if (T.DragRow >= 0 && T.DragRow < int(Def->marks.size()))
		{
			auto& Group = Def->marks[T.DragRow];
			if (T.DragSpan < int(Group.intervals.size()))
			{
				if (Group.name == Mark)
				{
					State.Interval = T.DragSpan;
				}
				if (Moving)
				{
					RememberMarks(Hud, Playback);
					MoveInterval(Group, T.DragSpan, At, Duration);
				}
				At = Group.intervals[T.DragSpan].first;
			}
		}
		T.Cursor = At;
		if (T.DragRow != -1)
		{
			T.Previous = At;
		}
	}
	Draw->AddLine({X(T.Cursor), P.y}, {X(T.Cursor), Base}, IM_COL32_WHITE, 1.5f);

}

static void DrawShellTimeline(CWeapon& Gun, attachable_hud_item& Hud, const ShellPlayback& Playback,
	const shared_str& Mark, float* Timer)
{
	auto& T = State.Track;
	auto* Def = Playback.Def;
	const float Duration = Playback.Duration;
	T.Duration = Duration;
	T.End = std::max(Duration, Timer ? *Timer : 0.f);
	if (!Def || T.End <= EPS)
	{
		return;
	}
	ImGui::BeginDisabled(Gun.GetState() != CHudItem::eIdle || Gun.IsPending());
	DrawTimelineTrack(Hud, Playback, Mark, Timer);
	const bool Play = ImGui::Button(T.Mode == PlaybackMode::Playing ? "Pause" : "Play");
	ImGui::SetItemTooltip("%s  /  %.3f s", *State.Alias, Duration);
	if (Play)
	{
		if (T.Cursor >= T.End)
		{
			T.Cursor = 0.f;
		}
		T.Mode = T.Mode == PlaybackMode::Playing ? PlaybackMode::Paused : PlaybackMode::Playing;
		if (T.Mode == PlaybackMode::Playing && T.Cursor == 0.f)
		{
			T.Previous = -EPS;
		}
	}
	ImGui::SameLine();
	const bool Stop = ImGui::Button("Stop");
	ImGui::SameLine();
	ImGui::Checkbox("1/4", &T.Slow);
	ImGui::SetItemTooltip("Quarter-speed playback");
	ImGui::SameLine();
	if (ImGui::Checkbox("Auto eject", &State.AutoEject))
	{
		T.Previous = T.Cursor;
	}
	ImGui::SetItemTooltip("Eject on forward crossings only");
	ImGui::SetNextItemWidth(ImGui::GetFontSize() * 5.f);
	ImGui::DragInt("Step", &State.StepMs, 1.f, 1, 1000, "%d ms", ImGuiSliderFlags_AlwaysClamp);
	ImGui::SetItemTooltip("Drag step for the cursor, selected mark or timer. Ctrl snaps to frames.");
	ImGui::SameLine();
	const bool Back = ImGui::ArrowButton("##earlier", ImGuiDir_Left);
	ImGui::SameLine();
	const bool Forward = ImGui::ArrowButton("##later", ImGuiDir_Right);
	const bool Nudge = Back || Forward;
	if (Nudge)
	{
		T.Mode = PlaybackMode::Paused;
		const float Delta = (Back ? -1.f : 1.f) * (ImGui::GetIO().KeyCtrl ? SAMPLE_SPF / Playback.Scale : State.StepMs * .001f);
		auto Group = std::ranges::find(Def->marks, Mark, &motion_marks::name);
		if (Timer)
		{
			*Timer = std::clamp(*Timer + Delta, 0.f, std::max(Duration, *Timer));
			T.Cursor = *Timer;
		}
		else if (Mark.size() && Group != Def->marks.end() && State.Interval < int(Group->intervals.size()))
		{
			RememberMarks(Hud, Playback);
			auto& Range = Group->intervals[State.Interval];
			MoveInterval(*Group, State.Interval, Range.first + Delta, Duration);
			T.Cursor = Range.first;
		}
		else
		{
			T.Cursor = std::clamp(T.Cursor + Delta, 0.f, Duration);
		}
		T.Previous = T.Cursor;
	}
	ImGui::EndDisabled();

	if (Stop)
	{
		StopPreview();
	}
}

static bool IsReload(const shared_str& Alias)
{
	const xr_string_view Name(*Alias);
	return Name.starts_with("anm_reload") || Name.starts_with("anm_open") ||
		Name.starts_with("anm_add_cartridge") || Name.starts_with("anm_close");
}

static bool BindingEditor(attachable_hud_item& Hud, const ShellPlayback& Playback, const shared_str& Alias,
	auto& Bindings, const shared_str& Ammo)
{
	const bool Shot = IsShotCasing(*Alias);
	const bool Jam = IsJamReload(*Alias);
	static shared_str Bone, Name;
	static int Template = -1;
	const int Selected = State.Binding;
	if (ImGui::SmallButton("+ Mark"))
	{
		Name = Shot ? "shells_hud_out_shot" : Jam ? "shells_hud_out_bullet" : "shells_hud_out";
		Bone = nullptr;
		Template = -1;
		for (const auto& B : Bindings)
		{
			if (B.Mark == Name && Hud.m_model->LL_BoneID(B.Bone) != BI_NONE)
			{
				Bone = B.Bone;
				break;
			}
		}
		if (Selected >= 0)
		{
			Name = Bindings[Selected].Mark;
			Bone = Bindings[Selected].Bone;
			Template = Selected;
		}
		ImGui::OpenPopup("Bind shell");
	}
	ImGui::SetItemTooltip("Create a shell mark at the cursor or bind an existing mark");
	if (!ImGui::BeginPopup("Bind shell"))
	{
		return false;
	}
	ImGui::Text("%s @ %.3f s", *Alias, State.Track.Cursor);
	if (!(Shot && Selected >= 0) && ImGui::BeginCombo("Mark", *Name))
	{
		for (const char* Choice : {"shells_hud_out", "shells_hud_out_shot", "shells_hud_out_bullet"})
		{
			if (ImGui::Selectable(Choice, Name == Choice))
			{
				Name = Choice;
			}
		}
		for (const auto& M : Playback.Def->marks)
		{
			if (xr_string_view(*M.name).starts_with("shells_hud_out_") && M.name != "shells_hud_out_shot" && M.name != "shells_hud_out_bullet" &&
				ImGui::Selectable(*M.name, M.name == Name))
			{
				Name = M.name;
			}
		}
		ImGui::EndCombo();
	}
	if (!Shot || Selected < 0)
	{
		ImGuiBoneCombo("HUD bone", Hud.m_model, Bone, false);
	}
	if (Template >= int(Bindings.size()))
	{
		Template = -1;
	}
	const auto Same = std::ranges::find_if(Bindings, [&](const auto& B)
	{
		return B.Animation == Alias && B.Mark == Name && B.Bone == Bone;
	});
	const bool NewBinding = Same == Bindings.end();
	if (!Shot && NewBinding && ImGui::BeginCombo("Use settings", Template < 0 ? "Automatic casing" : *Bindings[Template].Animation))
	{
		if (ImGui::Selectable("Automatic casing", Template < 0))
		{
			Template = -1;
		}
		for (int I = 0; I < int(Bindings.size()); ++I)
		{
			const auto& B = Bindings[I];
			if (Filtered(B) || (!B.Parameters.size() && !B.ShellSection.size()))
			{
				continue;
			}
			ImGui::PushID(I);
			const auto Label = shared_str().printf("%s / %s", B.ShellSection.size() ? *B.ShellSection : "Auto", B.Parameters.size() ? *B.Parameters : "Motion");
			if (ImGui::Selectable(*Label, Template == I))
			{
				Template = I;
			}
			ImGui::PopID();
		}
		ImGui::EndCombo();
	}
	auto& Groups = Playback.Def->marks;
	const auto Existing = std::ranges::find(Groups, Name, &motion_marks::name);
	const bool HasMark = Existing != Groups.end() && !Existing->is_empty();
	const bool Link = HasMark && NewBinding;
	const float At = State.Track.Cursor;
	const bool CanInsert = At > 0.f && At <= Playback.Duration && (!HasMark || (!Shot && !Existing->pick_mark(At)));
	const bool Ready = Bone.size() && Hud.m_model->LL_BoneID(Bone) != BI_NONE && (Link || CanInsert) &&
		(!NewBinding || Ammo.size() || (Template >= 0 && Bindings[Template].ShellSection.size()));
	if (NewBinding && !Shot && !Jam && (Template < 0 || !Bindings[Template].ShellSection.size()))
	{
		ImGui::TextWrapped("Automatic reload ejection suppresses normal shot ejection in HUD.");
	}
	if (!Link && !CanInsert)
	{
		ImGui::TextDisabled("Move the cursor to a free time inside the clip.");
	}
	ImGui::BeginDisabled(!Ready);
	const bool Apply = ImGui::Button(Link ? "Bind existing" : "Add at cursor") && Ready;
	if (Apply)
	{
		if (!Link)
		{
			RememberMarks(Hud, Playback);
			auto& Group = Existing == Groups.end() ? Groups.emplace_back() : *Existing;
			Group.name = Name;
			auto& Spans = Group.intervals;
			const auto Next = std::ranges::lower_bound(Spans, At, {}, &motion_marks::interval::first);
			State.Interval = int(Next - Spans.begin());
			Spans.emplace(Next, At, At);
		}
		if (NewBinding)
		{
			auto& B = Bindings.emplace_back();
			if (Template >= 0 && !Shot)
			{
				B = Bindings[Template];
			}
			B.Animation = Alias;
			B.Mark = Name;
			B.Bone = Bone;
			B.Edited = true;
			State.Binding = int(Bindings.size()) - 1;
			State.Interval = 0;
		}
		else
		{
			State.Binding = int(Same - Bindings.begin());
		}
		ImGui::CloseCurrentPopup();
	}
	ImGui::EndDisabled();
	ImGui::EndPopup();
	return Apply;
}

static CMotionDef* ClipDefinition(attachable_hud_item& Hud, const player_hud_motion& Motion, int Variant)
{
	auto* Model = Hud.MotionModel();
	const MotionID Clip = Hud.HandsClip(Motion, Motion.m_animations[Variant]);
	return Model && Clip.valid() ? Model->LL_GetMotionDef(Clip) : nullptr;
}

static void ClipLists(attachable_hud_item& Hud, const auto& Bindings, const auto& Extras)
{
	const auto Select = [](const shared_str& Alias, int Variant, int Binding, int Extra = -1)
	{
		StopPreview();
		State.Alias = Alias;
		State.Variant = Variant;
		State.Binding = Binding;
		State.Extra = Extra;
		State.Interval = 0;
	};

	for (bool Bound : {true, false})
	{
		const auto* Current = Hud.m_hand_motions.find_motion(State.Alias);
		const bool Here = State.Extra < 0 && Bound == (State.Binding >= 0);
		const char* Preview = Here && Current && State.Variant < int(Current->m_animations.size()) ?
			*Current->m_animations[State.Variant].name : "Select...";
		xr_string Title = Preview;
		if (Here && Bound)
		{
			Title += " / ";
			Title += *Bindings[State.Binding].Bone;
		}
		ImGui::SetNextWindowSizeConstraints({ImGui::GetFontSize() * 32.f, 0.f}, {FLT_MAX, ImGui::GetFontSize() * 19.f});
		if (!ImGui::BeginCombo(Bound ? "Bound" : "Unbound", Title.c_str()))
		{
			continue;
		}
		int Rows = 0;
		for (const auto& Motion : Hud.m_hand_motions.m_anims)
		{
			const auto& Alias = Motion.m_alias_name;
			if (!Alias.size())
			{
				continue;
			}
			const bool HasBinding = std::ranges::any_of(Bindings, [&](const auto& B) { return B.Animation == Alias; });
			if (HasBinding != Bound || (!Bound && !IsShotCasing(*Alias) && !IsReload(Alias)))
			{
				continue;
			}
			for (int V = 0; V < int(Motion.m_animations.size()); ++V)
			{
				auto* Def = ClipDefinition(Hud, Motion, V);
				if (!Def || !Def->StopAtEnd())
				{
					continue;
				}
				auto Row = [&](int Index, const char* Detail)
				{
					ImGui::PushID(Rows++);
					const auto Label = shared_str().printf("%s   /   %s%s", *Motion.m_animations[V].name, *Alias, Detail);
					if (ImGui::Selectable(*Label, State.Extra < 0 && State.Binding == Index && State.Alias == Alias && State.Variant == V))
					{
						Select(Alias, V, Index);
					}
					ImGui::SetItemTooltip("%s\nWeapon clip: %s", *Label, Motion.m_base_name != Motion.m_additional_name ? *Motion.m_additional_name : *Motion.m_animations[V].name);
					ImGui::PopID();
				};
				if (!Bound)
				{
					Row(-1, "");
					continue;
				}
				for (int I = 0; I < int(Bindings.size()); ++I)
				{
					const auto& B = Bindings[I];
					if (B.Animation != Alias || Filtered(B))
					{
						continue;
					}
					const bool Found = std::ranges::any_of(Def->marks, [&](const auto& M) { return M.name == B.Mark && !M.is_empty(); });
					const bool HasBone = Hud.m_model->LL_BoneID(B.Bone) != BI_NONE;
					const auto Detail = shared_str().printf("   /   %s : %s%s%s", *B.Mark, *B.Bone,
						Found ? "" : "  (missing mark)", HasBone ? "" : "  (missing bone)");
					Row(I, *Detail);
				}
			}
		}
		if (!Rows)
		{
			ImGui::TextDisabled("No matching clips");
		}
		ImGui::EndCombo();
	}
	if (!Extras.empty())
	{
		const bool Selected = State.Extra >= 0;
		if (ImGui::BeginCombo("Additional", Selected ? *Extras[State.Extra].Section : "Select..."))
		{
			for (int I = 0; I < int(Extras.size()); ++I)
			{
				if (ImGui::Selectable(*Extras[I].Section, State.Extra == I))
				{
					Select("anm_shoot", 0, -1, I);
				}
			}
			ImGui::EndCombo();
		}
	}
}

enum class Tool { Reset, Copy, Freeze, Clear };

static bool Icon(Tool Action, const char* Hint, bool Selected = false)
{
	const float Size = ImGui::GetFrameHeight();
	ImGui::PushID(int(Action));
	if (Selected)
	{
		ImGui::PushStyleColor(ImGuiCol_Button, ImGui::GetStyleColorVec4(ImGuiCol_ButtonActive));
	}
	const bool Pressed = ImGui::Button("##tool", {Size, Size});
	if (Selected)
	{
		ImGui::PopStyleColor();
	}
	ImGui::SetItemTooltip("%s", Hint);
	auto* Draw = ImGui::GetWindowDrawList();
	const ImVec2 C = ImGui::GetItemRectMin();
	const auto P = [&](float X, float Y) { return ImVec2(C.x + Size * X, C.y + Size * Y); };
	const ImU32 Ink = ImGui::GetColorU32(ImGuiCol_Text);
	if (Action == Tool::Reset)
	{
		Draw->PathArcTo(P(.5f, .52f), Size * .24f, -PI * .75f, PI * .95f);
		Draw->PathStroke(Ink, 0, 1.5f);
		Draw->AddTriangleFilled(P(.23f, .44f), P(.48f, .44f), P(.29f, .2f), Ink);
	}
	else if (Action == Tool::Copy)
	{
		Draw->AddRect(P(.25f, .21f), P(.62f, .63f), Ink);
		Draw->AddRect(P(.39f, .36f), P(.76f, .79f), Ink);
	}
	else if (Action == Tool::Freeze)
	{
		Draw->AddLine(P(.5f, .18f), P(.5f, .82f), Ink, 1.5f);
		Draw->AddLine(P(.22f, .34f), P(.78f, .66f), Ink, 1.5f);
		Draw->AddLine(P(.22f, .66f), P(.78f, .34f), Ink, 1.5f);
	}
	else
	{
		Draw->AddRect(P(.32f, .38f), P(.68f, .78f), Ink);
		Draw->AddLine(P(.22f, .28f), P(.78f, .28f), Ink, 1.5f);
		Draw->AddLine(P(.42f, .2f), P(.58f, .2f), Ink, 1.5f);
	}
	ImGui::PopID();
	return Pressed;
}

struct Layers
{
	bool Point = true, Axes = false, Arrow = true, Cone = true, Actual = true, Marks = true, Depth = false;
};

static Layers View;

static void Visualization()
{
	if (ImGui::TreeNode("Visualization"))
	{
		if (ImGui::BeginTable("Layers", 2))
		{
			auto Check = [](const char* Name, bool& Flag, ImU32 Color)
			{
				ImGui::TableNextColumn();
				ImGui::PushStyleColor(ImGuiCol_CheckMark, Color);
				ImGui::Checkbox(Name, &Flag);
				ImGui::PopStyleColor();
			};
			Check("Origin", View.Point, IM_COL32(70, 255, 110, 255));
			Check("Direction", View.Arrow, IM_COL32(90, 255, 135, 255));
			Check("Cone", View.Cone, IM_COL32(90, 210, 255, 255));
			Check("Bone axes", View.Axes, IM_COL32_WHITE);
			Check("Trails", View.Actual, IM_COL32(255, 150, 40, 255));
			Check("Handoff", View.Marks, IM_COL32(255, 220, 0, 255));
			Check("Z-buffer", View.Depth, IM_COL32_WHITE);
			ImGui::SetItemTooltip("Use Level Inspector depth testing");
			Check("Point box", forceSPDraw, IM_COL32_WHITE);
			Check("Extra boxes", forceAdditionalSPDraw, IM_COL32_WHITE);
			Check("Hide drops", HideDrops, IM_COL32_WHITE);
			ImGui::SetItemTooltip("Hide explicit objects with zero impulse, including magazines and boxes.");
			ImGui::EndTable();
		}
		ImGui::TreePop();
	}
}

static void DrawPosition(attachable_hud_item& Hud, const shared_str& Key)
{
	if (!ImGui::TreeNode("Position"))
	{
		return;
	}
	auto& M = Hud.m_measures;
	if (Key.size())
	{
		auto& Points = M.m_additional_shell_points;
		if (ImGui::SmallButton("Reset offset"))
		{
			Points.erase(Key);
			Fvector Initial;
			if (pSettings->r_fvector3_nullable(*Hud.m_sect_name, *Key, Initial) && _valid(Initial))
			{
				Points.emplace(Key, Initial);
			}
		}
		Fvector Offset = zero_vel;
		if (const auto It = Points.find(Key); It != Points.end())
		{
			Offset = It->second;
		}
		else if (M.m_prop_flags.test(M.e_shell_point))
		{
			firedeps FD{};
			Hud.setup_firedeps(FD);
			Fmatrix Inverse;
			Inverse.invert(g_player_hud->ToWorld(Hud.m_item_transform));
			Inverse.transform_tiny(Offset, FD.vLastSP);
		}
		if (ImGui::DragFloat3("Offset", &Offset.x, _delta_pos, -1.f, 1.f, "%.5f") && _valid(Offset))
		{
			Points.insert_or_assign(Key, Offset);
		}
		ImGui::SetItemTooltip("%s", *Key);
	}
	else if (M.m_prop_flags.test(M.e_shell_point))
	{
		if (ImGui::SmallButton("Reset position"))
		{
			M.m_shell_point_offset = pSettings->r_fvector3(*Hud.m_sect_name, "shell_point");
			const char* Name = pSettings->r_string_nullable(*Hud.m_sect_name, "shell_bone");
			M.m_shell_bone = Name ? Hud.m_model->LL_BoneID(Name) : BI_NONE;
		}
		shared_str Name = M.m_shell_bone != BI_NONE ? Hud.m_model->LL_BoneName_dbg(M.m_shell_bone) : nullptr;
		if (ImGuiBoneCombo("Bone", Hud.m_model, Name, true))
		{
			M.m_shell_bone = Name.size() ? Hud.m_model->LL_BoneID(Name) : BI_NONE;
		}
		ImGui::DragFloat3("Offset", &M.m_shell_point_offset.x, _delta_pos, -1.f, 1.f, "%.5f");
		ImGui::SetItemTooltip("shell_point in metres relative to shell_bone");
	}
	ImGui::TreePop();
}

static void VectorText(const char* Label, const Fvector& V)
{
	ImGui::Text("%s  %.3f, %.3f, %.3f", Label, V.x, V.y, V.z);
}

static void DirectionControls(Fvector& Direction)
{
	const float Length = Direction.magnitude();
	float Yaw, Pitch;
	Direction.getHP(Yaw, Pitch);
	Yaw = -rad2deg(angle_normalize_signed(Yaw));
	Pitch = rad2deg(Pitch);
	const bool Changed = ImGui::SliderFloat("Yaw", &Yaw, -180.f, 180.f, "%.1f deg", ImGuiSliderFlags_AlwaysClamp);
	ImGui::SetItemTooltip("Horizontal angle, positive to the right");
	if (ImGui::SliderFloat("Pitch", &Pitch, -90.f, 90.f, "%.1f deg", ImGuiSliderFlags_AlwaysClamp) || Changed)
	{
		Direction.setHP(-deg2rad(Yaw), deg2rad(Pitch)).mul(Length > EPS_S ? Length : 1.f);
	}
	ImGui::SetItemTooltip("Vertical angle, positive upwards");
}

static void DrawImpulse(LevelInspector& Draw, const Fvector& Origin, const Fvector& Direction, float Speed, float Spread, bool Arrow, bool Cone)
{
	if (Speed > EPS_S && Direction.square_magnitude() > EPS_S)
	{
		const float Length = std::min(Speed * .04f, .6f);
		if (Arrow)
		{
			Draw.append_lines_arrow(Origin, Direction, Length, color_rgba(90, 255, 135, 255));
		}
		if (Cone && Spread > 0.f)
		{
			Fcone Shape;
			Shape.m_translate = Origin;
			Shape.m_direction = Direction;
			Shape.m_radius = Length * sinf(deg2rad(Spread));
			Shape.m_height = Length * std::max(0.f, cosf(deg2rad(Spread)));
			Draw.append_cone(Shape, color_rgba(90, 210, 255, 145), color_rgba(60, 195, 255, 38));
		}
	}
}

static bool SampleMark(attachable_hud_item& Hud, const auto& Binding, bool Marks, float Time,
	Fmatrix& Pose, Fvector& Linear, Fvector& Angular)
{
	LevelInspector& Draw = HUD().world_prims;
	const u16 Bone = Hud.m_model->LL_BoneID(Binding.Bone);
	if (Bone == BI_NONE || !g_player_hud->ShellMotion(Hud, Binding.Animation, u8(State.Variant), Bone, Time, Linear, Angular, &Pose))
	{
		return false;
	}
	if (Marks)
	{
		Fvector Previous = Pose.c;
		for (int I = 1; I <= 16; ++I)
		{
			const float T = Time - I * std::min(Time / 17.f, SAMPLE_SPF);
			Fmatrix Frame;
			Fvector V, Spin;
			if (!g_player_hud->ShellMotion(Hud, Binding.Animation, u8(State.Variant), Bone, T, V, Spin, &Frame))
			{
				break;
			}
			Draw.append_line(Previous, Frame.c, color_rgba(185, 140, 255, 255));
			Previous = Frame.c;
		}
		Draw.append_sphere(Pose.c, .004f, color_rgba(255, 235, 0, 255));
	}
	return true;
}

static void DrawTrails(LevelInspector& Draw, bool Lines, bool Markers)
{
	for (const Trace& Trail : State.Trails)
	{
		if (Lines)
		{
			for (size_t I = 1; I < Trail.Points.size(); ++I)
			{
				Draw.append_line(Trail.Points[I - 1], Trail.Points[I], color_rgba(255, 150, 40, 255));
			}
		}
		if (Markers)
		{
			Draw.append_sphere(Trail.Points.front(), .004f, color_rgba(255, 220, 0, 255));
			if (Trail.Exit)
			{
				Draw.append_sphere(*Trail.Exit, .006f, color_rgba(255, 65, 220, 255));
			}
		}
	}
}

static void LastEjection()
{
	if (!State.Trails.empty())
	{
		const Trace& Last = State.Trails.back();
		ImGui::Text("Last: %s   %.2f m/s", Last.Section.c_str(), Last.Linear.magnitude());
		VectorText("Physics start", Last.Points.front());
		VectorText("Velocity (m/s)", Last.Linear);
		VectorText("Spin (rad/s)", Last.Angular);
		if (Last.Exit)
		{
			VectorText("HUD exit", *Last.Exit);
		}
	}
}
}

void HudShellTuner::OnFrame()
{
	using namespace ShellPreview;
	static LevelInspector* Override = nullptr;
	static bool Depth, Toggle;
	xrCriticalSectionGuard Guard(&Engine.Sheduler.UpdateMutex());
	auto* Gun = g_pGameLevel && g_hud && !Level().IsParallel() && Active() ? ActiveGun(State.WeaponId, State.HudName) : nullptr;
	if (Gun && !View.Depth)
	{
		auto& Inspector = HUD().world_prims;
		if (Override != &Inspector)
		{
			Override = &Inspector;
			Depth = Inspector.zbuffer_enable;
			Toggle = Inspector.key_toggle_mode;
		}
		// The inspector polls its depth key at draw time unless toggle mode is set.
		Inspector.key_toggle_mode = true;
		Inspector.zbuffer_enable = false;
	}
	else if (Override)
	{
		if (g_hud && Override == &HUD().world_prims)
		{
			Override->zbuffer_enable = Depth;
			Override->key_toggle_mode = Toggle;
		}
		Override = nullptr;
	}
	if (!Gun)
	{
		StopPreview();
		Device.seqFrame.Remove(this);
		State = {};
		return;
	}

	DrawTrails(HUD().world_prims, View.Actual, View.Marks);
	auto& T = State.Track;
	if (T.Mode == PlaybackMode::Stopped)
	{
		return;
	}
	auto& Hud = *Gun->HudItemData();
	auto* Item = Hud.m_model->dcast_PKinematicsAnimated();
	auto* Arms = Hud.MotionModel();
	const auto* Motion = Hud.m_hand_motions.find_motion(State.Alias);
	if (!Arms || !Motion || State.Variant >= int(Motion->m_animations.size()) || Gun->IsPending() || Gun->GetState() != CHudItem::eIdle)
	{
		StopPreview();
		return;
	}

	// Resume over an idle transition after Alt, but never override a gameplay action.
	if (T.Started && Gun->m_current_motion != State.Alias && Gun->m_current_motion.size() &&
		!xr_string_view(*Gun->m_current_motion).starts_with("anm_idle"))
	{
		StopPreview();
		return;
	}
	if (!T.Started || Gun->m_current_motion != State.Alias || Gun->m_bStopAtEndAnimIsRunning)
	{
		Gun->StopCurrentAnimWithoutCallback();
		const u8 Previous = Hud.ForcedVariant;
		Hud.ForcedVariant = u8(State.Variant);
		const u32 Duration = Gun->PlayHUDMotion_noCB(State.Alias, EHudMixType::eNoMix, true);
		Hud.ForcedVariant = Previous;
		if (!Duration)
		{
			StopPreview();
			return;
		}
		T.Started = true;
	}
	if (T.Mode == PlaybackMode::Playing)
	{
		T.Cursor = std::min(T.End, T.Cursor + Device.fTimeDelta * (T.Slow ? .25f : 1.f));
		if (T.Cursor >= T.End)
		{
			T.Mode = PlaybackMode::Paused;
		}
	}
	const auto& Variant = Motion->m_animations[State.Variant];
	const MotionID Clip = Hud.HandsClip(*Motion, Variant);
	const float Seconds = T.Cursor * Motion->m_anim_speed;
	PoseAt(*Arms, Clip, Seconds);
	if (Item && Item != Arms)
	{
		const auto& Name = Motion->m_base_name != Motion->m_additional_name ? Motion->m_additional_name : Variant.name;
		PoseAt(*Item, Item->ID_Cycle_Safe(Name), Seconds);
	}

	if (State.AutoEject && T.Cursor > T.Previous)
	{
		if (auto* Def = Clip.valid() ? Arms->LL_GetMotionDef(Clip) : nullptr)
		{
			Gun->PreviewShells(*Def);
		}
	}
	T.Previous = T.Cursor;
}

bool HudShellTuner::Begin(CWeapon& Weapon, CShell& Shell, const Fvector& Position, const Fvector& Linear, const Fvector& Angular)
{
	using namespace ShellPreview;
	if (!Active() || State.Freeze || State.WeaponId != Weapon.ID())
	{
		return false;
	}
	for (const auto& Binding : Weapon.GetShellBindings())
	{
		if (Binding.ShellSection == Shell.cNameSect() && Filtered(Binding))
		{
			return false;
		}
	}
	if (State.Trails.size() == 8)
	{
		State.Trails.pop_front();
	}
	State.Trails.push_back({Shell.ID(), Shell.cNameSect(), Linear, Angular, {Position}, {}});
	return true;
}

bool HudShellTuner::Sample(CShell& Shell, bool InHud)
{
	using namespace ShellPreview;
	if (!Active() || State.Freeze)
	{
		return false;
	}
	for (auto It = State.Trails.rbegin(); It != State.Trails.rend(); ++It)
	{
		if (It->Id == Shell.ID())
		{
			if (!InHud && !It->Exit)
			{
				It->Exit = Shell.Position();
			}
			It->Points.push_back(Shell.Position());
			return It->Points.size() < 240;
		}
	}
	return false;
}

namespace ShellOmf
{
using Originals = attachable_hud_item::ShellMarks;
namespace fs = std::filesystem;

// Read untrusted lengths without invoking the engine reader's fatal assertions.
template <typename T>
static bool Read(std::string_view& Bytes, T& Value)
{
	if (Bytes.size() < sizeof(T))
	{
		return false;
	}
	std::memcpy(&Value, Bytes.data(), sizeof(T));
	Bytes.remove_prefix(sizeof(T));
	return true;
}

static constexpr bool SkipName(std::string_view& Bytes)
{
	const size_t End = Bytes.find('\0');
	if (End == std::string_view::npos || End >= 128)
	{
		return false;
	}
	Bytes.remove_prefix(End + 1);
	return true;
}

static_assert([] {
	std::string_view Name("clip\0tail", 9);
	return SkipName(Name) && Name == "tail" && !SkipName(Name);
}());

static bool SkipMarks(std::string_view& Bytes, const xr_vector<motion_marks>* Expected)
{
	u32 Count;
	if (!Read(Bytes, Count) || (Expected && Count != Expected->size()))
	{
		return false;
	}
	for (u32 I = 0; I < Count; ++I)
	{
		const auto End = Bytes.find_first_of("\r\n");
		if (!End || End == std::string_view::npos)
		{
			return false;
		}
		const auto* Mark = Expected ? &(*Expected)[I] : nullptr;
		if (Mark && Bytes.substr(0, End) != *Mark->name)
		{
			return false;
		}
		Bytes.remove_prefix(End + (Bytes.substr(End, 2) == "\r\n" ? 2 : 1));
		u32 Intervals;
		if (!Read(Bytes, Intervals) || Intervals > Bytes.size() / 8 || (Mark && Intervals != Mark->intervals.size()))
		{
			return false;
		}
		if (Mark)
		{
			for (const auto& Interval : Mark->intervals)
			{
				float Start, Stop;
				if (!Read(Bytes, Start) || !Read(Bytes, Stop) || Interval.first != Start || Interval.second != Stop)
				{
					return false;
				}
			}
		}
		else
		{
			Bytes.remove_prefix(Intervals * 8);
		}
	}
	return true;
}

// Keep the original partitions, motion settings, keys and unedited clips byte-for-byte.
static bool Patch(std::string_view File, shared_motions& Motions, const Originals& Changes, CMemoryWriter& Out)
{
	std::string_view Chunks = File, Params;
	bool HasMotionData = false;
	while (!Chunks.empty())
	{
		u32 Type, Size;
		if (!Read(Chunks, Type) || !Read(Chunks, Size) || Size > Chunks.size())
		{
			return false;
		}
		if (Type == OGF_S_MOTIONS && Size)
		{
			HasMotionData = true;
		}
		if (Type == OGF_S_SMPARAMS)
		{
			if (!Params.empty() || !Size)
			{
				return false;
			}
			Params = Chunks.substr(0, Size);
		}
		Chunks.remove_prefix(Size);
	}

	const char* Begin = Params.data();
	u16 Version, Parts;
	if (!HasMotionData || !Read(Params, Version) || Version != 4 || !Read(Params, Parts))
	{
		return false;
	}
	for (u16 I = 0; I < Parts; ++I)
	{
		u16 Bones;
		if (!SkipName(Params) || !Read(Params, Bones))
		{
			return false;
		}
		for (u16 B = 0; B < Bones; ++B)
		{
			u32 Id;
			if (!SkipName(Params) || !Read(Params, Id))
			{
				return false;
			}
		}
	}
	u16 Count;
	if (!Read(Params, Count) || Count != Motions.motion_defs()->size())
	{
		return false;
	}
	if (Changes.empty() || Changes.rbegin()->first >= Count)
	{
		return false;
	}
	const char* CopyFrom = File.data();
	for (u16 I = 0; I < Count; ++I)
	{
		const char* Name = Params.data();
		if (!SkipName(Params) || Params.size() < 24)
		{
			return false;
		}
		Params.remove_prefix(24);
		const auto Edit = Changes.find(I);
		const char* Marks = Params.data();
		if (!SkipMarks(Params, Edit == Changes.end() ? nullptr : &Edit->second))
		{
			return false;
		}
		if (Edit == Changes.end())
		{
			continue;
		}
		xr_string Key(Name);
		xr_strlwr(Key.data());
		const auto Entry = Motions.motion_map()->find(Key.c_str());
		if (Entry == Motions.motion_map()->end() || Entry->second != I)
		{
			return false;
		}
		Out.w(CopyFrom, u32(Marks - CopyFrom));
		auto& Current = Motions.motion_def(I)->marks;
		const size_t Start = Out.tell();
		Out.w_u32(u32(Current.size()));
		for (auto& Group : Current)
		{
			// The OMF reader skips consecutive CR/LF bytes after a mark name.
			const u8 FirstByte = u8(Group.intervals.size());
			if (FirstByte == '\r' || FirstByte == '\n')
			{
				return false;
			}
			Group.Save(&Out);
		}
		std::string_view Written(reinterpret_cast<const char*>(Out.pointer() + Start), Out.tell() - Start);
		if (!SkipMarks(Written, &Current) || !Written.empty())
		{
			return false;
		}
		CopyFrom = Params.data();
	}
	if (!Params.empty())
	{
		return false;
	}
	Out.w(CopyFrom, u32(Params.data() - CopyFrom));
	const size_t Offset = Begin - File.data();
	const u32 Size = Out.size() - u32(Offset);
	std::memcpy(Out.pointer() + Offset - sizeof(Size), &Size, sizeof(Size));
	Out.w(Params.data(), u32(File.data() + File.size() - Params.data()));
	return true;
}

static bool ReadFileBytes(const fs::path& Path, std::string& Data)
{
	std::ifstream Input(Path, std::ios::binary | std::ios::ate);
	const std::streamoff Size = Input.tellg();
	if (Size <= 0 || Size > 256 * 1024 * 1024)
	{
		return false;
	}
	Data.resize(size_t(Size));
	return bool(Input.seekg(0).read(Data.data(), Size));
}

static const char* SaveSlot(shared_motions& Motions, const Originals& Changes, xr_string& Path)
{
	Path = *Motions.id();
	const char* Ext = strext(Path.c_str());
	if (!Ext || xr_stricmp(Ext, ".omf") != 0)
	{
		return "Embedded motions have no separate OMF";
	}
	string_path Logical;
	auto* Desc = FS.exist(Logical, "$level$", Path.c_str());
	if (!Desc)
	{
		Desc = FS.exist(Logical, "$game_meshes$", Path.c_str());
	}
	if (!Desc || Desc->vfs != 0xffffffff)
	{
		return "A loose OMF is required";
	}
	Path = Desc->wrap ? Desc->wrap : Logical;
	const fs::path Target(Platform::ANSI_TO_TCHAR_U8(Platform::ValidPath(Path.c_str())));
	std::error_code Error;
	const auto Status = fs::symlink_status(Target, Error);
	if (Error || !fs::is_regular_file(Status) || (Status.permissions() & fs::perms::owner_write) == fs::perms::none)
	{
		return "Missing or read-only OMF";
	}
	std::string Original;
	CMemoryWriter Output;
	if (!ReadFileBytes(Target, Original) || !Patch(Original, Motions, Changes, Output))
	{
		return "Invalid, unsupported or externally changed OMF";
	}

	fs::path Temp = Target;
	Temp += ".shell.tmp";
	std::ofstream Writer(Temp, std::ios::binary | std::ios::noreplace);
	if (!Writer)
	{
		return "Cannot create .shell.tmp";
	}
	xr_scope_exit Cleanup = [&] { fs::remove(Temp, Error); };
	Writer.write(reinterpret_cast<const char*>(Output.pointer()), Output.size());
	Writer.close();
	std::string Check;
	if (!Writer || !ReadFileBytes(Temp, Check) || Check.size() != Output.size() || std::memcmp(Check.data(), Output.pointer(), Output.size()))
	{
		return "Temporary OMF verification failed";
	}
	if (!Motions.DetachSource() || !ReadFileBytes(Target, Check) || Check != Original)
	{
		return "Source changed or could not be released";
	}
	fs::rename(Temp, Target, Error);
	if (Error)
	{
		return "Cannot replace OMF, original kept";
	}
	FS.file_update(Path.c_str());
	return nullptr;
}
}

static void ApplyShellMarks(attachable_hud_item& Hud, bool Reset, xr_string& Status)
{
	Status.clear();
	auto* Model = Hud.MotionModel();
	auto& Changes = Hud.OriginalShellMarks;
	for (u16 Slot = 0; Model && Slot < Model->LL_MotionsSlotCount() && !Changes.empty(); ++Slot)
	{
		shared_motions Motions = Model->LL_MotionsSlot(Slot);
		if (!Motions.motion_defs())
		{
			continue;
		}
		const auto Edit = Changes.find(Motions.id());
		if (Edit == Changes.end())
		{
			continue;
		}
		if (Reset)
		{
			if (Edit->second.rbegin()->first >= Motions.motion_defs()->size())
			{
				continue;
			}
			for (const auto& [Index, Original] : Edit->second)
			{
				Motions.motion_def(Index)->marks = Original;
			}
		}
		else
		{
			xr_string Path;
			if (const char* Error = ShellOmf::SaveSlot(Motions, Edit->second, Path))
			{
				Status += xr_string(Error).append(": ").append(Path);
				return;
			}
			Status += xr_string("Saved ").append(Path).append("\n");
		}
		Changes.erase(Edit);
	}
	if (!Changes.empty())
	{
		Status += "Original motion source is no longer available.";
	}
}

void CWeapon::SaveShellSettings(CInifile& File) const
{
	const char* Section = cNameSect().c_str();
	if (!m_ShellMeshes.empty())
	{
		File.w_fvector3(Section, "shell_dir", m_vShellDir);
		File.w_float(Section, "shell_ejection_speed", m_fShellEjectionSpeed);
		File.w_float(Section, "shell_ejection_dispersion_angle", m_fShellEjectionDispersionAngle);
		File.w_float(Section, "shell_time", m_fShellTime);
	}
	for (const auto& Extra : AdditionalShells)
	{
		const char* Suffix = Extra.PointKey.c_str() + sizeof("additional_shell_point_") - 1;
		File.w_fvector3(Section, xr_string("additional_shell_dir_").append(Suffix).c_str(), Extra.Direction);
		File.w_float(Section, xr_string("additional_shell_ejection_speed_").append(Suffix).c_str(), Extra.Speed);
		File.w_float(Section, xr_string("additional_shell_ejection_dispersion_angle_").append(Suffix).c_str(), Extra.Dispersion);
	}
	// One LTX key can bind several bones, including different objects on the same mark.
	xr_map<shared_str, xr_string> Edited;
	for (const auto& B : ReloadShellBindings)
	{
		if (B.Edited)
		{
			Edited.try_emplace(B.Animation);
		}
	}
	for (const auto& B : ReloadShellBindings)
	{
		if (auto It = Edited.find(B.Animation); It != Edited.end())
		{
			auto& Value = It->second;
			if (!Value.empty())
			{
				Value += ", ";
			}
			Value.append(*B.Mark).append(":").append(*B.Bone);
			if (B.ShellSection.size() || B.Parameters.size())
			{
				Value.append(":").append(B.ShellSection.size() ? *B.ShellSection : "");
			}
			if (B.Parameters.size())
			{
				Value.append(":").append(*B.Parameters);
			}
		}
	}
	for (const auto& [Alias, Value] : Edited)
	{
		File.w_string(*ReloadShellHudSection, xr_string("shell_eject_").append(*Alias).c_str(), Value.c_str());
	}
	xr_set<shared_str> Saved;
	for (const auto& Binding : ReloadShellBindings)
	{
		if (Binding.Parameters.size() && Binding.Speed && Saved.insert(Binding.Parameters).second)
		{
			const char* Params = Binding.Parameters.c_str();
			File.w_float(Params, "shell_ejection_speed", *Binding.Speed);
			File.w_float(Params, "shell_ejection_dispersion_angle", Binding.Dispersion);
			if (Binding.Direction.square_magnitude() > EPS_S)
			{
				File.w_fvector3(Params, "shell_dir", Binding.Direction);
			}
		}
	}
}

void CWeapon::TestShell(const shared_str& Section, const ReloadShellBinding* Binding, float Time)
{
	if (!Binding)
	{
		if (const auto* Extra = FindAdditionalShell(Section))
		{
			StartShellEjection(ParentLinearVelocity(), Section, GetAdditionalShellEjectionPoint(*Extra, true),
				Extra->Direction, Extra->Speed, Extra->Dispersion);
		}
		else
		{
			StartShellEjection(ParentLinearVelocity(), Section);
		}
		return;
	}
	auto& Hud = *HudItemData();
	const auto& B = *Binding;
	Fmatrix Pose;
	Fvector Linear, Angular;
	if (ShellPreview::SampleMark(Hud, B, false, Time, Pose, Linear, Angular))
	{
		SpawnAnimatedShell(Section, Pose, Linear, Angular, &B);
	}
}

void CWeapon::PreviewShells(const CMotionDef& Def)
{
	using namespace ShellPreview;
	const auto& T = State.Track;
	if (State.Extra >= 0)
	{
		if (State.Extra < int(AdditionalShells.size()) && Crossed(T.Previous, T.Cursor, 0.f))
		{
			TestShell(AdditionalShells[State.Extra].Section, nullptr, 0.f);
		}
		return;
	}

	if (IsShotCasing(*State.Alias))
	{
		const shared_str Section = CasingSection(true);
		if (!Section.size() || ReloadShellMarksAvailable)
		{
			return;
		}
		float Time = m_fShellTime;
		const auto* B = ShotCasing(*HudItemData(), State.Alias, Def, T.Duration, Time);
		if (Crossed(T.Previous, T.Cursor, Time))
		{
			TestShell(Section, B, Time);
		}
		return;
	}
	const auto Casing = CasingSection(false);
	for (const auto& B : ReloadShellBindings)
	{
		if (B.Animation != State.Alias || Filtered(B))
		{
			continue;
		}
		const auto& Section = B.ShellSection.size() ? B.ShellSection : Casing;
		const auto Mark = std::ranges::find(Def.marks, B.Mark, &motion_marks::name);
		if (Section.size() && Mark != Def.marks.end())
		{
			for (const auto& Span : Mark->intervals)
			{
				if (Crossed(T.Previous, T.Cursor, Span.first))
				{
					TestShell(Section, &B, Span.first);
				}
			}
		}
	}
}

namespace ShellPreview
{
static void SelectDefault(const auto& Bindings, bool OnReload, bool HasAmmo, bool HasExtras)
{
	State.Alias = "anm_shoot";
	State.Extra = !HasAmmo && HasExtras ? 0 : -1;
	State.Binding = -1;
	State.Interval = State.Variant = 0;
	for (int I = 0; I < int(Bindings.size()); ++I)
	{
		const auto& B = Bindings[I];
		if (Filtered(B))
			continue;
		const bool Reload = !B.ShellSection.size() && !IsJamReload(*B.Animation) && !IsShotCasing(*B.Animation);
		if ((!HasAmmo && State.Extra < 0 && B.ShellSection.size()) || (OnReload ? Reload : B.Animation == "anm_shoot"))
		{
			State.Binding = I;
			State.Alias = B.Animation;
			State.Extra = -1;
			break;
		}
	}
}

static void CopySettings(CWeapon& Weapon, attachable_hud_item& Hud)
{
	CInifile File(nullptr, false, false, false);
	File.set_override_names(true);
	Weapon.SaveShellSettings(File);
	HudAdjustSaveShellPoints(&Hud, File);
	CMemoryWriter Text;
	File.save_as(Text);
	Text.w_u8(0);
	ImGui::SetClipboardText(reinterpret_cast<const char*>(Text.pointer()));
}

static bool Toolbar(CWeapon& Weapon, attachable_hud_item& Hud)
{
	const bool Reset = Icon(Tool::Reset, "Reset ejection settings, bindings and marks edited in this session");
	if (Reset)
	{
		ApplyShellMarks(Hud, true, State.SaveStatus);
		StopPreview();
	}
	ImGui::SameLine();
	if (Icon(Tool::Copy, "Copy shell settings and positions as LTX"))
	{
		CopySettings(Weapon, Hud);
	}
	ImGui::SameLine();
	auto* Arms = Hud.MotionModel();
	ImGui::BeginDisabled(!Arms || Hud.OriginalShellMarks.empty());
	if (ImGui::Button("Save OMF"))
	{
		ApplyShellMarks(Hud, false, State.SaveStatus);
		Msg("* [Shell Ejection] %s", State.SaveStatus.c_str());
	}
	ImGui::EndDisabled();
	ImGui::SetItemTooltip("Save edited motion marks to their original loose OMF files. Use Save for LTX bindings.");
	ImGui::SameLine();
	size_t Edited = 0;
	for (const auto& [Source, Clips] : Hud.OriginalShellMarks)
	{
		Edited += Clips.size();
	}
	ImGui::TextDisabled("%zu edited", Edited);
	ImGui::SetItemTooltip("%s", *Hud.m_sect_name);
	if (!State.SaveStatus.empty())
	{
		ImGui::TextWrapped("%s", State.SaveStatus.c_str());
	}
	return Reset;
}

static float MarkTime(const ShellPlayback& Playback, const shared_str& Name)
{
	if (!Name.size() || !Playback.Def)
	{
		return -1.f;
	}
	const auto& Marks = Playback.Def->marks;
	const auto Mark = std::ranges::find(Marks, Name, &motion_marks::name);
	if (Mark == Marks.end() || Mark->is_empty())
	{
		return -1.f;
	}
	const int Last = int(Mark->intervals.size()) - 1;
	State.Interval = std::clamp(State.Interval, 0, Last);
	if (Last)
	{
		ImGui::SliderInt("Interval", &State.Interval, 0, Last, "%d", ImGuiSliderFlags_AlwaysClamp);
	}
	return Mark->intervals[State.Interval].first;
}

static bool DrawImpulseControls(Fvector& Dir, float& Speed, float& Spread, bool Tangent, bool AllowZero)
{
	const Fvector Before = Dir;
	const float OldSpeed = Speed, OldSpread = Spread;
	ImGui::BeginDisabled(Speed == 0.f);
	if (!Tangent)
	{
		DirectionControls(Dir);
	}
	ImGui::SliderFloat("Spread", &Spread, 0.f, 90.f, "%.1f deg", ImGuiSliderFlags_AlwaysClamp);
	ImGui::SetItemTooltip("shell_ejection_dispersion_angle");
	ImGui::EndDisabled();
	ImGui::SliderFloat("Speed", &Speed, AllowZero ? 0.f : .01f, std::max(20.f, Speed), "%.2f m/s", ImGuiSliderFlags_AlwaysClamp);
	ImGui::SetItemTooltip("shell_ejection_speed: %.2f - %.2f m/s", Speed * .8f, Speed * 1.2f);
	return !(Before == Dir) || OldSpeed != Speed || OldSpread != Spread;
}

static int DrawActions(const ShellPlayback& Playback, bool Valid, bool Fallback)
{
	ImGui::BeginDisabled(!Valid);
	const bool Single = ImGui::Button("Eject");
	ImGui::SetItemTooltip("One manual ejection, independent of Auto eject");
	ImGui::SameLine();
	const bool Burst = ImGui::Button("x5");
	ImGui::SetItemTooltip("Five manual ejections, 90 ms apart");
	ImGui::EndDisabled();
	ImGui::SameLine();
	if (Icon(Tool::Freeze, "Freeze recorded trails", State.Freeze))
	{
		State.Freeze = !State.Freeze;
	}
	ImGui::SameLine();
	if (Icon(Tool::Clear, "Clear trails"))
	{
		State.Trails.clear();
	}
	if (Playback.Def)
	{
		ImGui::SameLine();
		ImGui::TextDisabled("%.3f s", State.Track.Cursor);
		ImGui::SetItemTooltip("%s / %s", *State.Alias, *Playback.Section);
	}
	if (!Valid && !Playback.Unbound)
	{
		ImGui::TextDisabled("Missing mark or bone sample");
	}
	else if (Fallback)
	{
		ImGui::TextDisabled("Shot fallback: shell_time");
	}

	return Single ? 1 : Burst ? 5 : 0;
}

static bool DrawPositionControls(attachable_hud_item& Hud, auto* Binding, const auto* Extra, const shared_str& Section, bool Unbound)
{
	bool Changed = false;
	if (Binding)
	{
		if (ImGui::TreeNode("Position"))
		{
			if (ImGuiBoneCombo("HUD bone", Hud.m_model, Binding->Bone, false))
			{
				Binding->Edited = true;
				Changed = true;
			}
			ImGui::Text("%s", *Binding->Mark);
			ImGui::Text("Object: %s", *Section);
			ImGui::TreePop();
		}
	}
	else if (!Unbound)
	{
		DrawPosition(Hud, Extra ? Extra->PointKey : shared_str());
	}
	Visualization();
	return Changed;
}

static void DrawDiagnostics(CWeapon& Weapon, attachable_hud_item& Hud, const ShellPlayback& Playback,
	const auto* Binding, Fvector* Dir, const auto& Params)
{
	const float Time = Playback.Time;
	const auto& Alias = State.Alias;
	const auto* Motion = Hud.m_hand_motions.find_motion(Alias);
	if (ImGui::TreeNode("Diagnostics"))
	{
		ImGui::Text("Shell: %s", *Playback.Section);
		ImGui::Text("Motion: %s", *Alias);
		if (Motion && State.Variant < int(Motion->m_animations.size()))
		{
			ImGui::Text("Clip: %s", *Motion->m_animations[State.Variant].name);
		}
		if (!Binding || Playback.Timer)
		{
			ImGui::Text("Trigger: %.3f s", State.Extra >= 0 ? 0.f : Time);
		}
		if (Weapon.m_current_motion.size())
		{
			ImGui::Text("Active: %s", *Weapon.m_current_motion);
		}
		if (Binding && !Playback.Timer)
		{
			const float Frame = Time * Playback.Scale * SAMPLE_FPS;
			ImGui::Text("%s @ %.4f s  /  %.1f fr", *Binding->Mark, Time, Frame);
			ImGui::Text("Bone: %s", *Binding->Bone);
			if (Binding->Parameters.size())
			{
				ImGui::Text("Settings: [%s]", *Binding->Parameters);
			}
			VectorText("Bone velocity", Params.LinearVelocity);
			VectorText("Bone spin", Params.AngularVelocity);
		}
		if (Dir && Dir->square_magnitude() > EPS_S)
		{
			Fvector Value = *Dir;
			if (ImGui::DragFloat3("shell_dir", &Value.x, .01f, -100.f, 100.f, "%.3f", ImGuiSliderFlags_AlwaysClamp) &&
				_valid(Value) && Value.square_magnitude() > EPS_S)
			{
				*Dir = Value;
			}
		}
		VectorText("World origin", Params.Pose.c);
		LastEjection();
		ImGui::TreePop();
	}
}

static int DrawShellGeometry(CWeapon& Weapon, attachable_hud_item& Hud, const auto* Binding,
	const ShellPlayback& Playback, Fvector* Dir, auto& Params)
{
	auto& Draw = HUD().world_prims;
	auto& Pose = Params.Pose;
	auto& Linear = Params.LinearVelocity;
	const bool Animated = Binding && !Playback.Timer;
	const bool Valid = !Playback.Unbound && (!Animated || (Playback.Time >= 0.f &&
		SampleMark(Hud, *Binding, View.Marks, Playback.Time, Pose, Linear, Params.AngularVelocity)));
	if (Valid && !Animated)
	{
		Pose = Weapon.get_ParticlesXFORM(true);
		Pose.c = Weapon.GetShellEjectionPoint(Playback.Section, false);
		Pose.transform_dir(Params.Direction, *Dir);
		Params.Direction.normalize_safe();
		const auto& M = Hud.m_measures;
		const u16 Bone = M.m_shell_bone == BI_NONE ? M.m_fire_bone : M.m_shell_bone;
		if (View.Axes && Bone != BI_NONE)
		{
			Fmatrix Transform;
			Hud.m_model->LL_GetBoneWorldTransform(Bone, g_player_hud->ToWorld(Hud.m_item_transform), Transform);
			Device.transform_hud2world(Transform);
			Draw.append_axis(Transform, .045f);
		}
	}

	const int Count = DrawActions(Playback, Valid, Playback.Timer && Binding);
	if (Valid && Animated)
	{
		Params.Direction = Binding->WorldDirection(Weapon, Pose, Linear);
		Params.Speed = Binding->Speed.value_or(Linear.magnitude());
		Params.Dispersion = Binding->Dispersion;
	}
	if (Valid)
	{
		if (View.Point)
		{
			Draw.append_sphere(Pose.c, .003f, color_rgba(70, 255, 110, 255));
		}
		if (View.Axes && Animated)
		{
			Draw.append_axis(Pose, .045f);
		}
		DrawImpulse(Draw, Pose.c, Params.Direction, Params.Speed, Params.Dispersion, View.Arrow, View.Cone);
	}
	DrawDiagnostics(Weapon, Hud, Playback, Binding, Dir, Params);
	return Count;
}

}

void CWeapon::DrawShellTuner(attachable_hud_item& Hud)
{
	using namespace ShellPreview;
	if (!g_hud || !physics_world() || !GetHUDmode() || !IsGameTypeSingle() || Level().IsParallel())
	{
		ImGui::TextDisabled("Requires a first-person weapon in single player.");
		return;
	}
	if (m_ShellMeshes.empty() && AdditionalShells.empty() && ReloadShellBindings.empty())
	{
		DrawPosition(Hud, {});
		ImGui::TextDisabled("No physical shell sections.");
		return;
	}

	ImGui::PushID("ShellTuner");
	xr_scope_exit Pop = [] { ImGui::PopID(); };
	const bool Open = State.WeaponId != ID() || State.HudName != Hud.m_sect_name || !Active();
	if (Open)
	{
		StopPreview();
		if (State.WeaponId == ALife::INVALID_OBJECT_ID)
		{
			Device.seqFrame.Add(&Player, REG_PRIORITY_LOW);
		}
		State = {};
		State.WeaponId = ID();
		State.HudName = Hud.m_sect_name;
	}
	State.Frame = Device.dwFrame;
	const bool Reset = Toolbar(*this, Hud);
	if (Reset)
	{
		LoadShellEjectionSettings(*cNameSect());
		ReloadShellMarksAvailable = !m_ShellMeshes.empty() && HasReloadCasingMark(Hud);
	}
	if (Open || Reset || State.Binding >= int(ReloadShellBindings.size()) || State.Extra >= int(AdditionalShells.size()) ||
		(State.Binding >= 0 && Filtered(ReloadShellBindings[State.Binding])))
	{
		StopPreview();
		SelectDefault(ReloadShellBindings, ReloadShellMarksAvailable, !m_ShellMeshes.empty(), !AdditionalShells.empty());
	}
	ClipLists(Hud, ReloadShellBindings, AdditionalShells);
	DrawShellSelection(Hud);
}

void CWeapon::DrawShellSelection(attachable_hud_item& Hud)
{
	using namespace ShellPreview;
	const auto Alias = State.Alias;
	auto* Extra = State.Extra >= 0 ? &AdditionalShells[State.Extra] : nullptr;
	auto* B = State.Binding >= 0 ? &ReloadShellBindings[State.Binding] : nullptr;
	const bool Shot = !Extra && IsShotCasing(*Alias);
	const shared_str Ammo = CasingSection(Shot);
	const shared_str Section = Extra ? Extra->Section : B && B->ShellSection.size() ? B->ShellSection : Ammo;
	if (!Section.size())
	{
		ImGui::TextDisabled("Choose an animation or additional shell above.");
		return;
	}
	if (!ValidShellSection(Section))
	{
		ImGui::TextDisabled("Invalid shell section: %s", *Section);
		return;
	}
	ImGui::SetItemTooltip("%s / %s", *Alias, *Section);

	auto Playback = ResolveClip(Hud);
	Playback.Section = Section;
	const auto Mark = B ? B->Mark : shared_str();
	float Trigger = 0.f;
	const bool Timer = Shot && !ReloadShellMarksAvailable &&
		(!Playback.Def || !ShotCasing(Hud, Alias, *Playback.Def, Playback.Duration, Trigger));
	Playback.Timer = Timer;
	DrawShellTimeline(*this, Hud, Playback, Mark, Timer ? &m_fShellTime : nullptr);
	Playback.Unbound = !B && !Extra && !Timer;
	const float Time = MarkTime(Playback, Mark);
	if (!Extra && Playback.Def && State.Track.Mode != PlaybackMode::Playing && !(Shot && Time >= 0.f))
	{
		ImGui::SameLine();
		if (BindingEditor(Hud, Playback, Alias, ReloadShellBindings, Ammo))
		{
			ReloadShellMarksAvailable = !m_ShellMeshes.empty() && HasReloadCasingMark(Hud);
			return;
		}
	}

	Fvector* Dir = nullptr;
	ShellSpawnParams Params{.Pose = Fidentity, .LinearVelocity = zero_vel};
	bool Sync = false;
	if (Timer || Extra || (B && B->Speed))
	{
		Dir = Timer ? &m_vShellDir : Extra ? &Extra->Direction : &B->Direction;
		auto& Power = Timer ? m_fShellEjectionSpeed : Extra ? Extra->Speed : *B->Speed;
		auto& Angle = Timer ? m_fShellEjectionDispersionAngle : Extra ? Extra->Dispersion : B->Dispersion;
		Sync = DrawImpulseControls(*Dir, Power, Angle, B && !Timer && Dir->square_magnitude() <= EPS_S, B && !Timer);
		Params.Speed = Power;
		Params.Dispersion = Angle;
		if (Timer)
		{
			float Delay = m_fShellTime * 1000.f;
			if (ImGui::SliderFloat("Delay", &Delay, 0.f, std::max(1000.f, Delay), "%.0f ms", ImGuiSliderFlags_AlwaysClamp))
			{
				m_fShellTime = roundf(Delay / State.StepMs) * State.StepMs / 1000.f;
			}
			ImGui::SetItemTooltip("shell_time in milliseconds");
		}
	}
	const Fvector Before = Dir ? *Dir : zero_vel;
	Playback.Time = Timer ? m_fShellTime : Extra ? 0.f : Time;
	const int Count = DrawShellGeometry(*this, Hud, B, Playback, Dir, Params);
	if (B && !Timer && Dir && (Sync || !(Before == *Dir)))
	{
		for (auto& Other : ReloadShellBindings)
		{
			if (Other.Parameters == B->Parameters)
			{
				Other.Speed = B->Speed;
				Other.Dispersion = B->Dispersion;
				Other.Direction = *Dir;
			}
		}
	}
	if (Count)
	{
		const u32 Id = ID();
		const shared_str HudName = Hud.m_sect_name;
		const int Index = State.Binding, ExtraIndex = State.Extra, Variant = State.Variant;
		for (int I = 0; I < Count; ++I)
		{
			Level().schedule_callback(this, I * 90, [=]()
			{
				auto* Gun = ActiveGun(Id, HudName);
				if (Gun && Active() && State.WeaponId == Id && State.Binding == Index && State.Extra == ExtraIndex &&
					State.Alias == Alias && State.Variant == Variant && Index < int(Gun->ReloadShellBindings.size()))
				{
					Gun->TestShell(Section, !Timer && Index >= 0 ? &Gun->ReloadShellBindings[Index] : nullptr, Time);
				}
			});
		}
	}
	if (DrawPositionControls(Hud, B, Extra, Section, Playback.Unbound))
	{
		ReloadShellMarksAvailable = !m_ShellMeshes.empty() && HasReloadCasingMark(Hud);
	}
}
#endif
