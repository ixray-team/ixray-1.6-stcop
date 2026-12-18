#include "xrCore.h"
#include "Analysis.h"
#include "IconsFontAwesome7.h"

#include <imgui.h>
#include <imgui_internal.h>
#include <algorithm>
#include <cmath>

namespace Insights
{
	namespace
	{
		TimerStats& StatsFor(xr_vector<TimerStats>& Table, xr_vector<u32>& Index, u32 Timer)
		{
			if (Timer >= Index.size())
			{
				Index.resize(Timer + 1, None);
			}

			if (Index[Timer] == None)
			{
				Index[Timer] = u32(Table.size());
				TimerStats Item;
				Item.Timer = Timer;
				Item.Min = 1e30;
				Table.push_back(Item);
			}
			return Table[Index[Timer]];
		}

		void AddSample(TimerStats& Item, double Inclusive, double Exclusive)
		{
			Item.Count++;
			Item.Inclusive += Inclusive;
			Item.Exclusive += Exclusive;
			Item.Min = std::min(Item.Min, Inclusive);
			Item.Max = std::max(Item.Max, Inclusive);
		}

		bool TrackSelected(u32 TrackFilter, u32 TrackId)
		{
			return TrackFilter == None || TrackFilter == TrackId;
		}

		// First scope that begins at or after Time. Thread scopes are recorded in begin order and
		// script spans are stored sorted by begin, so every track is begin-ordered.
		u32 FirstScopeAt(const xr_vector<Scope>& Scopes, double Time)
		{
			auto It = std::lower_bound(Scopes.begin(), Scopes.end(), Time, [](const Scope& Item, double Value) { return Item.Begin < Value; });
			return u32(It - Scopes.begin());
		}
	}

	void CollectTimerStats(const TraceData& Data, const TimeRange& Range, u32 TrackFilter, xr_vector<TimerStats>& Out)
	{
		Out.clear();
		xr_vector<u32> Index;
		for (u32 TrackId = 0; TrackId < Data.Tracks.size(); TrackId++)
		{
			const Track& Item = Data.Tracks[TrackId];
			if (!TrackSelected(TrackFilter, TrackId))
			{
				continue;
			}

			for (u32 ScopeIndex = FirstScopeAt(Item.Scopes, Range.Begin); ScopeIndex < Item.Scopes.size(); ScopeIndex++)
			{
				const Scope& Entry = Item.Scopes[ScopeIndex];
				if (Entry.Begin >= Range.End)
				{
					break;
				}
				// A scope still running in a live capture has no final time yet.
				if (!std::isinf(Entry.End))
				{
					AddSample(StatsFor(Out, Index, Entry.Timer), Entry.End - Entry.Begin, Entry.Exclusive);
				}
			}
		}
	}

	void CollectButterfly(const TraceData& Data, const TimeRange& Range, u32 TrackFilter, u32 Timer, xr_vector<TimerStats>& Callers, xr_vector<TimerStats>& Callees)
	{
		Callers.clear();
		Callees.clear();
		if (Timer == None)
		{
			return;
		}

		xr_vector<u32> CallerIndex;
		xr_vector<u32> CalleeIndex;
		const u32 RootTimer = u32(Data.Timers.size());
		for (u32 TrackId = 0; TrackId < Data.Tracks.size(); TrackId++)
		{
			const Track& Item = Data.Tracks[TrackId];
			if (!TrackSelected(TrackFilter, TrackId))
			{
				continue;
			}

			for (u32 ScopeIndex = FirstScopeAt(Item.Scopes, Range.Begin); ScopeIndex < Item.Scopes.size(); ScopeIndex++)
			{
				const Scope& Entry = Item.Scopes[ScopeIndex];
				if (Entry.Begin >= Range.End)
				{
					break;
				}

				if (Entry.Timer != Timer || std::isinf(Entry.End))
				{
					continue;
				}

				const double Duration = Entry.End - Entry.Begin;
				const u32 Caller = Entry.Parent != None ? Item.Scopes[Entry.Parent].Timer : RootTimer;
				AddSample(StatsFor(Callers, CallerIndex, Caller), Duration, Entry.Exclusive);

				// Children follow their parent; the subtree ends at the first scope that is not deeper.
				for (u32 Child = ScopeIndex + 1; Child < Item.Scopes.size() && Item.Scopes[Child].Depth > Entry.Depth; Child++)
				{
					const Scope& Callee = Item.Scopes[Child];
					if (Callee.Parent == ScopeIndex && !std::isinf(Callee.End))
					{
						AddSample(StatsFor(Callees, CalleeIndex, Callee.Timer), Callee.End - Callee.Begin, Callee.Exclusive);
					}
				}
			}
		}
	}

	void FlameTree::Reset(const TraceData& Source)
	{
		Data = &Source;
		Nodes.clear();
		ExtraLabels.clear();
		ExtraIndex.clear();
		Nodes.push_back({ ExtraLabel("All"), None, None, None, 0.0, 0 });
	}

	u32 FlameTree::ExtraLabel(const char* Text)
	{
		auto It = ExtraIndex.find(Text);
		if (It != ExtraIndex.end())
		{
			return u32(Data->Timers.size()) + It->second;
		}

		ExtraIndex.emplace(Text, u32(ExtraLabels.size()));
		ExtraLabels.push_back(Text);
		return u32(Data->Timers.size() + ExtraLabels.size() - 1);
	}

	const char* FlameTree::Label(u32 Id) const
	{
		if (Id < Data->Timers.size())
		{
			return Data->Timers[Id].c_str();
		}

		const u32 Extra = Id - u32(Data->Timers.size());
		return Extra < ExtraLabels.size() ? ExtraLabels[Extra].c_str() : "?";
	}

	void FlameTree::AddPath(const u32* Path, u32 Length, double Value)
	{
		u32 Current = 0;
		Nodes[0].Value += Value;
		for (u32 Step = 0; Step < Length; Step++)
		{
			u32 Child = Nodes[Current].FirstChild;
			u32 Last = None;
			while (Child != None && Nodes[Child].Label != Path[Step])
			{
				Last = Child;
				Child = Nodes[Child].NextSibling;
			}

			if (Child == None)
			{
				Child = u32(Nodes.size());
				Nodes.push_back({ Path[Step], Current, None, None, 0.0, 0 });
				(Last == None ? Nodes[Current].FirstChild : Nodes[Last].NextSibling) = Child;
			}

			Nodes[Child].Value += Value;
			Current = Child;
		}
		Nodes[Current].Count++;
	}

	u32 FlameTree::MaxDepth() const
	{
		u32 Result = 0;
		for (u32 Index = 0; Index < Nodes.size(); Index++)
		{
			u32 Depth = 0;
			for (u32 Parent = Nodes[Index].Parent; Parent != None; Parent = Nodes[Parent].Parent)
			{
				Depth++;
			}
			Result = std::max(Result, Depth);
		}
		return Result;
	}

	void ScopePath(const TraceData& Data, u32 TrackId, u32 ScopeIndex, xr_vector<u32>& Path)
	{
		const size_t Start = Path.size();
		const xr_vector<Scope>& Scopes = Data.Tracks[TrackId].Scopes;
		for (u32 Index = ScopeIndex; Index != None; Index = Scopes[Index].Parent)
		{
			Path.push_back(Scopes[Index].Timer);
		}
		std::reverse(Path.begin() + Start, Path.end());
	}

	void BuildCpuFlame(const TraceData& Data, const TimeRange& Range, u32 TrackFilter, FlameTree& Out)
	{
		Out.Reset(Data);
		xr_vector<u32> Path;
		for (u32 TrackId = 0; TrackId < Data.Tracks.size(); TrackId++)
		{
			const Track& Item = Data.Tracks[TrackId];
			if (!TrackSelected(TrackFilter, TrackId) || Item.Scopes.empty())
			{
				continue;
			}

			const u32 ThreadLabel = Out.ExtraLabel(Item.Name.c_str());
			for (u32 ScopeIndex = FirstScopeAt(Item.Scopes, Range.Begin); ScopeIndex < Item.Scopes.size(); ScopeIndex++)
			{
				const Scope& Entry = Item.Scopes[ScopeIndex];
				if (Entry.Begin >= Range.End)
				{
					break;
				}

				if (std::isinf(Entry.End))
				{
					continue;
				}

				// Self time on its own path: node values then sum up to inclusive time.
				Path.clear();
				Path.push_back(ThreadLabel);
				ScopePath(Data, TrackId, ScopeIndex, Path);
				Out.AddPath(Path.data(), u32(Path.size()), Entry.Exclusive);
			}
		}
	}

	namespace
	{
		xr_string FormatValue(double Value, EFlameUnit Unit)
		{
			return Unit == EFlameUnit::Time ? FormatTime(Value) : FormatBytes(Value);
		}

		bool MatchesSearch(const char* Text, const char* Search)
		{
			if (Search[0] == '\0')
			{
				return false;
			}

			for (const char* Start = Text; *Start != '\0'; Start++)
			{
				const char* Left = Start;
				const char* Right = Search;
				while (*Left != '\0' && *Right != '\0' && tolower(u8(*Left)) == tolower(u8(*Right)))
				{
					Left++;
					Right++;
				}
				if (*Right == '\0')
				{
					return true;
				}
			}
			return false;
		}

		struct PendingNode
		{
			u32 Node;
			double Offset; // left edge in units of the tree's values, relative to the focused node
			u32 Depth;
		};
	}

	void DrawFlameGraph(const char* Id, const FlameTree& Tree, FlameState& State, EFlameUnit Unit)
	{
		if (Tree.Nodes.empty() || !(Tree.Nodes[0].Value > 0.0))
		{
			ImGui::TextDisabled("No samples in the selected range.");
			return;
		}

		if (!std::isfinite(Tree.Nodes[0].Value))
		{
			ImGui::TextColored(ImVec4(1.0f, 0.45f, 0.4f, 1.0f), "The capture has invalid sample values; the flame graph cannot be drawn.");
			return;
		}

		if (State.Focus >= Tree.Nodes.size() || !(Tree.Nodes[State.Focus].Value > 0.0))
		{
			State.Reset();
		}

		// Toolbar: breadcrumb of the focused path, search and zoom reset.
		xr_vector<u32> Trail;
		for (u32 Node = State.Focus; Node != None; Node = Tree.Nodes[Node].Parent)
		{
			Trail.push_back(Node);
		}
		for (size_t Index = Trail.size(); Index-- > 0;)
		{
			ImGui::PushID(int(Index));
			if (ImGui::SmallButton(Tree.Label(Tree.Nodes[Trail[Index]].Label)))
			{
				State.Focus = Trail[Index];
				State.ZoomBegin = 0.0;
				State.ZoomEnd = 1.0;
			}
			ImGui::PopID();
			ImGui::SameLine(0.0f, 2.0f);
			if (Index != 0)
			{
				ImGui::TextDisabled(">");
				ImGui::SameLine(0.0f, 2.0f);
			}
		}

		ImGui::SameLine(0.0f, 16.0f);
		ImGui::SetNextItemWidth(200.0f);
		ImGui::InputTextWithHint("##FlameSearch", "Highlight...", State.Search, sizeof(State.Search));
		ImGui::SameLine();
		ImGui::BeginDisabled(State.ZoomBegin == 0.0 && State.ZoomEnd == 1.0);
		if (ImGui::SmallButton(ICON_FA_ROTATE_LEFT " Reset zoom"))
		{
			State.ZoomBegin = 0.0;
			State.ZoomEnd = 1.0;
		}
		ImGui::EndDisabled();

		const FlameTree::Node& FocusNode = Tree.Nodes[State.Focus];
		const double Total = Tree.Nodes[0].Value;
		ImGui::SameLine();
		ImGui::TextDisabled("%s (%.1f%% of all), %u call paths", FormatValue(FocusNode.Value, Unit).c_str(), FocusNode.Value / Total * 100.0, u32(Tree.Nodes.size() - 1));

		// The wheel zooms; the child scrolls only with Ctrl+wheel or the scrollbar.
		ImGui::BeginChild(Id, ImVec2(0, 0), ImGuiChildFlags_Borders, ImGuiWindowFlags_NoScrollWithMouse);
		ImDrawList* DrawList = ImGui::GetWindowDrawList();
		const ImVec2 Origin = ImGui::GetCursorScreenPos();
		const float Width = std::max(ImGui::GetContentRegionAvail().x, 50.0f);
		const float RowHeight = ImGui::GetTextLineHeight() + 6.0f;
		const float ClipTop = ImGui::GetWindowPos().y;
		const float ClipBottom = ClipTop + ImGui::GetWindowHeight();
		const bool HasSearch = State.Search[0] != '\0';

		// Screen X of a value offset inside the focused node.
		const double ZoomWidth = std::max(State.ZoomEnd - State.ZoomBegin, 1e-9);
		const double PixelsPerUnit = double(Width) / (FocusNode.Value * ZoomWidth);
		const double ViewOffset = State.ZoomBegin * FocusNode.Value;
		auto ToX = [&](double Offset) { return Origin.x + float((Offset - ViewOffset) * PixelsPerUnit); };

		u32 Hovered = None;
		u32 MaxDepth = 0;
		xr_vector<PendingNode> Stack;
		xr_vector<u32> Children;
		Stack.push_back({ State.Focus, 0.0, 0 });
		while (!Stack.empty())
		{
			const PendingNode Item = Stack.back();
			Stack.pop_back();
			const FlameTree::Node& Node = Tree.Nodes[Item.Node];
			MaxDepth = std::max(MaxDepth, Item.Depth);

			const float X0 = ToX(Item.Offset);
			const float X1 = ToX(Item.Offset + Node.Value);
			if (X1 < Origin.x || X0 > Origin.x + Width || X1 - X0 < 1.0f)
			{
				// Off screen or thinner than a pixel: so are all of its callees.
				continue;
			}

			const float Top = Origin.y + float(Item.Depth) * RowHeight;
			const ImVec2 Min(std::max(X0, Origin.x - 1.0f), Top);
			const ImVec2 Max(std::min(X1, Origin.x + Width + 1.0f) - 1.0f, Top + RowHeight - 1.0f);
			if (Max.y >= ClipTop && Min.y <= ClipBottom)
			{
				const char* Name = Tree.Label(Node.Label);
				const bool Match = MatchesSearch(Name, State.Search);
				DrawList->AddRectFilled(Min, ImVec2(std::max(Max.x, Min.x + 1.0f), Max.y), NameColor(Name, HasSearch && !Match ? 0.25f : 1.0f), 2.0f);
				if (Match)
				{
					DrawList->AddRect(Min, Max, IM_COL32(255, 230, 80, 255), 2.0f, 0, 2.0f);
				}

				if (Max.x - Min.x > 30.0f)
				{
					string256 Text;
					xr_sprintf(Text, "%s  %s", Name, FormatValue(Node.Value, Unit).c_str());
					DrawList->PushClipRect(Min, Max, true);
					DrawList->AddText(ImVec2(Min.x + 4.0f, Min.y + 3.0f), HasSearch && !Match ? IM_COL32(20, 20, 20, 110) : IM_COL32(12, 12, 12, 255), Text);
					DrawList->PopClipRect();
				}

				if (ImGui::IsWindowHovered() && ImGui::IsMouseHoveringRect(Min, Max))
				{
					Hovered = Item.Node;
					DrawList->AddRect(Min, Max, IM_COL32(255, 255, 255, 230), 2.0f, 0, 1.5f);
				}
			}

			// Heaviest callee leftmost.
			Children.clear();
			for (u32 Child = Node.FirstChild; Child != None; Child = Tree.Nodes[Child].NextSibling)
			{
				Children.push_back(Child);
			}
			std::sort(Children.begin(), Children.end(), [&](u32 Left, u32 Right) { return Tree.Nodes[Left].Value > Tree.Nodes[Right].Value; });
			double ChildOffset = Item.Offset;
			for (u32 Child : Children)
			{
				Stack.push_back({ Child, ChildOffset, Item.Depth + 1 });
				ChildOffset += Tree.Nodes[Child].Value;
			}
		}

		// Reserve the canvas so the panel scrolls vertically for deep trees.
		ImGui::Dummy(ImVec2(Width, float(MaxDepth + 1) * RowHeight));

		ImGuiIO& Io = ImGui::GetIO();
		const bool CanvasHovered = ImGui::IsWindowHovered();
		if (CanvasHovered && Io.MouseWheel != 0.0f && !Io.KeyCtrl)
		{
			const double Anchor = State.ZoomBegin + double(Io.MousePos.x - Origin.x) / Width * ZoomWidth;
			const double NewWidth = std::clamp(ZoomWidth * (Io.MouseWheel > 0.0f ? 0.8 : 1.25), 1e-6, 1.0);
			const double Ratio = NewWidth / ZoomWidth;
			State.ZoomBegin = std::clamp(Anchor - (Anchor - State.ZoomBegin) * Ratio, 0.0, 1.0 - NewWidth);
			State.ZoomEnd = State.ZoomBegin + NewWidth;
		}
		else if (CanvasHovered && Io.MouseWheel != 0.0f)
		{
			ImGui::SetScrollY(ImGui::GetScrollY() - Io.MouseWheel * RowHeight * 3.0f);
		}

		if (CanvasHovered && (ImGui::IsMouseDragging(ImGuiMouseButton_Middle) || ImGui::IsMouseDragging(ImGuiMouseButton_Right, 4.0f)))
		{
			const double Shift = -double(Io.MouseDelta.x) / Width * ZoomWidth;
			State.ZoomBegin = std::clamp(State.ZoomBegin + Shift, 0.0, 1.0 - ZoomWidth);
			State.ZoomEnd = State.ZoomBegin + ZoomWidth;
		}

		if (Hovered != None)
		{
			const FlameTree::Node& Node = Tree.Nodes[Hovered];
			double ChildrenValue = 0.0;
			for (u32 Child = Node.FirstChild; Child != None; Child = Tree.Nodes[Child].NextSibling)
			{
				ChildrenValue += Tree.Nodes[Child].Value;
			}

			ImGui::BeginTooltip();
			ImGui::TextUnformatted(Tree.Label(Node.Label));
			ImGui::Separator();
			ImGui::Text("Total: %s", FormatValue(Node.Value, Unit).c_str());
			ImGui::Text("Self: %s", FormatValue(std::max(Node.Value - ChildrenValue, 0.0), Unit).c_str());
			ImGui::Text("Of all: %.2f%%", Node.Value / Total * 100.0);
			if (Node.Parent != None && Tree.Nodes[Node.Parent].Value > 0)
			{
				ImGui::Text("Of parent: %.2f%%", Node.Value / Tree.Nodes[Node.Parent].Value * 100.0);
			}
			if (Node.Count != 0)
			{
				ImGui::Text("Samples ending here: %llu", (unsigned long long)Node.Count);
			}
			ImGui::TextDisabled("Click: focus. Right-click: parent. Wheel: zoom.");
			ImGui::EndTooltip();

			if (ImGui::IsMouseClicked(ImGuiMouseButton_Left))
			{
				State.Focus = Hovered;
				State.ZoomBegin = 0.0;
				State.ZoomEnd = 1.0;
			}
		}

		if (CanvasHovered && ImGui::IsMouseReleased(ImGuiMouseButton_Right) && !ImGui::IsMouseDragPastThreshold(ImGuiMouseButton_Right, 4.0f) &&
			Tree.Nodes[State.Focus].Parent != None)
		{
			State.Focus = Tree.Nodes[State.Focus].Parent;
			State.ZoomBegin = 0.0;
			State.ZoomEnd = 1.0;
		}
		ImGui::EndChild();
	}
}
