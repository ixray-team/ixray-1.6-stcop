#include "xrCore.h"
#include "MemoryView.h"
#include "IconsFontAwesome7.h"

#include <imgui.h>
#include <imgui_internal.h>
#include <algorithm>
#include <cmath>
#include <iterator>

namespace Insights
{
	namespace
	{
		// Fits the header and a typical value ("+999.99 MiB", "0x00007FF6DEADBEEF"), so numbers keep their units.
		float ColumnWidth(const char* Header)
		{
			const float Value = ImGui::CalcTextSize(xr_strcmp(Header, "Address") == 0 ? "0x00007FF6DEADBEEF" : "+999.99 MiB").x;
			return std::max(ImGui::CalcTextSize(Header).x, Value) + 10.0f;
		}
	}

	namespace
	{
		const char* QueryNames[] = {
			"Live at A",
			"Allocated in A..B, still live at B (growth, leaks)",
			"Allocated and freed in A..B (short-lived)",
			"Allocated in A..B",
			"Freed in A..B",
			"Live at the end of the capture",
		};

		const char* GroupNames[] = {
			"None (every allocation)",
			"Tag",
			"Thread",
			"Innermost scope",
			"Function (call stack)",
			"Module (call stack)",
		};

		static_assert(std::size(QueryNames) == size_t(MemoryView::EQuery::Count));
		static_assert(std::size(GroupNames) == size_t(MemoryView::EGroup::Count));

		bool Matches(MemoryView::EQuery Query, const Allocation& Block, double A, double B)
		{
			switch (Query)
			{
			case MemoryView::EQuery::LiveAtA: return Block.AllocTime <= A && Block.FreeTime > A;
			case MemoryView::EQuery::GrowthAToB: return Block.AllocTime >= A && Block.AllocTime < B && Block.FreeTime > B;
			case MemoryView::EQuery::ShortLivedAToB: return Block.AllocTime >= A && Block.AllocTime < B && Block.FreeTime <= B;
			case MemoryView::EQuery::AllocatedAToB: return Block.AllocTime >= A && Block.AllocTime < B;
			case MemoryView::EQuery::FreedAToB: return Block.FreeTime >= A && Block.FreeTime < B;
			case MemoryView::EQuery::LiveAtEnd: return std::isinf(Block.FreeTime);
			default: return false;
			}
		}

		bool ContainsText(const char* Text, const char* Filter)
		{
			if (Filter[0] == '\0')
			{
				return true;
			}

			for (const char* Start = Text; *Start != '\0'; Start++)
			{
				const char* Left = Start;
				const char* Right = Filter;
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

		constexpr u32 PlotColors[] = {
			IM_COL32(255, 160, 60, 255), IM_COL32(120, 200, 255, 255), IM_COL32(150, 230, 120, 255), IM_COL32(230, 120, 220, 255),
			IM_COL32(255, 230, 100, 255), IM_COL32(120, 255, 220, 255), IM_COL32(255, 120, 120, 255), IM_COL32(180, 160, 255, 255),
		};
	}

	void MemoryView::Reset(const TraceData& Data)
	{
		ViewStart = 0;
		ViewDuration = std::max(Data.Duration, 1e-3);
		MarkerA = Data.Duration * 0.25;
		MarkerB = Data.Duration * 0.75;
		PlotTags.assign(Data.Tags.size(), 0);
		Follow = true;
		ShowAllocations = false;
		ResultValid = false;
		GroupsValid = false;
		Result.clear();
		Groups.clear();
		FlameView.Reset();
		Symbols.Reset(Data);
		StackPaths.clear();
		StackPathReady.clear();
		InternedNames.clear();
		InternedIds.clear();
		SelectedAllocation = None;
		FlameByStacks = Data.HasStacks();
		Functions.clear();
		FunctionsValid = false;
	}

	u32 MemoryView::Intern(const xr_string& Name)
	{
		auto It = InternedIds.find(Name);
		if (It != InternedIds.end())
		{
			return It->second;
		}
		InternedIds.emplace(Name, u32(InternedNames.size()));
		InternedNames.push_back(Name);
		return u32(InternedNames.size() - 1);
	}

	const xr_vector<u64>& MemoryView::StackPath(u32 Stack)
	{
		if (StackPaths.size() <= Stack)
		{
			StackPaths.resize(Stack + 1);
			StackPathReady.resize(Stack + 1, 0);
		}
		if (StackPathReady[Stack] == 0)
		{
			Symbols.CallPath(Stack, HideAllocatorFrames, StackPaths[Stack]);
			StackPathReady[Stack] = 1;
		}
		return StackPaths[Stack];
	}

	u64 MemoryView::LeafFrame(const Allocation& Block)
	{
		if (Block.Stack == None)
		{
			return 0;
		}
		const xr_vector<u64>& Path = StackPath(Block.Stack);
		return Path.empty() ? 0 : Path.back();
	}

	void MemoryView::BuildLayout(u32 DockId)
	{
		ImGuiID Top = 0;
		ImGuiID Bottom = 0;
		ImGui::DockBuilderSplitNode(DockId, ImGuiDir_Up, 0.45f, &Top, &Bottom);
		ImGuiID Right = 0;
		ImGuiID Left = 0;
		ImGui::DockBuilderSplitNode(Bottom, ImGuiDir_Right, 0.35f, &Right, &Left);

		ImGui::DockBuilderDockWindow(GraphWindow, Top);
		ImGui::DockBuilderDockWindow(TagsWindow, Left);
		ImGui::DockBuilderDockWindow(ThreadsWindow, Left);
		ImGui::DockBuilderDockWindow(FunctionsWindow, Left);
		ImGui::DockBuilderDockWindow(QueriesWindow, Right);
	}

	void MemoryView::Draw(const TraceData& Data)
	{
		if (!Data.HasMemory())
		{
			for (const char* Window : { GraphWindow, TagsWindow, ThreadsWindow, FunctionsWindow, QueriesWindow })
			{
				if (ImGui::Begin(Window))
				{
					ImGui::TextDisabled("This capture has no memory channel. Start it with \"trace_start memory\" or \"trace_start all\".");
				}
				ImGui::End();
			}
			return;
		}

		// Tags appear while a live capture streams in; the series only cover published tags.
		if (PlotTags.size() < Data.Tags.size())
		{
			PlotTags.resize(Data.Tags.size(), 0);
		}
		if (Data.Live && Follow)
		{
			ViewStart = 0;
			ViewDuration = std::max(Data.Duration, 1e-3);
		}

		SymbolsDirty |= Symbols.Update();
		if (SymbolsDirty && ImGui::GetTime() - SymbolsRebuildTime > 0.5)
		{
			SymbolsDirty = false;
			SymbolsRebuildTime = ImGui::GetTime();
			StackPaths.clear();
			StackPathReady.clear();
			GroupsValid = false;
			FunctionsSymbolsStale = FunctionsValid;
			if (ResultValid)
			{
				BuildFlame(Data);
			}
		}

		DrawGraph(Data);
		DrawTags(Data);
		DrawThreads(Data);
		DrawFunctions(Data);
		DrawQueries(Data);
		DrawAllocations(Data);
	}

	u32 MemoryView::ScopeTimer(const TraceData& Data, const Allocation& Block) const
	{
		if (Block.Scope != None)
		{
			return Data.Tracks[Block.Track].Scopes[Block.Scope].Timer;
		}
		return Block.Timer;
	}

	const char* MemoryView::GroupName(const TraceData& Data, u32 Key) const
	{
		switch (Group)
		{
		case EGroup::Tag: return Data.Tags[Key].Name.c_str();
		case EGroup::Thread: return Data.Tracks[Key].Name.c_str();
		case EGroup::Scope: return Key != None ? Data.Timers[Key].c_str() : "<no scope>";
		case EGroup::Function:
		case EGroup::Module: return Key != None ? InternedNames[Key].c_str() : "<no call stack>";
		default: return "";
		}
	}

	void MemoryView::RunQuery(const TraceData& Data)
	{
		const double A = std::min(MarkerA, MarkerB);
		const double B = std::max(MarkerA, MarkerB);
		Result.clear();
		ResultBytes = 0;
		for (u32 Index = 0; Index < Data.Allocations.size(); Index++)
		{
			const Allocation& Block = Data.Allocations[Index];
			if (Matches(Query, Block, A, B))
			{
				Result.push_back(Index);
				ResultBytes += Block.Size;
			}
		}

		std::sort(Result.begin(), Result.end(), [&](u32 Left, u32 Right) { return Data.Allocations[Left].Size > Data.Allocations[Right].Size; });

		BuildFlame(Data);
		ResultValid = true;
		ResultQuery = Query;
		ResultA = A;
		ResultB = B;
		GroupsValid = false;
		ShowAllocations = true;
		SelectedAllocation = None;
	}

	void MemoryView::BuildFlame(const TraceData& Data)
	{
		Flame.Reset(Data);
		FlameView.Reset();
		xr_vector<u32> Path;
		const bool UseStacks = FlameByStacks && Data.HasStacks();
		for (u32 Index : Result)
		{
			const Allocation& Block = Data.Allocations[Index];
			if (UseStacks)
			{
				// Thread, then the call stack from the outermost caller; inverted puts the allocating function on top.
				Path.clear();
				if (Block.Stack == None)
				{
					Path.push_back(Flame.ExtraLabel("<not sampled>"));
				}
				else
				{
					for (u64 Frame : StackPath(Block.Stack))
					{
						const Symbolizer::Symbol& Symbol = Symbols.Resolve(Frame);
						Path.push_back(Flame.ExtraLabel(Symbol.Function.c_str()));
					}
				}

				if (FlameInverted)
				{
					std::reverse(Path.begin(), Path.end());
				}
				else
				{
					Path.insert(Path.begin(), Flame.ExtraLabel(Data.Tracks[Block.Track].Name.c_str()));
				}
				Flame.AddPath(Path.data(), u32(Path.size()), double(Block.Size));
				continue;
			}

			Path.clear();
			Path.push_back(Flame.ExtraLabel(Data.Tracks[Block.Track].Name.c_str()));
			if (Block.Scope != None)
			{
				ScopePath(Data, Block.Track, Block.Scope, Path);
			}
			else if (Block.Timer != None)
			{
				Path.push_back(Block.Timer);
			}
			else
			{
				Path.push_back(Flame.ExtraLabel("<no scope>"));
			}
			Flame.AddPath(Path.data(), u32(Path.size()), double(Block.Size));
		}
	}

	void MemoryView::BuildGroups(const TraceData& Data)
	{
		Groups.clear();
		xr_hash_map<u32, u32> Rows;
		for (u32 Index : Result)
		{
			const Allocation& Block = Data.Allocations[Index];
			u32 Key = None;
			switch (Group)
			{
			case EGroup::Tag: Key = Block.Tag; break;
			case EGroup::Thread: Key = Block.Track; break;
			case EGroup::Scope: Key = ScopeTimer(Data, Block); break;
			case EGroup::Function:
			case EGroup::Module:
				if (const u64 Leaf = LeafFrame(Block); Leaf != 0)
				{
					const Symbolizer::Symbol& Symbol = Symbols.Resolve(Leaf);
					Key = Intern(Group == EGroup::Function ? Symbol.Function : (Symbol.Module.empty() ? xr_string("<unknown module>") : Symbol.Module));
				}
				break;
			default: break;
			}

			auto It = Rows.find(Key);
			if (It == Rows.end())
			{
				It = Rows.emplace(Key, u32(Groups.size())).first;
				Groups.push_back({ Key, 0, 0 });
			}
			Groups[It->second].Count++;
			Groups[It->second].Bytes += Block.Size;
		}

		std::sort(Groups.begin(), Groups.end(), [](const GroupRow& Left, const GroupRow& Right) { return Left.Bytes > Right.Bytes; });
		GroupsValid = true;
	}

	void MemoryView::DrawGraph(const TraceData& Data)
	{
		if (!ImGui::Begin(GraphWindow))
		{
			ImGui::End();
			return;
		}

		const MemorySeries& Series = Data.Memory;
		if (ImGui::Button(ICON_FA_EXPAND " Fit"))
		{
			ViewStart = 0;
			ViewDuration = std::max(Data.Duration, 1e-3);
		}
		ImGui::SameLine();
		ImGui::Text("A: %s   B: %s   live A: %s   live B: %s", FormatTime(MarkerA).c_str(), FormatTime(MarkerB).c_str(),
			FormatBytes(Series.Total[Data.MemoryBucket(MarkerA)]).c_str(), FormatBytes(Series.Total[Data.MemoryBucket(MarkerB)]).c_str());
		ImGui::SameLine();
		ImGui::TextDisabled("(left click: A, right click: B, wheel: zoom, middle drag: pan)");

		const ImVec2 Origin = ImGui::GetCursorScreenPos();
		const ImVec2 Size(std::max(ImGui::GetContentRegionAvail().x, 100.0f), std::max(ImGui::GetContentRegionAvail().y, 60.0f));
		ImGui::InvisibleButton("##MemoryCanvas", Size, ImGuiButtonFlags_MouseButtonLeft | ImGuiButtonFlags_MouseButtonRight | ImGuiButtonFlags_MouseButtonMiddle);
		const bool Hovered = ImGui::IsItemHovered();
		ImDrawList* DrawList = ImGui::GetWindowDrawList();
		DrawList->AddRectFilled(Origin, ImVec2(Origin.x + Size.x, Origin.y + Size.y), IM_COL32(22, 22, 26, 255));

		const float AxisHeight = ImGui::GetTextLineHeight() + 4.0f;
		const float PlotBottom = Origin.y + Size.y - AxisHeight;
		const float PlotHeight = std::max(PlotBottom - Origin.y - 4.0f, 10.0f);
		const double SecondsPerPixel = ViewDuration / Size.x;
		auto ToX = [&](double Time) { return Origin.x + float((Time - ViewStart) / SecondsPerPixel); };
		auto ToTime = [&](float X) { return ViewStart + double(X - Origin.x) * SecondsPerPixel; };

		// Y scale: the highest plotted value in the visible range.
		const u32 Columns = u32(Size.x);
		double MaxValue = 1.0;
		for (u32 Column = 0; Column < Columns; Column++)
		{
			const u32 Bucket = Data.MemoryBucket(ToTime(Origin.x + Column));
			MaxValue = std::max(MaxValue, double(Series.TotalPeak[Bucket]));
		}
		auto ToY = [&](double Value) { return PlotBottom - float(Value / MaxValue) * PlotHeight; };

		// Horizontal grid with byte labels.
		for (int Line = 1; Line <= 4; Line++)
		{
			const double Value = MaxValue * Line / 4.0;
			const float Y = ToY(Value);
			DrawList->AddLine(ImVec2(Origin.x, Y), ImVec2(Origin.x + Size.x, Y), IM_COL32(60, 60, 70, 255));
			DrawList->AddText(ImVec2(Origin.x + 4.0f, Y + 1.0f), IM_COL32(150, 150, 160, 255), FormatBytes(Value).c_str());
		}

		xr_vector<ImVec2> Points(Columns);
		auto PlotSeries = [&](const xr_vector<float>& Values, u32 Color, float Thickness)
		{
			for (u32 Column = 0; Column < Columns; Column++)
			{
				const float X = Origin.x + float(Column);
				Points[Column] = ImVec2(X, ToY(Values[Data.MemoryBucket(ToTime(X))]));
			}
			DrawList->AddPolyline(Points.data(), int(Points.size()), Color, ImDrawFlags_None, Thickness);
		};

		if (Columns > 1)
		{
			PlotSeries(Series.TotalPeak, IM_COL32(110, 110, 140, 160), 1.0f);
			PlotSeries(Series.Total, IM_COL32(235, 235, 235, 255), 2.0f);
			u32 ColorIndex = 0;
			for (u32 Tag = 0; Tag < Series.PerTag.size(); Tag++)
			{
				if (PlotTags[Tag] != 0)
				{
					PlotSeries(Series.PerTag[Tag], PlotColors[ColorIndex++ % std::size(PlotColors)], 1.5f);
				}
			}
		}

		// Time axis
		DrawList->AddLine(ImVec2(Origin.x, PlotBottom), ImVec2(Origin.x + Size.x, PlotBottom), IM_COL32(120, 120, 130, 255));
		const double RawStep = SecondsPerPixel * 100.0;
		const double Power = std::pow(10.0, std::floor(std::log10(RawStep)));
		const double Step = (RawStep / Power <= 2.0 ? 2.0 : RawStep / Power <= 5.0 ? 5.0 : 10.0) * Power;
		for (double Tick = std::floor(ViewStart / Step) * Step; Tick < ViewStart + ViewDuration; Tick += Step)
		{
			const float X = ToX(Tick);
			DrawList->AddLine(ImVec2(X, PlotBottom), ImVec2(X, PlotBottom + 4.0f), IM_COL32(150, 150, 160, 255));
			DrawList->AddText(ImVec2(X + 2.0f, PlotBottom + 2.0f), IM_COL32(150, 150, 160, 255), FormatTime(Tick).c_str());
		}

		// Query range and markers
		const float AX = ToX(MarkerA);
		const float BX = ToX(MarkerB);
		DrawList->AddRectFilled(ImVec2(std::min(AX, BX), Origin.y), ImVec2(std::max(AX, BX), PlotBottom), IM_COL32(90, 150, 255, 28));
		DrawList->AddLine(ImVec2(AX, Origin.y), ImVec2(AX, PlotBottom), IM_COL32(110, 220, 110, 255), 2.0f);
		DrawList->AddText(ImVec2(AX + 3.0f, Origin.y + 2.0f), IM_COL32(110, 220, 110, 255), "A");
		DrawList->AddLine(ImVec2(BX, Origin.y), ImVec2(BX, PlotBottom), IM_COL32(240, 120, 110, 255), 2.0f);
		DrawList->AddText(ImVec2(BX + 3.0f, Origin.y + 2.0f), IM_COL32(240, 120, 110, 255), "B");

		ImGuiIO& Io = ImGui::GetIO();
		if (Hovered)
		{
			const double MouseTime = ToTime(Io.MousePos.x);
			const u32 Bucket = Data.MemoryBucket(MouseTime);
			DrawList->AddLine(ImVec2(Io.MousePos.x, Origin.y), ImVec2(Io.MousePos.x, PlotBottom), IM_COL32(255, 255, 255, 60));
			ImGui::BeginTooltip();
			ImGui::Text("%s", FormatTime(MouseTime).c_str());
			ImGui::Text("Live: %s (peak in sample %s)", FormatBytes(Series.Total[Bucket]).c_str(), FormatBytes(Series.TotalPeak[Bucket]).c_str());
			for (u32 Tag = 0; Tag < Series.PerTag.size(); Tag++)
			{
				if (PlotTags[Tag] != 0)
				{
					ImGui::Text("%s: %s", Data.Tags[Tag].Name.c_str(), FormatBytes(Series.PerTag[Tag][Bucket]).c_str());
				}
			}
			ImGui::EndTooltip();

			if (ImGui::IsMouseClicked(ImGuiMouseButton_Left))
			{
				MarkerA = std::clamp(MouseTime, 0.0, Data.Duration);
			}
			if (ImGui::IsMouseClicked(ImGuiMouseButton_Right))
			{
				MarkerB = std::clamp(MouseTime, 0.0, Data.Duration);
			}
			if (Io.MouseWheel != 0.0f)
			{
				Follow = false;
				const double Factor = Io.MouseWheel > 0 ? 0.8 : 1.25;
				const double NewDuration = std::clamp(ViewDuration * Factor, 1e-5, std::max(Data.Duration * 1.5, 1e-3));
				ViewStart = MouseTime - (MouseTime - ViewStart) * (NewDuration / ViewDuration);
				ViewDuration = NewDuration;
			}
			if (ImGui::IsMouseDragging(ImGuiMouseButton_Middle))
			{
				Follow = false;
				ViewStart -= Io.MouseDelta.x * SecondsPerPixel;
			}
		}
		ImGui::End();
	}

	void MemoryView::DrawTags(const TraceData& Data)
	{
		if (!ImGui::Begin(TagsWindow))
		{
			ImGui::End();
			return;
		}

		const MemorySeries& Series = Data.Memory;
		const u32 BucketA = Data.MemoryBucket(MarkerA);
		const u32 BucketB = Data.MemoryBucket(MarkerB);
		constexpr ImGuiTableFlags Flags = ImGuiTableFlags_RowBg | ImGuiTableFlags_Borders | ImGuiTableFlags_Resizable | ImGuiTableFlags_ScrollY | ImGuiTableFlags_SizingFixedFit;
		if (ImGui::BeginTable("##Tags", 9, Flags))
		{
			ImGui::TableSetupScrollFreeze(0, 1);
			ImGui::TableSetupColumn("Plot", ImGuiTableColumnFlags_WidthFixed, ImGui::GetFrameHeight() + 4.0f);
			ImGui::TableSetupColumn("Tag", ImGuiTableColumnFlags_WidthStretch);
			ImGui::TableSetupColumn("Live at A", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Live at A"));
			ImGui::TableSetupColumn("Live at B", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Live at B"));
			ImGui::TableSetupColumn("B - A", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("B - A"));
			ImGui::TableSetupColumn("Peak", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Peak"));
			ImGui::TableSetupColumn("At end", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("At end"));
			ImGui::TableSetupColumn("Allocations", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Allocations"));
			ImGui::TableSetupColumn("Allocated", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Allocated"));
			ImGui::TableHeadersRow();

			for (u32 Tag = 0; Tag < Series.PerTag.size(); Tag++)
			{
				const TagInfo& Info = Data.Tags[Tag];
				const double LiveA = Series.PerTag[Tag][BucketA];
				const double LiveB = Series.PerTag[Tag][BucketB];
				ImGui::TableNextRow();
				ImGui::PushID(int(Tag));
				ImGui::TableNextColumn();
				bool Plot = PlotTags[Tag] != 0;
				if (ImGui::Checkbox("##Plot", &Plot))
				{
					PlotTags[Tag] = Plot ? 1 : 0;
				}
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(Info.Name.c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(LiveA).c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(LiveB).c_str());
				ImGui::TableNextColumn();
				ImGui::TextColored(LiveB > LiveA ? ImVec4(1.0f, 0.55f, 0.5f, 1.0f) : ImVec4(0.6f, 0.9f, 0.6f, 1.0f), "%s%s", LiveB > LiveA ? "+" : "", FormatBytes(LiveB - LiveA).c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(Info.PeakBytes).c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(Info.FinalBytes).c_str());
				ImGui::TableNextColumn();
				ImGui::Text("%llu", (unsigned long long)Info.AllocCount);
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(double(Info.AllocBytes)).c_str());
				ImGui::PopID();
			}
			ImGui::EndTable();
		}
		ImGui::End();
	}

	void MemoryView::DrawThreads(const TraceData& Data)
	{
		if (!ImGui::Begin(ThreadsWindow))
		{
			ImGui::End();
			return;
		}

		constexpr ImGuiTableFlags Flags = ImGuiTableFlags_RowBg | ImGuiTableFlags_Borders | ImGuiTableFlags_Resizable | ImGuiTableFlags_ScrollY | ImGuiTableFlags_SizingFixedFit;
		if (ImGui::BeginTable("##Threads", 6, Flags))
		{
			ImGui::TableSetupScrollFreeze(0, 1);
			ImGui::TableSetupColumn("Thread", ImGuiTableColumnFlags_WidthStretch);
			ImGui::TableSetupColumn("Allocations", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Allocations"));
			ImGui::TableSetupColumn("Frees", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Frees"));
			ImGui::TableSetupColumn("Allocated", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Allocated"));
			ImGui::TableSetupColumn("Freed", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Freed"));
			ImGui::TableSetupColumn("Allocated - freed", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Allocated - freed"));
			ImGui::TableHeadersRow();

			for (u32 TrackId = 0; TrackId < Data.ThreadStats.size(); TrackId++)
			{
				const ThreadMemory& Stats = Data.ThreadStats[TrackId];
				if (Stats.AllocCount == 0 && Stats.FreeCount == 0)
				{
					continue;
				}

				ImGui::TableNextRow();
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(Data.Tracks[TrackId].Name.c_str());
				ImGui::TableNextColumn();
				ImGui::Text("%llu", (unsigned long long)Stats.AllocCount);
				ImGui::TableNextColumn();
				ImGui::Text("%llu", (unsigned long long)Stats.FreeCount);
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(double(Stats.AllocBytes)).c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(double(Stats.FreedBytes)).c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(double(Stats.AllocBytes) - double(Stats.FreedBytes)).c_str());
			}
			ImGui::EndTable();
		}
		ImGui::TextDisabled("Frees count on the thread that releases the block.");
		ImGui::End();
	}

	void MemoryView::BuildFunctions(const TraceData& Data)
	{
		const double A = std::min(MarkerA, MarkerB);
		const double B = std::max(MarkerA, MarkerB);
		Functions.clear();
		FunctionsUnsampled = 0;
		xr_hash_map<u64, u32> Rows; // key: interned function name
		for (const Allocation& Block : Data.Allocations)
		{
			const u64 Leaf = LeafFrame(Block);
			if (Leaf == 0)
			{
				FunctionsUnsampled += double(Block.Size);
				continue;
			}

			const Symbolizer::Symbol& Symbol = Symbols.Resolve(Leaf);
			const u32 Name = Intern(Symbol.Function);
			auto It = Rows.find(Name);
			if (It == Rows.end())
			{
				It = Rows.emplace(Name, u32(Functions.size())).first;
				Functions.push_back({ Name, Intern(Symbol.Module) });
			}

			FunctionRow& Row = Functions[It->second];
			Row.Count++;
			Row.Allocated += double(Block.Size);
			if (Block.AllocTime <= A && Block.FreeTime > A)
			{
				Row.LiveA += double(Block.Size);
			}
			if (Block.AllocTime <= B && Block.FreeTime > B)
			{
				Row.LiveB += double(Block.Size);
			}
		}

		FunctionsA = MarkerA;
		FunctionsB = MarkerB;
		FunctionsSymbolsStale = false;
		FunctionsRevision = Data.Revision;
		FunctionsValid = true;
	}

	void MemoryView::DrawFunctions(const TraceData& Data)
	{
		if (!ImGui::Begin(FunctionsWindow))
		{
			ImGui::End();
			return;
		}

		if (!Data.HasStacks())
		{
			ImGui::TextColored(ImVec4(1.0f, 0.75f, 0.35f, 1.0f), "This capture has no call stacks.");
			ImGui::TextWrapped("Memory per function (resolved from the PDBs) needs the stacks channel: \"With call stacks\" in xrInsights, "
				"Debug -> Trace Capture -> CPU + Memory + Call stacks, trace_start cpu,memory,stacks or -trace=cpu,memory,stacks.");
			ImGui::End();
			return;
		}

		// Resolving symbols can take seconds for a large PDB, so the table is built on request, not every frame.
		const bool Stale = !FunctionsValid || FunctionsA != MarkerA || FunctionsB != MarkerB || FunctionsRevision != Data.Revision || FunctionsSymbolsStale;
		if (Symbols.PendingCount() != 0)
		{
			ImGui::TextColored(ImVec4(0.6f, 0.8f, 1.0f, 1.0f), "Resolving symbols in the background: %u addresses left", Symbols.PendingCount());
		}
		if (ImGui::Button(FunctionsValid ? ICON_FA_ROTATE " Refresh" : ICON_FA_HAMMER " Build", ImVec2(100.0f, 0.0f)) || (!FunctionsValid && !Data.Live))
		{
			BuildFunctions(Data);
		}
		ImGui::SameLine();
		if (Stale && FunctionsValid)
		{
			ImGui::TextColored(ImVec4(1.0f, 0.75f, 0.35f, 1.0f), "A, B, the data or symbol names changed: press Refresh");
			ImGui::SameLine();
		}
		if (ImGui::Checkbox("Hide allocator frames", &HideAllocatorFrames))
		{
			StackPaths.clear();
			StackPathReady.clear();
			GroupsValid = false;
			BuildFunctions(Data);
		}
		ImGui::SameLine();
		ImGui::SetNextItemWidth(-1.0f);
		ImGui::InputTextWithHint("##FunctionFilter", "Filter by function or module", FunctionFilter, sizeof(FunctionFilter));
		if (FunctionsUnsampled > 0)
		{
			ImGui::TextDisabled("Not sampled (trace_stack_every): %s allocated", FormatBytes(FunctionsUnsampled).c_str());
		}

		constexpr ImGuiTableFlags Flags = ImGuiTableFlags_Sortable | ImGuiTableFlags_RowBg | ImGuiTableFlags_Borders | ImGuiTableFlags_Resizable |
			ImGuiTableFlags_ScrollY | ImGuiTableFlags_SizingFixedFit;
		if (FunctionsValid && ImGui::BeginTable("##Functions", 7, Flags))
		{
			ImGui::TableSetupScrollFreeze(0, 1);
			ImGui::TableSetupColumn("Function", ImGuiTableColumnFlags_WidthStretch | ImGuiTableColumnFlags_NoSort);
			ImGui::TableSetupColumn("Module", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_NoSort, ColumnWidth("xrEngineCore.dll"));
			ImGui::TableSetupColumn("Live at A", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_PreferSortDescending, ColumnWidth("Live at A"));
			ImGui::TableSetupColumn("Live at B", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_DefaultSort | ImGuiTableColumnFlags_PreferSortDescending, ColumnWidth("Live at B"));
			ImGui::TableSetupColumn("B - A", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_PreferSortDescending, ColumnWidth("B - A"));
			ImGui::TableSetupColumn("Allocated", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_PreferSortDescending, ColumnWidth("Allocated"));
			ImGui::TableSetupColumn("Allocations", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_PreferSortDescending, ColumnWidth("Allocations"));
			ImGui::TableHeadersRow();

			if (ImGuiTableSortSpecs* Specs = ImGui::TableGetSortSpecs(); Specs != nullptr && Specs->SpecsCount > 0)
			{
				const ImGuiTableColumnSortSpecs& Spec = Specs->Specs[0];
				auto Key = [&](const FunctionRow& Row) -> double
				{
					switch (Spec.ColumnIndex)
					{
					case 2: return Row.LiveA;
					case 3: return Row.LiveB;
					case 4: return Row.LiveB - Row.LiveA;
					case 5: return Row.Allocated;
					case 6: return double(Row.Count);
					default: return 0.0;
					}
				};
				const bool Ascending = Spec.SortDirection == ImGuiSortDirection_Ascending;
				std::sort(Functions.begin(), Functions.end(), [&](const FunctionRow& Left, const FunctionRow& Right)
				{
					return Ascending ? Key(Left) < Key(Right) : Key(Left) > Key(Right);
				});
			}

			for (const FunctionRow& Row : Functions)
			{
				const char* Name = InternedNames[Row.Name].c_str();
				const char* Module = InternedNames[Row.Module].c_str();
				if (!ContainsText(Name, FunctionFilter) && !ContainsText(Module, FunctionFilter))
				{
					continue;
				}

				const double Delta = Row.LiveB - Row.LiveA;
				ImGui::TableNextRow();
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(Name);
				ImGui::TableNextColumn();
				ImGui::TextDisabled("%s", Module);
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(Row.LiveA).c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(Row.LiveB).c_str());
				ImGui::TableNextColumn();
				ImGui::TextColored(Delta > 0 ? ImVec4(1.0f, 0.45f, 0.4f, 1.0f) : Delta < 0 ? ImVec4(0.45f, 0.9f, 0.5f, 1.0f) : ImGui::GetStyleColorVec4(ImGuiCol_Text),
					"%s%s", Delta > 0 ? "+" : "", FormatBytes(Delta).c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(Row.Allocated).c_str());
				ImGui::TableNextColumn();
				ImGui::Text("%llu", (unsigned long long)Row.Count);
			}
			ImGui::EndTable();
		}
		else if (!FunctionsValid)
		{
			ImGui::TextDisabled("Press Build to resolve the call stacks (the first lookup in a large PDB takes a few seconds).");
		}
		ImGui::End();
	}

	void MemoryView::DrawQueries(const TraceData& Data)
	{
		if (!ImGui::Begin(QueriesWindow))
		{
			ImGui::End();
			return;
		}

		ImGui::SetNextItemWidth(-1.0f);
		int QueryIndex = int(Query);
		if (ImGui::Combo("##Rule", &QueryIndex, QueryNames, int(EQuery::Count)))
		{
			Query = EQuery(QueryIndex);
		}

		float A = float(MarkerA);
		float B = float(MarkerB);
		const float Max = float(std::max(Data.Duration, 1e-3));
		ImGui::SetNextItemWidth(-40.0f);
		if (ImGui::SliderFloat("A", &A, 0.0f, Max, "%.4f s"))
		{
			MarkerA = A;
		}
		ImGui::SetNextItemWidth(-40.0f);
		if (ImGui::SliderFloat("B", &B, 0.0f, Max, "%.4f s"))
		{
			MarkerB = B;
		}

		if (ImGui::Button(ICON_FA_MAGNIFYING_GLASS " Run query", ImVec2(-1.0f, 0.0f)))
		{
			RunQuery(Data);
		}

		ImGui::Separator();
		ImGui::Text("Allocations recorded: %llu", (unsigned long long)Data.Allocations.size());
		ImGui::Text("Frees of blocks allocated before the capture: %llu", (unsigned long long)Data.UntrackedFrees);
		if (Data.HasStacks())
		{
			ImGui::Text("Call stacks: %u unique, %u modules (see Functions)", u32(Data.Stacks.size()), u32(Data.Modules.size()));
		}
		else
		{
			ImGui::TextColored(ImVec4(1.0f, 0.75f, 0.35f, 1.0f), "No call stacks in this capture.");
			ImGui::TextWrapped("Start with \"With call stacks\", trace_start cpu,memory,stacks or -trace=cpu,memory,stacks to see memory per function.");
		}
		ImGui::TextWrapped("Live memory counts only the blocks allocated while the capture was running. Start the capture with -trace to see the startup allocations.");
		if (ResultValid && ImGui::Button(ICON_FA_LIST " Show allocations", ImVec2(-1.0f, 0.0f)))
		{
			ShowAllocations = true;
		}
		ImGui::End();
	}

	void MemoryView::DrawAllocations(const TraceData& Data)
	{
		if (!ShowAllocations || !ResultValid)
		{
			return;
		}

		ImGui::SetNextWindowSize(ImVec2(900.0f, 560.0f), ImGuiCond_FirstUseEver);
		if (!ImGui::Begin(AllocationsWindow, &ShowAllocations))
		{
			ImGui::End();
			return;
		}

		ImGui::Text("%s", QueryNames[int(ResultQuery)]);
		ImGui::Text("A = %s, B = %s: %llu allocations, %s", FormatTime(ResultA).c_str(), FormatTime(ResultB).c_str(), (unsigned long long)Result.size(), FormatBytes(double(ResultBytes)).c_str());

		if (ImGui::BeginTabBar("##AllocationTabs"))
		{
			if (ImGui::BeginTabItem("Table"))
			{
				if (!Data.HasStacks())
				{
					ImGui::TextColored(ImVec4(1.0f, 0.75f, 0.35f, 1.0f), "No call stacks in this capture: the Function column and grouping by function need \"With call stacks\" or trace_start cpu,memory,stacks.");
				}

				int GroupIndex = int(Group);
				ImGui::AlignTextToFramePadding();
				ImGui::TextUnformatted("Group by");
				ImGui::SameLine();
				ImGui::SetNextItemWidth(220.0f);
				if (ImGui::Combo("##GroupBy", &GroupIndex, GroupNames, int(EGroup::Count)))
				{
					Group = EGroup(GroupIndex);
					GroupsValid = false;
				}
				if (Data.HasStacks())
				{
					ImGui::SameLine();
					if (ImGui::Checkbox("Hide allocator frames", &HideAllocatorFrames))
					{
						StackPaths.clear();
						StackPathReady.clear();
						GroupsValid = false;
						BuildFlame(Data);
					}
					ImGui::SetItemTooltip("Attribute each allocation to the first function below xrMemory, operator new, containers and std::.");
				}
				ImGui::SameLine();
				ImGui::SetNextItemWidth(-1.0f);
				ImGui::InputTextWithHint("##AllocationFilter", "Filter by tag, thread, scope or function", Filter, sizeof(Filter));

				if (!Data.HasStacks() && (Group == EGroup::Function || Group == EGroup::Module))
				{
					ImGui::TextDisabled("This capture has no call stacks. Record with \"trace_start cpu,memory,stacks\" or -trace=cpu,memory,stacks.");
				}
				else if (Group == EGroup::None)
				{
					// The list and, below it, the call stack of the selected allocation.
					const float StackHeight = Data.HasStacks() ? ImGui::GetContentRegionAvail().y * 0.35f : 0.0f;
					ImGui::BeginChild("##AllocationListArea", ImVec2(0.0f, -StackHeight));
					DrawAllocationList(Data);
					ImGui::EndChild();
					if (Data.HasStacks())
					{
						ImGui::BeginChild("##AllocationStack", ImVec2(0.0f, 0.0f), ImGuiChildFlags_Borders);
						if (SelectedAllocation < Data.Allocations.size())
						{
							DrawCallStack(Data, Data.Allocations[SelectedAllocation]);
						}
						else
						{
							ImGui::TextDisabled("Select an allocation to see its call stack.");
						}
						ImGui::EndChild();
					}
				}
				else
				{
					DrawGroupList(Data);
				}
				ImGui::EndTabItem();
			}

			if (ImGui::BeginTabItem("Flame Graph"))
			{
				if (Data.HasStacks())
				{
					bool Changed = false;
					int Mode = FlameByStacks ? 0 : 1;
					Changed |= ImGui::RadioButton("Call stacks", &Mode, 0);
					ImGui::SameLine();
					Changed |= ImGui::RadioButton("Scopes", &Mode, 1);
					FlameByStacks = Mode == 0;
					ImGui::SameLine(0.0f, 16.0f);
					ImGui::BeginDisabled(!FlameByStacks);
					Changed |= ImGui::Checkbox("Inverted (allocating function on top)", &FlameInverted);
					ImGui::EndDisabled();
					if (Changed)
					{
						BuildFlame(Data);
					}
				}
				ImGui::TextDisabled(FlameByStacks && Data.HasStacks()
					? (FlameInverted ? "Bytes per allocating function, then its callers." : "Bytes per call stack (thread, then callers down to the allocating function).")
					: "Bytes per call path (thread, then scopes). Record CPU and memory together to get full paths.");
				DrawFlameGraph("##MemoryFlame", Flame, FlameView, EFlameUnit::Bytes);
				ImGui::EndTabItem();
			}
			ImGui::EndTabBar();
		}
		ImGui::End();
	}

	void MemoryView::DrawAllocationList(const TraceData& Data)
	{
		constexpr ImGuiTableFlags Flags = ImGuiTableFlags_RowBg | ImGuiTableFlags_Borders | ImGuiTableFlags_Resizable | ImGuiTableFlags_ScrollY | ImGuiTableFlags_SizingFixedFit;
		const bool Stacks = Data.HasStacks();
		if (!ImGui::BeginTable("##AllocationList", Stacks ? 8 : 7, Flags))
		{
			return;
		}

		ImGui::TableSetupScrollFreeze(0, 1);
		ImGui::TableSetupColumn("Address", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Address"));
		ImGui::TableSetupColumn("Size", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Size"));
		// Names get room for typical values ("Render: textures", "X-Ray PreRender Thread"); scope and function share the rest.
		ImGui::TableSetupColumn("Tag", ImGuiTableColumnFlags_WidthFixed, ImGui::CalcTextSize("Render: textures").x + 10.0f);
		ImGui::TableSetupColumn("Thread", ImGuiTableColumnFlags_WidthFixed, ImGui::CalcTextSize("X-Ray PreRender Thread").x + 10.0f);
		ImGui::TableSetupColumn("Scope", ImGuiTableColumnFlags_WidthStretch);
		if (Stacks)
		{
			ImGui::TableSetupColumn("Function", ImGuiTableColumnFlags_WidthStretch);
		}
		ImGui::TableSetupColumn("Allocated at", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Allocated at"));
		ImGui::TableSetupColumn("Lifetime", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Lifetime"));
		ImGui::TableHeadersRow();

		// The result is sorted by size; filtering keeps the clipper on visible rows only.
		xr_vector<u32> Visible;
		Visible.reserve(Result.size());
		for (u32 Index : Result)
		{
			const Allocation& Block = Data.Allocations[Index];
			const u32 Timer = ScopeTimer(Data, Block);
			const u64 Leaf = Filter[0] != '\0' && Stacks ? LeafFrame(Block) : 0;
			if (ContainsText(Data.Tags[Block.Tag].Name.c_str(), Filter) || ContainsText(Data.Tracks[Block.Track].Name.c_str(), Filter) ||
				(Timer != None && ContainsText(Data.Timers[Timer].c_str(), Filter)) || (Leaf != 0 && ContainsText(Symbols.Resolve(Leaf).Function.c_str(), Filter)))
			{
				Visible.push_back(Index);
			}
		}

		ImGuiListClipper Clipper;
		Clipper.Begin(int(Visible.size()));
		while (Clipper.Step())
		{
			for (int Row = Clipper.DisplayStart; Row < Clipper.DisplayEnd; Row++)
			{
				const Allocation& Block = Data.Allocations[Visible[Row]];
				const u32 Timer = ScopeTimer(Data, Block);
				ImGui::TableNextRow();
				ImGui::TableNextColumn();
				ImGui::PushID(Row);
				string32 AddressText;
				xr_sprintf(AddressText, "0x%016llx", (unsigned long long)Block.Address);
				if (ImGui::Selectable(AddressText, SelectedAllocation == Visible[Row], ImGuiSelectableFlags_SpanAllColumns))
				{
					SelectedAllocation = Visible[Row];
				}
				ImGui::PopID();
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatBytes(double(Block.Size)).c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(Data.Tags[Block.Tag].Name.c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(Data.Tracks[Block.Track].Name.c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(Timer != None ? Data.Timers[Timer].c_str() : "<no scope>");
				if (Stacks)
				{
					ImGui::TableNextColumn();
					const u64 Leaf = LeafFrame(Block);
					ImGui::TextUnformatted(Leaf != 0 ? Symbols.Resolve(Leaf).Function.c_str() : "<not sampled>");
				}
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(FormatTime(Block.AllocTime).c_str());
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(std::isinf(Block.FreeTime) ? "live" : FormatTime(Block.FreeTime - Block.AllocTime).c_str());
			}
		}
		ImGui::EndTable();
	}

	void MemoryView::DrawCallStack(const TraceData& Data, const Allocation& Block)
	{
		ImGui::Text("%s at %s, %s", FormatBytes(double(Block.Size)).c_str(), FormatTime(Block.AllocTime).c_str(), Data.Tracks[Block.Track].Name.c_str());
		if (Block.Stack == None || Block.Stack >= Data.Stacks.size())
		{
			ImGui::TextDisabled("The stack of this allocation was not sampled (see trace_stack_every).");
			return;
		}

		// Every recorded frame, innermost first; allocator frames are greyed out.
		const CallStack& Stack = Data.Stacks[Block.Stack];
		constexpr ImGuiTableFlags Flags = ImGuiTableFlags_RowBg | ImGuiTableFlags_BordersInnerV | ImGuiTableFlags_Resizable | ImGuiTableFlags_ScrollY | ImGuiTableFlags_SizingFixedFit;
		if (!ImGui::BeginTable("##CallStack", 3, Flags))
		{
			return;
		}

		ImGui::TableSetupScrollFreeze(0, 1);
		ImGui::TableSetupColumn("Function", ImGuiTableColumnFlags_WidthStretch);
		ImGui::TableSetupColumn("Location", ImGuiTableColumnFlags_WidthFixed, ImGui::CalcTextSize("SomeLongFileName.cpp:12345").x);
		ImGui::TableSetupColumn("Module", ImGuiTableColumnFlags_WidthFixed, ImGui::CalcTextSize("xrEngineCore.dll").x + 10.0f);
		ImGui::TableHeadersRow();
		for (u32 Frame = 0; Frame < Stack.Count; Frame++)
		{
			const Symbolizer::Symbol& Symbol = Symbols.Resolve(Data.StackFrames[Stack.First + Frame]);
			const ImVec4 Color = Symbol.Allocator ? ImGui::GetStyleColorVec4(ImGuiCol_TextDisabled) : ImGui::GetStyleColorVec4(ImGuiCol_Text);
			ImGui::TableNextRow();
			ImGui::TableNextColumn();
			ImGui::TextColored(Color, "%s", Symbol.Function.c_str());
			ImGui::TableNextColumn();
			ImGui::TextColored(Color, "%s", Symbol.Location.c_str());
			ImGui::TableNextColumn();
			ImGui::TextColored(Color, "%s", Symbol.Module.c_str());
		}
		ImGui::EndTable();
	}

	void MemoryView::DrawGroupList(const TraceData& Data)
	{
		if (!GroupsValid)
		{
			BuildGroups(Data);
		}

		constexpr ImGuiTableFlags Flags = ImGuiTableFlags_RowBg | ImGuiTableFlags_Borders | ImGuiTableFlags_Resizable | ImGuiTableFlags_ScrollY | ImGuiTableFlags_SizingFixedFit;
		if (!ImGui::BeginTable("##AllocationGroups", 5, Flags))
		{
			return;
		}

		ImGui::TableSetupScrollFreeze(0, 1);
		ImGui::TableSetupColumn(GroupNames[int(Group)], ImGuiTableColumnFlags_WidthStretch);
		ImGui::TableSetupColumn("Allocations", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Allocations"));
		ImGui::TableSetupColumn("Bytes", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Bytes"));
		ImGui::TableSetupColumn("Share", ImGuiTableColumnFlags_WidthFixed, 160.0f);
		ImGui::TableSetupColumn("Average", ImGuiTableColumnFlags_WidthFixed, ColumnWidth("Average"));
		ImGui::TableHeadersRow();

		for (const GroupRow& Row : Groups)
		{
			const char* Name = GroupName(Data, Row.Key);
			if (!ContainsText(Name, Filter))
			{
				continue;
			}

			ImGui::TableNextRow();
			ImGui::TableNextColumn();
			ImGui::TextUnformatted(Name);
			ImGui::TableNextColumn();
			ImGui::Text("%llu", (unsigned long long)Row.Count);
			ImGui::TableNextColumn();
			ImGui::TextUnformatted(FormatBytes(double(Row.Bytes)).c_str());
			ImGui::TableNextColumn();
			const float Share = ResultBytes != 0 ? float(double(Row.Bytes) / double(ResultBytes)) : 0.0f;
			ImGui::ProgressBar(Share, ImVec2(-FLT_MIN, 0.0f)); // fills the column at any width
			ImGui::TableNextColumn();
			ImGui::TextUnformatted(FormatBytes(Row.Count != 0 ? double(Row.Bytes) / double(Row.Count) : 0.0).c_str());
		}
		ImGui::EndTable();
	}
}
