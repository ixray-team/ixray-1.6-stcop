#include "xrCore.h"
#include "TimingView.h"
#include "IconsFontAwesome7.h"

#include <imgui.h>
#include <imgui_internal.h>
#include <algorithm>
#include <cmath>

namespace Insights
{
	namespace
	{
		constexpr float MinScopeWidth = 3.0f;

		bool PassesFilter(const char* Text, const char* Filter)
		{
			if (Filter[0] == '\0')
			{
				return true;
			}

			// Case-insensitive substring.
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

		double NiceStep(double Raw)
		{
			const double Power = std::pow(10.0, std::floor(std::log10(Raw)));
			const double Fraction = Raw / Power;
			const double Nice = Fraction <= 1.0 ? 1.0 : Fraction <= 2.0 ? 2.0 : Fraction <= 5.0 ? 5.0 : 10.0;
			return Nice * Power;
		}

		// "X-Ray Worker 12" and "X-Ray Worker #3" both group as "X-Ray Worker".
		xr_string GroupKey(const xr_string& Name)
		{
			size_t End = Name.size();
			while (End > 0 && (isdigit(u8(Name[End - 1])) || Name[End - 1] == '#' || Name[End - 1] == ' '))
			{
				End--;
			}
			return End > 0 ? Name.substr(0, End).c_str() : Name;
		}

		struct ThreadGroup
		{
			xr_string Key;
			xr_vector<u32> Tracks; // thread tracks, each followed by its script track
			u32 Threads = 0;
		};

		const char* TimerName(const TraceData& Data, u32 Timer)
		{
			return Timer < Data.Timers.size() ? Data.Timers[Timer].c_str() : "<root>";
		}
	}

	void TimingView::Reset(const TraceData& Data)
	{
		WaitAnalysis();
		ButterflyValid = false;
		ViewStart = 0;
		ViewDuration = Data.Live ? 5.0 : std::max(Data.Duration, 1e-3);
		HasSelection = false;
		Selecting = false;
		TrackFilter = None;
		SelectedTimer = None;
		SelectedTrack = None;
		SelectedScope = None;
		FlameView.Reset();
		CacheValid = false;
		ButterflyValid = false;
		FrameScaleMs = 0;
		SampleSymbols.Reset(Data);
		SamplePaths.clear();
		SamplePathReady.clear();
		FlameSamples = Data.HasSamples();
		FlameModeChosen = false;
		CollapsedTracks.assign(Data.Tracks.size(), 0);
		Follow = true;
		CachedRevision = Data.Revision;
	}

	void TimingView::BuildLayout(u32 DockId)
	{
		ImGuiID Top = 0;
		ImGuiID Rest = 0;
		ImGui::DockBuilderSplitNode(DockId, ImGuiDir_Up, 0.22f, &Top, &Rest);
		ImGuiID Right = 0;
		ImGuiID Left = 0;
		ImGui::DockBuilderSplitNode(Rest, ImGuiDir_Right, 0.34f, &Right, &Left);
		ImGuiID LeftBottom = 0;
		ImGuiID LeftTop = 0;
		ImGui::DockBuilderSplitNode(Left, ImGuiDir_Down, 0.36f, &LeftBottom, &LeftTop);
		ImGuiID RightBottom = 0;
		ImGuiID RightTop = 0;
		ImGui::DockBuilderSplitNode(Right, ImGuiDir_Down, 0.40f, &RightBottom, &RightTop);

		ImGui::DockBuilderDockWindow(FramesWindow, Top);
		ImGui::DockBuilderDockWindow(SecondsWindow, Top);
		ImGui::DockBuilderDockWindow(TimelineWindow, LeftTop);
		ImGui::DockBuilderDockWindow(LogWindow, LeftBottom);
		ImGui::DockBuilderDockWindow(FlameWindow, LeftBottom);
		// Flame Graph is the visible tab of the bottom panel.
		if (ImGuiDockNode* Node = ImGui::DockBuilderGetNode(LeftBottom))
		{
			Node->SelectedTabId = ImHashStr(FlameWindow);
		}
		ImGui::DockBuilderDockWindow(TimersWindow, RightTop);
		ImGui::DockBuilderDockWindow(ButterflyWindow, RightBottom);
		ImGui::DockBuilderDockWindow(CallTreeWindow, RightBottom);
	}

	TimeRange TimingView::ActiveRange(const TraceData& Data) const
	{
		if (HasSelection && Selection.End > Selection.Begin)
		{
			return Selection;
		}
		return { -1e30, 1e30 };
	}

	void TimingView::ShowRange(double Begin, double End, bool Select)
	{
		const double Length = std::max(End - Begin, 1e-7);
		ViewStart = Begin - Length * 0.05;
		ViewDuration = Length * 1.1;
		if (Select)
		{
			HasSelection = true;
			Selection = { Begin, End };
		}
	}

	void TimingView::UpdateCache(const TraceData& Data)
	{
		// Finished background analysis: take its results.
		if (JobRunning && JobDone.load(std::memory_order_acquire))
		{
			Job.join();
			JobRunning = false;
			if (JobIn.Full)
			{
				const u32 FocusLabel = JobSameView && FlameView.Focus < Flame.Nodes.size() ? Flame.Nodes[FlameView.Focus].Label : None;
				Stats.swap(JobOut.Stats);
				Flame = std::move(JobOut.Flame);
				FlameWaitTime = JobOut.WaitTime;
				if (!JobSameView)
				{
					FlameView.Reset();
				}
				else if (FlameView.Focus >= Flame.Nodes.size() || Flame.Nodes[FlameView.Focus].Label != FocusLabel)
				{
					FlameView.Focus = 0;
				}
				CachedRange = JobIn.Range;
				CachedFilter = JobIn.Filter;
				CachedRevision = JobIn.Revision;
				CacheValid = true;
			}
			Callers.swap(JobOut.Callers);
			Callees.swap(JobOut.Callees);
			CallTree.swap(JobOut.Tree);
			CallTreeIgnoresFilter = JobOut.TreeIgnoresFilter;
			CallTreeOfScope = JobOut.TreeOfScope;
			CachedTimer = JobIn.Timer;
			CachedScope = JobIn.Scope;
			CachedScopeTrack = JobIn.ScopeTrack;
			CachedAllCalls = JobIn.AllCalls;
			ButterflyValid = true;
		}
		if (JobRunning)
		{
			return;
		}

		// The worker reads symbols and the cached names; only touch them while it is idle.
		if (SampleSymbols.Update())
		{
			// Cached function names point into symbol strings that were just replaced.
			SymbolsDirty = true;
			SamplePaths.clear();
			SamplePathReady.clear();
		}

		const TimeRange Range = ActiveRange(Data);
		const bool ViewChanged = !CacheValid || Range.Begin != CachedRange.Begin || Range.End != CachedRange.End || TrackFilter != CachedFilter;
		// New live data and new symbol names alone wait for the throttle; a new range or thread rebuilds at once.
		const bool Throttled = ImGui::GetTime() - LastCacheBuild < 0.5;
		const bool DataChanged = (CachedRevision != Data.Revision || (SymbolsDirty && FlameSamples)) && !Throttled;
		// Wait for the end of a drag before scanning the capture again.
		const bool Full = (ViewChanged || DataChanged) && !Selecting;
		const bool Calls = Full || (CacheValid && (!ButterflyValid || CachedTimer != SelectedTimer || CachedScope != SelectedScope ||
			CachedScopeTrack != SelectedTrack || CachedAllCalls != CallTreeAllCalls));
		if (!Full && !Calls)
		{
			return;
		}
		if (Full)
		{
			SymbolsDirty = false;
			LastCacheBuild = ImGui::GetTime();
		}

		// A live refresh keeps the flame graph where the user left it; a new range or thread starts over.
		JobSameView = CacheValid && Range.Begin == CachedRange.Begin && Range.End == CachedRange.End && TrackFilter == CachedFilter;
		JobIn = {};
		JobIn.Full = Full;
		JobIn.Range = Full ? Range : CachedRange;
		JobIn.Filter = Full ? TrackFilter : CachedFilter;
		JobIn.Revision = Data.Revision;
		JobIn.Timer = SelectedTimer;
		JobIn.Scope = SelectedScope;
		JobIn.ScopeTrack = SelectedTrack;
		JobIn.AllCalls = CallTreeAllCalls;
		JobIn.Samples = FlameSamples && Data.HasSamples();
		JobIn.Inverted = FlameSamplesInverted;
		JobIn.HideWaits = FlameHideWaits;
		JobOut = {};

		// The capture is only read meanwhile: the app does not feed live data while IsAnalyzing().
		JobDone.store(false, std::memory_order_relaxed);
		JobRunning = true;
		const TraceData* Source = &Data;
		Job = std::thread([this, Source]()
		{
			const TraceData& Capture = *Source;
			if (JobIn.Full)
			{
				CollectTimerStats(Capture, JobIn.Range, JobIn.Filter, JobOut.Stats);
				if (JobIn.Samples)
				{
					BuildSampleFlame(Capture, JobIn.Range);
				}
				else
				{
					BuildCpuFlame(Capture, JobIn.Range, JobIn.Filter, JobOut.Flame);
				}
			}
			CollectButterfly(Capture, JobIn.Range, JobIn.Filter, JobIn.Timer, JobOut.Callers, JobOut.Callees);
			BuildCallTree(Capture);
			JobDone.store(true, std::memory_order_release);
		});
	}

	void TimingView::WaitAnalysis()
	{
		if (JobRunning)
		{
			Job.join();
			JobRunning = false;
		}
	}

	TimingView::~TimingView()
	{
		WaitAnalysis();
	}

	void TimingView::Draw(const TraceData& Data)
	{
		// Tracks appear while a live capture streams in.
		if (CollapsedTracks.size() < Data.Tracks.size())
		{
			CollapsedTracks.resize(Data.Tracks.size(), 0);
		}
		if (Data.Live && Follow)
		{
			ViewStart = Data.Duration - ViewDuration * 0.95;
		}

		UpdateCache(Data);
		DrawSettings();
		DrawFrames(Data);
		DrawSeconds(Data);
		DrawTimeline(Data);
		DrawTimers(Data);
		DrawButterfly(Data);
		DrawCallTree(Data);
		DrawFlame(Data);
		DrawLog(Data);
	}

	void TimingView::DrawTrackFilter(const TraceData& Data)
	{
		const char* Current = TrackFilter == None ? "All threads" : Data.Tracks[TrackFilter].Name.c_str();
		ImGui::SetNextItemWidth(220.0f);
		if (ImGui::BeginCombo("Thread", Current))
		{
			if (ImGui::Selectable("All threads", TrackFilter == None))
			{
				TrackFilter = None;
			}
			for (u32 TrackId : Data.DisplayOrder)
			{
				ImGui::PushID(int(TrackId));
				if (ImGui::Selectable(Data.Tracks[TrackId].Name.c_str(), TrackFilter == TrackId))
				{
					TrackFilter = TrackId;
				}
				ImGui::PopID();
			}
			ImGui::EndCombo();
		}
	}

	namespace
	{
		// Average, 99th and 99.9th percentile and maximum of frame durations (sorted in place).
		void FrameStats(xr_vector<double>& Durations, u32& Frames, double& Average, double& Low1, double& Low01, double& Max)
		{
			Frames = u32(Durations.size());
			if (Durations.empty())
			{
				return;
			}
			std::sort(Durations.begin(), Durations.end());
			double Sum = 0;
			for (double Duration : Durations)
			{
				Sum += Duration;
			}
			auto Percentile = [&](double Fraction) { return Durations[std::min(Durations.size() - 1, size_t(double(Durations.size()) * Fraction))]; };
			Average = Sum / double(Durations.size());
			Low1 = Percentile(0.99);
			Low01 = Percentile(0.999);
			Max = Durations.back();
		}
	}

	void TimingView::BuildSeconds(const TraceData& Data)
	{
		const u32 Count = u32(Data.Frames.size());
		const TimeRange Range = ActiveRange(Data);
		SecondsFrameCount = Count;
		SecondsRange = Range;
		Seconds.clear();
		SecondsTotal = {};
		if (Count == 0)
		{
			return;
		}

		// A frame belongs to the second it starts in.
		xr_vector<double> Bucket;
		xr_vector<double> Total;
		u32 Current = 0;
		auto Flush = [&]()
		{
			if (Seconds.size() <= Current)
			{
				Seconds.resize(Current + 1);
			}
			SecondStats& Stats = Seconds[Current];
			FrameStats(Bucket, Stats.Frames, Stats.Average, Stats.Low1, Stats.Low01, Stats.Max);
			Bucket.clear();
		};
		for (u32 Frame = 0; Frame < Count; Frame++)
		{
			const double Begin = Data.Frames[Frame];
			const double Duration = Data.FrameEnd(Frame) - Begin;
			const u32 Second = u32(std::max(Begin, 0.0));
			if (Second != Current)
			{
				Flush();
				Current = Second;
			}
			Bucket.push_back(Duration);
			if (Begin >= Range.Begin && Begin < Range.End)
			{
				Total.push_back(Duration);
			}
		}
		Flush();
		FrameStats(Total, SecondsTotal.Frames, SecondsTotal.Average, SecondsTotal.Low1, SecondsTotal.Low01, SecondsTotal.Max);
	}

	void TimingView::DrawSeconds(const TraceData& Data)
	{
		if (!ImGui::Begin(SecondsWindow))
		{
			ImGui::End();
			return;
		}

		const TimeRange Range = ActiveRange(Data);
		if (SecondsFrameCount != Data.Frames.size() || SecondsRange.Begin != Range.Begin || SecondsRange.End != Range.End)
		{
			BuildSeconds(Data);
		}
		if (Seconds.empty())
		{
			ImGui::TextDisabled("No frames recorded.");
			ImGui::End();
			return;
		}

		auto Fps = [](double Seconds) { return Seconds > 0 ? 1.0 / Seconds : 0.0; };
		const SecondStats& Total = SecondsTotal;
		ImGui::AlignTextToFramePadding();
		ImGui::Text("%s: %u frames   avg %.1f FPS (%.2f ms)   1%% low %.1f FPS (%.2f ms)   0.1%% low %.1f FPS (%.2f ms)   worst %.2f ms",
			HasSelection ? "Selection" : "Capture", Total.Frames, Fps(Total.Average), Total.Average * 1e3, Fps(Total.Low1), Total.Low1 * 1e3,
			Fps(Total.Low01), Total.Low01 * 1e3, Total.Max * 1e3);

		if (SecondsScaleMs <= 0)
		{
			double Worst = 0;
			for (const SecondStats& Stats : Seconds)
			{
				Worst = std::max(Worst, Stats.Low1);
			}
			SecondsScaleMs = float(std::max(33.3, Worst * 1.5e3));
		}

		const ImVec4 AvgColor(0.35f, 0.75f, 0.45f, 1.0f);
		const ImVec4 Low1Color(0.95f, 0.80f, 0.25f, 1.0f);
		const ImVec4 Low01Color(1.0f, 0.55f, 0.20f, 1.0f);
		const ImVec4 MaxColor(0.95f, 0.30f, 0.30f, 1.0f);
		ImGui::TextColored(AvgColor, "average");
		ImGui::SameLine();
		ImGui::TextColored(Low1Color, "1%% low");
		ImGui::SameLine();
		ImGui::TextColored(Low01Color, "0.1%% low");
		ImGui::SameLine();
		ImGui::TextColored(MaxColor, "worst frame");
		ImGui::SameLine(0.0f, 16.0f);
		ImGui::TextDisabled("One column per second; click: show that second");

		// One column per second, stretched over the panel.
		constexpr float AxisWidth = 52.0f;
		const ImVec2 Origin = ImGui::GetCursorScreenPos();
		const ImVec2 Avail = ImGui::GetContentRegionAvail();
		const float Height = std::max(Avail.y, 40.0f);
		const float Width = std::max(Avail.x - AxisWidth, 50.0f);
		const float Scale = SecondsScaleMs * 1e-3f;
		const float Left = Origin.x + AxisWidth;
		const float Bottom = Origin.y + Height;
		auto ValueY = [&](double Duration) { return Bottom - float(std::min(Duration / Scale, 1.0)) * Height; };

		ImDrawList* List = ImGui::GetWindowDrawList();
		List->AddRectFilled(Origin, ImVec2(Origin.x + AxisWidth, Bottom), IM_COL32(30, 30, 36, 255));
		List->AddRectFilled(ImVec2(Left, Origin.y), ImVec2(Left + Width, Bottom), IM_COL32(20, 20, 24, 255));
		for (double Budget : { 1.0 / 60.0, 1.0 / 30.0 })
		{
			if (Budget < Scale)
			{
				const float Y = ValueY(Budget);
				List->AddLine(ImVec2(Left, Y), ImVec2(Left + Width, Y), IM_COL32(110, 110, 120, 140));
				string32 Label;
				xr_sprintf(Label, "%.1f ms", Budget * 1e3);
				List->AddText(ImVec2(Origin.x + 4.0f, Y - ImGui::GetTextLineHeight() * 0.5f), IM_COL32(170, 170, 180, 255), Label);
			}
		}

		const u32 Count = u32(Seconds.size());
		const float Column = Width / float(Count);
		const float Gap = Column > 4.0f ? 1.0f : 0.0f;
		for (u32 Second = 0; Second < Count; Second++)
		{
			const SecondStats& Stats = Seconds[Second];
			if (Stats.Frames == 0)
			{
				continue;
			}
			const float X0 = Left + Column * float(Second);
			const float X1 = X0 + std::max(Column - Gap, 1.0f);
			const float Mid = (X0 + X1) * 0.5f;
			// Worst frame as a thin whisker, percentiles as stacked bars, the average at the base.
			List->AddLine(ImVec2(Mid, ValueY(Stats.Low01)), ImVec2(Mid, ValueY(Stats.Max)), ImGui::GetColorU32(MaxColor));
			List->AddRectFilled(ImVec2(X0, ValueY(Stats.Low01)), ImVec2(X1, Bottom), ImGui::GetColorU32(Low01Color));
			List->AddRectFilled(ImVec2(X0, ValueY(Stats.Low1)), ImVec2(X1, Bottom), ImGui::GetColorU32(Low1Color));
			List->AddRectFilled(ImVec2(X0, ValueY(Stats.Average)), ImVec2(X1, Bottom), ImGui::GetColorU32(AvgColor));
			if (Stats.Max >= Scale)
			{
				List->AddTriangleFilled(ImVec2(Mid - 3.0f, Origin.y + 5.0f), ImVec2(Mid + 3.0f, Origin.y + 5.0f), ImVec2(Mid, Origin.y), ImGui::GetColorU32(MaxColor));
			}
		}

		// The part of the capture shown in the timeline.
		const float ViewX0 = Left + float(ViewStart) * Column;
		const float ViewX1 = Left + float(ViewStart + ViewDuration) * Column;
		List->AddRect(ImVec2(std::max(ViewX0, Left), Origin.y), ImVec2(std::min(std::max(ViewX1, ViewX0 + 2.0f), Left + Width), Bottom), IM_COL32(255, 255, 255, 150));

		ImGui::InvisibleButton("##SecondsPlot", ImVec2(AxisWidth + Width, Height));
		const ImGuiIO& Io = ImGui::GetIO();
		if (ImGui::IsItemHovered() && Io.MousePos.x >= Left)
		{
			const u32 Second = std::min(Count - 1, u32((Io.MousePos.x - Left) / Column));
			const SecondStats& Stats = Seconds[Second];
			ImGui::SetTooltip("Second %u (%u frames)\nAverage: %.2f ms (%.1f FPS)\n1%% low: %.2f ms (%.1f FPS)\n0.1%% low: %.2f ms (%.1f FPS)\nWorst frame: %.2f ms\nClick to show this second",
				Second, Stats.Frames, Stats.Average * 1e3, Fps(Stats.Average), Stats.Low1 * 1e3, Fps(Stats.Low1), Stats.Low01 * 1e3, Fps(Stats.Low01), Stats.Max * 1e3);
			if (ImGui::IsItemClicked(ImGuiMouseButton_Left))
			{
				ShowRange(double(Second), double(Second + 1), false);
				Follow = false;
			}
		}
		ImGui::End();
	}

	void TimingView::DrawSettings()
	{
		if (!ShowSettings)
		{
			return;
		}

		ImGui::SetNextWindowSize(ImVec2(420.0f, 0.0f), ImGuiCond_FirstUseEver);
		if (!ImGui::Begin(ICON_FA_GEAR " Settings##Insights", &ShowSettings, ImGuiWindowFlags_NoDocking | ImGuiWindowFlags_AlwaysAutoResize))
		{
			ImGui::End();
			return;
		}

		ImGui::SeparatorText("Frames");
		ImGui::SetNextItemWidth(200.0f);
		ImGui::SliderFloat("Height", &FrameScaleMs, 5.0f, 500.0f, "%.0f ms", ImGuiSliderFlags_Logarithmic);
		ImGui::SetItemTooltip("Frame time at the top of the panel. Longer frames are clipped.");
		ImGui::BeginDisabled(FramesFitAll);
		ImGui::SetNextItemWidth(200.0f);
		ImGui::SliderFloat("Bar width", &FrameBarWidth, 1.0f, 24.0f, "%.0f px");
		ImGui::EndDisabled();
		ImGui::Checkbox("Fit all frames into the panel", &FramesFitAll);
		if (ImGui::Button("Auto height"))
		{
			FrameScaleMs = 0; // recomputed from the 95th percentile on the next draw
		}

		ImGui::SeparatorText("Seconds");
		ImGui::SetNextItemWidth(200.0f);
		ImGui::SliderFloat("Height##Seconds", &SecondsScaleMs, 5.0f, 500.0f, "%.0f ms", ImGuiSliderFlags_Logarithmic);

		ImGui::SeparatorText("Timing View");
		ImGui::Checkbox("Lua tracks", &ShowScripts);
		ImGui::Checkbox("Hide idle threads", &HideIdleTracks);
		ImGui::SetItemTooltip("Threads with no scope in the selection (or the whole capture) are not drawn. Panning and zooming keep the list stable.");
		ImGui::Checkbox("Group threads", &GroupThreads);
		ImGui::SetItemTooltip("Threads with the same name (worker pools) share a header and a merged per-frame lane.");
		ImGui::SetNextItemWidth(200.0f);
		ImGui::SliderInt("Depth", &MaxDepth, 0, 32, MaxDepth == 0 ? "all" : "%d");
		ImGui::SetItemTooltip("Deepest scope level drawn per thread (0: all). Deeper scopes still count in Timers and the flame graph.\nCtrl+click to type a value.");
		ImGui::End();
	}

	void TimingView::DrawFrames(const TraceData& Data)
	{
		if (!ImGui::Begin(FramesWindow))
		{
			ImGui::End();
			return;
		}

		const u32 Count = u32(Data.Frames.size());
		if (Count == 0)
		{
			ImGui::TextDisabled("No frames recorded.");
			ImGui::End();
			return;
		}

		// Auto scale: 1.5x the 95th percentile, at least 33 ms.
		if (FrameScaleMs <= 0)
		{
			xr_vector<double> Durations(Count);
			for (u32 Frame = 0; Frame < Count; Frame++)
			{
				Durations[Frame] = Data.FrameEnd(Frame) - Data.Frames[Frame];
			}
			std::sort(Durations.begin(), Durations.end());
			FrameScaleMs = float(std::max(33.3, Durations[std::min<size_t>(Count - 1, size_t(Count * 0.95))] * 1.5e3));
		}

		ImGui::AlignTextToFramePadding();
		ImGui::Text("%u frames", Count);
		ImGui::SameLine(0.0f, 16.0f);
		ImGui::TextDisabled("Wheel: scroll, Ctrl+wheel: bar width, click or drag: show frame, Left/Right: previous/next frame");

		// Bars sit in a horizontally scrolling child; only the visible ones are drawn.
		constexpr float AxisWidth = 52.0f;
		const float ScrollbarSize = ImGui::GetStyle().ScrollbarSize;
		const ImVec2 Avail = ImGui::GetContentRegionAvail();
		const float Height = std::max(Avail.y, 40.0f);
		const ImVec2 AxisOrigin = ImGui::GetCursorScreenPos();
		const float PlotHeight = Height - (FramesFitAll ? 0.0f : ScrollbarSize) - 2.0f;
		const float Scale = FrameScaleMs * 1e-3f;
		auto BarY = [&](float Top, double Duration) { return Top + PlotHeight - float(std::min(Duration / Scale, 1.0)) * PlotHeight; };

		// Y axis with the 60 and 30 FPS budgets.
		ImDrawList* AxisList = ImGui::GetWindowDrawList();
		AxisList->AddRectFilled(AxisOrigin, ImVec2(AxisOrigin.x + AxisWidth, AxisOrigin.y + PlotHeight), IM_COL32(30, 30, 36, 255));
		ImGui::Dummy(ImVec2(AxisWidth, Height));
		ImGui::SameLine(0.0f, 0.0f);

		const float PlotWidth = std::max(Avail.x - AxisWidth, 50.0f);
		const float BarWidth = FramesFitAll ? PlotWidth / float(Count) : FrameBarWidth;
		const float ContentWidth = BarWidth * float(Count);
		ImGui::SetNextWindowContentSize(ImVec2(FramesFitAll ? PlotWidth : ContentWidth, 0.0f));
		ImGui::BeginChild("##FrameBars", ImVec2(PlotWidth, Height), ImGuiChildFlags_None,
			(FramesFitAll ? ImGuiWindowFlags_None : ImGuiWindowFlags_HorizontalScrollbar) | ImGuiWindowFlags_NoScrollWithMouse);

		ImDrawList* DrawList = ImGui::GetWindowDrawList();
		const ImVec2 Origin(ImGui::GetWindowPos().x - ImGui::GetScrollX(), ImGui::GetWindowPos().y);
		const float ViewLeft = ImGui::GetWindowPos().x;
		const float ViewRight = ViewLeft + PlotWidth;
		const bool Hovered = ImGui::IsWindowHovered();
		ImGuiIO& Io = ImGui::GetIO();
		DrawList->AddRectFilled(ImVec2(ViewLeft, Origin.y), ImVec2(ViewRight, Origin.y + PlotHeight), IM_COL32(24, 24, 28, 255));

		for (double Budget : { 1.0 / 60.0, 1.0 / 30.0 })
		{
			if (Budget < Scale)
			{
				const float Y = BarY(Origin.y, Budget);
				DrawList->AddLine(ImVec2(ViewLeft, Y), ImVec2(ViewRight, Y), IM_COL32(200, 200, 90, 90));
				string32 Label;
				xr_sprintf(Label, "%.1f ms", Budget * 1e3);
				AxisList->AddText(ImVec2(AxisOrigin.x + 4.0f, Y - ImGui::GetTextLineHeight() * 0.5f), IM_COL32(200, 200, 120, 255), Label);
			}
		}
		string32 TopLabel;
		xr_sprintf(TopLabel, "%.0f ms", FrameScaleMs);
		AxisList->AddText(ImVec2(AxisOrigin.x + 4.0f, AxisOrigin.y + 1.0f), IM_COL32(150, 150, 160, 255), TopLabel);

		// With Fit all and more frames than pixels, a column shows the slowest of its frames.
		const u32 Columns = FramesFitAll ? u32(std::min(float(Count), PlotWidth)) : Count;
		const float ColumnWidth = FramesFitAll ? PlotWidth / float(std::max(Columns, 1u)) : BarWidth;
		const u32 FirstColumn = u32(std::max(0.0f, (ViewLeft - Origin.x) / ColumnWidth));
		const u32 EndColumn = std::min(Columns, u32((ViewRight - Origin.x) / ColumnWidth) + 2);
		u32 HoveredFrame = None;
		for (u32 Column = FirstColumn; Column < EndColumn; Column++)
		{
			const u32 First = u32(u64(Column) * Count / Columns);
			const u32 Last = std::max(First + 1, u32(u64(Column + 1) * Count / Columns));
			u32 Slowest = First;
			for (u32 Frame = First; Frame < Last; Frame++)
			{
				if (Data.FrameEnd(Frame) - Data.Frames[Frame] > Data.FrameEnd(Slowest) - Data.Frames[Slowest])
				{
					Slowest = Frame;
				}
			}

			const double Duration = Data.FrameEnd(Slowest) - Data.Frames[Slowest];
			const float X0 = Origin.x + float(Column) * ColumnWidth;
			const float X1 = X0 + std::max(ColumnWidth - (ColumnWidth > 3.0f ? 1.0f : 0.0f), 1.0f);
			const u32 Color = Duration > 1.0 / 30.0 ? IM_COL32(220, 80, 70, 255) : Duration > 1.0 / 60.0 ? IM_COL32(220, 180, 70, 255) : IM_COL32(90, 180, 110, 255);
			DrawList->AddRectFilled(ImVec2(X0, BarY(Origin.y, Duration)), ImVec2(X1, Origin.y + PlotHeight), Color);

			if (Hovered && Io.MousePos.x >= X0 && Io.MousePos.x < X0 + ColumnWidth && Io.MousePos.y < Origin.y + PlotHeight)
			{
				HoveredFrame = Slowest;
				DrawList->AddRectFilled(ImVec2(X0, Origin.y), ImVec2(X1, Origin.y + PlotHeight), IM_COL32(255, 255, 255, 30));
			}
		}

		// The frames currently visible in the timing view.
		const u32 ViewFirst = Data.FindFrame(ViewStart);
		const u32 ViewLast = Data.FindFrame(ViewStart + ViewDuration);
		const float FrameX = ContentWidth > 0 && !FramesFitAll ? BarWidth : PlotWidth / float(Count);
		if (ViewLast != None)
		{
			// The box covers the visible time, in bar units: a frame shown with small margins is one bar wide,
			// not three, because only slivers of its neighbours are in view.
			auto BarPosition = [&](double Time, u32 Frame)
			{
				if (Frame == None)
				{
					return 0.0f;
				}
				const double Begin = Data.Frames[Frame];
				const double Length = std::max(Data.FrameEnd(Frame) - Begin, 1e-9);
				return float(Frame) + float(std::clamp((Time - Begin) / Length, 0.0, 1.0));
			};
			const float X0 = Origin.x + BarPosition(ViewStart, ViewFirst) * FrameX;
			const float X1 = Origin.x + BarPosition(ViewStart + ViewDuration, ViewLast) * FrameX;
			DrawList->AddRectFilled(ImVec2(X0, Origin.y), ImVec2(std::max(X1, X0 + 2.0f), Origin.y + PlotHeight), IM_COL32(120, 170, 255, 30));
			DrawList->AddRect(ImVec2(X0, Origin.y), ImVec2(std::max(X1, X0 + 2.0f), Origin.y + PlotHeight), IM_COL32(120, 170, 255, 220));

			// Keep the box in sight when the timing view moves (live follow, frame clicks elsewhere).
			const u32 Anchor = ViewFirst == None ? 0 : ViewFirst;
			if (!FramesFitAll && Anchor != LastFramesAnchor)
			{
				LastFramesAnchor = Anchor;
				const float Left = float(Anchor) * BarWidth;
				const float Right = float(ViewLast + 1) * BarWidth;
				if (Left < ImGui::GetScrollX() || Right > ImGui::GetScrollX() + PlotWidth)
				{
					ImGui::SetScrollX(std::max(0.0f, (Left + Right) * 0.5f - PlotWidth * 0.5f));
				}
			}
		}

		if (Hovered && Io.MouseWheel != 0.0f)
		{
			if (Io.KeyCtrl)
			{
				FrameBarWidth = std::clamp(FrameBarWidth + Io.MouseWheel, 1.0f, 24.0f);
			}
			else if (!FramesFitAll)
			{
				ImGui::SetScrollX(ImGui::GetScrollX() - Io.MouseWheel * BarWidth * 20.0f);
			}
		}
		if (Hovered && !FramesFitAll && Io.MouseWheelH != 0.0f)
		{
			ImGui::SetScrollX(ImGui::GetScrollX() - Io.MouseWheelH * BarWidth * 20.0f);
		}

		if (HoveredFrame != None)
		{
			const double Duration = Data.FrameEnd(HoveredFrame) - Data.Frames[HoveredFrame];
			ImGui::SetTooltip("Frame %u\n%s (%.1f FPS)\nat %s", HoveredFrame, FormatTime(Duration).c_str(), Duration > 0 ? 1.0 / Duration : 0.0, FormatTime(Data.Frames[HoveredFrame]).c_str());
			if (ImGui::IsMouseClicked(ImGuiMouseButton_Left))
			{
				FramesDragging = true;
			}
		}

		// Shows one frame: the timing view zooms to it and selects it.
		auto ShowFrame = [&](u32 Frame)
		{
			Frame = std::min(Frame, Count - 1);
			ShowRange(Data.Frames[Frame], Data.FrameEnd(Frame), true);
			Follow = false;
			FramesCurrent = Frame;
		};

		// Press and drag: the frame under the mouse follows it, one frame at a time.
		if (FramesDragging)
		{
			if (!ImGui::IsMouseDown(ImGuiMouseButton_Left))
			{
				FramesDragging = false;
			}
			else
			{
				const float Offset = std::max(Io.MousePos.x - Origin.x, 0.0f);
				const u32 Frame = std::min(Count - 1, u32(Offset / FrameX));
				if (Frame != FramesCurrent || ImGui::IsMouseClicked(ImGuiMouseButton_Left))
				{
					ShowFrame(Frame);
				}
				// Scroll while dragging past the edges.
				if (!FramesFitAll && (Io.MousePos.x < ViewLeft || Io.MousePos.x > ViewRight))
				{
					ImGui::SetScrollX(ImGui::GetScrollX() + (Io.MousePos.x < ViewLeft ? -BarWidth : BarWidth));
				}
			}
		}

		// Left/Right arrows step through frames while the Frames panel has focus.
		if (ImGui::IsWindowFocused(ImGuiFocusedFlags_RootAndChildWindows) && !Io.WantTextInput)
		{
			const bool Previous = ImGui::IsKeyPressed(ImGuiKey_LeftArrow);
			const bool Next = ImGui::IsKeyPressed(ImGuiKey_RightArrow);
			if (Previous || Next)
			{
				const u32 Current = FramesCurrent < Count ? FramesCurrent : (ViewFirst != None ? ViewFirst : 0);
				ShowFrame(Previous ? (Current > 0 ? Current - 1 : 0) : Current + 1);
				LastFramesAnchor = None; // keep the new frame in sight
			}
		}

		ImGui::Dummy(ImVec2(FramesFitAll ? PlotWidth : ContentWidth, PlotHeight));
		ImGui::EndChild();
		ImGui::End();
	}

	void TimingView::DrawScopeTooltip(const TraceData& Data, u32 TrackId, u32 ScopeIndex)
	{
		const Track& Owner = Data.Tracks[TrackId];
		const Scope& Item = Owner.Scopes[ScopeIndex];
		ImGui::BeginTooltip();
		ImGui::TextUnformatted(Data.Timers[Item.Timer].c_str());
		if (Item.Text != None)
		{
			ImGui::TextColored(ImVec4(0.7f, 0.85f, 1.0f, 1.0f), "%s", Data.Texts[Item.Text].c_str());
		}
		ImGui::Separator();
		ImGui::Text("Inclusive: %s%s", FormatTime(Data.ScopeEnd(Item) - Item.Begin).c_str(), std::isinf(Item.End) ? " (running)" : "");
		ImGui::Text("Exclusive: %s", FormatTime(Item.Exclusive).c_str());
		ImGui::Text("Begin: %s", FormatTime(Item.Begin).c_str());
		ImGui::Text("Thread: %s, depth %u", Owner.Name.c_str(), Item.Depth);
		if (Item.Parent != None)
		{
			ImGui::Separator();
			u32 Shown = 0;
			for (u32 Parent = Item.Parent; Parent != None && Shown < 12; Parent = Owner.Scopes[Parent].Parent, Shown++)
			{
				ImGui::TextDisabled("  in %s", Data.Timers[Owner.Scopes[Parent].Timer].c_str());
			}
		}
		ImGui::EndTooltip();
	}

	void TimingView::DrawTimeline(const TraceData& Data)
	{
		// The wheel zooms the timeline: neither this window nor its track area scrolls with it (Ctrl+wheel scrolls the tracks).
		if (!ImGui::Begin(TimelineWindow, nullptr, ImGuiWindowFlags_NoScrollWithMouse | ImGuiWindowFlags_NoScrollbar))
		{
			ImGui::End();
			return;
		}

		if (ImGui::Button(ICON_FA_EXPAND " Fit"))
		{
			ShowRange(0.0, Data.Duration, false);
			Follow = false;
		}
		ImGui::SameLine();
		ImGui::BeginDisabled(!HasSelection);
		if (ImGui::Button(ICON_FA_MAGNIFYING_GLASS_PLUS " Zoom to selection"))
		{
			ShowRange(Selection.Begin, Selection.End, false);
			Follow = false;
		}
		ImGui::SameLine();
		if (ImGui::Button(ICON_FA_ERASER " Clear selection"))
		{
			HasSelection = false;
		}
		ImGui::EndDisabled();
		if (Data.Live)
		{
			ImGui::SameLine();
			ImGui::Checkbox("Follow", &Follow);
		}
		ImGui::SameLine();
		if (HasSelection)
		{
			ImGui::Text("Selection: %s .. %s (%s)", FormatTime(Selection.Begin).c_str(), FormatTime(Selection.End).c_str(), FormatTime(Selection.End - Selection.Begin).c_str());
		}
		else
		{
			ImGui::TextDisabled("Wheel: zoom, Shift+wheel or right/middle drag: pan, left drag: select, double-click: select scope");
		}

		ImGuiIO& Io = ImGui::GetIO();
		const ImVec2 RulerOrigin = ImGui::GetCursorScreenPos();
		const float Width = std::max(ImGui::GetContentRegionAvail().x, 100.0f);
		const double SecondsPerPixel = ViewDuration / Width;
		auto ToX = [&](double Time) { return RulerOrigin.x + float((Time - ViewStart) / SecondsPerPixel); };
		auto ToTime = [&](float X) { return ViewStart + double(X - RulerOrigin.x) * SecondsPerPixel; };

		// Ruler
		// Two rows: time ticks on top, frames below, so their labels never overlap.
		const float RulerRow = ImGui::GetTextLineHeight() + 4.0f;
		const float RulerHeight = RulerRow * 2.0f;
		ImDrawList* RulerList = ImGui::GetWindowDrawList();
		ImGui::InvisibleButton("##Ruler", ImVec2(Width, RulerHeight));
		const bool RulerHovered = ImGui::IsItemHovered();
		RulerList->AddRectFilled(RulerOrigin, ImVec2(RulerOrigin.x + Width, RulerOrigin.y + RulerHeight), IM_COL32(30, 30, 36, 255));
		RulerList->AddRectFilled(ImVec2(RulerOrigin.x, RulerOrigin.y + RulerRow), ImVec2(RulerOrigin.x + Width, RulerOrigin.y + RulerHeight), IM_COL32(40, 34, 26, 255));
		const double Step = NiceStep(SecondsPerPixel * 90.0);
		for (double Tick = std::floor(ViewStart / Step) * Step; Tick < ViewStart + ViewDuration; Tick += Step)
		{
			const float X = ToX(Tick);
			RulerList->AddLine(ImVec2(X, RulerOrigin.y + RulerRow - 6.0f), ImVec2(X, RulerOrigin.y + RulerRow), IM_COL32(160, 160, 170, 255));
			RulerList->AddText(ImVec2(X + 3.0f, RulerOrigin.y + 2.0f), IM_COL32(170, 170, 180, 255), FormatTime(Tick).c_str());
		}

		// Visible frames: the ruler marks each boundary and names the frame when there is room.
		u32 FirstFrame = None;
		u32 EndFrame = 0;
		if (!Data.Frames.empty())
		{
			FirstFrame = Data.FindFrame(ViewStart);
			FirstFrame = FirstFrame == None ? 0 : FirstFrame;
			EndFrame = FirstFrame;
			while (EndFrame < Data.Frames.size() && Data.Frames[EndFrame] <= ViewStart + ViewDuration)
			{
				EndFrame++;
			}

			float LastX = -1e9f;
			for (u32 Frame = FirstFrame; Frame < EndFrame; Frame++)
			{
				const float X = ToX(Data.Frames[Frame]);
				if (X - LastX < 6.0f)
				{
					continue;
				}
				RulerList->AddLine(ImVec2(X, RulerOrigin.y + RulerRow), ImVec2(X, RulerOrigin.y + RulerHeight), IM_COL32(150, 150, 160, 200));
				const float Next = ToX(Data.FrameEnd(Frame));
				if (Next - X > 70.0f)
				{
					string64 Label;
					xr_sprintf(Label, "#%u %s", Frame, FormatTime(Data.FrameEnd(Frame) - Data.Frames[Frame]).c_str());
					RulerList->PushClipRect(ImVec2(X + 1.0f, RulerOrigin.y + RulerRow), ImVec2(Next - 2.0f, RulerOrigin.y + RulerHeight), true);
					RulerList->AddText(ImVec2(X + 4.0f, RulerOrigin.y + RulerRow + 2.0f), IM_COL32(255, 210, 120, 255), Label);
					RulerList->PopClipRect();
				}
				LastX = X;
			}
		}

		// CPU load: how many recorded threads run a scope at each moment (sum of busy time per pixel column).
		// It is built from the scopes alone: time a thread spends outside PROF_EVENT, waiting or descheduled is not seen.
		{
			const float LaneHeight = 34.0f;
			const ImVec2 LaneOrigin = ImGui::GetCursorScreenPos();
			ImGui::InvisibleButton("##CpuLoad", ImVec2(Width, LaneHeight));
			const bool LaneHovered = ImGui::IsItemHovered();
			constexpr float BinPixels = 2.0f;
			const u32 Bins = u32(Width / BinPixels) + 1;
			const double BinDuration = SecondsPerPixel * BinPixels;
			const double ViewLast = ViewStart + ViewDuration;
			CpuBusy.assign(Bins, 0.0);
			CpuPrimary.assign(Bins, 0.0);
			u32 Threads = 0;
			for (u32 TrackId = 0; TrackId < Data.Tracks.size(); TrackId++)
			{
				const Track& Item = Data.Tracks[TrackId];
				if (Item.Script || Item.Levels.empty() || Item.Levels[0].empty())
				{
					continue;
				}
				Threads++;
				const bool Primary = TrackId == (Data.DisplayOrder.empty() ? 0 : Data.DisplayOrder.front());
				const xr_vector<u32>& Roots = Item.Levels[0];
				auto It = std::lower_bound(Roots.begin(), Roots.end(), ViewStart, [&](u32 Index, double Value) { return Data.ScopeEnd(Item.Scopes[Index]) < Value; });
				for (; It != Roots.end(); ++It)
				{
					const Scope& Root = Item.Scopes[*It];
					if (Root.Begin > ViewLast)
					{
						break;
					}
					const double Begin = std::max(Root.Begin, ViewStart);
					const double End = std::min(Data.ScopeEnd(Root), ViewLast);
					u32 Bin = u32(std::max((Begin - ViewStart) / BinDuration, 0.0));
					for (; Bin < Bins; Bin++)
					{
						const double BinBegin = ViewStart + double(Bin) * BinDuration;
						const double BinEnd = BinBegin + BinDuration;
						if (BinBegin >= End)
						{
							break;
						}
						const double Overlap = (std::min(End, BinEnd) - std::max(Begin, BinBegin)) / BinDuration;
						CpuBusy[Bin] += Overlap;
						if (Primary)
						{
							CpuPrimary[Bin] += Overlap;
						}
					}
				}
			}

			double Peak = 1.0;
			for (double Value : CpuBusy)
			{
				Peak = std::max(Peak, Value);
			}
			const double Scale = std::ceil(Peak);
			ImDrawList* LaneList = ImGui::GetWindowDrawList();
			const float Bottom = LaneOrigin.y + LaneHeight;
			LaneList->AddRectFilled(LaneOrigin, ImVec2(LaneOrigin.x + Width, Bottom), IM_COL32(24, 24, 28, 255));
			for (u32 Bin = 0; Bin < Bins; Bin++)
			{
				const float X0 = LaneOrigin.x + float(Bin) * BinPixels;
				const float X1 = std::min(X0 + BinPixels, LaneOrigin.x + Width);
				const float AllY = Bottom - float(CpuBusy[Bin] / Scale) * (LaneHeight - 2.0f);
				const float PrimaryY = Bottom - float(CpuPrimary[Bin] / Scale) * (LaneHeight - 2.0f);
				if (CpuBusy[Bin] > 0)
				{
					LaneList->AddRectFilled(ImVec2(X0, AllY), ImVec2(X1, Bottom), IM_COL32(220, 90, 60, 230));
				}
				if (CpuPrimary[Bin] > 0)
				{
					LaneList->AddRectFilled(ImVec2(X0, PrimaryY), ImVec2(X1, Bottom), IM_COL32(70, 190, 80, 255));
				}
			}
			string64 Label;
			xr_sprintf(Label, "CPU  max %.0f of %u threads", Scale, Threads);
			LaneList->AddText(ImVec2(LaneOrigin.x + 4.0f, LaneOrigin.y + 1.0f), IM_COL32(220, 220, 230, 220), Label);
			if (LaneHovered)
			{
				const u32 Bin = std::min(Bins - 1, u32((Io.MousePos.x - LaneOrigin.x) / BinPixels));
				ImGui::SetTooltip("%s\nBusy threads: %.2f (first thread %.0f%%)\nGreen: the first thread in the list, red: all other threads.\nOnly time inside recorded scopes counts.",
					FormatTime(ToTime(Io.MousePos.x)).c_str(), CpuBusy[Bin], CpuPrimary[Bin] * 100.0);
			}
		}

		// Tracks
		ImGui::BeginChild("##Tracks", ImVec2(0, 0), ImGuiChildFlags_None, ImGuiWindowFlags_NoScrollWithMouse);
		ImDrawList* DrawList = ImGui::GetWindowDrawList();
		const ImVec2 WindowPos = ImGui::GetWindowPos();
		const float ScrollY = ImGui::GetScrollY();
		const float VisibleHeight = ImGui::GetWindowHeight();
		// Taller rows than the text so scopes read as bars, not lines.
		const float RowHeight = ImGui::GetTextLineHeight() + 8.0f;
		const float HeaderHeight = ImGui::GetTextLineHeight() + 6.0f;
		const bool CanvasHovered = ImGui::IsWindowHovered();
		const double ViewEnd = ViewStart + ViewDuration;

		u32 HoveredTrack = None;
		u32 HoveredScope = None;
		u32 HeaderClicked = None;
		const xr_string* GroupClicked = nullptr;
		float Y = 0.0f;

		const TimeRange IdleRange = ActiveRange(Data);
		auto TrackShown = [&](u32 TrackId)
		{
			const Track& Item = Data.Tracks[TrackId];
			if ((Item.Script && !ShowScripts) || Item.Scopes.empty())
			{
				return false;
			}

			// Idle means no work in the selection (or the whole capture), not in the visible window: the track list
			// must not jump while panning or zooming. Top-level scopes cover everything deeper.
			if (HideIdleTracks && !Item.Levels.empty())
			{
				const xr_vector<u32>& Roots = Item.Levels[0];
				auto It = std::lower_bound(Roots.begin(), Roots.end(), IdleRange.Begin, [&](u32 Index, double Value) { return Data.ScopeEnd(Item.Scopes[Index]) < Value; });
				if (It == Roots.end() || Item.Scopes[*It].Begin > IdleRange.End)
				{
					return false;
				}
			}
			return true;
		};

		// Threads in display order, gathered into groups by name; a script track stays with its thread.
		xr_vector<ThreadGroup> Groups;
		for (u32 TrackId : Data.DisplayOrder)
		{
			const Track& Item = Data.Tracks[TrackId];
			const u32 Owner = Item.Script && Item.Partner != None ? Item.Partner : TrackId;
			string32 OwnerId;
			xr_sprintf(OwnerId, "\x01%u", Owner);
			const xr_string Key = GroupThreads ? GroupKey(Data.Tracks[Owner].Name) : Data.Tracks[Owner].Name + OwnerId;
			auto Found = std::find_if(Groups.begin(), Groups.end(), [&](const ThreadGroup& Group) { return Group.Key == Key; });
			if (Found == Groups.end())
			{
				Groups.push_back({ Key, {}, 0 });
				Found = Groups.end() - 1;
			}
			Found->Tracks.push_back(TrackId);
			Found->Threads += Item.Script ? 0 : 1;
		}

		for (const ThreadGroup& Group : Groups)
		{
			u32 ShownThreads = 0;
			for (u32 TrackId : Group.Tracks)
			{
				ShownThreads += !Data.Tracks[TrackId].Script && TrackShown(TrackId) ? 1 : 0;
			}
			if (ShownThreads == 0)
			{
				continue;
			}

			const bool IsGroup = Group.Threads > 1;
			if (IsGroup)
			{
				const bool GroupCollapsed = std::find(CollapsedGroups.begin(), CollapsedGroups.end(), Group.Key) != CollapsedGroups.end();
				const float HeaderTop = WindowPos.y + Y - ScrollY;
				const ImVec2 HeaderMin(WindowPos.x, HeaderTop);
				const ImVec2 HeaderMax(WindowPos.x + Width, HeaderTop + HeaderHeight);
				if (HeaderTop + HeaderHeight >= WindowPos.y && HeaderTop <= WindowPos.y + VisibleHeight)
				{
					const bool HeaderHovered = CanvasHovered && ImGui::IsMouseHoveringRect(HeaderMin, HeaderMax);
					DrawList->AddRectFilled(HeaderMin, HeaderMax, HeaderHovered ? IM_COL32(64, 60, 48, 250) : IM_COL32(50, 46, 36, 250));
					const float ArrowSize = ImGui::GetTextLineHeight() * 0.6f;
					ImGui::RenderArrow(DrawList, ImVec2(HeaderMin.x + 6.0f, HeaderMin.y + (HeaderHeight - ArrowSize) * 0.5f - 1.0f), IM_COL32(230, 210, 160, 255),
						GroupCollapsed ? ImGuiDir_Right : ImGuiDir_Down, 0.6f);
					string256 Title;
					xr_sprintf(Title, "%s  (%u threads, %u active here)", Group.Key.c_str(), Group.Threads, ShownThreads);
					DrawList->AddText(ImVec2(HeaderMin.x + 22.0f, HeaderMin.y + 3.0f), IM_COL32(240, 220, 170, 255), Title);
					if (HeaderHovered && ImGui::IsMouseClicked(ImGuiMouseButton_Left))
					{
						GroupClicked = &Group.Key;
					}
				}
				Y += HeaderHeight;

				// Merged lane: per frame, the top-level work of all threads in the group summed by task.
				// Blocks follow each other from the frame start; if the sum exceeds the frame (parallel work),
				// they are scaled to fit and the label keeps the real total.
				{
					const float LaneTop = WindowPos.y + Y - ScrollY;
					const float LaneHeight = RowHeight;
					if (LaneTop + LaneHeight >= WindowPos.y && LaneTop <= WindowPos.y + VisibleHeight && !Data.Frames.empty())
					{
						DrawList->AddRectFilled(ImVec2(WindowPos.x, LaneTop), ImVec2(WindowPos.x + Width, LaneTop + LaneHeight), IM_COL32(30, 28, 24, 255));
						const u32 FirstFrame = Data.FindFrame(ViewStart) == None ? 0 : Data.FindFrame(ViewStart);
						const u32 LastFrame = Data.FindFrame(ViewEnd) == None ? 0 : Data.FindFrame(ViewEnd);
						for (u32 Frame = FirstFrame; Frame <= LastFrame && Frame < Data.Frames.size(); Frame++)
						{
							const double FrameBegin = Data.Frames[Frame];
							const double FrameEnd = Data.FrameEnd(Frame);
							MergedTasks.clear();
							for (u32 TrackId : Group.Tracks)
							{
								const Track& Member = Data.Tracks[TrackId];
								if (Member.Script || Member.Levels.empty())
								{
									continue;
								}
								const xr_vector<u32>& Roots = Member.Levels[0];
								auto It = std::lower_bound(Roots.begin(), Roots.end(), FrameBegin, [&](u32 Index, double Value) { return Member.Scopes[Index].Begin < Value; });
								for (; It != Roots.end() && Member.Scopes[*It].Begin < FrameEnd; ++It)
								{
									const Scope& Root = Member.Scopes[*It];
									auto Task = std::find_if(MergedTasks.begin(), MergedTasks.end(), [&](const MergedTask& Entry) { return Entry.Timer == Root.Timer; });
									if (Task == MergedTasks.end())
									{
										MergedTasks.push_back({ Root.Timer, 0.0, 0 });
										Task = MergedTasks.end() - 1;
									}
									Task->Time += Data.ScopeEnd(Root) - Root.Begin;
									Task->Count++;
								}
							}
							if (MergedTasks.empty())
							{
								continue;
							}

							std::sort(MergedTasks.begin(), MergedTasks.end(), [](const MergedTask& Left, const MergedTask& Right) { return Left.Time > Right.Time; });
							double Sum = 0;
							for (const MergedTask& Task : MergedTasks)
							{
								Sum += Task.Time;
							}
							const double Fit = Sum > FrameEnd - FrameBegin ? (FrameEnd - FrameBegin) / Sum : 1.0;
							double Cursor = FrameBegin;
							for (const MergedTask& Task : MergedTasks)
							{
								const double TaskEnd = Cursor + Task.Time * Fit;
								const float X0 = std::max(ToX(Cursor), WindowPos.x);
								const float X1 = std::min(std::max(ToX(TaskEnd), X0 + 1.0f), WindowPos.x + Width);
								Cursor = TaskEnd;
								if (X1 <= WindowPos.x || X0 >= WindowPos.x + Width)
								{
									continue;
								}
								const char* Name = TimerName(Data, Task.Timer);
								const ImVec2 Min(X0, LaneTop + 1.0f);
								const ImVec2 Max(X1, LaneTop + LaneHeight - 1.0f);
								DrawList->AddRectFilled(Min, Max, NameColor(Name));
								if (X1 - X0 > 30.0f)
								{
									string256 Label;
									xr_sprintf(Label, "%s %s", Name, FormatTime(Task.Time).c_str());
									DrawList->PushClipRect(Min, Max, true);
									DrawList->AddText(ImVec2(X0 + 3.0f, LaneTop + 2.0f), IM_COL32(20, 20, 20, 255), Label);
									DrawList->PopClipRect();
								}
								if (CanvasHovered && ImGui::IsMouseHoveringRect(Min, Max))
								{
									ImGui::SetTooltip("%s\nFrame %u: %s in %u calls across the group\n%.0f%% of the frame%s", Name, Frame, FormatTime(Task.Time).c_str(), Task.Count,
										Task.Time / (FrameEnd - FrameBegin) * 100.0, Fit < 1.0 ? "\nThe group ran in parallel: blocks are scaled to fit the frame." : "");
								}
							}
						}
					}
					Y += RowHeight;
				}

				if (GroupCollapsed)
				{
					continue;
				}
			}

			const float Indent = IsGroup ? 12.0f : 0.0f;
			for (u32 TrackId : Group.Tracks)
			{
				const Track& Item = Data.Tracks[TrackId];
				if (!TrackShown(TrackId))
				{
					continue;
				}

				const bool Collapsed = CollapsedTracks[TrackId] != 0;

				const float HeaderTop = WindowPos.y + Y - ScrollY;
				const ImVec2 HeaderMin(WindowPos.x + Indent, HeaderTop);
				const ImVec2 HeaderMax(WindowPos.x + Width, HeaderTop + HeaderHeight);
				if (HeaderTop + HeaderHeight >= WindowPos.y && HeaderTop <= WindowPos.y + VisibleHeight)
				{
					const bool HeaderHovered = CanvasHovered && ImGui::IsMouseHoveringRect(HeaderMin, HeaderMax);
					DrawList->AddRectFilled(HeaderMin, HeaderMax, HeaderHovered ? IM_COL32(52, 56, 68, 245) : IM_COL32(38, 40, 48, 245));
					DrawList->AddRectFilled(HeaderMin, ImVec2(HeaderMin.x + 3.0f, HeaderMax.y), NameColor(Item.Name.c_str()));
					const float ArrowSize = ImGui::GetTextLineHeight() * 0.6f;
					ImGui::RenderArrow(DrawList, ImVec2(HeaderMin.x + 8.0f, HeaderMin.y + (HeaderHeight - ArrowSize) * 0.5f - 1.0f), IM_COL32(200, 200, 210, 255),
						Collapsed ? ImGuiDir_Right : ImGuiDir_Down, 0.6f);
					DrawList->AddText(ImVec2(HeaderMin.x + 24.0f, HeaderMin.y + 3.0f), Item.Script ? IM_COL32(170, 210, 255, 255) : IM_COL32(235, 235, 235, 255), Item.Name.c_str());
					string128 Info;
					xr_sprintf(Info, "%u scopes, depth %u", u32(Item.Scopes.size()), u32(Item.Levels.size()));
					DrawList->AddText(ImVec2(HeaderMin.x + 34.0f + ImGui::CalcTextSize(Item.Name.c_str()).x, HeaderMin.y + 3.0f), IM_COL32(130, 130, 140, 255), Info);
					if (CanvasHovered && ImGui::IsMouseHoveringRect(HeaderMin, HeaderMax) && ImGui::IsMouseClicked(ImGuiMouseButton_Left))
					{
						HeaderClicked = TrackId;
					}
				}
				Y += HeaderHeight;

				if (Collapsed)
				{
					continue;
				}

				const u32 ShownLevels = MaxDepth > 0 ? std::min(u32(Item.Levels.size()), u32(MaxDepth)) : u32(Item.Levels.size());
				for (u32 Depth = 0; Depth < ShownLevels; Depth++, Y += RowHeight)
				{
					const float RowTop = WindowPos.y + Y - ScrollY;
					if (RowTop + RowHeight < WindowPos.y || RowTop > WindowPos.y + VisibleHeight)
					{
						continue;
					}

					const xr_vector<u32>& Level = Item.Levels[Depth];
					auto First = std::lower_bound(Level.begin(), Level.end(), ViewStart, [&](u32 Index, double Value) { return Item.Scopes[Index].End < Value; });
					float MergedBegin = -1.0f;
					float MergedEnd = -1.0f;
					auto FlushMerged = [&]()
					{
						if (MergedBegin >= 0.0f)
						{
							DrawList->AddRectFilled(ImVec2(MergedBegin, RowTop), ImVec2(std::max(MergedEnd, MergedBegin + 1.0f), RowTop + RowHeight - 1.0f), IM_COL32(110, 110, 120, 255));
							MergedBegin = -1.0f;
						}
					};

					for (auto It = First; It != Level.end(); ++It)
					{
						const Scope& Entry = Item.Scopes[*It];
						if (Entry.Begin > ViewEnd)
						{
							break;
						}

						const float X0 = std::max(ToX(Entry.Begin), WindowPos.x - 2.0f);
						const double EntryEnd = Data.ScopeEnd(Entry);
						const float X1 = std::min(ToX(EntryEnd), WindowPos.x + Width + 2.0f);
						if (X1 - X0 < MinScopeWidth)
						{
							if (MergedBegin >= 0.0f && X0 - MergedEnd < 2.0f)
							{
								MergedEnd = std::max(MergedEnd, X1);
							}
							else
							{
								FlushMerged();
								MergedBegin = X0;
								MergedEnd = X1;
							}
							continue;
						}
						FlushMerged();

						const char* Name = Data.Timers[Entry.Timer].c_str();
						const bool Dimmed = SelectedTimer != None && SelectedTimer != Entry.Timer;
						const ImVec2 Min(X0, RowTop);
						const ImVec2 Max(X1, RowTop + RowHeight - 1.0f);
						DrawList->AddRectFilled(Min, Max, NameColor(Name, Dimmed ? 0.3f : 1.0f));
						// A dark outline separates neighbouring scopes of similar colour.
						if (X1 - X0 > 3.0f)
						{
							DrawList->AddRect(Min, Max, Dimmed ? IM_COL32(0, 0, 0, 60) : IM_COL32(0, 0, 0, 150));
						}
						if (X1 - X0 > 18.0f)
						{
							string512 Label;
							if (Entry.Text != None)
							{
								xr_sprintf(Label, "%s [%s] %s", Name, Data.Texts[Entry.Text].c_str(), FormatTime(EntryEnd - Entry.Begin).c_str());
							}
							else
							{
								xr_sprintf(Label, "%s %s", Name, FormatTime(EntryEnd - Entry.Begin).c_str());
							}
							DrawList->PushClipRect(Min, Max, true);
							DrawList->AddText(ImVec2(Min.x + 3.0f, Min.y + 3.5f), Dimmed ? IM_COL32(20, 20, 20, 120) : IM_COL32(15, 15, 15, 255), Label);
							DrawList->PopClipRect();
						}

						if (SelectedTrack == TrackId && SelectedScope == *It)
						{
							// Selected scope: light wash plus a bright double outline.
							DrawList->AddRectFilled(Min, Max, IM_COL32(255, 255, 255, 50));
							DrawList->AddRect(ImVec2(Min.x - 2.0f, Min.y - 2.0f), ImVec2(Max.x + 2.0f, Max.y + 2.0f), IM_COL32(255, 210, 60, 255), 0.0f, 0, 2.0f);
							DrawList->AddRect(Min, Max, IM_COL32(20, 20, 20, 255));
						}

						if (CanvasHovered && ImGui::IsMouseHoveringRect(Min, Max))
						{
							HoveredTrack = TrackId;
							HoveredScope = *It;
							DrawList->AddRectFilled(Min, Max, IM_COL32(255, 255, 255, 35));
							DrawList->AddRect(Min, Max, IM_COL32(255, 255, 255, 220), 0.0f, 0, 1.5f);
						}
					}
					FlushMerged();
				}
			}
		}
		ImGui::SetCursorPosY(Y + RowHeight);
		ImGui::Dummy(ImVec2(1.0f, 1.0f));

		// Selection overlay
		const float CanvasTop = WindowPos.y;
		const float CanvasBottom = WindowPos.y + VisibleHeight;

		// Frame boundaries over the scopes, while frames are wide enough to tell apart.
		if (FirstFrame != None && EndFrame > FirstFrame && ToX(Data.FrameEnd(FirstFrame)) - ToX(Data.Frames[FirstFrame]) >= 6.0f)
		{
			for (u32 Frame = FirstFrame; Frame < EndFrame; Frame++)
			{
				const float X = ToX(Data.Frames[Frame]);
				DrawList->AddLine(ImVec2(X, CanvasTop), ImVec2(X, CanvasBottom), IM_COL32(150, 150, 160, 90));
			}
		}

		// Hovering the ruler names the frame under the cursor.
		bool FrameClicked = false;
		if (RulerHovered && !Data.Frames.empty())
		{
			const u32 Frame = Data.FindFrame(ToTime(Io.MousePos.x));
			if (Frame != None)
			{
				ImGui::SetTooltip("Frame #%u\nStart: %s\nDuration: %s\nClick the frame row to zoom to it", Frame, FormatTime(Data.Frames[Frame]).c_str(),
					FormatTime(Data.FrameEnd(Frame) - Data.Frames[Frame]).c_str());
				// The frame row (lower half of the ruler) focuses the frame without selecting it.
				if (ImGui::IsMouseClicked(ImGuiMouseButton_Left) && Io.MousePos.y >= RulerOrigin.y + RulerRow)
				{
					ShowRange(Data.Frames[Frame], Data.FrameEnd(Frame), false);
					Follow = false;
					FrameClicked = true;
				}
			}
		}
		if (HasSelection || Selecting)
		{
			const float X0 = ToX(Selection.Begin);
			const float X1 = ToX(Selection.End);
			DrawList->AddRectFilled(ImVec2(X0, CanvasTop), ImVec2(X1, CanvasBottom), IM_COL32(90, 150, 255, 55));
			DrawList->AddLine(ImVec2(X0, CanvasTop), ImVec2(X0, CanvasBottom), IM_COL32(120, 180, 255, 255), 2.0f);
			DrawList->AddLine(ImVec2(X1, CanvasTop), ImVec2(X1, CanvasBottom), IM_COL32(120, 180, 255, 255), 2.0f);
			RulerList->AddRectFilled(ImVec2(X0, RulerOrigin.y), ImVec2(X1, RulerOrigin.y + RulerHeight), IM_COL32(90, 150, 255, 110));
		}

		// Interaction
		const bool Hovered = CanvasHovered || RulerHovered;
		// Shift+wheel and a horizontal wheel (touchpad) pan the timeline by a tenth of the view per notch.
		const float PanWheel = Io.KeyShift ? Io.MouseWheel : Io.MouseWheelH;
		if (Hovered && PanWheel != 0.0f)
		{
			ViewStart -= double(PanWheel) * ViewDuration * 0.1;
			Follow = false;
		}
		if (Hovered && Io.MouseWheel != 0.0f && !Io.KeyShift)
		{
			if (Io.KeyCtrl)
			{
				ImGui::SetScrollY(ImGui::GetScrollY() - Io.MouseWheel * RowHeight * 3.0f);
			}
			else
			{
				const double MouseTime = ToTime(Io.MousePos.x);
				const double Factor = Io.MouseWheel > 0 ? 0.8 : 1.25;
				ViewDuration = std::clamp(ViewDuration * Factor, 1e-7, std::max(Data.Duration * 1.5, 1e-3));
				ViewStart = MouseTime - (MouseTime - ViewStart) * (ViewDuration / (SecondsPerPixel * Width));
			}
		}

		if (Hovered && (ImGui::IsMouseDragging(ImGuiMouseButton_Right) || ImGui::IsMouseDragging(ImGuiMouseButton_Middle)))
		{
			// Panning away from the newest data stops following it.
			Follow = Follow && Io.MouseDelta.x == 0.0f;
			ViewStart -= Io.MouseDelta.x * SecondsPerPixel;
			ImGui::SetScrollY(ImGui::GetScrollY() - Io.MouseDelta.y);
		}

		// Headers toggle on press: the press frame is the only one that knows which header was hit.
		if (GroupClicked != nullptr || HeaderClicked != None)
		{
			if (GroupClicked != nullptr)
			{
				auto Found = std::find(CollapsedGroups.begin(), CollapsedGroups.end(), *GroupClicked);
				if (Found != CollapsedGroups.end())
				{
					CollapsedGroups.erase(Found);
				}
				else
				{
					CollapsedGroups.push_back(*GroupClicked);
				}
			}
			else
			{
				CollapsedTracks[HeaderClicked] ^= 1;
			}
			HeaderPressed = true;
		}
		else if (FrameClicked)
		{
			// Same as a header press: no selection drag and no scope click on release.
			HeaderPressed = true;
		}
		else if (Hovered && ImGui::IsMouseClicked(ImGuiMouseButton_Left))
		{
			SelectAnchor = ToTime(Io.MousePos.x);
			HeaderPressed = false;
		}

		if (Hovered && ImGui::IsMouseDragging(ImGuiMouseButton_Left, 4.0f) && !Selecting && !HeaderPressed)
		{
			Selecting = true;
		}

		if (Selecting)
		{
			const double Current = ToTime(Io.MousePos.x);
			Selection = { std::min(SelectAnchor, Current), std::max(SelectAnchor, Current) };
			HasSelection = true;
			if (!ImGui::IsMouseDown(ImGuiMouseButton_Left))
			{
				Selecting = false;
			}
		}
		else if (Hovered && ImGui::IsMouseReleased(ImGuiMouseButton_Left))
		{
			// A finished drag was handled above, so this release ends a click.
			if (HeaderPressed)
			{
				HeaderPressed = false;
			}
			else if (HoveredScope != None)
			{
				SelectedTrack = HoveredTrack;
				SelectedScope = HoveredScope;
				SelectedTimer = Data.Tracks[HoveredTrack].Scopes[HoveredScope].Timer;
			}
			else
			{
				SelectedTrack = None;
				SelectedScope = None;
				SelectedTimer = None;
			}
		}

		if (HoveredScope != None && ImGui::IsMouseDoubleClicked(ImGuiMouseButton_Left))
		{
			const Scope& Entry = Data.Tracks[HoveredTrack].Scopes[HoveredScope];
			Selection = { Entry.Begin, Data.ScopeEnd(Entry) };
			HasSelection = true;
		}

		if (HoveredScope != None && !Selecting)
		{
			DrawScopeTooltip(Data, HoveredTrack, HoveredScope);
		}
		else if (Hovered && !Selecting)
		{
			ImGui::SetTooltip("%s", FormatTime(ToTime(Io.MousePos.x)).c_str());
		}

		if (Hovered && ImGui::IsKeyPressed(ImGuiKey_F))
		{
			if (HasSelection)
			{
				ShowRange(Selection.Begin, Selection.End, false);
			}
			else
			{
				ShowRange(0.0, Data.Duration, false);
			}
		}

		ImGui::EndChild();
		ImGui::End();
	}

	void TimingView::DrawStatsTable(const char* Id, const TraceData& Data, xr_vector<TimerStats>& Rows, const char* Filter, bool Selectable)
	{
		constexpr ImGuiTableFlags Flags = ImGuiTableFlags_Sortable | ImGuiTableFlags_RowBg | ImGuiTableFlags_Borders | ImGuiTableFlags_Resizable |
			ImGuiTableFlags_ScrollY | ImGuiTableFlags_SizingFixedFit | ImGuiTableFlags_Hideable;
		if (!ImGui::BeginTable(Id, 7, Flags))
		{
			return;
		}

		ImGui::TableSetupScrollFreeze(0, 1);
		ImGui::TableSetupColumn("Name", ImGuiTableColumnFlags_WidthStretch | ImGuiTableColumnFlags_NoHide);
		// Fixed widths that fit "999.999 ms", so values never lose their unit.
		const float NumberWidth = ImGui::CalcTextSize("999.999 ms").x + 8.0f;
		ImGui::TableSetupColumn("Count", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_PreferSortDescending, ImGui::CalcTextSize("99999999").x + 8.0f);
		ImGui::TableSetupColumn("Incl", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_DefaultSort | ImGuiTableColumnFlags_PreferSortDescending, NumberWidth);
		ImGui::TableSetupColumn("Excl", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_PreferSortDescending, NumberWidth);
		ImGui::TableSetupColumn("Avg", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_PreferSortDescending, NumberWidth);
		ImGui::TableSetupColumn("Min", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_PreferSortDescending, NumberWidth);
		ImGui::TableSetupColumn("Max", ImGuiTableColumnFlags_WidthFixed | ImGuiTableColumnFlags_PreferSortDescending, NumberWidth);
		ImGui::TableHeadersRow();

		if (ImGuiTableSortSpecs* Specs = ImGui::TableGetSortSpecs(); Specs != nullptr && Specs->SpecsCount > 0)
		{
			const ImGuiTableColumnSortSpecs& Spec = Specs->Specs[0];
			const bool Ascending = Spec.SortDirection == ImGuiSortDirection_Ascending;
			auto Key = [&](const TimerStats& Row) -> double
			{
				switch (Spec.ColumnIndex)
				{
				case 1: return double(Row.Count);
				case 2: return Row.Inclusive;
				case 3: return Row.Exclusive;
				case 4: return Row.Count ? Row.Inclusive / double(Row.Count) : 0.0;
				case 5: return Row.Min;
				case 6: return Row.Max;
				default: return 0.0;
				}
			};
			std::sort(Rows.begin(), Rows.end(), [&](const TimerStats& Left, const TimerStats& Right)
			{
				if (Spec.ColumnIndex == 0)
				{
					const int Order = xr_strcmp(TimerName(Data, Left.Timer), TimerName(Data, Right.Timer));
					return Ascending ? Order < 0 : Order > 0;
				}
				return Ascending ? Key(Left) < Key(Right) : Key(Left) > Key(Right);
			});
		}

		// Heat: inclusive/exclusive/max cells are tinted by their share of the largest value in the table.
		double MaxInclusive = 0;
		double MaxExclusive = 0;
		double MaxSingle = 0;
		for (const TimerStats& Row : Rows)
		{
			MaxInclusive = std::max(MaxInclusive, Row.Inclusive);
			MaxExclusive = std::max(MaxExclusive, Row.Exclusive);
			MaxSingle = std::max(MaxSingle, Row.Max);
		}
		auto Heat = [](double Value, double Max)
		{
			const float Share = Max > 0 ? float(std::clamp(Value / Max, 0.0, 1.0)) : 0.0f;
			if (Share > 0.02f)
			{
				ImGui::TableSetBgColor(ImGuiTableBgTarget_CellBg, IM_COL32(230, 90 + int(90 * (1.0f - Share)), 50, int(20 + 140 * Share)));
			}
		};

		for (const TimerStats& Row : Rows)
		{
			const char* Name = TimerName(Data, Row.Timer);
			if (!PassesFilter(Name, Filter))
			{
				continue;
			}

			ImGui::TableNextRow();
			ImGui::TableNextColumn();
			ImGui::PushID(int(Row.Timer));
			if (Selectable)
			{
				if (ImGui::Selectable(Name, SelectedTimer == Row.Timer, ImGuiSelectableFlags_SpanAllColumns))
				{
					SelectedTimer = SelectedTimer == Row.Timer ? None : Row.Timer;
					SelectedScope = None;
				}
			}
			else
			{
				ImGui::TextUnformatted(Name);
			}
			ImGui::PopID();
			ImGui::TableNextColumn();
			ImGui::Text("%llu", (unsigned long long)Row.Count);
			ImGui::TableNextColumn();
			Heat(Row.Inclusive, MaxInclusive);
			ImGui::TextUnformatted(FormatTime(Row.Inclusive).c_str());
			ImGui::TableNextColumn();
			Heat(Row.Exclusive, MaxExclusive);
			ImGui::TextUnformatted(FormatTime(Row.Exclusive).c_str());
			ImGui::TableNextColumn();
			ImGui::TextUnformatted(FormatTime(Row.Count ? Row.Inclusive / double(Row.Count) : 0.0).c_str());
			ImGui::TableNextColumn();
			ImGui::TextUnformatted(FormatTime(Row.Min).c_str());
			ImGui::TableNextColumn();
			Heat(Row.Max, MaxSingle);
			ImGui::TextUnformatted(FormatTime(Row.Max).c_str());
		}
		ImGui::EndTable();
	}

	void TimingView::DrawTimers(const TraceData& Data)
	{
		if (!ImGui::Begin(TimersWindow))
		{
			ImGui::End();
			return;
		}

		DrawTrackFilter(Data);
		ImGui::SameLine();
		ImGui::SetNextItemWidth(-1.0f);
		ImGui::InputTextWithHint("##TimerFilter", "Filter", TimerFilter, sizeof(TimerFilter));
		ImGui::TextDisabled(HasSelection ? "Scopes that begin in the selection" : "Whole capture (drag in the timing view to select a range)");
		DrawStatsTable("##Timers", Data, Stats, TimerFilter, true);
		ImGui::End();
	}

	void TimingView::BuildCallTree(const TraceData& Data)
	{
		JobOut.TreeIgnoresFilter = false;
		JobOut.TreeOfScope = JobIn.Scope != None && JobIn.ScopeTrack < Data.Tracks.size() && JobIn.Scope < Data.Tracks[JobIn.ScopeTrack].Scopes.size() &&
			!JobIn.AllCalls;
		if (JobOut.TreeOfScope)
		{
			CollectScopeTree(Data);
			return;
		}
		CollectCallTree(Data, JobIn.Filter);
		// A scope picked on another thread than the Thread filter: show its calls rather than an empty tree.
		if (!JobOut.Tree.empty() && JobOut.Tree[0].Count == 0 && JobIn.Filter != None)
		{
			CollectCallTree(Data, None);
			JobOut.TreeIgnoresFilter = true;
		}
	}

	// The one call selected in the timing view and everything it called, merged by timer per level.
	void TimingView::CollectScopeTree(const TraceData& Data)
	{
		JobOut.Tree.clear();
		const Track& Item = Data.Tracks[JobIn.ScopeTrack];
		const Scope& RootScope = Item.Scopes[JobIn.Scope];
		JobOut.Tree.push_back({ RootScope.Timer });
		const double RootEnd = Data.ScopeEnd(RootScope);
		TreeIntervals.clear();
		TreeIntervals.push_back({ Item.OsThreadId, RootScope.Begin, RootEnd });
		xr_vector<u32> Chain;
		for (u32 ScopeIndex = JobIn.Scope; ScopeIndex < Item.Scopes.size(); ScopeIndex++)
		{
			const Scope& Entry = Item.Scopes[ScopeIndex];
			if (ScopeIndex != JobIn.Scope && Entry.Begin >= RootEnd)
			{
				break;
			}

			// Path from the selected scope down to this one; scopes outside it (siblings) are skipped.
			Chain.clear();
			u32 Cursor = ScopeIndex;
			while (Cursor != None && Cursor != JobIn.Scope && Cursor < Item.Scopes.size())
			{
				Chain.push_back(Cursor);
				Cursor = Item.Scopes[Cursor].Parent;
			}
			if (Cursor != JobIn.Scope)
			{
				continue;
			}

			u32 Node = 0;
			for (u32 Step = u32(Chain.size()); Step-- > 0;)
			{
				const u32 Timer = Item.Scopes[Chain[Step]].Timer;
				u32 Child = None;
				for (u32 Candidate : JobOut.Tree[Node].Children)
				{
					if (JobOut.Tree[Candidate].Timer == Timer)
					{
						Child = Candidate;
						break;
					}
				}
				if (Child == None)
				{
					Child = u32(JobOut.Tree.size());
					JobOut.Tree.push_back({ Timer });
					JobOut.Tree[Node].Children.push_back(Child);
				}
				Node = Child;
			}

			CallNode& Target = JobOut.Tree[Node];
			Target.Inclusive += Data.ScopeEnd(Entry) - Entry.Begin;
			Target.Exclusive += Entry.Exclusive;
			Target.Count++;
		}

		AddSampledStacks(Data);
		for (CallNode& Node : JobOut.Tree)
		{
			std::sort(Node.Children.begin(), Node.Children.end(), [&](u32 Left, u32 Right) { return JobOut.Tree[Left].Inclusive > JobOut.Tree[Right].Inclusive; });
		}
	}

	void TimingView::CollectCallTree(const TraceData& Data, u32 Filter)
	{
		JobOut.Tree.clear();
		TreeIntervals.clear();
		if (JobIn.Timer == None)
		{
			return;
		}

		JobOut.Tree.push_back({ JobIn.Timer });
		xr_vector<u32> Chain;
		for (u32 TrackId = 0; TrackId < Data.Tracks.size(); TrackId++)
		{
			const Track& Item = Data.Tracks[TrackId];
			if (Filter != None && Filter != TrackId)
			{
				continue;
			}

			auto First = std::lower_bound(Item.Scopes.begin(), Item.Scopes.end(), JobIn.Range.Begin, [](const Scope& Entry, double Value) { return Entry.Begin < Value; });
			for (u32 ScopeIndex = u32(First - Item.Scopes.begin()); ScopeIndex < Item.Scopes.size(); ScopeIndex++)
			{
				const Scope& Entry = Item.Scopes[ScopeIndex];
				if (Entry.Begin >= JobIn.Range.End)
				{
					break;
				}
				if (std::isinf(Entry.End))
				{
					continue;
				}

				// The chain up to the outermost call of the selected timer; scopes outside such a call are skipped.
				Chain.clear();
				u32 Root = None;
				for (u32 Cursor = ScopeIndex; Cursor != None && Cursor < Item.Scopes.size(); Cursor = Item.Scopes[Cursor].Parent)
				{
					Chain.push_back(Cursor);
					if (Item.Scopes[Cursor].Timer == JobIn.Timer)
					{
						Root = u32(Chain.size());
					}
				}
				if (Root == None)
				{
					continue;
				}
				if (Root == 1)
				{
					TreeIntervals.push_back({ Item.OsThreadId, Entry.Begin, Entry.End }); // an outermost call: its samples count
				}

				// Walk from the outermost selected call down to this scope, creating nodes by timer.
				u32 Node = 0;
				for (u32 Step = Root - 1; Step-- > 0;)
				{
					const u32 Timer = Item.Scopes[Chain[Step]].Timer;
					u32 Child = None;
					for (u32 Candidate : JobOut.Tree[Node].Children)
					{
						if (JobOut.Tree[Candidate].Timer == Timer)
						{
							Child = Candidate;
							break;
						}
					}
					if (Child == None)
					{
						Child = u32(JobOut.Tree.size());
						JobOut.Tree.push_back({ Timer });
						JobOut.Tree[Node].Children.push_back(Child);
					}
					Node = Child;
				}

				CallNode& Target = JobOut.Tree[Node];
				Target.Inclusive += Entry.End - Entry.Begin;
				Target.Exclusive += Entry.Exclusive;
				Target.Count++;
			}
		}

		AddSampledStacks(Data);
		for (CallNode& Node : JobOut.Tree)
		{
			std::sort(Node.Children.begin(), Node.Children.end(), [&](u32 Left, u32 Right) { return JobOut.Tree[Left].Inclusive > JobOut.Tree[Right].Inclusive; });
		}
	}

	void TimingView::DrawCallNode(const TraceData& Data, u32 NodeIndex, double RootTime, u32 Depth)
	{
		const CallNode& Node = CallTree[NodeIndex];
		ImGui::TableNextRow();
		ImGui::TableNextColumn();
		ImGuiTreeNodeFlags Flags = ImGuiTreeNodeFlags_SpanAllColumns | ImGuiTreeNodeFlags_OpenOnArrow | ImGuiTreeNodeFlags_OpenOnDoubleClick;
		if (Node.Children.empty())
		{
			Flags |= ImGuiTreeNodeFlags_Leaf | ImGuiTreeNodeFlags_NoTreePushOnOpen;
		}
		if (Depth < 2)
		{
			Flags |= ImGuiTreeNodeFlags_DefaultOpen;
		}
		ImGui::PushID(int(NodeIndex));
		const bool Sampled = !Node.Function.empty();
		if (Sampled)
		{
			ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(0.6f, 0.8f, 1.0f, 1.0f));
		}
		const bool Open = ImGui::TreeNodeEx("##Call", Flags, "%s", Sampled ? Node.Function.c_str() : TimerName(Data, Node.Timer));
		if (Sampled)
		{
			ImGui::PopStyleColor();
		}
		if (ImGui::IsItemClicked() && !ImGui::IsItemToggledOpen() && NodeIndex != 0 && !Sampled)
		{
			SelectedTimer = Node.Timer; // re-root the tree and the callers/callees on this call
			SelectedScope = None;
		}
		ImGui::PopID();

		const float Share = RootTime > 0 ? float(Node.Inclusive / RootTime) : 0.0f;
		ImGui::TableNextColumn();
		ImGui::TableSetBgColor(ImGuiTableBgTarget_CellBg, IM_COL32(230, 90 + int(90 * (1.0f - Share)), 50, int(20 + 140 * Share)));
		ImGui::Text("%.1f%%", Share * 100.0f);
		ImGui::TableNextColumn();
		ImGui::TextUnformatted(FormatTime(Node.Inclusive).c_str());
		ImGui::TableNextColumn();
		ImGui::TextUnformatted(FormatTime(Node.Exclusive).c_str());
		ImGui::TableNextColumn();
		if (Sampled)
		{
			ImGui::TextDisabled("%llu smp", (unsigned long long)Node.Count);
			ImGui::TableNextColumn();
		}
		else
		{
			ImGui::Text("%llu", (unsigned long long)Node.Count);
			ImGui::TableNextColumn();
			ImGui::TextUnformatted(FormatTime(Node.Count ? Node.Inclusive / double(Node.Count) : 0.0).c_str());
		}

		if (Open && !Node.Children.empty())
		{
			for (u32 Child : Node.Children)
			{
				DrawCallNode(Data, Child, RootTime, Depth + 1);
			}
			ImGui::TreePop();
		}
	}

	void TimingView::DrawCallTree(const TraceData& Data)
	{
		if (!ImGui::Begin(CallTreeWindow))
		{
			ImGui::End();
			return;
		}

		if (CallTree.empty())
		{
			ImGui::TextDisabled("Select a timer in the Timers panel or a scope in the timing view.");
			ImGui::End();
			return;
		}
		if (CallTree[0].Count == 0)
		{
			ImGui::TextDisabled("%s is not called in %s.", TimerName(Data, CallTree[0].Timer), HasSelection ? "the selection" : "the capture");
			ImGui::End();
			return;
		}

		if (SelectedScope != None)
		{
			int Mode = CallTreeAllCalls ? 1 : 0;
			ImGui::RadioButton("Selected call", &Mode, 0);
			ImGui::SameLine();
			ImGui::RadioButton(HasSelection ? "All calls in the selection" : "All calls in the capture", &Mode, 1);
			CallTreeAllCalls = Mode == 1;
		}
		ImGui::TextDisabled(CallTreeOfScope ? "The call selected in the timing view and the calls it made. Click a row to show all calls of that timer."
											: "Every call of the selected timer in the range, merged; below it the calls it made. Click a row to select that timer.");
		if (CallTreeIgnoresFilter)
		{
			ImGui::TextColored(ImVec4(1.0f, 0.75f, 0.35f, 1.0f), "Not called on the filtered thread: showing all threads.");
		}
		constexpr ImGuiTableFlags Flags = ImGuiTableFlags_RowBg | ImGuiTableFlags_BordersInnerV | ImGuiTableFlags_Resizable | ImGuiTableFlags_ScrollY | ImGuiTableFlags_SizingFixedFit;
		if (ImGui::BeginTable("##CallTree", 6, Flags))
		{
			ImGui::TableSetupScrollFreeze(0, 1);
			ImGui::TableSetupColumn("Call", ImGuiTableColumnFlags_WidthStretch);
			ImGui::TableSetupColumn("%", ImGuiTableColumnFlags_WidthFixed, ImGui::CalcTextSize("100.0%").x + 8.0f);
			ImGui::TableSetupColumn("Incl", ImGuiTableColumnFlags_WidthFixed, ImGui::CalcTextSize("999.99 ms").x + 8.0f);
			ImGui::TableSetupColumn("Excl", ImGuiTableColumnFlags_WidthFixed, ImGui::CalcTextSize("999.99 ms").x + 8.0f);
			ImGui::TableSetupColumn("Count", ImGuiTableColumnFlags_WidthFixed, ImGui::CalcTextSize("9999999").x + 8.0f);
			ImGui::TableSetupColumn("Avg", ImGuiTableColumnFlags_WidthFixed, ImGui::CalcTextSize("999.99 ms").x + 8.0f);
			ImGui::TableHeadersRow();
			DrawCallNode(Data, 0, CallTree[0].Inclusive, 0);
			ImGui::EndTable();
		}
		ImGui::End();
	}

	void TimingView::DrawButterfly(const TraceData& Data)
	{
		if (!ImGui::Begin(ButterflyWindow))
		{
			ImGui::End();
			return;
		}

		if (SelectedTimer == None)
		{
			ImGui::TextDisabled("Select a timer in the Timers panel or a scope in the timing view.");
			ImGui::End();
			return;
		}

		ImGui::Text("%s", Data.Timers[SelectedTimer].c_str());
		const float Half = (ImGui::GetContentRegionAvail().y - ImGui::GetTextLineHeightWithSpacing() * 2.0f) * 0.5f;
		ImGui::SeparatorText("Callers");
		ImGui::BeginChild("##Callers", ImVec2(0, std::max(Half, 60.0f)));
		DrawStatsTable("##CallersTable", Data, Callers, "", false);
		ImGui::EndChild();
		ImGui::SeparatorText("Callees");
		ImGui::BeginChild("##Callees");
		DrawStatsTable("##CalleesTable", Data, Callees, "", false);
		ImGui::EndChild();
		ImGui::End();
	}

	void TimingView::DrawFlame(const TraceData& Data)
	{
		if (!ImGui::Begin(FlameWindow))
		{
			ImGui::End();
			return;
		}

		DrawTrackFilter(Data);
		// A live capture gets its first samples after the view was set up: switch to them once.
		if (Data.HasSamples() && !FlameSamples && !FlameModeChosen)
		{
			FlameSamples = true;
			CacheValid = false;
		}
		if (Data.HasSamples())
		{
			ImGui::SameLine(0.0f, 16.0f);
			int Mode = FlameSamples ? 1 : 0;
			bool Changed = ImGui::RadioButton("Scopes", &Mode, 0);
			ImGui::SameLine();
			Changed |= ImGui::RadioButton("Samples", &Mode, 1);
			ImGui::SetItemTooltip("Time per function from periodic call stacks: every function, not only PROF_EVENT scopes.");
			FlameSamples = Mode == 1;
			ImGui::SameLine();
			ImGui::BeginDisabled(!FlameSamples);
			Changed |= ImGui::Checkbox("Inverted (hot functions on top)", &FlameSamplesInverted);
			ImGui::SameLine();
			Changed |= ImGui::Checkbox("Hide waits", &FlameHideWaits);
			ImGui::SetItemTooltip("Drop samples whose innermost frame is a kernel wait or sleep (NtWait*, NtDelayExecution, ...).\nHidden here: %s", FormatTime(FlameWaitTime).c_str());
			ImGui::EndDisabled();
			if (Changed)
			{
				FlameModeChosen = true;
				CacheValid = false;
			}
		}
		ImGui::SameLine();
		if (FlameSamples && Data.HasSamples())
		{
			ImGui::TextDisabled(HasSelection ? "Sampled CPU time per function in the selection" : "Sampled CPU time per function, whole capture");
			if (SampleSymbols.PendingCount() != 0)
			{
				ImGui::SameLine();
				ImGui::TextColored(ImVec4(0.6f, 0.8f, 1.0f, 1.0f), "(resolving %u symbols...)", SampleSymbols.PendingCount());
			}
		}
		else
		{
			ImGui::TextDisabled(HasSelection ? "CPU time per call path in the selection" : "CPU time per call path, whole capture");
		}
		DrawFlameGraph("##CpuFlame", Flame, FlameView, EFlameUnit::Time);
		ImGui::End();
	}

	// Function names of a recorded stack, outermost first; resolved once per stack (worker or idle UI only).
	const xr_vector<const char*>& TimingView::SampleNames(const TraceData& Data, u32 StackIndex)
	{
		if (SamplePaths.size() < Data.Stacks.size())
		{
			SamplePaths.resize(Data.Stacks.size());
			SamplePathReady.resize(Data.Stacks.size(), 0);
		}
		xr_vector<const char*>& Names = SamplePaths[StackIndex];
		if (SamplePathReady[StackIndex] == 0)
		{
			SamplePathReady[StackIndex] = 1;
			const CallStack& Stack = Data.Stacks[StackIndex];
			Names.clear();
			for (u32 Frame = Stack.Count; Frame-- > 0;)
			{
				Names.push_back(SampleSymbols.Resolve(Data.StackFrames[Stack.First + Frame]).Function.c_str());
			}
		}
		return Names;
	}

	bool TimingView::IsWaitFrame(const char* Name)
	{
		static const char* const WaitStubs[] = { "NtWait", "ZwWait", "NtDelayExecution", "ZwDelayExecution", "NtRemoveIoCompletion",
			"NtUserMsgWaitForMultipleObjects", "NtAlertThreadByThreadId", "NtWaitForAlertByThreadId", "NtSignalAndWaitForSingleObject" };
		return std::any_of(std::begin(WaitStubs), std::end(WaitStubs), [&](const char* Stub) { return strncmp(Name, Stub, strlen(Stub)) == 0; });
	}

	// Under the root call: the sampled call stacks taken while it ran, merged per function, with the frames
	// common to all of them (thread entry down to the call itself) folded away.
	void TimingView::AddSampledStacks(const TraceData& Data)
	{
		if (JobOut.Tree.empty() || !Data.HasSamples() || TreeIntervals.empty())
		{
			return;
		}

		const u32 HeaderNode = u32(JobOut.Tree.size());
		JobOut.Tree.push_back({ None });
		u32 Waits = 0;
		double Covered = 0;
		double Period = 0;

		for (const SampleInterval& Interval : TreeIntervals)
		{
			Covered += Interval.End - Interval.Begin;
			auto First = std::lower_bound(Data.Samples.begin(), Data.Samples.end(), Interval.Begin, [](const CpuSample& Item, double Time) { return Item.Time < Time; });
			for (auto It = First; It != Data.Samples.end() && It->Time < Interval.End; ++It)
			{
				if (It->OsThreadId != Interval.OsThreadId || It->Stack >= Data.Stacks.size())
				{
					continue;
				}
				Period = double(It->Period);
				const xr_vector<const char*>& Names = SampleNames(Data, It->Stack);
				if (Names.empty())
				{
					continue;
				}
				if (JobIn.HideWaits && IsWaitFrame(Names.back()))
				{
					Waits++;
					continue;
				}

				Period = double(It->Period);
				u32 Node = HeaderNode;
				JobOut.Tree[Node].Inclusive += Period;
				JobOut.Tree[Node].Count++;
				for (const char* Name : Names)
				{
					u32 Child = None;
					for (u32 Candidate : JobOut.Tree[Node].Children)
					{
						if (JobOut.Tree[Candidate].Key == Name)
						{
							Child = Candidate;
							break;
						}
					}
					if (Child == None)
					{
						Child = u32(JobOut.Tree.size());
						JobOut.Tree.push_back({ None });
						JobOut.Tree[Child].Key = Name;
						JobOut.Tree[Child].Function = Name;
						JobOut.Tree[Node].Children.push_back(Child);
					}
					Node = Child;
					JobOut.Tree[Node].Inclusive += Period;
					JobOut.Tree[Node].Count++;
				}
				JobOut.Tree[Node].Exclusive += Period;
			}
		}

		// The sampler skips a thread that used almost no CPU since its last sample (blocked in a wait, Present,
		// a lock): that time has no stack. Show it as its own row so the branch adds up to the call.
		const double Sampled = JobOut.Tree[HeaderNode].Inclusive + double(Waits) * Period;
		const double NotSampled = Covered - Sampled;
		if (JobOut.Tree[HeaderNode].Count == 0 && Waits == 0 && NotSampled <= 0)
		{
			JobOut.Tree.resize(HeaderNode);
			return;
		}

		// Fold the chain every sample shares (thread entry down to the call) and start at its deepest function.
		// When the samples never diverge, keep the last frames of that chain so the stack itself stays visible.
		constexpr u32 KeptFrames = 12;
		xr_vector<u32> Shared;
		u32 Common = HeaderNode;
		while (JobOut.Tree[Common].Children.size() == 1 && JobOut.Tree[JobOut.Tree[Common].Children[0]].Count == JobOut.Tree[HeaderNode].Count)
		{
			Common = JobOut.Tree[Common].Children[0];
			Shared.push_back(Common);
		}
		if (!Shared.empty() && JobOut.Tree[Common].Children.empty())
		{
			Common = Shared[Shared.size() > KeptFrames ? Shared.size() - KeptFrames : 0];
		}
		if (Common != HeaderNode)
		{
			JobOut.Tree[HeaderNode].Children = { Common };
		}
		// Samples of a blocked thread (Hide waits) are left out; say how many, or a long call looks nearly empty.
		string128 Title;
		if (Waits != 0)
		{
			xr_sprintf(Title, "Sampled call stacks (%u waiting, hidden)", Waits);
		}
		else
		{
			xr_strcpy(Title, "Sampled call stacks");
		}
		JobOut.Tree[HeaderNode].Function = Title;
		if (NotSampled > Covered * 0.05)
		{
			const u32 Blocked = u32(JobOut.Tree.size());
			JobOut.Tree.push_back({ None });
			JobOut.Tree[Blocked].Function = "Off CPU (blocked or waiting, no samples taken)";
			JobOut.Tree[Blocked].Inclusive = NotSampled;
			JobOut.Tree[Blocked].Exclusive = NotSampled;
			JobOut.Tree[0].Children.push_back(Blocked);
		}
		JobOut.Tree[0].Children.push_back(HeaderNode);
	}

	void TimingView::BuildSampleFlame(const TraceData& Data, const TimeRange& Range)
	{
		JobOut.Flame.Reset(Data);
		JobOut.WaitTime = 0;
		xr_hash_map<u64, u32> ThreadTracks;
		for (u32 TrackId = 0; TrackId < Data.Tracks.size(); TrackId++)
		{
			if (!Data.Tracks[TrackId].Script && Data.Tracks[TrackId].OsThreadId != 0)
			{
				ThreadTracks.emplace(Data.Tracks[TrackId].OsThreadId, TrackId);
			}
		}

		xr_vector<u32> Path;
		auto First = std::lower_bound(Data.Samples.begin(), Data.Samples.end(), Range.Begin, [](const CpuSample& Item, double Time) { return Item.Time < Time; });
		for (auto It = First; It != Data.Samples.end() && It->Time < Range.End; ++It)
		{
			auto Track = ThreadTracks.find(It->OsThreadId);
			if (Track == ThreadTracks.end() || (JobIn.Filter != None && JobIn.Filter != Track->second) || It->Stack >= Data.Stacks.size())
			{
				continue;
			}

			const xr_vector<const char*>& Names = SampleNames(Data, It->Stack);
			// The innermost frame is a kernel wait or sleep stub: the thread was blocked, not using the CPU.
			if (JobIn.HideWaits && !Names.empty() && IsWaitFrame(Names.back()))
			{
				JobOut.WaitTime += double(It->Period);
				continue;
			}

			Path.clear();
			if (JobIn.Inverted)
			{
				for (auto Name = Names.rbegin(); Name != Names.rend(); ++Name)
				{
					Path.push_back(JobOut.Flame.ExtraLabel(*Name));
				}
			}
			else
			{
				Path.push_back(JobOut.Flame.ExtraLabel(Data.Tracks[Track->second].Name.c_str()));
				for (const char* Name : Names)
				{
					Path.push_back(JobOut.Flame.ExtraLabel(Name));
				}
			}
			if (!Path.empty())
			{
				JobOut.Flame.AddPath(Path.data(), u32(Path.size()), double(It->Period));
			}
		}
	}

	void TimingView::DrawLog(const TraceData& Data)
	{
		if (!ImGui::Begin(LogWindow))
		{
			ImGui::End();
			return;
		}

		if (Data.Messages.empty())
		{
			ImGui::TextDisabled("No log messages in this capture.");
			ImGui::End();
			return;
		}

		ImGui::SetNextItemWidth(-1.0f);
		ImGui::InputTextWithHint("##LogFilter", "Filter", LogFilter, sizeof(LogFilter));
		constexpr ImGuiTableFlags Flags = ImGuiTableFlags_RowBg | ImGuiTableFlags_Borders | ImGuiTableFlags_Resizable | ImGuiTableFlags_ScrollY | ImGuiTableFlags_SizingFixedFit;
		if (ImGui::BeginTable("##Messages", 3, Flags))
		{
			ImGui::TableSetupScrollFreeze(0, 1);
			ImGui::TableSetupColumn("Time");
			ImGui::TableSetupColumn("Thread");
			ImGui::TableSetupColumn("Message", ImGuiTableColumnFlags_WidthStretch);
			ImGui::TableHeadersRow();

			// Filtering first keeps the clipper on a dense list.
			xr_vector<u32>& Visible = VisibleMessages;
			Visible.clear();
			for (u32 Index = 0; Index < Data.Messages.size(); Index++)
			{
				if (PassesFilter(Data.Messages[Index].Text.c_str(), LogFilter))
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
					const Message& Item = Data.Messages[Visible[Row]];
					ImGui::TableNextRow();
					ImGui::TableNextColumn();
					ImGui::PushID(Row);
					if (ImGui::Selectable(FormatTime(Item.Time).c_str(), false, ImGuiSelectableFlags_SpanAllColumns))
					{
						Follow = false;
						ViewStart = Item.Time - ViewDuration * 0.5;
					}
					ImGui::PopID();
					ImGui::TableNextColumn();
					ImGui::TextUnformatted(Data.Tracks[Item.Track].Name.c_str());
					ImGui::TableNextColumn();
					// Lock monitor reports: deadlocks and very long lock waits.
					if (strncmp(Item.Text.c_str(), "! DEADLOCK", 10) == 0 || strncmp(Item.Text.c_str(), "!   ", 4) == 0 || strncmp(Item.Text.c_str(), "! Lock wait", 11) == 0)
					{
						ImGui::TextColored(ImVec4(1.0f, 0.4f, 0.35f, 1.0f), "%s", Item.Text.c_str());
					}
					else
					{
						ImGui::TextUnformatted(Item.Text.c_str());
					}
				}
			}
			ImGui::EndTable();
		}
		ImGui::End();
	}
}
