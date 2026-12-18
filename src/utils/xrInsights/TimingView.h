#pragma once

#include "Symbolizer.h"
#include "Analysis.h"
#include "UiSettings.h"


#include <thread>

namespace Insights
{
	// Timing Insights: Frames, Timing (thread timeline), Timers, Callers/Callees, Flame Graph and Log panels.
	class TimingView
	{
	public:
		static constexpr const char* FramesWindow = "Frames##Timing";
		static constexpr const char* SecondsWindow = "Seconds##Timing";
		static constexpr const char* TimelineWindow = "Timing View##Timing";
		static constexpr const char* TimersWindow = "Timers##Timing";
		static constexpr const char* ButterflyWindow = "Callers / Callees##Timing";
		static constexpr const char* CallTreeWindow = "Call Tree##Timing";
		static constexpr const char* FlameWindow = "Flame Graph##Timing";
		static constexpr const char* LogWindow = "Log##Timing";

		TimingView() = default;
		~TimingView();
		TimingView(const TimingView&) = delete;
		TimingView& operator=(const TimingView&) = delete;

		void Reset(const TraceData& Data);
		// True while panels are being recomputed in the background; the capture must not change meanwhile.
		bool IsAnalyzing() const
		{
			return JobRunning;
		}
		void WaitAnalysis();
		// Options saved between runs.
		void ListSettings(UiSettings& Settings)
		{
			Settings.Add("TimingLuaTracks", &ShowScripts);
			Settings.Add("TimingHideIdle", &HideIdleTracks);
			Settings.Add("TimingGroupThreads", &GroupThreads);
			Settings.Add("TimingMaxDepth", &MaxDepth);
			Settings.Add("FramesBarWidth", &FrameBarWidth);
			Settings.Add("FramesFitAll", &FramesFitAll);
			Settings.Add("FlameSamplesInverted", &FlameSamplesInverted);
			Settings.Add("FlameHideWaits", &FlameHideWaits);
			Settings.Add("CallTreeAllCalls", &CallTreeAllCalls);
		}
		void OpenSettings()
		{
			ShowSettings = true;
		}
		void Draw(const TraceData& Data);
		void BuildLayout(u32 DockId);

		// The range the Timers, Callers/Callees and Flame Graph panels describe: the selection, or the whole capture.
		TimeRange ActiveRange(const TraceData& Data) const;
		void ShowRange(double Begin, double End, bool Select);

	private:
		double ViewStart = 0;
		double ViewDuration = 1;
		bool HasSelection = false;
		TimeRange Selection;
		bool Selecting = false;
		double SelectAnchor = 0;
		bool ShowScripts = true;
		// Hide tracks with nothing in the visible time range.
		bool HideIdleTracks = true;
		// Threads named alike apart from a trailing number ("Worker 1", "Worker 2") share a collapsible group.
		bool GroupThreads = true;
		// The left button went down on a track or group header: no selection drag, no click on release.
		bool HeaderPressed = false;
		xr_vector<xr_string> CollapsedGroups;
		// Live captures: keep the newest data in view.
		bool Follow = true;
		u64 CachedRevision = 0;

		u32 TrackFilter = None;
		u32 SelectedTimer = None;
		u32 SelectedTrack = None;
		u32 SelectedScope = None;
		FlameState FlameView;

		xr_vector<u8> CollapsedTracks;
		xr_vector<u32> VisibleMessages;
		bool CacheValid = false;
		TimeRange CachedRange;
		u32 CachedFilter = None;
		bool ButterflyValid = false;

		// Call tree of the selected timer: every call of it in the range, merged, with the calls made below.
		struct CallNode
		{
			u32 Timer;
			double Inclusive = 0;
			double Exclusive = 0;
			u64 Count = 0;
			xr_vector<u32> Children;
			// Sampled function (Timer unused; Count is then the sample count). A copy: symbol names are replaced
			// when background lookups finish.
			xr_string Function;
			const char* Key = nullptr; // worker only: symbol string the node was merged by
		};
		xr_vector<CallNode> CallTree;
		struct SampleInterval
		{
			u64 OsThreadId;
			double Begin;
			double End;
		};
		xr_vector<SampleInterval> TreeIntervals; // worker only: calls whose samples are added to the call tree
		const xr_vector<const char*>& SampleNames(const TraceData& Data, u32 Stack);
		static bool IsWaitFrame(const char* Name);
		void AddSampledStacks(const TraceData& Data);

		// Background analysis: Timers, flame graph, callers/callees and call tree are built on a worker from a
		// read-only capture and swapped in when done, so the window never waits for a large range.
		struct AnalysisInput
		{
			bool Full = false; // stats and flame graph too, not only the selected timer's panels
			TimeRange Range = { 0, 0 };
			u32 Filter = u32(-1);
			u64 Revision = 0;
			u32 Timer = u32(-1);
			u32 Scope = u32(-1);
			u32 ScopeTrack = u32(-1);
			bool AllCalls = false;
			bool Samples = false;
			bool Inverted = false;
			bool HideWaits = true;
		};
		struct AnalysisOutput
		{
			xr_vector<TimerStats> Stats;
			xr_vector<TimerStats> Callers;
			xr_vector<TimerStats> Callees;
			FlameTree Flame;
			double WaitTime = 0;
			xr_vector<CallNode> Tree;
			bool TreeIgnoresFilter = false;
			bool TreeOfScope = false;
		};
		AnalysisInput JobIn;
		AnalysisOutput JobOut;
		std::thread Job;
		xr_atomic_bool JobDone = false;
		bool JobRunning = false;
		bool JobSameView = false;
		bool CallTreeIgnoresFilter = false;
		bool CallTreeAllCalls = false; // with a scope selected in the timing view: all calls in the range instead of that one
		u32 CachedScope = u32(-1);
		u32 CachedScopeTrack = u32(-1);
		bool CachedAllCalls = false;
		bool CallTreeOfScope = false;
		void CollectScopeTree(const TraceData& Data); // the thread filter excluded every call, so all threads were used
		void CollectCallTree(const TraceData& Data, u32 Filter);
		void BuildCallTree(const TraceData& Data);
		void DrawCallTree(const TraceData& Data);
		void DrawCallNode(const TraceData& Data, u32 Node, double RootTime, u32 Depth);
		u32 CachedTimer = None;
		xr_vector<TimerStats> Stats;
		xr_vector<TimerStats> Callers;
		xr_vector<TimerStats> Callees;
		FlameTree Flame;
		// Flame graph from CPU samples instead of scopes (captures with the samples channel).
		bool FlameSamples = false;
		bool FlameSamplesInverted = false;
		bool FlameModeChosen = false;
		bool FlameHideWaits = true; // drop samples that stand in a kernel wait (the sampler caught a thread just as it blocked)
		double FlameWaitTime = 0;
		// Live data and background symbol names rebuild the panels at most twice a second.
		bool SymbolsDirty = false;
		double LastCacheBuild = 0; // the user picked Scopes or Samples; until then samples win once they arrive
		Symbolizer SampleSymbols;
		xr_vector<xr_vector<const char*>> SamplePaths; // per stack: function names, outermost first
		xr_vector<u8> SamplePathReady;
		void BuildSampleFlame(const TraceData& Data, const TimeRange& Range);

		char TimerFilter[128] = {};
		char LogFilter[128] = {};
		float FrameScaleMs = 0;
		float FrameBarWidth = 6.0f;
		bool FramesFitAll = false;
		bool ShowSettings = false; // the Settings window (View -> Settings)
		int MaxDepth = 0; // deepest scope level drawn per thread in the timing view; 0 draws all
		struct MergedTask
		{
			u32 Timer;
			double Time;
			u32 Count;
		};
		xr_vector<MergedTask> MergedTasks; // scratch for the merged lane of a thread group
		bool FramesDragging = false;
		u32 FramesCurrent = u32(-1);
		xr_vector<double> CpuBusy; // CPU load lane, per bin of the visible range
		xr_vector<double> CpuPrimary;

		// Seconds panel: frame-time statistics per whole second of the capture.
		struct SecondStats
		{
			u32 Frames = 0;
			double Average = 0; // seconds per frame
			double Low1 = 0; // 99th percentile frame time ("1% low")
			double Low01 = 0; // 99.9th percentile frame time ("0.1% low")
			double Max = 0;
		};
		xr_vector<SecondStats> Seconds;
		SecondStats SecondsTotal;
		u32 SecondsFrameCount = 0;
		TimeRange SecondsRange = { 0, 0 };
		float SecondsScaleMs = 0;
		u32 LastFramesAnchor = None;

		void UpdateCache(const TraceData& Data);
		void DrawTrackFilter(const TraceData& Data);
		void DrawFrames(const TraceData& Data);
		void DrawSettings();
		void DrawSeconds(const TraceData& Data);
		void BuildSeconds(const TraceData& Data);
		void DrawTimeline(const TraceData& Data);
		void DrawTimers(const TraceData& Data);
		void DrawButterfly(const TraceData& Data);
		void DrawFlame(const TraceData& Data);
		void DrawLog(const TraceData& Data);
		void DrawScopeTooltip(const TraceData& Data, u32 TrackId, u32 ScopeIndex);
		void DrawStatsTable(const char* Id, const TraceData& Data, xr_vector<TimerStats>& Rows, const char* Filter, bool Selectable);
	};
}
