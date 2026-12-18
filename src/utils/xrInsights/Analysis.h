#pragma once

#include "TraceData.h"

namespace Insights
{
	struct TimeRange
	{
		double Begin = 0;
		double End = 0;

		bool Contains(double Time) const
		{
			return Time >= Begin && Time < End;
		}
	};

	struct TimerStats
	{
		u32 Timer = None;
		u64 Count = 0;
		double Inclusive = 0;
		double Exclusive = 0;
		double Min = 0;
		double Max = 0;
	};

	// Scopes are counted when they begin inside Range. Track None means every track.
	void CollectTimerStats(const TraceData& Data, const TimeRange& Range, u32 TrackFilter, xr_vector<TimerStats>& Out);
	// Who calls Timer (Callers) and what Timer calls (Callees), with the time spent in Timer or in the callee.
	void CollectButterfly(const TraceData& Data, const TimeRange& Range, u32 TrackFilter, u32 Timer, xr_vector<TimerStats>& Callers, xr_vector<TimerStats>& Callees);

	// Call-path tree. Every node's Value includes its children. Labels below the trace's timer count are
	// timer ids; the rest index ExtraLabels.
	class FlameTree
	{
	public:
		struct Node
		{
			u32 Label;
			u32 Parent;
			u32 FirstChild;
			u32 NextSibling;
			double Value;
			u64 Count;
		};

		const TraceData* Data = nullptr;
		xr_vector<Node> Nodes;
		xr_vector<xr_string> ExtraLabels;
		xr_hash_map<xr_string, u32> ExtraIndex;

		void Reset(const TraceData& Source);
		u32 ExtraLabel(const char* Text);
		const char* Label(u32 Id) const;
		// Path is root-first. Adds Value to every node on the path and counts one hit on the last.
		void AddPath(const u32* Path, u32 Length, double Value);
		u32 MaxDepth() const;
	};

	// CPU time per call path; each thread is a root child.
	void BuildCpuFlame(const TraceData& Data, const TimeRange& Range, u32 TrackFilter, FlameTree& Out);
	// Root-first timer path of a scope, appended to Path.
	void ScopePath(const TraceData& Data, u32 TrackId, u32 ScopeIndex, xr_vector<u32>& Path);

	enum class EFlameUnit
	{
		Time,
		Bytes
	};

	// Per-panel state of a flame graph: focused node, horizontal zoom inside it and the search text.
	struct FlameState
	{
		u32 Focus = 0;
		double ZoomBegin = 0.0; // fraction of the focused node shown at the left edge
		double ZoomEnd = 1.0;	// fraction shown at the right edge
		char Search[128] = {};

		void Reset()
		{
			Focus = 0;
			ZoomBegin = 0.0;
			ZoomEnd = 1.0;
		}
	};

	// Icicle view: the focused node spans the whole width, its callees are drawn below it.
	// Click: focus a node. Right-click: back to the parent. Wheel: zoom. Drag with right/middle button: pan.
	void DrawFlameGraph(const char* Id, const FlameTree& Tree, FlameState& State, EFlameUnit Unit);
}
