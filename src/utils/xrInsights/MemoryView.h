#pragma once

#include "Analysis.h"
#include "Symbolizer.h"
#include "UiSettings.h"

namespace Insights
{
	// Memory Insights: Memory Graph, Tags, Threads and Queries panels, plus the Allocations window
	// that lists a query's result as a table or as a flame graph of allocated bytes per call path.
	class MemoryView
	{
	public:
		// Options saved between runs.
		void ListSettings(UiSettings& Settings)
		{
			Settings.Add("MemoryHideAllocatorFrames", &HideAllocatorFrames);
			Settings.Add("MemoryFlameInverted", &FlameInverted);
		}
		static constexpr const char* GraphWindow = "Memory Graph##Memory";
		static constexpr const char* TagsWindow = "Tags##Memory";
		static constexpr const char* ThreadsWindow = "Threads##Memory";
		static constexpr const char* FunctionsWindow = "Functions##Memory";
		static constexpr const char* QueriesWindow = "Queries##Memory";
		static constexpr const char* AllocationsWindow = "Allocations##Memory";

		enum class EQuery : int
		{
			LiveAtA,
			GrowthAToB,
			ShortLivedAToB,
			AllocatedAToB,
			FreedAToB,
			LiveAtEnd,
			Count
		};

		enum class EGroup : int
		{
			None,
			Tag,
			Thread,
			Scope,
			Function,
			Module,
			Count
		};

		void Reset(const TraceData& Data);
		void Draw(const TraceData& Data);
		void BuildLayout(u32 DockId);

	private:
		struct GroupRow
		{
			u32 Key;
			u64 Count;
			u64 Bytes;
		};

		double ViewStart = 0;
		double ViewDuration = 1;
		double MarkerA = 0;
		double MarkerB = 0;
		xr_vector<u8> PlotTags;
		bool Follow = true;

		EQuery Query = EQuery::GrowthAToB;
		EGroup Group = EGroup::Scope;
		bool ShowAllocations = false;
		bool ResultValid = false;
		EQuery ResultQuery = EQuery::LiveAtA;
		double ResultA = 0;
		double ResultB = 0;
		xr_vector<u32> Result;
		u64 ResultBytes = 0;
		xr_vector<GroupRow> Groups;
		bool GroupsValid = false;
		// Symbol names arrive in the background; what was built from them is rebuilt at most twice a second.
		bool SymbolsDirty = false;
		double SymbolsRebuildTime = 0;
		bool FunctionsSymbolsStale = false;
		FlameTree Flame;
		FlameState FlameView;
		char Filter[128] = {};

		// Call stacks
		Symbolizer Symbols;
		bool HideAllocatorFrames = true;
		bool FlameByStacks = true;
		bool FlameInverted = false;
		u32 SelectedAllocation = None;
		// Per recorded stack: the call path (outermost first, allocator frames dropped when hidden), resolved lazily.
		xr_vector<xr_vector<u64>> StackPaths;
		xr_vector<u8> StackPathReady;
		xr_vector<xr_string> InternedNames;
		xr_hash_map<xr_string, u32> InternedIds;

		// Functions panel: memory per allocating function at A and B, rebuilt on demand.
		struct FunctionRow
		{
			u32 Name;
			u32 Module;
			double LiveA = 0;
			double LiveB = 0;
			double Allocated = 0;
			u64 Count = 0;
		};
		xr_vector<FunctionRow> Functions;
		bool FunctionsValid = false;
		double FunctionsA = -1;
		double FunctionsB = -1;
		u64 FunctionsRevision = 0;
		double FunctionsUnsampled = 0;
		char FunctionFilter[128] = {};

		void RunQuery(const TraceData& Data);
		void BuildFlame(const TraceData& Data);
		const xr_vector<u64>& StackPath(u32 Stack);
		// The function an allocation is attributed to: its innermost frame below the allocator, or None.
		u64 LeafFrame(const Allocation& Block);
		u32 Intern(const xr_string& Name);
		void DrawCallStack(const TraceData& Data, const Allocation& Block);
		void BuildGroups(const TraceData& Data);
		u32 ScopeTimer(const TraceData& Data, const Allocation& Block) const;
		const char* GroupName(const TraceData& Data, u32 Key) const;

		void DrawGraph(const TraceData& Data);
		void DrawTags(const TraceData& Data);
		void DrawThreads(const TraceData& Data);
		void DrawFunctions(const TraceData& Data);
		void BuildFunctions(const TraceData& Data);
		void DrawQueries(const TraceData& Data);
		void DrawAllocations(const TraceData& Data);
		void DrawAllocationList(const TraceData& Data);
		void DrawGroupList(const TraceData& Data);
	};
}
