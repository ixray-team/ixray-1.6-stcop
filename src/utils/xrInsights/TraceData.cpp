#include "xrCore.h"
#include "TraceData.h"

#include <algorithm>
#include <cmath>
#include <cstdio>
#include <limits>

namespace Insights
{
	namespace
	{
		constexpr double Open = std::numeric_limits<double>::infinity();
		// Threads deliver their blocks independently; memory events are matched only once every thread
		// has had this long to deliver what happened before them.
		constexpr double LiveMemoryLag = 0.5;

		class EventReader
		{
			const u8* Cursor;
			const u8* End;

		public:
			EventReader(const u8* Data, u32 Size) : Cursor(Data), End(Data + Size)
			{
			}

			bool Done() const
			{
				return Cursor >= End;
			}

			template <typename T>
			bool Get(T& Value)
			{
				if (size_t(End - Cursor) < sizeof(T))
				{
					Cursor = End;
					return false;
				}
				memcpy(&Value, Cursor, sizeof(T));
				Cursor += sizeof(T);
				return true;
			}

			bool GetText(xr_string& Text)
			{
				u16 Length = 0;
				if (!Get(Length) || size_t(End - Cursor) < Length)
				{
					Cursor = End;
					return false;
				}
				Text.assign(reinterpret_cast<const char*>(Cursor), Length);
				Cursor += Length;
				return true;
			}
		};

		struct MemoryEvent
		{
			double Time;
			u64 Address;
			u64 Size;
			u32 Tag;
			u32 Track;
			u32 Scope;
			u32 Timer;
			u32 Stack;
			bool IsAlloc;
		};

		struct SpanRecord
		{
			double Begin;
			double End;
			u32 Timer;
		};
	}

	class TraceBuilder
	{
	public:
		TraceData& Data;
		double TickToSeconds = 0;
		u64 StartTicks = 0;
		double LastTime = 0;

		xr_hash_map<u64, xr_string> KeyText;
		xr_hash_map<u64, u32> KeyTimer;
		xr_hash_map<u64, u32> KeyTag;
		xr_hash_map<xr_string, u32> TimerIds;
		xr_hash_map<xr_string, u32> TagIds;
		xr_hash_map<u64, u32> StackIds;

		xr_vector<u32> SlotTrack;
		xr_vector<xr_vector<u32>> Stacks;		// per track
		xr_vector<xr_vector<SpanRecord>> Spans; // per script track
		xr_vector<u8> SpansDirty;				// per script track

		// Memory matching
		xr_vector<MemoryEvent> PendingMemory;
		xr_hash_map<u64, u32> LiveBlocks;
		xr_vector<double> TagLive;
		double TotalLive = 0;
		double BucketPeak = 0;

		explicit TraceBuilder(TraceData& Target) : Data(Target)
		{
		}

		double Time(u64 Ticks)
		{
			const double Seconds = double(s64(Ticks - StartTicks)) * TickToSeconds;
			LastTime = std::max(LastTime, Seconds);
			return Seconds;
		}

		u32 TimerId(const xr_string& Name)
		{
			auto It = TimerIds.find(Name);
			if (It != TimerIds.end())
			{
				return It->second;
			}

			const u32 Id = u32(Data.Timers.size());
			Data.Timers.push_back(Name);
			TimerIds.emplace(Name, Id);
			return Id;
		}

		u32 TimerForKey(u64 Key)
		{
			if (Key == 0)
			{
				return None;
			}

			auto It = KeyTimer.find(Key);
			if (It != KeyTimer.end())
			{
				return It->second;
			}

			auto Text = KeyText.find(Key);
			const u32 Id = TimerId(Text != KeyText.end() ? Text->second : xr_string("<unknown>"));
			KeyTimer.emplace(Key, Id);
			return Id;
		}

		u32 TagForKey(u64 Key)
		{
			if (Key == 0)
			{
				return 0;
			}

			auto It = KeyTag.find(Key);
			if (It != KeyTag.end())
			{
				return It->second;
			}

			auto Text = KeyText.find(Key);
			const xr_string Name = Text != KeyText.end() ? Text->second : xr_string("<unknown>");
			auto Known = TagIds.find(Name);
			u32 Id = 0;
			if (Known != TagIds.end())
			{
				Id = Known->second;
			}
			else
			{
				Id = u32(Data.Tags.size());
				Data.Tags.push_back({ Name });
				TagIds.emplace(Name, Id);
			}
			KeyTag.emplace(Key, Id);
			return Id;
		}

		u32 AddTrack(const xr_string& Name, u64 OsThreadId, bool Script)
		{
			Track Item;
			Item.Name = Name;
			Item.OsThreadId = OsThreadId;
			Item.Script = Script;
			Data.Tracks.push_back(std::move(Item));
			Stacks.emplace_back();
			Spans.emplace_back();
			SpansDirty.push_back(0);
			return u32(Data.Tracks.size() - 1);
		}

		u32 TrackForSlot(u32 Slot)
		{
			if (Slot >= SlotTrack.size())
			{
				SlotTrack.resize(Slot + 1, None);
			}

			if (SlotTrack[Slot] == None)
			{
				string64 Name;
				xr_sprintf(Name, "Thread slot %u", Slot);
				SlotTrack[Slot] = AddTrack(Name, 0, false);
			}
			return SlotTrack[Slot];
		}

		u32 ScriptTrack(u32 Owner)
		{
			if (Data.Tracks[Owner].Partner == None)
			{
				const u32 Id = AddTrack(Data.Tracks[Owner].Name + " (Lua)", Data.Tracks[Owner].OsThreadId, true);
				Data.Tracks[Id].Partner = Owner;
				Data.Tracks[Owner].Partner = Id;
			}
			return Data.Tracks[Owner].Partner;
		}

		void CloseScope(u32 TrackId, double End)
		{
			xr_vector<u32>& Stack = Stacks[TrackId];
			xr_vector<Scope>& Scopes = Data.Tracks[TrackId].Scopes;
			Scope& Item = Scopes[Stack.back()];
			Stack.pop_back();

			Item.End = std::max(End, Item.Begin);
			const double Duration = Item.End - Item.Begin;
			// Exclusive holds the children's time until the scope closes.
			Item.Exclusive = std::max(0.0, Duration - Item.Exclusive);
			if (Item.Parent != None)
			{
				Scopes[Item.Parent].Exclusive += Duration;
			}
		}

		void ThreadInfo(u32 Slot, u64 OsThreadId, const xr_string& Name)
		{
			if (Slot >= SlotTrack.size())
			{
				SlotTrack.resize(Slot + 1, None);
			}

			u32 TrackId = SlotTrack[Slot];
			if (TrackId != None && Data.Tracks[TrackId].OsThreadId != OsThreadId && Data.Tracks[TrackId].OsThreadId != 0)
			{
				// The slot was reused by another thread.
				while (!Stacks[TrackId].empty())
				{
					CloseScope(TrackId, LastTime);
				}
				TrackId = None;
			}

			// A thread that already has a track from an earlier slot keeps it.
			if (TrackId == None && OsThreadId != 0)
			{
				for (u32 Index = 0; Index < Data.Tracks.size(); Index++)
				{
					if (!Data.Tracks[Index].Script && Data.Tracks[Index].OsThreadId == OsThreadId)
					{
						TrackId = Index;
						break;
					}
				}
			}

			if (TrackId == None)
			{
				string64 Fallback;
				xr_sprintf(Fallback, "Thread %llu", (unsigned long long)OsThreadId);
				SlotTrack[Slot] = AddTrack(Name.empty() ? xr_string(Fallback) : Name, OsThreadId, false);
				return;
			}

			SlotTrack[Slot] = TrackId;
			Track& Item = Data.Tracks[TrackId];
			Item.OsThreadId = OsThreadId;
			if (!Name.empty())
			{
				Item.Name = Name;
				if (Item.Partner != None)
				{
					Data.Tracks[Item.Partner].Name = Name + " (Lua)";
				}
			}
		}

		void BeginScope(u32 TrackId, double Begin, u32 Timer)
		{
			xr_vector<u32>& Stack = Stacks[TrackId];
			Track& Item = Data.Tracks[TrackId];
			const u32 Depth = u32(Stack.size());
			const u32 Index = u32(Item.Scopes.size());
			Item.Scopes.push_back({ Begin, Open, 0.0, Timer, Stack.empty() ? None : Stack.back(), Depth, None });
			Stack.push_back(Index);

			// Scopes begin in order on one thread, so every level stays sorted by begin and by end.
			if (Depth >= Item.Levels.size())
			{
				Item.Levels.resize(Depth + 1);
			}
			Item.Levels[Depth].push_back(Index);
		}

		void ParseChunk(u32 Slot, const u8* Bytes, u32 Size)
		{
			EventReader Reader(Bytes, Size);
			xr_string Text;
			while (!Reader.Done())
			{
				u8 Type = 0;
				if (!Reader.Get(Type))
				{
					return;
				}

				Data.EventCount++;
				switch (Trace::EventType(Type))
				{
				case Trace::EventType::ThreadInfo:
				{
					u64 OsThreadId = 0;
					if (!Reader.Get(OsThreadId) || !Reader.GetText(Text))
					{
						return;
					}
					ThreadInfo(Slot, OsThreadId, Text);
					break;
				}
				case Trace::EventType::NameDef:
				{
					u64 Key = 0;
					if (!Reader.Get(Key) || !Reader.GetText(Text))
					{
						return;
					}
					auto It = KeyText.find(Key);
					if (It == KeyText.end() || It->second != Text)
					{
						KeyText[Key] = Text;
						KeyTimer.erase(Key);
						KeyTag.erase(Key);
					}
					break;
				}
				case Trace::EventType::ScopeBegin:
				{
					u64 Ticks = 0;
					u64 Key = 0;
					if (!Reader.Get(Ticks) || !Reader.Get(Key))
					{
						return;
					}
					const u32 Timer = TimerForKey(Key);
					BeginScope(TrackForSlot(Slot), Time(Ticks), Timer != None ? Timer : TimerId("<unnamed>"));
					break;
				}
				case Trace::EventType::ScopeEnd:
				{
					u64 Ticks = 0;
					if (!Reader.Get(Ticks))
					{
						return;
					}
					const u32 TrackId = TrackForSlot(Slot);
					if (!Stacks[TrackId].empty())
					{
						CloseScope(TrackId, Time(Ticks));
					}
					break;
				}
				case Trace::EventType::ScopeText:
				{
					if (!Reader.GetText(Text))
					{
						return;
					}
					const u32 TrackId = TrackForSlot(Slot);
					if (!Stacks[TrackId].empty())
					{
						Data.Tracks[TrackId].Scopes[Stacks[TrackId].back()].Text = u32(Data.Texts.size());
						Data.Texts.push_back(Text);
					}
					break;
				}
				case Trace::EventType::Span:
				{
					u64 BeginTicks = 0;
					u64 EndTicks = 0;
					u64 Key = 0;
					if (!Reader.Get(BeginTicks) || !Reader.Get(EndTicks) || !Reader.Get(Key))
					{
						return;
					}
					const u32 TrackId = ScriptTrack(TrackForSlot(Slot));
					const u32 Timer = TimerForKey(Key);
					Spans[TrackId].push_back({ Time(BeginTicks), Time(EndTicks), Timer != None ? Timer : TimerId("<unnamed>") });
					SpansDirty[TrackId] = 1;
					break;
				}
				case Trace::EventType::Frame:
				{
					u64 Ticks = 0;
					if (!Reader.Get(Ticks))
					{
						return;
					}
					Data.Frames.push_back(Time(Ticks));
					break;
				}
				case Trace::EventType::Message:
				{
					u64 Ticks = 0;
					if (!Reader.Get(Ticks) || !Reader.GetText(Text))
					{
						return;
					}
					Data.Messages.push_back({ Time(Ticks), TrackForSlot(Slot), Text });
					break;
				}
				case Trace::EventType::Alloc:
				case Trace::EventType::AllocStack:
				{
					u64 Ticks = 0;
					u64 Address = 0;
					u64 Bytes = 0;
					u64 TagKey = 0;
					u64 ScopeKey = 0;
					u64 StackKey = 0;
					if (!Reader.Get(Ticks) || !Reader.Get(Address) || !Reader.Get(Bytes) || !Reader.Get(TagKey) || !Reader.Get(ScopeKey) ||
						(Trace::EventType(Type) == Trace::EventType::AllocStack && !Reader.Get(StackKey)))
					{
						return;
					}
					const u32 TrackId = TrackForSlot(Slot);
					const u32 ScopeIndex = Stacks[TrackId].empty() ? None : Stacks[TrackId].back();
					auto Stack = StackKey != 0 ? StackIds.find(StackKey) : StackIds.end();
					PendingMemory.push_back({ Time(Ticks), Address, Bytes, TagForKey(TagKey), TrackId, ScopeIndex, TimerForKey(ScopeKey),
						Stack != StackIds.end() ? Stack->second : None, true });
					break;
				}
				case Trace::EventType::Sample:
				{
					u64 Ticks = 0;
					u64 OsThreadId = 0;
					u64 StackKey = 0;
					u32 PeriodUs = 0;
					if (!Reader.Get(Ticks) || !Reader.Get(OsThreadId) || !Reader.Get(StackKey) || !Reader.Get(PeriodUs))
					{
						return;
					}
					auto Stack = StackIds.find(StackKey);
					if (Stack != StackIds.end())
					{
						Data.Samples.push_back({ Time(Ticks), OsThreadId, Stack->second, float(PeriodUs) * 1e-6f });
					}
					break;
				}
				case Trace::EventType::StackDef:
				{
					u64 Key = 0;
					u8 Count = 0;
					if (!Reader.Get(Key) || !Reader.Get(Count))
					{
						return;
					}

					const bool Known = StackIds.find(Key) != StackIds.end();
					const u32 First = u32(Data.StackFrames.size());
					for (u8 Frame = 0; Frame < Count; Frame++)
					{
						u64 Address = 0;
						if (!Reader.Get(Address))
						{
							Data.StackFrames.resize(First);
							return;
						}
						Data.StackFrames.push_back(Address);
					}

					// Every thread defines the stacks it uses; one copy is kept.
					if (Known)
					{
						Data.StackFrames.resize(First);
					}
					else
					{
						StackIds.emplace(Key, u32(Data.Stacks.size()));
						Data.Stacks.push_back({ First, Count });
					}
					break;
				}
				case Trace::EventType::ModuleInfo:
				{
					u64 Base = 0;
					u64 Size = 0;
					if (!Reader.Get(Base) || !Reader.Get(Size) || !Reader.GetText(Text))
					{
						return;
					}
					if (std::none_of(Data.Modules.begin(), Data.Modules.end(), [&](const ModuleInfo& Module) { return Module.Base == Base; }))
					{
						Data.Modules.push_back({ Base, Size, Text });
					}
					break;
				}
				case Trace::EventType::Free:
				{
					u64 Ticks = 0;
					u64 Address = 0;
					if (!Reader.Get(Ticks) || !Reader.Get(Address))
					{
						return;
					}
					PendingMemory.push_back({ Time(Ticks), Address, 0, 0, TrackForSlot(Slot), None, None, None, false });
					break;
				}
				default:
					// Unknown event: the rest of the chunk cannot be decoded.
					return;
				}
			}
		}

		// Script spans arrive when they end, so a script track is rebuilt from its sorted spans.
		void RebuildScriptTrack(u32 TrackId)
		{
			xr_vector<SpanRecord>& Records = Spans[TrackId];
			std::sort(Records.begin(), Records.end(), [](const SpanRecord& Left, const SpanRecord& Right)
			{
				return Left.Begin != Right.Begin ? Left.Begin < Right.Begin : Left.End > Right.End;
			});

			Track& Item = Data.Tracks[TrackId];
			Item.Scopes.clear();
			Item.Levels.clear();
			xr_vector<u32> OpenSpans;
			for (const SpanRecord& Record : Records)
			{
				while (!OpenSpans.empty() && Item.Scopes[OpenSpans.back()].End <= Record.Begin)
				{
					OpenSpans.pop_back();
				}

				const u32 Depth = u32(OpenSpans.size());
				const u32 Index = u32(Item.Scopes.size());
				Item.Scopes.push_back({ Record.Begin, Record.End, Record.End - Record.Begin, Record.Timer, OpenSpans.empty() ? None : OpenSpans.back(), Depth, None });
				OpenSpans.push_back(Index);
				if (Depth >= Item.Levels.size())
				{
					Item.Levels.resize(Depth + 1);
				}
				Item.Levels[Depth].push_back(Index);
			}

			for (const Scope& Entry : Item.Scopes)
			{
				if (Entry.Parent != None)
				{
					Item.Scopes[Entry.Parent].Exclusive = std::max(0.0, Item.Scopes[Entry.Parent].Exclusive - (Entry.End - Entry.Begin));
				}
			}
			SpansDirty[TrackId] = 0;
		}

		void RebuildScripts()
		{
			for (u32 TrackId = 0; TrackId < Data.Tracks.size(); TrackId++)
			{
				if (SpansDirty[TrackId] != 0)
				{
					RebuildScriptTrack(TrackId);
				}
			}
		}

		void RebuildDisplayOrder()
		{
			Data.DisplayOrder.clear();
			// Order: threads busy in (almost) every frame, then threads that work without a frame rhythm,
			// then idle ones. Within a class pool workers go last; otherwise the recording order is kept.
			auto IsWorker = [](const xr_string& Name)
			{
				xr_string Lower = Name;
				for (char& Char : Lower)
				{
					Char = char(tolower((unsigned char)Char));
				}
				return Lower.find("worker") != xr_string::npos;
			};
			auto Rank = [&](const Track& Item) -> u32
			{
				// The primary thread (frames, input, render submission) always leads.
				if (Item.Name == "Primary Thread")
				{
					return 0;
				}
				const u32 Worker = IsWorker(Item.Name) ? 1 : 0;
				if (Item.Levels.empty() || Item.Levels[0].empty())
				{
					return 5 + Worker; // idle: nothing recorded
				}

				// Share of frames in which a top-level scope of the thread starts (both lists are ascending).
				// Starts, not overlap: a long loop on its own clock (sound) covers every frame without following it.
				const xr_vector<u32>& Roots = Item.Levels[0];
				const u32 Frames = u32(Data.Frames.size());
				u32 Busy = 0;
				size_t Root = 0;
				for (u32 Frame = 0; Frame < Frames && Root < Roots.size(); Frame++)
				{
					const double Begin = Data.Frames[Frame];
					while (Root < Roots.size() && Item.Scopes[Roots[Root]].Begin < Begin)
					{
						Root++;
					}
					if (Root < Roots.size() && Item.Scopes[Roots[Root]].Begin < Data.FrameEnd(Frame))
					{
						Busy++;
					}
				}
				const bool Stable = Frames > 0 && Busy >= u32(double(Frames) * 0.9);
				return (Stable ? 1 : 3) + Worker;
			};

			xr_vector<std::pair<u32, u32>> Threads; // rank, track
			for (u32 TrackId = 0; TrackId < Data.Tracks.size(); TrackId++)
			{
				const Track& Item = Data.Tracks[TrackId];
				if (!Item.Script)
				{
					Threads.emplace_back(Rank(Item), TrackId);
				}
			}
			std::stable_sort(Threads.begin(), Threads.end(), [](const auto& Left, const auto& Right) { return Left.first < Right.first; });
			for (const auto& [ThreadRank, TrackId] : Threads)
			{
				Data.DisplayOrder.push_back(TrackId);
				if (Data.Tracks[TrackId].Partner != None)
				{
					Data.DisplayOrder.push_back(Data.Tracks[TrackId].Partner);
				}
			}
		}

		// Records the live state for every bucket before Until.
		void FillBuckets(u32 Until)
		{
			MemorySeries& Series = Data.Memory;
			while (Series.PerTag.size() < Data.Tags.size())
			{
				Series.PerTag.emplace_back(Series.Total.size(), 0.0f);
			}

			while (Series.Total.size() < Until)
			{
				Series.Total.push_back(float(TotalLive));
				Series.TotalPeak.push_back(float(std::max(BucketPeak, TotalLive)));
				for (u32 Tag = 0; Tag < Series.PerTag.size(); Tag++)
				{
					Series.PerTag[Tag].push_back(float(Tag < TagLive.size() ? TagLive[Tag] : 0.0));
				}
				BucketPeak = TotalLive;
			}
		}

		void Release(Allocation& Block, double When)
		{
			Block.FreeTime = When;
			TotalLive -= double(Block.Size);
			TagLive[Block.Tag] -= double(Block.Size);
		}

		// Matches the pending memory events that happened before Watermark, in time order.
		void ProcessMemory(double Watermark)
		{
			if (PendingMemory.empty())
			{
				return;
			}

			std::stable_sort(PendingMemory.begin(), PendingMemory.end(), [](const MemoryEvent& Left, const MemoryEvent& Right)
			{
				return Left.Time < Right.Time;
			});

			Data.ThreadStats.resize(Data.Tracks.size());
			TagLive.resize(Data.Tags.size(), 0.0);

			size_t Processed = 0;
			for (; Processed < PendingMemory.size() && PendingMemory[Processed].Time <= Watermark; Processed++)
			{
				const MemoryEvent& Event = PendingMemory[Processed];
				FillBuckets(u32(std::max(Event.Time, 0.0) / MemorySeries::BucketDuration));
				if (Event.IsAlloc)
				{
					auto Existing = LiveBlocks.find(Event.Address);
					if (Existing != LiveBlocks.end())
					{
						// The free of the previous block at this address was not recorded.
						Release(Data.Allocations[Existing->second], Event.Time);
						LiveBlocks.erase(Existing);
					}

					LiveBlocks.emplace(Event.Address, u32(Data.Allocations.size()));
					Data.Allocations.push_back({ Event.Address, Event.Size, Event.Time, Open, Event.Tag, Event.Track, Event.Scope, Event.Timer, Event.Stack });

					TotalLive += double(Event.Size);
					TagLive[Event.Tag] += double(Event.Size);
					BucketPeak = std::max(BucketPeak, TotalLive);

					TagInfo& Tag = Data.Tags[Event.Tag];
					Tag.AllocCount++;
					Tag.AllocBytes += Event.Size;
					Tag.PeakBytes = std::max(Tag.PeakBytes, TagLive[Event.Tag]);

					ThreadMemory& Thread = Data.ThreadStats[Event.Track];
					Thread.AllocCount++;
					Thread.AllocBytes += Event.Size;
				}
				else
				{
					auto Existing = LiveBlocks.find(Event.Address);
					if (Existing == LiveBlocks.end())
					{
						Data.UntrackedFrees++;
						continue;
					}

					Allocation& Block = Data.Allocations[Existing->second];
					Release(Block, Event.Time);
					LiveBlocks.erase(Existing);

					ThreadMemory& Thread = Data.ThreadStats[Event.Track];
					Thread.FreeCount++;
					Thread.FreedBytes += Block.Size;
				}
			}

			PendingMemory.erase(PendingMemory.begin(), PendingMemory.begin() + Processed);
			for (u32 Tag = 0; Tag < Data.Tags.size(); Tag++)
			{
				Data.Tags[Tag].FinalBytes = TagLive[Tag];
			}
		}

		void Publish(double MemoryWatermark)
		{
			Data.Duration = LastTime;
			RebuildScripts();
			RebuildDisplayOrder();
			Data.ThreadStats.resize(Data.Tracks.size());
			ProcessMemory(MemoryWatermark);
			const double Covered = std::clamp(MemoryWatermark, 0.0, LastTime);
			FillBuckets(u32(Covered / MemorySeries::BucketDuration) + 1);
			Data.Revision++;
		}
	};

	TraceData::TraceData() = default;
	TraceData::~TraceData() = default;

	void TraceData::Begin(const Trace::Header& Source, bool IsLive)
	{
		Header = Source;
		Header.AppName[Trace::AppNameLength - 1] = '\0';
		Live = IsLive;
		Tags.push_back({ "Untagged" });
		Builder = std::make_unique<TraceBuilder>(*this);
		Builder->StartTicks = Header.StartTicks;
		Builder->TickToSeconds = Header.TickFrequency != 0 ? 1.0 / double(Header.TickFrequency) : 0.0;
		Builder->FillBuckets(1);
	}

	void TraceData::Feed(u32 Slot, const u8* Data, u32 Size)
	{
		if (Builder)
		{
			Builder->ParseChunk(Slot, Data, Size);
		}
	}

	void TraceData::Refresh()
	{
		if (Builder)
		{
			Builder->Publish(Builder->LastTime - LiveMemoryLag);
		}
	}

	void TraceData::Finish()
	{
		if (!Builder)
		{
			return;
		}

		Duration = Builder->LastTime;
		for (u32 TrackId = 0; TrackId < Tracks.size(); TrackId++)
		{
			while (!Builder->Stacks[TrackId].empty())
			{
				Builder->CloseScope(TrackId, Duration);
			}
		}

		Builder->Publish(Open);
		Live = false;
		Builder.reset();
	}

	bool TraceData::Load(const char* FileName, xr_atomic_float& Progress, xr_string& Error)
	{
		Path = FileName;
		FILE* File = std::fopen(FileName, "rb");
		if (File == nullptr)
		{
			Error = "Cannot open the file.";
			return false;
		}

		std::fseek(File, 0, SEEK_END);
		FileSize = u64(std::ftell(File));
		std::fseek(File, 0, SEEK_SET);

		Trace::Header Source = {};
		if (std::fread(&Source, sizeof(Source), 1, File) != 1 || memcmp(Source.FileMagic, Trace::Magic, sizeof(Trace::Magic)) != 0)
		{
			std::fclose(File);
			Error = "Not an .ixtrace capture.";
			return false;
		}

		if (Source.FileVersion == 0 || Source.FileVersion > Trace::Version)
		{
			std::fclose(File);
			Error = "Unsupported capture version.";
			return false;
		}

		Begin(Source, false);
		xr_vector<u8> Buffer;
		u64 Offset = sizeof(Source);
		Trace::ChunkHeader Chunk = {};
		while (std::fread(&Chunk, sizeof(Chunk), 1, File) == 1)
		{
			Buffer.resize(Chunk.Size);
			if (Chunk.Size != 0 && std::fread(Buffer.data(), 1, Chunk.Size, File) != Chunk.Size)
			{
				// A capture cut short (crash, kill) keeps every complete chunk.
				break;
			}

			Feed(Chunk.ThreadSlot, Buffer.data(), Chunk.Size);
			Offset += sizeof(Chunk) + Chunk.Size;
			Progress.store(FileSize != 0 ? 0.9f * float(double(Offset) / double(FileSize)) : 0.0f, std::memory_order_relaxed);
		}
		std::fclose(File);

		Finish();
		Progress.store(1.0f, std::memory_order_relaxed);
		return true;
	}

	u32 TraceData::FindFrame(double Time) const
	{
		auto It = std::upper_bound(Frames.begin(), Frames.end(), Time);
		if (It == Frames.begin())
		{
			return None;
		}
		return u32(It - Frames.begin() - 1);
	}

	double TraceData::FrameEnd(u32 Frame) const
	{
		return Frame + 1 < Frames.size() ? Frames[Frame + 1] : Duration;
	}

	u32 TraceData::MemoryBucket(double Time) const
	{
		if (Memory.Total.empty() || Time <= 0)
		{
			return 0;
		}
		return std::min(u32(Time / MemorySeries::BucketDuration), u32(Memory.Total.size() - 1));
	}

	u32 TraceData::FindModule(u64 Address) const
	{
		for (u32 Index = 0; Index < Modules.size(); Index++)
		{
			if (Address >= Modules[Index].Base && Address < Modules[Index].Base + Modules[Index].Size)
			{
				return Index;
			}
		}
		return None;
	}

	double TraceData::ScopeEnd(const Scope& Item) const
	{
		return std::min(Item.End, std::max(Duration, Item.Begin));
	}

	xr_string FormatTime(double Seconds)
	{
		string64 Text;
		const double Abs = std::fabs(Seconds);
		if (Abs >= 1.0)
		{
			xr_sprintf(Text, "%.3f s", Seconds);
		}
		else if (Abs >= 1e-3)
		{
			xr_sprintf(Text, "%.3f ms", Seconds * 1e3);
		}
		else if (Abs >= 1e-6)
		{
			xr_sprintf(Text, "%.2f us", Seconds * 1e6);
		}
		else
		{
			xr_sprintf(Text, "%.0f ns", Seconds * 1e9);
		}
		return Text;
	}

	xr_string FormatBytes(double Bytes)
	{
		string64 Text;
		const double Abs = std::fabs(Bytes);
		if (Abs >= 1024.0 * 1024.0 * 1024.0)
		{
			xr_sprintf(Text, "%.2f GiB", Bytes / (1024.0 * 1024.0 * 1024.0));
		}
		else if (Abs >= 1024.0 * 1024.0)
		{
			xr_sprintf(Text, "%.2f MiB", Bytes / (1024.0 * 1024.0));
		}
		else if (Abs >= 1024.0)
		{
			xr_sprintf(Text, "%.2f KiB", Bytes / 1024.0);
		}
		else
		{
			xr_sprintf(Text, "%.0f B", Bytes);
		}
		return Text;
	}

	u32 NameColor(const char* Name, float Alpha)
	{
		// Contended lock waits stand out in red.
		if (strcmp(Name, "Lock wait") == 0)
		{
			return (u32(Alpha * 255.0f) << 24) | (50u << 16) | (50u << 8) | 215u; // ABGR, as ImGui packs colours
		}
		u32 Hash = 2166136261u;
		for (const char* Cursor = Name; *Cursor != '\0'; Cursor++)
		{
			Hash = (Hash ^ u8(*Cursor)) * 16777619u;
		}

		// Muted, readable hues: fixed saturation and value, hue from the name.
		const float Hue = float(Hash % 360u) / 360.0f;
		const float Saturation = 0.45f + float((Hash >> 9) % 20u) / 100.0f;
		const float Value = 0.62f + float((Hash >> 17) % 18u) / 100.0f;
		const float Sector = Hue * 6.0f;
		const int Index = int(Sector) % 6;
		const float Fraction = Sector - std::floor(Sector);
		const float P = Value * (1.0f - Saturation);
		const float Q = Value * (1.0f - Saturation * Fraction);
		const float T = Value * (1.0f - Saturation * (1.0f - Fraction));
		float R = Value;
		float G = T;
		float B = P;
		switch (Index)
		{
		case 1: R = Q; G = Value; B = P; break;
		case 2: R = P; G = Value; B = T; break;
		case 3: R = P; G = Q; B = Value; break;
		case 4: R = T; G = P; B = Value; break;
		case 5: R = Value; G = P; B = Q; break;
		default: break;
		}

		auto Channel = [](float Value) { return u32(std::clamp(Value, 0.0f, 1.0f) * 255.0f + 0.5f); };
		return (Channel(Alpha) << 24) | (Channel(B) << 16) | (Channel(G) << 8) | Channel(R);
	}
}
