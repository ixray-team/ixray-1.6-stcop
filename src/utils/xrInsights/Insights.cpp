#include "xrCore.h"
#include "Insights.h"
#include "IconsFontAwesome7.h"

#include <imgui.h>
#include <imgui_internal.h>
#include <algorithm>
#include <chrono>
#include <ctime>
#include <filesystem>
#include <iterator>

namespace Insights
{
	namespace
	{
		const SDL_DialogFileFilter TraceFilters[] = {
			{ "IX-Ray traces", "ixtrace" },
			{ "All files", "*" },
		};

		void OnDialogResult(void* User, const char* const* FileList, int Filter)
		{
			if (FileList != nullptr && FileList[0] != nullptr)
			{
				static_cast<InsightsApp*>(User)->RequestOpen(FileList[0]);
			}
		}

		void CopyFolder(char* Target, size_t TargetSize, const char* Source)
		{
			const size_t Length = std::min(strlen(Source), TargetSize - 1);
			memcpy(Target, Source, Length);
			Target[Length] = '\0';
		}

		xr_string FormatDate(s64 UnixTime)
		{
			char Text[64] = "-";
			const std::time_t Value = std::time_t(UnixTime);
			if (const std::tm* Local = std::localtime(&Value))
			{
				std::strftime(Text, sizeof(Text), "%Y-%m-%d %H:%M:%S", Local);
			}
			return Text;
		}
	}

	InsightsApp::InsightsApp(SDL_Window* MainWindow) : Window(MainWindow)
	{
		Timing.ListSettings(Options);
		Memory.ListSettings(Options);
		Options.Add("RecordCpu", &RecordCpu);
		Options.Add("RecordMemory", &RecordMemory);
		Options.Add("RecordStacks", &RecordStacks);
		Options.Add("RecordSamples", &RecordSamples);
		Options.Register();

		// Default folder: the first of the usual capture locations that exists.
		std::error_code Error;
		const std::filesystem::path Current = std::filesystem::current_path(Error);
		for (const char* Candidate : { "appdata/logs/traces", "logs/traces", "traces" })
		{
			const std::filesystem::path Path = Current / Candidate;
			if (std::filesystem::is_directory(Path, Error))
			{
				CopyFolder(Folder, sizeof(Folder), Path.string().c_str());
				break;
			}
		}

		if (Folder[0] == '\0')
		{
			CopyFolder(Folder, sizeof(Folder), Current.string().c_str());
		}
		ScanFolder();
	}

	InsightsApp::~InsightsApp()
	{
		Live.Disconnect();
		if (Loader.joinable())
		{
			Loader.join();
		}
	}

	void InsightsApp::RequestOpen(const char* Path)
	{
		xrCriticalSectionGuard Guard(RequestLock);
		RequestedPath = Path;
	}

	void InsightsApp::StartLoad(const xr_string& Path)
	{
		if (Loading.load())
		{
			return;
		}

		if (Loader.joinable())
		{
			Loader.join();
		}

		LoadingPath = Path;
		LoadError.clear();
		Progress.store(0.0f);
		Loading.store(true);
		Loader = std::thread([this]()
		{
			xr_unique_ptr<TraceData> Result = xr_make_unique<TraceData>();
			xr_string Error;
			if (Result->Load(LoadingPath.c_str(), Progress, Error))
			{
				LoadedData = std::move(Result);
			}
			else
			{
				LoadError = Error;
			}
			Loading.store(false, std::memory_order_release);
		});
	}

	void InsightsApp::FinishLoad()
	{
		if (Loading.load(std::memory_order_acquire) || !Loader.joinable())
		{
			return;
		}

		Loader.join();
		if (LoadedData)
		{
			AdoptData(std::move(LoadedData));
		}
	}

	void InsightsApp::AdoptData(xr_unique_ptr<TraceData> NewData)
	{
		// The old capture may still be read by the timing analysis worker.
		Timing.WaitAnalysis();
		Data = std::move(NewData);
		Timing.Reset(*Data);
		Memory.Reset(*Data);
		SelectedTab = Data->HasCpu() ? ETab::Timing : ETab::Memory;
		ForceTab = true;

		string_path Title;
		xr_sprintf(Title, "IX-Ray Insights - %s", Data->Path.c_str());
		SDL_SetWindowTitle(Window, Title);
	}

	void InsightsApp::ConnectLive()
	{
		string256 Host = {};
		u32 Port = Trace::Net::DefaultPort;
		const char* Colon = strrchr(LiveAddress, ':');
		const size_t HostLength = std::min<size_t>(Colon != nullptr ? size_t(Colon - LiveAddress) : strlen(LiveAddress), sizeof(Host) - 1);
		memcpy(Host, LiveAddress, HostLength);
		if (Colon != nullptr)
		{
			Port = u32(atoi(Colon + 1));
		}
		if (Host[0] == '\0' || Port == 0 || Port > 65535)
		{
			LiveNotice = "Expected host:port, for example 127.0.0.1:1950.";
			return;
		}

		LiveNotice.clear();
		Live.Connect(Host, u16(Port));
	}

	void InsightsApp::PumpLive()
	{
		// The timing panels are being computed from the capture on a worker: keep the received data queued
		// until it finishes (well under a second) instead of changing the capture under it.
		if (Timing.IsAnalyzing())
		{
			return;
		}

		LiveMessages.clear();
		Live.Drain(LiveMessages);
		for (LiveClient::Message& Item : LiveMessages)
		{
			switch (Item.Type)
			{
			case Trace::Net::EMessage::Header:
			{
				Trace::Header Header = {};
				if (Item.Payload.size() < sizeof(Header))
				{
					break;
				}
				memcpy(&Header, Item.Payload.data(), sizeof(Header));
				if (memcmp(Header.FileMagic, Trace::Magic, sizeof(Trace::Magic)) != 0 || (Header.FileVersion == 0 || Header.FileVersion > Trace::Version))
				{
					LiveNotice = "The engine sends an unsupported capture version.";
					break;
				}

				xr_unique_ptr<TraceData> NewData = xr_make_unique<TraceData>();
				NewData->Path = "<live>";
				NewData->Begin(Header, true);
				NewData->Refresh();
				AdoptData(std::move(NewData));
				break;
			}
			case Trace::Net::EMessage::Chunk:
			{
				Trace::ChunkHeader Chunk = {};
				if (Data == nullptr || !Data->Live || Item.Payload.size() < sizeof(Chunk))
				{
					break;
				}
				memcpy(&Chunk, Item.Payload.data(), sizeof(Chunk));
				const u32 Size = std::min<u32>(Chunk.Size, u32(Item.Payload.size() - sizeof(Chunk)));
				Data->Feed(Chunk.ThreadSlot, Item.Payload.data() + sizeof(Chunk), Size);
				Data->FileSize += sizeof(Chunk) + Size;
				LiveDirty = true;
				break;
			}
			case Trace::Net::EMessage::End:
				if (Data != nullptr && Data->Live)
				{
					if (!Item.Payload.empty())
					{
						Data->Path.assign(reinterpret_cast<const char*>(Item.Payload.data()), Item.Payload.size());
					}
					Data->Finish();
					LiveDirty = false;

					string_path Title;
					xr_sprintf(Title, "IX-Ray Insights - %s", Data->Path.c_str());
					SDL_SetWindowTitle(Window, Title);
				}
				break;
			default:
				break;
			}
		}

		// Derived data (script tracks, memory matching) is rebuilt a few times a second, not per chunk.
		const u64 Now = SDL_GetTicks();
		if (LiveDirty && Data != nullptr && Data->Live && Now - LastRefresh >= 250)
		{
			Data->Refresh();
			LastRefresh = Now;
			LiveDirty = false;
		}
	}

	void InsightsApp::DrawLiveControls()
	{
		const LiveClient::EState State = Live.GetState();
		if (State == LiveClient::EState::Disconnected || State == LiveClient::EState::Failed)
		{
			ImGui::SetNextItemWidth(220.0f);
			const bool Submit = ImGui::InputText("##LiveAddress", LiveAddress, sizeof(LiveAddress), ImGuiInputTextFlags_EnterReturnsTrue);
			ImGui::SameLine();
			if (ImGui::Button(ICON_FA_PLUG " Connect") || Submit)
			{
				ConnectLive();
			}
			if (State == LiveClient::EState::Failed)
			{
				ImGui::SameLine();
				ImGui::TextColored(ImVec4(1.0f, 0.45f, 0.4f, 1.0f), "Connection failed or lost");
			}
		}
		else if (State == LiveClient::EState::Connecting)
		{
			ImGui::TextDisabled("Connecting to %s...", LiveAddress);
		}
		else
		{
			ImGui::TextDisabled("Connected: choose the channels and press Start in the menu bar.");
		}

		if (!LiveNotice.empty())
		{
			ImGui::SameLine();
			ImGui::TextColored(ImVec4(1.0f, 0.45f, 0.4f, 1.0f), "%s", LiveNotice.c_str());
		}
	}

	void InsightsApp::ShowOpenDialog()
	{
		SDL_ShowOpenFileDialog(OnDialogResult, this, Window, TraceFilters, int(std::size(TraceFilters)), Folder[0] != '\0' ? Folder : nullptr, false);
	}

	void InsightsApp::ScanFolder()
	{
		Files.clear();
		std::error_code Error;
		for (std::filesystem::directory_iterator It(Folder, Error), End; !Error && It != End; It.increment(Error))
		{
			if (!It->is_regular_file(Error) || It->path().extension() != ".ixtrace")
			{
				continue;
			}

			// file_clock has no portable epoch: shift by the distance between the two clocks' "now".
			const auto WriteTime = It->last_write_time(Error);
			const auto SystemTime = std::chrono::time_point_cast<std::chrono::system_clock::duration>(WriteTime - std::filesystem::file_time_type::clock::now() + std::chrono::system_clock::now());
			Files.push_back({ It->path().string().c_str(), It->path().filename().string().c_str(), u64(It->file_size(Error)),
				s64(std::chrono::system_clock::to_time_t(SystemTime)) });
		}

		std::sort(Files.begin(), Files.end(), [](const TraceFile& Left, const TraceFile& Right) { return Left.Modified > Right.Modified; });
	}

	void InsightsApp::DrawMenu()
	{
		if (!ImGui::BeginMenuBar())
		{
			return;
		}

		if (ImGui::BeginMenu("File"))
		{
			if (ImGui::MenuItem(ICON_FA_FOLDER_OPEN " Open...", "Ctrl+O"))
			{
				ShowOpenDialog();
			}
			if (ImGui::MenuItem(ICON_FA_XMARK " Close", nullptr, false, Data != nullptr && !Data->Live))
			{
				Timing.WaitAnalysis();
				Data.reset();
				SDL_SetWindowTitle(Window, "IX-Ray Insights");
				ScanFolder();
			}
			ImGui::Separator();
			if (ImGui::MenuItem(ICON_FA_RIGHT_FROM_BRACKET " Exit"))
			{
				Quit = true;
			}
			ImGui::EndMenu();
		}

		if (ImGui::BeginMenu("View"))
		{
			if (ImGui::MenuItem(ICON_FA_TABLE_COLUMNS " Reset layout", nullptr, false, Data != nullptr))
			{
				ResetLayout = true;
			}
			if (ImGui::MenuItem(ICON_FA_GEAR " Settings...", nullptr, false, Data != nullptr))
			{
				Timing.OpenSettings();
				SelectedTab = ETab::Timing;
				ForceTab = true;
			}
			ImGui::EndMenu();
		}

		DrawRecordControls();

		if (Data != nullptr && Data->Live)
		{
			ImGui::SameLine();
			ImGui::TextColored(ImVec4(1.0f, 0.35f, 0.3f, 1.0f), "LIVE %s", FormatTime(Data->Duration).c_str());
		}

		if (Loading.load())
		{
			ImGui::SameLine();
			ImGui::ProgressBar(Progress.load(), ImVec2(200.0f, 0.0f), "Loading...");
		}
		else if (Data != nullptr && !LoadError.empty())
		{
			ImGui::SameLine();
			ImGui::TextColored(ImVec4(1.0f, 0.45f, 0.4f, 1.0f), "%s: %s", LoadingPath.c_str(), LoadError.c_str());
		}

		// Connection to a running game, right-aligned in the menu bar.
		{
			const LiveClient::EState State = Live.GetState();
			const char* StateText = nullptr;
			ImVec4 StateColor(0.4f, 0.85f, 0.45f, 1.0f);
			if (State == LiveClient::EState::Connecting)
			{
				StateText = ICON_FA_PLUG " Connecting";
				StateColor = ImVec4(0.9f, 0.8f, 0.4f, 1.0f);
			}
			else if (State != LiveClient::EState::Disconnected && State != LiveClient::EState::Failed)
			{
				const bool Recording = Live.RemoteChannels() != 0;
				StateText = Recording ? ICON_FA_CIRCLE " REC" : ICON_FA_PLUG " Connected";
				StateColor = Recording ? ImVec4(1.0f, 0.35f, 0.3f, 1.0f) : StateColor;
			}
			if (StateText != nullptr)
			{
				const float TextWidth = ImGui::CalcTextSize(StateText).x + ImGui::GetStyle().ItemSpacing.x + ImGui::CalcTextSize(LiveAddress).x;
				const float Right = ImGui::GetWindowWidth() - TextWidth - ImGui::GetStyle().WindowPadding.x - 8.0f;
				ImGui::SameLine(std::max(Right, ImGui::GetCursorPosX() + 16.0f));
				ImGui::TextColored(StateColor, "%s", StateText);
				ImGui::SameLine();
				ImGui::TextDisabled("%s", LiveAddress);
			}
		}
		ImGui::EndMenuBar();
	}

	// Recording controls of a connected game, in the menu bar: channel checkboxes, Start / Stop, Disconnect.
	void InsightsApp::DrawRecordControls()
	{
		const LiveClient::EState State = Live.GetState();
		if (State == LiveClient::EState::Disconnected || State == LiveClient::EState::Failed || State == LiveClient::EState::Connecting)
		{
			return;
		}

		ImGui::Separator();
		const bool Recording = Live.RemoteChannels() != 0;
		ImGui::BeginDisabled(Recording);
		ImGui::Checkbox(ICON_FA_MICROCHIP " CPU", &RecordCpu);
		ImGui::Checkbox(ICON_FA_MEMORY " Memory", &RecordMemory);
		ImGui::Checkbox(ICON_FA_LAYER_GROUP " Call stacks", &RecordStacks);
		ImGui::SetItemTooltip("The call stack of each allocation (slower; see trace_stack_every in the game). Turns Memory on.");
		ImGui::Checkbox(ICON_FA_WAVE_SQUARE " Sampling", &RecordSamples);
		ImGui::SetItemTooltip("Periodic call stacks of every thread: CPU time per function, also outside PROF_EVENT (Windows). Turns CPU on.");
		ImGui::EndDisabled();
		RecordMemory |= RecordStacks;
		RecordCpu |= RecordSamples;

		u32 Channels = 0;
		Channels |= RecordCpu ? u32(Trace::ChannelCpu) : 0u;
		Channels |= RecordMemory ? u32(Trace::ChannelMemory) : 0u;
		Channels |= RecordStacks ? u32(Trace::ChannelStacks) : 0u;
		Channels |= RecordSamples ? u32(Trace::ChannelSamples) : 0u;

		if (Recording)
		{
			ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(1.0f, 0.45f, 0.4f, 1.0f));
			if (ImGui::MenuItem(ICON_FA_STOP " Stop"))
			{
				Live.SendStop();
			}
			ImGui::PopStyleColor();
		}
		else
		{
			ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(0.45f, 0.9f, 0.5f, 1.0f));
			if (ImGui::MenuItem(ICON_FA_PLAY " Start", nullptr, false, Channels != 0))
			{
				Live.SendStart(Channels);
			}
			ImGui::PopStyleColor();
		}
		if (ImGui::MenuItem(ICON_FA_LINK_SLASH " Disconnect"))
		{
			Live.Disconnect();
		}
		if (!LiveNotice.empty())
		{
			ImGui::TextColored(ImVec4(1.0f, 0.45f, 0.4f, 1.0f), "%s", LiveNotice.c_str());
		}
		ImGui::Separator();
	}

	void InsightsApp::DrawBrowser()
	{
		// A centred column: title, two cards (open a file, connect to a game), then the capture list.
		const float Avail = ImGui::GetContentRegionAvail().x;
		// The page fills the window, with a margin.
		const float ColumnWidth = std::max(Avail - 32.0f, 200.0f);
		const float Indent = std::max((Avail - ColumnWidth) * 0.5f, 0.0f);
		const ImGuiStyle& Style = ImGui::GetStyle();
		const ImVec4 Accent(0.45f, 0.65f, 1.0f, 1.0f);

		ImGui::Dummy(ImVec2(0.0f, 24.0f));
		ImGui::SetCursorPosX(ImGui::GetCursorPosX() + Indent);
		ImGui::BeginGroup();

		// A separately baked title font: scaling the regular one would blur it.
		ImGui::PushFont(g_TitleFont, g_TitleFont != nullptr ? g_TitleFont->LegacySize : 0.0f);
		ImGui::TextColored(Accent, ICON_FA_WAVE_SQUARE);
		ImGui::SameLine();
		ImGui::TextUnformatted("IX-Ray Insights");
		ImGui::PopFont();
		ImGui::TextDisabled("CPU timeline, sampling and memory profiler for the engine and editors.");
		ImGui::Dummy(ImVec2(0.0f, 12.0f));

		// Cards
		const float CardWidth = (ColumnWidth - Style.ItemSpacing.x) * 0.5f;
		const float CardHeight = ImGui::GetTextLineHeightWithSpacing() * 5.0f + Style.WindowPadding.y * 2.0f;
		ImGui::PushStyleVar(ImGuiStyleVar_ChildRounding, 6.0f);
		ImGui::PushStyleColor(ImGuiCol_ChildBg, ImVec4(0.12f, 0.12f, 0.14f, 1.0f));

		ImGui::BeginChild("##OpenCard", ImVec2(CardWidth, CardHeight), ImGuiChildFlags_Borders | ImGuiChildFlags_AlwaysUseWindowPadding);
		ImGui::TextColored(Accent, ICON_FA_FOLDER_OPEN);
		ImGui::SameLine();
		ImGui::TextUnformatted("Open a capture");
		ImGui::TextDisabled("An .ixtrace file from trace_start / trace_stop,");
		ImGui::TextDisabled("Debug -> Trace Capture or -trace.");
		ImGui::Dummy(ImVec2(0.0f, 4.0f));
		if (ImGui::Button(ICON_FA_FOLDER_OPEN " Open file...", ImVec2(160.0f, 0.0f)))
		{
			ShowOpenDialog();
		}
		ImGui::SameLine();
		ImGui::TextDisabled("or drop it onto the window");
		ImGui::EndChild();

		ImGui::SameLine();
		ImGui::BeginChild("##LiveCard", ImVec2(CardWidth, CardHeight), ImGuiChildFlags_Borders | ImGuiChildFlags_AlwaysUseWindowPadding);
		ImGui::TextColored(Accent, ICON_FA_PLUG);
		ImGui::SameLine();
		ImGui::TextUnformatted("Connect to a running game");
		ImGui::TextDisabled("Profiler builds listen on 127.0.0.1:1950");
		ImGui::TextDisabled("(-trace_port / -trace_listen change it).");
		ImGui::Dummy(ImVec2(0.0f, 4.0f));
		DrawLiveControls();
		ImGui::EndChild();

		ImGui::PopStyleColor();
		ImGui::PopStyleVar();

		if (Loading.load())
		{
			ImGui::Dummy(ImVec2(0.0f, 4.0f));
			ImGui::ProgressBar(Progress.load(), ImVec2(ColumnWidth, 0.0f), LoadingPath.c_str());
		}
		else if (!LoadError.empty())
		{
			ImGui::Dummy(ImVec2(0.0f, 4.0f));
			ImGui::PushTextWrapPos(ImGui::GetCursorPosX() + ColumnWidth);
			ImGui::TextColored(ImVec4(1.0f, 0.45f, 0.4f, 1.0f), ICON_FA_XMARK " %s: %s", LoadingPath.c_str(), LoadError.c_str());
			ImGui::PopTextWrapPos();
		}

		// Captures
		ImGui::Dummy(ImVec2(0.0f, 12.0f));
		ImGui::TextUnformatted("Captures");
		ImGui::SameLine();
		ImGui::TextDisabled("(double-click to open)");
		const float RefreshWidth = ImGui::CalcTextSize(ICON_FA_ROTATE " Refresh").x + Style.FramePadding.x * 2.0f;
		ImGui::SetNextItemWidth(ColumnWidth - RefreshWidth - Style.ItemSpacing.x);
		if (ImGui::InputTextWithHint("##Folder", "Folder with .ixtrace files", Folder, sizeof(Folder), ImGuiInputTextFlags_EnterReturnsTrue))
		{
			ScanFolder();
		}
		ImGui::SameLine();
		if (ImGui::Button(ICON_FA_ROTATE " Refresh"))
		{
			ScanFolder();
		}

		const float ListHeight = std::max(ImGui::GetContentRegionAvail().y - 24.0f, 120.0f);
		if (Files.empty())
		{
			ImGui::BeginChild("##NoFiles", ImVec2(ColumnWidth, ListHeight), ImGuiChildFlags_Borders);
			const char* Text = "No captures in this folder. The game writes them to $logs$/traces.";
			ImGui::SetCursorPos(ImVec2((ColumnWidth - ImGui::CalcTextSize(Text).x) * 0.5f, ImGui::GetWindowHeight() * 0.5f - ImGui::GetTextLineHeight()));
			ImGui::TextDisabled("%s", Text);
			ImGui::EndChild();
		}
		else
		{
			constexpr ImGuiTableFlags Flags = ImGuiTableFlags_RowBg | ImGuiTableFlags_BordersOuter | ImGuiTableFlags_BordersInnerH | ImGuiTableFlags_ScrollY |
				ImGuiTableFlags_SizingFixedFit;
			if (ImGui::BeginTable("##Files", 3, Flags, ImVec2(ColumnWidth, ListHeight)))
			{
				ImGui::TableSetupScrollFreeze(0, 1);
				ImGui::TableSetupColumn("Name", ImGuiTableColumnFlags_WidthStretch);
				ImGui::TableSetupColumn("Modified", ImGuiTableColumnFlags_WidthFixed, ImGui::CalcTextSize("2026-12-31 23:59:59").x + 12.0f);
				ImGui::TableSetupColumn("Size", ImGuiTableColumnFlags_WidthFixed, ImGui::CalcTextSize("999.99 MiB").x + 12.0f);
				ImGui::TableHeadersRow();
				for (const TraceFile& File : Files)
				{
					ImGui::TableNextRow(ImGuiTableRowFlags_None, ImGui::GetTextLineHeight() + 8.0f);
					ImGui::TableNextColumn();
					ImGui::PushID(File.Path.c_str());
					ImGui::AlignTextToFramePadding();
					if (ImGui::Selectable(ICON_FA_WAVE_SQUARE, false, ImGuiSelectableFlags_SpanAllColumns | ImGuiSelectableFlags_AllowDoubleClick) &&
						ImGui::IsMouseDoubleClicked(ImGuiMouseButton_Left))
					{
						StartLoad(File.Path);
					}
					ImGui::SetItemTooltip("%s", File.Path.c_str());
					ImGui::SameLine();
					ImGui::TextUnformatted(File.Name.c_str());
					ImGui::PopID();
					ImGui::TableNextColumn();
					ImGui::AlignTextToFramePadding();
					ImGui::TextDisabled("%s", FormatDate(File.Modified).c_str());
					ImGui::TableNextColumn();
					ImGui::AlignTextToFramePadding();
					ImGui::TextDisabled("%s", FormatBytes(double(File.Size)).c_str());
				}
				ImGui::EndTable();
			}
		}
		ImGui::EndGroup();
	}

	void InsightsApp::DrawSession()
	{
		const TraceData& Trace = *Data;
		if (ImGui::BeginTable("##SessionInfo", 2, ImGuiTableFlags_BordersInnerV | ImGuiTableFlags_SizingFixedFit))
		{
			auto Row = [](const char* Name, const xr_string& Value)
			{
				ImGui::TableNextRow();
				ImGui::TableNextColumn();
				ImGui::TextDisabled("%s", Name);
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(Value.c_str());
			};

			string256 Text;
			Row("File", Trace.Live ? xr_string("Live capture (saved by the engine when it stops)") : Trace.Path);
			Row("Application", Trace.Header.AppName);
			Row("Recorded", FormatDate(s64(Trace.Header.StartUnixTime)));
			Row("Duration", FormatTime(Trace.Duration));
			xr_sprintf(Text, "%s%s", Trace.HasCpu() ? "cpu " : "", Trace.HasMemory() ? "memory" : "");
			Row("Channels", Text);
			Row("File size", FormatBytes(double(Trace.FileSize)));
			xr_sprintf(Text, "%llu", (unsigned long long)Trace.EventCount);
			Row("Events", Text);
			if (!Trace.Frames.empty())
			{
				const double Span = Trace.Duration - Trace.Frames.front();
				xr_sprintf(Text, "%u (average %.1f FPS)", u32(Trace.Frames.size()), Span > 0 ? double(Trace.Frames.size()) / Span : 0.0);
				Row("Frames", Text);
			}
			xr_sprintf(Text, "%u", u32(Trace.Timers.size()));
			Row("Timers", Text);
			xr_sprintf(Text, "%u", u32(Trace.Messages.size()));
			Row("Messages", Text);
			if (Trace.HasMemory())
			{
				xr_sprintf(Text, "%llu", (unsigned long long)Trace.Allocations.size());
				Row("Allocations", Text);
				xr_sprintf(Text, "%u", u32(Trace.Tags.size()));
				Row("Memory tags", Text);
			}
			ImGui::EndTable();
		}

		ImGui::SeparatorText("Threads");
		constexpr ImGuiTableFlags Flags = ImGuiTableFlags_RowBg | ImGuiTableFlags_Borders | ImGuiTableFlags_ScrollY | ImGuiTableFlags_SizingFixedFit;
		if (ImGui::BeginTable("##SessionThreads", 4, Flags))
		{
			ImGui::TableSetupScrollFreeze(0, 1);
			ImGui::TableSetupColumn("Track", ImGuiTableColumnFlags_WidthStretch);
			ImGui::TableSetupColumn("OS thread id");
			ImGui::TableSetupColumn("Scopes");
			ImGui::TableSetupColumn("Max depth");
			ImGui::TableHeadersRow();
			for (u32 TrackId : Trace.DisplayOrder)
			{
				const Track& Item = Trace.Tracks[TrackId];
				ImGui::TableNextRow();
				ImGui::TableNextColumn();
				ImGui::TextUnformatted(Item.Name.c_str());
				ImGui::TableNextColumn();
				ImGui::Text("%llu", (unsigned long long)Item.OsThreadId);
				ImGui::TableNextColumn();
				ImGui::Text("%u", u32(Item.Scopes.size()));
				ImGui::TableNextColumn();
				ImGui::Text("%u", u32(Item.Levels.size()));
			}
			ImGui::EndTable();
		}
	}

	void InsightsApp::EnsureLayout(u32 DockId, bool Timeline)
	{
		if (!ResetLayout && ImGui::DockBuilderGetNode(DockId) != nullptr)
		{
			return;
		}

		ImGui::DockBuilderRemoveNode(DockId);
		ImGui::DockBuilderAddNode(DockId, ImGuiDockNodeFlags_DockSpace);
		ImGui::DockBuilderSetNodeSize(DockId, ImGui::GetContentRegionAvail());
		if (Timeline)
		{
			Timing.BuildLayout(DockId);
		}
		else
		{
			Memory.BuildLayout(DockId);
		}
		ImGui::DockBuilderFinish(DockId);
	}

	void InsightsApp::Frame()
	{
		{
			xr_string Path;
			{
				xrCriticalSectionGuard Guard(RequestLock);
				Path.swap(RequestedPath);
			}

			std::error_code Error;
			if (!Path.empty() && std::filesystem::is_directory(Path.c_str(), Error))
			{
				CopyFolder(Folder, sizeof(Folder), Path.c_str());
				ScanFolder();
			}
			else if (!Path.empty())
			{
				StartLoad(Path);
			}
		}
		FinishLoad();
		PumpLive();
		Options.Update();

		ImGuiIO& Io = ImGui::GetIO();
		if (Io.KeyCtrl && ImGui::IsKeyPressed(ImGuiKey_O, false))
		{
			ShowOpenDialog();
		}

		const ImGuiViewport* Viewport = ImGui::GetMainViewport();
		ImGui::SetNextWindowPos(Viewport->WorkPos);
		ImGui::SetNextWindowSize(Viewport->WorkSize);
		ImGui::SetNextWindowViewport(Viewport->ID);
		constexpr ImGuiWindowFlags RootFlags = ImGuiWindowFlags_NoDecoration | ImGuiWindowFlags_NoMove | ImGuiWindowFlags_NoBringToFrontOnFocus |
			ImGuiWindowFlags_NoNavFocus | ImGuiWindowFlags_MenuBar | ImGuiWindowFlags_NoDocking | ImGuiWindowFlags_NoSavedSettings;
		ImGui::PushStyleVar(ImGuiStyleVar_WindowRounding, 0.0f);
		ImGui::Begin("##InsightsRoot", nullptr, RootFlags);
		ImGui::PopStyleVar();
		DrawMenu();

		if (Data == nullptr)
		{
			DrawBrowser();
			ImGui::End();
			return;
		}

		// Connecting or a failed connection still shows its state and the address field here; once connected,
		// recording is controlled from the menu bar.
		if (Live.GetState() == LiveClient::EState::Connecting || Live.GetState() == LiveClient::EState::Failed)
		{
			DrawLiveControls();
		}

		if (ImGui::BeginTabBar("##InsightsTabs"))
		{
			const ETab Tabs[] = { ETab::Session, ETab::Timing, ETab::Memory };
			const char* Names[] = { "Session", "Timing Insights", "Memory Insights" };
			for (u32 Index = 0; Index < std::size(Tabs); Index++)
			{
				const ImGuiTabItemFlags TabFlags = ForceTab && SelectedTab == Tabs[Index] ? ImGuiTabItemFlags_SetSelected : ImGuiTabItemFlags_None;
				if (ImGui::BeginTabItem(Names[Index], nullptr, TabFlags))
				{
					Tab = Tabs[Index];
					ImGui::EndTabItem();
				}
			}
			ForceTab = false;
			ImGui::EndTabBar();
		}

		const ImGuiID TimingDock = ImGui::GetID("TimingDock");
		const ImGuiID MemoryDock = ImGui::GetID("MemoryDock");
		EnsureLayout(TimingDock, true);
		EnsureLayout(MemoryDock, false);
		ResetLayout = false;

		// Docked panels of the hidden tab stay in place while their dock space is only kept alive.
		if (Tab == ETab::Session)
		{
			DrawSession();
		}
		ImGui::DockSpace(TimingDock, ImVec2(0, 0), Tab == ETab::Timing ? ImGuiDockNodeFlags_None : ImGuiDockNodeFlags_KeepAliveOnly);
		ImGui::DockSpace(MemoryDock, ImVec2(0, 0), Tab == ETab::Memory ? ImGuiDockNodeFlags_None : ImGuiDockNodeFlags_KeepAliveOnly);
		ImGui::End();

		if (Tab == ETab::Timing)
		{
			Timing.Draw(*Data);
		}
		else if (Tab == ETab::Memory)
		{
			Memory.Draw(*Data);
		}
	}
}
