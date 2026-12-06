#include "stdafx.h"
#include "McpPresence.h"

#include <algorithm>
#include <chrono>
#include <ctime>
#include <string>
#include <filesystem>
#include <fstream>
#include <nlohmann/json.hpp>

#ifdef _WIN32
#include <windows.h>
#else
#include <signal.h>
#endif

namespace
{
	constexpr auto RescanInterval = std::chrono::seconds(2);

	xr_vector<McpPresence::SServerInfo> g_McpServers;
	std::chrono::steady_clock::time_point g_McpLastScan;
	bool g_McpScanned = false;

	bool IsProcessAlive(u32 Pid)
	{
#ifdef _WIN32
		void* Process = OpenProcess(SYNCHRONIZE, FALSE, Pid);
		if (Process == nullptr)
		{
			return false;
		}
		const bool Alive = WaitForSingleObject(Process, 0) == WAIT_TIMEOUT;
		CloseHandle(Process);
		return Alive;
#else
		return kill(static_cast<pid_t>(Pid), 0) == 0;
#endif
	}

	std::filesystem::path OwnExecutable()
	{
#ifdef _WIN32
		wchar_t Buffer[4096] = {};
		const u32 Length = GetModuleFileNameW(nullptr, Buffer, static_cast<u32>(std::size(Buffer)));
		return Length > 0 ? std::filesystem::path(Buffer, Buffer + Length) : std::filesystem::path();
#else
		std::error_code Error;
		return std::filesystem::read_symlink("/proc/self/exe", Error);
#endif
	}

	bool TargetsThisEditor(const std::filesystem::path& Editor)
	{
		static const std::filesystem::path Self = OwnExecutable();
		if (Self.empty())
		{
			return true;
		}
		std::error_code Error;
		return std::filesystem::equivalent(Editor, Self, Error) && !Error;
	}

	void Rescan()
	{
		g_McpServers.clear();

		std::error_code Error;
		const std::filesystem::path Directory = std::filesystem::temp_directory_path(Error) / "ixray-sdk-mcp";
		if (Error || !std::filesystem::is_directory(Directory, Error))
		{
			return;
		}

		for (const std::filesystem::directory_entry& Entry : std::filesystem::directory_iterator(Directory, Error))
		{
			if (Entry.path().extension() != ".json")
			{
				continue;
			}

			std::ifstream File(Entry.path(), std::ios::binary);
			const nlohmann::json Info = nlohmann::json::parse(File, nullptr, false);
			if (Info.is_discarded() || !Info.is_object())
			{
				continue;
			}

			const u32 Pid = Info.value("pid", 0u);
			const std::string Editor = Info.value("editor", std::string());
			if (Pid == 0 || !IsProcessAlive(Pid))
			{
				continue;
			}
			// An empty editor means the server connects to any open Level Editor.
			if (!Editor.empty() && !TargetsThisEditor(std::filesystem::path(std::u8string(Editor.begin(), Editor.end()))))
			{
				continue;
			}

			McpPresence::SServerInfo Server;
			Server.Pid = Pid;
			Server.FsLtx = Info.value("fsltx", std::string()).c_str();
			Server.Macros = Info.value("macros", std::string()).c_str();
			g_McpServers.push_back(Server);
		}
	}
}

void McpPresence::Update()
{
	const auto Now = std::chrono::steady_clock::now();
	if (g_McpScanned && Now - g_McpLastScan < RescanInterval)
	{
		return;
	}
	g_McpScanned = true;
	g_McpLastScan = Now;
	Rescan();
}

bool McpPresence::IsConnected()
{
	return !g_McpServers.empty();
}

const xr_vector<McpPresence::SServerInfo>& McpPresence::Servers()
{
	return g_McpServers;
}

namespace
{
	struct SMcpLogStep
	{
		xr_string Command;
		xr_string Result;
		bool Success = false;
	};

	struct SMcpLogEntry
	{
		xr_string Time;
		xr_string Macro;
		xr_string Summary;
		xr_vector<SMcpLogStep> Steps;
		float Seconds = 0.f;
		bool Success = false;
	};

	constexpr size_t MaxLogEntries = 200;
	constexpr size_t MaxResultLength = 512;

	xr_vector<SMcpLogEntry> g_McpLog;
	bool g_McpLogOpen = false;
	bool g_McpLogScrollToEnd = false;

	xr_string DumpResult(const nlohmann::json& Value)
	{
		std::string Text = Value.is_string() ? Value.get<std::string>() : Value.dump(-1, ' ', false, nlohmann::json::error_handler_t::replace);
		if (Text.size() > MaxResultLength)
		{
			Text.resize(MaxResultLength);
			Text += "...";
		}
		return Text.c_str();
	}

	xr_string CurrentTime()
	{
		const std::time_t Now = std::time(nullptr);
		std::tm Local = {};
#ifdef _WIN32
		localtime_s(&Local, &Now);
#else
		localtime_r(&Now, &Local);
#endif
		char Buffer[16] = {};
		std::strftime(Buffer, sizeof(Buffer), "%H:%M:%S", &Local);
		return Buffer;
	}
}

void McpPresence::RecordRun(const xr_string& Macro, const nlohmann::json& Response, float Seconds)
{
	SMcpLogEntry Entry;
	Entry.Time = CurrentTime();
	Entry.Macro = Macro;
	Entry.Seconds = Seconds;
	Entry.Success = Response.is_object() && Response.value("success", false);

	if (Response.is_object())
	{
		const auto Nodes = Response.find("nodes");
		if (Nodes != Response.end() && Nodes->is_array())
		{
			for (const nlohmann::json& Node : *Nodes)
			{
				if (!Node.is_object())
				{
					continue;
				}
				SMcpLogStep Step;
				Step.Command = Node.value("command", std::string("?")).c_str();
				Step.Success = Node.value("success", false);
				const auto Result = Node.find("result");
				if (Result != Node.end())
				{
					Step.Result = DumpResult(*Result);
				}
				Entry.Steps.push_back(Step);
			}
		}

		for (const char* Key : {"error", "code", "result"})
		{
			const auto Value = Response.find(Key);
			if (Value != Response.end() && !Value->is_null())
			{
				Entry.Summary = DumpResult(*Value);
				break;
			}
		}
	}

	if (g_McpLog.size() >= MaxLogEntries)
	{
		g_McpLog.erase(g_McpLog.begin());
	}
	g_McpLog.push_back(std::move(Entry));
	g_McpLogScrollToEnd = true;
}

void McpPresence::ToggleLog()
{
	g_McpLogOpen = !g_McpLogOpen;
}

void McpPresence::DrawLog()
{
	if (!g_McpLogOpen)
	{
		return;
	}

	ImGui::SetNextWindowSize(ImVec2(640.f, 360.f), ImGuiCond_FirstUseEver);
	if (!ImGui::Begin("SDK MCP Log", &g_McpLogOpen))
	{
		ImGui::End();
		return;
	}

	ImGui::Text("Servers: %u   Runs: %u", u32(g_McpServers.size()), u32(g_McpLog.size()));
	ImGui::SameLine();
	if (ImGui::SmallButton("Clear"))
	{
		g_McpLog.clear();
	}
	ImGui::Separator();

	if (ImGui::BeginChild("##McpLogEntries"))
	{
		if (g_McpLog.empty())
		{
			ImGui::TextDisabled("No macros have been run through MCP in this session.");
		}

		const ImVec4 Ok(0.35f, 0.85f, 0.45f, 1.f);
		const ImVec4 Fail(0.95f, 0.35f, 0.35f, 1.f);
		for (size_t Index = 0; Index < g_McpLog.size(); ++Index)
		{
			const SMcpLogEntry& Entry = g_McpLog[Index];
			ImGui::PushID(int(Index));
			ImGui::PushStyleColor(ImGuiCol_Text, Entry.Success ? Ok : Fail);
			const bool Expanded = ImGui::TreeNodeEx("##Run", Index + 1 == g_McpLog.size() ? ImGuiTreeNodeFlags_DefaultOpen : 0,
				"[%s] %s  %s  (%.2fs)", Entry.Time.c_str(), Entry.Macro.c_str(), Entry.Success ? "OK" : "FAILED", Entry.Seconds);
			ImGui::PopStyleColor();
			if (Expanded)
			{
				if (!Entry.Summary.empty())
				{
					ImGui::TextWrapped("Result: %s", Entry.Summary.c_str());
				}
				for (const SMcpLogStep& Step : Entry.Steps)
				{
					ImGui::TextColored(Step.Success ? Ok : Fail, Step.Success ? "  +" : "  x");
					ImGui::SameLine();
					ImGui::TextWrapped("%s -> %s", Step.Command.c_str(), Step.Result.c_str());
				}
				ImGui::TreePop();
			}
			ImGui::PopID();
		}

		if (g_McpLogScrollToEnd)
		{
			ImGui::SetScrollHereY(1.f);
			g_McpLogScrollToEnd = false;
		}
	}
	ImGui::EndChild();
	ImGui::End();
}

bool McpPresence::Stop(u32 Pid)
{
	const auto Found = std::find_if(g_McpServers.begin(), g_McpServers.end(), [Pid](const SServerInfo& Server) { return Server.Pid == Pid; });
	if (Found == g_McpServers.end())
	{
		return false;
	}

#ifdef _WIN32
	void* Process = OpenProcess(PROCESS_TERMINATE, FALSE, Pid);
	if (Process == nullptr)
	{
		return false;
	}
	const bool Stopped = TerminateProcess(Process, 0) != FALSE;
	CloseHandle(Process);
#else
	const bool Stopped = kill(static_cast<pid_t>(Pid), SIGTERM) == 0;
#endif
	if (!Stopped)
	{
		return false;
	}

	// A terminated server cannot run its own cleanup.
	std::error_code Error;
	std::filesystem::remove(std::filesystem::temp_directory_path(Error) / "ixray-sdk-mcp" / (std::to_string(Pid) + ".json"), Error);
	g_McpServers.erase(Found);
	return true;
}
