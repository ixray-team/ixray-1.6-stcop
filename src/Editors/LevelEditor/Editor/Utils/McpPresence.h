#pragma once

#include <nlohmann/json.hpp>

// Detects running SDK MCP servers (util/sdk-mcp/server.py) that target this editor executable.
// Each server writes <temp>/ixray-sdk-mcp/<pid>.json with its pid and editor path while it runs.
namespace McpPresence
{
	struct SServerInfo
	{
		u32 Pid = 0;
		xr_string FsLtx;
		xr_string Macros;
	};

	// Rescans at most once per interval; cheap to call every frame.
	void Update();
	bool IsConnected();
	const xr_vector<SServerInfo>& Servers();
	// Terminates the server process and removes its presence file. The MCP client sees the server disconnect.
	bool Stop(u32 Pid);

	// Activity log of macros received from MCP servers.
	void RecordRun(const xr_string& Macro, const nlohmann::json& Response, float Seconds);
	void ToggleLog();
	void DrawLog();
}
