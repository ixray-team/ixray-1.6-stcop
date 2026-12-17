#pragma once

struct lua_State;

class CTextureProfiles
{
	using Overrides = xr_map<xr_string, xr_string>;

	struct Group
	{
		xr_string Path;
		Overrides Selected;
		int Priority = 0;
	};

	xr_map<xr_string, Group> Groups;
	Overrides Pending;
	bool Scheduled = false;

	bool ApplyPending();

public:
	bool Register(const char* Id, const char* Path, int Priority);
	bool Select(const char* Id, const char* Section);
	bool Remove(const char* Id);
	void Apply();
	static void ScriptRegister(lua_State* L);
};
