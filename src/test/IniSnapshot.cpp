#include "../xrCore/xrCore.h"
#include "../xrCore/xr_ini.h"
#include <cstdio>

namespace IniSnapshot
{
	bool Snapshot(const char* File)
	{
		string_path Path;
		if (!FS.exist(Path, "$game_config$", File))
		{
			std::fprintf(stderr, "Missing configuration %s\n", File);
			return false;
		}

		std::fprintf(stderr, "Reading %s\n", File);
		CInifile Ini(Path, true, true, false);
		for (const auto& Section : Ini.sections())
		{
			std::printf("[%s]\n", Section.Name.c_str());
			for (const auto& Item : Section.Data)
			{
				std::printf("%s=%s\n", Item.first.c_str(), Item.second.c_str() ? Item.second.c_str() : "");
			}
		}
		return true;
	}
}

int main(int Count, char** Args)
{
	if (Count < 2)
	{
		std::fprintf(stderr, "Usage: TestIniSnapshot <config> ...\n");
		return 2;
	}

	Debug._initialize(false);
	Core._initialize("TestIniSnapshot", nullptr, true, "fsgame.ltx");
	bool Success = true;
	for (int Index = 1; Index < Count; ++Index)
	{
		Success &= IniSnapshot::Snapshot(Args[Index]);
	}
	Core._destroy();
	return Success ? 0 : 1;
}
