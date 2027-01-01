// Import lookup and traps for the imports that are not implemented.
#include "Win32Abi.h"

#include <array>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <mutex>
#include <string>
#include <utility>

namespace
{
// d3dcompiler_47.dll imports about 200 functions; every unimplemented one gets its own trap
constexpr size_t TrapCount = 256;

std::mutex TrapLock;
std::array<std::string, TrapCount> TrapNames;
size_t UsedTraps = 0;

[[noreturn]] void ReportTrap(size_t Index)
{
	fprintf(stderr, "FATAL: d3dcompiler_47.dll called unimplemented import %s (src/xrD3DCompiler)\n", TrapNames[Index].c_str());
	fflush(stderr);
	abort();
}

template <size_t Index>
WIN64API void Trap()
{
	ReportTrap(Index);
}

template <size_t... Index>
std::array<void*, sizeof...(Index)> MakeTraps(std::index_sequence<Index...>)
{
	return {reinterpret_cast<void*>(&Trap<Index>)...};
}

const std::array<void*, TrapCount> Traps = MakeTraps(std::make_index_sequence<TrapCount>());

bool StartsWith(const char* Text, const char* Prefix)
{
	return strncmp(Text, Prefix, strlen(Prefix)) == 0;
}

// The DLL from System32 imports API sets (api-ms-win-*), the one from the Windows SDK kernel32.dll
const Win32::ImportEntry* FindTable(const char* DllName)
{
	if (strcmp(DllName, "kernel32.dll") == 0 || StartsWith(DllName, "api-ms-win-core-"))
	{
		return Win32::Kernel32Imports;
	}
	if (strcmp(DllName, "msvcrt.dll") == 0 || StartsWith(DllName, "api-ms-win-crt-") || strcmp(DllName, "msvcp_win.dll") == 0)
	{
		return Win32::MsvcrtImports;
	}
	return nullptr;
}
} // namespace

void* Win32::FindImport(const char* DllName, const char* FunctionName)
{
	// api-ms-win-crt-private exports the public CRT functions once more with this prefix
	if (StartsWith(FunctionName, "_o_"))
	{
		FunctionName += 3;
	}

	for (const ImportEntry* Entry = FindTable(DllName); Entry != nullptr && Entry->Name != nullptr; ++Entry)
	{
		if (strcmp(Entry->Name, FunctionName) == 0)
		{
			return Entry->Function;
		}
	}
	return nullptr;
}

void* Win32::MakeImportTrap(const char* QualifiedName)
{
	std::lock_guard Guard(TrapLock);
	if (UsedTraps == TrapCount)
	{
		return nullptr;
	}
	TrapNames[UsedTraps] = QualifiedName;
	return Traps[UsedTraps++];
}
