#pragma once

#include "Platform/MacroReader.h"
#include <filesystem>
#include <fstream>

namespace SdkMacro
{
// Macro inputs, temporary outputs and journals can be outside the VFS or newer than its index.
namespace Files
{
enum class State
{
	Missing,
	Present,
	Error
};

inline State Query(const xr_path& Path)
{
	std::error_code Error;
	const bool Exists = std::filesystem::exists(Path, Error);
	return Error ? State::Error : Exists ? State::Present
										 : State::Missing;
}

inline xr_path Absolute(const xr_path& Path)
{
	std::error_code Error;
	auto Result = std::filesystem::absolute(Path, Error);
	return Error ? xr_path() : xr_path(Result);
}

inline xr_path FromUtf8(const xr_string_view& Text)
{
	return std::filesystem::u8path(Text.begin(), Text.end());
}

inline bool Equivalent(const xr_path& First, const xr_path& Second)
{
	std::error_code Error;
	return std::filesystem::equivalent(First, Second, Error);
}

inline bool IsInDirectory(const xr_path& Path, const xr_path& Directory)
{
	std::error_code Error;
	const auto Resolved = std::filesystem::canonical(Path, Error);
	return !Error && Equivalent(Resolved.parent_path(), Directory);
}

inline bool IsDirectory(const xr_path& Path)
{
	std::error_code Error;
	return std::filesystem::is_directory(Path, Error);
}

inline bool IsFile(const xr_path& Path)
{
	std::error_code Error;
	return std::filesystem::is_regular_file(Path, Error);
}

inline bool EnsureDirectory(const xr_path& Directory)
{
	std::error_code Error;
	std::filesystem::create_directories(Directory, Error);
	return !Error;
}

inline bool Rename(const xr_path& Source, const xr_path& Target)
{
	std::error_code Error;
	std::filesystem::rename(Source, Target, Error);
	return !Error;
}

inline void Remove(const xr_path& Path)
{
	std::error_code Error;
	std::filesystem::remove(Path, Error);
}
} // namespace Files

inline bool ReadBytes(const xr_path& Path, xr_string& Bytes, u32 Limit)
{
	std::error_code Error;
	const auto Size = std::filesystem::file_size(Path, Error);
	if (Error || Size > Limit)
	{
		return false;
	}
	Bytes.clear();
	Bytes.reserve(size_t(Size));
	const auto AppendLambda = [&](const char* Block, size_t Count)
	{
		if (Count > Size - Bytes.size())
		{
			return false;
		}
		Bytes.append(Block, Count);
		return true;
	};
	return Files::ReadBlocks(Path, AppendLambda) && Bytes.size() == Size;
}

// FS.w_open_ex truncates existing files. Publish only after a checked close,
// without removing the last completed result before the rename.
class MacroFile final
{
	xr_path Target;
	xr_path Temporary;
	std::ofstream Stream;

	static xr_path TemporaryPath(const xr_path& TargetPath)
	{
		xr_path Path = TargetPath;
		string32 Suffix;
		xr_sprintf(Suffix, ".%u.tmp", u32(Platform::GetCurrentProcessId()));
		Path += Suffix;
		return Path;
	}

public:
	explicit MacroFile(const xr_path& Path)
		: Target(Path), Temporary(TemporaryPath(Path)), Stream(Temporary.c_str(), std::ios::binary | std::ios::noreplace) {}

	~MacroFile()
	{
		if (Stream.is_open())
		{
			Stream.close();
			Discard();
		}
	}

	bool IsOpen() const { return Stream.is_open(); }

	bool Publish(const xr_string_view& Bytes)
	{
		if (!IsOpen())
		{
			return false;
		}
		Stream.write(Bytes.data(), Bytes.size());
		Stream.close();
		if (!Stream.fail() && Files::Rename(Temporary, Target))
		{
			return true;
		}
		Discard();
		return false;
	}

private:
	void Discard() const
	{
		Files::Remove(Temporary);
	}
};
} // namespace SdkMacro
