#pragma once

// Platform::OpenFile uses different failure sentinels on Windows and POSIX.
namespace SdkMacro::Files
{
template <class TConsumer>
bool ReadBlocks(const xr_path& Path, const TConsumer& Consume)
{
	const auto Name = Path.u8string();
	if (Name.empty() || Name.size() >= 4096)
	{
		return false;
	}
	const FileHandle Handle = Platform::OpenFile(reinterpret_cast<const char*>(Name.c_str()));
#ifdef IXR_WINDOWS
	if (Handle == INVALID_HANDLE_VALUE)
#else
	if (Handle < 0)
#endif
	{
		return false;
	}
	const xr_scope_exit Close([Handle]
							  { Platform::CloseFile(Handle); });
	xr_array<char, 32768> Block;
	for (;;)
	{
		const size_t Count = Platform::ReadFile(Handle, Block.data(), Block.size());
		if (Count == 0)
		{
			return true;
		}
		if (Count == Platform::INVALID_READ_SIZE || !Consume(Block.data(), Count))
		{
			return false;
		}
	}
}
} // namespace SdkMacro::Files
