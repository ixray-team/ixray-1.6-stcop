#include "StdAfx.h"
#include "ViewerEditorHistory.h"
#include "../../../xrCore/FS_internal.h"

#include <filesystem>
#include <fstream>
#include <thread>

namespace ImUtils::Viewer
{
	namespace ViewerEditorHistoryDetail
	{
		constexpr u32 HeaderBytes = sizeof(u32) + 32 + sizeof(u64) + sizeof(u32);

		bool ReadHeader(IReader& reader, SViewerHistoryEntry& entry, u32& payloadBytes)
		{
			if (reader.elapsed() < HeaderBytes)
				return false;
			const u32 recordBytes = reader.r_u32();
			if (recordBytes < HeaderBytes || recordBytes > CViewerEditorHistory::MaximumRecordBytes || reader.elapsed() < HeaderBytes)
				return false;
			reader.r(entry.Label, sizeof(entry.Label));
			entry.Label[sizeof(entry.Label) - 1] = 0;
			entry.Id = reader.r_u64();
			payloadBytes = reader.r_u32();
			return payloadBytes <= CViewerEditorHistory::MaximumRecordBytes - HeaderBytes && recordBytes == HeaderBytes + payloadBytes;
		}

		bool ReadFile(const char* path, xr_vector<u8>& data)
		{
			std::ifstream stream(path, std::ios::binary | std::ios::ate);
			if (!stream)
				return false;
			const std::streampos length = stream.tellg();
			if (length < 0)
				return false;
			data.resize(size_t(length));
			stream.seekg(0);
			if (data.empty())
				return true;
			stream.read(reinterpret_cast<char*>(data.data()), std::streamsize(data.size()));
			return stream.good() || stream.gcount() == std::streamsize(data.size());
		}
	}

	bool CViewerEditorHistory::Open(const char* path, bool temporary)
	{
		if (path == nullptr || path[0] == 0)
			return false;
		xr_strcpy(FilePath, path);
		Entries.clear();
		NextId = 0;
		Cursor = 0;
		HasInitial = false;
		NeedsReplace = false;
		Temporary = temporary;
		std::error_code error;
		std::filesystem::create_directories(std::filesystem::path(FilePath).parent_path(), error);
		if (error)
		{
			Msg("! viewer history: cannot create '%s'", FilePath);
			return false;
		}
		if (!std::filesystem::exists(std::filesystem::path(FilePath), error))
			return !error || error == std::errc::no_such_file_or_directory;

		xr_vector<u8> data;
		if (!ViewerEditorHistoryDetail::ReadFile(FilePath, data))
		{
			Msg("! viewer history: cannot read '%s'", FilePath);
			return false;
		}
		IReader reader(data.data(), intptr_t(data.size()));
		bool valid = true;
		while (!reader.eof())
		{
			SViewerHistoryEntry entry;
			entry.Offset = reader.tell();
			if (reader.elapsed() < 4)
			{
				valid = false;
				break;
			}
			u32 payloadBytes = 0;
			if (!ViewerEditorHistoryDetail::ReadHeader(reader, entry, payloadBytes) || reader.elapsed() < payloadBytes || entry.Id != NextId || entry.Id == u64(-1))
			{
				valid = false;
				break;
			}
			reader.advance(payloadBytes);
			Entries.push_back(entry);
			++NextId;
		}
		Cursor = NextId;
		HasInitial = valid && NextId != 0;
		if (!valid)
		{
			Msg("! viewer history: malformed stream '%s'; it will be replaced by the next recorded state", FilePath);
			Entries.clear();
			NextId = 0;
			Cursor = 0;
			NeedsReplace = true;
		}
		return true;
	}

	bool CViewerEditorHistory::Append(const char* label, const CMemoryWriter& state)
	{
		if (label == nullptr || FilePath[0] == 0 || state.size() > MaximumRecordBytes - ViewerEditorHistoryDetail::HeaderBytes)
			return false;
		if (Cursor < NextId)
		{
			std::error_code error;
			const u64 truncateAt = Entries[Cursor].Offset;
			std::filesystem::resize_file(FilePath, truncateAt, error);
			if (error)
			{
				Msg("! viewer history: cannot discard redo branch in '%s'", FilePath);
				return false;
			}
			Entries.resize(Cursor);
			NextId = Cursor;
		}
		SViewerHistoryEntry entry;
		xr_unique_ptr<CFileWriter> file;
		{
			for (u32 attempt = 0;; ++attempt)
			{
				file = xr_make_unique<CFileWriter>(FilePath, NeedsReplace ? EFileWriterMode::Truncate : EFileWriterMode::Append);
				if (file->valid())
					break;
				std::error_code fileError;
				const bool regularFile = std::filesystem::is_regular_file(FilePath, fileError);
				if (attempt == 19 || (NextId != 0 && !regularFile))
				{
					std::error_code attributeError;
					const auto status = std::filesystem::status(FilePath, attributeError);
					Msg("! viewer history: cannot append '%s': exists=%d directory=%d permissions=%04x temporary=%d replace=%d next=%llu cursor=%llu error='%s'", FilePath,
						std::filesystem::exists(status), std::filesystem::is_directory(status), unsigned(status.permissions()), Temporary, NeedsReplace, (unsigned long long)NextId, (unsigned long long)Cursor, attributeError.message().c_str());
					return false;
				}
				std::this_thread::sleep_for(std::chrono::milliseconds(5));
			}
			std::error_code sizeError;
			entry.Offset = NeedsReplace ? 0 : std::filesystem::file_size(FilePath, sizeError);
			if (sizeError == std::errc::no_such_file_or_directory)
				entry.Offset = 0;
			else if (sizeError)
			{
				Msg("! viewer history: cannot determine append offset for '%s'", FilePath);
				return false;
			}
			entry.Id = NextId;
			xr_strcpy(entry.Label, sizeof(entry.Label), label);
			file->w_u32(ViewerEditorHistoryDetail::HeaderBytes + state.size());
			file->w(entry.Label, sizeof(entry.Label));
			file->w_u64(entry.Id);
			file->w_u32(state.size());
			if (state.size() != 0)
				file->w(const_cast<CMemoryWriter&>(state).pointer(), state.size());
			file->flush();
		}
		if (NeedsReplace || NextId == 0)
			FS.file_update(FilePath);
		NeedsReplace = false;
		Entries.push_back(entry);
		++NextId;
		Cursor = NextId;
		HasInitial = true;
		return true;
	}

	bool CViewerEditorHistory::ReadRecord(const SViewerHistoryEntry& entry, CMemoryWriter* state) const
	{
		xr_vector<u8> data;
		if (!ViewerEditorHistoryDetail::ReadFile(FilePath, data))
			return false;
		IReader reader(data.data(), intptr_t(data.size()));
		if (entry.Offset < reader.length())
		{
			reader.seek(entry.Offset);
			SViewerHistoryEntry current;
			u32 payloadBytes = 0;
			if (ViewerEditorHistoryDetail::ReadHeader(reader, current, payloadBytes) && current.Id == entry.Id && reader.elapsed() >= payloadBytes)
			{
				if (state != nullptr)
				{
					state->clear();
					state->w(reader.pointer(), payloadBytes);
				}
				return true;
			}
		}
		reader.seek(0);
		while (reader.elapsed() >= sizeof(u32))
		{
			SViewerHistoryEntry current;
			u32 payloadBytes = 0;
			if (!ViewerEditorHistoryDetail::ReadHeader(reader, current, payloadBytes) || reader.elapsed() < payloadBytes)
				break;
			if (current.Id == entry.Id)
			{
				if (state != nullptr)
				{
					state->clear();
					state->w(reader.pointer(), payloadBytes);
				}
				return true;
			}
			reader.advance(payloadBytes);
		}
		Msg("! viewer history: cannot restore id %llu from '%s'", (unsigned long long)entry.Id, FilePath);
		return false;
	}

	bool CViewerEditorHistory::Restore(u64 id, CMemoryWriter& state) const
	{
		return id < Entries.size() && ReadRecord(Entries[id], &state);
	}

	bool CViewerEditorHistory::SetCursor(u64 id)
	{
		if (id > NextId)
			return false;
		Cursor = id;
		return true;
	}

	bool CViewerEditorHistory::Undo(CMemoryWriter& state)
	{
		return CanUndo() && Restore(Cursor - 2, state);
	}

	bool CViewerEditorHistory::Redo(CMemoryWriter& state)
	{
		return CanRedo() && Restore(Cursor, state);
	}

	bool CViewerEditorHistory::SaveAs(const char* path)
	{
		if (path == nullptr || path[0] == 0 || FilePath[0] == 0 || !HasInitial)
			return false;
		const u64 cursor = Cursor;
		std::error_code error;
		if (std::filesystem::equivalent(FilePath, path, error))
		{
			Temporary = false;
			return true;
		}
		error.clear();
		std::filesystem::create_directories(std::filesystem::path(path).parent_path(), error);
		if (!error)
			std::filesystem::copy_file(FilePath, path, std::filesystem::copy_options::overwrite_existing, error);
		if (error)
		{
			Msg("! viewer history: cannot save '%s'", path);
			return false;
		}
		return Open(path, false) && SetCursor(cursor);
	}

	void CViewerEditorHistory::Discard()
	{
		const bool remove = Temporary && FilePath[0] != 0;
		if (remove)
		{
			std::error_code error;
			std::filesystem::remove(FilePath, error);
			if (error)
				Msg("! viewer history: cannot remove temporary file '%s': %s", FilePath, error.message().c_str());
		}
		FilePath[0] = 0;
		Entries.clear();
		NextId = 0;
		Cursor = 0;
		HasInitial = false;
		NeedsReplace = false;
	}

	void CViewerEditorHistory::DiscardTemporaryFiles()
	{
		for (const char* folder : { "ogf_viewer", "material_editor", "particle_editor" })
		{
			string_path path;
			const xr_string file = xr_string(folder) + "\\history.bin";
			FS.update_path(path, _app_data_root_, file.c_str());
			std::error_code error;
			std::filesystem::remove(path, error);
		}
	}
}
