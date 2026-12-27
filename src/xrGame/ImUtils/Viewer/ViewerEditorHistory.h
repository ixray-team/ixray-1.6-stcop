#pragma once

namespace ImUtils::Viewer
{
	struct SViewerHistoryEntry
	{
		u64 Id = 0;
		u64 Offset = 0;
		char Label[32] = {};
	};

	class CViewerEditorHistory
	{
	public:
		static constexpr u32 WindowCapacity = 10;
		static constexpr u32 MaximumRecordBytes = 16u * 1024u * 1024u;

		bool Open(const char* path, bool temporary = true);
		bool Append(const char* label, const CMemoryWriter& state);
		bool Restore(u64 id, CMemoryWriter& state) const;
		bool SetCursor(u64 id);
		bool SaveAs(const char* path);
		void Discard();
		static void DiscardTemporaryFiles();
		bool CanUndo() const { return Cursor > 1; }
		bool CanRedo() const { return Cursor < NextId; }
		bool Undo(CMemoryWriter& state);
		bool Redo(CMemoryWriter& state);
		u64 CurrentId() const { return Cursor; }
		bool HasInitialState() const { return HasInitial; }
		const SViewerHistoryEntry* Entry(u32 index) const { return index < Entries.size() ? &Entries[index] : nullptr; }
		u32 EntryCount() const { return static_cast<u32>(Entries.size()); }
		const char* Path() const { return FilePath; }
		bool IsTemporary() const { return Temporary; }

	private:
		bool ReadRecord(const SViewerHistoryEntry& entry, CMemoryWriter* state) const;

		string_path FilePath = {};
		xr_vector<SViewerHistoryEntry> Entries;
		u64 NextId = 0;
		u64 Cursor = 0;
		bool HasInitial = false;
		bool NeedsReplace = false;
		bool Temporary = true;
	};
}
