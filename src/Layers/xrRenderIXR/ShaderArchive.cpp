/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#include "stdafx.h"
#include "ShaderArchive.h"
#include "ShaderSources.h"
#include "../../xrCore/compression/lzo/lzo_compressor.h"
#include <lzo/lzo1x.h>

namespace
{
	constexpr u32 ArchiveMagic = 0x41485349;
	constexpr u32 ArchiveVersion = 1;
	// The player's file holds what every edit of a shader made: past this it starts anew
	constexpr size_t PlayerLimit = 256u << 20;
	constexpr u32 CodeLimit = 64u << 20;

	struct RecordHeader
	{
		u64 Key;
		u64 Hash;
		u32 Size;
		u32 Packed; // 0: the key alone, of a code that another record holds
	};

	struct PackedCode
	{
		const u8* Data;
		u32 Size;
		u32 Packed;
	};

	xrSRWLock ArchiveLock;
	xr_hash_map<u64, u64> Keys;
	xr_hash_map<u64, PackedCode> Codes;
	// The shipped file stays open and is read where it lies; the player's is appended to, and read whole before that
	IReader* Shipped = nullptr;
	xr_vector<u8> Player;
	xr_vector<xr_vector<u8>> Added;

	struct FileCloser
	{
		void operator()(FILE* File) const { fclose(File); }
	};

	std::unique_ptr<FILE, FileCloser> Written;

	// What a shipping build asked for: the file keeps no more
	ShaderArchive::EMode OpenMode = ShaderArchive::EMode::Memory;
	string_path WrittenPath;
	xrCriticalSection UsedGuard;
	xr_hash_set<u64> Used;

	void Use(u64 Hash)
	{
		if (OpenMode == ShaderArchive::EMode::Shipping)
		{
			xrCriticalSectionGuard Guard(UsedGuard);
			Used.insert(Hash);
		}
	}

	void ArchivePath(string_path& Path, const char* Root, const char* Folder, const char* Kind)
	{
		string_path Name;
		xr_sprintf(Name, "%s%s.bin", Folder, Kind);
		FS.update_path(Path, Root, Name);
	}

	// returns the bytes of whole records: one that was not written whole ends the file
	size_t Read(const u8* Data, size_t Size)
	{
		u32 Head[2] = {};

		if (Size >= sizeof(Head))
		{
			CopyMemory(Head, Data, sizeof(Head));
		}

		if (Head[0] != ArchiveMagic || Head[1] != ArchiveVersion)
		{
			return 0;
		}

		size_t Place = sizeof(Head);

		while (Size - Place >= sizeof(RecordHeader))
		{
			RecordHeader Record;
			CopyMemory(&Record, Data + Place, sizeof(Record));
			const size_t Next = Place + sizeof(Record);

			if (Record.Size > CodeLimit || Record.Packed > Size - Next)
			{
				break;
			}

			if (Record.Packed)
			{
				Codes[Record.Hash] = { Data + Next, Record.Size, Record.Packed };
			}

			Keys[Record.Key] = Record.Hash;
			Place = Next + Record.Packed;
		}

		return Place;
	}

	void ReadWhole(const char* Path, xr_vector<u8>& Bytes)
	{
		if (IReader* Reader = FS.exist(Path) ? FS.r_open(Path) : nullptr)
		{
			const u8* Data = static_cast<const u8*>(Reader->pointer());
			Bytes.assign(Data, Data + Reader->length());
			FS.r_close(Reader);
		}

		Bytes.resize(Read(Bytes.data(), Bytes.size()));
	}

	void Append(const RecordHeader& Record, const u8* Data)
	{
		if (Written)
		{
			fwrite(&Record, sizeof(Record), 1, Written.get());
			fwrite(Data, 1, Record.Packed, Written.get());
			fflush(Written.get());
		}
	}

	// A file of words: for every variant its name, how many codes its last build asked for, and their hashes
	void KeepOthers(u64 Variant)
	{
		string_path Path;
		xr_strconcat(Path, WrittenPath, ".used");
		xr_vector<u64> Words = { Variant, Used.size() };
		Words.insert(Words.end(), Used.begin(), Used.end());

		if (IReader* Reader = FS.exist(Path) ? FS.r_open(Path) : nullptr)
		{
			xr_vector<u64> Old(size_t(Reader->length()) / sizeof(u64));
			Reader->r(Old.data(), Old.size() * sizeof(u64));
			FS.r_close(Reader);

			for (size_t Place = 0; Old.size() - Place >= 2 && Old[Place + 1] <= Old.size() - Place - 2;)
			{
				const auto First = Old.begin() + Place;
				const auto Last = First + 2 + size_t(First[1]);

				if (First[0] != Variant)
				{
					Words.insert(Words.end(), First, Last);
					Used.insert(First + 2, Last);
				}

				Place = size_t(Last - Old.begin());
			}
		}

		if (IWriter* Writer = FS.w_open(Path))
		{
			Writer->w(Words.data(), u32(Words.size() * sizeof(u64)));
			FS.w_close(Writer);
		}
	}
}

void ShaderArchive::Mount()
{
	if (!FS.path_exist(Folder))
	{
		FS.append_path(Folder, FS.get_path("$game_shaders$")->m_Path, "cache\\", false);
	}
}

void ShaderArchive::Open(const char* Kind, EMode Mode)
{
	xrSRWLockGuard Guard(ArchiveLock);
	Written.reset();
	Keys.clear();
	Codes.clear();
	Added.clear();
	Used.clear();
	Player.clear();
	OpenMode = Mode;

	if (Shipped)
	{
		FS.r_close(Shipped);
	}

	if (Mode == EMode::Memory)
	{
		return;
	}

	Mount();
	string_path ShippedPath;
	ArchivePath(ShippedPath, Folder, "", Kind);

	if (Mode == EMode::Shipping)
	{
		xr_strcpy(WrittenPath, ShippedPath);
	}
	else
	{
		ArchivePath(WrittenPath, "$app_data_root$", "shaders_cache\\", Kind);
		Shipped = FS.exist(ShippedPath) ? FS.r_open(ShippedPath) : nullptr;

		if (Shipped)
		{
			Read(static_cast<const u8*>(Shipped->pointer()), Shipped->length());
		}

		if (FS.exist(WrittenPath) && FS.file_length(WrittenPath) > PlayerLimit)
		{
			FS.file_delete(WrittenPath);
		}
	}

	ReadWhole(WrittenPath, Player);

	// Written again up to where its last whole record ends; what follows is appended
	const u32 Head[] = { ArchiveMagic, ArchiveVersion };

	if (IWriter* Writer = FS.w_open(WrittenPath))
	{
		Writer->w(Player.empty() ? static_cast<const void*>(Head) : Player.data(), u32(Player.empty() ? sizeof(Head) : Player.size()));
		FS.w_close(Writer);
		Written.reset(fopen(WrittenPath, "ab"));
	}
}

void ShaderArchive::Finish(u64 Variant)
{
	xrSRWLockGuard Guard(ArchiveLock);
	Written.reset();
	KeepOthers(Variant);
	IWriter* Writer = FS.w_open(WrittenPath);

	if (!Writer)
	{
		return;
	}

	const u32 Head[] = { ArchiveMagic, ArchiveVersion };
	Writer->w(Head, sizeof(Head));
	xr_hash_set<u64> IsWritten;

	for (const auto& [Key, Hash] : Keys)
	{
		const auto Code = Codes.find(Hash);

		if (Code == Codes.end() || !Used.contains(Hash))
		{
			continue;
		}

		const bool IsFirst = IsWritten.insert(Hash).second;
		const RecordHeader Record = { Key, Hash, IsFirst ? Code->second.Size : 0, IsFirst ? Code->second.Packed : 0 };
		Writer->w(&Record, sizeof(Record));

		if (IsFirst)
		{
			Writer->w(Code->second.Data, Record.Packed);
		}
	}

	FS.w_close(Writer);
}

bool ShaderArchive::Find(u64 Key, u64& Hash)
{
	xrSRWLockGuard Guard(ArchiveLock, true);
	const auto Found = Keys.find(Key);

	if (Found == Keys.end() || !Codes.contains(Found->second))
	{
		return false;
	}

	Hash = Found->second;
	Use(Hash);
	return true;
}

bool ShaderArchive::Load(u64 Hash, xr_vector<u8>& Code)
{
	PackedCode Packed;
	{
		xrSRWLockGuard Guard(ArchiveLock, true);
		const auto Item = Codes.find(Hash);

		if (Item == Codes.end())
		{
			return false;
		}

		Packed = Item->second;
	}

	Code.resize(Packed.Size);
	lzo_uint Size = Packed.Size;
	const int Result = lzo_decompress_dict(Packed.Data, Packed.Packed, Code.data(), &Size, nullptr, nullptr, 0);
	return Result == LZO_E_OK && Size == Packed.Size && ShaderSources::HashBytes(Code.data(), Code.size()) == Hash;
}

u64 ShaderArchive::Store(u64 Key, const void* Code, size_t Size)
{
	RecordHeader Record = { Key, ShaderSources::HashBytes(Code, Size), u32(Size), 0 };
	{
		xrSRWLockGuard Guard(ArchiveLock, true);

		if (const auto Found = Codes.find(Record.Hash); Found != Codes.end() && Found->second.Size == Size)
		{
			Record.Size = 0;
		}
	}

	xr_vector<u8> Packed;

	if (Record.Size)
	{
		xr_vector<u8> Work(LZO1X_999_MEM_COMPRESS);
		Packed.resize(Record.Size + Record.Size / 16 + 64 + 3);
		lzo_uint PackedSize = Packed.size();
		lzo_compress_dict(static_cast<const u8*>(Code), Record.Size, Packed.data(), &PackedSize, Work.data(), nullptr, 0);
		Packed.resize(PackedSize);
		Record.Packed = u32(PackedSize);
	}

	xrSRWLockGuard Guard(ArchiveLock);

	if (Record.Size)
	{
		Codes[Record.Hash] = { Packed.data(), Record.Size, Record.Packed };
	}

	Keys[Key] = Record.Hash;
	Use(Record.Hash);
	Append(Record, Packed.data());

	if (Record.Size)
	{
		Added.push_back(std::move(Packed));
	}

	return Record.Hash;
}

bool ShaderArchive::Alias(u64 Key, u64 Of)
{
	xrSRWLockGuard Guard(ArchiveLock);
	const auto Found = Keys.find(Of);

	if (Found == Keys.end() || !Codes.contains(Found->second))
	{
		return false;
	}

	const RecordHeader Record = { Key, Found->second, 0, 0 };
	Keys[Key] = Record.Hash;
	Append(Record, nullptr);
	return true;
}

void ShaderArchive::Log()
{
	xrSRWLockGuard Guard(ArchiveLock, true);
	u64 Size = 0, Packed = 0;

	for (const auto& [Hash, Code] : Codes)
	{
		Size += Code.Size;
		Packed += Code.Packed;
	}

	Msg("* shader archive: %u permutations of %u shaders, %llu KB packed to %llu KB", u32(Keys.size()), u32(Codes.size()), Size >> 10, Packed >> 10);
}
