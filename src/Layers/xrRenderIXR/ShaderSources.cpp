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
#include "ixr.h"
#include "ShaderSources.h"

namespace
{
	struct ShaderFile
	{
		u64 Checksum = 0;
		xr_hash_set<u64> Words;
		xr_vector<xr_string> Includes;
	};

	struct StageSource
	{
		u64 Checksum = 0;
		ShaderFile Own;
		// Its own text and the includes, which the stages that include them share
		xr_vector<const ShaderFile*> Files;
		xrSRWLock NamedLock;
		xr_hash_map<u64, bool> Named;
	};

	xrSRWLock SourcesLock;
	xrCriticalSection FilesGuard;
	xr_hash_map<xr_string, xr_unique_ptr<StageSource>> Sources;
	xr_hash_map<xr_string, xr_unique_ptr<ShaderFile>> Files;

	bool IsWordStart(char Symbol)
	{
		return Symbol == '_' || (Symbol >= 'a' && Symbol <= 'z') || (Symbol >= 'A' && Symbol <= 'Z');
	}

	bool IsWordPart(char Symbol)
	{
		return IsWordStart(Symbol) || (Symbol >= '0' && Symbol <= '9');
	}

	void AddWords(const char* Text, size_t Length, xr_hash_set<u64>& Words)
	{
		for (size_t Index = 0; Index < Length;)
		{
			const size_t First = Index;

			while (Index < Length && IsWordPart(Text[Index]))
			{
				++Index;
			}

			if (Index > First && IsWordStart(Text[First]))
			{
				Words.insert(ShaderSources::HashBytes(Text + First, Index - First));
			}

			Index += Index == First;
		}
	}

	void Read(const char* Text, size_t Length, ShaderFile& File)
	{
		File.Checksum = ShaderSources::HashBytes(Text, Length);
		AddWords(Text, Length, File.Words);
		const xr_string_view All(Text, Length);

		for (size_t Line = 0; Line < Length;)
		{
			const size_t End = std::min(All.find('\n', Line), Length);
			const xr_string_view View = All.substr(Line, End - Line);
			const size_t First = View.find_first_not_of(" \t");
			Line = End + 1;

			if (First == xr_string_view::npos || View[First] != '#' || View.find("include", First) == xr_string_view::npos)
			{
				continue;
			}

			const size_t Open = View.find('"');
			const size_t Close = Open == xr_string_view::npos ? Open : View.find('"', Open + 1);

			if (Close != xr_string_view::npos)
			{
				File.Includes.emplace_back(View.data() + Open + 1, u32(Close - Open - 1));
			}
		}
	}

	void AddIncludes(const ShaderFile& File, xr_vector<const ShaderFile*>& Result)
	{
		for (const xr_string& Name : File.Includes)
		{
			xr_unique_ptr<ShaderFile>& Included = Files[Name];

			if (!Included)
			{
				Included = xr_make_unique<ShaderFile>();

				if (IReader* Reader = ShaderSources::OpenInclude(Name.c_str()))
				{
					Read(static_cast<const char*>(Reader->pointer()), Reader->length(), *Included);
					FS.r_close(Reader);
				}
			}

			const ShaderFile* Added = Included.get();

			if (std::find(Result.begin(), Result.end(), Added) == Result.end())
			{
				Result.push_back(Added);
				AddIncludes(*Added, Result);
			}
		}
	}

	StageSource& FindSource(const char* Name, const char* Extension)
	{
		const xr_string Key = xr_string(Name) + Extension;
		{
			xrSRWLockGuard Guard(SourcesLock, true);

			if (const auto Found = Sources.find(Key); Found != Sources.end())
			{
				return *Found->second;
			}
		}

		xr_unique_ptr<StageSource> Source = xr_make_unique<StageSource>();
		string_path Path;
		string16 Entry = {};

		if (IReader* Reader = RImplementation.OpenShader(Path, Name, Extension, Entry))
		{
			Read(static_cast<const char*>(Reader->pointer()), Reader->length(), Source->Own);
			FS.r_close(Reader);
		}

		Source->Files.push_back(&Source->Own);
		{
			xrCriticalSectionGuard Guard(FilesGuard);
			AddIncludes(Source->Own, Source->Files);
		}

		Source->Checksum = ShaderSources::HashBytes(Entry, xr_strlen(Entry));

		for (const ShaderFile* File : Source->Files)
		{
			Source->Checksum = ShaderSources::HashBytes(&File->Checksum, sizeof(File->Checksum), Source->Checksum);
		}

		xrSRWLockGuard Guard(SourcesLock);
		return *Sources.emplace(Key, std::move(Source)).first->second;
	}

	bool IsNamed(StageSource& Source, u64 Word)
	{
		{
			xrSRWLockGuard Guard(Source.NamedLock, true);

			if (const auto Found = Source.Named.find(Word); Found != Source.Named.end())
			{
				return Found->second;
			}
		}

		const bool Is = std::any_of(Source.Files.begin(), Source.Files.end(), [Word](const ShaderFile* File) { return File->Words.contains(Word); });
		xrSRWLockGuard Guard(Source.NamedLock);
		return Source.Named[Word] = Is;
	}
}

u64 ShaderSources::HashBytes(const void* Data, size_t Size, u64 Hash)
{
	for (const u8 *Byte = static_cast<const u8*>(Data), *End = Byte + Size; Byte != End; ++Byte)
	{
		Hash = (Hash ^ *Byte) * 1099511628211ull;
	}

	return Hash;
}

u64 ShaderSources::HashDefines(const ShaderExternalMap& Defines, u64 Hash)
{
	xr_vector<xr_string> Parts;
	Parts.reserve(Defines.size());

	for (const auto& [Name, Value] : Defines)
	{
		Parts.push_back(Name + '=' + Value);
	}

	std::sort(Parts.begin(), Parts.end());

	for (const xr_string& Part : Parts)
	{
		Hash = HashBytes(Part.c_str(), Part.size() + 1, Hash);
	}

	return Hash;
}

ShaderExternalMap ShaderSources::Relevant(const char* Name, const char* Extension, const ShaderExternalMap& Defines)
{
	StageSource& Source = FindSource(Name, Extension);
	ShaderExternalMap Result;
	// A value may name another define
	xr_hash_set<u64> Values;

	for (const auto& [Define, Value] : Defines)
	{
		AddWords(Value.data(), Value.size(), Values);
	}

	for (const auto& [Define, Value] : Defines)
	{
		const u64 Word = HashBytes(Define.data(), Define.size());

		if (IsNamed(Source, Word) || Values.contains(Word))
		{
			Result[Define] = Value;
		}
	}

	return Result;
}

u64 ShaderSources::Checksum(const char* Name, const char* Extension)
{
	return FindSource(Name, Extension).Checksum;
}

void ShaderSources::Forget()
{
	xrSRWLockGuard Guard(SourcesLock);
	xrCriticalSectionGuard FilesLock(FilesGuard);
	Sources.clear();
	Files.clear();
}

IReader* ShaderSources::OpenInclude(const char* Name)
{
	string_path Path;
	RImplementation.ShaderPath(Path, Name);
	IReader* Reader = FS.r_open(_game_shaders_, Path);

	// Possibly in the shared folder or somewhere else
	if (!Reader)
	{
		Reader = FS.r_open(_game_shaders_, Name);
	}

	// An addon's shader names the engine's headers as they were before they moved into common\ (common.hlsli)
	if (!Reader)
	{
		xr_strconcat(Path, "common\\", Name);
		Reader = FS.r_open(_game_shaders_, Path);
	}

	return Reader;
}
