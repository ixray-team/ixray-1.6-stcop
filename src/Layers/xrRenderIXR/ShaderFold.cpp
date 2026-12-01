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
#include "ShaderFold.h"
#include "ShaderSources.h"

#ifdef IXR_WINDOWS
#include "ShaderInclude.h"
#endif

namespace
{
	struct Declaration
	{
		xr_string_view Text;
		xr_vector<xr_string_view> Words;
		// The one name a function body declares; empty: any word of the text may be what it declares
		xr_string_view Function;
	};

	bool IsWordStart(char Symbol)
	{
		return Symbol == '_' || (Symbol >= 'a' && Symbol <= 'z') || (Symbol >= 'A' && Symbol <= 'Z');
	}

	bool IsWordPart(char Symbol)
	{
		return IsWordStart(Symbol) || (Symbol >= '0' && Symbol <= '9');
	}

	bool IsSpace(char Symbol)
	{
		return Symbol == ' ' || Symbol == '\t' || Symbol == '\r' || Symbol == '\n';
	}

	void FindWords(xr_string_view Text, xr_vector<xr_string_view>& Words)
	{
		for (size_t Index = 0; Index < Text.size();)
		{
			const size_t First = Index;

			while (Index < Text.size() && IsWordPart(Text[Index]))
			{
				++Index;
			}

			if (Index > First && IsWordStart(Text[First]))
			{
				Words.push_back(Text.substr(First, Index - First));
			}

			Index += Index == First;
		}
	}

	// Comments and line marks go, every run of spaces becomes one; what is left of the directives (pragmas) is returned
	// apart: it holds for all of the text
	xr_string Clean(xr_string_view Text, xr_string& Pragmas)
	{
		xr_string Result;
		Result.reserve(Text.size());
		bool IsLineStart = true;

		for (size_t Index = 0; Index < Text.size();)
		{
			const char Symbol = Text[Index];
			const xr_string_view Rest = Text.substr(Index);

			if (IsLineStart && Symbol == '#')
			{
				const size_t End = std::min(Text.find('\n', Index), Text.size());
				const xr_string_view Line = Text.substr(Index, End - Index);

				if (!Line.starts_with("#line"))
				{
					Pragmas.append(Line.data(), Line.size());
					Pragmas += '\n';
				}

				Index = End;
				continue;
			}

			if (Rest.starts_with("//"))
			{
				Index = std::min(Text.find('\n', Index), Text.size());
				continue;
			}

			if (Rest.starts_with("/*"))
			{
				const size_t End = Text.find("*/", Index + 2);
				Index = End == xr_string_view::npos ? Text.size() : End + 2;
				continue;
			}

			if (IsSpace(Symbol))
			{
				IsLineStart |= Symbol == '\n';
				++Index;

				if (!Result.empty() && Result.back() != ' ')
				{
					Result += ' ';
				}

				continue;
			}

			IsLineStart = false;

			if (Symbol == '"')
			{
				const size_t End = Text.find('"', Index + 1);
				const size_t Next = End == xr_string_view::npos ? Text.size() : End + 1;
				Result.append(Text.data() + Index, Next - Index);
				Index = Next;
				continue;
			}

			Result += Symbol;
			++Index;
		}

		return Result;
	}

	// The name before the first parenthesis of what stands before a body, past the attributes in front of it
	xr_string_view FunctionName(xr_string_view Head)
	{
		size_t First = 0;

		while (First < Head.size() && (Head[First] == ' ' || Head[First] == '['))
		{
			const size_t Close = Head[First] == '[' ? Head.find(']', First) : First;

			if (Close == xr_string_view::npos)
			{
				return {};
			}

			First = Close + 1;
		}

		const size_t Open = Head.find('(', First);

		if (Open == xr_string_view::npos || Head.substr(First, Open - First).find_first_of("=:[") != xr_string_view::npos)
		{
			return {};
		}

		size_t End = Open;

		while (End > First && Head[End - 1] == ' ')
		{
			--End;
		}

		size_t Begin = End;

		while (Begin > First && IsWordPart(Head[Begin - 1]))
		{
			--Begin;
		}

		return Head.substr(Begin, End - Begin);
	}

	// Text split at the end of every declaration of the outermost level; false: the text is not understood
	bool Split(xr_string_view Text, xr_vector<Declaration>& Declarations)
	{
		size_t First = 0;
		size_t Body = xr_string_view::npos;
		int Depth = 0;

		for (size_t Index = 0; Index < Text.size(); ++Index)
		{
			const char Symbol = Text[Index];

			if (Symbol == '"')
			{
				Index = std::min(Text.find('"', Index + 1), Text.size());
				continue;
			}

			if (Symbol == '{' || Symbol == '(' || Symbol == '[')
			{
				Body = Symbol == '{' && Depth == 0 && Body == xr_string_view::npos ? Index : Body;
				++Depth;
				continue;
			}

			const bool IsClosed = Symbol == '}' || Symbol == ')' || Symbol == ']';

			if (IsClosed && --Depth < 0)
			{
				return false;
			}

			if (Depth != 0 || (Symbol != '}' && Symbol != ';'))
			{
				continue;
			}

			const xr_string_view Head = Text.substr(First, (Body == xr_string_view::npos ? Index : Body) - First);
			const xr_string_view Function = Symbol == '}' ? FunctionName(Head) : xr_string_view();

			// A body that is no function's (a structure, the values of an array) goes on to its semicolon; a constant
			// block may have none, and is then one declaration with what follows it, which only keeps more
			if (Symbol == '}' && Function.empty())
			{
				continue;
			}

			Declaration& Item = Declarations.emplace_back();
			Item.Text = Text.substr(First, Index + 1 - First);
			Item.Function = Function;
			FindWords(Item.Text, Item.Words);
			First = Index + 1;
			Body = xr_string_view::npos;
		}

		return Depth == 0 && Text.substr(First).find_first_not_of(' ') == xr_string_view::npos;
	}

	u64 ReachedHash(xr_string_view Preprocessed, xr_string_view Entry)
	{
		xr_string Pragmas;
		const xr_string Text = Clean(Preprocessed, Pragmas);
		xr_vector<Declaration> Declarations;

		if (!Split(Text, Declarations))
		{
			return 0;
		}

		xr_hash_map<xr_string_view, xr_vector<u32>> Declared;

		for (u32 Index = 0; Index < u32(Declarations.size()); ++Index)
		{
			const Declaration& Item = Declarations[Index];

			if (!Item.Function.empty())
			{
				Declared[Item.Function].push_back(Index);
				continue;
			}

			for (const xr_string_view Word : Item.Words)
			{
				Declared[Word].push_back(Index);
			}
		}

		if (!Declared.contains(Entry))
		{
			return 0;
		}

		xr_vector<u8> IsReached(Declarations.size(), 0);
		xr_hash_set<xr_string_view> Seen = { Entry };
		xr_vector<xr_string_view> Queue = { Entry };

		while (!Queue.empty())
		{
			const auto Found = Declared.find(Queue.back());
			Queue.pop_back();

			if (Found == Declared.end())
			{
				continue;
			}

			for (const u32 Index : Found->second)
			{
				if (IsReached[Index])
				{
					continue;
				}

				IsReached[Index] = 1;

				for (const xr_string_view Word : Declarations[Index].Words)
				{
					if (Seen.insert(Word).second)
					{
						Queue.push_back(Word);
					}
				}
			}
		}

		u64 Hash = ShaderSources::HashBytes(Pragmas.data(), Pragmas.size());

		for (u32 Index = 0; Index < u32(Declarations.size()); ++Index)
		{
			if (IsReached[Index])
			{
				Hash = ShaderSources::HashBytes(Declarations[Index].Text.data(), Declarations[Index].Text.size(), Hash);
			}
		}

		return Hash ? Hash : 1;
	}
}

u64 ShaderFold::Key(const char* Source, size_t Size, const char* Name, const RHIShaderMacro* Defines, const char* Entry, bool IsDXIL)
{
#ifdef IXR_WINDOWS
	xr_vector<D3D_SHADER_MACRO> Macros;

	for (const RHIShaderMacro* Define = Defines; Define && Define->Name; ++Define)
	{
		Macros.push_back({ Define->Name, Define->Definition });
	}

	// What the compiler itself defines, as far as the shaders ask
	if (IsDXIL)
	{
		Macros.push_back({ "__hlsl_dx_compiler", "1" });
		Macros.push_back({ "__HLSL_VERSION", "2018" });
	}

	Macros.push_back({ "__SHADER_TARGET_MAJOR", IsDXIL ? "6" : "5" });
	Macros.push_back({ "__SHADER_TARGET_MINOR", "0" });
	Macros.push_back({ nullptr, nullptr });

	ShaderInclude Includer;
	ID3DBlob* Text = nullptr;
	ID3DBlob* Errors = nullptr;
	const HRESULT Result = D3DPreprocess(Source, Size, Name, Macros.data(), &Includer, &Text, &Errors);
	u64 Hash = 0;

	if (SUCCEEDED(Result) && Text)
	{
		const char* First = static_cast<const char*>(Text->GetBufferPointer());
		Hash = ReachedHash(xr_string_view(First, strnlen(First, Text->GetBufferSize())), Entry);
	}

	_RELEASE(Text);
	_RELEASE(Errors);
	return Hash;
#else
	(void)Source, (void)Size, (void)Name, (void)Defines, (void)Entry, (void)IsDXIL;
	return 0;
#endif
}
