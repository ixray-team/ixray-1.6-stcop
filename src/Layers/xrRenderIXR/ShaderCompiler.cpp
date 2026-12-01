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
#include "ShaderCompiler.h"
#include "ShaderInclude.h"
#include "DxcBridge.h"
#include <d3d11shader.h>
#include <d3d12shader.h>

namespace
{
	class DxcLibrary final
	{
	public:
		DxcLibrary()
		{
#ifdef IXR_WINDOWS
			// Keep the validator loaded until the compiler and its COM objects are released.
			Validator = SDL_LoadObject("dxil.dll");

			if (!Validator)
			{
				Msg("! dxil.dll is missing; using DXBC shaders instead of unsigned DXIL");
				return;
			}

			const char* LibraryName = "dxcompiler.dll";
#elif defined(IXR_APPLE_SERIES)
			const char* LibraryName = "libdxcompiler.dylib";
#else
			const char* LibraryName = "libdxcompiler.so";
#endif
			Module = SDL_LoadObject(LibraryName);
			const auto Create = Module ? SDL_LoadFunction(Module, "DxcCreateInstance") : nullptr;

			if (FAILED(DxcAPI::Create(Create, Utils, Compiler)))
			{
				Msg("! %s is missing or incompatible; DXIL shaders cannot be compiled", LibraryName);
			}
		}

		DxcLibrary(const DxcLibrary&) = delete;
		DxcLibrary& operator=(const DxcLibrary&) = delete;

		DxcObject Utils;
		DxcObject Compiler;

	private:
		SDL_SharedObject* Validator = nullptr;
		SDL_SharedObject* Module = nullptr;
	};

	DxcLibrary& Dxc()
	{
		// Never destroyed: a static destructor runs at process detach, after dxcompiler.dll has
		// already torn itself down, and releasing its objects then crashes.
		static DxcLibrary& Library = *new DxcLibrary;
		return Library;
	}

	// DXC is given one text with every include in its place
	void ExpandIncludes(xr_string_view Text, const xr_string& Name, xr_string& Out, xr_vector<xr_string>& Stack)
	{
		Stack.push_back(Name);
		xr_string Label = Name;
		std::replace(Label.begin(), Label.end(), '\\', '/');
		Out += "#line 1 \"" + Label + "\"\n";
		u32 Line = 0;

		for (size_t Cursor = 0, End = 0; Cursor < Text.size(); Cursor = End)
		{
			const size_t Break = Text.find('\n', Cursor);
			End = Break == xr_string_view::npos ? Text.size() : Break + 1;
			++Line;
			xr_string_view Word = Text.substr(Cursor, End - Cursor);
			const auto Trim = [&Word]() { Word.remove_prefix(std::min(Word.find_first_not_of(" \t"), Word.size())); };
			Trim();
			size_t Quote = xr_string_view::npos;

			if (Word.starts_with('#'))
			{
				Word.remove_prefix(1);
				Trim();
				Quote = Word.starts_with("include") ? Word.find('"') : xr_string_view::npos;
			}

			const size_t Close = Quote != xr_string_view::npos ? Word.find('"', Quote + 1) : xr_string_view::npos;

			if (Close != xr_string_view::npos)
			{
				const xr_string File(Word.data() + Quote + 1, Close - Quote - 1);

				if (std::find(Stack.begin(), Stack.end(), File) != Stack.end())
				{
					continue;
				}

				if (IReader* Reader = ShaderSources::OpenInclude(File.c_str()))
				{
					ExpandIncludes(xr_string_view(static_cast<const char*>(Reader->pointer()), Reader->length()), File, Out, Stack);
					FS.r_close(Reader);
					string32 Number;
					xr_sprintf(Number, "#line %u \"", Line + 1);
					Out += Number + Label + "\"\n";
					continue;
				}

				Msg("! Shader include '%s' not found (from '%s')", File.c_str(), Name.c_str());
			}

			Out.append(Text.substr(Cursor, End - Cursor));
		}

		if (Out.back() != '\n')
		{
			Out += '\n';
		}

		Stack.pop_back();
	}

	struct ContainerHeader
	{
		u32 Magic;
		u8 Hash[16];
		u16 Major;
		u16 Minor;
		u32 Size;
		u32 Parts;
	};

	bool IsDXIL(const u8* Code, size_t Size)
	{
		const ContainerHeader* Header = reinterpret_cast<const ContainerHeader*>(Code);

		if (Size < sizeof(ContainerHeader) || Header->Magic != 'CBXD' || Header->Parts > (Size - sizeof(ContainerHeader)) / sizeof(u32))
		{
			return false;
		}

		for (u32 Part = 0; Part < Header->Parts; ++Part)
		{
			const u32 Offset = reinterpret_cast<const u32*>(Code + sizeof(ContainerHeader))[Part];

			if (Offset <= Size - sizeof(u32) && *reinterpret_cast<const u32*>(Code + Offset) == 'LIXD')
			{
				return true;
			}
		}

		return false;
	}

	// The container's digest is zero where the validator did not sign it: D3D12 takes no such code
	bool IsUnsigned(const u8* Code, size_t Size)
	{
		const ContainerHeader* Header = reinterpret_cast<const ContainerHeader*>(Code);
		return IsDXIL(Code, Size) && std::all_of(std::begin(Header->Hash), std::end(Header->Hash), [](u8 Byte) { return !Byte; });
	}

	bool CompileDXIL(const char* Source, size_t Size, const char* Name, const RHIShaderMacro* Macros, const char* Entry, const char* Target, u32 Flags, xr_vector<u8>& Code, xr_string& Text)
	{
		DxcLibrary& Library = Dxc();

		if (!Library.Compiler.Get())
		{
			return false;
		}

		// A mesh stage came with 6.5
		const std::wstring ShaderTarget = std::wstring(1, wchar_t(Target[0])) + (Target[0] == 'm' ? L"s_6_5" : L"s_6_0");
		xr_vector<std::wstring> Arguments = { L"-E", std::wstring(Entry, Entry + xr_strlen(Entry)), L"-T", ShaderTarget, L"-HV", L"2018", L"-flegacy-resource-reservation" };

		if (Flags & RHI_SHADER_PACK_MATRIX_ROW_MAJOR)
		{
			Arguments.push_back(L"-Zpr");
		}

		if (Flags & RHI_SHADER_SKIP_OPTIMIZATION)
		{
			Arguments.push_back(L"-Od");
		}
		else if (Flags & RHI_SHADER_OPTIMIZATION_LEVEL3)
		{
			Arguments.push_back(L"-O3");
		}

		if (Flags & RHI_SHADER_DEBUG)
		{
			Arguments.push_back(L"-Zi");
			Arguments.push_back(L"-Qembed_debug");
		}

		for (const RHIShaderMacro* Macro = Macros; Macro && Macro->Name; ++Macro)
		{
			const xr_string Define = xr_string("-D") + Macro->Name + "=" + (Macro->Definition ? Macro->Definition : "1");
			Arguments.emplace_back(Define.begin(), Define.end());
		}

		xr_vector<const wchar_t*> Pointers;

		for (const std::wstring& Argument : Arguments)
		{
			Pointers.push_back(Argument.c_str());
		}

		xr_string Expanded;
		xr_vector<xr_string> Stack;
		ExpandIncludes(xr_string_view(Source, Size), Name, Expanded, Stack);
		DxcObject Made;
		DxcObject Errors;

		if (FAILED(DxcAPI::Compile(Library.Compiler, Expanded.data(), Expanded.size(), Pointers.data(), Pointers.size(), Made, Errors)))
		{
			if (Errors.Size() > 1)
			{
				Text.assign(static_cast<const char*>(Errors.Data()), Errors.Size());
			}

			return false;
		}

		const u8* Bytes = static_cast<const u8*>(Made.Data());

		if (IsUnsigned(Bytes, Made.Size()))
		{
			Msg("! DXC produced unsigned DXIL for '%s'; using DXBC instead. Check DXIL validator compatibility", Name);
			return false;
		}

		Code.assign(Bytes, Bytes + Made.Size());
		return true;
	}

	template <class TShader, class TBinding, class TSignature, class TReflection>
	bool Read(TReflection* Source, RHIShaderReflection& Reflection)
	{
		TShader Shader = {};

		if (FAILED(Source->GetDesc(&Shader)))
		{
			return false;
		}

		for (u32 Index = 0; Index < Shader.BoundResources; ++Index)
		{
			TBinding Desc = {};

			if (FAILED(Source->GetResourceBindingDesc(Index, &Desc)))
			{
				return false;
			}

			Reflection.Resources.push_back({ Desc.Name, ERHI_SHADER_RESOURCE_TYPE(Desc.Type), Desc.BindPoint, Desc.BindCount, ERHI_SRV_DIMENSION(Desc.Dimension), u32(Desc.ReturnType) });
		}

		for (u32 Index = 0; Index < Shader.InputParameters; ++Index)
		{
			TSignature Desc = {};

			if (FAILED(Source->GetInputParameterDesc(Index, &Desc)))
			{
				return false;
			}

			Reflection.Inputs.push_back({ Desc.SemanticName, u32(Desc.SystemValueType) });
		}

		return true;
	}
}

bool ShaderCompiler::UsesDXIL(char Stage)
{
	const char* Plain = getenv("IXR_DXBC_STAGES");
	return GRHI->APILevel == ERHI_API_LAYER::D3D12 && !Core.ParamsData.test(ECoreParams::dxbc) && !(Stage && Plain && strchr(Plain, Stage));
}

bool ShaderCompiler::Compile(const char* Source, size_t Size, const char* Name, const RHIShaderMacro* Macros, const char* Entry, const char* Target, u32 Flags, xr_vector<u8>& Code, xr_string& Text)
{
	if (UsesDXIL(Target[0]))
	{
		const bool IsMade = CompileDXIL(Source, Size, Name, Macros, Entry, Target, Flags, Code, Text);

		if (IsMade || !Text.empty())
		{
			return IsMade;
		}
	}

	xr_vector<D3D_SHADER_MACRO> Defines;

	for (const RHIShaderMacro* Macro = Macros; Macro && Macro->Name; ++Macro)
	{
		Defines.push_back({ Macro->Name, Macro->Definition });
	}

	Defines.push_back({ nullptr, nullptr });
	ShaderInclude Include;
	ID3DBlob* Made = nullptr;
	ID3DBlob* Errors = nullptr;
	const HRESULT Result = D3DCompile(Source, Size, Name, Defines.data(), &Include, Entry, Target, Flags, 0, &Made, &Errors);

	if (Errors)
	{
		Text = static_cast<const char*>(Errors->GetBufferPointer());
	}

	const bool IsMade = SUCCEEDED(Result) && Made;

	if (IsMade)
	{
		const u8* Bytes = static_cast<const u8*>(Made->GetBufferPointer());
		Code.assign(Bytes, Bytes + Made->GetBufferSize());
	}

	_RELEASE(Made);
	_RELEASE(Errors);
	return IsMade;
}

bool ShaderCompiler::Reflect(const xr_vector<u8>& Code, RHIShaderReflection& Reflection)
{
	bool IsRead = false;

	if (IsDXIL(Code.data(), Code.size()))
	{
		const auto& Interface = __uuidof(ID3D12ShaderReflection);
		ID3D12ShaderReflection* Source = nullptr;

		if (Dxc().Utils.Get() && SUCCEEDED(DxcAPI::Reflect(Dxc().Utils, Code.data(), Code.size(), &Interface, reinterpret_cast<void**>(&Source))))
		{
			IsRead = Read<D3D12_SHADER_DESC, D3D12_SHADER_INPUT_BIND_DESC, D3D12_SIGNATURE_PARAMETER_DESC>(Source, Reflection);
		}

		_RELEASE(Source);
	}
	else
	{
		ID3D11ShaderReflection* Source = nullptr;

		if (SUCCEEDED(D3DReflect(Code.data(), Code.size(), __uuidof(ID3D11ShaderReflection), reinterpret_cast<void**>(&Source))))
		{
			IsRead = Read<D3D11_SHADER_DESC, D3D11_SHADER_INPUT_BIND_DESC, D3D11_SIGNATURE_PARAMETER_DESC>(Source, Reflection);
		}

		_RELEASE(Source);
	}

	return IsRead;
}

bool ShaderCompiler::Disassemble(const xr_vector<u8>& Code, xr_string& Text)
{
	ID3DBlob* Made = nullptr;
	const bool IsMade = SUCCEEDED(D3DDisassemble(Code.data(), Code.size(), 0, nullptr, &Made)) && Made;

	if (IsMade)
	{
		Text.assign(static_cast<const char*>(Made->GetBufferPointer()), Made->GetBufferSize());
	}

	_RELEASE(Made);
	return IsMade;
}
