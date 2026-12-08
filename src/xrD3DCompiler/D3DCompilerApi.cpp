// D3DCompile for Linux: forwards to d3dcompiler_47.dll loaded with PeImage.
// The DLL is looked up next to the executable or at $IXR_D3DCOMPILER_DLL.
// Based on trumank/libd3dcompiler, Copyright (c) 2026 Truman Kilen, MIT License (see LICENSE).
#include "PeImage.h"
#include "ShaderReflection.h"
#include "ThreadEnvironment.h"
#include "Win32Abi.h"

#include <d3dcompiler.h>

#include <unistd.h>

#include <atomic>
#include <cstdlib>
#include <cstring>
#include <mutex>
#include <string>
#include <vector>

#define XRD3DCOMPILER_API extern "C" __attribute__((visibility("default")))

namespace
{
// COM object created by the DLL: vtable entries use the Win64 calling convention
struct Win64Blob
{
	struct Vtable
	{
		WIN64API HRESULT (*QueryInterface)(Win64Blob*, const void*, void**);
		WIN64API ULONG (*AddRef)(Win64Blob*);
		WIN64API ULONG (*Release)(Win64Blob*);
		WIN64API void* (*GetBufferPointer)(Win64Blob*);
		WIN64API SIZE_T (*GetBufferSize)(Win64Blob*);
	};
	const Vtable* Methods;
};

// ID3DInclude as the DLL calls it, forwarding to the caller's (native ABI) ID3DInclude
struct Win64Include
{
	struct Vtable
	{
		WIN64API HRESULT (*Open)(Win64Include*, D3D_INCLUDE_TYPE, LPCSTR, LPCVOID, LPCVOID*, UINT*);
		WIN64API HRESULT (*Close)(Win64Include*, LPCVOID);
	};
	const Vtable* Methods;
	ID3DInclude* Target;
};

WIN64API HRESULT IncludeOpen(Win64Include* Self, D3D_INCLUDE_TYPE Type, LPCSTR Name, LPCVOID Parent, LPCVOID* Data, UINT* Bytes)
{
	return Self->Target->Open(Type, Name, Parent, Data, Bytes);
}

WIN64API HRESULT IncludeClose(Win64Include* Self, LPCVOID Data)
{
	return Self->Target->Close(Data);
}

const Win64Include::Vtable IncludeMethods = {IncludeOpen, IncludeClose};

// Blob handed to the engine: owns a copy of the DLL's data, so no Win64 COM object leaks out
class Blob final : public ID3DBlob
{
public:
	Blob(const void* Data, size_t Size)
		: Bytes(static_cast<const unsigned char*>(Data), static_cast<const unsigned char*>(Data) + Size)
	{
	}

	explicit Blob(size_t Size)
		: Bytes(Size)
	{
	}

	HRESULT STDMETHODCALLTYPE QueryInterface(REFIID Id, void** Object) override
	{
		// IUnknown {00000000-0000-0000-C000-000000000046}, ID3D10Blob {8BA5FB08-5195-40e2-AC58-0D989C3A0102}
		static const unsigned char Unknown[16] = {0, 0, 0, 0, 0, 0, 0, 0, 0xc0, 0, 0, 0, 0, 0, 0, 0x46};
		static const unsigned char BlobId[16] = {0x08, 0xfb, 0xa5, 0x8b, 0x95, 0x51, 0xe2, 0x40, 0xac, 0x58, 0x0d, 0x98, 0x9c, 0x3a, 0x01, 0x02};
		if (Object == nullptr)
		{
			return E_POINTER;
		}
		if (memcmp(&Id, Unknown, 16) == 0 || memcmp(&Id, BlobId, 16) == 0)
		{
			AddRef();
			*Object = this;
			return S_OK;
		}
		*Object = nullptr;
		return E_NOINTERFACE;
	}

	ULONG STDMETHODCALLTYPE AddRef() override
	{
		return ++References;
	}

	ULONG STDMETHODCALLTYPE Release() override
	{
		const ULONG Count = --References;
		if (Count == 0)
		{
			delete this;
		}
		return Count;
	}

	LPVOID STDMETHODCALLTYPE GetBufferPointer() override
	{
		return Bytes.data();
	}

	SIZE_T STDMETHODCALLTYPE GetBufferSize() override
	{
		return Bytes.size();
	}

private:
	std::vector<unsigned char> Bytes;
	std::atomic<ULONG> References = 1;
};

// Copy a DLL blob into a Blob and release the original
ID3DBlob* TakeBlob(Win64Blob* Source)
{
	if (Source == nullptr)
	{
		return nullptr;
	}
	ID3DBlob* Result = new Blob(Source->Methods->GetBufferPointer(Source), Source->Methods->GetBufferSize(Source));
	Source->Methods->Release(Source);
	return Result;
}

ID3DBlob* MessageBlob(const std::string& Text)
{
	return new Blob(Text.c_str(), Text.size() + 1);
}

using CompileFunction = WIN64API HRESULT (*)(LPCVOID, SIZE_T, LPCSTR, const D3D_SHADER_MACRO*, Win64Include*, LPCSTR, LPCSTR, UINT, UINT, Win64Blob**, Win64Blob**);
using ReflectFunction = WIN64API HRESULT (*)(LPCVOID, SIZE_T, const IID*, void**);
using SignatureFunction = WIN64API HRESULT (*)(LPCVOID, SIZE_T, Win64Blob**);
using DisassembleFunction = WIN64API HRESULT (*)(LPCVOID, SIZE_T, UINT, LPCSTR, Win64Blob**);

struct Compiler
{
	PeImage Image;
	CompileFunction Compile = nullptr;
	ReflectFunction Reflect = nullptr;
	SignatureFunction GetInputSignatureBlob = nullptr;
	DisassembleFunction Disassemble = nullptr;
	std::string Error;
};

std::string DllPath()
{
	if (const char* Path = getenv("IXR_D3DCOMPILER_DLL"); Path != nullptr && Path[0] != 0)
	{
		return Path;
	}
	char Executable[4096];
	const ssize_t Length = readlink("/proc/self/exe", Executable, sizeof(Executable) - 1);
	if (Length <= 0)
	{
		return "d3dcompiler_47.dll";
	}
	std::string Path(Executable, size_t(Length));
	return Path.substr(0, Path.rfind('/') + 1) + "d3dcompiler_47.dll";
}

Compiler& GetCompiler()
{
	static Compiler Instance;
	static std::once_flag Loaded;
	std::call_once(Loaded, []()
				   {
			const std::string Path = DllPath();
			std::string Error;
			if (!Instance.Image.Load(Path, Error))
			{
				Instance.Error = "d3dcompiler_47.dll: " + Error + ". Put the 64-bit d3dcompiler_47.dll from Windows next to xrEngine "
					"or set IXR_D3DCOMPILER_DLL (tried " + Path + ")";
				return;
			}
			Instance.Compile = reinterpret_cast<CompileFunction>(Instance.Image.FindExport("D3DCompile"));
			if (Instance.Compile == nullptr)
			{
				Instance.Error = "d3dcompiler_47.dll: D3DCompile is not exported by " + Path;
			}
			Instance.Reflect = reinterpret_cast<ReflectFunction>(Instance.Image.FindExport("D3DReflect"));
			Instance.GetInputSignatureBlob = reinterpret_cast<SignatureFunction>(Instance.Image.FindExport("D3DGetInputSignatureBlob"));
			Instance.Disassemble = reinterpret_cast<DisassembleFunction>(Instance.Image.FindExport("D3DDisassemble")); });
	return Instance;
}
} // namespace

XRD3DCOMPILER_API HRESULT WINAPI D3DCompile(const void* Data, SIZE_T DataSize, const char* FileName, const D3D_SHADER_MACRO* Defines, ID3DInclude* Include, const char* EntryPoint, const char* Target, UINT Flags1, UINT Flags2, ID3DBlob** Code, ID3DBlob** Errors)
{
	if (Code != nullptr)
	{
		*Code = nullptr;
	}
	if (Errors != nullptr)
	{
		*Errors = nullptr;
	}

	Compiler& Instance = GetCompiler();
	if (Instance.Compile == nullptr)
	{
		if (Errors != nullptr)
		{
			*Errors = MessageBlob(Instance.Error);
		}
		return E_FAIL;
	}

	// D3D_COMPILE_STANDARD_FILE_INCLUDE ((ID3DInclude*)1) is passed through as is
	Win64Include IncludeAdapter = {&IncludeMethods, Include};
	Win64Include* DllInclude = reinterpret_cast<Win64Include*>(Include);
	if (Include != nullptr && uintptr_t(Include) != 1)
	{
		DllInclude = &IncludeAdapter;
	}

	Win64Blob* DllCode = nullptr;
	Win64Blob* DllErrors = nullptr;
	ThreadEnvironment::Enter();
	const HRESULT Result = Instance.Compile(Data, DataSize, FileName, Defines, DllInclude, EntryPoint, Target, Flags1, Flags2, &DllCode, &DllErrors);

	ID3DBlob* CodeBlob = TakeBlob(DllCode);
	ID3DBlob* ErrorBlob = TakeBlob(DllErrors);
	if (Code != nullptr)
	{
		*Code = CodeBlob;
	}
	else if (CodeBlob != nullptr)
	{
		CodeBlob->Release();
	}
	if (Errors != nullptr)
	{
		*Errors = ErrorBlob;
	}
	else if (ErrorBlob != nullptr)
	{
		ErrorBlob->Release();
	}
	return Result;
}

// Blob outputs of the DLL functions below: copied into native blobs, nullptr when the DLL is missing
static HRESULT ReturnBlob(HRESULT Result, Win64Blob* DllBlob, ID3DBlob** Out)
{
	ID3DBlob* Native = TakeBlob(DllBlob);
	if (Out != nullptr)
	{
		*Out = Native;
	}
	else if (Native != nullptr)
	{
		Native->Release();
	}
	return Result;
}

// Needs no DLL: an empty native blob of the requested size
XRD3DCOMPILER_API HRESULT WINAPI D3DCreateBlob(SIZE_T Size, ID3DBlob** Out)
{
	if (Out == nullptr)
	{
		return E_INVALIDARG;
	}
	*Out = new Blob(Size);
	return S_OK;
}

XRD3DCOMPILER_API HRESULT WINAPI D3DReflect(const void* Data, SIZE_T DataSize, REFIID Id, void** Reflector)
{
	if (Reflector == nullptr)
	{
		return E_INVALIDARG;
	}
	*Reflector = nullptr;

	Compiler& Instance = GetCompiler();
	if (Instance.Reflect == nullptr)
	{
		return E_FAIL;
	}

	// The DLL only creates ID3D11ShaderReflection, which is the one interface the wrapper implements
	void* DllReflector = nullptr;
	ThreadEnvironment::Enter();
	const HRESULT Result = Instance.Reflect(Data, DataSize, &Id, &DllReflector);
	if (FAILED(Result))
	{
		return Result;
	}
	*Reflector = ShaderReflection::Wrap(DllReflector);
	return Result;
}

XRD3DCOMPILER_API HRESULT WINAPI D3DGetInputSignatureBlob(const void* Data, SIZE_T DataSize, ID3DBlob** Blob)
{
	if (Blob != nullptr)
	{
		*Blob = nullptr;
	}

	Compiler& Instance = GetCompiler();
	if (Instance.GetInputSignatureBlob == nullptr)
	{
		return E_FAIL;
	}

	Win64Blob* DllBlob = nullptr;
	ThreadEnvironment::Enter();
	const HRESULT Result = Instance.GetInputSignatureBlob(Data, DataSize, &DllBlob);
	return ReturnBlob(Result, DllBlob, Blob);
}

XRD3DCOMPILER_API HRESULT WINAPI D3DDisassemble(const void* Data, SIZE_T DataSize, UINT Flags, const char* Comments, ID3DBlob** Disassembly)
{
	if (Disassembly != nullptr)
	{
		*Disassembly = nullptr;
	}

	Compiler& Instance = GetCompiler();
	if (Instance.Disassemble == nullptr)
	{
		return E_FAIL;
	}

	Win64Blob* DllBlob = nullptr;
	ThreadEnvironment::Enter();
	const HRESULT Result = Instance.Disassemble(Data, DataSize, Flags, Comments, &DllBlob);
	return ReturnBlob(Result, DllBlob, Disassembly);
}
